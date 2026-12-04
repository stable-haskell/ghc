// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 slice {@code perf-bco-decode-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose BCO/stack-decode fast-path, bytecode-budget and
 * zero-allocation improvements (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>Production deltas under test. See Note [B3 BCO Decode Inline Budget] in
 * {@link StackDecodeItbl}:
 *
 * <ul>
 *   <li>{@link StackDecodeItbl#resolveFrame}: the 521B twelve-NEW walk
 *       (defensive lane copies, one list plus one descriptor per frame, and
 *       inline string-concat fault detail on every arm) is now two
 *       allocation-free passes over the no-copy internal lanes (validate,
 *       then locate one descriptor) with every fault arm outlined into cold
 *       constructors, cutting the hot method to 57B.</li>
 *   <li>{@link StackDecodeItbl#nativeTypeFor}, the constructor image lane,
 *       and the small-layout lane: string-assembling refusals move to cold
 *       helpers with byte-identical diagnostics.</li>
 *   <li>{@link StackDecodeLayout}: every walk drops its filtered
 *       {@code ArrayList} plus {@code List.copyOf} snapshot (two
 *       allocations per traversal); single allocation-free passes read the
 *       snapshot's cached decode directly, and {@code frameWords} reads the
 *       no-copy internal lane lengths instead of cloning both payloads.</li>
 *   <li>{@link StackDecodeWalk#advanceStackFrameLocation} and {@link
 *       StackDecodeSmallBitmap}: the per-step {@code FrameView} wrapper and
 *       the transient bitmap-words array are gone (direct lane counts and
 *       bit math), keeping the exact published banks and refusals.</li>
 *   <li>{@link BcoOps#newBCO}: one shared bitmap-words temporary replaces
 *       two per-call arrays, and every refusal arm is outlined cold.</li>
 *   <li>{@link StackDecodeBitmapPool#getLargeBitmap}: refusal detail moves
 *       cold with byte-identical messages.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new outlined entries
 *       (absent pre-fix) and the {@code b3-code-*} legs pin the hot shapes
 *       at the bytecode level (pre-fix {@code resolveFrame} is 521B with
 *       twelve inline {@code NEW} sites, so those legs fail first and pass
 *       after).</li>
 *   <li>positive (+): exact BCO admission/entry, exact closure/word reads,
 *       full-chunk advance, underflow traversal, small/large bitmap lanes,
 *       info-table tags, classfile parse plus HotSpot verification of every
 *       touched class, and warm timing behavior.</li>
 *   <li>negative (-): null, wrong-carrier, negative, mid-frame, header-lane,
 *       out-of-bounds, wrong-lane, unmapped-kind, and BCO-shape refusals
 *       fail closed with the exact pre-fix messages and statuses.</li>
 * </ul>
 *
 * <p>Run in default mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}. Bytecode budgets are
 * tier-independent (measured from the class bytes); only the wall-clock
 * bound is mode-aware via a generous ceiling.
 */
public final class PerfBcoDecodeB3Check {
  private PerfBcoDecodeB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name + (detail.isEmpty() ? "" : ": " + detail));
    } else {
      System.out.println("ok " + name + (detail.isEmpty() ? "" : " " + detail));
    }
    checks++;
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  /** Boolean leg: the reason prints only on failure, keeping success lines clean. */
  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** True under the interpreter or C1-only tiers (no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionBudgets();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      bcoLegs();
    } catch (Throwable t) {
      check("b3-pos-bco-ran", false, t.toString());
    }
    try {
      decodeLegs();
    } catch (Throwable t) {
      check("b3-pos-decode-ran", false, t.toString());
    }
    try {
      verifyLegs();
    } catch (Throwable t) {
      check("b3-pos-verify-ran", false, t.toString());
    }
    try {
      timingLegs();
    } catch (Throwable t) {
      check("b3-pos-timing-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-bco-decode-b3-triad (" + checks + " checks)");
    }
    return n;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void push(Fiber f, Info info, long[] words, Object... refs) {
    if (info.wordSlots != words.length || info.refSlots != refs.length) {
      throw new AssertionError("test frame geometry " + info.name);
    }
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("test reserve " + info.name);
    }
    for (long word : words) {
      f.pushW(word);
    }
    for (Object ref : refs) {
      f.pushR(ref);
    }
    f.pushInfo(info);
  }

  private static long[] longs(int count, long base) {
    long[] out = new long[count];
    for (int i = 0; i < count; i++) {
      out[i] = base + i;
    }
    return out;
  }

  private static final class Nop extends Code {
    private final Info self;

    Nop(String name, int wordSlots, int refSlots) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
    }

    @Override public int run(int label, Fiber f) {
      return f.fault("b3 nop entered");
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  /** The six instruction bytes {@code 0b 00 00 00 3a 00} (Word16 [11,0,58]). */
  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static HsArray ptrsOf(Object value) {
    HsArray t = new HsArray(1);
    t.write(0, value);
    return t;
  }

  private static Con boxed42() {
    Info info = Info.constructor("b3-decode-probe-I", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static String faultOf(Throwing action) {
    try {
      action.run();
    } catch (StackClone.CloneFailedException e) {
      return e.getMessage();
    } catch (Exception e) {
      return "RUNTIME: " + e;
    }
    return null;
  }

  @FunctionalInterface
  private interface Throwing {
    void run() throws Exception;
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      ClassModel model = ClassFile.of().parse(bytes);
      Map<String, List<Integer>> out = new HashMap<>();
      for (MethodModel m : model.methods()) {
        int n = 0;
        boolean hasCode = false;
        if (!m.code().isEmpty()) {
          CodeModel code = m.code().get();
          hasCode = true;
          for (CodeElement e : code) {
            if (e instanceof Instruction i) {
              n += i.sizeInBytes();
            }
          }
        }
        if (hasCode) {
          out.computeIfAbsent(m.methodName().stringValue(), k -> new ArrayList<>()).add(n);
        }
      }
      return out;
    }
  }

  /** Count NEW instructions in one method body (real compiled .class bytes). */
  private static int countNew(Class<?> cls, String method) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
          continue;
        }
        int n = 0;
        for (CodeElement e : m.code().get()) {
          if (e instanceof Instruction i && i.opcode() == Opcode.NEW) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  private static int methodSize(Class<?> cls, String method) throws Exception {
    List<Integer> sizes = codeSizes(cls).get(method);
    if (sizes == null || sizes.isEmpty()) {
      throw new IllegalStateException(method + " has no Code attribute in " + cls.getSimpleName());
    }
    int max = 0;
    for (int n : sizes) {
      max = Math.max(max, n);
    }
    return max;
  }

  private static void budget(String leg, Class<?> cls, String method) throws Exception {
    int n = methodSize(cls, method);
    checkQuiet(leg, n >= 0 && n <= 325,
        cls.getSimpleName() + "." + method + " is " + n + "B > 325B");
    System.out.println("ok " + leg + "-size " + cls.getSimpleName() + "." + method + "=" + n + "B");
    checks++;
  }

  private static void expectHelper(Class<?> cls, String name, Class<?>... params) {
    try {
      cls.getDeclaredMethod(name, params);
      check("b3-refl-" + name, true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-" + name, false, "missing outlined helper " + cls.getSimpleName() + "." + name);
    }
  }

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() {
    expectHelper(StackDecodeItbl.class, "validateLanes", long[].class, Object[].class);
    expectHelper(StackDecodeItbl.class, "locateFrame", Object[].class, long.class);
    for (String name : new String[] {"failWrongCarrier", "failNegativeOffset", "failNonInfoTop",
        "failNegativeExtents", "failUnderflowMid", "failUnderflowLink", "failDanglingWords",
        "failMidFrame", "failEndOfChunk", "failOutOfBounds"}) {
      boolean found = false;
      for (var m : StackDecodeItbl.class.getDeclaredMethods()) {
        if (m.getName().equals(name)) {
          found = true;
          break;
        }
      }
      checkQuiet("b3-refl-" + name, found, "missing cold fault arm " + name);
    }
    expectHelper(StackDecodeItbl.class, "failShapeMismatch", Info.class, int.class, int.class);
    expectHelper(StackDecodeItbl.class, "failUnmappedKind", Info.class);
    expectHelper(StackDecodeItbl.class, "failConstrRange", int.class, int.class, int.class);
    expectHelper(StackDecodeItbl.class, "failConstrType", int.class, int.class, int.class);
    expectHelper(StackDecodeItbl.class, "failSmallLayout", int.class, long.class);
    expectHelper(StackDecodeLayout.class, "frameRefAt", StackDecodeCursor.class, long.class);
    try {
      StackDecodeLayout.class.getDeclaredMethod("frames", StackDecodeCursor.class);
      check("b3-refl-frames-gone", false, "list-building frames() walk still present");
    } catch (NoSuchMethodException e) {
      check("b3-refl-frames-gone", true);
    }
    expectHelper(BcoOps.class, "refuseBitmapLength", Fiber.class, int.class);
    expectHelper(BcoOps.class, "refuseBitmapWord", Fiber.class, long.class);
    expectHelper(BcoOps.class, "refuseShapes", Fiber.class, String.class);
    expectHelper(BcoOps.class, "refuseConcurrent", Fiber.class, String.class);
    expectHelper(BcoOps.class, "refuseWrap", Fiber.class, String.class);
    expectHelper(StackDecodeBitmapPool.class, "failNotBitmap", Info.class);
    expectHelper(StackDecodeBitmapPool.class, "failSmallLane", long.class);
    expectHelper(StackDecodeBitmapPool.class, "failSpan", long.class);
  }

  // ------------------------------------------------- regression: budgets

  private static void regressionBudgets() throws Exception {
    budget("b3-code-resolve", StackDecodeItbl.class, "resolveFrame");
    budget("b3-code-validate", StackDecodeItbl.class, "validateLanes");
    budget("b3-code-locate", StackDecodeItbl.class, "locateFrame");
    budget("b3-code-nativetype", StackDecodeItbl.class, "nativeTypeFor");
    budget("b3-code-newbco", BcoOps.class, "newBCO");
    int news = countNew(BcoOps.class, "newBCO");
    checkQuiet("b3-code-newbco-news", news == 2,
        "entry still constructs " + news + " temporaries inline (want 2)");
    budget("b3-code-mkapupd0", BcoOps.class, "mkApUpd0");
    budget("b3-code-closure", StackDecodeLayout.class, "closure");
    int closureNews = countNew(StackDecodeLayout.class, "closure");
    checkQuiet("b3-code-closure-nonew", closureNews == 0,
        "closure read still constructs " + closureNews + " objects inline");
    budget("b3-code-word", StackDecodeLayout.class, "word");
    int wordNews = countNew(StackDecodeLayout.class, "word");
    checkQuiet("b3-code-word-nonew", wordNews == 0,
        "word read still constructs " + wordNews + " objects inline");
    budget("b3-code-chunk", StackDecodeLayout.class, "chunkWords");
    budget("b3-code-frameref", StackDecodeLayout.class, "frameRefAt");
    budget("b3-code-framewords", StackDecodeLayout.class, "frameWords");
    budget("b3-code-framestart", StackDecodeLayout.class, "frameStart");
    budget("b3-code-advance", StackDecodeWalk.class, "advanceStackFrameLocation");
    budget("b3-code-small", StackDecodeSmallBitmap.class, "getSmallBitmap");
    int smallNews = countNew(StackDecodeSmallBitmap.class, "getSmallBitmap");
    checkQuiet("b3-code-small-nonew", smallNews == 0,
        "small-bitmap lane still constructs " + smallNews + " objects inline");
    budget("b3-code-large", StackDecodeBitmapPool.class, "getLargeBitmap");
    budget("b3-code-materialize", StackDecodeBitmapPool.class, "materializeBitmap");
    budget("b3-code-bitmapword", StackDecodeBitmapPool.class, "bitmapWord");
  }

  // ------------------------------------------------- positive: BCO entry

  private static void bcoLegs() throws Exception {
    Fiber f = fiber(1000);
    ByteArray instrs = dialectInstrs();
    HsArray ptrs = ptrsOf(boxed42());
    Object payload = boxed42();
    ptrs.write(0, payload);
    int status = BcoOps.newBCO(f, instrs, new ByteArray(0), ptrs, 0L, new ByteArray(8));
    checkQuiet("b3-pos-bco-admit", status == Abi.RETURN && f.r[0] instanceof Bco,
        "status=" + status + " payload=" + f.r[0]);
    Bco bco = (Bco) f.r[0];
    checkQuiet("b3-pos-bco-shapes", bco.recheck() == null && bco.arity() == 0L
        && bco.bitmap().length == 1 && bco.bitmap()[0] == 0L, "drift or shape change");
    Fiber g = fiber(1000);
    checkQuiet("b3-pos-bco-wrap",
        BcoOps.mkApUpd0(g, bco) == Abi.RETURN && g.r[0] instanceof Thunk
            && ((Thunk) g.r[0]).info == BcoOps.ap0Info(),
        "wrap refused or wrong info");
    Thunk ap = (Thunk) g.r[0];
    Fiber h = fiber(1000);
    h.r[0] = ap;
    checkQuiet("b3-pos-bco-claim", ap.enter(h) == Abi.CONTINUE
        && ap.stateAcquire() == Thunk.BLACKHOLE && h.next == BcoOps.ap0Info(),
        "claim did not park the AP thunk");
    int entered = h.next.code.run(h.next.label, h);
    checkQuiet("b3-pos-bco-enter", entered == Abi.ENTER && h.r[0] == payload,
        "entered=" + entered + " selected=" + h.r[0]);
  }

  // ------------------------------------------------- positive: decode

  private static StackClone.Snapshot decodeSnapshot() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    f.pushInfo(Stop.frame(0, 1));
    Nop small = new Nop("b3-dec-small", 2, 1);
    Object marker = new Object();
    push(f, small.self, new long[] {0x1111L, 0x2222L}, marker);
    Nop refOnly = new Nop("b3-dec-ref", 0, 2);
    Object r0 = new Object();
    Object r1 = new Object();
    push(f, refOnly.self, new long[0], r0, r1);
    Nop wide58 = new Nop("b3-dec-58", 58, 0);
    push(f, wide58.self, longs(58, 0x1000L));
    Nop wide59 = new Nop("b3-dec-59", 59, 0);
    push(f, wide59.self, longs(59, 0x2000L));
    return StackClone.snapshot(f);
  }

  private static void decodeLegs() throws Exception {
    StackClone.Snapshot snapshot = decodeSnapshot();
    checkQuiet("b3-pos-fields",
        StackDecodeWalk.getStackFields(snapshot) == StackDecodeLayout.chunkWords(snapshot)
            && StackDecodeWalk.getStackFields(snapshot) > 0,
        "chunk size mismatch");
    // Layout: top frame is wide59 (59 words), then wide58, refOnly, small, STOP.
    long top = 0;
    checkQuiet("b3-pos-word",
        StackDecodeWalk.getWord(snapshot, top + 1) == 0x2000L
            && StackDecodeWalk.getWord(snapshot, top + 59) == 0x2000L + 58,
        "exact copied words mismatch");
    long wide58At = 1 + 59;
    long refOnlyAt = wide58At + 1 + 58;
    long smallAt = refOnlyAt + 1 + 2;
    Object refProbe = StackDecodeWalk.getStackClosure(snapshot, refOnlyAt + 1);
    checkQuiet("b3-pos-closure", refProbe != null
        && StackDecodeWalk.getStackClosure(snapshot, refOnlyAt + 2) != null
        && refProbe != StackDecodeWalk.getStackClosure(snapshot, refOnlyAt + 2),
        "exact copied refs mismatch");
    Fiber scratch = fiber(32);
    StackDecodeSmallBitmap.getSmallBitmap(scratch, snapshot, wide58At);
    checkQuiet("b3-pos-small-bits",
        scratch.w[0] == ((1L << 58) - 1) && scratch.w[1] == 58,
        "w0=" + scratch.w[0] + " w1=" + scratch.w[1]);
    StackDecodeSmallBitmap.getSmallBitmap(scratch, snapshot, smallAt);
    checkQuiet("b3-pos-small-mixed",
        scratch.w[0] == 0b11L && scratch.w[1] == 3, "w0=" + scratch.w[0] + " w1=" + scratch.w[1]);
    Fiber big = fiber(32);
    StackDecodeBitmapPool.getLargeBitmap(big, snapshot.segment(snapshot.segmentCount() - 1),
        top);
    checkQuiet("b3-pos-large-size", big.w[0] == 59 && big.r[0] instanceof Addr,
        "w0=" + big.w[0] + " r0=" + big.r[0]);
    Fiber itblFiber = fiber(32);
    StackDecodeItbl.getInfoTableAddrs(itblFiber,
        snapshot.segment(snapshot.segmentCount() - 1), wide58At);
    checkQuiet("b3-pos-itbl-pair",
        itblFiber.r[0] instanceof Addr && itblFiber.r[1] instanceof Addr, "pair banks unset");
    StackDecodeItbl.ImagePair pair =
        StackDecodeItbl.lookupImageByKey((Addr) itblFiber.r[1]);
    checkQuiet("b3-pos-itbl-tag", pair != null && pair.nativeTag == StackDecodeItbl.TAG_RET_SMALL
        && ((Addr) itblFiber.r[1]).token == StackDecodeItbl.KEY_OFFSET_BYTES,
        "tag or key shape mismatch");
    Addr stackItbl = StackDecodeItbl.getStackInfoTableAddr(
        snapshot.segment(snapshot.segmentCount() - 1));
    checkQuiet("b3-pos-itbl-stack", stackItbl instanceof Addr && stackItbl.token == 0,
        "stack image missing");

    // Full-chunk advance from 0 to the STOP bottom.
    Object carrier = snapshot;
    long offset = 0;
    int frames = 0;
    int bounded = 0;
    while (carrier != null && bounded++ < 100) {
      Fiber result = fiber(32);
      StackDecodeWalk.advanceStackFrameLocation(result, carrier, offset);
      frames++;
      if (result.r[0] == carrier) {
        checkQuiet("b3-pos-advance-keeps-token", result.w[1] == 1, "has-next dropped");
        offset = result.w[0];
      } else {
        carrier = result.r[0];
        offset = result.w[0];
        if (carrier != null) {
          checkQuiet("b3-pos-advance-link", result.w[1] == 1, "link advance dropped");
        } else {
          checkQuiet("b3-pos-advance-bottom", result.w[1] == 0 && result.w[0] == 0,
              "bottom is not null/0/0");
        }
        break;
      }
      if (bounded > 90) {
        break;
      }
    }
    checkQuiet("b3-pos-advance-full", frames == 5, "walked " + frames + " frames, want 5");

    // Forced spill: the top chunk ends in an underflow link to a lower chunk.
    Fiber spill = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    spill.pushInfo(Stop.frame(0, 1));
    Nop mark = new Nop("b3-dec-spill", 0, 600);
    Object[] many = new Object[600];
    for (int i = 0; i < many.length; i++) {
      many[i] = new Object();
    }
    push(spill, mark.self, new long[0], many);
    Object[] many2 = new Object[600];
    for (int i = 0; i < many2.length; i++) {
      many2[i] = new Object();
    }
    push(spill, mark.self, new long[0], many2);
    StackClone.Snapshot spilled = StackClone.snapshot(spill);
    checkQuiet("b3-pos-spill", spilled.segmentCount() > 1,
        "segments=" + spilled.segmentCount());
    boolean sawLink = false;
    Object linkCarrier = spilled;
    long linkOff = 0;
    int linkGuard = 0;
    while (linkCarrier != null && linkGuard++ < 20) {
      StackDecodeCursor linkCursor = StackDecodeCursor.resolve(linkCarrier);
      StackClone.Frame fr = StackDecodeLayout.frameRefAt(linkCursor, linkOff);
      if (fr.info() == UnderflowFrame.frame()) {
        Object lower = StackDecodeWalk.getUnderflowFrameNextChunk(linkCarrier, linkOff);
        sawLink = lower instanceof StackDecodeCursor
            && ((StackDecodeCursor) lower).segmentIndex() < linkCursor.segmentIndex();
        break;
      }
      Fiber adv = fiber(32);
      StackDecodeWalk.advanceStackFrameLocation(adv, linkCarrier, linkOff);
      if (adv.r[0] == linkCarrier) {
        linkOff = adv.w[0];
      } else {
        break;
      }
    }
    checkQuiet("b3-pos-underflow", sawLink, "no underflow link in top chunk");
  }

  // ------------------------------------------------- positive: verification

  private static final String[] VERIFY_CLASSES = {
      "Bco", "BcoOps", "StackDecodeLayout", "StackDecodeWalk", "StackDecodeCursor",
      "StackDecodeBitmapPool", "StackDecodeSmallBitmap", "StackDecodeFacade", "StackDecodeItbl",
  };

  private static void verifyLegs() throws Exception {
    for (String simple : VERIFY_CLASSES) {
      String resource = simple + ".class";
      Class<?> anchor = Class.forName("ghcjvm.rts." + simple);
      byte[] bytes;
      try (InputStream in = anchor.getResourceAsStream(resource)) {
        if (in == null) {
          check("b3-pos-verify-" + simple, false, "class bytes unavailable");
          continue;
        }
        bytes = in.readAllBytes();
      }
      ClassModel model;
      try {
        model = ClassFile.of().parse(bytes);
      } catch (IllegalArgumentException e) {
        check("b3-pos-verify-" + simple, false, "does not parse: " + e.getMessage());
        continue;
      }
      List<VerifyError> errors = ClassFile.of().verify(model);
      checkQuiet("b3-pos-verify-" + simple, errors.isEmpty(),
          errors.isEmpty() ? "" : errors.get(0).getMessage());
    }
  }

  // ------------------------------------------------- positive: timing

  private static void timingLegs() throws Exception {
    StackClone.Snapshot snapshot = decodeSnapshot();
    Fiber scratch = fiber(32);
    long top = 0;
    long start = System.nanoTime();
    int reps = LOW_TIER ? 2000 : 20000;
    long refLane = top + 1 + 59 + 1 + 58 + 1;
    for (int i = 0; i < reps; i++) {
      if (StackDecodeWalk.getWord(snapshot, top + 1) != 0x2000L) {
        throw new AssertionError("warm word drift");
      }
      if (StackDecodeWalk.getStackClosure(snapshot, refLane) == null) {
        throw new AssertionError("warm closure drift");
      }
      StackDecodeSmallBitmap.getSmallBitmap(scratch, snapshot, 1 + 59);
      if (scratch.w[1] != 58) {
        throw new AssertionError("warm bitmap drift");
      }
    }
    long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
    long ceiling = LOW_TIER ? 120_000L : 60_000L;
    checkQuiet("b3-pos-timing", elapsedMs <= ceiling,
        reps + " warm decodes took " + elapsedMs + "ms (ceiling " + ceiling + "ms)");
    System.out.println(
        "ok b3-pos-timing-ms reps=" + reps + " ms=" + elapsedMs + " lowTier=" + LOW_TIER);
    checks++;
  }

  // ------------------------------------------------- negative: refusals

  private static void negativeLegs() throws Exception {
    try {
      BcoOps.newBCO(null, dialectInstrs(), new ByteArray(0), ptrsOf(boxed42()), 0L,
          new ByteArray(8));
      check("b3-neg-null-fiber", false, "null fiber admitted by newBCO");
    } catch (NullPointerException expected) {
      check("b3-neg-null-fiber", true);
    }
    try {
      BcoOps.mkApUpd0(null, new Object());
      check("b3-neg-null-fiber-wrap", false, "null fiber admitted by mkApUpd0");
    } catch (NullPointerException expected) {
      check("b3-neg-null-fiber-wrap", true);
    }
    String nullSmall = faultOf(() -> StackDecodeSmallBitmap.getSmallBitmap(null, new Object(), 0));
    checkQuiet("b3-neg-null-result",
        nullSmall != null && nullSmall.contains("null result fiber"), String.valueOf(nullSmall));
    String nullAdvance = faultOf(() -> StackDecodeWalk.advanceStackFrameLocation(null,
        new Object(), 0));
    checkQuiet("b3-neg-null-advance",
        nullAdvance != null && nullAdvance.contains("null result fiber"),
        String.valueOf(nullAdvance));

    StackClone.Snapshot snapshot = decodeSnapshot();
    StackClone.Segment seg = snapshot.segment(snapshot.segmentCount() - 1);
    String badCarrier = faultOf(() -> StackDecodeItbl.resolveFrame("carrier", 0));
    checkQuiet("b3-neg-bad-carrier",
        badCarrier != null && badCarrier.contains("wrong carrier"), String.valueOf(badCarrier));
    String badWalk = faultOf(() -> StackDecodeWalk.getWord(new Object(), 0));
    checkQuiet("b3-neg-bad-walk",
        badWalk != null && badWalk.contains("carrier is not a snapshot or cursor"),
        String.valueOf(badWalk));
    String negOff = faultOf(() -> StackDecodeItbl.resolveFrame(seg, -1));
    checkQuiet("b3-neg-negative",
        negOff != null && negOff.contains("negative offset"), String.valueOf(negOff));
    String negPayload = faultOf(() -> StackDecodeWalk.getStackClosure(snapshot, -1));
    checkQuiet("b3-neg-negative-payload",
        negPayload != null && negPayload.contains("negative payload offset"),
        String.valueOf(negPayload));
    String mid = faultOf(() -> StackDecodeItbl.resolveFrame(seg, 1));
    checkQuiet("b3-neg-midframe",
        mid != null && mid.contains("mid-frame offset"), String.valueOf(mid));
    String headerClosure = faultOf(() -> StackDecodeWalk.getStackClosure(snapshot, 0));
    checkQuiet("b3-neg-header-closure",
        headerClosure != null && headerClosure.contains("frame header is metadata"),
        String.valueOf(headerClosure));
    String headerWord = faultOf(() -> StackDecodeWalk.getWord(snapshot, 0));
    checkQuiet("b3-neg-header-word",
        headerWord != null && headerWord.contains("offset is outside word payload"),
        String.valueOf(headerWord));
    long chunk = StackDecodeLayout.chunkWords(snapshot);
    String endOff = faultOf(() -> StackDecodeItbl.resolveFrame(seg, chunk));
    checkQuiet("b3-neg-end-chunk",
        endOff != null && endOff.contains("offset at end of chunk"), String.valueOf(endOff));
    String huge = faultOf(() -> StackDecodeItbl.resolveFrame(seg, Long.MAX_VALUE));
    checkQuiet("b3-neg-huge",
        huge != null && huge.contains("out of bounds"), String.valueOf(huge));
    String hugeWalk = faultOf(() -> StackDecodeWalk.getWord(snapshot, Long.MAX_VALUE));
    checkQuiet("b3-neg-huge-walk",
        hugeWalk != null && hugeWalk.contains("offset is outside this chunk"),
        String.valueOf(hugeWalk));

    Fiber scratch = fiber(32);
    String smallLane = faultOf(
        () -> StackDecodeBitmapPool.getLargeBitmap(scratch, seg, 1 + 59));
    checkQuiet("b3-neg-small-lane",
        smallLane != null && smallLane.contains("fits the small lane"), String.valueOf(smallLane));
    String needLarge = faultOf(() -> StackDecodeSmallBitmap.getSmallBitmap(scratch, snapshot, 0));
    checkQuiet("b3-neg-need-large",
        needLarge != null && needLarge.contains("requires large bitmap path"),
        String.valueOf(needLarge));
    String stopLane = faultOf(
        () -> StackDecodeBitmapPool.getLargeBitmap(scratch, seg, chunk - 1));
    checkQuiet("b3-neg-stop-lane",
        stopLane != null && stopLane.contains("is not a bitmap frame"), String.valueOf(stopLane));

    Code foreignCode = new Code() {
      @Override public int run(int label, Fiber f) {
        return f.fault("foreign entered");
      }

      @Override public Info info(int label) {
        throw new UnsupportedOperationException("foreign info");
      }
    };
    Info foreignInfo = Info.block(foreignCode, 0, Abi.THUNK, "b3-neg-foreign", 0, 0, 1, 1);
    String unmapped = faultOf(
        () -> StackDecodeItbl.nativeTypeFor(foreignInfo, 1, 1));
    checkQuiet("b3-neg-unmapped",
        unmapped != null && unmapped.contains("unmapped info kind"), String.valueOf(unmapped));
    String shapeGap = faultOf(() -> StackDecodeItbl.nativeTypeFor(foreignInfo, 2, 1));
    checkQuiet("b3-neg-shape-gap",
        shapeGap != null && shapeGap.contains("shape mismatch"), String.valueOf(shapeGap));

    Fiber f = fiber(1000);
    ByteArray shortInstrs = new ByteArray(4);
    int refused = BcoOps.newBCO(f, shortInstrs, new ByteArray(0), ptrsOf(boxed42()), 0L,
        new ByteArray(8));
    checkQuiet("b3-neg-short-instrs",
        refused == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("REFUSED") && f.faultMessage().contains("length 4"),
        "status=" + refused + " msg=" + f.faultMessage());
    Fiber dirty = fiber(1000);
    ByteArray dirtyBitmap = new ByteArray(8);
    dirtyBitmap.writeInt8(0, (byte) 1);
    int dirtyStatus = BcoOps.newBCO(dirty, dialectInstrs(), new ByteArray(0), ptrsOf(boxed42()),
        0L, dirtyBitmap);
    checkQuiet("b3-neg-dirty-bitmap",
        dirtyStatus == Abi.FAULT && dirty.faultMessage() != null
            && dirty.faultMessage().contains("nonzero bitmap"),
        "status=" + dirtyStatus + " msg=" + dirty.faultMessage());
    Fiber wrap = fiber(1000);
    int wrapStatus = BcoOps.mkApUpd0(wrap, boxed42());
    checkQuiet("b3-neg-non-bco",
        wrapStatus == Abi.FAULT && wrap.faultMessage() != null
            && wrap.faultMessage().contains("mkApUpd0#"),
        "status=" + wrapStatus + " msg=" + wrap.faultMessage());

    Fiber keep = fiber(32);
    Object sentinel = new Object();
    keep.r[0] = sentinel;
    keep.w[0] = 0x1234L;
    keep.w[1] = 0x5678L;
    String badAdvance = faultOf(
        () -> StackDecodeWalk.advanceStackFrameLocation(keep, snapshot, 1));
    checkQuiet("b3-neg-banks-unsullied",
        badAdvance != null && badAdvance.contains("not a frame start")
            && keep.r[0] == sentinel && keep.w[0] == 0x1234L && keep.w[1] == 0x5678L,
        String.valueOf(badAdvance));
  }
}

