// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 slice {@code perf-rts-stack-decode-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose stack-decode fast-path, bytecode-budget and
 * zero-allocation improvements (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>Production deltas under test (owned {@code jvm/rts/src/ghcjvm/rts/}
 * surface only):
 *
 * <ul>
 *   <li>{@link StackDecodeItbl#imageFor}: a benign-race direct-mapped
 *       shape cache (32 slots, identity plus extents hash) sits in front of
 *       the canonical forward map, so a cache hit returns the pair with no
 *       {@code ShapeKey} record allocation; misses publish the map winner.
 *       Canonicality, races, and refusal language are unchanged.</li>
 *   <li>{@link StackDecodeItbl} entry guards: the last string-assembling
 *       guard ({@code getStackInfoTableAddr} wrong-carrier) and the two
 *       inline cold faults ({@code getInfoTableAddrs} null fiber,
 *       {@code nativeTypeFor} null info) move to cold helpers with
 *       byte-identical diagnostics; the seven hot entries now carry zero
 *       {@code invokedynamic}.</li>
 *   <li>{@link StackDecodeWalk#advanceStackFrameLocation}: the three
 *       traversals (locate, chunk-size, boundary re-resolve, plus a fourth
 *       re-resolve on the underflow step) fuse into one pass over a single
 *       decode view; the terminal/underflow/boundary tail moves to a cold
 *       {@code finishAdvance} helper. Published banks and every fault
 *       message are unchanged.</li>
 *   <li>{@link StackDecodeLayout}: {@code FrameView} word/ref counts read
 *       the no-copy internal lanes (defensive copies stay on
 *       {@code words()}/{@code refs()} only); the underflow-target lookup
 *       probes the immediate-lower slot by identity before the full scan.
 *       </li>
 *   <li>{@link StackDecodeBitmapPool}: span math uses shifts
 *       ({@code size >>> 6}, {@code << 3}) and the null-fiber guard moves
 *       cold; bitmap-word math is unchanged.</li>
 *   <li>{@link StackDecodeCursor#resolve} and {@link
 *       StackDecodeSmallBitmap#getSmallBitmap}: cold faults move to
 *       private static helpers with byte-identical diagnostics.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the new outlined entries and the shape cache are
 *       pinned present (absent pre-fix, so those legs fail first and pass
 *       after), every hot entry fits the 325B C2 {@code FreqInlineSize}
 *       budget with zero inline {@code NEW} on allocation-free paths and
 *       zero {@code invokedynamic} anywhere in the lane;</li>
 *   <li>positive (+): exact closure/word reads, full-chunk advance,
 *       underflow traversal with the immediate-lower probe, small/large
 *       bitmap lanes, canonical info-table images with cache reuse,
 *       registry round-trips, classfile parse plus HotSpot verification of
 *       every touched class, facade equivalence, and warm timing;</li>
 *   <li>negative (-): null, wrong-carrier, negative, mid-frame, header-lane,
 *       end-of-chunk, out-of-bounds, wrong-lane, unmapped-kind, shape-gap,
 *       and unlinked-underflow refusals fail closed with the exact pre-fix
 *       messages, leaving result banks unsullied.</li>
 * </ul>
 *
 * <p>Run in default mode and additionally under {@code -Xint},
 * {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}, always with {@code -Xverify:all}.
 * Bytecode budgets are tier-independent (measured from the class bytes);
 * only the wall-clock bound is mode-aware via a generous ceiling.
 */
public final class PerfRtsStackDecodeB3Check {
  private PerfRtsStackDecodeB3Check() {}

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
      System.out.println("ok perf-stackdecode-b3-triad (" + checks + " checks)");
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
    final Info self;

    Nop(String name, int wordSlots, int refSlots) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
    }

    @Override public int run(int label, Fiber f) {
      return f.fault("b3 decode nop entered");
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  private static String faultOf(Throwing action) {
    try {
      action.run();
    } catch (StackClone.CloneFailedException e) {
      // Fault messages carry a "REASON: detail" prefix; the legs pin the
      // detail, which is the byte-identical contract surface.
      String m = e.getMessage();
      int i = m == null ? -1 : m.indexOf(": ");
      return i < 0 ? m : m.substring(i + 2);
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
          hasCode = true;
          var code = m.code().get();
          if (code instanceof CodeAttribute attr) {
            for (CodeElement e : attr.elementList()) {
              if (e instanceof Instruction i) {
                n += i.sizeInBytes();
              }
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

  /** Opcode count across every overload, addressed by class-file resource name. */
  private static int countOpInResource(String resource, String method, Opcode op) throws Exception {
    Class<?> anchor = Class.forName("ghcjvm.rts.StackDecodeLayout");
    try (InputStream in = anchor.getResourceAsStream(resource + ".class")) {
      if (in == null) {
        throw new IllegalStateException(resource + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      int total = 0;
      boolean found = false;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
          continue;
        }
        found = true;
        var code = m.code().get();
        if (code instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction i && i.opcode() == op) {
              total++;
            }
          }
        }
      }
      if (!found) {
        throw new IllegalStateException(method + " not found in " + resource);
      }
      return total;
    }
  }

  /** Total opcode count across every overload of one method name. */
  private static int countOp(Class<?> cls, String method, Opcode op) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      int total = 0;
      boolean found = false;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
          continue;
        }
        found = true;
        var code = m.code().get();
        if (code instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction i && i.opcode() == op) {
              total++;
            }
          }
        }
      }
      if (!found) {
        throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
      }
      return total;
    }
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

  private static void expectHelper(String leg, Class<?> cls, String name, Class<?>... params) {
    try {
      cls.getDeclaredMethod(name, params);
      check(leg, true);
    } catch (NoSuchMethodException e) {
      check(leg, false, "missing outlined helper " + cls.getSimpleName() + "." + name);
    }
  }

  private static void expectHelperAny(String leg, Class<?> cls, String name) {
    boolean found = false;
    for (var m : cls.getDeclaredMethods()) {
      if (m.getName().equals(name)) {
        found = true;
        break;
      }
    }
    checkQuiet(leg, found, "missing cold fault arm " + cls.getSimpleName() + "." + name);
  }

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() throws Exception {
    // Shape-cache fast path in front of the canonical forward map.
    Field cache = StackDecodeItbl.class.getDeclaredField("SHAPE_CACHE");
    checkQuiet("b3-refl-shape-cache",
        java.util.concurrent.atomic.AtomicReferenceArray.class
            .isAssignableFrom(cache.getType()),
        "SHAPE_CACHE is not a benign-race atomic array");
    expectHelper("b3-refl-shape-cache-slot", StackDecodeItbl.class,
        "shapeCacheSlot", Info.class, int.class, int.class);
    boolean entryFound = false;
    for (Class<?> nested : StackDecodeItbl.class.getDeclaredClasses()) {
      if (nested.getSimpleName().equals("CacheEntry")) {
        entryFound = true;
        break;
      }
    }
    checkQuiet("b3-refl-cache-entry", entryFound, "CacheEntry missing");
    // Last string-assembling entry guards, outlined cold.
    expectHelper("b3-refl-itbl-failnullfiber", StackDecodeItbl.class, "failNullFiber");
    expectHelper("b3-refl-itbl-failnullinfo", StackDecodeItbl.class, "failNullInfo");
    expectHelper("b3-refl-itbl-failstackcarrier", StackDecodeItbl.class,
        "failStackCarrier", Object.class);
    // Fused advance: cold tail plus cold fault arms.
    expectHelper("b3-refl-walk-finish", StackDecodeWalk.class, "finishAdvance",
        Fiber.class, Object.class, StackDecodeCursor.class, StackClone.Frame.class,
        long.class, long.class, boolean.class);
    for (String name : new String[] {"failNullResult", "failNegativeOffset", "failNotStart",
        "failChunkTooBig", "failNotLinkedUnderflow", "failDanglingEnd", "failExceedsChunk"}) {
      expectHelperAny("b3-refl-walk-" + name.toLowerCase(), StackDecodeWalk.class, name);
    }
    // Cursor and small-bitmap cold arms.
    expectHelperAny("b3-refl-cursor-faultempty", StackDecodeCursor.class, "faultEmptySnapshot");
    expectHelperAny("b3-refl-cursor-faultbadcarrier", StackDecodeCursor.class, "faultBadCarrier");
    expectHelperAny("b3-refl-small-failnullresult", StackDecodeSmallBitmap.class, "failNullResult");
    expectHelperAny("b3-refl-small-faillargepayload", StackDecodeSmallBitmap.class, "failLargePayload");
    expectHelperAny("b3-refl-pool-failnullfiber", StackDecodeBitmapPool.class, "failNullFiber");
  }

  // ------------------------------------------------- regression: budgets

  private static void regressionBudgets() throws Exception {
    budget("b3-code-resolve", StackDecodeItbl.class, "resolveFrame");
    budget("b3-code-validate", StackDecodeItbl.class, "validateLanes");
    budget("b3-code-locate", StackDecodeItbl.class, "locateFrame");
    budget("b3-code-nativetype", StackDecodeItbl.class, "nativeTypeFor");
    budget("b3-code-imagefor", StackDecodeItbl.class, "imageFor");
    budget("b3-code-smalllayout", StackDecodeItbl.class, "smallLayout");
    budget("b3-code-itbl-addrs", StackDecodeItbl.class, "getInfoTableAddrs");
    budget("b3-code-itbl-stack", StackDecodeItbl.class, "getStackInfoTableAddr");
    budget("b3-code-itbl-lookup", StackDecodeItbl.class, "lookupImageByKey");
    int resolveNews = countOp(StackDecodeItbl.class, "resolveFrame", Opcode.NEW);
    checkQuiet("b3-code-resolve-nonew", resolveNews == 0,
        "resolveFrame still constructs " + resolveNews + " objects inline");
    int locateNews = countOp(StackDecodeItbl.class, "locateFrame", Opcode.NEW);
    checkQuiet("b3-code-locate-singleton", locateNews == 1,
        "locateFrame constructs " + locateNews + " objects inline (want the 1 descriptor)");
    int imageNews = countOp(StackDecodeItbl.class, "imageFor", Opcode.NEW);
    checkQuiet("b3-code-imagefor-slowonly", imageNews == 3,
        "imageFor constructs " + imageNews + " objects inline "
            + "(want 3 slow-path-only: ShapeKey + 2 CacheEntry publishes)");
    budget("b3-code-fields", StackDecodeLayout.class, "fields");
    budget("b3-code-chunkwords", StackDecodeLayout.class, "chunkWords");
    budget("b3-code-closure", StackDecodeLayout.class, "closure");
    int closureNews = countOp(StackDecodeLayout.class, "closure", Opcode.NEW);
    checkQuiet("b3-code-closure-nonew", closureNews == 0,
        "closure read still constructs " + closureNews + " objects inline");
    budget("b3-code-word", StackDecodeLayout.class, "word");
    int wordNews = countOp(StackDecodeLayout.class, "word", Opcode.NEW);
    checkQuiet("b3-code-word-nonew", wordNews == 0,
        "word read still constructs " + wordNews + " objects inline");
    budget("b3-code-frameref", StackDecodeLayout.class, "frameRefAt");
    budget("b3-code-frameat", StackDecodeLayout.class, "frameAt");
    budget("b3-code-frame", StackDecodeLayout.class, "frame");
    budget("b3-code-nextchunk", StackDecodeLayout.class, "nextChunk");
    budget("b3-code-cursorchild", StackDecodeLayout.class, "cursorForChild");
    budget("b3-code-framewords", StackDecodeLayout.class, "frameWords");
    budget("b3-code-framestart", StackDecodeLayout.class, "frameStart");
    budget("b3-code-segindex", StackDecodeLayout.class, "segmentIndex");
    budget("b3-code-checkedadd", StackDecodeLayout.class, "checkedAdd");
    int viewWordNews =
        countOpInResource("StackDecodeLayout$FrameView", "wordCount", Opcode.NEW);
    int viewRefNews =
        countOpInResource("StackDecodeLayout$FrameView", "refCount", Opcode.NEW);
    checkQuiet("b3-code-viewcounts-nonew", viewWordNews == 0 && viewRefNews == 0,
        "FrameView counts still copy: wordCount news=" + viewWordNews
            + " refCount news=" + viewRefNews);
    budget("b3-code-walkfields", StackDecodeWalk.class, "getStackFields");
    budget("b3-code-walkclosure", StackDecodeWalk.class, "getStackClosure");
    budget("b3-code-walkword", StackDecodeWalk.class, "getWord");
    budget("b3-code-walkunderflow", StackDecodeWalk.class, "getUnderflowFrameNextChunk");
    budget("b3-code-advance", StackDecodeWalk.class, "advanceStackFrameLocation");
    int advanceNews = countOp(StackDecodeWalk.class, "advanceStackFrameLocation", Opcode.NEW);
    checkQuiet("b3-code-advance-nonew", advanceNews == 0,
        "fused advance still constructs " + advanceNews + " objects inline");
    budget("b3-code-finish", StackDecodeWalk.class, "finishAdvance");
    budget("b3-code-small", StackDecodeSmallBitmap.class, "getSmallBitmap");
    int smallNews = countOp(StackDecodeSmallBitmap.class, "getSmallBitmap", Opcode.NEW);
    checkQuiet("b3-code-small-nonew", smallNews == 0,
        "small-bitmap lane still constructs " + smallNews + " objects inline");
    budget("b3-code-large", StackDecodeBitmapPool.class, "getLargeBitmap");
    int largeNews = countOp(StackDecodeBitmapPool.class, "getLargeBitmap", Opcode.NEW);
    checkQuiet("b3-code-large-nonew", largeNews == 0,
        "large-bitmap entry still constructs " + largeNews + " objects inline");
    budget("b3-code-materialize", StackDecodeBitmapPool.class, "materializeBitmap");
    budget("b3-code-bitmapword", StackDecodeBitmapPool.class, "bitmapWord");
    budget("b3-code-cursortop", StackDecodeCursor.class, "top");
    budget("b3-code-cursorresolve", StackDecodeCursor.class, "resolve");
    int cursorNews = countOp(StackDecodeCursor.class, "resolve", Opcode.NEW);
    checkQuiet("b3-code-cursorresolve-nonew", cursorNews == 0,
        "cursor resolve still constructs " + cursorNews + " objects inline");
    budget("b3-code-facade-fields", StackDecodeFacade.class, "getStackFields");
    budget("b3-code-facade-closure", StackDecodeFacade.class, "getStackClosure");
    budget("b3-code-facade-word", StackDecodeFacade.class, "getWord");
    budget("b3-code-facade-underflow", StackDecodeFacade.class, "getUnderflowFrameNextChunk");
    budget("b3-code-facade-advance", StackDecodeFacade.class, "advanceStackFrameLocation");
    budget("b3-code-facade-small", StackDecodeFacade.class, "getSmallBitmap");
    budget("b3-code-facade-itable", StackDecodeFacade.class, "getInfoTableAddrs");
    budget("b3-code-facade-stackimage", StackDecodeFacade.class, "getStackInfoTableAddr");
    budget("b3-code-facade-large", StackDecodeFacade.class, "getLargeBitmap");
    // Zero string-concat in the whole lane: the last invokedynamic is gone.
    Class<?>[] lane = {StackDecodeItbl.class, StackDecodeLayout.class, StackDecodeWalk.class,
        StackDecodeSmallBitmap.class, StackDecodeBitmapPool.class, StackDecodeCursor.class,
        StackDecodeFacade.class};
    String[] hot = {"getInfoTableAddrs", "getStackInfoTableAddr", "lookupImageByKey",
        "resolveFrame", "validateLanes", "locateFrame", "nativeTypeFor", "imageFor",
        "smallLayout", "fields", "chunkWords", "closure", "word", "frameRefAt", "frameAt",
        "frame", "nextChunk", "cursorForChild", "frameWords", "frameStart", "segmentIndex",
        "checkedAdd", "getStackFields", "getStackClosure", "getWord",
        "getUnderflowFrameNextChunk", "advanceStackFrameLocation", "finishAdvance",
        "getSmallBitmap", "getLargeBitmap", "materializeBitmap", "bitmapWord",
        "top", "at", "resolve", "fault", "segmentOf"};
    List<String> offenders = new ArrayList<>();
    for (Class<?> cls : lane) {
      Map<String, List<Integer>> sizes = codeSizes(cls);
      for (String name : hot) {
        if (!sizes.containsKey(name)) {
          continue;
        }
        try {
          int indy = countOp(cls, name, Opcode.INVOKEDYNAMIC);
          if (indy != 0) {
            offenders.add(cls.getSimpleName() + "#" + name + " indy=" + indy);
          }
        } catch (IllegalStateException missing) {
          // Overload-resolved miss: not a hot entry in this class.
        }
      }
    }
    checkQuiet("b3-code-noindy", offenders.isEmpty(), offenders.toString());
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
    StackDecodeCursor topCursor = StackDecodeCursor.top(snapshot);
    StackClone.Segment topSeg = snapshot.segment(snapshot.segmentCount() - 1);
    StackDecodeBitmapPool.getLargeBitmap(big, topSeg, top);
    checkQuiet("b3-pos-large-size", big.w[0] == 59 && big.r[0] instanceof Addr,
        "w0=" + big.w[0] + " r0=" + big.r[0]);
    Addr largeWords = (Addr) big.r[0];
    checkQuiet("b3-pos-large-content",
        largeWords.readInt64OffAt(0) == ((1L << 59) - 1), "first large word mismatch");
    boolean spanExact = false;
    try {
      largeWords.readInt64OffAt(8);
    } catch (IndexOutOfBoundsException expected) {
      spanExact = true;
    }
    checkQuiet("b3-pos-large-spanexact", spanExact, "large span is not end-exact");
    Fiber itblFiber = fiber(32);
    StackDecodeItbl.getInfoTableAddrs(itblFiber, topSeg, wide58At);
    checkQuiet("b3-pos-itbl-pair",
        itblFiber.r[0] instanceof Addr && itblFiber.r[1] instanceof Addr, "pair banks unset");
    StackDecodeItbl.ImagePair pair =
        StackDecodeItbl.lookupImageByKey((Addr) itblFiber.r[1]);
    checkQuiet("b3-pos-itbl-tag", pair != null && pair.nativeTag == StackDecodeItbl.TAG_RET_SMALL
        && ((Addr) itblFiber.r[1]).token == StackDecodeItbl.KEY_OFFSET_BYTES,
        "tag or key shape mismatch");
    Fiber itblFiber2 = fiber(32);
    StackDecodeItbl.getInfoTableAddrs(itblFiber2, topSeg, wide58At);
    checkQuiet("b3-pos-itbl-canonical", itblFiber2.r[0] == itblFiber.r[0]
        && itblFiber2.r[1] == itblFiber.r[1],
        "repeat lookup did not reuse the canonical image");
    Addr structAddr = (Addr) itblFiber.r[0];
    checkQuiet("b3-pos-itbl-miss",
        StackDecodeItbl.lookupImageByKey(structAddr) == null
            && StackDecodeItbl.lookupImageByKey(Addr.pure(16)) == null,
        "struct token or pure profile unexpectedly hits");
    Addr stackItbl = StackDecodeItbl.getStackInfoTableAddr(topSeg);
    checkQuiet("b3-pos-itbl-stack",
        stackItbl != null && stackItbl.token == 0
            && stackItbl.readInt32OffAt(8) == StackDecodeItbl.TAG_STACK,
        "stack image missing");
    StackDecodeLayout.FrameView view58 = StackDecodeLayout.frame(topCursor, wide58At);
    checkQuiet("b3-pos-view-counts",
        view58.wordCount() == 58 && view58.refCount() == 0
            && StackDecodeLayout.frame(topCursor, smallAt).wordCount() == 2
            && StackDecodeLayout.frame(topCursor, smallAt).refCount() == 1,
        "FrameView counts mismatch");

    // 64/65 mixed-bitmap boundaries through the FrameView math.
    Fiber mixed = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    mixed.pushInfo(Stop.frame(0, 1));
    Nop n64 = new Nop("b3-dec-64", 63, 1);
    Object payload64 = new Object();
    push(mixed, n64.self, longs(63, 0x3000L), payload64);
    Nop n65 = new Nop("b3-dec-65", 64, 1);
    Object payload65 = new Object();
    push(mixed, n65.self, longs(64, 0x4000L), payload65);
    StackClone.Snapshot mixedSnap = StackClone.snapshot(mixed);
    StackDecodeLayout.FrameView view65 = StackDecodeLayout.frame(
        StackDecodeCursor.top(mixedSnap), 0);
    long[] bits65 = view65.bitmapWords();
    checkQuiet("b3-pos-view-bitmap65",
        view65.wordCount() + view65.refCount() == 65 && bits65.length == 2
            && bits65[0] == -1L && bits65[1] == 0L,
        "65-slot mixed bitmap boundary");
    StackDecodeLayout.FrameView view64 = StackDecodeLayout.frame(
        StackDecodeCursor.top(mixedSnap), 66);
    long[] bits64 = view64.bitmapWords();
    checkQuiet("b3-pos-view-bitmap64",
        view64.wordCount() + view64.refCount() == 64 && bits64.length == 1
            && bits64[0] == Long.MAX_VALUE,
        "64-slot mixed bitmap boundary");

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

    // Facade equivalence on the same capture.
    Fiber viaFacade = fiber(32);
    Fiber viaHelper = fiber(32);
    StackDecodeFacade.advanceStackFrameLocation(viaFacade, snapshot, 0);
    StackDecodeWalk.advanceStackFrameLocation(viaHelper, snapshot, 0);
    checkQuiet("b3-pos-facade-equiv",
        viaFacade.r[0] == viaHelper.r[0] && viaFacade.w[0] == viaHelper.w[0]
            && viaFacade.w[1] == viaHelper.w[1]
            && StackDecodeFacade.getStackFields(snapshot)
                == StackDecodeWalk.getStackFields(snapshot)
            && StackDecodeFacade.getWord(snapshot, top + 1)
                == StackDecodeWalk.getWord(snapshot, top + 1),
        "facade/helper divergence");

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
    StackDecodeCursor topSpill = StackDecodeCursor.top(spilled);
    StackDecodeCursor lowerDirect =
        StackDecodeLayout.cursorForChild(topSpill, spilled.segment(topSpill.segmentIndex() - 1));
    checkQuiet("b3-pos-underflow-direct",
        lowerDirect.segmentIndex() == topSpill.segmentIndex() - 1
            && lowerDirect.snapshot() == spilled,
        "immediate-lower probe missed");
    Addr stackUpper = StackDecodeFacade.getStackInfoTableAddr(spilled);
    StackDecodeCursor lowerSpill = StackDecodeCursor.at(spilled, 0);
    Addr stackLower = StackDecodeFacade.getStackInfoTableAddr(lowerSpill);
    checkQuiet("b3-pos-stack-canonical", stackUpper == stackLower, "STACK image not shared");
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
        if (sawLink) {
          // Crossing the link re-resolves the target cursor (fresh token,
          // same chunk), so compare structurally, not by token identity.
          Fiber cross = fiber(32);
          StackDecodeWalk.advanceStackFrameLocation(cross, linkCarrier, linkOff);
          sawLink = cross.r[0] instanceof StackDecodeCursor crossed
              && crossed.snapshot() == spilled
              && crossed.segmentIndex() == ((StackDecodeCursor) lower).segmentIndex()
              && cross.w[0] == 0 && cross.w[1] == 1;
        }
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
    checkQuiet("b3-pos-underflow", sawLink, "no underflow link crossed in top chunk");
  }

  // ------------------------------------------------- positive: verification

  private static final String[] VERIFY_CLASSES = {
      "StackDecodeBitmapPool", "StackDecodeCursor", "StackDecodeFacade", "StackDecodeItbl",
      "StackDecodeLayout", "StackDecodeSmallBitmap", "StackDecodeWalk",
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
    String nullSmall = faultOf(() -> StackDecodeSmallBitmap.getSmallBitmap(null, new Object(), 0));
    checkQuiet("b3-neg-null-result",
        "null result fiber".equals(nullSmall), String.valueOf(nullSmall));
    String nullAdvance = faultOf(() -> StackDecodeWalk.advanceStackFrameLocation(null,
        new Object(), 0));
    checkQuiet("b3-neg-null-advance",
        "null result fiber".equals(nullAdvance), String.valueOf(nullAdvance));
    Fiber probe0 = fiber(32);
    String nullItbl = faultOf(
        () -> StackDecodeItbl.getInfoTableAddrs(null, probe0, 0));
    checkQuiet("b3-neg-null-fiber-itable",
        "null fiber".equals(nullItbl), String.valueOf(nullItbl));
    String nullLarge = faultOf(
        () -> StackDecodeBitmapPool.getLargeBitmap(null, probe0, 0));
    checkQuiet("b3-neg-null-fiber-large",
        "null fiber".equals(nullLarge), String.valueOf(nullLarge));

    StackClone.Snapshot snapshot = decodeSnapshot();
    StackClone.Segment seg = snapshot.segment(snapshot.segmentCount() - 1);
    String badResolve = faultOf(() -> StackDecodeCursor.resolve(new Object()));
    checkQuiet("b3-neg-bad-carrier",
        "carrier is not a snapshot or cursor".equals(badResolve), String.valueOf(badResolve));
    String badWalk = faultOf(() -> StackDecodeWalk.getWord(new Object(), 0));
    checkQuiet("b3-neg-bad-walk",
        "carrier is not a snapshot or cursor".equals(badWalk), String.valueOf(badWalk));
    String badStackCarrier =
        faultOf(() -> StackDecodeItbl.getStackInfoTableAddr(snapshot));
    checkQuiet("b3-neg-bad-stack-carrier",
        ("wrong carrier: " + StackClone.Snapshot.class.getName()).equals(badStackCarrier),
        String.valueOf(badStackCarrier));
    String negOff = faultOf(() -> StackDecodeItbl.resolveFrame(seg, -1));
    checkQuiet("b3-neg-negative",
        "negative offset -1".equals(negOff), String.valueOf(negOff));
    String negPayload = faultOf(() -> StackDecodeWalk.getStackClosure(snapshot, -1));
    checkQuiet("b3-neg-negative-payload",
        negPayload != null && negPayload.contains("negative payload offset"),
        String.valueOf(negPayload));
    Fiber advProbe = fiber(32);
    String negAdvance =
        faultOf(() -> StackDecodeWalk.advanceStackFrameLocation(advProbe, snapshot, -7));
    checkQuiet("b3-neg-negative-advance",
        "negative frame offset".equals(negAdvance) && advProbe.r[0] == null
            && advProbe.w[0] == 0 && advProbe.w[1] == 0,
        String.valueOf(negAdvance));
    String mid = faultOf(() -> StackDecodeItbl.resolveFrame(seg, 1));
    checkQuiet("b3-neg-midframe",
        mid != null && mid.contains("mid-frame offset"), String.valueOf(mid));
    Fiber midProbe = fiber(32);
    Object sentinel = new Object();
    midProbe.r[0] = sentinel;
    midProbe.w[0] = 0x1234L;
    midProbe.w[1] = 0x5678L;
    String midAdvance =
        faultOf(() -> StackDecodeWalk.advanceStackFrameLocation(midProbe, snapshot, 1));
    checkQuiet("b3-neg-mid-advance",
        midAdvance != null && midAdvance.contains("not a frame start"),
        String.valueOf(midAdvance));
    checkQuiet("b3-neg-banks-unsullied",
        midProbe.r[0] == sentinel && midProbe.w[0] == 0x1234L && midProbe.w[1] == 0x5678L,
        "mid-frame advance sullied result banks");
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
    String nullInfo = faultOf(() -> StackDecodeItbl.nativeTypeFor(null, 0, 0));
    checkQuiet("b3-neg-null-info",
        "null info".equals(nullInfo), String.valueOf(nullInfo));
    String nonLink = faultOf(
        () -> StackDecodeWalk.getUnderflowFrameNextChunk(snapshot, 0));
    checkQuiet("b3-neg-underflow-nonlink",
        nonLink != null && nonLink.contains("not a linked underflow"), String.valueOf(nonLink));
  }
}
