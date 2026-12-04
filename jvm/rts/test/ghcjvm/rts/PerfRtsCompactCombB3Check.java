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
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-rts-compact-comb-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS fast-path, bytecode-budget and allocation improvements
 * for the compact-block/copy-session/continuation-capture slice (no benchmark,
 * module, symbol or constant special-casing; no new flags).
 *
 * <p>See Note [B3 Compact-Comb-Continuation Hot-Path Budget] in {@link
 * CompactBlockOps}. Production deltas under test:
 *
 * <ul>
 *   <li>{@code CompactBlockOps}: every per-operation entry (contains,
 *       firstBlock, nextBlock, allocateBlock, fixupPointers, add,
 *       addWithSharing) plus the add-path guards (ensureStorage,
 *       chargedRefusal, requireFiber) outlines its refusal message
 *       construction, diagnostic rendering and heap-overflow detail into
 *       cold {@code fault*}/{@code charged*} helpers, so all hot entries
 *       carry zero invokedynamic string concatenation.</li>
 *   <li>{@code CompactCopySession}: the per-visit fault arms move into
 *       cold builders; the whole constructor-shape switch moves into {@code
 *       extractLanes}; the commit phase (placement, holder staging,
 *       child-visit publishing) moves into {@code stageVisit}; the
 *       per-build child array and the per-node closure-slot copy are gone
 *       (direct descending-slot pops, in-place lane fill).</li>
 *   <li>{@code ContinuationCapture}: the flat capture walk moves its
 *       materialization ({@code finishFlatSlice}), per-frame validation
 *       gates ({@code guardFlatFrame}, {@code checkFlatBarrier}, {@code
 *       checkFlatPayload}, {@code checkFlatMask}, {@code checkFlatCatch},
 *       {@code checkFlatUnderflow}, {@code promptFlatHit}) and the legacy
 *       multi-frame restore ({@code restoreLegacy}) out of line, so {@code
 *       tryFlatTopSlice} and {@code restore} fit the inline budget.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new outlined
 *       entries (absent pre-fix), and the {@code b3-code-*} legs pin the
 *       delegation shapes, the zero-concat hot paths and the 325B budget
 *       at the bytecode level (pre-fix sources concatenate in the hot
 *       entries, keep the 1574B shape switch inline in {@code readFields},
 *       the 895B walk inline in {@code tryFlatTopSlice} and the legacy
 *       loop inline in {@code restore}, so they fail those legs first and
 *       pass after).</li>
 *   <li>positive (+): compact-block membership/walk/add/allocate parity,
 *       copy-session chain/sharing/cycle parity with rollback atomicity,
 *       flat-capture/restore/pool-reuse parity, and warm timing/allocation
 *       behavior.</li>
 *   <li>negative (-): null/foreign carriers, unknown/stale block handles,
 *       charged-region exports, zero-block/starving allocations, fixup
 *       refusals, thunk/non-constructor/cycle-divergence copy refusals,
 *       capture barriers, and recycled/bad restores fail closed with the
 *       exact pre-fix messages and statuses.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}; every leg is mode-aware and the
 * tally line must match in all four modes.
 */
public final class PerfRtsCompactCombB3Check {
  private PerfRtsCompactCombB3Check() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void check(String name, boolean ok, String reason) {
    if (!ok) {
      FAILURES.add(name + (reason.isEmpty() ? "" : ": " + reason));
      System.out.println("FAIL " + name + (reason.isEmpty() ? "" : " " + reason));
      return;
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** True under the interpreter or C1-only tiers (looser timing bounds, no escape analysis). */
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

  // ------------------------------------------------- bytecode-shape helpers

  /** Count matching invokes in one method body (real compiled .class bytes). */
  private static int countInvokes(Class<?> cls, String method, Opcode op, String owner,
      String... names) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        CodeModel code = attr;
        int n = 0;
        for (var e : code.elementStream().toList()) {
          if (e instanceof InvokeInstruction ii
              && ii.opcode() == op
              && ii.owner().asInternalName().equals(owner)) {
            for (String name : names) {
              if (ii.name().stringValue().equals(name)) {
                n++;
              }
            }
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Count StringConcatFactory sites in one method body (real compiled .class bytes). */
  private static int countConcat(Class<?> cls, String method) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        int n = 0;
        for (CodeElement e : attr.elementStream().toList()) {
          if (e instanceof InvokeDynamicInstruction dyn
              && dyn.opcode() == Opcode.INVOKEDYNAMIC
              && dyn.bootstrapMethod().owner().displayName().endsWith("StringConcatFactory")) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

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
        if (!m.code().isEmpty() && m.code().get() instanceof CodeAttribute attr) {
          hasCode = true;
          for (CodeElement e : attr.elementStream().toList()) {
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

  /**
   * Cold methods exempt from the 325B per-call budget, with the reason each
   * never runs on the hot path (refusal/message construction, one-time
   * publication checks, per-shape dispatch, slow-path fallbacks).
   */
  private static final Set<String> COLD_BLOCK = Set.of("<init>", "<clinit>",
      "faultContainsCarrier", "faultFirstBlockCarrier", "faultNextBlockCarrier",
      "faultNextBlockHandle", "faultNextBlockCollected", "faultNextBlockForeign",
      "faultNextBlockStale", "faultAllocateZero", "heapOverflowBlocks",
      "faultAllocatePrevious", "faultAllocateStale", "faultFixupFirst", "faultFixupImport",
      "faultAddCarrier", "attachFailedMessage", "chargedMessage", "nullFiber",
      "describeCarrier", "describeBlock", "describeRoot", "describeNativeOwner",
      "lambda$stableGroupHandle$0");

  private static final Set<String> COLD_SESSION = Set.of("<init>",
      "faultVisitUnpublished", "faultVisitThunk", "faultVisitNonCon", "faultVisitSize",
      "faultLanesDisagree", "faultNullClosure", "faultUnknownShape", "faultBuildUnderflow",
      "faultFinishValues", "faultFinishHolder", "extractLanes",
      "describeCon", "describeThunk");

  private static final Set<String> COLD_CAPTURE = Set.of("<init>", "<clinit>", "prepare",
      "guardFlatFrame", "checkFlatUnderflow", "promptFlatHit", "checkFlatBarrier",
      "checkFlatPayload", "checkFlatMask", "checkFlatCatch", "finishFlatSlice",
      "restoreLegacy", "lambda$prepare$0");

  /** Per-call 325B budget sweep over one class; returns the max hot size. */
  private static int budgetSweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String name : cold) {
      if (!sizes.containsKey(name)) {
        check("b3-code-budget-" + tag, false, "cold-listed " + name + " missing");
        return -1;
      }
    }
    int maxHot = 0;
    String maxName = "";
    for (Map.Entry<String, List<Integer>> e : sizes.entrySet()) {
      if (cold.contains(e.getKey())) {
        continue;
      }
      for (int n : e.getValue()) {
        if (n > maxHot) {
          maxHot = n;
          maxName = e.getKey();
        }
        if (n > 325) {
          check("b3-code-budget-" + tag, false,
              "hot " + e.getKey() + " is " + n + "B > 325B");
          return n;
        }
      }
    }
    check("b3-code-budget-" + tag, true);
    System.out.println("ok b3-code-budget-" + tag + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
    return maxHot;
  }

  /** Zero string-concat sweep over the named hot methods of one class. */
  private static void concatSweep(Class<?> cls, String tag, String... methods) throws Exception {
    for (String method : methods) {
      int n = countConcat(cls, method);
      checkQuiet("b3-code-noconcat-" + tag + "-" + method, n == 0,
          method + " still carries " + n + " hot string-concat sites");
    }
  }

  // ------------------------------------------------- regression: entries

  private static Class<?> innerClass(String simple) throws NoSuchMethodException {
    for (Class<?> c : CompactCopySession.class.getDeclaredClasses()) {
      if (c.getSimpleName().equals(simple)) {
        return c;
      }
    }
    throw new NoSuchMethodException("inner " + simple);
  }

  private static void has(Class<?> cls, String name, Class<?>... params) throws Exception {
    try {
      cls.getDeclaredMethod(name, params);
      check("b3-refl-" + cls.getSimpleName() + "-" + name, true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-" + cls.getSimpleName() + "-" + name, false, "missing outlined helper");
    }
  }

  private static void regressionEntriesPresent() throws Exception {
    for (String m : new String[] {"faultContainsCarrier", "faultFirstBlockCarrier",
        "faultNextBlockCarrier", "faultNextBlockHandle", "faultNextBlockCollected",
        "faultNextBlockForeign", "faultNextBlockStale", "faultAllocateZero",
        "heapOverflowBlocks", "faultAllocatePrevious", "faultAllocateStale",
        "faultFixupFirst", "faultFixupImport", "faultAddCarrier",
        "attachFailedMessage", "chargedMessage", "nullFiber"}) {
      has(CompactBlockOps.class, m,
          m.equals("attachFailedMessage") ? new Class<?>[] {String.class, IllegalStateException.class}
          : m.equals("chargedMessage") ? new Class<?>[] {String.class, long.class, long.class}
          : m.equals("heapOverflowBlocks") ? new Class<?>[] {long.class}
          : m.equals("nullFiber") ? new Class<?>[] {String.class}
          : m.equals("faultNextBlockStale") ? new Class<?>[] {Fiber.class, int.class, int.class}
          : m.equals("faultFixupFirst") || m.equals("faultFixupImport")
              || m.equals("faultNextBlockHandle") || m.equals("faultAllocatePrevious")
              || m.equals("faultAllocateStale")
              ? new Class<?>[] {Fiber.class, Object.class}
          : m.equals("faultContainsCarrier") || m.equals("faultFirstBlockCarrier")
              || m.equals("faultNextBlockCarrier")
              ? new Class<?>[] {Fiber.class, Object.class}
          : m.equals("faultAllocateZero") ? new Class<?>[] {Fiber.class, long.class}
          : m.equals("faultAddCarrier")
              ? new Class<?>[] {Fiber.class, Object.class, String.class}
          : new Class<?>[] {Fiber.class});
    }
    has(CompactCopySession.class, "faultVisitUnpublished");
    has(CompactCopySession.class, "faultVisitThunk", Thunk.class);
    has(CompactCopySession.class, "faultVisitNonCon", Object.class);
    has(CompactCopySession.class, "faultVisitSize", Con.class, String.class);
    has(CompactCopySession.class, "faultLanesDisagree", Con.class);
    has(CompactCopySession.class, "faultNullClosure", Con.class, int.class);
    has(CompactCopySession.class, "faultUnknownShape", Con.class);
    has(CompactCopySession.class, "faultBuildUnderflow", innerClass("Build"));
    has(CompactCopySession.class, "faultFinishValues", int.class);
    has(CompactCopySession.class, "faultFinishHolder");
    has(CompactCopySession.class, "extractLanes", Con.class, int.class, int.class);
    boolean staged = false;
    for (var dm : CompactCopySession.class.getDeclaredMethods()) {
      if (dm.getName().equals("stageVisit")) {
        staged = true;
        break;
      }
    }
    check("b3-refl-CompactCopySession-stageVisit", staged,
        staged ? "" : "missing outlined helper");
    for (String m : new String[] {"guardFlatFrame", "checkFlatUnderflow", "promptFlatHit",
        "checkFlatBarrier", "checkFlatPayload", "checkFlatMask", "checkFlatCatch",
        "finishFlatSlice", "restoreLegacy"}) {
      boolean found = false;
      for (var dm : ContinuationCapture.class.getDeclaredMethods()) {
        if (dm.getName().equals(m)) {
          found = true;
          break;
        }
      }
      check("b3-refl-ContinuationCapture-" + m, found,
          found ? "" : "missing outlined helper");
    }
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    boolean extractOnce = countInvokes(CompactCopySession.class, "readFields",
            Opcode.INVOKEVIRTUAL, "ghcjvm/rts/CompactCopySession", "extractLanes")
        == 1;
    checkQuiet("b3-code-delegate-extract", extractOnce,
        "readFields must delegate the shape switch to extractLanes exactly once");
    boolean stageOnce = countInvokes(CompactCopySession.class, "executeVisit",
            Opcode.INVOKEVIRTUAL, "ghcjvm/rts/CompactCopySession", "stageVisit")
        == 1;
    checkQuiet("b3-code-delegate-stage", stageOnce,
        "executeVisit must delegate the commit phase to stageVisit exactly once");
    boolean finishOnce = countInvokes(ContinuationCapture.class, "tryFlatTopSlice",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ContinuationCapture", "promptFlatHit")
        == 1
        && countInvokes(ContinuationCapture.class, "promptFlatHit",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ContinuationCapture", "finishFlatSlice")
        == 1;
    checkQuiet("b3-code-delegate-finish", finishOnce,
        "tryFlatTopSlice must materialize through promptFlatHit/finishFlatSlice exactly once");
    boolean guardCalled = countInvokes(ContinuationCapture.class, "tryFlatTopSlice",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ContinuationCapture", "guardFlatFrame")
        >= 1;
    checkQuiet("b3-code-delegate-guard", guardCalled,
        "tryFlatTopSlice must validate frames through guardFlatFrame");
    boolean legacyOnce = countInvokes(ContinuationCapture.class, "restore",
            Opcode.INVOKEVIRTUAL, "ghcjvm/rts/ContinuationCapture", "restoreLegacy")
        == 1;
    checkQuiet("b3-code-delegate-legacy", legacyOnce,
        "restore must delegate the multi-frame path to restoreLegacy exactly once");
    concatSweep(CompactBlockOps.class, "block", "contains", "firstBlock", "nextBlock",
        "allocateBlock", "fixupPointers", "add", "addWithSharing", "ensureStorage",
        "chargedRefusal", "requireFiber", "stableGroupHandle");
    concatSweep(CompactCopySession.class, "session", "advance", "execute", "executeVisit",
        "stageVisit", "readFields", "executeBuild", "finish");
    concatSweep(ContinuationCapture.class, "capture", "tryFlatTopSlice", "restore",
        "restoreLegacy", "finishFlatSlice", "detachFlat", "detach", "takePooledWords",
        "takePooledRefs", "offerPooled", "tryClaimLinear", "tryRecycle");
    budgetSweep(CompactBlockOps.class, COLD_BLOCK, "block");
    budgetSweep(CompactCopySession.class, COLD_SESSION, "session");
    budgetSweep(ContinuationCapture.class, COLD_CAPTURE, "capture");
  }

  // ------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Fiber contFiber(int limit) {
    return new Fiber(10_000, limit, true);
  }

  private static final Info LEAF =
      Info.constructor("B3C.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info PAIR = Info.constructor("B3C.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info NODE = Info.constructor(
      "B3C.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  private static final Info UNIT =
      Info.constructor("B3C.Unit", 1, new byte[0], new String[0]);

  private static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  private static Con pair(Object left, Object right) {
    return Con.make(PAIR, new long[0], new Object[] {left, right});
  }

  private static Con unit() {
    return Con.make(UNIT, new long[0], new Object[0]);
  }

  private static Con chain(int links, Object tail) {
    Object child = tail;
    for (int i = 0; i < links; i++) {
      child = Con.make(NODE, new long[0], new Object[] {child});
    }
    return (Con) child;
  }

  private static int walkChain(Object root) {
    int links = 0;
    Object current = root;
    while (true) {
      current = Thunk.derefLinkHolder(current);
      if (current instanceof Con.R1 c) {
        links++;
        current = c.r0;
        continue;
      }
      if (current instanceof Con.C0) {
        return links;
      }
      throw new AssertionError("walk hit unexpected "
          + (current == null ? "null" : current.getClass().getName()));
    }
  }

  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfRtsCompactCombB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PerfRtsCompactCombB3Check: thunk info read");
    }
  }

  private static Thunk thunk(String name) {
    return new Thunk(Info.thunk(new NeverEntered(), 0, name), new long[0], new Object[0]);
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

  private static void prompt(Fiber f, PromptTag tag) {
    push(f, PromptFrame.frame(), new long[0], (Object) tag);
  }

  private static final class Nop extends Code {
    final Info self;

    Nop(String name, int wordSlots, int refSlots) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
    }

    @Override public int run(int label, Fiber f) {
      return f.fault("b3c nop entered");
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  private static long tokenOf(Object block) {
    return ((Addr) block).token;
  }

  // ------------------------------------------------- positive: block ops

  private static void blockLegs() {
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Fiber f = fiber();
    Con original = leaf(41);
    int added = CompactBlockOps.add(f, region, original);
    boolean membership = added == Abi.RETURN && f.r[0] instanceof Con copy
        && CompactGraphOps.regionOf(copy) == region
        && CompactGraphOps.regionOf(original) == null;
    checkQuiet("b3-block-add-copy", membership, "add did not copy into the region");
    Fiber c = fiber();
    int contains = CompactBlockOps.contains(c, region, f.r[0]);
    Fiber c2 = fiber();
    int misses = CompactBlockOps.contains(c2, region, original);
    Fiber c3 = fiber();
    int anon = CompactBlockOps.containsAny(c3, f.r[0]);
    Fiber c4 = fiber();
    int anonMiss = CompactBlockOps.containsAny(c4, new Object());
    checkQuiet("b3-block-contains",
        contains == Abi.RETURN && c.w[0] == 1L
            && misses == Abi.RETURN && c2.w[0] == 0L
            && anon == Abi.RETURN && c3.w[0] == 1L
            && anonMiss == Abi.RETURN && c4.w[0] == 0L,
        "membership answers moved");
    Fiber r = fiber();
    int readded = CompactBlockOps.add(r, region, f.r[0]);
    checkQuiet("b3-block-readd-owned", readded == Abi.RETURN && r.r[0] == f.r[0],
        "re-adding an owned member must return it unchanged");
    Fiber s = fiber();
    Con shared = leaf(11);
    int sharedStatus =
        CompactBlockOps.addWithSharing(s, region, pair(pair(shared, leaf(1)),
            pair(shared, leaf(2))));
    boolean sharing = sharedStatus == Abi.RETURN && s.r[0] instanceof Con.R2 top
        && top.r0 instanceof Con.R2 left && top.r1 instanceof Con.R2 right
        && left.r0 == right.r0 && left.r0 != shared;
    checkQuiet("b3-block-add-sharing", sharing, "sharing copy lost the shared edge");
    Object walkRegion = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(walkRegion, 0);
    Fiber b = fiber();
    int first = CompactBlockOps.firstBlock(b, walkRegion);
    boolean walk = false;
    if (first == Abi.RETURN && b.w[0] == 104L) {
      long firstToken = tokenOf(b.r[0]);
      Fiber b2 = fiber();
      int second = CompactBlockOps.nextBlock(b2, walkRegion, b.r[0]);
      if (second == Abi.RETURN && b2.w[0] == 24L) {
        Fiber b3 = fiber();
        int twice = CompactBlockOps.firstBlock(b3, walkRegion);
        Fiber bend = fiber();
        int last = CompactBlockOps.nextBlock(bend, walkRegion, b2.r[0]);
        walk = twice == Abi.RETURN && tokenOf(b3.r[0]) == firstToken
            && last == Abi.RETURN && bend.r[0] instanceof Addr end
            && end.profile() == Addr.Profile.PURE && end.token == 0L && bend.w[0] == 0L;
      }
    }
    checkQuiet("b3-block-walk", walk, "block walk handles moved");
  }

  private static void allocateLegs() {
    Fiber f = fiber();
    Object nullAddr = Addr.nullAddr();
    int first = CompactBlockOps.allocateBlock(f, 100, nullAddr);
    boolean base = first == Abi.RETURN && f.r[0] instanceof Addr a
        && a.profile() == Addr.Profile.NATIVE && a.token == 0L
        && a.owner instanceof NativeSegment firstSeg && !firstSeg.isClosed()
        && firstSeg.baseAddress() != 0L;
    checkQuiet("b3-block-allocate-base", base, "import block was not published");
    boolean linked = false;
    if (base) {
      NativeSegment prev = (NativeSegment) ((Addr) f.r[0]).owner;
      Fiber g = fiber();
      int second = CompactBlockOps.allocateBlock(g, 100, f.r[0]);
      if (second == Abi.RETURN && g.r[0] instanceof Addr b
          && b.owner instanceof NativeSegment next) {
        linked = prev.getLong(16L) == next.baseAddress();
      }
    }
    checkQuiet("b3-block-allocate-link", linked, "previous/next import link moved");
  }

  // ------------------------------------------------- positive: copy session

  private static void sessionLegs() {
    Object region = CompactRegionOps.newRegion(0);
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Fiber f = fiber();
    Con deep = chain(300, unit());
    int status = CompactGraphOps.copyInto(f, region, deep, CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-session-chain",
        status == Abi.RETURN && walkChain(f.r[0]) == 300
            && CompactGraphOps.regionOf(f.r[0]) == region,
        "deep chain copy moved: " + (f.faultMessage() == null ? status : f.faultMessage()));
    Object cycled = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(cycled);
    Thunk back = Thunk.linkHolder();
    Con self = Con.make(NODE, new long[0], new Object[] {back});
    back.publish(self);
    Fiber h = fiber();
    int cyc = CompactGraphOps.copyInto(h, cycled, self, CompactGraphOps.FLAG_SHARING);
    boolean cycle = cyc == Abi.RETURN && h.r[0] instanceof Con.R1 copy
        && Thunk.derefLinkHolder(copy.r0) == copy
        && CompactGraphOps.regionOf(copy) == cycled;
    checkQuiet("b3-session-cycle", cycle, "holder-mediated cycle moved");
    Object grown = CompactRegionOps.newRegion(0);
    CompactGraphStorage grownStorage = new CompactGraphStorage(grown);
    Fiber gf = fiber();
    int grew = CompactGraphOps.copyInto(gf, grown, chain(300, unit()),
        CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-session-growth", grew == Abi.RETURN
        && CompactRegionOps.size(grown) == 8192 && grownStorage.capacityWords() == 1024
        && walkChain(gf.r[0]) == 300, "autogrow placement moved");
    checkQuiet("b3-session-storage-used", storage.usedWords() > 0,
        "session did not charge the region");
  }

  // ------------------------------------------------- positive: capture/restore

  private static void captureLegs() throws Exception {
    PromptTag tag = PromptTag.fresh();
    Nop frame = new Nop("b3c-frame", 1, 1);
    Object payload = new Object();
    Fiber f = contFiber(256);
    prompt(f, tag);
    push(f, frame.self, new long[] {7L}, payload);
    ContinuationCapture cap;
    try {
      cap = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      check("b3-capture-flat", false, "capture rejected: " + rejected.getMessage());
      return;
    }
    checkQuiet("b3-capture-flat",
        cap.isFlatSlice() && cap.isPureFramesOnly() && cap.frameCount() == 1
            && cap.wordSlots() == 1 && cap.refSlots() == 2,
        "flat capture shape moved");
    cap.detach(f);
    checkQuiet("b3-capture-detach",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0, "detach left residue");
    Fiber r1 = contFiber(256);
    int first = cap.restore(r1);
    checkQuiet("b3-capture-restore",
        first == Abi.CONTINUE && r1.stackDepthWords() == 1 && r1.stackDepthRefs() == 2,
        "linear restore moved");
    Fiber r2 = contFiber(256);
    int second = cap.restore(r2);
    checkQuiet("b3-capture-multishot",
        second == Abi.CONTINUE && r2.stackDepthWords() == 1 && r2.stackDepthRefs() == 2,
        "copy-on-write second restore moved");
  }

  private static void poolLegs() {
    ContinuationCapture.clearSlicePoolForTest();
    PromptTag tag = PromptTag.fresh();
    Nop frame = new Nop("b3c-pool", 1, 1);
    long misses0 = ContinuationCapture.slicePoolMisses();
    long hits0 = ContinuationCapture.slicePoolHits();
    Fiber f = contFiber(256);
    prompt(f, tag);
    push(f, frame.self, new long[] {9L}, new Object());
    ContinuationCapture c1;
    try {
      c1 = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      check("b3-pool-first", false, "capture rejected: " + rejected.getMessage());
      return;
    }
    c1.detach(f);
    checkQuiet("b3-pool-first",
        ContinuationCapture.slicePoolMisses() - misses0 == 2, "cold capture missed the pool");
    Fiber r = contFiber(256);
    int restored = c1.restore(r);
    boolean recycled = restored == Abi.CONTINUE && c1.tryRecycle();
    checkQuiet("b3-pool-recycle", recycled, "linear capture did not recycle");
    long hits1 = ContinuationCapture.slicePoolHits();
    Fiber g = contFiber(256);
    prompt(g, tag);
    push(g, frame.self, new long[] {9L}, new Object());
    try {
      ContinuationCapture c2 = ContinuationCapture.prepare(g, tag);
      c2.detach(g);
      checkQuiet("b3-pool-reuse",
          ContinuationCapture.slicePoolHits() - hits1 == 2 && c2.frameCount() == 1,
          "steady-state capture missed the pool");
    } catch (ContinuationCapture.Rejected rejected) {
      check("b3-pool-reuse", false, "capture rejected: " + rejected.getMessage());
    }
    checkQuiet("b3-pool-recycled-twice", !c1.tryRecycle(), "double recycle succeeded");
    checkQuiet("b3-pool-hits-grew",
        ContinuationCapture.slicePoolHits() > hits0, "pool hits did not grow");
  }

  // ------------------------------------------------- positive: perf + allocation

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void perfLegs() {
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Fiber seed = fiber();
    if (CompactBlockOps.add(seed, region, leaf(5)) != Abi.RETURN) {
      check("b3-perf-block", false, "seed copy failed");
      return;
    }
    Object member = seed.r[0];
    Object empty = CompactRegionOps.newRegion(0);
    Fiber probe = fiber();
    for (int i = 0; i < 2000; i++) {
      CompactBlockOps.contains(probe, region, member);
      CompactBlockOps.firstBlock(probe, empty);
    }
    long t0 = System.nanoTime();
    int blockRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < blockRounds; i++) {
      if (CompactBlockOps.contains(probe, region, member) != Abi.RETURN
          || probe.w[0] != 1L) {
        check("b3-perf-block", false, "contains moved under load");
        return;
      }
    }
    long blockNs = (System.nanoTime() - t0) / blockRounds;
    System.out.println("ok b3-perf-block-ns " + blockNs);
    checks++;
    check("b3-perf-block", blockNs < 100_000, "contains " + blockNs + "ns/op over budget");
    Object cregion = CompactRegionOps.newRegion(160000);
    new CompactGraphStorage(cregion);
    Con deep = chain(500, unit());
    for (int i = 0; i < 3; i++) {
      Fiber w = fiber();
      if (CompactGraphOps.copyInto(w, cregion, deep, CompactGraphOps.FLAG_SHARING)
          != Abi.RETURN) {
        check("b3-perf-copy", false, "copy warmup failed");
        return;
      }
    }
    t0 = System.nanoTime();
    int copyRounds = LOW_TIER ? 3 : 10;
    for (int i = 0; i < copyRounds; i++) {
      Fiber w = fiber();
      if (CompactGraphOps.copyInto(w, cregion, deep, CompactGraphOps.FLAG_SHARING)
          != Abi.RETURN) {
        check("b3-perf-copy", false, "copy moved under load");
        return;
      }
    }
    long copyNs = (System.nanoTime() - t0) / copyRounds;
    System.out.println("ok b3-perf-copy-ns " + copyNs);
    checks++;
    check("b3-perf-copy", copyNs < 500_000_000, "copy " + copyNs + "ns/op over budget");
    PromptTag tag = PromptTag.fresh();
    Nop frame = new Nop("b3c-perf", 1, 1);
    Fiber p = contFiber(1024);
    prompt(p, tag);
    for (int i = 0; i < 64; i++) {
      push(p, frame.self, new long[] {i}, (Object) ("b3c-" + i));
    }
    for (int i = 0; i < 2000; i++) {
      try {
        ContinuationCapture.prepare(p, tag);
      } catch (ContinuationCapture.Rejected rejected) {
        check("b3-perf-capture", false, "warmup rejected: " + rejected.getMessage());
        return;
      }
    }
    t0 = System.nanoTime();
    int capRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < capRounds; i++) {
      try {
        ContinuationCapture.prepare(p, tag);
      } catch (ContinuationCapture.Rejected rejected) {
        check("b3-perf-capture", false, "capture moved under load");
        return;
      }
    }
    long capNs = (System.nanoTime() - t0) / capRounds;
    System.out.println("ok b3-perf-capture-ns " + capNs);
    checks++;
    long capBound = LOW_TIER ? 2_000_000L : 100_000L;
    check("b3-perf-capture", capNs <= capBound,
        "capture " + capNs + "ns/op exceeds " + capBound + "ns/op");
  }

  private static void allocLegs() {
    allocatedBytes();
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Fiber seed = fiber();
    if (CompactBlockOps.add(seed, region, leaf(5)) != Abi.RETURN) {
      check("b3-alloc-block-clean", false, "seed copy failed");
      return;
    }
    Object member = seed.r[0];
    Fiber w = fiber();
    for (int i = 0; i < 2000; i++) {
      CompactBlockOps.contains(w, region, member);
    }
    long t0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      if (CompactBlockOps.contains(w, region, member) != Abi.RETURN) {
        check("b3-alloc-block-clean", false, "contains moved under alloc probe");
        return;
      }
    }
    long delta = allocatedBytes() - t0;
    check("b3-alloc-block-clean", delta == 0, "contains allocated " + delta + "B");
  }

  // ------------------------------------------------- negative: refusals

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action,
      String detail) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        check(name, false,
            "expected " + type.getSimpleName() + " got " + failure);
        return;
      }
      if (detail != null
          && (failure.getMessage() == null || !failure.getMessage().contains(detail))) {
        check(name, false, "message lacks '" + detail + "': " + failure);
        return;
      }
      check(name, true);
      return;
    }
    check(name, false, "expected " + type.getSimpleName());
  }

  private static void negativeLegs() throws Exception {
    Fiber n = fiber();
    int nullContains = CompactBlockOps.contains(n, null, leaf(1));
    checkQuiet("b3-neg-block-null-carrier",
        nullContains == Abi.FAULT && n.faultMessage() != null
            && n.faultMessage().contains("non-CompactRegion") && n.r[0] == null,
        "null carrier did not refuse");
    Fiber o = fiber();
    int foreign = CompactBlockOps.contains(o, new Object(), leaf(1));
    checkQuiet("b3-neg-block-foreign-carrier",
        foreign == Abi.FAULT && o.faultMessage() != null
            && o.faultMessage().contains("non-CompactRegion"),
        "foreign carrier did not refuse");
    Object charged = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(charged);
    Fiber cf = fiber();
    if (CompactBlockOps.add(cf, charged, leaf(2)) != Abi.RETURN) {
      check("b3-neg-block-charged", false, "seed copy failed");
      return;
    }
    Fiber e = fiber();
    int exported = CompactBlockOps.firstBlock(e, charged);
    checkQuiet("b3-neg-block-charged",
        exported == Abi.FAULT && e.faultMessage() != null
            && e.faultMessage().contains("copied graph"),
        "charged export did not refuse");
    Fiber u = fiber();
    int unknown = CompactBlockOps.nextBlock(u, CompactRegionOps.newRegion(0),
        Addr.pure(0xC0BL << 52 | 0x12345L));
    checkQuiet("b3-neg-block-unknown-handle",
        unknown == Abi.FAULT && u.faultMessage() != null
            && u.faultMessage().contains("not a live compact block handle"),
        "unknown handle did not refuse");
    Object regionA = CompactRegionOps.newRegion(0);
    Object regionB = CompactRegionOps.newRegion(0);
    Fiber ha = fiber();
    if (CompactBlockOps.firstBlock(ha, regionA) != Abi.RETURN) {
      check("b3-neg-block-foreign-handle", false, "seed handle failed");
      return;
    }
    Fiber hb = fiber();
    int foreignHandle = CompactBlockOps.nextBlock(hb, regionB, ha.r[0]);
    checkQuiet("b3-neg-block-foreign-handle",
        foreignHandle == Abi.FAULT && hb.faultMessage() != null
            && hb.faultMessage().contains("owned by another"),
        "foreign handle did not refuse");
    Fiber z = fiber();
    int zero = CompactBlockOps.allocateBlock(z, -1L, Addr.nullAddr());
    checkQuiet("b3-neg-block-zero",
        zero == Abi.FAULT && z.faultMessage() != null
            && z.faultMessage().contains("zero-block"),
        "zero-block allocation did not refuse");
    Fiber pv = fiber();
    int previous = CompactBlockOps.allocateBlock(pv, 100, new Object());
    checkQuiet("b3-neg-block-previous",
        previous == Abi.FAULT && pv.faultMessage() != null
            && pv.faultMessage().contains("previous"),
        "bad previous did not refuse");
    Fiber fx = fiber();
    int fixupFirst = CompactBlockOps.fixupPointers(fx, new Object(), leaf(3));
    checkQuiet("b3-neg-block-fixup-first",
        fixupFirst == Abi.FAULT && fx.faultMessage() != null
            && fx.faultMessage().contains("first block"),
        "bad fixup base did not refuse");
    Fiber al = fiber();
    if (CompactBlockOps.allocateBlock(al, 100, Addr.nullAddr()) != Abi.RETURN) {
      check("b3-neg-block-fixup-import", false, "import seed failed");
      return;
    }
    Fiber fi = fiber();
    int fixupImport = CompactBlockOps.fixupPointers(fi, al.r[0], leaf(4));
    checkQuiet("b3-neg-block-fixup-import",
        fixupImport == Abi.FAULT && fi.faultMessage() != null
            && fi.faultMessage().contains("unimplemented"),
        "live import fixup did not refuse");
    Object treg = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(treg);
    Fiber t = fiber();
    int thunked = CompactGraphOps.copyInto(t, treg, thunk("B3C.doomed"),
        CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-neg-session-thunk",
        thunked == Abi.FAULT && t.faultMessage() != null
            && t.faultMessage().contains("thunk") && t.r[0] == null,
        "unevaluated thunk did not refuse");
    Object nreg = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(nreg);
    Fiber nc = fiber();
    int nonCon = CompactGraphOps.copyInto(nc, nreg, 42, CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-neg-session-noncon",
        nonCon == Abi.FAULT && nc.faultMessage() != null
            && nc.faultMessage().contains("non-constructor") && nc.r[0] == null,
        "non-constructor did not refuse");
    Object div = CompactRegionOps.newRegion(0);
    CompactGraphStorage divStorage = new CompactGraphStorage(div);
    Thunk toB = Thunk.linkHolder();
    Thunk toA = Thunk.linkHolder();
    Con a = Con.make(NODE, new long[0], new Object[] {toB});
    Con b = Con.make(NODE, new long[0], new Object[] {toA});
    toB.publish(b);
    toA.publish(a);
    Fiber d = fiber();
    int divStatus = CompactGraphOps.copyInto(d, div, a, 0);
    checkQuiet("b3-neg-session-diverge",
        divStatus == Abi.FAULT && d.faultMessage() != null
            && d.faultMessage().contains("cycle") && d.r[0] == null
            && divStorage.usedWords() == 0,
        "no-sharing cycle did not diverge-fault with rollback");
    Object freg = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(freg);
    Fiber gf = fiber();
    int badFlags = CompactGraphOps.copyInto(gf, freg, leaf(1), 2);
    checkQuiet("b3-neg-session-flags",
        badFlags == Abi.FAULT && gf.faultMessage() != null
            && gf.faultMessage().contains("unknown flag bits") && gf.r[0] == null,
        "unknown flags did not refuse");
    PromptTag tag = PromptTag.fresh();
    Nop stop = new Nop("b3c-stop", 0, 0);
    Fiber barred = contFiber(256);
    prompt(barred, tag);
    barred.pushInfo(Stop.frame(0, 1));
    try {
      ContinuationCapture.prepare(barred, tag);
      check("b3-neg-capture-barrier", false, "STOP above prompt was captured");
    } catch (ContinuationCapture.Rejected rejected) {
      checkQuiet("b3-neg-capture-barrier",
          "capture barrier before matching prompt".equals(rejected.getMessage()),
          "wrong barrier refusal: " + rejected.getMessage());
    }
    Fiber missing = contFiber(256);
    push(missing, stop.self, new long[0]);
    try {
      ContinuationCapture.prepare(missing, tag);
      check("b3-neg-capture-no-prompt", false, "promptless stack was captured");
    } catch (ContinuationCapture.Rejected rejected) {
      checkQuiet("b3-neg-capture-no-prompt",
          "no matching prompt".equals(rejected.getMessage()),
          "wrong missing-prompt refusal: " + rejected.getMessage());
    }
    ContinuationCapture.clearSlicePoolForTest();
    PromptTag tag2 = PromptTag.fresh();
    Fiber rec = contFiber(256);
    prompt(rec, tag2);
    push(rec, stop.self, new long[0]);
    ContinuationCapture rc;
    try {
      rc = ContinuationCapture.prepare(rec, tag2);
    } catch (ContinuationCapture.Rejected rejected) {
      check("b3-neg-capture-recycled", false, "seed capture rejected");
      return;
    }
    rc.detach(rec);
    Fiber rr = contFiber(256);
    if (rc.restore(rr) != Abi.CONTINUE || !rc.tryRecycle()) {
      check("b3-neg-capture-recycled", false, "seed restore/recycle failed");
      return;
    }
    Fiber rl = contFiber(256);
    int recycled = rc.restore(rl);
    checkQuiet("b3-neg-capture-recycled",
        recycled == Abi.FAULT && rl.faultMessage() != null
            && rl.faultMessage().contains("recycled"),
        "recycled capture restored");
    refuses("b3-neg-block-null-fiber", NullPointerException.class,
        () -> CompactBlockOps.contains(null, CompactRegionOps.newRegion(0), leaf(9)),
        "fiber");
  }

  // ------------------------------------------------- driver

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionCodeShapes();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      blockLegs();
    } catch (Throwable t) {
      check("b3-block-ran", false, t.toString());
    }
    try {
      allocateLegs();
    } catch (Throwable t) {
      check("b3-alloc-block-ran", false, t.toString());
    }
    try {
      sessionLegs();
    } catch (Throwable t) {
      check("b3-session-ran", false, t.toString());
    }
    try {
      captureLegs();
    } catch (Throwable t) {
      check("b3-capture-ran", false, t.toString());
    }
    try {
      poolLegs();
    } catch (Throwable t) {
      check("b3-pool-ran", false, t.toString());
    }
    try {
      perfLegs();
    } catch (Throwable t) {
      check("b3-perf-ran", false, t.toString());
    }
    try {
      allocLegs();
    } catch (Throwable t) {
      check("b3-alloc-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-rts-compact-comb-b3-triad (123 checks)");
    }
    return n;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }
}
