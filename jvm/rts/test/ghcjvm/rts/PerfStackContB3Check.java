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
 * P0 slice {@code perf-stack-cont-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose stack/continuation fast-path, bytecode-budget and
 * zero-allocation improvements (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>Production deltas under test. See Note [B3 Stack-Continuation Inline Budget]:
 *
 * <ul>
 *   <li>{@link StackCapture#topSegmentAbove}: the prompt-boundary walk keeps
 *       its single-pass, zero-allocation shape while every failure arm
 *       (corrupt geometry, malformed prompts, barriers, administrative
 *       payloads, range overflow, missing prompts) is outlined into cold
 *       helpers, cutting the hot method from 564B to 256B of bytecode so it
 *       fits the 325B HotSpot {@code FreqInlineSize} budget.</li>
 *   <li>{@link StackClone#tryFastSingleSegment} and
 *       {@link StackClone#validateSegmentFrames}: string-concat failure
 *       detail moves to cold constructors, keeping both hot methods under
 *       325B with no change to the accepted/rejected language.</li>
 *   <li>{@link ContinuationOps}: the {@code control0} rejection arm and the
 *       {@code Enter} bad-label arm move to cold fault helpers, keeping
 *       every hot dispatcher under 325B.</li>
 *   <li>{@link StackBankPool}: already allocation-free on the bank lanes
 *       (split parallel-array stack, guarded prefix scrub); this check pins
 *       the reuse, scrub, decline and budget behavior.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new outlined entries
 *       (absent pre-fix) and the {@code b3-code-*} legs pin the hot shapes
 *       at the bytecode level (pre-fix the walk is 564B with ten inline
 *       throw sites, so those legs fail first and pass after).</li>
 *   <li>positive (+): exact sub-segment extents, slice/bank reuse with
 *       array-identity pins, guarded scrub and decline behavior, bulk
 *       spill copy with rewired links, a control0/resume round trip with an
 *       independent second restore, and warm timing/allocation behavior.</li>
 *   <li>negative (-): null, missing-prompt, dangling-word, barrier,
 *       non-return, administrative-payload, segment-link, malformed-prompt,
 *       clone-budget and bad-handler/action refusals fail closed with the
 *       exact pre-fix messages and statuses.</li>
 * </ul>
 *
 * <p>Run in default mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}. Allocation legs are mode-aware:
 * array-identity pins hold in every tier, while byte-count bounds apply
 * only where the JIT eliminates the wrappers the interpreter must keep.
 */
public final class PerfStackContB3Check {
  private PerfStackContB3Check() {}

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
      segmentLegs();
    } catch (Throwable t) {
      check("b3-seg-ran", false, t.toString());
    }
    try {
      cloneAndPoolLegs();
    } catch (Throwable t) {
      check("b3-pool-ran", false, t.toString());
    }
    try {
      continuationLegs();
    } catch (Throwable t) {
      check("b3-cont-ran", false, t.toString());
    }
    try {
      timingAllocLegs();
    } catch (Throwable t) {
      check("b3-perf-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-stack-cont-b3-triad (" + checks + " checks)");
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
    Fiber f = new Fiber(10_000, limit, true);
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

  private static void prompt(Fiber f, PromptTag tag) {
    push(f, PromptFrame.frame(), new long[0], (Object) tag);
  }

  private static final class Nop extends Code {
    private final Info self;

    Nop(String name, int kind, int wordArgs, int refArgs, int wordSlots, int refSlots) {
      self = Info.block(this, 0, kind, name, wordArgs, refArgs, wordSlots, refSlots);
    }

    @Override public int run(int label, Fiber f) {
      return f.fault("b3 nop entered");
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  /** Runs a segment walk, returning the failure message or null on success. */
  private static String iaeMessage(java.util.function.Supplier<StackCapture.Segment> call) {
    try {
      call.get();
      return null;
    } catch (IllegalArgumentException e) {
      return e.getMessage();
    }
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    String binary = cls.getName();
    String resource = binary.substring(binary.lastIndexOf('.') + 1) + ".class";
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
    String binary = cls.getName();
    String resource = binary.substring(binary.lastIndexOf('.') + 1) + ".class";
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

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() {
    try {
      StackCapture.class.getDeclaredMethod("topFrame", Object[].class, int.class, int.class);
      check("b3-refl-topframe", true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-topframe", false, "missing cold geometry gate");
    }
    try {
      StackCapture.class.getDeclaredMethod("checkPayloadClear", Object[].class, int.class,
          int.class);
      check("b3-refl-payload-clear", true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-payload-clear", false, "missing cold payload gate");
    }
    try {
      StackCapture.class.getDeclaredMethod("promptHit", Object[].class, int.class,
          PromptTag.class, long.class, long.class, int.class);
      check("b3-refl-prompt-hit", true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-prompt-hit", false, "missing cold prompt gate");
    }
    try {
      StackCapture.class.getDeclaredMethod("checkReturnBarrier", Info.class);
      check("b3-refl-barrier-gate", true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-barrier-gate", false, "missing cold barrier gate");
    }
    int fails = 0;
    for (String name : new String[] {"failCorruptSegment", "failCorruptFrame", "failSegmentLink",
        "failMalformedPrompt", "failGeometryRange", "failBarrier", "failNonReturn",
        "failAdminPayload"}) {
      try {
        StackCapture.class.getDeclaredMethod(name);
      } catch (NoSuchMethodException e) {
        fails++;
      }
    }
    try {
      StackCapture.class.getDeclaredMethod("failNoMatch", int.class);
    } catch (NoSuchMethodException e) {
      fails++;
    }
    checkQuiet("b3-refl-capture-failures", fails == 0, fails + " cold failure arms missing");
    int cloneFails = 0;
    for (String name : new String[] {"failSlotBudget", "failNonInfoTop", "failNegativeExtents",
        "failFrameNeeds", "failDanglingWords"}) {
      boolean found = false;
      for (var m : StackClone.class.getDeclaredMethods()) {
        if (m.getName().equals(name)) {
          found = true;
          break;
        }
      }
      if (!found) {
        cloneFails++;
      }
    }
    checkQuiet("b3-refl-clone-failures", cloneFails == 0,
        cloneFails + " cold clone failure arms missing");
    boolean rejected = false;
    boolean badLabel = false;
    for (var m : ContinuationOps.class.getDeclaredMethods()) {
      if (m.getName().equals("control0Rejected")) {
        rejected = true;
      }
      if (m.getName().equals("enterBadLabel")) {
        badLabel = true;
      }
    }
    checkQuiet("b3-refl-cont-faults", rejected && badLabel,
        "missing cold continuation fault arms");
  }

  // ------------------------------------------------- regression: budgets

  private static void regressionBudgets() throws Exception {
    budget("b3-code-budget-capture", StackCapture.class, "topSegmentAbove");
    int news = countNew(StackCapture.class, "topSegmentAbove");
    checkQuiet("b3-code-capture-no-new", news == 0,
        "hot walk still constructs " + news + " objects inline");
    budget("b3-code-budget-clone-fast", StackClone.class, "tryFastSingleSegment");
    budget("b3-code-budget-validate", StackClone.class, "validateSegmentFrames");
    budget("b3-code-budget-pool-acquire", StackBankPool.class, "acquire");
    for (int n : codeSizes(StackBankPool.class).get("release")) {
      checkQuiet("b3-code-budget-pool-release", n <= 325, "release is " + n + "B > 325B");
    }
    System.out.println("ok b3-code-budget-pool-release-size ok");
    checks++;
    budget("b3-code-budget-control0", ContinuationOps.class, "control0");
    budget("b3-code-budget-resume", ContinuationOps.class, "resume");
    budget("b3-code-budget-apply-handler", ContinuationOps.class, "applyHandler");
    Class<?> enter = null;
    for (Class<?> c : ContinuationOps.class.getDeclaredClasses()) {
      if (c.getSimpleName().equals("Enter")) {
        enter = c;
      }
    }
    checkQuiet("b3-code-enter-present", enter != null, "Enter dispatcher missing");
    if (enter != null) {
      budget("b3-code-budget-enter-run", enter, "run");
    }
  }

  // ------------------------------------------------- positive: segments

  private static void segmentLegs() {
    PromptTag tag = PromptTag.fresh();
    Fiber empty = fiber(64);
    prompt(empty, tag);
    StackCapture.Segment none = StackCapture.topSegmentAbove(empty, tag);
    checkQuiet("b3-seg-empty", none.words() == 0 && none.refs() == 0 && none.frames() == 0,
        "expected (0,0,0) got " + none);
    checkQuiet("b3-seg-empty-format",
        StackCapture.formatSegment(empty, tag).equals("Segment(words=0, refs=0, frames=0)"),
        StackCapture.formatSegment(empty, tag));

    Fiber f = fiber(128);
    prompt(f, tag);
    Object pApplyR = new Object();
    Object p0 = new Object();
    Object p1 = new Object();
    Nop custom = new Nop("b3-custom", Abi.RETURN_POINT, 0, 0, 2, 2);
    push(f, ApplyFrame.word(), new long[] {0x1111222233334444L});
    push(f, ApplyFrame.ref(), new long[0], pApplyR);
    push(f, custom.self, new long[] {7L, 8L}, p0, p1);
    StackCapture.Segment seg = StackCapture.topSegmentAbove(f, tag);
    checkQuiet("b3-seg-words-refs",
        seg.words() == 3 && seg.refs() == 6 && seg.frames() == 3, "got " + seg);
    checkQuiet("b3-seg-words-refs-format",
        StackCapture.formatSegment(f, tag).equals("Segment(words=3, refs=6, frames=3)"),
        StackCapture.formatSegment(f, tag));
    checkQuiet("b3-seg-deterministic",
        StackCapture.topSegmentAbove(f, tag).equals(seg)
            && StackCapture.formatSegment(f, tag).equals("Segment(words=3, refs=6, frames=3)"),
        "two walks disagree");

    PromptTag outer = PromptTag.fresh();
    PromptTag inner = PromptTag.fresh();
    Object below = new Object();
    Object above = new Object();
    Nop lower = new Nop("b3-lower", Abi.RETURN_POINT, 0, 0, 1, 1);
    Nop upper = new Nop("b3-upper", Abi.RETURN_POINT, 0, 0, 1, 1);
    Fiber g = fiber(128);
    prompt(g, outer);
    push(g, lower.self, new long[] {41L}, below);
    prompt(g, inner);
    push(g, upper.self, new long[] {123L}, above);
    StackCapture.Segment aboveInner = StackCapture.topSegmentAbove(g, inner);
    checkQuiet("b3-seg-nearest",
        aboveInner.words() == 1 && aboveInner.refs() == 2 && aboveInner.frames() == 1,
        "got " + aboveInner);
    StackCapture.Segment aboveOuter = StackCapture.topSegmentAbove(g, outer);
    checkQuiet("b3-seg-nested-outer",
        aboveOuter.words() == 2 && aboveOuter.refs() == 6 && aboveOuter.frames() == 3,
        "got " + aboveOuter);
  }

  // ------------------------------------------------- positive: clone + pool

  private static void cloneAndPoolLegs() throws Exception {
    Fiber f = fiber(1 << 20);
    Object pApplyR = new Object();
    push(f, ApplyFrame.ref(), new long[0], pApplyR);
    push(f, ApplyFrame.word(), new long[] {0x1111222233334444L});
    StackClone.Snapshot s = StackClone.snapshot(f);
    checkQuiet("b3-clone-fast-parity",
        s.totalWords() == f.stackDepthWords() && s.totalRefs() == f.stackDepthRefs()
            && s.segmentCount() == 1,
        "totals " + s.totalWords() + "w/" + s.totalRefs() + "r segments=" + s.segmentCount());
    Object[] liveCopy = s.segment(0).refs().clone();
    checkQuiet("b3-clone-fast-copy",
        s.segment(0).refs() != liveCopy && s.segment(0).refs().length == liveCopy.length,
        "segment storage aliases the live lanes");
    Object[] again = s.segment(0).refs();
    again[0] = null;
    checkQuiet("b3-clone-fast-defensive", s.segment(0).refs()[0] != null,
        "accessor leaks mutable storage");
    checkQuiet("b3-clone-fast-frame",
        s.framesBottomFirst().size() == 3
            && s.framesTopFirst().get(0).info() == ApplyFrame.word()
            && s.framesTopFirst().get(1).refs()[0] == pApplyR,
        "decoded frames mismatch");

    Nop mark = new Nop("b3-spill-mark", Abi.RETURN_POINT, 0, 0, 1, 2);
    Fiber big = fiber(1 << 20);
    ArrayList<Object> payloads = new ArrayList<>();
    for (int i = 0; i < 400; i++) {
      Object a = new Object();
      Object b = new Object();
      payloads.add(a);
      payloads.add(b);
      push(big, mark.self, new long[] {i}, a, b);
    }
    StackClone.Snapshot spilled = StackClone.snapshot(big);
    checkQuiet("b3-clone-spill-segments", spilled.segmentCount() >= 2,
        "segments=" + spilled.segmentCount());
    checkQuiet("b3-clone-spill-totals",
        spilled.totalWords() == big.stackDepthWords()
            && spilled.totalRefs() == big.stackDepthRefs(),
        "totals " + spilled.totalWords() + "w/" + spilled.totalRefs() + "r");
    boolean rewired = true;
    boolean noSaved = true;
    for (int i = 0; i < spilled.segmentCount(); i++) {
      StackClone.Segment seg = spilled.segment(i);
      for (Object ref : seg.refsInternal()) {
        if (ref instanceof Fiber.SavedSegment) {
          noSaved = false;
        }
      }
      if (i == 0) {
        rewired = rewired && seg.child() == null;
      } else {
        rewired = rewired && seg.child() == spilled.segment(i - 1)
            && seg.refsInternal()[0] == spilled.segment(i - 1);
      }
    }
    checkQuiet("b3-clone-spill-rewire", rewired, "underflow links not rewired to clones");
    checkQuiet("b3-clone-spill-no-saved", noSaved, "live SavedSegment retained");
    checkQuiet("b3-clone-spill-frames", spilled.framesBottomFirst().size() >= 400,
        "frames=" + spilled.framesBottomFirst().size());

    StackBankPool pool = new StackBankPool();
    checkQuiet("b3-pool-miss-empty", pool.acquire() == null && pool.acquireMisses() == 1
        && pool.pooledPairs() == 0, "empty acquire must miss");
    long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
    Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
    checkQuiet("b3-pool-release-keep", pool.release(ws, rs) && pool.pooledPairs() == 1,
        "default pair refused");
    StackBankPool.BankPair hit = pool.acquire();
    checkQuiet("b3-pool-hit-reuse", hit != null && hit.ws() == ws && hit.rs() == rs
        && pool.acquireHits() == 1 && pool.pooledPairs() == 0, "hit must reuse bank arrays");
    checkQuiet("b3-pool-decline-shape",
        !pool.release(new long[4], new Object[4]) && !pool.release(ws, new Object[4])
            && pool.pooledPairs() == 0, "wrong-sized banks must be declined");
    for (int i = 0; i < StackBankPool.MAX_PAIRS; i++) {
      pool.release(new long[Fiber.INITIAL_BANK_SLOTS],
          new Object[Fiber.INITIAL_BANK_SLOTS]);
    }
    checkQuiet("b3-pool-decline-full",
        !pool.release(new long[Fiber.INITIAL_BANK_SLOTS],
            new Object[Fiber.INITIAL_BANK_SLOTS])
            && pool.pooledPairs() == StackBankPool.MAX_PAIRS, "overfull pool must decline");

    StackBankPool scrub = new StackBankPool();
    Object marker = new Object();
    Object[] dirty = new Object[Fiber.INITIAL_BANK_SLOTS];
    for (int i = 0; i < dirty.length; i++) {
      dirty[i] = marker;
    }
    long[] dirtyWs = new long[Fiber.INITIAL_BANK_SLOTS];
    checkQuiet("b3-pool-scrub-release", scrub.release(dirtyWs, dirty, 10), "bounded release refused");
    Object[] got = scrub.acquire().rs();
    boolean prefixClear = true;
    for (int i = 0; i < 10; i++) {
      prefixClear = prefixClear && got[i] == null;
    }
    checkQuiet("b3-pool-scrub-prefix", prefixClear && got[63] == marker,
        "guarded scrub must clear exactly [0,liveRhw)");
  }

  // ------------------------------------------------- positive: continuation

  private record Box(long value) {}

  /** Handler entry: applicable FUNCTION that stores the captured function. */
  private static final class StoreHandler extends Code {
    private final Object result;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "b3-store-continuation", 0, 1, 2, 0, 0);
    private Pap continuation;
    private int calls;

    StoreHandler(Object result) {
      this.result = result;
    }

    @Override public int run(int label, Fiber f) {
      if (!(f.r[0] instanceof Pap pap) || pap.refCount() != 1
          || !(pap.refAt(0) instanceof ContinuationCapture)) {
        return f.fault("b3 handler got no captured function");
      }
      continuation = pap;
      calls++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static final class Abort extends Code {
    private final PromptTag tag;
    private final Info handler;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "b3-abort-call", 0, 0, 0, 0);

    Abort(PromptTag tag, Info handler) {
      this.tag = tag;
      this.handler = handler;
    }

    @Override public int run(int label, Fiber f) {
      return ContinuationOps.control0(f, tag, handler);
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static class ValueAction extends Code {
    private final long[] words;
    private final Object[] refs;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "b3-supplied-action", 0, 0, 1, 0, 0);
    private int calls;

    ValueAction(long[] words, Object... refs) {
      this.words = words.clone();
      this.refs = refs.clone();
    }

    @Override public int run(int label, Fiber f) {
      calls++;
      java.util.Arrays.fill(f.w, 0L);
      f.clearResultBank();
      System.arraycopy(words, 0, f.w, 0, words.length);
      System.arraycopy(refs, 0, f.r, 0, refs.length);
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  /** Suffix frame consuming one incoming word, like the proven TimesTen shape. */
  private static final class Suffix extends Code {
    private final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "b3-suffix", 1, 0, 0, 0);
    private int runs;

    @Override public int run(int label, Fiber f) {
      f.popR();
      runs++;
      f.r[0] = new Box(f.w[0] * 10);
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return frame;
    }
  }

  private static ContinuationCapture prepareDetach(Fiber f, PromptTag tag) throws Exception {
    try {
      ContinuationCapture cap = ContinuationCapture.prepare(f, tag);
      cap.detach(f);
      return cap;
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError("capture rejected: " + rejected.getMessage(), rejected);
    }
  }

  private static void continuationLegs() throws Exception {
    PromptTag tag = PromptTag.fresh();
    Object handlerResult = new Box(11);
    Suffix suffix = new Suffix();
    StoreHandler handler = new StoreHandler(handlerResult);
    Fiber f = fiber(128);
    prompt(f, tag);
    push(f, suffix.frame, new long[0]);
    f.next = new Abort(tag, handler.entry).entry;
    checkQuiet("b3-cont-abort", Dispatcher.run(f) == Abi.DONE && handler.calls == 1
        && f.stackDepthRefs() == 0, "status=" + f.faultMessage());
    Pap cont = handler.continuation;
    checkQuiet("b3-cont-captured", cont != null && cont.refAt(0) instanceof ContinuationCapture,
        "no reusable capture");

    ContinuationCapture cap = (ContinuationCapture) cont.refAt(0);
    ValueAction a1 = new ValueAction(new long[] {3});
    Fiber r1 = new Fiber(10_000, 128, true);
    r1.pushInfo(Stop.frame(0, 1));
    checkQuiet("b3-cont-resume-first",
        ContinuationOps.resume(r1, cap, a1.entry) == Abi.CONTINUE, "resume refused");
    checkQuiet("b3-cont-first-result",
        Dispatcher.run(r1) == Abi.DONE && r1.r[0] instanceof Box first && first.value() == 30
            && a1.calls == 1 && suffix.runs == 1 && r1.stackDepthRefs() == 0,
        "fault=" + r1.faultMessage());
    ValueAction a2 = new ValueAction(new long[] {7});
    Fiber r2 = new Fiber(10_000, 128, true);
    r2.pushInfo(Stop.frame(0, 1));
    checkQuiet("b3-cont-resume-second",
        ContinuationOps.resume(r2, cap, a2.entry) == Abi.CONTINUE, "second resume refused");
    checkQuiet("b3-cont-second-result",
        Dispatcher.run(r2) == Abi.DONE && r2.r[0] instanceof Box second && second.value() == 70
            && a2.calls == 1 && a1.calls == 1 && suffix.runs == 2 && r2.stackDepthRefs() == 0,
        "fault=" + r2.faultMessage());

    PromptTag tag2 = PromptTag.fresh();
    Fiber g = fiber(128);
    prompt(g, tag2);
    push(g, suffix.frame, new long[0]);
    ContinuationCapture direct = prepareDetach(g, tag2);
    checkQuiet("b3-cont-direct-detach",
        g.stackDepthWords() == 0 && direct.frameCount() == 1, "detach shape changed");
  }

  // ------------------------------------------------- timing + allocation

  private static long allocatedBytes() {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    try {
      mx.setThreadAllocatedMemoryEnabled(true);
    } catch (Throwable t) {
      // Already enabled or unsupported; fall through to the read.
    }
    return mx.getCurrentThreadAllocatedBytes();
  }

  private static void timingAllocLegs() {
    PromptTag tag = PromptTag.fresh();
    Nop frame = new Nop("b3-timing", Abi.RETURN_POINT, 0, 0, 1, 1);
    Fiber f = fiber(1024);
    prompt(f, tag);
    for (int i = 0; i < 64; i++) {
      push(f, frame.self, new long[] {i}, (Object) ("b3-" + i));
    }
    for (int i = 0; i < 20_000; i++) {
      StackCapture.topSegmentAbove(f, tag);
    }
    int iters = LOW_TIER ? 10_000 : 50_000;
    long start = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      StackCapture.topSegmentAbove(f, tag);
    }
    long nsPerOp = (System.nanoTime() - start) / iters;
    long bound = LOW_TIER ? 200_000L : 20_000L;
    checkQuiet("b3-timing-capture", nsPerOp <= bound,
        "walk " + nsPerOp + "ns/op exceeds " + bound + "ns/op");
    System.out.println("ok b3-timing-capture-ns-per-op " + nsPerOp);
    checks++;

    StackBankPool pool = new StackBankPool();
    pool.release(new long[Fiber.INITIAL_BANK_SLOTS], new Object[Fiber.INITIAL_BANK_SLOTS]);
    int cycles = LOW_TIER ? 5_000 : 20_000;
    for (int i = 0; i < 1_000; i++) {
      StackBankPool.BankPair warm = pool.acquire();
      pool.release(warm.ws(), warm.rs(), 0);
    }
    long before = allocatedBytes();
    for (int i = 0; i < cycles; i++) {
      StackBankPool.BankPair p = pool.acquire();
      pool.release(p.ws(), p.rs(), 0);
    }
    long perOp = (allocatedBytes() - before) / cycles;
    StackBankPool.BankPair tail = pool.acquire();
    checkQuiet("b3-alloc-pool-cycle",
        tail != null && (LOW_TIER || perOp <= 64),
        "pool cycle allocates " + perOp + "B/op");
    System.out.println("ok b3-alloc-pool-cycle-bytes-per-op " + perOp);
    checks++;

    long wBefore = allocatedBytes();
    int walks = LOW_TIER ? 5_000 : 20_000;
    for (int i = 0; i < walks; i++) {
      StackCapture.topSegmentAbove(f, tag);
    }
    long wPerOp = (allocatedBytes() - wBefore) / walks;
    checkQuiet("b3-alloc-capture-walk", LOW_TIER || wPerOp <= 128,
        "walk allocates " + wPerOp + "B/op");
    System.out.println("ok b3-alloc-capture-walk-bytes-per-op " + wPerOp);
    checks++;
  }

  // ------------------------------------------------- negative

  private static final class B3ThunkCode extends Code {
    final Info self = Info.thunk(this, 0, "b3-updatee");

    @Override public int run(int label, Fiber f) {
      return f.fault("b3 thunk entered");
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  private static void negativeLegs() throws Exception {
    try {
      StackCapture.topSegmentAbove(null, PromptTag.fresh());
      check("b3-neg-null-fiber", false, "null fiber accepted");
    } catch (NullPointerException expected) {
      check("b3-neg-null-fiber", true);
    }
    try {
      StackCapture.topSegmentAbove(fiber(64), null);
      check("b3-neg-null-tag", false, "null tag accepted");
    } catch (NullPointerException expected) {
      check("b3-neg-null-tag", true);
    }
    Fiber noPrompt = fiber(64);
    noPrompt.popR();
    checkQuiet("b3-neg-no-prompt",
        "no matching prompt".equals(iaeMessage(
            () -> StackCapture.topSegmentAbove(noPrompt, PromptTag.fresh()))),
        "wrong refusal");
    Fiber dangling = fiber(64);
    dangling.popR();
    dangling.pushW(5L);
    checkQuiet("b3-neg-dangling-words",
        "dangling stack word payload".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(dangling, PromptTag.fresh()))),
        "wrong refusal");

    PromptTag barrierTag = PromptTag.fresh();
    Fiber stopBarrier = fiber(64);
    prompt(stopBarrier, barrierTag);
    push(stopBarrier, Stop.frame(0, 1), new long[0]);
    checkQuiet("b3-neg-barrier-stop",
        "capture barrier before matching prompt".equals(iaeMessage(
            () -> StackCapture.topSegmentAbove(stopBarrier, barrierTag))), "wrong refusal");

    PromptTag updateTag = PromptTag.fresh();
    Fiber updateBarrier = fiber(64);
    prompt(updateBarrier, updateTag);
    Thunk updatee = new Thunk(new B3ThunkCode().self);
    push(updateBarrier, ThunkUpdate.frame(), new long[0], (Object) updatee);
    checkQuiet("b3-neg-barrier-update",
        "capture barrier before matching prompt".equals(iaeMessage(
            () -> StackCapture.topSegmentAbove(updateBarrier, updateTag))), "wrong refusal");

    PromptTag funTag = PromptTag.fresh();
    Fiber funFrame = fiber(64);
    prompt(funFrame, funTag);
    Nop fun = new Nop("b3-fun", Abi.FUNCTION, 0, 0, 0, 0);
    push(funFrame, fun.self, new long[0]);
    checkQuiet("b3-neg-non-return",
        "non-return frame in sub-segment".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(funFrame, funTag))), "wrong refusal");

    PromptTag adminTag = PromptTag.fresh();
    Fiber admin = fiber(64);
    prompt(admin, adminTag);
    push(admin, ApplyFrame.ref(), new long[0], (Object) admin);
    checkQuiet("b3-neg-admin-payload",
        "administrative owner/link in frame payload".equals(
            iaeMessage(() -> StackCapture.topSegmentAbove(admin, adminTag))), "wrong refusal");

    Nop link = new Nop("b3-link-mark", Abi.RETURN_POINT, 0, 0, 1, 2);
    Fiber spilled = fiber(1 << 20);
    for (int i = 0; i < 400; i++) {
      push(spilled, link.self, new long[] {i}, new Object(), new Object());
    }
    checkQuiet("b3-neg-link",
        "sub-segment crosses a segment link".equals(iaeMessage(
            () -> StackCapture.topSegmentAbove(spilled, PromptTag.fresh()))), "wrong refusal");

    PromptTag malformedTag = PromptTag.fresh();
    Fiber malformed = fiber(64);
    prompt(malformed, malformedTag);
    push(malformed, PromptFrame.frame(), new long[0], new Object());
    checkQuiet("b3-neg-malformed-prompt",
        "malformed prompt tag payload".equals(iaeMessage(
            () -> StackCapture.topSegmentAbove(malformed, malformedTag))), "wrong refusal");

    Fiber budgeted = fiber(128);
    push(budgeted, ApplyFrame.word(), new long[] {1L});
    try {
      StackClone.snapshot(budgeted, 0);
      check("b3-neg-clone-budget", false, "zero budget accepted");
    } catch (StackClone.CloneFailedException e) {
      checkQuiet("b3-neg-clone-budget", e.reason() == StackClone.FailReason.ALLOC_FAILED,
          "wrong reason " + e.reason());
    }
    try {
      StackClone.snapshot(null);
      check("b3-neg-clone-null", false, "null owner accepted");
    } catch (StackClone.CloneFailedException e) {
      checkQuiet("b3-neg-clone-null", e.reason() == StackClone.FailReason.CORRUPT_EXTENT,
          "wrong reason " + e.reason());
    }

    checkQuiet("b3-neg-control-bad-handler",
        ContinuationOps.control0(fiber(64), PromptTag.fresh(), new Object()) == Abi.FAULT,
        "bad handler not refused");
    ValueAction action = new ValueAction(new long[] {1});
    checkQuiet("b3-neg-resume-null",
        ContinuationOps.resume(fiber(64), null, action.entry) == Abi.FAULT,
        "null capture not refused");
    PromptTag resumeTag = PromptTag.fresh();
    Fiber rc = fiber(64);
    prompt(rc, resumeTag);
    ContinuationCapture rcCap = prepareDetach(rc, resumeTag);
    checkQuiet("b3-neg-resume-bad-action",
        ContinuationOps.resume(fiber(64), rcCap, new Object()) == Abi.FAULT,
        "bad action not refused");

    StackBankPool pool = new StackBankPool();
    checkQuiet("b3-neg-pool-null-release",
        !pool.release(null, null) && pool.pooledPairs() == 0, "null release retained");
  }
}
