// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * P0 lane {@code perf-fiber-cancel-unwind-b2} triad: verdict-equivalence of
 * the three exact guard reorderings on the sync/async raise, mask/unmask
 * bracket, and cancel round-trip paths.
 *
 * <p>What changed (this lane only touches {@link Fiber}, {@link MaskFrame}):
 * <ol>
 *   <li>{@link MaskFrame} pending-delivery probe: the poll word is tested
 *       first, so a delivery-due unmask skips the async-throw switchpoint
 *       probe. Verdict-identical: a set word proves delivery on both legs.
 *   </li>
 *   <li>{@link MaskFrame} inline unmask completions ({@code finishInline},
 *       {@code finishNestedInline}): the checking guard runs before the
 *       fast-runtime property probes. Verdict-identical (pure {@code &&}
 *       chain, fuel decrement still last); checking fibers skip the probes.
 *   </li>
 *   <li>{@link Fiber} sync-raise prefix: the prompt switchpoint probe runs
 *       after the two pure field guards (top-segment check, handler-bound
 *       precompute), so segmented and handler-less raises skip its call.
 *       The bound repair still fires under exactly the old conditions (a
 *       prompts-armed return leaves the field untouched).</li>
 * </ol>
 *
 * <p>100% general-purpose (INV-QUAL-006): no benchmark, symbol, or workload
 * recognition, no new {@code -Dghcjvm.*} flags. Masking and async safety are
 * unchanged (INV-RTS-002, INV-STACK-001..005): every leg below asserts the
 * same stack/mask/fuel/poll verdicts in default mode and under
 * {@code -Xint -Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true}.
 *
 * <ul>
 *   <li>Regression: reordered guards keep every verdict (raise stop depth,
 *       mask restore, fuel accounting, decline no-mutation); edited hot
 *       methods stay under C2 {@code FreqInlineSize}.</li>
 *   <li>Positive (+): single-catch, nested catch/mask towers, folded nested
 *       masks, LIFO pending order, successful mask push.</li>
 *   <li>Negative (-): geometry/top mismatches, non-fold words, empty-stack
 *       and checking raises decline with zero stack mutation; an armed
 *       delivery converts to a sync raise with the arm cleared.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -Xmx384m -Xverify:all -cp
 * <rts>:<rts-test> ghcjvm.rts.FiberCancelUnwindB2Check}.
 */
public final class FiberCancelUnwindB2Check {
  private FiberCancelUnwindB2Check() {}

  private static int checks;

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) {
      throw new AssertionError("FiberCancelUnwindB2Check: " + name);
    }
    System.out.println("PASS " + name);
  }

  private static final Code CODE = new Code() {
    @Override public int run(int label, Fiber fiber) {
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      throw new UnsupportedOperationException();
    }
  };

  private static Info popInfo(String name) {
    return Info.block(CODE, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
  }

  private static Fiber fiber(boolean checking) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, checking);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  /** Push one compiled catch level; returns the post-push ref depth. */
  private static int pushCatch(Fiber f, Info pop) {
    Object closure = new Object();
    if (!CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), closure, Abi.MASKED_INTERRUPTIBLE, pop)) {
      throw new AssertionError("catch push failed");
    }
    return f.stackDepthRefs();
  }

  /** Instruction bytes of a named method (max over overloads). */
  private static int codeBytes(Class<?> cls, String name) throws Exception {
    String res;
    if (cls.getEnclosingClass() != null) {
      res = cls.getEnclosingClass().getSimpleName() + "$" + cls.getSimpleName() + ".class";
    } else {
      res = cls.getSimpleName() + ".class";
    }
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    java.lang.classfile.ClassModel cm = java.lang.classfile.ClassFile.of().parse(bytes);
    int best = -1;
    for (java.lang.classfile.MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = code.get().elementList().stream()
          .mapToInt(e -> e instanceof java.lang.classfile.Instruction ins ? ins.sizeInBytes() : 0)
          .sum();
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + cls.getName() + "#" + name);
    }
    return best;
  }

  // ---------------------------------------------------------- regression

  /** Clean unmask with spent fuel declines identically in every mode. */
  private static void regressionFinishInlineCleanFuelZero() {
    Fiber f = fiber(false);
    int saved = Abi.MASKED_INTERRUPTIBLE;
    f.mask = saved;
    if (!MaskFrame.push(f, saved)) {
      throw new AssertionError("mask push failed");
    }
    int depth = f.stackDepthRefs();
    int words = f.stackDepthWords();
    f.fuel = 0L;
    boolean inline = MaskFrame.finishInline(f, depth, null);
    check("clean fuel0 declines", !inline);
    check("clean fuel0 fuel non-positive", f.fuel <= 0L);
    check("clean fuel0 pops ref lane", f.stackDepthRefs() == depth - 1);
    check("clean fuel0 pops word lane", f.stackDepthWords() == words - 1);
    check("clean fuel0 restores mask", f.mask == saved);
  }

  /** Checking fibers decline before the fuel decrement in every mode. */
  private static void regressionFinishInlineCheckingKeepsFuel() {
    Fiber f = fiber(true);
    int saved = Abi.MASKED_INTERRUPTIBLE;
    f.mask = saved;
    if (!MaskFrame.push(f, saved)) {
      throw new AssertionError("mask push failed");
    }
    int depth = f.stackDepthRefs();
    f.fuel = 5L;
    boolean inline = MaskFrame.finishInline(f, depth, null);
    check("checking declines", !inline);
    check("checking keeps fuel", f.fuel == 5L);
    check("checking pops ref lane", f.stackDepthRefs() == depth - 1);
    check("checking restores mask", f.mask == saved);
  }

  /** Folded nested mask restores from the word on a checking fiber. */
  private static void regressionFinishNestedInlineCheckingFold() {
    Fiber f = fiber(true);
    int packed = CatchFrame.withNestedMask(0, Abi.MASKED_INTERRUPTIBLE);
    if (!CatchFrame.hasNestedMask(packed)) {
      throw new AssertionError("fold did not arm");
    }
    f.mask = CatchFrame.nestedMaskValue(packed);
    f.fuel = 5L;
    boolean inline = MaskFrame.finishNestedInline(f, packed);
    check("nested checking declines", !inline);
    check("nested checking keeps fuel", f.fuel == 5L);
    check("nested checking restores mask", f.mask == (packed & 0xFF));
  }

  /** Word without a fold declines with the mask untouched. */
  private static void regressionFinishNestedInlineNoFold() {
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.fuel = 5L;
    boolean inline = MaskFrame.finishNestedInline(f, 0L);
    check("no-fold declines", !inline);
    check("no-fold keeps fuel", f.fuel == 5L);
    check("no-fold keeps mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
  }

  /** Raise stops exactly at the handler with masks restored inline. */
  private static void regressionRaiseTowerStopsAtHandler() {
    Fiber f = fiber(false);
    Info pop = popInfo("b2-pop");
    int saved = Abi.MASKED_INTERRUPTIBLE;
    f.mask = saved;
    int catchDepth = pushCatch(f, pop);
    if (!MaskFrame.push(f, saved) || !MaskFrame.push(f, saved)) {
      throw new AssertionError("mask pushes failed");
    }
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("tower raise status", status == Abi.RAISE);
    check("tower raised intact", f.raised == ex);
    check("tower stops above handler", f.stackDepthRefs() == catchDepth - 1);
    check("tower handler on top", f.topInfo() == CatchFrame.compiledFrame());
    check("tower restores mask", f.mask == saved);
  }

  /** Mask-only tower declines with the stack fully untouched. */
  private static void regressionRaiseMaskOnlyUntouched() {
    Fiber f = fiber(false);
    int saved = Abi.MASKED_INTERRUPTIBLE;
    f.mask = saved;
    if (!MaskFrame.push(f, saved) || !MaskFrame.push(f, saved)) {
      throw new AssertionError("mask pushes failed");
    }
    int refs = f.stackDepthRefs();
    int words = f.stackDepthWords();
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("mask-only raise status", status == Abi.RAISE);
    check("mask-only raised intact", f.raised == ex);
    check("mask-only refs untouched", f.stackDepthRefs() == refs);
    check("mask-only words untouched", f.stackDepthWords() == words);
  }

  /** Stop-only stack declines with zero mutation. */
  private static void regressionRaiseStopOnlyUntouched() {
    Fiber f = fiber(false);
    int refs = f.stackDepthRefs();
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("stop-only raise status", status == Abi.RAISE);
    check("stop-only raised intact", f.raised == ex);
    check("stop-only refs untouched", f.stackDepthRefs() == refs);
  }

  /** Checking fibers skip the pre-pass with zero mutation. */
  private static void regressionRaiseCheckingUntouched() {
    Fiber f = fiber(true);
    Info pop = popInfo("b2-pop-checking");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    pushCatch(f, pop);
    if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("mask push failed");
    }
    int refs = f.stackDepthRefs();
    int words = f.stackDepthWords();
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("checking raise status", status == Abi.RAISE);
    check("checking raised intact", f.raised == ex);
    check("checking refs untouched", f.stackDepthRefs() == refs);
    check("checking words untouched", f.stackDepthWords() == words);
  }

  /**
   * A sync raise while delivery was armed converts to a sync raise: the arm
   * is cleared, the poll word refreshed, and the pre-pass stops at the
   * handler exactly like a clean raise (Wave 29I arm-then-drive).
   */
  private static void regressionRaiseDeliveringConverts() {
    Fiber f = fiber(false);
    Info pop = popInfo("b2-pop-delivering");
    int saved = Abi.MASKED_INTERRUPTIBLE;
    f.mask = saved;
    int catchDepth = pushCatch(f, pop);
    if (!MaskFrame.push(f, saved)) {
      throw new AssertionError("mask push failed");
    }
    f.deliveringAsync = true;
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("delivering raise status", status == Abi.RAISE);
    check("delivering raised intact", f.raised == ex);
    check("delivering arm cleared", !f.deliveringAsync);
    check("delivering stops above handler", f.stackDepthRefs() == catchDepth - 1);
    check("delivering handler on top", f.topInfo() == CatchFrame.compiledFrame());
    check("delivering restores mask", f.mask == saved);
  }

  /** A queued async request forces the unmask decline with zeroed fuel. */
  private static void regressionPendingAsyncDeclinesUnmask() {
    Fiber f = fiber(false);
    int saved = Abi.MASKED_INTERRUPTIBLE;
    f.mask = saved;
    if (!MaskFrame.push(f, saved)) {
      throw new AssertionError("mask push failed");
    }
    int depth = f.stackDepthRefs();
    f.fuel = 5L;
    f.enqueueAsync(new AsyncReq(0L, new HsException(HsException.USER, new Object()), "b2"));
    check("pending arms poll word", f.pollFlags != 0);
    boolean inline = MaskFrame.finishInline(f, depth, null);
    check("pending declines", !inline);
    check("pending zeroes fuel", f.fuel == 0L);
    check("pending pops ref lane", f.stackDepthRefs() == depth - 1);
    check("pending restores mask", f.mask == saved);
  }

  // ---------------------------------------------------------- positive

  /** Single catch with no masks stops at the handler. */
  private static void positiveSingleCatch() {
    Fiber f = fiber(false);
    Info pop = popInfo("b2-pop-single");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    int catchDepth = pushCatch(f, pop);
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("single status", status == Abi.RAISE);
    check("single stops above handler", f.stackDepthRefs() == catchDepth - 1);
    check("single handler on top", f.topInfo() == CatchFrame.compiledFrame());
  }

  /** Three nested catch/mask levels stop at the innermost handler. */
  private static void positiveNestedTower() {
    Fiber f = fiber(false);
    Info pop = popInfo("b2-pop-nested");
    int saved = Abi.MASKED_INTERRUPTIBLE;
    f.mask = saved;
    pushCatch(f, pop);
    if (!MaskFrame.push(f, saved)) {
      throw new AssertionError("mask push failed");
    }
    pushCatch(f, pop);
    if (!MaskFrame.push(f, saved)) {
      throw new AssertionError("mask push failed");
    }
    int innerCatch = pushCatch(f, pop);
    if (!MaskFrame.push(f, saved)) {
      throw new AssertionError("mask push failed");
    }
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("nested status", status == Abi.RAISE);
    check("nested raised intact", f.raised == ex);
    check("nested stops at innermost", f.stackDepthRefs() == innerCatch - 1);
    check("nested handler on top", f.topInfo() == CatchFrame.compiledFrame());
    check("nested restores mask", f.mask == saved);
  }

  /** Pending requests drain newest-first (cancel round-trip order). */
  private static void positivePendingLifo() {
    Fiber f = fiber(false);
    Object payloadA = new Object();
    Object payloadB = new Object();
    f.enqueueAsync(new AsyncReq(0L, new HsException(HsException.USER, payloadA), "b2a"));
    f.enqueueAsync(new AsyncReq(1L, new HsException(HsException.USER, payloadB), "b2b"));
    AsyncReq first = f.pollAsync();
    AsyncReq second = f.pollAsync();
    check("lifo newest first", first != null && first.exception.payload() == payloadB);
    check("lifo oldest second", second != null && second.exception.payload() == payloadA);
    check("lifo drains empty", f.pollAsync() == null);
  }

  /** A mask push on room succeeds and accounts one slot per lane. */
  private static void positiveMaskPush() {
    Fiber f = fiber(false);
    int refs = f.stackDepthRefs();
    int words = f.stackDepthWords();
    check("mask push ok", MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE));
    check("mask push refs +1", f.stackDepthRefs() == refs + 1);
    check("mask push words +1", f.stackDepthWords() == words + 1);
    check("mask push frame on top", f.topInfo() == MaskFrame.frame());
  }

  // ---------------------------------------------------------- negative

  /** A frame above the mask declines with zero mutation. */
  private static void negativeFinishInlineTopMismatch() {
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("mask push failed");
    }
    int depth = f.stackDepthRefs();
    int words = f.stackDepthWords();
    f.pushInfo(popInfo("b2-above-mask"));
    f.fuel = 5L;
    boolean inline = MaskFrame.finishInline(f, depth, null);
    check("top mismatch declines", !inline);
    check("top mismatch keeps fuel", f.fuel == 5L);
    check("top mismatch refs kept", f.stackDepthRefs() == depth + 1);
    check("top mismatch words kept", f.stackDepthWords() == words);
    check("top mismatch mask kept", f.mask == Abi.MASKED_INTERRUPTIBLE);
  }

  /** A non-matching skip top declines with zero mutation. */
  private static void negativeFinishInlineSkipMismatch() {
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    int refs = f.stackDepthRefs();
    f.fuel = 5L;
    boolean inline = MaskFrame.finishInline(f, -refs, popInfo("b2-skip-other"));
    check("skip mismatch declines", !inline);
    check("skip mismatch keeps fuel", f.fuel == 5L);
    check("skip mismatch refs kept", f.stackDepthRefs() == refs);
  }

  /** An empty stack raises for the slow loop with zero mutation. */
  private static void negativeRaiseEmptyStack() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    HsException ex = new HsException(HsException.USER, new Object());
    int status = f.raise(ex);
    check("empty raise status", status == Abi.RAISE);
    check("empty raised intact", f.raised == ex);
    check("empty refs stay zero", f.stackDepthRefs() == 0);
    check("empty words stay zero", f.stackDepthWords() == 0);
  }

  /** An empty pending queue polls to null. */
  private static void negativePollEmpty() {
    Fiber f = fiber(false);
    check("empty queue polls null", f.pollAsync() == null);
    check("empty queue poll word clear", f.pollFlags == 0);
  }

  // ---------------------------------------------------------- budgets

  /** Edited hot methods stay under C2 FreqInlineSize (325 B). */
  private static void budgetEditedMethods() throws Exception {
    String[][] methods = {
      {"ghcjvm.rts.MaskFrame", "hasPendingDelivery"},
      {"ghcjvm.rts.MaskFrame", "finishInline"},
      {"ghcjvm.rts.MaskFrame", "finishNestedInline"},
      {"ghcjvm.rts.MaskFrame", "push"},
      {"ghcjvm.rts.Fiber", "unwindRangeFast"},
      {"ghcjvm.rts.Fiber", "raise"},
    };
    int worst = 0;
    String worstName = "";
    for (String[] entry : methods) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      System.out.println("b2-budget " + entry[0] + "#" + entry[1] + " = " + bytes + "B");
      check("budget " + entry[0] + "#" + entry[1] + " < 325", bytes < 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric b2-max-edited-bytes=" + worst + " (" + worstName + ")");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.err.println("usage: FiberCancelUnwindB2Check (no arguments)");
      System.exit(2);
    }
    regressionFinishInlineCleanFuelZero();
    regressionFinishInlineCheckingKeepsFuel();
    regressionFinishNestedInlineCheckingFold();
    regressionFinishNestedInlineNoFold();
    regressionRaiseTowerStopsAtHandler();
    regressionRaiseMaskOnlyUntouched();
    regressionRaiseStopOnlyUntouched();
    regressionRaiseCheckingUntouched();
    regressionRaiseDeliveringConverts();
    positiveSingleCatch();
    positiveNestedTower();
    positivePendingLifo();
    positiveMaskPush();
    negativeFinishInlineTopMismatch();
    negativeFinishInlineSkipMismatch();
    negativeRaiseEmptyStack();
    negativePollEmpty();
    // Falls the no-async-throw speculation process-wide; runs last so the
    // pure-guard legs above observe both switchpoint states across modes.
    regressionPendingAsyncDeclinesUnmask();
    budgetEditedMethods();
    System.out.println("FiberCancelUnwindB2Check: " + checks + " checks passed");
  }
}
