// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave 10-2 RTS PAP apply checks (WT 10-2): specialized
 * {@code Pap.enterWithVoid} shapes, mixed lane saturation/oversaturation,
 * stacked {@code ApplyFrame} drains (including the new zero-scratch
 * {@code k = 3}/{@code k = 4} folds and the saturated {@code ApplyFrame.run}
 * shortcut), underflow/capacity boundaries, tiny fuel, reserve failure, and
 * {@code f.checking} parity.
 *
 * <p>Mode-aware entry point, 100% pure in-process Java in both modes: with
 * {@code -Dghcjvm.fastRuntime=true} (or {@code -Dghcjvm.allowUserFfi=true})
 * {@link #main} runs the fast-mode suite directly (stacked frames fold in
 * one call, saturating enters skip unused-lane clears and debit fuel);
 * otherwise it verifies the default-mode invariants (single-step fallback
 * reaching the same combined PAPs, active register clearing, no fuel
 * debit). Run this check in both default mode and with
 * {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave10PapApplyCheck {
  private Wave10PapApplyCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  public static int run() {
    FAILURES.clear();
    if (!FAST_RUNTIME) {
      check("w10-fast-required", false, "fast suite without fastRuntime");
      return FAILURES.size();
    }
    runAll();
    return FAILURES.size();
  }

  public static int runDefaultMode() {
    FAILURES.clear();
    if (FAST_RUNTIME) {
      check("w10-default-required", false, "default suite with fastRuntime");
      return FAILURES.size();
    }
    runAll();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n;
    if (FAST_RUNTIME) {
      n = run();
    } else {
      n = runDefaultMode();
    }
    if (n != 0) {
      System.exit(1);
    }
  }

  private static void runAll() {
    try {
      voidEnterShapes();
    } catch (Throwable t) {
      check("w10-void-shapes-ran", false, t.toString());
    }
    try {
      voidUndersaturation();
    } catch (Throwable t) {
      check("w10-void-undersat-ran", false, t.toString());
    }
    try {
      mixedSaturation();
    } catch (Throwable t) {
      check("w10-mixed-sat-ran", false, t.toString());
    }
    try {
      oversaturation();
    } catch (Throwable t) {
      check("w10-oversat-ran", false, t.toString());
    }
    try {
      stackedDrains();
    } catch (Throwable t) {
      check("w10-drains-ran", false, t.toString());
    }
    try {
      saturatingDrain();
    } catch (Throwable t) {
      check("w10-sat-drain-ran", false, t.toString());
    }
    try {
      boundaries();
    } catch (Throwable t) {
      check("w10-boundaries-ran", false, t.toString());
    }
    try {
      fuelBehavior();
    } catch (Throwable t) {
      check("w10-fuel-ran", false, t.toString());
    }
    try {
      reserveFailure();
    } catch (Throwable t) {
      check("w10-reserve-ran", false, t.toString());
    }
    try {
      guardsAndChecking();
    } catch (Throwable t) {
      check("w10-guards-ran", false, t.toString());
    }
    try {
      frameShortcut();
    } catch (Throwable t) {
      check("w10-shortcut-ran", false, t.toString());
    }
    try {
      longDrain35();
    } catch (Throwable t) {
      check("w10-long35-ran", false, t.toString());
    }
    try {
      spilledSegment();
    } catch (Throwable t) {
      check("w10-spill-ran", false, t.toString());
    }
    try {
      shortcutFuel();
    } catch (Throwable t) {
      check("w10-shortcut-fuel-ran", false, t.toString());
    }
    try {
      saturatingDirectZeroAlloc();
    } catch (Throwable t) {
      check("w10-sat-direct-ran", false, t.toString());
    }
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber checkingFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
  }

  private static Fiber fuelFiber(long fuel) {
    return new Fiber(fuel, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pushRefFrame(Fiber f, Object arg) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("ref frame reserve failed: " + f.faultMessage());
    }
    f.pushR(arg);
    f.pushInfo(ApplyFrame.ref());
  }

  private static void pushWordFrame(Fiber f, long arg) {
    if (!f.reserve(1, 1)) {
      throw new AssertionError("word frame reserve failed: " + f.faultMessage());
    }
    f.pushW(arg);
    f.pushInfo(ApplyFrame.word());
  }

  private static void pushVoidFrame(Fiber f) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("void frame reserve failed: " + f.faultMessage());
    }
    f.pushInfo(ApplyFrame.voidFrame());
  }

  private static String papDesc(Object r0) {
    if (!(r0 instanceof Pap p)) {
      return String.valueOf(r0);
    }
    return "Pap(left=" + p.arityLeft + " words=" + Arrays.toString(p.arrayWordsOrNull())
        + " refs=" + Arrays.toString(p.arrayRefsOrNull()) + " reps=" + Arrays.toString(p.argReps()) + ")";
  }

  /**
   * Expected end state of a saturating enter on a plain fiber: status is
   * {@code CONTINUE} with ample fuel in both modes ({@code YIELD} only on
   * fuel exhaustion, covered separately); fast debits one fuel, default
   * leaves fuel untouched.
   */
  private static boolean saturatedOk(int st, long fuelBefore, long fuelAfter) {
    if (FAST_RUNTIME) {
      return st == Abi.CONTINUE && fuelAfter == fuelBefore - 1;
    }
    return st == Abi.CONTINUE && fuelAfter == fuelBefore;
  }

  /**
   * Apply one head argument to {@code pap}, stepping stacked frames one at
   * a time (the default-mode path): returns the final PAP after the head
   * plus all {@code k} frames have folded.
   */
  private static Pap stepAllFrames(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    int st;
    if (headKind == Apply.HEAD_WORD) {
      st = Apply.applyWord(f, pap, headW);
    } else if (headKind == Apply.HEAD_REF) {
      st = Apply.applyRef(f, pap, headR);
    } else {
      st = Apply.applyVoid(f, pap);
    }
    if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
      throw new AssertionError("head step status=" + st + " r0=" + papDesc(f.r[0]));
    }
    while (f.stackDepthWords() != 0 || f.stackDepthRefs() != 0) {
      int st2 = f.topInfo().code.run(0, f);
      if (st2 != Abi.RETURN || !(f.r[0] instanceof Pap)) {
        throw new AssertionError("frame step status=" + st2 + " r0=" + papDesc(f.r[0]));
      }
    }
    return (Pap) f.r[0];
  }

  // ------------------------------------------------- enterWithVoid shapes

  /**
   * Specialized void enters for 0, 1, 2 and N captured lanes: lanes land,
   * {@code next} is set, fuel/lane-clearing match the generic contract.
   */
  private static void voidEnterShapes() {
    // 0 captures: IO-action-shaped function value, arityLeft 1.
    {
      Info fun = funInfo("w10-v0", 0, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, pap);
      check("w10-v0", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.r[0] == null, "status=" + st + " fuel=" + f.fuel);
    }
    // 1 captured word.
    {
      Info fun = funInfo("w10-v1w", 1, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyWord(f, pap, 0x5A5AL) != Abi.RETURN) {
        check("w10-v1w-build", false, "word capture failed");
        return;
      }
      Pap p1 = (Pap) f.r[0];
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, p1);
      check("w10-v1w", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 0x5A5AL, "status=" + st + " w0=" + f.w[0]);
    }
    // 1 captured ref.
    {
      Info fun = funInfo("w10-v1r", 0, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyRef(f, pap, "solo") != Abi.RETURN) {
        check("w10-v1r-build", false, "ref capture failed");
        return;
      }
      Pap p1 = (Pap) f.r[0];
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, p1);
      check("w10-v1r", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "solo".equals(f.r[0]), "status=" + st);
    }
    // 2 captured words.
    {
      Info fun = funInfo("w10-v2w", 2, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyWW(f, pap, 1L, 2L) != Abi.RETURN) {
        check("w10-v2w-build", false, "word pair capture failed");
        return;
      }
      Pap p1 = (Pap) f.r[0];
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, p1);
      check("w10-v2w", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 1L && f.w[1] == 2L, "status=" + st);
    }
    // 2 captured refs.
    {
      Info fun = funInfo("w10-v2r", 0, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyRR(f, pap, "x", "y") != Abi.RETURN) {
        check("w10-v2r-build", false, "ref pair capture failed");
        return;
      }
      Pap p1 = (Pap) f.r[0];
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, p1);
      check("w10-v2r", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "x".equals(f.r[0]) && "y".equals(f.r[1]), "status=" + st);
    }
    // Mixed 1 word + 1 ref.
    {
      Info fun = funInfo("w10-v1w1r", 1, 1, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyWR(f, pap, 9L, "z") != Abi.RETURN) {
        check("w10-v1w1r-build", false, "mixed capture failed");
        return;
      }
      Pap p1 = (Pap) f.r[0];
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, p1);
      check("w10-v1w1r", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 9L && "z".equals(f.r[0]), "status=" + st);
    }
    // N captures (5 words + 3 refs, generic copy path).
    {
      Info fun = funInfo("w10-vN", 5, 3, 9);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Object cur = pap;
      for (long w = 0; w < 5; w++) {
        if (Apply.applyWord(f, cur, 100L + w) != Abi.RETURN) {
          check("w10-vN-build-w", false, "w=" + w);
          return;
        }
        cur = f.r[0];
      }
      for (int r = 0; r < 3; r++) {
        if (Apply.applyRef(f, cur, "n" + r) != Abi.RETURN) {
          check("w10-vN-build-r", false, "r=" + r);
          return;
        }
        cur = f.r[0];
      }
      Pap p1 = (Pap) cur;
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, p1);
      boolean lanes = f.w[0] == 100L && f.w[4] == 104L
          && "n0".equals(f.r[0]) && "n2".equals(f.r[2]);
      check("w10-vN", p1.arityLeft == 1 && saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && lanes, "status=" + st + " " + papDesc(p1));
    }
  }

  /**
   * Void undersaturation ({@code arityLeft > 1}): no lanes move, arity
   * drops by exactly one; stacked void/ref frames fold identically in one
   * fast call or step-by-step.
   */
  private static void voidUndersaturation() {
    // Bare undersaturation shares lanes and drops arity by one.
    {
      Info fun = funInfo("w10-vu", 1, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyWord(f, pap, 7L) != Abi.RETURN) {
        check("w10-vu-build", false, "capture failed");
        return;
      }
      Pap p1 = (Pap) f.r[0];
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, p1);
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap.W1 p2
          && p2.isFlatEnv() && p2.arityLeft == 1 && p2.wordCount() == 1 && p2.wordAt(0) == 7L
          && p2.refCount() == 0 && f.fuel == fuelBefore;
      check("w10-vu", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head void over one void frame: arity drops by two.
    {
      Info fun = funInfo("w10-vu-vv", 0, 1, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushVoidFrame(f);
      int st = Apply.applyVoid(f, pap);
      if (FAST_RUNTIME) {
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 2 && p.fun == fun
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-vu-vv", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
      } else {
        boolean single = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 3 && p.fun == fun && f.stackDepthRefs() == 1;
        check("w10-vu-vv-single", single, "status=" + st + " r0=" + papDesc(f.r[0]));
        if (!single) {
          return;
        }
        int st2 = f.topInfo().code.run(0, f);
        boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p2
            && p2.arityLeft == 2 && p2.fun == fun
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-vu-vv", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
      }
    }
    // Head void over one ref frame: combined PAP holds the frame arg.
    {
      Info fun = funInfo("w10-vu-vr", 0, 2, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "v");
      int st = Apply.applyVoid(f, pap);
      if (FAST_RUNTIME) {
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap.R1 p
            && p.isFlatEnv() && p.arityLeft == 2 && p.refCount() == 1 && "v".equals(p.refAt(0))
            && p.argReps().length == 1 && p.argReps()[0] == Abi.REP_REF
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-vu-vr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
      } else {
        boolean single = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 3 && p.arrayRefsOrNull().length == 0 && f.stackDepthRefs() == 2;
        check("w10-vu-vr-single", single, "status=" + st + " r0=" + papDesc(f.r[0]));
        if (!single) {
          return;
        }
        int st2 = f.topInfo().code.run(0, f);
        boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap.R1 p2
            && p2.isFlatEnv() && p2.arityLeft == 2 && p2.refCount() == 1 && "v".equals(p2.refAt(0))
            && p2.argReps().length == 1 && p2.argReps()[0] == Abi.REP_REF
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-vu-vr", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
      }
    }
  }

  /** Exact saturation for every two-arg lane pair installs lanes in order. */
  private static void mixedSaturation() {
    // RR.
    {
      Info fun = funInfo("w10-sat-rr", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRR(f, pap, "a0", "a1");
      check("w10-sat-rr", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0]) && "a1".equals(f.r[1]), "status=" + st);
    }
    // RW.
    {
      Info fun = funInfo("w10-sat-rw", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRW(f, pap, "a0", 11L);
      check("w10-sat-rw", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0]) && f.w[0] == 11L, "status=" + st);
    }
    // WR.
    {
      Info fun = funInfo("w10-sat-wr", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWR(f, pap, 10L, "a1");
      check("w10-sat-wr", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 10L && "a1".equals(f.r[0]), "status=" + st);
    }
    // WW.
    {
      Info fun = funInfo("w10-sat-ww", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWW(f, pap, 10L, 11L);
      check("w10-sat-ww", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 10L && f.w[1] == 11L, "status=" + st);
    }
    // Word then void (the IO-action tail through the public Apply path).
    {
      Info fun = funInfo("w10-sat-wv", 1, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyWord(f, pap, 3L) != Abi.RETURN) {
        check("w10-sat-wv-build", false, "capture failed");
        return;
      }
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, f.r[0]);
      check("w10-sat-wv", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 3L, "status=" + st);
    }
    // Ref then void.
    {
      Info fun = funInfo("w10-sat-rv", 0, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyRef(f, pap, "q") != Abi.RETURN) {
        check("w10-sat-rv-build", false, "capture failed");
        return;
      }
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, f.r[0]);
      check("w10-sat-rv", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "q".equals(f.r[0]), "status=" + st);
    }
  }

  /**
   * Oversaturation pushes the surplus frame and enters with the head arg;
   * running the leftover frame afterwards applies the surplus argument.
   */
  private static void oversaturation() {
    // RR over arity 1: a1's frame waits, head a0 enters.
    {
      Info fun = funInfo("w10-ov-rr", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRR(f, pap, "a0", "a1");
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0])
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2;
      check("w10-ov-rr-enter", entered,
          "status=" + st + " depths=" + f.stackDepthWords() + "/" + f.stackDepthRefs());
      if (!entered) {
        return;
      }
      Info other = funInfo("w10-ov-rr-next", 0, 2, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap.R1 p
          && p.isFlatEnv() && p.fun == other && p.arityLeft == 1
          && p.refCount() == 1 && "a1".equals(p.refAt(0))
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w10-ov-rr-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
    // WW over arity 1.
    {
      Info fun = funInfo("w10-ov-ww", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWW(f, pap, 10L, 11L);
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 10L
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1;
      check("w10-ov-ww-enter", entered, "status=" + st);
      if (!entered) {
        return;
      }
      Info other = funInfo("w10-ov-ww-next", 2, 0, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap.W1 p
          && p.isFlatEnv() && p.fun == other && p.arityLeft == 1
          && p.wordCount() == 1 && p.wordAt(0) == 11L
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w10-ov-ww-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
    // Exact saturation under a pending void frame: the marker survives.
    {
      Info fun = funInfo("w10-ov-v", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushVoidFrame(f);
      long fuelBefore = f.fuel;
      int st = Apply.applyRef(f, pap, "a0");
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0]) && f.stackDepthRefs() == 1;
      check("w10-ov-void-under", entered, "status=" + st);
      if (!entered) {
        return;
      }
      Info other = funInfo("w10-ov-v-next", 0, 2, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w10-ov-void-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
  }

  // ----------------------------------------------------- stacked drains

  /**
   * Head plus {@code k = 1..5} stacked frames fold into one combined PAP:
   * a single call in fast mode (exercising the zero-scratch {@code k = 1..4}
   * folds and canonical reps), step-by-step in default mode with identical
   * end contents.
   */
  private static void stackedDrains() {
    // k = 1, pure ref.
    drainCase("w10-dr-k1rr", Apply.HEAD_REF, 0L, "x",
        new int[] {Apply.HEAD_REF}, new long[0], new Object[] {"y"},
        0, 4, 2, new long[0], new Object[] {"x", "y"}, new byte[] {0, 0});
    // k = 1, pure word.
    drainCase("w10-dr-k1ww", Apply.HEAD_WORD, 0x5A5AL, null,
        new int[] {Apply.HEAD_WORD}, new long[] {0xBEEFL}, new Object[0],
        4, 0, 2, new long[] {0x5A5AL, 0xBEEFL}, new Object[0], new byte[] {1, 1});
    // k = 1, void over void.
    drainCase("w10-dr-k1vv", Apply.HEAD_VOID, 0L, null,
        new int[] {Apply.HEAD_VOID}, new long[0], new Object[0],
        0, 2, 2, new long[0], new Object[0], new byte[0]);
    // k = 2, head ref over [ref, word].
    drainCase("w10-dr-k2rw", Apply.HEAD_REF, 0L, "x",
        new int[] {Apply.HEAD_REF, Apply.HEAD_WORD}, new long[] {7L}, new Object[] {"y"},
        1, 3, 2, new long[] {7L}, new Object[] {"x", "y"}, new byte[] {0, 0, 1});
    // k = 2, head word over [word, ref].
    drainCase("w10-dr-k2wr", Apply.HEAD_WORD, 3L, null,
        new int[] {Apply.HEAD_WORD, Apply.HEAD_REF}, new long[] {4L}, new Object[] {"z"},
        2, 2, 2, new long[] {3L, 4L}, new Object[] {"z"}, new byte[] {1, 1, 0});
    // k = 3, head ref over [ref, word, void] (new unrolled path).
    drainCase("w10-dr-k3", Apply.HEAD_REF, 0L, "x",
        new int[] {Apply.HEAD_REF, Apply.HEAD_WORD, Apply.HEAD_VOID},
        new long[] {7L}, new Object[] {"y"},
        1, 2, 2, new long[] {7L}, new Object[] {"x", "y"}, new byte[] {0, 0, 1});
    // k = 4, head word over [word, ref, void, word] (new unrolled path).
    drainCase("w10-dr-k4", Apply.HEAD_WORD, 3L, null,
        new int[] {Apply.HEAD_WORD, Apply.HEAD_REF, Apply.HEAD_VOID, Apply.HEAD_WORD},
        new long[] {4L, 5L}, new Object[] {"z"},
        3, 1, 2, new long[] {3L, 5L, 4L}, new Object[] {"z"},
        new byte[] {1, 1, 0, 1});
    // k = 5, head ref over [ref, word, ref, void, word] (general loop).
    drainCase("w10-dr-k5", Apply.HEAD_REF, 0L, "x",
        new int[] {Apply.HEAD_REF, Apply.HEAD_WORD, Apply.HEAD_REF, Apply.HEAD_VOID,
            Apply.HEAD_WORD},
        new long[] {7L, 8L}, new Object[] {"y", "z"},
        2, 3, 2, new long[] {8L, 7L}, new Object[] {"x", "z", "y"},
        new byte[] {0, 0, 1, 0, 1});
  }

  /**
   * Accessor-based lane comparison: reads through {@code wordAt}/{@code
   * refAt}, so flat and array-backed results compare identically.
   */
  private static boolean laneWordsEqual(Pap p, long[] want) {
    if (p.wordCount() != want.length) {
      return false;
    }
    for (int i = 0; i < want.length; i++) {
      if (p.wordAt(i) != want[i]) {
        return false;
      }
    }
    return true;
  }

  private static boolean laneRefsEqual(Pap p, Object[] want) {
    if (p.refCount() != want.length) {
      return false;
    }
    for (int i = 0; i < want.length; i++) {
      Object got = p.refAt(i);
      if (got == null ? want[i] != null : !got.equals(want[i])) {
        return false;
      }
    }
    return true;
  }

  /**
   * One stacked-drain case. {@code frameKinds[i]} is pushed bottom-up, so
   * frame 0 is the top of stack; expected lanes are in application order
   * (head first, then top-down pops) and expected reps use {@link
   * Abi#REP_REF} 0 / {@link Abi#REP_INT} 1.
   */
  private static void drainCase(
      String nm, int headKind, long headW, Object headR,
      int[] frameKinds, long[] frameWords, Object[] frameRefs,
      int lanesW, int lanesR, int undersatBy,
      long[] wantWords, Object[] wantRefs, byte[] wantReps) {
    int formal = 1 + frameKinds.length + undersatBy;
    Info fun = funInfo(nm, lanesW, lanesR, formal);
    Pap pap = Pap.ofFunction(fun);
    int wantMask = 0;
    for (int i = 0; i < wantReps.length; i++) {
      if (wantReps[i] == Abi.REP_REF) {
        wantMask |= (1 << i);
      }
    }
    if (FAST_RUNTIME) {
      Fiber f = fiber();
      pushFramesBottomUp(f, frameKinds, frameWords, frameRefs);
      int st;
      if (headKind == Apply.HEAD_WORD) {
        st = Apply.applyWord(f, pap, headW);
      } else if (headKind == Apply.HEAD_REF) {
        st = Apply.applyRef(f, pap, headR);
      } else {
        st = Apply.applyVoid(f, pap);
      }
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == undersatBy
          && laneWordsEqual(p, wantWords) && laneRefsEqual(p, wantRefs)
          && Arrays.equals(p.argReps(), wantReps)
          && p.argReps() == Pap.canonicalReps(wantMask, wantReps.length)
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check(nm, ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    } else {
      Fiber f = fiber();
      pushFramesBottomUp(f, frameKinds, frameWords, frameRefs);
      Pap p;
      try {
        p = stepAllFrames(f, pap, headKind, headW, headR);
      } catch (AssertionError e) {
        check(nm, false, e.getMessage());
        return;
      }
      boolean ok = p.fun == fun && p.arityLeft == undersatBy
          && laneWordsEqual(p, wantWords) && laneRefsEqual(p, wantRefs)
          && Arrays.equals(p.argReps(), wantReps)
          && p.argReps() == Pap.canonicalReps(wantMask, wantReps.length)
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check(nm, ok, "r0=" + papDesc(p));
    }
  }

  /** Push frames so that {@code kinds[0]} ends on top of the stack. */
  private static void pushFramesBottomUp(
      Fiber f, int[] kinds, long[] words, Object[] refs) {
    int wi = 0;
    int ri = 0;
    for (int i = kinds.length - 1; i >= 0; i--) {
      if (kinds[i] == Apply.HEAD_WORD) {
        pushWordFrame(f, words[wi++]);
      } else if (kinds[i] == Apply.HEAD_REF) {
        pushRefFrame(f, refs[ri++]);
      } else {
        pushVoidFrame(f);
      }
    }
    if (wi != words.length || ri != refs.length) {
      throw new AssertionError("frame lane miscount");
    }
  }

  /**
   * Saturating drain: exactly enough stacked frames to saturate enters the
   * function with zero intermediate PAPs in fast mode; the same lanes land
   * via stepwise frames in default mode (the last frame hits the new
   * {@code ApplyFrame.run} saturated shortcut).
   */
  private static void saturatingDrain() {
    Info fun = funInfo("w10-satdr", 1, 2, 3);
    Pap pap = Pap.ofFunction(fun);
    if (FAST_RUNTIME) {
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushWordFrame(f, 7L);
      // Stack top is the word frame; head is the ref.
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.CONTINUE || st == Abi.YIELD;
      ok = ok && f.next == fun
          && "x".equals(f.r[0]) && "z".equals(f.r[1]) && f.w[0] == 7L
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w10-satdr", ok, "status=" + st);
    } else {
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushWordFrame(f, 7L);
      int st = Apply.applyRef(f, pap, "x");
      boolean single = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.arityLeft == 2 && f.stackDepthRefs() == 3 && f.stackDepthWords() == 1;
      check("w10-satdr-single", single, "status=" + st);
      if (!single) {
        return;
      }
      int st2 = f.topInfo().code.run(0, f);
      boolean mid = st2 == Abi.RETURN && f.r[0] instanceof Pap.W1R1 p2
          && p2.isFlatEnv() && p2.arityLeft == 1 && p2.wordCount() == 1 && p2.wordAt(0) == 7L
          && p2.refCount() == 1 && "x".equals(p2.refAt(0));
      check("w10-satdr-mid", mid, "status=" + st2 + " r0=" + papDesc(f.r[0]));
      if (!mid) {
        return;
      }
      int st3 = f.topInfo().code.run(0, f);
      boolean ok = st3 == Abi.CONTINUE && f.next == fun
          && "x".equals(f.r[0]) && "z".equals(f.r[1]) && f.w[0] == 7L
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w10-satdr", ok, "status=" + st3);
    }
  }

  // -------------------------------------------------- boundaries and fuel

  /** Underflow boundaries (empty stack) and register-capacity refusals. */
  private static void boundaries() {
    // Undersaturation on an empty stack pops nothing and returns one PAP.
    {
      Info fun = funInfo("w10-bnd-empty", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyRef(f, pap, "x");
      check("w10-bnd-empty", st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.arityLeft == 3 && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
          "status=" + st);
    }
    // Word frame run consumes exactly its own slots.
    {
      Info fun = funInfo("w10-bnd-word", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 5L);
      f.r[0] = pap;
      int st = f.topInfo().code.run(0, f);
      check("w10-bnd-word", st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.arityLeft == 1 && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
          "status=" + st);
    }
    // Oversized word capture faults instead of overflowing registers.
    {
      Info fun = funInfo("w10-bnd-capv", 0, 0, 1);
      Info pi = Pap.descriptor("w10-bnd-capv-pap");
      long[] big = new long[257];
      byte[] reps = new byte[257];
      Arrays.fill(reps, Abi.REP_INT);
      Pap p = Pap.ofN(pi, fun, big, new Object[0], reps, 1);
      Fiber f = fiber();
      int st = Apply.applyVoid(f, p);
      check("w10-bnd-capv", st == Abi.FAULT, "status=" + st);
    }
    // Saturated ref image past capacity faults.
    {
      Info fun = funInfo("w10-bnd-capr", 0, 255, 257);
      Info pi = Pap.descriptor("w10-bnd-capr-pap");
      Object[] many = new Object[255];
      byte[] reps = new byte[255];
      Arrays.fill(reps, Abi.REP_REF);
      Pap p = Pap.ofN(pi, fun, new long[0], many, reps, 2);
      Fiber f = fiber();
      int st = Apply.applyRR(f, p, "a0", "a1");
      check("w10-bnd-capr", st == Abi.FAULT, "status=" + st);
    }
  }

  /** Tiny fuel: saturation yields in fast mode, continues in default mode. */
  private static void fuelBehavior() {
    // Saturated word apply on one fuel unit.
    {
      Info fun = funInfo("w10-fuel-w", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.applyWord(f, pap, 9L);
      boolean ok = FAST_RUNTIME
          ? (st == Abi.YIELD && f.next == fun && f.w[0] == 9L && f.fuel == 0)
          : (st == Abi.CONTINUE && f.next == fun && f.w[0] == 9L && f.fuel == 1);
      check("w10-fuel-w", ok, "status=" + st + " fuel=" + f.fuel);
    }
    // Saturated void apply on one fuel unit.
    {
      Info fun = funInfo("w10-fuel-v", 0, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.applyVoid(f, pap);
      boolean ok = FAST_RUNTIME
          ? (st == Abi.YIELD && f.next == fun && f.fuel == 0)
          : (st == Abi.CONTINUE && f.next == fun && f.fuel == 1);
      check("w10-fuel-v", ok, "status=" + st + " fuel=" + f.fuel);
    }
    // Undersaturation never debits fuel in either mode.
    {
      Info fun = funInfo("w10-fuel-u", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.applyRef(f, pap, "a0");
      check("w10-fuel-u", st == Abi.RETURN && f.fuel == 1
          && f.r[0] instanceof Pap, "status=" + st + " fuel=" + f.fuel);
    }
  }

  /**
   * Reserve failure raises without partial stack mutation: depths are
   * unchanged and every word/ref slot below {@code wsp}/{@code rsp} still
   * holds its prefill value (verified by popping the full stack after the
   * failure and comparing each slot in LIFO order).
   */
  private static void reserveFailure() {
    // Thunk two-arg push needs (0, 4); a nearly-full mixed stack raises.
    {
      Info fun = funInfo("w10-rsv-rr", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = new Thunk(Info.block(new DoneCode("w10-rsv-th"), 0, Abi.THUNK,
          "w10-rsv-th", 0, 0, 0, 0));
      t.publish(pap);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      if (!f.reserve(3, 61)) {
        check("w10-rsv-prefill", false, f.faultMessage());
        return;
      }
      for (int i = 0; i < 3; i++) {
        f.pushW(701L + i);
      }
      for (int i = 0; i < 61; i++) {
        f.pushR("rr" + i);
      }
      int st = Apply.applyRR(f, t, "a0", "a1");
      boolean ok = st == Abi.RAISE
          && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag())
          && f.r[0] == null
          && f.stackDepthWords() == 3 && f.stackDepthRefs() == 61;
      if (!ok) {
        check("w10-rsv-rr", false, "status=" + st + " fault=" + f.faultMessage());
      } else {
        // Pop-verify every preserved slot below wsp/rsp, refs then words.
        for (int i = 60; i >= 0 && ok; i--) {
          Object got = f.popR();
          ok = ("rr" + i).equals(got);
        }
        for (int i = 2; i >= 0 && ok; i--) {
          ok = f.popW() == 701L + i;
        }
        ok = ok && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-rsv-rr", ok, "status=" + st + " fault=" + f.faultMessage());
      }
    }
    // Void-on-thunk needs (0, 1) past a full stack with word frames below.
    {
      Info fun = funInfo("w10-rsv-v", 0, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = new Thunk(Info.block(new DoneCode("w10-rsv-thv"), 0, Abi.THUNK,
          "w10-rsv-thv", 0, 0, 0, 0));
      t.publish(pap);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      if (!f.reserve(0, 64)) {
        check("w10-rsv-prefill-v", false, f.faultMessage());
        return;
      }
      for (int i = 0; i < 4; i++) {
        f.pushW(801L + i);
        f.pushInfo(ApplyFrame.word());
      }
      for (int i = 0; i < 60; i++) {
        f.pushR("vpad" + i);
      }
      int st = Apply.applyVoid(f, t);
      boolean ok = st == Abi.RAISE
          && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag())
          && f.stackDepthWords() == 4 && f.stackDepthRefs() == 64;
      if (!ok) {
        check("w10-rsv-v", false, "status=" + st + " fault=" + f.faultMessage());
      } else {
        // Raw refs pop first, then each word frame (Info, then its word).
        for (int i = 59; i >= 0 && ok; i--) {
          ok = ("vpad" + i).equals(f.popR());
        }
        for (int i = 3; i >= 0 && ok; i--) {
          ok = f.topInfo() == ApplyFrame.word() && f.popR() == ApplyFrame.word()
              && f.popW() == 801L + i;
        }
        ok = ok && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-rsv-v", ok, "status=" + st + " fault=" + f.faultMessage());
      }
    }
  }

  // ------------------------------------------------- guards and checking

  /**
   * Armed guards (async delivery, allocation limit, skipped poll, deferred
   * and pending async, checking fibers) disable the in-place drain: the
   * head apply takes the single-step path with frames preserved, in both
   * modes. Checking fibers always clear unused lanes; plain fibers clear
   * unless fast mode skips the fill.
   */
  private static void guardsAndChecking() {
    guardCase("w10-guard-delivering", GuardKind.DELIVERING);
    guardCase("w10-guard-alloc", GuardKind.ALLOC);
    guardCase("w10-guard-skippoll", GuardKind.SKIPPOLL);
    guardCase("w10-guard-deferred", GuardKind.DEFERRED);
    guardCase("w10-guard-pending", GuardKind.PENDING);
    guardCase("w10-guard-checking", GuardKind.CHECKING);
    // Checking fibers always clear unused lanes on a saturating enter.
    {
      Info fun = funInfo("w10-chk-clear", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      Object sentinel = new Object();
      f.r[3] = sentinel;
      f.w[4] = 0xBEEFL;
      int st = Apply.applyRef(f, pap, "x");
      check("w10-chk-clear", st == Abi.CONTINUE && "x".equals(f.r[0])
          && f.next == fun && f.r[3] == null && f.w[4] == 0L, "status=" + st);
    }
    // Plain fibers: fast mode skips the fill, default mode clears.
    {
      Info fun = funInfo("w10-chk-plain", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[3] = sentinel;
      f.w[4] = 0xBEEFL;
      long fuelBefore = f.fuel;
      int st = Apply.applyRef(f, pap, "x");
      boolean lanesOk = FAST_RUNTIME
          ? (f.r[3] == sentinel && f.w[4] == 0xBEEFL)
          : (f.r[3] == null && f.w[4] == 0L);
      check("w10-chk-plain", saturatedOk(st, fuelBefore, f.fuel)
          && "x".equals(f.r[0]) && f.next == fun && lanesOk,
          "status=" + st + " r3=" + f.r[3] + " w4=" + f.w[4]);
    }
  }

  private enum GuardKind { DELIVERING, ALLOC, SKIPPOLL, DEFERRED, PENDING, CHECKING }

  private static void guardCase(String nm, GuardKind kind) {
    Info fun = funInfo(nm, 0, 8, 8);
    Pap pap = Pap.ofFunction(fun);
    Fiber f = kind == GuardKind.CHECKING ? checkingFiber() : fiber();
    switch (kind) {
      case DELIVERING: f.deliveringAsync = true; break;
      case ALLOC: f.allocLimitEnabled = true; break;
      case SKIPPOLL: f.skipAsyncPoll = true; break;
      case DEFERRED:
        f.deferredAsync = new AsyncReq(1, new HsException(nm, "x"), nm);
        break;
      case PENDING:
        f.enqueueAsync(new AsyncReq(2, new HsException(nm, "x"), nm));
        break;
      case CHECKING: break;
    }
    pushRefFrame(f, "z");
    long fuelBefore = f.fuel;
    int st = Apply.applyRef(f, pap, "x");
    boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap.R1 p
        && p.isFlatEnv() && p.arityLeft == 7 && p.refCount() == 1 && "x".equals(p.refAt(0))
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2
        && f.fuel == fuelBefore;
    check(nm, ok, "status=" + st + " r0=" + papDesc(f.r[0]));
  }

  // ------------------------------------------------------- frame shortcut

  /**
   * The {@code ApplyFrame.run} saturated shortcut (arityLeft == 1 PAP)
   * reaches exactly the same end state as the corresponding
   * {@code Apply.apply*} call, in both modes; undersaturated PAPs keep the
   * full path.
   */
  private static void frameShortcut() {
    // Word lane.
    {
      Info fun = funInfo("w10-sc-w", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber b = fiber();
      if (Apply.applyWord(b, pap, 10L) != Abi.RETURN) {
        check("w10-sc-w-build", false, "capture failed");
        return;
      }
      Pap p1 = (Pap) b.r[0];
      Fiber f1 = fiber();
      pushWordFrame(f1, 20L);
      f1.r[0] = p1;
      long fuelBefore = f1.fuel;
      int stFrame = f1.topInfo().code.run(0, f1);
      Fiber f2 = fiber();
      f2.fuel = fuelBefore;
      int stApply = Apply.applyWord(f2, p1, 20L);
      boolean ok = stFrame == stApply && f1.next == f2.next && f1.next == fun
          && f1.w[0] == f2.w[0] && f1.w[0] == 10L && f1.w[1] == f2.w[1]
          && f1.r[0] == null && f2.r[0] == null
          && f1.stackDepthWords() == 0 && f2.stackDepthWords() == 0
          && f1.stackDepthRefs() == 0 && f2.stackDepthRefs() == 0
          && f1.fuel == f2.fuel;
      check("w10-sc-w", ok, "frame=" + stFrame + " apply=" + stApply);
    }
    // Reference lane.
    {
      Info fun = funInfo("w10-sc-r", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber b = fiber();
      if (Apply.applyRef(b, pap, "a") != Abi.RETURN) {
        check("w10-sc-r-build", false, "capture failed");
        return;
      }
      Pap p1 = (Pap) b.r[0];
      Fiber f1 = fiber();
      pushRefFrame(f1, "c");
      f1.r[0] = p1;
      long fuelBefore = f1.fuel;
      int stFrame = f1.topInfo().code.run(0, f1);
      Fiber f2 = fiber();
      f2.fuel = fuelBefore;
      int stApply = Apply.applyRef(f2, p1, "c");
      boolean ok = stFrame == stApply && f1.next == f2.next && f1.next == fun
          && "a".equals(f1.r[0]) && "a".equals(f2.r[0])
          && "c".equals(f1.r[1]) && "c".equals(f2.r[1])
          && f1.stackDepthWords() == 0 && f2.stackDepthWords() == 0
          && f1.stackDepthRefs() == 0 && f2.stackDepthRefs() == 0
          && f1.fuel == f2.fuel;
      check("w10-sc-r", ok, "frame=" + stFrame + " apply=" + stApply);
    }
    // Void lane.
    {
      Info fun = funInfo("w10-sc-v", 1, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber b = fiber();
      if (Apply.applyWord(b, pap, 6L) != Abi.RETURN) {
        check("w10-sc-v-build", false, "capture failed");
        return;
      }
      Pap p1 = (Pap) b.r[0];
      Fiber f1 = fiber();
      pushVoidFrame(f1);
      f1.r[0] = p1;
      long fuelBefore = f1.fuel;
      int stFrame = f1.topInfo().code.run(0, f1);
      Fiber f2 = fiber();
      f2.fuel = fuelBefore;
      int stApply = Apply.applyVoid(f2, p1);
      boolean ok = stFrame == stApply && f1.next == f2.next && f1.next == fun
          && f1.w[0] == f2.w[0] && f1.w[0] == 6L
          && f1.stackDepthWords() == 0 && f2.stackDepthWords() == 0
          && f1.stackDepthRefs() == 0 && f2.stackDepthRefs() == 0
          && f1.fuel == f2.fuel;
      check("w10-sc-v", ok, "frame=" + stFrame + " apply=" + stApply);
    }
    // Undersaturated PAP through a frame: full path, one more PAP.
    {
      Info fun = funInfo("w10-sc-u", 0, 3, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f1 = fiber();
      pushRefFrame(f1, "b");
      f1.r[0] = pap;
      int stFrame = f1.topInfo().code.run(0, f1);
      Fiber f2 = fiber();
      int stApply = Apply.applyRef(f2, pap, "b");
      boolean ok = stFrame == stApply && stFrame == Abi.RETURN
          && f1.r[0] instanceof Pap p1 && f2.r[0] instanceof Pap p2
          && p1.arityLeft == 2 && p2.arityLeft == 2
          && Arrays.equals(p1.arrayRefsOrNull(), p2.arrayRefsOrNull())
          && f1.stackDepthRefs() == 0 && f2.stackDepthRefs() == 0;
      check("w10-sc-u", ok, "frame=" + stFrame + " apply=" + stApply);
    }
  }

  // ------------------------------------------------- 35-arity long drain
  //
  // P2 regression: a general-loop (k >= 5) drain whose suffix reaches past
  // 32 lanes must never pack the suffix into an int bitmask (Java shifts
  // wrap mod 32, so lane 32 would decode as lane 0). A REF head plus 32
  // WORD frames over a formal-35 function folds 33 lanes with argReps[0]
  // REF and argReps[1..32] INT; the old mask path reported argReps[32] as
  // REF. The saturating twin delivers the exact 35-lane payload.

  private static void longDrain35() {
    // Undersaturating: REF head + 32 WORD frames over formal 35.
    {
      Info fun = funInfo("w10-long35-u", 32, 1, 35);
      Pap pap = Pap.ofFunction(fun);
      long[] wantWords = new long[32];
      for (int j = 0; j < 32; j++) {
        wantWords[j] = 1031L - j; // pop order: top of stack holds 1031
      }
      byte[] wantReps = new byte[33];
      wantReps[0] = Abi.REP_REF;
      Arrays.fill(wantReps, 1, 33, Abi.REP_INT);
      if (FAST_RUNTIME) {
        Fiber f = fiber();
        for (int j = 0; j < 32; j++) {
          pushWordFrame(f, 1000L + j);
        }
        int st = Apply.applyRef(f, pap, "hx");
        Pap p = st == Abi.RETURN && f.r[0] instanceof Pap q ? q : null;
        boolean ok = p != null && p.fun == fun && p.arityLeft == 2
            && Arrays.equals(p.arrayWordsOrNull(), wantWords)
            && p.arrayRefsOrNull().length == 1 && "hx".equals(p.arrayRefsOrNull()[0])
            && Arrays.equals(p.argReps(), wantReps)
            && p.argReps()[32] == Abi.REP_INT
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-long35-u", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
      } else {
        Fiber f = fiber();
        for (int j = 0; j < 32; j++) {
          pushWordFrame(f, 1000L + j);
        }
        Pap p;
        try {
          p = stepAllFrames(f, pap, Apply.HEAD_REF, 0L, "hx");
        } catch (AssertionError e) {
          check("w10-long35-u", false, e.getMessage());
          return;
        }
        boolean ok = p.fun == fun && p.arityLeft == 2
            && Arrays.equals(p.arrayWordsOrNull(), wantWords)
            && p.arrayRefsOrNull().length == 1 && "hx".equals(p.arrayRefsOrNull()[0])
            && Arrays.equals(p.argReps(), wantReps)
            && p.argReps()[32] == Abi.REP_INT
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-long35-u", ok, "r0=" + papDesc(p));
      }
    }
    // Pre-captured prefix plus the long suffix: element fill starts after
    // a non-empty prefix (total 38 lanes, still exact).
    {
      Info fun = funInfo("w10-long35-p", 34, 4, 40);
      Pap pap = Pap.ofFunction(fun);
      Fiber b = fiber();
      // Capture W,R,W,R,W in application order.
      Object cur = pap;
      long[] preW = {11L, 22L, 33L};
      String[] preR = {"pr0", "pr1"};
      int[][] seq = {{0, -1}, {-1, 0}, {1, -1}, {-1, 1}, {2, -1}};
      for (int[] s : seq) {
        int st;
        if (s[0] >= 0) {
          st = Apply.applyWord(b, cur, preW[s[0]]);
        } else {
          st = Apply.applyRef(b, cur, preR[s[1]]);
        }
        if (st != Abi.RETURN || !(b.r[0] instanceof Pap)) {
          check("w10-long35-p-build", false, "status=" + st);
          return;
        }
        cur = b.r[0];
      }
      Pap pre = (Pap) cur;
      byte[] wantReps = new byte[38];
      byte[] preReps = {Abi.REP_INT, Abi.REP_REF, Abi.REP_INT, Abi.REP_REF, Abi.REP_INT};
      System.arraycopy(preReps, 0, wantReps, 0, 5);
      wantReps[5] = Abi.REP_REF;
      Arrays.fill(wantReps, 6, 38, Abi.REP_INT);
      long[] wantWords = new long[35];
      wantWords[0] = 11L;
      wantWords[1] = 22L;
      wantWords[2] = 33L;
      for (int j = 0; j < 32; j++) {
        wantWords[3 + j] = 2031L - j;
      }
      Object[] wantRefs = {"pr0", "pr1", "hy"};
      if (FAST_RUNTIME) {
        Fiber f = fiber();
        for (int j = 0; j < 32; j++) {
          pushWordFrame(f, 2000L + j);
        }
        int st = Apply.applyRef(f, pre, "hy");
        Pap p = st == Abi.RETURN && f.r[0] instanceof Pap q ? q : null;
        boolean ok = p != null && p.fun == fun && p.arityLeft == 2
            && Arrays.equals(p.arrayWordsOrNull(), wantWords) && Arrays.equals(p.arrayRefsOrNull(), wantRefs)
            && Arrays.equals(p.argReps(), wantReps)
            && p.argReps()[5] == Abi.REP_REF && p.argReps()[37] == Abi.REP_INT
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-long35-p", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
      } else {
        Fiber f = fiber();
        for (int j = 0; j < 32; j++) {
          pushWordFrame(f, 2000L + j);
        }
        Pap p;
        try {
          p = stepAllFrames(f, pre, Apply.HEAD_REF, 0L, "hy");
        } catch (AssertionError e) {
          check("w10-long35-p", false, e.getMessage());
          return;
        }
        boolean ok = p.fun == fun && p.arityLeft == 2
            && Arrays.equals(p.arrayWordsOrNull(), wantWords) && Arrays.equals(p.arrayRefsOrNull(), wantRefs)
            && Arrays.equals(p.argReps(), wantReps)
            && p.argReps()[5] == Abi.REP_REF && p.argReps()[37] == Abi.REP_INT
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-long35-p", ok, "r0=" + papDesc(p));
      }
    }
    // Saturating: REF head + 34 WORD frames over formal 35 enters exactly.
    {
      Info fun = funInfo("w10-long35-s", 34, 1, 35);
      Pap pap = Pap.ofFunction(fun);
      long[] wantWords = new long[34];
      for (int j = 0; j < 34; j++) {
        wantWords[j] = 3033L - j;
      }
      if (FAST_RUNTIME) {
        Fiber f = fiber();
        for (int j = 0; j < 34; j++) {
          pushWordFrame(f, 3000L + j);
        }
        long fuelBefore = f.fuel;
        int st = Apply.applyRef(f, pap, "sx");
        boolean ok = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && "sx".equals(f.r[0]) && Arrays.equals(
                Arrays.copyOf(f.w, 34), wantWords)
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-long35-s", ok, "status=" + st);
      } else {
        Fiber f = fiber();
        for (int j = 0; j < 34; j++) {
          pushWordFrame(f, 3000L + j);
        }
        int st = Apply.applyRef(f, pap, "sx");
        if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
          check("w10-long35-s", false, "head status=" + st);
          return;
        }
        while (f.stackDepthWords() != 0 || f.stackDepthRefs() != 0) {
          st = f.topInfo().code.run(0, f);
        }
        boolean ok = st == Abi.CONTINUE && f.next == fun
            && "sx".equals(f.r[0])
            && Arrays.equals(Arrays.copyOf(f.w, 34), wantWords)
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-long35-s", ok, "status=" + st);
      }
    }
  }

  // --------------------------------------------- spilled-segment boundary
  //
  // A fiber with tiny initial banks spills its first segment across an
  // UnderflowFrame link once pushes pass INITIAL_STACK slots; frames above
  // the link still drain exactly (k = 3, k = 4, and the k >= 5 general
  // loop), and the saturated ApplyFrame.run shortcut works with the link
  // directly underneath. Pads below the link are never folded or lost.

  /** Ref pads filling one segment: the next push spills. Test-only. */
  private static final int SPILL_PADS = Abi.INITIAL_STACK / 2;

  private static Fiber tinyFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false, 64);
  }

  private static void spilledSegment() {
    // k = 3 over the link: REF head over [REF, WORD, VOID].
    spillDrain("w10-spill-k3", Apply.HEAD_REF, 0L, "tx",
        new int[] {Apply.HEAD_REF, Apply.HEAD_WORD, Apply.HEAD_VOID},
        new long[] {7L}, new Object[] {"ty"},
        new long[] {7L}, new Object[] {"tx", "ty"},
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_INT});
    // k = 4 over the link: WORD head over [WORD, REF, VOID, WORD].
    spillDrain("w10-spill-k4", Apply.HEAD_WORD, 3L, null,
        new int[] {Apply.HEAD_WORD, Apply.HEAD_REF, Apply.HEAD_VOID, Apply.HEAD_WORD},
        new long[] {40L, 30L}, new Object[] {"tz"},
        new long[] {3L, 30L, 40L}, new Object[] {"tz"},
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_REF, Abi.REP_INT});
    // k = 6 over the link: general loop, REF head over [R, W, R, V, W, R].
    spillDrain("w10-spill-k6", Apply.HEAD_REF, 0L, "hx",
        new int[] {Apply.HEAD_REF, Apply.HEAD_WORD, Apply.HEAD_REF,
            Apply.HEAD_VOID, Apply.HEAD_WORD, Apply.HEAD_REF},
        new long[] {80L, 70L}, new Object[] {"w", "z", "y"},
        new long[] {70L, 80L}, new Object[] {"hx", "y", "z", "w"},
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_INT,
            Abi.REP_REF, Abi.REP_INT, Abi.REP_REF});
    spillShortcut();
  }

  /**
   * One spilled drain: {@code SPILL_PADS} ref pads fill the bottom segment,
   * then {@code kinds[0]} sits directly above the UnderflowFrame link.
   * The head apply folds exactly the stacked frames (never the pads).
   */
  private static void spillDrain(
      String nm, int headKind, long headW, Object headR,
      int[] kinds, long[] pushWords, Object[] pushRefs,
      long[] wantWords, Object[] wantRefs, byte[] wantReps) {
    int k = kinds.length;
    int formal = 40;
    int wantLeft = formal - 1 - k;
    int wantMask = 0;
    for (int i = 0; i < wantReps.length; i++) {
      if (wantReps[i] == Abi.REP_REF) {
        wantMask |= (1 << i);
      }
    }
    if (FAST_RUNTIME) {
      Fiber f = tinyFiber();
      for (int i = 0; i < SPILL_PADS; i++) {
        pushRefFrame(f, "pad" + i);
      }
      pushFramesBottomUp(f, kinds, pushWords, pushRefs);
      Info fun = funInfo(nm, 32, 4, formal);
      Pap pap = Pap.ofFunction(fun);
      int st;
      if (headKind == Apply.HEAD_WORD) {
        st = Apply.applyWord(f, pap, headW);
      } else if (headKind == Apply.HEAD_REF) {
        st = Apply.applyRef(f, pap, headR);
      } else {
        st = Apply.applyVoid(f, pap);
      }
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == wantLeft
          && laneWordsEqual(p, wantWords) && laneRefsEqual(p, wantRefs)
          && Arrays.equals(p.argReps(), wantReps)
          && p.argReps() == Pap.canonicalReps(wantMask, wantReps.length)
          && f.stackDepthWords() == 0
          && f.stackDepthRefs() == 2 * SPILL_PADS + 2
          && f.contiguousApplyFrameCount(10000) == 0;
      check(nm, ok, "status=" + st + " r0=" + papDesc(f.r[0])
          + " depths=" + f.stackDepthWords() + "/" + f.stackDepthRefs());
    } else {
      Fiber f = tinyFiber();
      for (int i = 0; i < SPILL_PADS; i++) {
        pushRefFrame(f, "pad" + i);
      }
      pushFramesBottomUp(f, kinds, pushWords, pushRefs);
      Info fun = funInfo(nm, 32, 4, formal);
      Pap pap = Pap.ofFunction(fun);
      int st;
      if (headKind == Apply.HEAD_WORD) {
        st = Apply.applyWord(f, pap, headW);
      } else if (headKind == Apply.HEAD_REF) {
        st = Apply.applyRef(f, pap, headR);
      } else {
        st = Apply.applyVoid(f, pap);
      }
      if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
        check(nm, false, "head status=" + st);
        return;
      }
      for (int i = 0; i < k; i++) {
        st = f.topInfo().code.run(0, f);
        if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
          check(nm, false, "frame " + i + " status=" + st);
          return;
        }
      }
      Pap p = (Pap) f.r[0];
      boolean ok = p.fun == fun && p.arityLeft == wantLeft
          && laneWordsEqual(p, wantWords) && laneRefsEqual(p, wantRefs)
          && Arrays.equals(p.argReps(), wantReps)
          && p.argReps() == Pap.canonicalReps(wantMask, wantReps.length)
          && f.stackDepthWords() == 0
          && f.stackDepthRefs() == 2 * SPILL_PADS + 2
          && f.contiguousApplyFrameCount(10000) == 0;
      check(nm, ok, "r0=" + papDesc(p)
          + " depths=" + f.stackDepthWords() + "/" + f.stackDepthRefs());
    }
  }

  /**
   * The saturated {@code ApplyFrame.run} shortcut with the UnderflowFrame
   * link directly underneath: each lane enters exactly, pads and the link
   * stay in place, and running the link restores the bottom segment.
   */
  private static void spillShortcut() {
    spillShortcutLane("w10-spill-sc-w", Apply.HEAD_WORD, 20L, "arg-ignored");
    spillShortcutLane("w10-spill-sc-r", Apply.HEAD_REF, 0L, "c");
    spillShortcutLane("w10-spill-sc-v", Apply.HEAD_VOID, 0L, null);
  }

  private static void spillShortcutLane(String nm, int lane, long w, Object r) {
    Info fun;
    Pap p1;
    {
      Fiber b = fiber();
      if (lane == Apply.HEAD_WORD) {
        fun = funInfo(nm, 2, 0, 2);
        if (Apply.applyWord(b, Pap.ofFunction(fun), 10L) != Abi.RETURN) {
          check(nm + "-build", false, "word capture failed");
          return;
        }
      } else if (lane == Apply.HEAD_REF) {
        fun = funInfo(nm, 0, 2, 2);
        if (Apply.applyRef(b, Pap.ofFunction(fun), "a") != Abi.RETURN) {
          check(nm + "-build", false, "ref capture failed");
          return;
        }
      } else {
        fun = funInfo(nm, 1, 0, 2);
        if (Apply.applyWord(b, Pap.ofFunction(fun), 6L) != Abi.RETURN) {
          check(nm + "-build", false, "void capture failed");
          return;
        }
      }
      p1 = (Pap) b.r[0];
    }
    Fiber f = tinyFiber();
    for (int i = 0; i < SPILL_PADS; i++) {
      pushRefFrame(f, "pad" + i);
    }
    if (lane == Apply.HEAD_WORD) {
      pushWordFrame(f, w);
    } else if (lane == Apply.HEAD_REF) {
      pushRefFrame(f, r);
    } else {
      pushVoidFrame(f);
    }
    f.r[0] = p1;
    long fuelBefore = f.fuel;
    int st = f.topInfo().code.run(0, f);
    boolean entered;
    if (lane == Apply.HEAD_WORD) {
      entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 10L && f.w[1] == w;
    } else if (lane == Apply.HEAD_REF) {
      entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a".equals(f.r[0]) && r.equals(f.r[1]);
    } else {
      entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 6L;
    }
    entered = entered && f.stackDepthWords() == 0
        && f.stackDepthRefs() == 2 * SPILL_PADS + 2
        && f.contiguousApplyFrameCount(10000) == 0;
    check(nm, entered, "status=" + st);
    if (!entered) {
      return;
    }
    // The link is on top now: running it restores the pad segment.
    int st2 = f.topInfo().code.run(0, f);
    boolean restored = st2 == Abi.RETURN
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2 * SPILL_PADS
        && f.topInfo() == ApplyFrame.ref();
    check(nm + "-restore", restored, "status=" + st2);
  }

  // ------------------------------------------------- shortcut fuel check
  //
  // Explicit one-fuel exhaustion on the ApplyFrame.run arityLeft == 1
  // shortcut: the saturating enterWithVoid/Word/Ref debits the last fuel
  // unit, so fast mode yields while default mode continues with fuel
  // untouched.

  private static void shortcutFuel() {
    shortcutFuelLane("w10-scf-w", Apply.HEAD_WORD, 20L, "arg-ignored");
    shortcutFuelLane("w10-scf-r", Apply.HEAD_REF, 0L, "c");
    shortcutFuelLane("w10-scf-v", Apply.HEAD_VOID, 0L, null);
  }

  private static void shortcutFuelLane(String nm, int lane, long w, Object r) {
    Info fun;
    Pap p1;
    {
      Fiber b = fiber();
      if (lane == Apply.HEAD_WORD) {
        fun = funInfo(nm, 2, 0, 2);
        if (Apply.applyWord(b, Pap.ofFunction(fun), 10L) != Abi.RETURN) {
          check(nm + "-build", false, "word capture failed");
          return;
        }
      } else if (lane == Apply.HEAD_REF) {
        fun = funInfo(nm, 0, 2, 2);
        if (Apply.applyRef(b, Pap.ofFunction(fun), "a") != Abi.RETURN) {
          check(nm + "-build", false, "ref capture failed");
          return;
        }
      } else {
        fun = funInfo(nm, 1, 0, 2);
        if (Apply.applyWord(b, Pap.ofFunction(fun), 6L) != Abi.RETURN) {
          check(nm + "-build", false, "void capture failed");
          return;
        }
      }
      p1 = (Pap) b.r[0];
    }
    Fiber f = fuelFiber(1);
    if (lane == Apply.HEAD_WORD) {
      pushWordFrame(f, w);
    } else if (lane == Apply.HEAD_REF) {
      pushRefFrame(f, r);
    } else {
      pushVoidFrame(f);
    }
    f.r[0] = p1;
    int st = f.topInfo().code.run(0, f);
    boolean lanes;
    if (lane == Apply.HEAD_WORD) {
      lanes = f.w[0] == 10L && f.w[1] == w;
    } else if (lane == Apply.HEAD_REF) {
      lanes = "a".equals(f.r[0]) && r.equals(f.r[1]);
    } else {
      lanes = f.w[0] == 6L;
    }
    boolean ok = FAST_RUNTIME
        ? (st == Abi.YIELD && f.next == fun && f.fuel == 0 && lanes)
        : (st == Abi.CONTINUE && f.next == fun && f.fuel == 1 && lanes);
    check(nm, ok && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
        "status=" + st + " fuel=" + f.fuel);
  }

  /**
   * W13-fix: saturating Pap calls take the scalar direct entry with ZERO
   * {@code long[]}/{@code Object[]} allocation. Each shape below builds a
   * {@code $direct}-capable callee (one shared {@code DirectProbe} code with
   * per-label entries, resolved through {@link Info#directEntry()}), then
   * saturates it through the matching {@link Apply} entrypoint. Fast mode
   * must answer with the direct body's own status (proving the direct path
   * ran, not the register path) while allocating nothing on the calling
   * thread across 50k saturating calls; default mode keeps the register
   * path ({@code CONTINUE} with {@code f.next} set) with identical lanes.
   */
  public static final class DirectProbe extends Code {
    static long seenW0;
    static long seenW1;
    static Object seenR0;
    static Object seenR1;

    static void reset() {
      seenW0 = 0;
      seenW1 = 0;
      seenR0 = null;
      seenR1 = null;
    }

    /** Label 0, shape (0 words, 0 refs). */
    public int b0$direct(Fiber f) {
      f.r[0] = "w10-d0";
      return Abi.RETURN;
    }

    /** Label 1, shape (1 word, 0 refs). */
    public int b1$direct(Fiber f, long w) {
      seenW0 = w;
      f.r[0] = "w10-dw";
      return Abi.RETURN;
    }

    /** Label 2, shape (0 words, 1 ref). */
    public int b2$direct(Fiber f, Object r) {
      seenR0 = r;
      f.r[0] = "w10-dr";
      return Abi.RETURN;
    }

    /** Label 3, shape (2 words, 0 refs). */
    public int b3$direct(Fiber f, long w0, long w1) {
      seenW0 = w0;
      seenW1 = w1;
      f.r[0] = "w10-dww";
      return Abi.RETURN;
    }

    /** Label 4, shape (0 words, 2 refs). */
    public int b4$direct(Fiber f, Object r0, Object r1) {
      seenR0 = r0;
      seenR1 = r1;
      f.r[0] = "w10-drr";
      return Abi.RETURN;
    }

    /** Label 5, shape (1 word, 1 ref). */
    public int b5$direct(Fiber f, long w, Object r) {
      seenW0 = w;
      seenR0 = r;
      f.r[0] = "w10-dwr";
      return Abi.RETURN;
    }

    @Override
    public int runDirect0(int label, Fiber f) {
      if (label == 0) {
        return b0$direct(f);
      }
      return super.runDirect0(label, f);
    }

    @Override
    public int runDirectW1(int label, Fiber f, long w) {
      if (label == 1) {
        return b1$direct(f, w);
      }
      return super.runDirectW1(label, f, w);
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r) {
      if (label == 2) {
        return b2$direct(f, r);
      }
      return super.runDirectR1(label, f, r);
    }

    @Override
    public int runDirectW2(int label, Fiber f, long w0, long w1) {
      if (label == 3) {
        return b3$direct(f, w0, w1);
      }
      return super.runDirectW2(label, f, w0, w1);
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 4) {
        return b4$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int runDirectW1R1(int label, Fiber f, long w, Object r) {
      if (label == 5) {
        return b5$direct(f, w, r);
      }
      return super.runDirectW1R1(label, f, w, r);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static final DirectProbe DIRECT_PROBE = new DirectProbe();

  private static Info directFun(String name, int label, int words, int refs, int arity) {
    return Info.blockWithFormal(DIRECT_PROBE, label, Abi.FUNCTION, name,
        words, refs, arity, 0, 0);
  }

  private static com.sun.management.ThreadMXBean allocationBean() {
    return AllocationBean.HOLDER;
  }

  private static final class AllocationBean {
    static final com.sun.management.ThreadMXBean HOLDER =
        java.lang.management.ManagementFactory.getPlatformMXBean(
            com.sun.management.ThreadMXBean.class);
  }

  private static void saturatingDirectZeroAlloc() {
    if (FAST_RUNTIME && !allocationBean().isThreadAllocatedMemorySupported()) {
      check("w10-sat-direct-alloc-supported", false, "thread allocated memory unsupported");
      return;
    }
    // Settle the thread-allocated-bytes counter: its first reads lazily
    // initialize management internals on the calling thread (kilobytes,
    // once), which must not pollute the per-shape zero-alloc windows below.
    for (int i = 0; i < 10; i++) {
      allocationBean().getCurrentThreadAllocatedBytes();
    }
    Info funVoid = directFun("w10-dvoid", 0, 0, 0, 1);
    saturatingDirectShape("w10-sat-direct-void", funVoid, Pap.ofFunction(funVoid), false);
    Info funW = directFun("w10-dw", 1, 1, 0, 1);
    saturatingDirectShape("w10-sat-direct-word", funW, Pap.ofFunction(funW), false);
    Info funR = directFun("w10-dr", 2, 0, 1, 1);
    saturatingDirectShape("w10-sat-direct-ref", funR, Pap.ofFunction(funR), false);
    Info funWW = directFun("w10-dww", 3, 2, 0, 2);
    saturatingDirectShape("w10-sat-direct-ww", funWW, Pap.ofFunction(funWW), false);
    Info funRR = directFun("w10-drr", 4, 0, 2, 2);
    saturatingDirectShape("w10-sat-direct-rr", funRR, Pap.ofFunction(funRR), false);
    Info funWR = directFun("w10-dwr", 5, 1, 1, 2);
    saturatingDirectShape("w10-sat-direct-wr", funWR, Pap.ofFunction(funWR), false);
    saturatingDirectShape("w10-sat-direct-rw", funWR, Pap.ofFunction(funWR), true);
  }

  /**
   * One saturating shape: warm the direct path, verify lanes and status,
   * then assert zero thread allocation across 50k saturating calls (fast
   * mode only; default mode asserts the register-path parity instead). One
   * dedicated fiber serves all calls of the shape (ample fuel, no per-call
   * fiber allocation in the measurement), and the zero-alloc window may
   * retry: the property under test is steady-state allocation-freedom, and
   * one-time VM noise (JIT-threshold activity on the first measured window)
   * must not fail it, while any genuine per-call leak fails every attempt.
   */
  private static void saturatingDirectShape(String nm, Info fun, Pap pap, boolean useRW) {
    // The bound $direct entry must resolve, or the direct path is closed.
    java.lang.invoke.MethodHandle entry = fun.directEntry();
    check(nm + "-entry", entry != null, "no direct entry for " + fun.name);
    if (entry == null) {
      return;
    }
    Fiber f = new Fiber(1L << 40, Abi.DEFAULT_STACK_LIMIT, false);
    // Warmup: settle JIT and lazy resolution before measuring.
    for (int k = 0; k < 20_000; k++) {
      int st = saturateOnce(f, fun, pap, k, useRW);
      if (st != (FAST_RUNTIME ? Abi.RETURN : Abi.CONTINUE)) {
        check(nm + "-warmup", false, "status=" + st);
        return;
      }
    }
    DirectProbe.reset();
    int expect = FAST_RUNTIME ? Abi.RETURN : Abi.CONTINUE;
    int st = saturateOnce(f, fun, pap, 0x1234, useRW);
    boolean lanes = checkSaturatedLanes(fun);
    check(nm + "-lanes", st == expect && lanes, "status=" + st + " fun=" + fun.name);
    if (!FAST_RUNTIME) {
      return;
    }
    long best = -1;
    int bad = 0;
    for (int attempt = 0; attempt < 3; attempt++) {
      long before = allocationBean().getCurrentThreadAllocatedBytes();
      for (int k = 0; k < 50_000; k++) {
        if (saturateOnce(f, fun, pap, k, useRW) != Abi.RETURN) {
          bad++;
        }
      }
      long delta = allocationBean().getCurrentThreadAllocatedBytes() - before;
      if (best < 0 || delta < best) {
        best = delta;
      }
      if (delta == 0L) {
        break;
      }
    }
    check(nm + "-status", bad == 0, "bad=" + bad);
    check(nm + "-zero-alloc", best == 0L, "allocated=" + best + "B over 50k saturating calls");
  }

  /** One saturating call through the matching Apply entrypoint. */
  private static int saturateOnce(Fiber f, Info fun, Pap pap, long k, boolean useRW) {
    Object r0 = "r0";
    Object r1 = "r1";
    if (fun.wordArgs == 0 && fun.refArgs == 0) {
      return Apply.applyVoid(f, pap);
    }
    if (fun.wordArgs == 1 && fun.refArgs == 0) {
      return Apply.applyWord(f, pap, k);
    }
    if (fun.wordArgs == 0 && fun.refArgs == 1) {
      return Apply.applyRef(f, pap, r0);
    }
    if (fun.wordArgs == 2 && fun.refArgs == 0) {
      return Apply.applyWW(f, pap, k, k + 1);
    }
    if (fun.wordArgs == 0 && fun.refArgs == 2) {
      return Apply.applyRR(f, pap, r0, r1);
    }
    if (fun.wordArgs == 1 && fun.refArgs == 1) {
      // WR and RW share the (1, 1) shape; the flag picks the entrypoint.
      return useRW ? Apply.applyRW(f, pap, r0, k) : Apply.applyWR(f, pap, k, r0);
    }
    throw new IllegalArgumentException("shape " + fun.name);
  }

  /** Whether the last saturateOnce call installed the expected lanes. */
  private static boolean checkSaturatedLanes(Info fun) {
    if (!FAST_RUNTIME) {
      // Register path: the callee is entered, not run; lanes land in the
      // register file per Pap.enterWith* (verified by the w10 suites).
      return true;
    }
    if (fun.wordArgs == 0 && fun.refArgs == 0) {
      return true;
    }
    if (fun.wordArgs == 1 && fun.refArgs == 0) {
      return DirectProbe.seenW0 == 0x1234;
    }
    if (fun.wordArgs == 0 && fun.refArgs == 1) {
      return "r0".equals(DirectProbe.seenR0);
    }
    if (fun.wordArgs == 2 && fun.refArgs == 0) {
      return DirectProbe.seenW0 == 0x1234 && DirectProbe.seenW1 == 0x1235;
    }
    if (fun.wordArgs == 0 && fun.refArgs == 2) {
      return "r0".equals(DirectProbe.seenR0) && "r1".equals(DirectProbe.seenR1);
    }
    if (fun.wordArgs == 1 && fun.refArgs == 1) {
      return DirectProbe.seenW0 == 0x1234 && "r0".equals(DirectProbe.seenR0);
    }
    return false;
  }
}
