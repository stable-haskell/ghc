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
 * debit). The Makefile runs this check in both modes.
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
    return "Pap(left=" + p.arityLeft + " words=" + Arrays.toString(p.words)
        + " refs=" + Arrays.toString(p.refs) + " reps=" + Arrays.toString(p.argReps) + ")";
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
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p2
          && p2.arityLeft == 1 && p2.words.length == 1 && p2.words[0] == 7L
          && p2.refs.length == 0 && f.fuel == fuelBefore;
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
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 2 && p.refs.length == 1 && "v".equals(p.refs[0])
            && p.argReps.length == 1 && p.argReps[0] == Abi.REP_REF
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w10-vu-vr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
      } else {
        boolean single = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 3 && p.refs.length == 0 && f.stackDepthRefs() == 2;
        check("w10-vu-vr-single", single, "status=" + st + " r0=" + papDesc(f.r[0]));
        if (!single) {
          return;
        }
        int st2 = f.topInfo().code.run(0, f);
        boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p2
            && p2.arityLeft == 2 && p2.refs.length == 1 && "v".equals(p2.refs[0])
            && p2.argReps.length == 1 && p2.argReps[0] == Abi.REP_REF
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
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && p.refs.length == 1 && "a1".equals(p.refs[0])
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
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && p.words.length == 1 && p.words[0] == 11L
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
          && Arrays.equals(p.words, wantWords) && Arrays.equals(p.refs, wantRefs)
          && Arrays.equals(p.argReps, wantReps)
          && p.argReps == Pap.canonicalReps(wantMask, wantReps.length)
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
          && Arrays.equals(p.words, wantWords) && Arrays.equals(p.refs, wantRefs)
          && Arrays.equals(p.argReps, wantReps)
          && p.argReps == Pap.canonicalReps(wantMask, wantReps.length)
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
      boolean mid = st2 == Abi.RETURN && f.r[0] instanceof Pap p2
          && p2.arityLeft == 1 && p2.words.length == 1 && p2.words[0] == 7L
          && p2.refs.length == 1 && "x".equals(p2.refs[0]);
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
      Pap p = new Pap(pi, fun, big, new Object[0], reps, 1);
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
      Pap p = new Pap(pi, fun, new long[0], many, reps, 2);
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

  /** Reserve failure raises without partial stack mutation. */
  private static void reserveFailure() {
    // Thunk two-arg push needs (0, 4); a nearly-full stack raises.
    {
      Info fun = funInfo("w10-rsv-rr", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = new Thunk(Info.block(new DoneCode("w10-rsv-th"), 0, Abi.THUNK,
          "w10-rsv-th", 0, 0, 0, 0));
      t.publish(pap);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      if (!f.reserve(0, 63)) {
        check("w10-rsv-prefill", false, f.faultMessage());
        return;
      }
      for (int i = 0; i < 63; i++) {
        f.pushR("pad" + i);
      }
      int st = Apply.applyRR(f, t, "a0", "a1");
      boolean ok = st == Abi.RAISE
          && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag())
          && f.r[0] == null
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 63;
      check("w10-rsv-rr", ok, "status=" + st + " fault=" + f.faultMessage());
    }
    // Void-on-thunk needs (0, 1) past a full stack.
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
      for (int i = 0; i < 64; i++) {
        f.pushR("pad" + i);
      }
      int st = Apply.applyVoid(f, t);
      boolean ok = st == Abi.RAISE
          && f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag())
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 64;
      check("w10-rsv-v", ok, "status=" + st + " fault=" + f.faultMessage());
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
    boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
        && p.arityLeft == 7 && p.refs.length == 1 && "x".equals(p.refs[0])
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
          && Arrays.equals(p1.refs, p2.refs)
          && f1.stackDepthRefs() == 0 && f2.stackDepthRefs() == 0;
      check("w10-sc-u", ok, "frame=" + stFrame + " apply=" + stApply);
    }
  }
}
