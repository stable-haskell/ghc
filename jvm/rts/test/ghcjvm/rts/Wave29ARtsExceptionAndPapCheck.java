// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 29A RTS-level fast-path checks:
 * (1) zero-lookup {@code MutableCallSite} in {@link Pap#isFlatPapEnabled()},
 * (2) atomic single-reserve {@link CatchFrame#pushCompiledWithPop}, and
 * (3) per-{@link Fiber} {@link Fiber#raiseUser} wrapper reuse + scrub on
 * {@link Fiber#clearCachedUserException()} and {@code releaseDoneStorage}
 * (INV-HEAP-001/002).
 */
public final class Wave29ARtsExceptionAndPapCheck {
  private static int checks;

  private static void check(String label, boolean cond) {
    checks++;
    if (!cond) {
      throw new AssertionError("Wave29ARtsExceptionAndPapCheck failed: " + label);
    }
  }

  public static void main(String[] args) {
    checkPapCallSiteToggle();
    checkFusedCatchPushAndOverflowAtomicity();
    checkRaiseUserReuseAndHeapScrub();
    System.out.println("Wave29ARtsExceptionAndPapCheck OK (" + checks + " checks)");
  }

  private static void checkPapCallSiteToggle() {
    boolean orig = Pap.isFlatPapEnabled();
    String savedProp = System.getProperty("ghcjvm.rts.flatPap");
    Code dummyCode =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        };
    Info dummyFun =
        Info.blockWithFormal(dummyCode, 0, Abi.FUNCTION, "w29a-fun", 0, 2, 2, 0, 0);
    Info papDesc = Pap.descriptor("w29a-pap");
    try {
      Pap.setFlatPapEnabled(true);
      // Mutating system property alone does not flip the constant-folded call site.
      System.setProperty("ghcjvm.rts.flatPap", "false");
      check("pap callsite ignores raw property mutation", Pap.isFlatPapEnabled());
      Pap flatR1 = Pap.ofR1(papDesc, dummyFun, "x", Pap.canonicalReps(0, 1), 1);
      Pap flatW1 = Pap.ofW1(papDesc, dummyFun, 42L, new byte[] {Abi.REP_INT}, 1);
      check("pap flat R1 allocated when enabled", flatR1 instanceof Pap.R1);
      check("pap flat W1 allocated when enabled", flatW1 instanceof Pap.W1);

      Pap.setFlatPapEnabled(false);
      check("pap callsite flips false", !Pap.isFlatPapEnabled());
      Pap boxedR1 = Pap.ofR1(papDesc, dummyFun, "x", Pap.canonicalReps(0, 1), 1);
      Pap boxedW1 = Pap.ofW1(papDesc, dummyFun, 42L, new byte[] {Abi.REP_INT}, 1);
      check("pap N allocated for R1 when disabled", boxedR1 instanceof Pap.N);
      check("pap N allocated for W1 when disabled", boxedW1 instanceof Pap.N);

      Pap.setFlatPapEnabled(true);
      check("pap callsite flips back true", Pap.isFlatPapEnabled());
    } finally {
      if (savedProp == null) {
        System.clearProperty("ghcjvm.rts.flatPap");
      } else {
        System.setProperty("ghcjvm.rts.flatPap", savedProp);
      }
      Pap.setFlatPapEnabled(orig);
    }
  }

  private static void checkFusedCatchPushAndOverflowAtomicity() {
    Code noop =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        };
    Info tramp = Info.block(noop, 0, Abi.RETURN_POINT, "<w29a-tramp>", 0, 2, 0, 0);
    Info pop = Info.block(noop, 1, Abi.RETURN_POINT, "<w29a-pop>", 0, 1, 0, 0);

    // 1. Happy path: 1 word + 4 refs pushed in exact bottom-to-top frame order.
    Fiber f = new Fiber(1000, 64, true);
    int wsp0 = f.stackDepthWords();
    int rsp0 = f.stackDepthRefs();
    Object handler = new Object();
    boolean ok = CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.MASKED_INTERRUPTIBLE, pop);
    check("fused pushCompiledWithPop succeeds", ok);
    check("fused push advances wsp by 1", f.stackDepthWords() == wsp0 + 1);
    check("fused push advances rsp by 4", f.stackDepthRefs() == rsp0 + 4);
    check("top ref is popCatch", f.popR() == pop);
    check("next ref is COMPILED catch frame", f.popR() == CatchFrame.compiledFrame());
    check("next ref is trampoline", f.popR() == tramp);
    check("bottom ref is handler", f.popR() == handler);
    check("saved word is savedMask", f.popW() == Abi.MASKED_INTERRUPTIBLE);

    // 2. Overflow atomicity: cap stack at maxWords=16, maxRefs=16, fill to 13 refs so
    //    3 refs would fit (old pushCompiled) while 4 refs fail (fused reserve(1, 4)):
    //    neither frame may land!
    Fiber tight = new Fiber(1000, 16, false);
    while (tight.stackDepthRefs() < 13) {
      check("pad reserve", tight.reserve(0, 1));
      tight.pushR("pad");
    }
    int tw0 = tight.stackDepthWords();
    int tr0 = tight.stackDepthRefs();
    boolean overflowed =
        CatchFrame.pushCompiledWithPop(tight, tramp, handler, Abi.UNMASKED, pop);
    check("fused push fails when 4th ref exceeds maxStack", !overflowed);
    check("fused push leaves wsp untouched on failure", tight.stackDepthWords() == tw0);
    check("fused push leaves rsp untouched on failure", tight.stackDepthRefs() == tr0);
    check(
        "fused push arms STACK_OVERFLOW on failure",
        tight.raised != null && HsException.STACK_OVERFLOW.equals(tight.raised.tag()));
  }

  private static void checkRaiseUserReuseAndHeapScrub() {
    Fiber f1 = new Fiber(1000, 64, true);
    Fiber f2 = new Fiber(1000, 64, true);
    Object excA = new Object();
    Object excB = new Object();

    int s1 = f1.raiseUser(excA);
    check("raiseUser returns Abi.RAISE", s1 == Abi.RAISE);
    HsException w1 = f1.raised;
    check("raiseUser wraps USER payload", w1 != null && w1.payload() == excA);
    check("cached wrapper stored", f1.peekCachedUserExceptionForTest() == w1);

    // Simulate catch clearing f.raised, followed by bracket_ rethrowing excA.
    f1.raised = null;
    f1.raiseUser(excA);
    HsException w2 = f1.raised;
    check("re-raising identical closure reuses HsException instance", w2 == w1);

    // Different closure allocates a distinct wrapper.
    f1.raised = null;
    f1.raiseUser(excB);
    HsException w3 = f1.raised;
    check("different closure allocates fresh wrapper", w3 != w1 && w3.payload() == excB);

    // Separate fiber never shares cached wrapper state.
    f2.raiseUser(excB);
    check("per-fiber wrapper isolation", f2.raised != w3 && f2.raised.payload() == excB);

    // Reachability/GC scrub clears cached wrapper on a live fiber (INV-HEAP-001/002).
    f1.raised = null;
    f1.clearCachedUserException();
    check(
        "clearCachedUserException scrubs live fiber cell",
        f1.peekCachedUserExceptionForTest() == null);

    // Fiber termination also scrubs cached wrapper.
    f2.raised = null;
    f2.releaseDoneStorage();
    check(
        "releaseDoneStorage scrubs done fiber cell",
        f2.peekCachedUserExceptionForTest() == null);
  }
}
