// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 33L Gate-1 check: O(1) {@code shapeTag} count matching in
 * {@link ApplyBootstrap} across all 9 flat {@link Pap} subclasses plus
 * {@link Pap.N}, batched {@link CatchFrame#pushCompiledWithPop} /
 * {@link CatchFrame#popCompiledInline} / {@link CatchFrame#tryUnwindSyncRaiseInline},
 * unrolled {@link Thunk#unwrapIfCon}, and {@link KillThreadOps#canResumeInline}
 * safety gates.
 */
public final class Wave33LApplyPicKillThreadCatchCheck {
  private Wave33LApplyPicKillThreadCatchCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static final Code DUMMY_CODE =
      new Code() {
        @Override
        public int run(int label, Fiber f) {
          return Abi.RETURN;
        }

        @Override
        public Info info(int label) {
          return Info.block(this, label, Abi.RETURN_POINT, "<w33l-ret>", 0, 0, 0, 0);
        }
      };

  private static byte[] reps(int cw, int cr) {
    byte[] out = new byte[cw + cr];
    for (int i = 0; i < cw; i++) {
      out[i] = Abi.REP_WORD;
    }
    for (int i = 0; i < cr; i++) {
      out[cw + i] = Abi.REP_REF;
    }
    return out;
  }

  private static void testApplyBootstrapShapeMatch() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    Info papInfo = Info.block(DUMMY_CODE, 0, Abi.PAP, "<pap>", 0, 0, 0, 0);
    Info fun = Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "<fun>", 2, 2, 4, 0, 0);
    Info otherFun = Info.blockWithFormal(DUMMY_CODE, 1, Abi.FUNCTION, "<other>", 2, 2, 4, 0, 0);
    Object r0 = new Object();
    Object r1 = new Object();

    // All 9 flat Pap shapes plus Pap.N (matching & non-matching).
    Pap[] paps = {
      Pap.of0(papInfo, fun, 1),
      Pap.ofW1(papInfo, fun, 11L, reps(1, 0), 1),
      Pap.ofW2(papInfo, fun, 11L, 22L, reps(2, 0), 1),
      Pap.ofR1(papInfo, fun, r0, reps(0, 1), 1),
      Pap.ofR2(papInfo, fun, r0, r1, reps(0, 2), 1),
      Pap.ofW1R1(papInfo, fun, 11L, r0, reps(1, 1), 1),
      Pap.ofW1R2(papInfo, fun, 11L, r0, r1, reps(1, 2), 1),
      Pap.ofW2R1(papInfo, fun, 11L, 22L, r0, reps(2, 1), 1),
      Pap.ofW2R2(papInfo, fun, 11L, 22L, r0, r1, reps(2, 2), 1),
      Pap.ofN(papInfo, fun, new long[] {1L, 2L, 3L}, new Object[] {r0}, reps(3, 1), 1),
      Pap.unsafeSharingEnv(papInfo, fun, new long[] {1L}, new Object[] {r0, r1}, reps(1, 2), 1),
    };
    int[][] counts = {
      {0, 0}, {1, 0}, {2, 0}, {0, 1}, {0, 2}, {1, 1}, {1, 2}, {2, 1}, {2, 2}, {3, 1}, {1, 2}
    };
    for (int i = 0; i < paps.length; i++) {
      Pap p = paps[i];
      int cw = counts[i][0];
      int cr = counts[i][1];
      check("w33l:testVoid-hit[" + i + "]", ApplyBootstrap.testVoid(f, p, fun, cw, cr), "missed");
      check("w33l:testRef-hit[" + i + "]", ApplyBootstrap.testRef(f, p, r0, fun, cw, cr), "missed");
      check("w33l:testRV-hit[" + i + "]", ApplyBootstrap.testRV(f, p, r0, fun, cw, cr), "missed");
      check("w33l:testWord-hit[" + i + "]", ApplyBootstrap.testWord(f, p, 7L, fun, cw, cr), "missed");
      check("w33l:testWV-hit[" + i + "]", ApplyBootstrap.testWV(f, p, 7L, fun, cw, cr), "missed");
      // Mismatched fun or counts must miss.
      check("w33l:testVoid-wrongFun[" + i + "]", !ApplyBootstrap.testVoid(f, p, otherFun, cw, cr), "matched");
      check("w33l:testVoid-wrongCw[" + i + "]", !ApplyBootstrap.testVoid(f, p, fun, cw + 1, cr), "matched");
      check("w33l:testVoid-wrongCr[" + i + "]", !ApplyBootstrap.testVoid(f, p, fun, cw, cr + 1), "matched");
    }
  }

  private static void testCatchFrameBatchPushPop() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    Info trampoline = Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 2, 0, 0);
    Info popCatch = Info.block(DUMMY_CODE, 0, Abi.RETURN_POINT, "<pop-catch>", 0, 1, 0, 0);
    Object handler = new Object();

    // Normal push + inline pop preserves stack depths and clears ref slots.
    check("w33l:catch-push",
        CatchFrame.pushCompiledWithPop(f, trampoline, handler, Abi.UNMASKED, popCatch), "push failed");
    int d = f.stackDepthRefs();
    check("w33l:catch-depth", d == 4, "depth=" + d);
    check("w33l:catch-top", f.topInfo() == popCatch, "top=" + f.topInfo());
    // popCompiledInline returns true in fastRuntime, false in default — either way pops all 4 refs + 1 word.
    CatchFrame.popCompiledInline(f, popCatch, d);
    check("w33l:catch-popped-refs", f.stackDepthRefs() == 0, "depthR=" + f.stackDepthRefs());
    check("w33l:catch-popped-words", f.stackDepthWords() == 0, "depthW=" + f.stackDepthWords());
    for (int i = 0; i < 4; i++) {
      check("w33l:catch-slot-nulled[" + i + "]", f.rs[i] == null, "stale slot " + i);
    }

    // Post-unwindRangeFast tryUnwindSyncRaiseInline (above == -1) batch-pops 3 ref slots cleanly.
    check("w33l:catch-push-raise",
        CatchFrame.pushCompiledWithPop(f, trampoline, handler, Abi.UNMASKED, popCatch), "push failed");
    int expectedDepth = f.stackDepthRefs();
    // Simulate unwindRangeFast stopping at COMPILED (popping popCatch).
    f.popR();
    Object payload = Info.constructor("BenchExc", 1, new byte[0]);
    f.raised = new HsException(HsException.USER, payload);
    int res = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, expectedDepth);
    boolean fast = Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
    if (fast) {
      check("w33l:catch-raise-inline-ok", res != Integer.MIN_VALUE, "declined in fast mode");
      check("w33l:catch-raise-payload", f.r[0] == payload, "r0=" + f.r[0]);
      check("w33l:catch-raise-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
      // Clean up pushed MaskFrame (if UNMASKED pushed one).
      if (res > 0) {
        f.popR();
        f.mask = (int) f.popW();
      }
      check("w33l:catch-raise-clean-refs", f.stackDepthRefs() == 0, "depthR=" + f.stackDepthRefs());
    } else {
      check("w33l:catch-raise-declines-nonfast", res == Integer.MIN_VALUE, "accepted in non-fast");
    }

    // Nested CatchFrame -> MaskFrame.push -> MaskFrame.finishInline ->
    // CatchFrame.popCompiledInline (the exact modifyMVar_/bracket_ geometry):
    // MaskFrame.finishInline must drop its special entry so CatchFrame's
    // dropTopSpecialIf(COMPILED) immediately drains the special stack to 0.
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f2.mask = Abi.MASKED_INTERRUPTIBLE;
    check("w33l:nested-catch-push",
        CatchFrame.pushCompiledWithPop(f2, trampoline, handler, Abi.MASKED_INTERRUPTIBLE, popCatch),
        "push failed");
    int catchDepth = f2.stackDepthRefs();
    check("w33l:nested-mask-push", MaskFrame.push(f2, Abi.MASKED_INTERRUPTIBLE), "mask push failed");
    int maskDepth = f2.stackDepthRefs();
    f2.mask = Abi.UNMASKED;
    MaskFrame.finishInline(f2, maskDepth, null);
    check("w33l:nested-mask-restored", f2.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f2.mask);
    CatchFrame.popCompiledInline(f2, popCatch, catchDepth);
    check("w33l:nested-catch-refs-clean", f2.stackDepthRefs() == 0, "depthR=" + f2.stackDepthRefs());
    check("w33l:nested-special-drained", f2.specialTop == 0, "specialTop=" + f2.specialTop);
  }

  private static void testThunkUnwrapIfCon() {
    Info conInfo = Info.constructor("I#", 1, new byte[] {Abi.REP_WORD});
    Con con = new Con.W1(conInfo, 42L);
    Info thunkInfo = Info.thunkBlock(DUMMY_CODE, 0, "<t>", 0, 0, 0, 0, false);

    // Direct Con
    check("w33l:unwrap-direct-con", Thunk.unwrapIfCon(con) == con, "direct Con");
    // Unevaluated Thunk
    Thunk uneval = Thunk.of0(thunkInfo);
    check("w33l:unwrap-uneval", Thunk.unwrapIfCon(uneval) == uneval, "uneval Thunk");
    // 1..4-hop Thunk chains -> Con; publish outer-to-inner so publish() does
    // not path-compress the chain before unwrapIfCon traverses it.
    Thunk t1 = Thunk.of0(thunkInfo);
    Thunk t2 = Thunk.of0(thunkInfo);
    Thunk t3 = Thunk.of0(thunkInfo);
    Thunk t4 = Thunk.of0(thunkInfo);
    Thunk t5 = Thunk.of0(thunkInfo);
    t5.publish(t4);
    t4.publish(t3);
    t3.publish(t2);
    t2.publish(t1);
    t1.publish(con);
    check("w33l:unwrap-1hop", Thunk.unwrapIfCon(t1) == con, "1-hop");
    check("w33l:unwrap-2hop", Thunk.unwrapIfCon(t2) == con, "2-hop");
    check("w33l:unwrap-3hop", Thunk.unwrapIfCon(t3) == con, "3-hop");
    check("w33l:unwrap-4hop", Thunk.unwrapIfCon(t4) == con, "4-hop");
    // 5-hop stops at 4 and returns original root
    check("w33l:unwrap-5hop-capped", Thunk.unwrapIfCon(t5) == t5, "5-hop");
    // Pap passes through untouched
    Info papInfo = Info.block(DUMMY_CODE, 0, Abi.PAP, "<pap>", 0, 0, 0, 0);
    Info funInfo = Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "<fun>", 0, 1, 1, 0, 0);
    Pap pap = Pap.of0(papInfo, funInfo, 1);
    check("w33l:unwrap-pap", Thunk.unwrapIfCon(pap) == pap, "Pap");
  }

  private static void testKillThreadCanResumeInline() {
    Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    check("w33l:kt-gate-checking", !KillThreadOps.canResumeInline(checking), "allowed checking");

    Fiber normal = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    boolean fast = Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
    check("w33l:kt-gate-normal", KillThreadOps.canResumeInline(normal) == fast, "fast=" + fast);

    normal.skipAsyncPoll = true;
    normal.refreshPollFlags();
    check("w33l:kt-gate-pollflags", !KillThreadOps.canResumeInline(normal), "allowed pollFlags");
  }

  public static void main(String[] args) {
    testApplyBootstrapShapeMatch();
    testCatchFrameBatchPushPop();
    testThunkUnwrapIfCon();
    testKillThreadCanResumeInline();
    System.out.println("wave33l-apply-pic-killthread-catch-cases ok (" + passed + " checks)");
  }
}
