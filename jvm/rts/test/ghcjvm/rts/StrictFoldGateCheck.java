// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Behavioral triad for {@link Thunk#strictFoldReady(Fiber)}, the pure
 * per-iteration gate of the generated strict-list-fold loop, and for
 * {@link Thunk#strictFoldApplyReady(Fiber)}, the pure additional
 * no-spill reserve gate for the eager nested application after it.
 *
 * <p>Regression leg: on the base code the additional application
 * predicate does not exist, so those legs fail to compile/link; a
 * predicate that merely repeated {@code strictFoldReady} (its
 * {@code (0, 4)} segment check) would wrongly admit the
 * baseline-ready-but-apply-insufficient states below and spill or grow
 * mid-application instead of deopting.
 * Positive legs: a healthy standalone fiber is ready, the fuel boundary
 * is exactly {@code fuel > 8}, ready again after a closed leg clears,
 * the apply reserve admits its exact {@code (8, 8)} boundary, and each
 * predicate mutates nothing. Negative legs: each base gate closes
 * the fold deterministically (fuel, poll word, debugger stepping,
 * in-flight exception, checking, delivering, allocation limit,
 * skip-poll, deferred and queued async, direct depth, mounted inbox,
 * scheduled-but-unmounted, and insufficient current segment), and the
 * apply gate closes deterministically on {@code null} and on a segment
 * that fits {@code (0, 4)} but not {@code (8, 8)} in either lane.
 */
public final class StrictFoldGateCheck {
  private StrictFoldGateCheck() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private static Fiber fiber() {
    return new Fiber(64, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static AsyncReq req(String source) {
    return new AsyncReq(0L, new HsException(HsException.USER, source), source, null);
  }

  private static void positiveLegs() {
    Fiber f = fiber();
    check("pos-healthy-ready", Thunk.strictFoldReady(f));

    Fiber boundary = new Fiber(9, Abi.DEFAULT_STACK_LIMIT, false);
    check("pos-fuel-9-ready", Thunk.strictFoldReady(boundary));

    Fiber depth = fiber();
    depth.directDepth = 2;
    check("pos-direct-depth-2-ready", Thunk.strictFoldReady(depth));

    Fiber mounted = fiber();
    Capability cap = new Capability(341);
    mounted.mountedCap = cap;
    cap.inboxPending = true;
    boolean inboxClosed = !Thunk.strictFoldReady(mounted);
    cap.inboxPending = false;
    check("pos-mounted-inbox-clear-ready-again", inboxClosed && Thunk.strictFoldReady(mounted));

    Fiber segment = new Fiber(64, 4, false, 64);
    segment.rsp = 0;
    check("pos-segment-exact-fit-ready", segment.canReserveFast(0, 4)
        && Thunk.strictFoldReady(segment));
    segment.rsp = 1;
    check("neg-captured-exit-needs-four", segment.canReserveFast(0, 3)
        && !segment.canReserveFast(0, 4) && !Thunk.strictFoldReady(segment));

    check("pos-apply-healthy-ready", Thunk.strictFoldApplyReady(fiber()));

    Fiber applyExact = new Fiber(64, 8, false, 64);
    check("pos-apply-exact-fit-ready", Thunk.strictFoldReady(applyExact)
        && applyExact.canReserveFast(8, 8) && Thunk.strictFoldApplyReady(applyExact));
  }

  private static void negativeLegs() {
    check("neg-null-fiber", !Thunk.strictFoldReady(null));

    check("neg-fuel-8", !Thunk.strictFoldReady(new Fiber(8, Abi.DEFAULT_STACK_LIMIT, false)));
    check("neg-fuel-1", !Thunk.strictFoldReady(new Fiber(1, Abi.DEFAULT_STACK_LIMIT, false)));

    Fiber poll = fiber();
    poll.pollFlags = Fiber.POLL_INBOX_BIT;
    check("neg-poll-word-armed", !Thunk.strictFoldReady(poll));

    Fiber debug = fiber();
    debug.debugStepping = true;
    check("neg-debugger-stepping", !Thunk.strictFoldReady(debug));

    Fiber raised = fiber();
    raised.raised = new HsException(HsException.USER, "fold-raised");
    check("neg-raised-in-flight", !Thunk.strictFoldReady(raised));

    check("neg-checking-fiber",
        !Thunk.strictFoldReady(new Fiber(64, Abi.DEFAULT_STACK_LIMIT, true)));

    Fiber delivering = fiber();
    delivering.deliveringAsync = true;
    check("neg-delivering-async", !Thunk.strictFoldReady(delivering));

    Fiber limit = fiber();
    limit.allocLimitEnabled = true;
    check("neg-alloc-limit", !Thunk.strictFoldReady(limit));

    Fiber skip = fiber();
    skip.skipAsyncPoll = true;
    check("neg-skip-async-poll", !Thunk.strictFoldReady(skip));

    Fiber deferred = fiber();
    deferred.deferredAsync = req("fold-deferred");
    check("neg-deferred-async", !Thunk.strictFoldReady(deferred));

    Fiber queued = fiber();
    queued.enqueueAsync(req("fold-queued"));
    check("neg-queued-async", queued.hasPendingAsync() && !Thunk.strictFoldReady(queued));

    Fiber depth = fiber();
    depth.directDepth = 3;
    check("neg-direct-depth-3", !Thunk.strictFoldReady(depth));

    Fiber unmounted = Fiber.newScheduledFiber(64, Abi.DEFAULT_STACK_LIMIT, false);
    check("neg-scheduled-unmounted", !Thunk.strictFoldReady(unmounted));

    Fiber segment = new Fiber(64, 4, false, 64);
    segment.rsp = 2;
    check("neg-segment-insufficient", !segment.canReserveFast(0, 3)
        && !Thunk.strictFoldReady(segment));

    check("neg-apply-null-fiber", !Thunk.strictFoldApplyReady(null));

    // Regression: the base (0, 4) reserve fits, so a predicate that
    // merely repeated strictFoldReady would wrongly admit this state.
    Fiber refsShort = new Fiber(64, 8, false, 64);
    refsShort.rsp = 1;
    check("neg-apply-baseline-ready-refs-short", Thunk.strictFoldReady(refsShort)
        && refsShort.canReserveFast(0, 4) && !refsShort.canReserveFast(8, 8)
        && !Thunk.strictFoldApplyReady(refsShort));

    Fiber wordsShort = new Fiber(64, 8, false, 64);
    wordsShort.pushW(1L);
    check("neg-apply-baseline-ready-words-short", Thunk.strictFoldReady(wordsShort)
        && wordsShort.canReserveFast(0, 4) && wordsShort.canReserveFast(0, 8)
        && !wordsShort.canReserveFast(8, 8) && !Thunk.strictFoldApplyReady(wordsShort));
  }

  private static void noMutationLeg() {
    Fiber f = fiber();
    f.directDepth = 1;
    long fuel = f.fuel;
    int poll = f.pollFlags;
    int rsp = f.rsp;
    boolean ready = true;
    for (int i = 0; i < 16; i++) {
      ready &= Thunk.strictFoldReady(f);
    }
    check("pos-no-debit-no-mutation", ready && f.fuel == fuel && f.pollFlags == poll
        && f.rsp == rsp && f.directDepth == 1);

    Fiber gated = new Fiber(8, Abi.DEFAULT_STACK_LIMIT, false);
    long gatedFuel = gated.fuel;
    boolean anyReady = false;
    for (int i = 0; i < 16; i++) {
      anyReady |= Thunk.strictFoldReady(gated);
    }
    check("neg-gated-calls-never-ready-never-debit", !anyReady && gated.fuel == gatedFuel);

    Fiber apply = fiber();
    apply.directDepth = 1;
    apply.pushW(7L);
    long applyFuel = apply.fuel;
    int applyPoll = apply.pollFlags;
    int applyRsp = apply.rsp;
    int applyWords = apply.stackDepthWords();
    int applyRefs = apply.stackDepthRefs();
    boolean applyReady = true;
    for (int i = 0; i < 16; i++) {
      applyReady &= Thunk.strictFoldApplyReady(apply);
    }
    check("pos-apply-no-debit-no-mutation", applyReady && apply.fuel == applyFuel
        && apply.pollFlags == applyPoll && apply.rsp == applyRsp
        && apply.stackDepthWords() == applyWords && apply.stackDepthRefs() == applyRefs
        && apply.directDepth == 1);

    Fiber applyGated = new Fiber(64, 8, false, 64);
    applyGated.rsp = 1;
    long applyGatedFuel = applyGated.fuel;
    int applyGatedWords = applyGated.stackDepthWords();
    int applyGatedRefs = applyGated.stackDepthRefs();
    boolean anyApplyReady = false;
    for (int i = 0; i < 16; i++) {
      anyApplyReady |= Thunk.strictFoldApplyReady(applyGated);
    }
    check("neg-apply-gated-never-ready-never-mutates", !anyApplyReady
        && applyGated.fuel == applyGatedFuel && applyGated.rsp == 1
        && applyGated.stackDepthWords() == applyGatedWords
        && applyGated.stackDepthRefs() == applyGatedRefs);
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    positiveLegs();
    negativeLegs();
    noMutationLeg();
    if (failures != 0) {
      System.out.println("strict-fold-gate FAIL " + failures);
      System.exit(1);
    }
    System.out.println("strict-fold-gate PASS");
  }
}
