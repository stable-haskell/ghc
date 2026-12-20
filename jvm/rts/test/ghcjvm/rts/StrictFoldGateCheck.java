// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Behavioral triad for {@link Thunk#strictFoldReady(Fiber)}, the pure
 * per-iteration gate of the generated strict-list-fold loop.
 *
 * <p>Regression leg: on the base code the method does not exist, so this
 * check fails to compile/link (the generated fold loop has no safe
 * deopt predicate and must bounce through the dispatcher instead).
 * Positive legs: a healthy standalone fiber is ready, the fuel boundary
 * is exactly {@code fuel > 8}, ready again after a closed leg clears,
 * and the predicate mutates nothing. Negative legs: each gate closes
 * the fold deterministically (fuel, poll word, debugger stepping,
 * in-flight exception, checking, delivering, allocation limit,
 * skip-poll, deferred and queued async, direct depth, mounted inbox,
 * scheduled-but-unmounted, and insufficient current segment).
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
