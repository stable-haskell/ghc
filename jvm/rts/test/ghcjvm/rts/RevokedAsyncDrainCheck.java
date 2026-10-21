// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * D-045: already-revoked async requests must not grow the carrier stack.
 *
 * <p>Parent-compatible source regression, UNRUN. N=0/1/128 witnesses use
 * ordinary Blocker.cancel callbacks and public Java stack inspection, not a
 * measured overflow threshold, private VM API, thread timing or production
 * hook. Request-state fixtures test the drain; a separate real Scheduler /
 * KillThreadOps leg exercises cancellation of an already-enqueued throwTo.
 * The claim-versus-revoke race after state observation remains outside scope.
 */
public final class RevokedAsyncDrainCheck {
  private RevokedAsyncDrainCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("fixture: " + detail);
    }
  }

  /** Preserve the installed mask/Stop continuation, but return after one catch. */
  private static final class Handler extends Code {
    int calls;
    Object seen;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "revoked-handler", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      calls++;
      seen = f.r[0];
      f.clearResultBank();
      f.next = ContinueResume.frame();
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** A valid explicit continuation that exposes an immediate no-delivery return. */
  private static final class YieldResume extends Code implements ResumePoint {
    int calls;
    final Info entry = Info.block(this, 0, Abi.RETURN_POINT, "revoked-resume", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.next = ContinueResume.frame();
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return entry;
    }

    @Override
    public Info info() {
      return entry;
    }
  }

  private static Fiber target(boolean harness, Handler handler) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.mask = Abi.UNMASKED;
    f.yieldToScheduler = true;
    f.asyncHarness = harness ? new AsyncHarness() : null;
    f.pushInfo(Stop.frame(0, 0));
    if (handler != null) {
      require(CatchFrame.push(f, handler.entry, Abi.UNMASKED), "catch reserve");
    }
    return f;
  }

  private static AsyncReq enqueue(Fiber f, long seq, Object payload) {
    AsyncReq req = new AsyncReq(seq, new HsException(HsException.USER, payload), "drain-check");
    if (f.asyncHarness == null) {
      f.enqueueAsync(req);
    } else {
      f.asyncHarness.enqueuePrepared(f, req);
    }
    return req;
  }

  private static List<AsyncReq> tombstones(Fiber f, int n) {
    List<AsyncReq> out = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      AsyncReq req = enqueue(f, 100L + i, new Object());
      require(req.claimRevoked(), "revoke only after enqueue");
      out.add(req);
    }
    return out;
  }

  private static boolean allRevoked(List<AsyncReq> requests) {
    return requests.stream().allMatch(r -> r.state() == AsyncReq.State.REVOKED);
  }

  private static final class Observer implements Blocker {
    final CancelResult result;
    WaitEdge edge;
    int calls;
    int harnessFrames;
    int dispatcherFrames;

    Observer(CancelResult result) {
      this.result = result;
    }

    @Override
    public Interruptibility interruptibility() {
      return result == CancelResult.NOT_INTERRUPTIBLE
          ? Interruptibility.UNINTERRUPTIBLE : Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber f, WaitEdge token) {
      require(Thread.holdsLock(RtsLock.LOCK), "observer link under resource guard");
      require(edge == null && token.waiter == f, "one exact observer link");
      edge = token;
    }

    @Override
    public CancelResult cancel(Fiber f, Object token) {
      synchronized (RtsLock.LOCK) {
        require(token == edge && edge.waiter == f, "exact observer cancellation token");
        calls++;
        for (StackTraceElement frame : Thread.currentThread().getStackTrace()) {
          if (frame.getClassName().equals(AsyncHarness.class.getName())
              && frame.getMethodName().equals("tryDeliver")) {
            harnessFrames++;
          }
          if (frame.getClassName().equals(Dispatcher.class.getName())
              && frame.getMethodName().equals("pollAsync")) {
            dispatcherFrames++;
          }
        }
        if (result == CancelResult.REMOVED) {
          require(edge.tryCancel(), "observer removal wins");
        } else if (result == CancelResult.LOST) {
          require(edge.state() == WaitEdge.State.AWAKE, "resource wake already won");
        } else {
          require(edge.state() == WaitEdge.State.BLOCKED, "noninterruptible wait stays linked");
        }
        return result;
      }
    }
  }

  private static void park(Fiber f, Observer observer, YieldResume resume) {
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.MVAR,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, observer, f, 0L);
    // Keep the initial dispatch poll from touching the fixture queue. The
    // block unmasks before parking; its BLOCK safe point performs the drain.
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    Code body = new Code() {
      @Override
      public int run(int label, Fiber fiber) {
        fiber.mask = Abi.UNMASKED;
        fiber.next = resume.entry;
        synchronized (RtsLock.LOCK) {
          require(Fiber.park(fiber, observer, edge) == edge, "park token identity");
          if (observer.result == CancelResult.LOST) {
            // Settle only the resource edge; owner wake is still in flight.
            require(edge.tryAwake(), "resource settles LOST edge");
          }
        }
        return Abi.BLOCK;
      }

      @Override
      public Info info(int label) {
        return Info.block(this, 0, Abi.FUNCTION, "revoked-park", 0, 0, 0, 0);
      }
    };
    f.next = body.info(0);
  }

  private static String tag(boolean harness, String name) {
    return (harness ? "harness " : "fallback ") + name;
  }

  private static void stackDepth(boolean harness, int n) {
    String name = tag(harness, "N=" + n);
    Handler handler = new Handler();
    Fiber f = target(harness, handler);
    AsyncReq older = enqueue(f, 1, new Object());
    Object newestPayload = new Object();
    AsyncReq newest = enqueue(f, 2, newestPayload);
    List<AsyncReq> dead = tombstones(f, n);
    Observer observer = new Observer(CancelResult.REMOVED);
    park(f, observer, new YieldResume());
    check(name + " yields after exact live payload", Dispatcher.run(f) == Abi.YIELD
        && handler.calls == 1 && handler.seen == newestPayload);
    check(name + " constant RTS stack depth", observer.calls == 1
        && observer.harnessFrames == (harness ? 1 : 0) && observer.dispatcherFrames == 1);
    check(name + " one delivery and LIFO remainder", newest.delivered()
        && older.state() == AsyncReq.State.PENDING && f.pendingAsyncCount() == 1
        && f.pendingAsyncSnapshot().get(0) == older && allRevoked(dead));
    check(name + " exact wait removed", observer.edge.state() == WaitEdge.State.CANCELLED
        && f.blockedOn == null && f.waitToken == null && f.raised == null
        && !f.deliveringAsync && f.faultMessage() == null);
  }

  private static void maskedAndSkip(boolean harness) {
    for (int mask : new int[] {Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE}) {
      Fiber f = target(harness, null);
      f.mask = mask; // No interruptible wait under MI.
      AsyncReq live = enqueue(f, 1, new Object());
      List<AsyncReq> dead = tombstones(f, 128);
      YieldResume resume = new YieldResume();
      f.next = resume.entry;
      check(tag(harness, "mask " + mask + " does not drain"), Dispatcher.run(f) == Abi.YIELD
          && resume.calls == 1 && f.pendingAsyncCount() == 129 && !live.delivered()
          && allRevoked(dead) && f.raised == null && !f.deliveringAsync);
    }
    Fiber f = target(harness, null);
    Object payload = new Object();
    AsyncReq live = enqueue(f, 1, payload);
    tombstones(f, 128);
    YieldResume resume = new YieldResume();
    f.next = resume.entry;
    f.skipAsyncPoll = true;
    check(tag(harness, "skip flag consumed once before drain"), Dispatcher.run(f) == Abi.YIELD
        && resume.calls == 1 && !f.skipAsyncPoll && f.pendingAsyncCount() == 129
        && live.state() == AsyncReq.State.PENDING);
    Handler handler = new Handler();
    require(CatchFrame.push(f, handler.entry, Abi.UNMASKED), "post-skip catch reserve");
    check(tag(harness, "next poll drains after skip"), Dispatcher.run(f) == Abi.YIELD
        && handler.calls == 1 && handler.seen == payload && live.delivered()
        && f.pendingAsyncCount() == 0 && f.faultMessage() == null);
  }

  private static void immediateOutcome(boolean harness, CancelResult outcome) {
    Fiber f = target(harness, null);
    AsyncReq live = enqueue(f, 1, new Object());
    tombstones(f, 128);
    Observer observer = new Observer(outcome);
    YieldResume resume = new YieldResume();
    park(f, observer, resume);
    check(tag(harness, outcome + " returns at this poll"), Dispatcher.run(f) == Abi.BLOCK
        && resume.calls == 0 && observer.calls == 1 && live.state() == AsyncReq.State.PENDING
        && f.raised == null && !f.deliveringAsync && f.waitToken == observer.edge);
    check(tag(harness, outcome + " preserves defer/requeue"), outcome == CancelResult.LOST
        ? f.deferredAsync == live && f.pendingAsyncCount() == 0
            && observer.edge.state() == WaitEdge.State.AWAKE
        : f.deferredAsync == null && f.pendingAsyncCount() == 1
            && f.pendingAsyncSnapshot().get(0) == live
            && observer.edge.state() == WaitEdge.State.BLOCKED);
  }

  private static void deferredAndCommitted(boolean harness) {
    Handler handler = new Handler();
    Fiber f = target(harness, handler);
    AsyncReq ordinary = enqueue(f, 1, new Object());
    Object priorityPayload = new Object();
    AsyncReq priority = new AsyncReq(2, new HsException(HsException.USER, priorityPayload), "LOST");
    f.deferredAsync = priority;
    f.next = new YieldResume().entry;
    check(tag(harness, "deferred priority"), Dispatcher.run(f) == Abi.YIELD
        && handler.calls == 1 && handler.seen == priorityPayload && priority.delivered()
        && ordinary.state() == AsyncReq.State.PENDING && f.pendingAsyncCount() == 1);

    Handler revokedHandler = new Handler();
    Fiber r = target(harness, revokedHandler);
    Object livePayload = new Object();
    AsyncReq live = enqueue(r, 1, livePayload);
    AsyncReq revoked = new AsyncReq(2, new HsException(HsException.USER, new Object()), "revoked LOST");
    require(revoked.claimRevoked(), "revoke deferred fixture");
    r.deferredAsync = revoked;
    YieldResume resume = new YieldResume();
    r.next = resume.entry;
    int first = Dispatcher.run(r);
    check(tag(harness, "revoked deferred preserves safe-point behavior"), first == Abi.YIELD
        && r.deferredAsync == null && revoked.state() == AsyncReq.State.REVOKED
        && (harness ? revokedHandler.calls == 1 && resume.calls == 0 && live.delivered()
            : revokedHandler.calls == 0 && resume.calls == 1
                && live.state() == AsyncReq.State.PENDING && r.pendingAsyncCount() == 1));
    if (!harness) {
      check("fallback next poll after revoked deferred", Dispatcher.run(r) == Abi.YIELD
          && revokedHandler.calls == 1 && revokedHandler.seen == livePayload && live.delivered());
    } else {
      check("harness exact payload after revoked deferred", revokedHandler.seen == livePayload);
    }

    Handler committedHandler = new Handler();
    Fiber c = target(harness, committedHandler);
    AsyncReq pending = enqueue(c, 1, new Object());
    tombstones(c, 128);
    Object committedPayload = new Object();
    c.raised = new HsException(HsException.USER, committedPayload);
    c.deliveringAsync = true;
    c.next = new YieldResume().entry;
    check(tag(harness, "committed raise precedes pending drain"), Dispatcher.run(c) == Abi.YIELD
        && committedHandler.calls == 1 && committedHandler.seen == committedPayload
        && pending.state() == AsyncReq.State.PENDING && c.pendingAsyncCount() == 129);
  }

  private static void schedulerCancellation() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      Fiber killer = s.newFiber(0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      sender.next = ContinueResume.frame();
      killer.next = ContinueResume.frame();
      String ack = s.throwTo(sender, target, new HsException(HsException.USER, new Object()));
      require(sender.blockedOn instanceof ThrowToBlocker, "sender parked on throwTo");
      ThrowToBlocker blocker = (ThrowToBlocker) sender.blockedOn;
      AsyncReq request = blocker.request();
      Object token = sender.waitToken;
      require(token instanceof WaitEdge, "sender has wait-edge token");
      check("scheduler live request is enqueued before cancellation", ack.equals("blocked")
          && request.state() == AsyncReq.State.PENDING && target.pendingAsyncCount() == 1
          && Dispatcher.hasResumeNext(sender.next) && ((WaitEdge) token).state() == WaitEdge.State.BLOCKED);
      check("scheduler wrong cancellation token does not revoke",
          blocker.cancel(sender, new Object()) == CancelResult.LOST
              && request.state() == AsyncReq.State.PENDING && sender.waitToken == token);
      Object killPayload = new Object();
      int status = KillThreadOps.killThread(killer, ThreadId.forFiber(sender), killPayload);
      check("scheduler sender kill revokes exact request", status == Abi.CONTINUE
          && request.state() == AsyncReq.State.REVOKED && ((WaitEdge) token).state() == WaitEdge.State.CANCELLED
          && sender.blockedOn == null && sender.waitToken == null && sender.deliveringAsync
          && sender.raised != null && sender.raised.payload() == killPayload);
      check("scheduler revoke leaves target queue untouched", target.pendingAsyncCount() == 1
          && target.pendingAsyncSnapshot().get(0) == request && target.raised == null
          && !target.deliveringAsync && killer.blockedOn == null && killer.waitToken == null);
      check("scheduler duplicate cancel cannot reclaim request",
          blocker.cancel(sender, token) == CancelResult.LOST && request.state() == AsyncReq.State.REVOKED);
      target.mask = Abi.UNMASKED;
      check("scheduler target skips revoked request without raise",
          target.asyncHarness.tryDeliver(target, "scheduler-revoke-drain") == -1
              && target.pendingAsyncCount() == 0 && target.raised == null && !target.deliveringAsync
              && request.state() == AsyncReq.State.REVOKED);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      Fiber liveSender = s.newFiber(0);
      liveSender.next = ContinueResume.frame();
      HsException liveException = new HsException(HsException.USER, new Object());
      require(s.throwTo(liveSender, target, liveException).equals("blocked")
          && liveSender.blockedOn instanceof ThrowToBlocker, "live sender parks after revoked drain");
      AsyncReq live = ((ThrowToBlocker) liveSender.blockedOn).request();
      target.mask = Abi.UNMASKED;
      int raised = target.asyncHarness.tryDeliver(target, "scheduler-live-drain");
      long queued;
      synchronized (RtsLock.LOCK) {
        queued = s.caps.get(0).runq.stream().filter(f -> f == liveSender).count();
      }
      check("scheduler live delivery acknowledges exactly once", raised == Abi.RAISE
          && target.raised == liveException && live.delivered() && target.pendingAsyncCount() == 0
          && liveSender.blockedOn == null && liveSender.waitToken == null
          && liveSender.state == FiberState.READY && queued == 1
          && request.state() == AsyncReq.State.REVOKED);
    } finally {
      s.unbindCarrier(0);
    }
  }

  public static void main(String[] args) {
    for (boolean harness : new boolean[] {true, false}) {
      for (int n : new int[] {0, 1, 128}) {
        stackDepth(harness, n);
      }
      maskedAndSkip(harness);
      immediateOutcome(harness, CancelResult.LOST);
      immediateOutcome(harness, CancelResult.NOT_INTERRUPTIBLE);
      deferredAndCommitted(harness);
    }
    schedulerCancellation();
    System.out.println("revoked-async-drain " + checks + " checks failures " + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      throw new AssertionError(FAILURES.toString());
    }
  }
}
