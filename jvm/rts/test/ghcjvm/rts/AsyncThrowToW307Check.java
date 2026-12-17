// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** W307 triad: AsyncHarness/Message/ThrowToBlocker guards (INV-RTS-002). */
public final class AsyncThrowToW307Check {
  private AsyncThrowToW307Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) FAILURES.add(name);
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable r) {
    try {
      r.run();
      check(name, false, "no throw");
    } catch (Throwable t) {
      check(name, want.isInstance(t), "threw " + t.getClass().getName() + ": " + t.getMessage());
    }
  }

  private static HsException userEx(String p) {
    return new HsException(HsException.USER, p);
  }

  private static Fiber freshFiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(f);
    }
    return f;
  }

  private static final class StubBlocker implements Blocker {
    private final Interruptibility mode;

    StubBlocker(Interruptibility mode) {
      this.mode = mode;
    }

    @Override public Interruptibility interruptibility() { return mode; }
    @Override public void link(Fiber fiber, WaitEdge edge) {}
    @Override public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }

  /** Regression: LOST-deferred req under MASKED_INTERRUPTIBLE on a *different*
   *  interruptible wait must deliver (TD-4); deliverable() must count it. */
  private static void deferredMaskedInterruptible() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = freshFiber(s);
      AsyncHarness h = f.asyncHarness;
      check("pos.harness-present", h != null, "asyncHarness null");
      if (h == null) return;
      HsException ex = userEx("lost");
      AsyncReq req = h.prepare(ex, "w307", null);
      Object lostEdge = new Object();
      Object newEdge = new Object();
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.blockedOn = new StubBlocker(Interruptibility.INTERRUPTIBLE);
      f.waitToken = newEdge;
      f.deferredAsync = req;
      f.deferredLostToken = lostEdge;
      check("reg.deferred-mi-deliverable", AsyncHarness.deliverable(f),
          "deliverable=false mask=" + f.mask);
      int st = h.tryDeliver(f, "w307-deferred-mi");
      check("reg.deferred-mi-delivers",
          st == Abi.RAISE && req.state() == AsyncReq.State.RAISED && f.raised == ex,
          "st=" + st + " state=" + req.state() + " raised=" + f.raised);
      // Same lost wait: must hold (negative leg, already sound).
      Fiber g = freshFiber(s);
      AsyncReq req2 = h.prepare(userEx("same"), "w307", null);
      g.mask = Abi.MASKED_INTERRUPTIBLE;
      g.blockedOn = new StubBlocker(Interruptibility.INTERRUPTIBLE);
      g.waitToken = lostEdge;
      g.deferredAsync = req2;
      g.deferredLostToken = lostEdge;
      int st2 = h.tryDeliver(g, "w307-same-wait");
      check("neg.deferred-same-wait-holds",
          st2 != Abi.RAISE && req2.state() == AsyncReq.State.PENDING && g.deferredAsync == req2,
          "st=" + st2 + " state=" + req2.state());
      // Legacy direct pin (blockedOn == target Fiber) is the ThrowToBlocker
      // shape: interruptible under MI, matching clearBlockForAsyncDirectPin.
      Fiber src = freshFiber(s);
      Fiber pin = freshFiber(s);
      AsyncReq req3 = h.prepare(userEx("pin"), "w307", null);
      pin.mask = Abi.MASKED_INTERRUPTIBLE;
      pin.blockedOn = src;
      pin.waitToken = new Object();
      pin.enqueueAsync(req3);
      check("reg.direct-pin-mi-deliverable", AsyncHarness.deliverable(pin),
          "deliverable=false for direct pin under MI");
      int st3 = h.tryDeliver(pin, "w307-pin");
      check("reg.direct-pin-mi-delivers", st3 == Abi.RAISE && pin.blockedOn == null,
          "st=" + st3 + " blockedOn=" + pin.blockedOn);
    } finally {
      s.shutdown();
    }
  }

  /** Regression: enqueuePrepared must refuse already-claimed requests
   *  (RAISED/RELEASED) like REVOKED, not place them on pending for a
   *  later double-delivery fault. */
  private static void enqueueClaimedRefused() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = freshFiber(s);
      AsyncHarness h = f.asyncHarness;
      AsyncReq raised = h.prepare(userEx("r"), "w307", null);
      raised.claimRaised();
      h.enqueuePrepared(f, raised);
      check("reg.enqueue-raised-refused", f.pendingAsyncCount() == 0,
          "pending=" + f.pendingAsyncCount());
      AsyncReq released = h.prepare(userEx("x"), "w307", null);
      released.claimReleased();
      h.enqueuePrepared(f, released);
      check("reg.enqueue-released-refused", f.pendingAsyncCount() == 0,
          "pending=" + f.pendingAsyncCount());
      AsyncReq revoked = h.prepare(userEx("v"), "w307", null);
      revoked.claimRevoked();
      h.enqueuePrepared(f, revoked);
      check("pos.enqueue-revoked-refused", f.pendingAsyncCount() == 0,
          "pending=" + f.pendingAsyncCount());
      AsyncReq pending = h.prepare(userEx("p"), "w307", null);
      h.enqueuePrepared(f, pending);
      check("pos.enqueue-pending-accepted", f.pendingAsyncCount() == 1,
          "pending=" + f.pendingAsyncCount());
      expectThrow("neg.enqueue-null-refused", NullPointerException.class,
          () -> h.enqueuePrepared(f, null));
    } finally {
      s.shutdown();
    }
  }

  /** Regression: deferred overwrite-raise fault must not consume the
   *  request (claimRaised) before the fault verdict. */
  private static void deferredOverwriteKeepsPending() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = freshFiber(s);
      AsyncHarness h = f.asyncHarness;
      f.mask = Abi.UNMASKED;
      f.raised = userEx("committed");
      AsyncReq req = h.prepare(userEx("deferred"), "w307", null);
      f.deferredAsync = req;
      int st = h.tryDeliver(f, "w307-overwrite");
      check("reg.deferred-overwrite-faults", st == Abi.FAULT, "st=" + st);
      check("reg.deferred-overwrite-keeps-pending",
          req.state() == AsyncReq.State.PENDING, "state=" + req.state());
      check("pos.deferred-overwrite-releasable", req.claimReleased(),
          "claimReleased=false state=" + req.state());
    } finally {
      s.shutdown();
    }
  }

  /** Positive mask matrix legs + guards. */
  private static void maskAndClaimGuards() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = freshFiber(s);
      AsyncHarness h = f.asyncHarness;
      // MU: pending holds, request stays pending.
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      AsyncReq req = h.throwTo(f, userEx("mu"), "w307");
      int st = h.tryDeliver(f, "w307-mu");
      check("pos.mu-holds", st != Abi.RAISE && req.state() == AsyncReq.State.PENDING
          && f.hasPendingAsync(), "st=" + st + " state=" + req.state());
      // UNMASKED: LIFO pending delivers.
      f.mask = Abi.UNMASKED;
      int st2 = h.tryDeliver(f, "w307-unmasked");
      check("pos.unmasked-delivers", st2 == Abi.RAISE && req.delivered(),
          "st=" + st2 + " state=" + req.state());
      check("neg.claim-exactly-once", !req.claimRaised() && !req.claimRevoked()
          && !req.claimReleased(), "second claim won");
      // UNINTERRUPTIBLE blocker under MI holds.
      Fiber g = freshFiber(s);
      g.mask = Abi.MASKED_INTERRUPTIBLE;
      g.blockedOn = new StubBlocker(Interruptibility.UNINTERRUPTIBLE);
      AsyncReq req2 = h.throwTo(g, userEx("ui"), "w307");
      check("neg.mi-uninterruptible-holds",
          !AsyncHarness.deliverable(g) && req2.state() == AsyncReq.State.PENDING,
          "deliverable=true for UNINTERRUPTIBLE");
      expectThrow("neg.asyncreq-null-ex", IllegalArgumentException.class,
          () -> new AsyncReq(1L, null, "w307"));
    } finally {
      s.shutdown();
    }
  }

  /** Negative message/interruptibility guards. */
  private static void messageGuards() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = freshFiber(s);
      Fiber sender = freshFiber(s);
      HsException ex = userEx("m");
      Object tok = new Object();
      check("pos.interruptibility-ordinals",
          Interruptibility.fromOrdinal(0) == Interruptibility.UNINTERRUPTIBLE
              && Interruptibility.fromOrdinal(1) == Interruptibility.INTERRUPTIBLE
              && Interruptibility.fromOrdinal(2) == Interruptibility.DEFERRED_TO_CALL_RETURN,
          "ordinal mapping wrong");
      expectThrow("neg.interruptibility-wild-ordinal", IllegalArgumentException.class,
          () -> Interruptibility.fromOrdinal(99));
      expectThrow("neg.msg-throwto-null-sender", NullPointerException.class,
          () -> new MessageThrowTo(f, null, ex, true));
      expectThrow("neg.msg-bh-null-token", NullPointerException.class,
          () -> new MessageBlackHoleWake(f, null));
      expectThrow("neg.msg-wakeup-null-token", NullPointerException.class,
          () -> new MessageWakeup(f, null));
      expectThrow("neg.msg-shutdown-null-target", NullPointerException.class,
          () -> new MessageShutdown(null));
      expectThrow("neg.msg-blocked-null-ex", NullPointerException.class,
          () -> new MessageBlockedIndefinitely(f, null, tok));
      check("pos.msg-blocked-token-carried",
          new MessageBlockedIndefinitely(f, ex, tok).token() == tok
              && new MessageThrowTo(f, sender, ex, false).maskAware() == false,
          "token/maskAware not carried");
      // AsyncResume refuses a fiber with no resume frame on top.
      Fiber r = freshFiber(s);
      check("neg.asyncresume-not-top-faults",
          AsyncResume.frame().code.unwind(r) == Abi.FAULT, "unwind did not fault");
    } catch (Throwable t) {
      check("neg.asyncresume-probe", false, "threw " + t);
    } finally {
      s.shutdown();
    }
  }

  public static void main(String[] args) {
    deferredMaskedInterruptible();
    enqueueClaimedRefused();
    deferredOverwriteKeepsPending();
    maskAndClaimGuards();
    messageGuards();
    if (!FAILURES.isEmpty()) {
      System.out.println("w307-check FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("w307-check PASS checks=" + checks);
  }
}
