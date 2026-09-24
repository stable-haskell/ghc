// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * W1.6 Slice A delivery probes (DO-2 raise gate, LIFO, self-throw, exactly-once,
 * death drain). MR-3 LOST deferral stays covered by {@link RtsIfaceCheck}.
 */
public final class ThrowToDeliveryCheck {
  private ThrowToDeliveryCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    do2DrainProbe();
    selfThrowUnderEveryMask();
    exactlyOnceOneInFlight();
    lifoLaterRaisedFirst();
    lostDeferredMuNeverRaises();
    migrateRepointsHarness();
    unmaskedBlackHoleRaise();
    targetDeathReleasesPending();
    distinctThrowToBlockers();
    senderKillRevokesPending();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("throwto-delivery-cases " + passed);
  }

  /**
   * DO-2: handler ran and continuation did not — commit deliveringAsync mid-path
   * then Dispatcher.run entry / pollAsync must RAISE before f.next.
   */
  private static void do2DrainProbe() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = h;
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(0, 0));
    AtomicBoolean handlerRan = new AtomicBoolean();
    AtomicBoolean contRan = new AtomicBoolean();
    TakesException handler = new TakesException(handlerRan);
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    HsException ex = new HsException(HsException.USER, "do2");
    // Commit raise without going through poll (simulates inbox drain mid-loop).
    f.raised = ex;
    f.deliveringAsync = true;
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                contRan.set(true);
                return Abi.DONE;
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "cont", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "cont",
            0,
            0,
            0,
            0);
    int st = Dispatcher.run(f);
    check(
        "DO-2: handler ran and continuation did not",
        handlerRan.get() && !contRan.get() && st == Abi.DONE,
        "handler=" + handlerRan.get() + " cont=" + contRan.get() + " st=" + st);
  }

  /** Self-throw under every mask → deliveringAsync + RAISE arm (no classify). */
  private static void selfThrowUnderEveryMask() {
    int[] masks = {
      Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE
    };
    for (int mask : masks) {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Fiber f = s.newFiber(0);
        f.mask = mask;
        s.caps.get(0).runq.clear();
        HsException ex = new HsException(HsException.USER, "self-" + mask);
        String ack = s.throwTo(f, f, ex);
        check(
            "self-throw mask=" + mask + " delivered",
            "delivered".equals(ack) && f.deliveringAsync && f.raised == ex,
            "ack=" + ack + " delivering=" + f.deliveringAsync + " raised=" + f.raised);
        AtomicBoolean handlerRan = new AtomicBoolean();
        AtomicBoolean contRan = new AtomicBoolean();
        TakesException handler = new TakesException(handlerRan);
        handler.self = Info.block(handler, 0, Abi.FUNCTION, "sh", 0, 0, 0, 0);
        f.pushInfo(Stop.frame(0, 0));
        CatchFrame.push(f, handler.self, Abi.UNMASKED);
        f.next =
            Info.block(
                new Code() {
                  @Override
                  public int run(int label, Fiber fiber) {
                    contRan.set(true);
                    return Abi.DONE;
                  }

                  @Override
                  public Info info(int label) {
                    return Info.block(this, 0, Abi.FUNCTION, "sc", 0, 0, 0, 0);
                  }
                },
                0,
                Abi.FUNCTION,
                "sc",
                0,
                0,
                0,
                0);
        int st = Dispatcher.run(f);
        check(
            "self-throw mask=" + mask + " RAISE arm",
            handlerRan.get() && !contRan.get() && st == Abi.DONE,
            "handler=" + handlerRan.get() + " cont=" + contRan.get() + " st=" + st);
      } finally {
        s.unbindCarrier(0);
      }
    }
  }

  /**
   * Exactly-once / one-in-flight: while deliveringAsync, pollAsync / tryDeliver
   * returns RAISE and does not pop a second pending request.
   */
  private static void exactlyOnceOneInFlight() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = h;
    f.mask = Abi.UNMASKED;
    HsException first = new HsException(HsException.USER, "first");
    HsException second = new HsException(HsException.USER, "second");
    h.throwTo(f, first, "a");
    h.throwTo(f, second, "b");
    // Deliver first (LIFO → second is front).
    int st = h.tryDeliver(f, "once");
    check(
        "exactly-once: first raise is later request",
        st == Abi.RAISE && f.raised == second && f.deliveringAsync,
        "st=" + st + " raised=" + f.raised);
    int pendingAfter = f.pendingAsyncCount();
    int st2 = h.tryDeliver(f, "once-gate");
    check(
        "exactly-once: pollAsync gate while delivering",
        st2 == Abi.RAISE && f.raised == second && f.pendingAsyncCount() == pendingAfter,
        "st2=" + st2 + " pending=" + f.pendingAsyncCount() + " was=" + pendingAfter);
    // Claim refuses double raise.
    AsyncReq peek = f.pollAsync();
    check("exactly-once: earlier still pending", peek != null && peek.exception == first, "peek=" + peek);
    if (peek != null) {
      f.enqueueAsync(peek);
    }
  }

  /** DO-3: later request raised before earlier (ordinary pending LIFO). */
  private static void lifoLaterRaisedFirst() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = h;
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(0, 0));
    AtomicReferenceEx raisedTag = new AtomicReferenceEx();
    TakesExceptionTagged handler = new TakesExceptionTagged(raisedTag);
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "lh", 0, 0, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    h.throwTo(f, new HsException(HsException.USER, "early"), "early");
    h.throwTo(f, new HsException(HsException.USER, "late"), "late");
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "ld", 0, 0, 0, 0);
    Dispatcher.run(f);
    check(
        "LIFO: later raised first",
        "late".equals(raisedTag.tag) && f.pendingAsyncCount() == 1,
        "tag=" + raisedTag.tag + " pending=" + f.pendingAsyncCount());
  }

  /** LOST → deferred; MASKED_UNINTERRUPTIBLE never raises (MR-3 keep). */
  private static void lostDeferredMuNeverRaises() {
    HsException ex = new HsException(HsException.USER, "lost-mu");
    StubLostBlocker b = new StubLostBlocker();
    Fiber f = new Fiber(8, 64, false);
    f.asyncHarness = new AsyncHarness();
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "mu", f, 77L);
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                fiber.next = ReEnter.frame();
                Fiber.park(fiber, b, edge);
                return Abi.BLOCK;
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "mu-park", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "mu-park",
            0,
            0,
            0,
            0);
    Dispatcher.run(f);
    f.asyncHarness.throwTo(f, ex, "mu-test");
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "mu-first", 0, 0, 0, 0);
    Dispatcher.run(f);
    check("LOST-MU: deferred after LOST", f.deferredAsync != null, "no deferred");
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "mu-hold", 0, 0, 0, 0);
    int st = Dispatcher.run(f);
    check(
        "LOST-MU: MU never raises",
        f.raised == null && f.deferredAsync != null && st == Abi.DONE,
        "raised=" + f.raised + " deferred=" + f.deferredAsync + " st=" + st);
  }

  /** DO-5: migrate re-points asyncHarness. */
  private static void migrateRepointsHarness() {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      AsyncHarness before = f.asyncHarness;
      s.migrate(f, 1);
      check(
          "migrate: asyncHarness re-pointed",
          f.capId == 1 && f.asyncHarness == s.async && f.asyncHarness == before,
          "cap=" + f.capId + " harness=" + f.asyncHarness);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** DO-6: UNMASKED black-hole raise (interruptibility table does not suppress). */
  private static void unmaskedBlackHoleRaise() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = h;
    f.mask = Abi.UNMASKED;
    EffectBody body = new EffectBody();
    Thunk thunk = new Thunk(Info.thunk(body, 0, "bh"));
    thunk.tryClaimForTest();
    // Black-hole wait: blockedOn thunk is UNINTERRUPTIBLE kind, but UNMASKED raises.
    f.blockedOn = thunk;
    f.pushInfo(Stop.frame(0, 0));
    AtomicBoolean saw = new AtomicBoolean();
    TakesException handler = new TakesException(saw);
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "bh-h", 0, 0, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    h.throwTo(f, new HsException(HsException.USER, "bh"), "bh");
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "bh-d", 0, 0, 0, 0);
    Dispatcher.run(f);
    check("UNMASKED black-hole raise", saw.get(), "saw=" + saw.get());
  }

  /** Target death wakes/releases pending senders; clears pending; no raise on DONE. */
  private static void targetDeathReleasesPending() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      s.caps.get(0).runq.clear();
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      HsException ex = new HsException(HsException.USER, "death");
      String ack = s.throwTo(sender, target, ex);
      check("death: sender blocked while MU", "blocked".equals(ack), "ack=" + ack);
      check("death: pending present", target.pendingAsyncCount() == 1, "n=" + target.pendingAsyncCount());
      check(
          "death: sender on throwTo Blocker",
          sender.blockedOn instanceof ThrowToBlocker,
          "blockedOn=" + sender.blockedOn);
      target.state = FiberState.DONE;
      s.ackThrowers(target, "dead");
      check(
          "death: pending cleared",
          target.pendingAsyncCount() == 0 && target.deferredAsync == null,
          "pending=" + target.pendingAsyncCount());
      check(
          "death: sender released",
          sender.blockedOn == null,
          "blockedOn=" + sender.blockedOn);
      check("death: no raise on DONE target", target.raised == null, "raised=" + target.raised);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * ACCEPT bbb764a0 / FR-2 remaining: while A and B are both blocked on throwTo,
   * {@code A.blockedOn != B.blockedOn} (distinct ThrowToBlocker objects). Added
   * in Slice B tests — does not edit the frozen RtsIface/Ownership checks.
   */
  private static void distinctThrowToBlockers() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber senderA = s.newFiber(0);
      Fiber senderB = s.newFiber(0);
      s.caps.get(0).runq.clear();
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      HsException exA = new HsException(HsException.USER, "a");
      HsException exB = new HsException(HsException.USER, "b");
      String ackA = s.throwTo(senderA, target, exA);
      String ackB = s.throwTo(senderB, target, exB);
      check("distinct-blockers: both blocked ack", "blocked".equals(ackA) && "blocked".equals(ackB),
          "ackA=" + ackA + " ackB=" + ackB);
      check(
          "distinct-blockers: A and B on ThrowToBlocker",
          senderA.blockedOn instanceof ThrowToBlocker && senderB.blockedOn instanceof ThrowToBlocker,
          "A=" + senderA.blockedOn + " B=" + senderB.blockedOn);
      check(
          "distinct-blockers: A.blockedOn != B.blockedOn",
          senderA.blockedOn != senderB.blockedOn,
          "shared=" + senderA.blockedOn);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Sender kill: CAS PENDING→REVOKED on sender's owner; target pending untouched by revoke. */
  private static void senderKillRevokesPending() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      s.caps.get(0).runq.clear();
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      HsException ex = new HsException(HsException.USER, "rev");
      String ack = s.throwTo(sender, target, ex);
      check("revoke: blocked", "blocked".equals(ack), "ack=" + ack);
      int pendingBefore = target.pendingAsyncCount();
      check("revoke: pending before", pendingBefore == 1, "n=" + pendingBefore);
      ThrowToBlocker b = (ThrowToBlocker) sender.blockedOn;
      AsyncReq req = b.request();
      CancelResult cr = b.cancel(sender, sender.waitToken);
      check("revoke: CAS REMOVED", cr == CancelResult.REMOVED && req.state() == AsyncReq.State.REVOKED,
          "cr=" + cr + " state=" + req.state());
      check(
          "revoke: target pending untouched",
          target.pendingAsyncCount() == pendingBefore,
          "pending=" + target.pendingAsyncCount());
      // Owner poll treats REVOKED as absent.
      target.mask = Abi.UNMASKED;
      int st = s.async.tryDeliver(target, "revoke-poll");
      check(
          "revoke: tryDeliver skips REVOKED",
          st != Abi.RAISE && target.raised == null && target.pendingAsyncCount() == 0,
          "st=" + st + " raised=" + target.raised + " pending=" + target.pendingAsyncCount());
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static final class TakesException extends Code {
    final AtomicBoolean saw;
    Info self;

    TakesException(AtomicBoolean saw) {
      this.saw = saw;
    }

    @Override
    public int run(int label, Fiber f) {
      saw.set(f.r[0] instanceof HsException);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class AtomicReferenceEx {
    String tag;
  }

  private static final class TakesExceptionTagged extends Code {
    final AtomicReferenceEx out;
    Info self;

    TakesExceptionTagged(AtomicReferenceEx out) {
      this.out = out;
    }

    @Override
    public int run(int label, Fiber f) {
      if (f.r[0] instanceof HsException ex) {
        out.tag = String.valueOf(ex.payload());
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }

  private static final class EffectBody extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.r[0] = Integer.valueOf(1);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return Info.thunk(this, 0, "eff");
    }
  }

  private static final class StubLostBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.LOST;
    }
  }
}
