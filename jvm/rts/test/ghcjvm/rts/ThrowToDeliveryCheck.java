// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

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
    // W1.6 A+B fix tip (TD-1..TD-6, DN-3, TT-2): end-to-end through Dispatcher.run /
    // stepCapability, observed via handler result.
    releaseOnLaterRaise(false);
    releaseOnLaterRaise(true);
    miRaisedAtInterruptiblePark();
    lostSingleRaisesAndReleases();
    do3MiLostLaterFirst();
    miValuePreserved();
    blackHoleMiHold();
    tt2RaiseTable();
    twoOwnerRaiseRace();
    throwToRequestsNoLeakOnDeath();
    voidFrameThrowToPending();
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

  /** DO-5 / DN-3: migrate re-points asyncHarness to the destination capability. */
  private static void migrateRepointsHarness() {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      AsyncHarness before = f.asyncHarness;
      AsyncHarness cap0 = s.caps.get(0).async;
      AsyncHarness cap1 = s.caps.get(1).async;
      check("migrate: distinct per-cap harnesses", cap0 != cap1, "shared harness");
      check("migrate: spawn on cap0 harness", before == cap0, "before=" + before);
      s.migrate(f, 1);
      check(
          "migrate: asyncHarness re-pointed",
          f.capId == 1 && f.asyncHarness == cap1 && f.asyncHarness != before,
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
      int st = target.asyncHarness.tryDeliver(target, "revoke-poll");
      check(
          "revoke: tryDeliver skips REVOKED",
          st != Abi.RAISE && target.raised == null && target.pendingAsyncCount() == 0,
          "st=" + st + " raised=" + target.raised + " pending=" + target.pendingAsyncCount());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * TD-1 / TF-1: masked target raising later releases its sender (owner / foreign)
   * while the target is still alive. Handler parks forever so death-drain cannot
   * hide a missing raise-site release.
   */
  private static void releaseOnLaterRaise(boolean foreign) {
    Scheduler s = new Scheduler(2);
    if (!foreign) {
      s.bindCarrier(0);
    }
    try {
      AtomicBoolean saw = new AtomicBoolean();
      ParksForever handler = new ParksForever(saw, s.trace);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "rl-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.UNMASKED);
      Fiber snd = s.newFiber(foreign ? 1 : 0);
      clearRunq(s);
      t.mask = Abi.MASKED_UNINTERRUPTIBLE;
      t.next = ContinueResume.frame();
      if (!foreign) {
        addRunq(s, t);
      }
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "L"));
      if (foreign) {
        s.bindCarrier(0);
        s.caps.get(0).drainInbox();
      }
      String label = "TD-1 later-" + (foreign ? "foreign" : "owner");
      check(
          label + ": blocked while MU",
          "blocked".equals(ack) && snd.blockedOn instanceof ThrowToBlocker,
          "ack=" + ack + " snd.blockedOn=" + snd.blockedOn);
      t.mask = Abi.UNMASKED;
      addRunq(s, t);
      steps(s, 0, 10);
      s.unbindCarrier(0);
      steps(s, 1, 3);
      s.unbindCarrier(1);
      check(label + ": handler ran", saw.get(), "saw=" + saw.get());
      assertRaiseSiteRelease(s, label, t, snd);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
      try {
        s.unbindCarrier(1);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /** TD-1 / TF-1: MI raised at interruptible park; sender released; target alive. */
  private static void miRaisedAtInterruptiblePark() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      ParksForever handler = new ParksForever(saw, s.trace);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "mi-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.MASKED_INTERRUPTIBLE);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      MVar m = new MVar(s.trace);
      Code parkBody =
          new Code() {
            @Override
            public int run(int label, Fiber f) {
              f.next = ContinueResume.frame();
              return m.take(f);
            }

            @Override
            public Info info(int label) {
              return Info.block(this, 0, Abi.FUNCTION, "mi-pb", 0, 0, 0, 0);
            }
          };
      t.next = Info.block(parkBody, 0, Abi.FUNCTION, "mi-pb", 0, 0, 0, 0);
      addRunq(s, t);
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "MI"));
      steps(s, 0, 10);
      check("TD-1 MI-park: ack blocked", "blocked".equals(ack), "ack=" + ack);
      check("TD-1 MI-park: handler ran", saw.get(), "saw=" + saw.get());
      assertRaiseSiteRelease(s, "TD-1 MI-park", t, snd);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * TD-1 / TF-1 LOST-single: UNMASKED + LOST, one sender, no second throwTo.
   * Raise-site release must deliver while the target stays alive.
   */
  private static void lostSingleRaisesAndReleases() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      ParksForever handler = new ParksForever(saw, s.trace);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "ls-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.UNMASKED);
      Fiber a = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.UNMASKED;
      WaitEdge edge =
          new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "ls", t, 7L);
      t.next = ContinueResume.frame();
      t.state = FiberState.RUNNING;
      Fiber.park(t, new StubLostBlocker(), edge);
      String ack = s.throwTo(a, t, new HsException(HsException.USER, "L1"));
      check(
          "TD-1 LOST-single: ack blocked after LOST defer",
          "blocked".equals(ack) && a.blockedOn instanceof ThrowToBlocker,
          "ack=" + ack + " blockedOn=" + a.blockedOn);
      check(
          "TD-1 LOST-single: deferred present",
          t.deferredAsync != null,
          "deferred=" + t.deferredAsync);
      s.postToOwner(t, new MessageWakeup(t, edge));
      s.caps.get(0).drainInbox();
      clearRunq(s);
      addRunq(s, t);
      steps(s, 0, 10);
      check("TD-1 LOST-single: handler ran", saw.get(), "saw=" + saw.get());
      assertRaiseSiteRelease(s, "TD-1 LOST-single", t, a);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Raise-site release: delivered ack, sender unblocked, target not DONE. */
  private static void assertRaiseSiteRelease(Scheduler s, String label, Fiber target, Fiber sender) {
    boolean delivered =
        s.trace.stream().anyMatch(line -> line.equals("throwto-ack " + sender.id + " delivered"));
    boolean dead =
        s.trace.stream().anyMatch(line -> line.equals("throwto-ack " + sender.id + " dead"));
    check(
        label + ": sender released with delivered ack while target alive",
        delivered
            && !dead
            && sender.blockedOn == null
            && target.state != FiberState.DONE,
        "delivered="
            + delivered
            + " dead="
            + dead
            + " snd.state="
            + sender.state
            + " blockedOn="
            + sender.blockedOn
            + " t.state="
            + target.state);
  }

  /**
   * TD-3: under MASKED_INTERRUPTIBLE + LOST, later request raised first (DO-3).
   * Frozen UNMASKED A-first cases stay elsewhere.
   */
  private static void do3MiLostLaterFirst() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicReferenceEx order = new AtomicReferenceEx();
      TakesExceptionTagged outer = new TakesExceptionTagged(order);
      outer.self = Info.block(outer, 0, Abi.FUNCTION, "do3-o", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, outer.self, Abi.UNMASKED);
      AtomicReferenceEx innerTag = new AtomicReferenceEx();
      TakesExceptionTagged inner = new TakesExceptionTagged(innerTag);
      inner.self = Info.block(inner, 0, Abi.FUNCTION, "do3-i", 0, 0, 0, 0);
      CatchFrame.push(t, inner.self, Abi.UNMASKED);
      Fiber a = s.newFiber(0);
      Fiber b = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      WaitEdge edge =
          new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "do3", t, 6L);
      t.next = ContinueResume.frame();
      t.state = FiberState.RUNNING;
      Fiber.park(t, new StubLostBlocker(), edge);
      s.throwTo(a, t, new HsException(HsException.USER, "A"));
      s.postToOwner(t, new MessageWakeup(t, edge));
      s.caps.get(0).drainInbox();
      s.throwTo(b, t, new HsException(HsException.USER, "B"));
      t.mask = Abi.UNMASKED;
      clearRunq(s);
      addRunq(s, t);
      steps(s, 0, 8);
      check(
          "TD-3 DO3-MI-LOST: later (B) raised first",
          "B".equals(innerTag.tag),
          "inner=" + innerTag.tag + " outer=" + order.tag);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * TD-4 / TF-2: MI + LOST on completed take must not raise / must keep V; lost-wait
   * token blocks raise; after unmask, LIFO raises E2 first with V observed before raise.
   */
  private static void miValuePreserved() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicReferenceEx raisedTag = new AtomicReferenceEx();
      TakesExceptionTagged handler = new TakesExceptionTagged(raisedTag);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "miv-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.MASKED_INTERRUPTIBLE);
      AtomicBoolean sawV = new AtomicBoolean();
      UnmaskAfterValue cont = new UnmaskAfterValue(sawV);
      t.pushInfo(cont.self);
      Fiber s1 = s.newFiber(0);
      Fiber s2 = s.newFiber(0);
      clearRunq(s);
      MVar m = new MVar(s.trace);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      t.next = ContinueResume.frame();
      m.take(t);
      Fiber putter = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      putter.r[1] = "V";
      putter.next = ContinueResume.frame();
      m.put(putter);
      String a1 = s.throwTo(s1, t, new HsException(HsException.USER, "E1"));
      String a2 = s.throwTo(s2, t, new HsException(HsException.USER, "E2"));
      check(
          "TD-4 MI-value: lost-wait token set",
          t.deferredLostToken != null,
          "deferredLostToken=" + t.deferredLostToken + " a1=" + a1 + " a2=" + a2);
      check(
          "TD-4 MI-value: no raise while on lost wait",
          raisedTag.tag == null && t.raised == null,
          "tag=" + raisedTag.tag + " raised=" + t.raised);
      check("TD-4 MI-value: V present on taker", "V".equals(t.r[0]), "r0=" + t.r[0]);
      check("TD-4 MI-value: MVar empty after hand-off", !m.isFull(), "full=" + m.isFull());
      addRunq(s, t);
      steps(s, 0, 12);
      check("TD-4 MI-value: V observed before raise", sawV.get(), "sawV=" + sawV.get());
      check(
          "TD-4 MI-value: post-unmask E2 first (LIFO)",
          "E2".equals(raisedTag.tag),
          "tag=" + raisedTag.tag);
      check(
          "TD-4 MI-value: both senders released",
          s1.blockedOn == null && s2.blockedOn == null,
          "s1=" + s1.blockedOn + " s2=" + s2.blockedOn);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** TD-6: black-hole wait under MI is not raised (Thunk UNINTERRUPTIBLE). */
  private static void blackHoleMiHold() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "bhmi-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.MASKED_INTERRUPTIBLE);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      Thunk th =
          new Thunk(
              Info.thunk(
                  new Code() {
                    @Override
                    public int run(int l, Fiber f) {
                      return Abi.RETURN;
                    }

                    @Override
                    public Info info(int l) {
                      return Info.thunk(this, 0, "bh");
                    }
                  },
                  0,
                  "bh"));
      th.tryClaimForTest();
      synchronized (RtsLock.LOCK) {
        t.blockedOn = th;
        t.state = FiberState.BLOCKED;
      }
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "BH"));
      check("TD-6 BH-MI: ack blocked", "blocked".equals(ack), "ack=" + ack);
      check(
          "TD-6 BH-MI: not raised",
          !saw.get() && t.raised == null && t.pendingAsyncCount() == 1,
          "saw=" + saw.get() + " raised=" + t.raised + " pending=" + t.pendingAsyncCount());
      check(
          "TD-6 BH-MI: still on thunk",
          t.blockedOn == th && t.state == FiberState.BLOCKED,
          "blockedOn=" + t.blockedOn + " state=" + t.state);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** TD-5 / TT-2: timer/NIO/STM/MVar/running raise (handler observed). */
  private static void tt2RaiseTable() {
    String[] kinds = {"mvar", "timer", "nio", "stm", "running"};
    for (String kind : kinds) {
      tt2One(kind, false);
    }
    for (String kind : new String[] {"mvar", "timer", "nio", "running"}) {
      tt2One(kind, true);
    }
  }

  private static void tt2One(String kind, boolean foreign) {
    Scheduler s = new Scheduler(foreign ? 2 : 1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    NioWait nio = null;
    try {
      if (!foreign) {
        s.bindCarrier(0);
      }
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "tt2-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.UNMASKED);
      Cont cont = new Cont();
      t.pushInfo(cont.self);
      Fiber snd = s.newFiber(foreign ? 1 : 0);
      clearRunq(s);
      t.mask = Abi.UNMASKED;
      t.next = ContinueResume.frame();
      switch (kind) {
        case "mvar" -> new MVar(s.trace).take(t);
        case "timer" -> ts.arm(t, 100000);
        case "nio" -> {
          nio = new NioWait(s.trace);
          nio.waitReadable(t);
        }
        case "stm" -> {
          TVar tv = Stm.newTVar(0, s.trace);
          Stm.atomically(
              t,
              s.trace,
              txn -> {
                if ((Integer) txn.read(tv) == 0) {
                  Stm.retry();
                }
              });
        }
        case "running" -> addRunq(s, t);
        default -> throw new IllegalArgumentException(kind);
      }
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "E-" + kind));
      if (foreign) {
        s.bindCarrier(0);
      }
      steps(s, 0, 20);
      s.unbindCarrier(0);
      if (foreign) {
        steps(s, 1, 2);
        s.unbindCarrier(1);
      }
      String label = "TD-5 TT-2 " + (foreign ? "foreign-" : "owner-") + kind;
      check(label + ": handler ran", saw.get(), "ack=" + ack + " saw=" + saw.get());
      check(
          label + ": not stranded BLOCKED",
          t.state != FiberState.BLOCKED,
          "state=" + t.state + " blockedOn=" + t.blockedOn);
    } catch (Exception e) {
      check("TD-5 TT-2 " + kind + " no exception", false, e.toString());
    } finally {
      if (nio != null) {
        try {
          nio.close();
        } catch (Exception ignored) {
          // best-effort
        }
      }
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
      if (foreign) {
        try {
          s.unbindCarrier(1);
        } catch (RuntimeException ignored) {
          // already unbound
        }
      }
    }
  }

  /** TD-2 / DN-3: two-owner raise race — 0 stuck / 200 over 3 runs. */
  private static void twoOwnerRaiseRace() {
    int per = 200;
    int rounds = 200;
    for (int run = 0; run < 3; run++) {
      int stuckTotal = 0;
      int badRounds = 0;
      int excRounds = 0;
      for (int r = 0; r < rounds; r++) {
        Scheduler s = new Scheduler(4);
        java.util.ArrayList<Fiber> senders = new java.util.ArrayList<>();
        java.util.ArrayList<Fiber> targets = new java.util.ArrayList<>();
        for (int i = 0; i < per; i++) {
          for (int cap = 0; cap < 2; cap++) {
            Fiber t = s.newFiber(cap);
            Fiber snd = s.newFiber(cap + 2);
            targets.add(t);
            senders.add(snd);
          }
        }
        clearRunq(s);
        for (int i = 0; i < senders.size(); i++) {
          s.throwTo(senders.get(i), targets.get(i), new HsException(HsException.USER, "r" + i));
        }
        java.util.concurrent.CyclicBarrier bar = new java.util.concurrent.CyclicBarrier(2);
        java.util.concurrent.CopyOnWriteArrayList<Throwable> errs =
            new java.util.concurrent.CopyOnWriteArrayList<>();
        Thread[] th = new Thread[2];
        for (int cap = 0; cap < 2; cap++) {
          final int c = cap;
          th[cap] =
              new Thread(
                  () -> {
                    try {
                      s.bindCarrier(c);
                      bar.await();
                      s.caps.get(c).drainInbox();
                    } catch (Throwable e) {
                      errs.add(e);
                    } finally {
                      s.unbindCarrier(c);
                    }
                  });
          th[cap].start();
        }
        try {
          th[0].join();
          th[1].join();
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
          errs.add(ie);
        }
        for (int cap = 2; cap < 4; cap++) {
          s.bindCarrier(cap);
          s.caps.get(cap).drainInbox();
          s.unbindCarrier(cap);
        }
        int stuck = 0;
        for (Fiber snd : senders) {
          if (snd.blockedOn instanceof ThrowToBlocker tb
              && tb.request().state() == AsyncReq.State.RAISED) {
            stuck++;
          }
        }
        if (!errs.isEmpty()) {
          excRounds++;
        }
        if (stuck > 0) {
          badRounds++;
        }
        stuckTotal += stuck;
      }
      check(
          "TD-2 two-owner race run " + run + ": 0/200 stuck",
          badRounds == 0 && excRounds == 0,
          "badRounds=" + badRounds + " stuckTotal=" + stuckTotal + " excRounds=" + excRounds);
    }
  }

  /** TD-8: throwToRequests map empty after death drain. */
  private static void throwToRequestsNoLeakOnDeath() {
    Scheduler s = new Scheduler(2);
    try {
      Fiber t = s.newFiber(0);
      int n = 50;
      java.util.ArrayList<Fiber> senders = new java.util.ArrayList<>();
      for (int i = 0; i < n; i++) {
        senders.add(s.newFiber(1));
      }
      clearRunq(s);
      t.mask = Abi.MASKED_UNINTERRUPTIBLE;
      for (Fiber f : senders) {
        s.throwTo(f, t, new HsException(HsException.USER, "z"));
      }
      synchronized (RtsLock.LOCK) {
        t.state = FiberState.DONE;
      }
      s.ackThrowers(t, "dead");
      s.bindCarrier(0);
      s.caps.get(0).drainInbox();
      s.unbindCarrier(0);
      java.lang.reflect.Field fld = Scheduler.class.getDeclaredField("throwToRequests");
      fld.setAccessible(true);
      int left = ((java.util.Map<?, ?>) fld.get(s)).size();
      s.bindCarrier(1);
      s.caps.get(1).drainInbox();
      s.unbindCarrier(1);
      check("TD-8 throwToRequests empty after death drain", left == 0, "size=" + left);
    } catch (ReflectiveOperationException e) {
      check("TD-8 throwToRequests leak probe", false, e.toString());
    }
  }

  /**
   * S1 (ADR 0018 §1 async clause): {@code throwTo} delivered while a void
   * frame sits on the stack above an update frame inside a thunk
   * evaluation. The void frame is captured into the outer {@link ApStack}
   * with an empty payload and replayed when the thunk is re-entered; the
   * action's effect runs exactly once. Stack: Catch, UPD(T2), voidFrame,
   * UPD(T1); T1's body yields a 1-void PAP whose entry bumps the counter.
   * Deterministic: one capability, harness delivery, {@link Dispatcher#run}.
   */
  private static void voidFrameThrowToPending() {
    Scheduler s = new Scheduler(1);
    try {
      AtomicInteger effect = new AtomicInteger();
      AtomicInteger outerRuns = new AtomicInteger();
      ActBody act = new ActBody(effect);
      Pap pap = Pap.ofFunction(act.self());
      PapBody innerBody = new PapBody(pap);
      Thunk t1 = new Thunk(innerBody.self());
      Thunk t2 = new Thunk(new OuterBody(outerRuns).self());
      if (!t1.tryClaimForTest() || !t2.tryClaimForTest()) {
        check("S1-VT: claim both thunks", false, "claim failed");
        return;
      }
      Fiber f = s.newFiber(0);
      clearRunq(s);
      f.mask = Abi.UNMASKED;
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "s1-h", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check("S1-VT: catch push", false, "reserve failed");
        return;
      }
      t2.installUpdateFrameForTest(f);
      if (!f.reserve(0, 1)) {
        check("S1-VT: void frame reserve", false, String.valueOf(f.faultMessage()));
        return;
      }
      f.pushInfo(ApplyFrame.voidFrame());
      t1.installUpdateFrameForTest(f);
      f.next = innerBody.self();
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, "s1-v"), "s1-v");
      int st = Dispatcher.run(f);
      boolean packaged = t1.stateAcquire() == Thunk.INDIRECTION && t1.payload() instanceof ApStack
          && t2.stateAcquire() == Thunk.INDIRECTION && t2.payload() instanceof ApStack;
      check("S1-VT: throwTo delivered; both thunks packaged as ApStacks",
          packaged && saw.get() && st == Abi.DONE,
          "st=" + st + " saw=" + saw.get() + " t1=" + t1.stateAcquire() + "/" + t1.payload()
              + " t2=" + t2.stateAcquire() + "/" + t2.payload());
      if (!packaged) {
        return;
      }
      ApStack outer = (ApStack) t2.payload();
      ApStack inner = (ApStack) t1.payload();
      check("S1-VT: outer ApStack captures enter + void frame (2 frames)",
          outer.frameCount() == 2, "frames=" + outer.frameCount());
      check("S1-VT: inner ApStack holds only the resume snap",
          inner.frameCount() == 1, "frames=" + inner.frameCount());
      check("S1-VT: effect not run before the re-force",
          effect.get() == 0 && outerRuns.get() == 0,
          "effect=" + effect.get() + " outer=" + outerRuns.get());
      Fiber g = s.newFiber(0);
      clearRunq(s);
      g.next = new EnterThunk(t2).entry();
      int st2 = Dispatcher.run(g);
      check("S1-VT: re-force replays to DONE with the effect exactly once",
          st2 == Abi.DONE && effect.get() == 1 && g.w[0] == 7,
          "st=" + st2 + " effect=" + effect.get() + " w0=" + g.w[0]
              + " fault=" + g.faultMessage());
      check("S1-VT: outer body never re-ran", outerRuns.get() == 0,
          "outerRuns=" + outerRuns.get());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; Dispatcher-only path like the BH-6 check.
      }
    }
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
      }
    }
  }

  private static void addRunq(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      // Remove-then-add: idempotent like the scheduler API, so a fiber the
      // test already queued is moved to the tail instead of duplicated.
      s.caps.get(f.capId).runq.remove(f);
      s.caps.get(f.capId).runq.addLast(f);
      f.runQueueCap = f.capId;
    }
  }

  private static void steps(Scheduler s, int cap, int n) {
    for (int i = 0; i < n; i++) {
      s.stepCapability(cap);
    }
  }

  /** S1-VT: the 1-void action whose entry is the counted effect. */
  private static final class ActBody extends Code {
    private final AtomicInteger effect;
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s1-act", 0, 0, 1, 0, 0);

    ActBody(AtomicInteger effect) {
      this.effect = effect;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      effect.incrementAndGet();
      f.w[0] = 7;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** S1-VT: inner thunk body yielding the 1-void PAP. */
  private static final class PapBody extends Code {
    private final Pap pap;
    private final Info self = Info.thunk(this, 0, "s1-inner");

    PapBody(Pap pap) {
      this.pap = pap;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = pap;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** S1-VT: outer thunk body; must never run (suspend/resume, not re-run). */
  private static final class OuterBody extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.thunk(this, 0, "s1-outer");

    OuterBody(AtomicInteger runs) {
      this.runs = runs;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return f.fault("S1-VT: outer body re-ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** S1-VT: ENTER a thunk (re-force). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "s1-enter", 0, 0, 0, 0);

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Cont extends Code {
    final Info self = Info.block(this, 0, Abi.RETURN_POINT, "cont", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * TF-2 continuation: observe V, unmask, then CONTINUE so the next poll can
   * raise the LIFO-front request after the LOST→deferred hop.
   */
  private static final class UnmaskAfterValue extends Code {
    final AtomicBoolean sawV;
    final Info self = Info.block(this, 0, Abi.RETURN_POINT, "miv-c", 0, 0, 0, 0);
    private int phase;

    UnmaskAfterValue(AtomicBoolean sawV) {
      this.sawV = sawV;
    }

    @Override
    public int run(int label, Fiber f) {
      if (phase == 0) {
        f.popR();
        sawV.set("V".equals(f.r[0]));
        f.mask = Abi.UNMASKED;
        phase = 1;
        f.next = self;
        return Abi.CONTINUE;
      }
      f.next = Info.block(new Done(), 0, Abi.FUNCTION, "miv-d", 0, 0, 0, 0);
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** TF-1: handler that parks forever so the target never reaches DONE. */
  private static final class ParksForever extends Code {
    final AtomicBoolean saw;
    final List<String> trace;
    Info self;

    ParksForever(AtomicBoolean saw, List<String> trace) {
      this.saw = saw;
      this.trace = trace;
    }

    @Override
    public int run(int label, Fiber f) {
      // USER catch# delivers payload(), not the HsException wrapper.
      saw.set(!(f.r[0] instanceof HsException));
      MVar forever = new MVar(trace);
      f.next = ContinueResume.frame();
      return forever.take(f);
    }

    @Override
    public Info info(int label) {
      return self;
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
      // USER catch# delivers payload(), not the HsException wrapper.
      saw.set(!(f.r[0] instanceof HsException));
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
      // USER catch# delivers the thrown value. A wrapper is not that value.
      if (f.r[0] instanceof String s) {
        out.tag = s;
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
