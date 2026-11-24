// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * Wave 8 worktree 8-1: O(1) active-{@code throwTo}-wait index
 * ({@link ThrowToWaitIndex}) plus zero-scan
 * {@link Scheduler#ackThrowers} checks.
 *
 * <p>Covers: death racing a {@code throwTo} link across threads; multiple
 * senders on one target (both {@link ThrowToBlocker} and legacy direct
 * {@code blockedOn == target} pins); revoked-sender cleanup with
 * REVOKED/RELEASED/RAISED transitions and stale-token safety; deferred LOST
 * plus inbox-pending drain on death; {@code !allowUserFfi} trace parity
 * ({@code throwto-release <id> dead}); and a 5,000-exit scaling regression
 * proving the registry still retains administrative (DONE) entries
 * (INV-HEAP-002) while exits complete without scanning.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave8ThrowToCheck}.
 */
public final class Wave8ThrowToCheck {
  private Wave8ThrowToCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.clear();
    }
  }

  private static HsException ex(String tag) {
    return new HsException(HsException.USER, tag);
  }

  public static void main(String[] args) throws Exception {
    deathRacingThrowToLink();
    multipleSendersMixedShapes();
    revokedSenderCleanup();
    raiseReleasesSender();
    deferredLostAndPendingDrain();
    noFfiTraceParity();
    deadTargetNegative();
    shutdownClearsIndex();
    crossSchedulerShutdownUnlinksForeign();
    crossSchedulerReplacementRepark();
    allowUserFfiToggleStress();
    sameSenderOverlappingCancelPreservesNewer();
    reparkReplacementLeavesNoStale();
    genericFiberParkIndexesAndWakes();
    directPinClearBlockForAsync();
    doneWaiterDeathAndShutdownClearsPointer();
    sameCapDirectOnMultiCap();
    scalingRegression();
    System.out.println("wave8-throwto " + checks + " checks failures " + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  /**
   * (+) Death racing a {@code throwTo} link across sender threads on two
   * capabilities. Every interleaving (park-before-death, dead-before-link,
   * park-after-death healed by the owner message apply) must end with all
   * senders released and the index empty, whatever the race outcome.
   */
  private static void deathRacingThrowToLink() throws Exception {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      clearRunq(s, 0);
      clearRunq(s, 1);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      int senders = 8;
      List<Fiber> parked = new ArrayList<>();
      for (int i = 0; i < senders; i++) {
        Fiber snd = s.newFiber(i % 2);
        parked.add(snd);
      }
      clearRunq(s, 0);
      clearRunq(s, 1);
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(senders);
      List<String> acks = java.util.Collections.synchronizedList(new ArrayList<>());
      for (Fiber snd : parked) {
        Thread t =
            new Thread(
                () -> {
                  try {
                    start.await(10, TimeUnit.SECONDS);
                    acks.add(s.throwTo(snd, target, ex("race")));
                  } catch (Exception e) {
                    acks.add("throw-" + e);
                  } finally {
                    done.countDown();
                  }
                });
        t.setDaemon(true);
        t.start();
      }
      start.countDown();
      // Kill the target as soon as the first park edge is indexed, while the
      // remaining senders are still racing through throwTo.
      long spin = 0;
      while (s.throwToWaitIndex.isEmpty() && spin < 10_000_000L) {
        spin++;
        Thread.yield();
      }
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check("race: first park observed before death", spin < 10_000_000L, "spin=" + spin);
      check("race: acks all blocked-or-dead",
          done.await(30, TimeUnit.SECONDS) && acks.size() == senders
              && acks.stream().allMatch(a -> a.equals("blocked") || a.equals("dead")),
          "acks=" + acks);
      // Heal any park-after-death edge via the owner message apply, then
      // release any cross-capability wakeups through their own owner.
      s.caps.get(0).drainInbox();
      s.unbindCarrier(0);
      s.bindCarrier(1);
      try {
        s.caps.get(1).drainInbox();
      } finally {
        s.unbindCarrier(1);
      }
      s.bindCarrier(0);
      boolean anyParked = false;
      for (Fiber snd : parked) {
        if (snd.state == FiberState.BLOCKED
            && snd.blockedOn instanceof ThrowToBlocker tb
            && tb.target() == target) {
          anyParked = true;
        }
      }
      check("race: no sender left parked on dead target", !anyParked, "see above");
      check("race: wait index empty", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      check("race: registry retains target + senders (INV-HEAP-002)",
          s.fibersSnapshot().contains(target)
              && s.fibersSnapshot().containsAll(parked),
          "snapshot=" + s.fibersSnapshot().size());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound above; the binding is per-capability-loop.
      }
    }
  }

  /**
   * (+) Several senders on one target through both park shapes: three
   * {@link ThrowToBlocker} senders plus one legacy direct
   * {@code blockedOn == target} pin (linked per the index contract). Death
   * wakes all of them and empties the index.
   */
  private static void multipleSendersMixedShapes() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber a = s.newFiber(0);
      Fiber b = s.newFiber(0);
      Fiber c = s.newFiber(0);
      Fiber legacy = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check("mixed: a blocked", "blocked".equals(s.throwTo(a, target, ex("a"))), "");
      check("mixed: b blocked", "blocked".equals(s.throwTo(b, target, ex("b"))), "");
      check("mixed: c blocked", "blocked".equals(s.throwTo(c, target, ex("c"))), "");
      synchronized (RtsLock.LOCK) {
        legacy.blockedOn = target;
        legacy.waitToken = new Object();
        legacy.state = FiberState.BLOCKED;
        // Direct pins are indexed explicitly (ThrowToWaitIndex contract).
        s.linkDirectThrowToWait(target, legacy);
      }
      check("mixed: index tracks all four",
          s.throwToWaitIndex.size() == 4 && s.throwToWaitIndex.hasWaiters(target),
          "size=" + s.throwToWaitIndex.size());
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check("mixed: blocker senders released",
          a.blockedOn == null && b.blockedOn == null && c.blockedOn == null
              && a.state == FiberState.READY && b.state == FiberState.READY
              && c.state == FiberState.READY,
          "a=" + a.state + " b=" + b.state + " c=" + c.state);
      check("mixed: legacy direct pin released",
          legacy.blockedOn == null && legacy.state == FiberState.READY,
          "blockedOn=" + legacy.blockedOn + " state=" + legacy.state);
      check("mixed: wait pointers cleared on death release",
          a.lastThrowToWaitIndex == null && b.lastThrowToWaitIndex == null
              && c.lastThrowToWaitIndex == null && legacy.lastThrowToWaitIndex == null,
          "a=" + a.lastThrowToWaitIndex + " legacy=" + legacy.lastThrowToWaitIndex);
      check("mixed: index empty", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      check("mixed: target raised nothing on DONE", target.raised == null,
          "raised=" + target.raised);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * (+) A sender interrupted by a third fiber while blocked in
   * {@code throwTo}: revoke cleans the index edge at once, keeps REVOKED
   * (death drain must not overwrite it with RELEASED), and stale tokens
   * stay LOST.
   */
  private static void revokedSenderCleanup() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check("revoke: blocked", "blocked".equals(s.throwTo(sender, target, ex("r"))), "");
      check("revoke: edge indexed",
          s.throwToWaitIndex.hasWaiters(target) && s.throwToWaitIndex.size() == 1,
          "size=" + s.throwToWaitIndex.size());
      ThrowToBlocker blocker = (ThrowToBlocker) sender.blockedOn;
      AsyncReq req = blocker.request();
      CancelResult cr = blocker.cancel(sender, sender.waitToken);
      check("revoke: CAS REMOVED", cr == CancelResult.REMOVED
          && req.state() == AsyncReq.State.REVOKED, "cr=" + cr + " state=" + req.state());
      check("revoke: edge cleaned at revoke", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      check("revoke: wait pointer retained while still parked",
          sender.lastThrowToWaitIndex == s.throwToWaitIndex,
          "last=" + sender.lastThrowToWaitIndex);
      check("revoke: stale token LOST",
          blocker.cancel(sender, new Object()) == CancelResult.LOST, "");
      check("revoke: repeat cancel LOST",
          blocker.cancel(sender, sender.waitToken) == CancelResult.LOST, "");
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check("revoke: death keeps REVOKED (no RELEASED overwrite)",
          req.state() == AsyncReq.State.REVOKED, "state=" + req.state());
      check("revoke: index still empty", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      s.releaseThrowToSender(sender, target, "test");
      check("revoke: sender released after death",
          sender.blockedOn == null && sender.state == FiberState.READY,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check("revoke: wait pointer cleared on release",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * WO-W40-CATCH-P4: same-capability cooperative short-circuit on a multi-cap
   * scheduler. A sender/target pair sharing cap 1 with the owner bound
   * delivers synchronously with zero {@link AsyncReq} allocation: the owning
   * harness records no {@code lastRaised}, the sender never parks, and the
   * wait index stays empty. Cross-capability still declines to the exact slow
   * path ({@code "blocked"} with the sender parked). Pre-P4 the multi-cap
   * pair below declined (harness recorded); single-cap behavior is unchanged.
   */
  private static void sameCapDirectOnMultiCap() {
    // The direct short-circuit is a fast-mode optimization by design: slow
    // mode keeps the harness record for test observability. Branch the
    // record assertions on the same live gates the delivery path uses.
    boolean fast = Scheduler.isFastRuntime() && AsyncHarness.isFastRuntime();
    Scheduler s = new Scheduler(2);
    s.bindCarrier(1);
    try {
      // Unblocked leg: running/ready unmasked target on the shared capability.
      Fiber target = s.newFiber(1);
      Fiber sender = s.newFiber(1);
      clearRunq(s, 0);
      clearRunq(s, 1);
      target.mask = Abi.UNMASKED;
      HsException payload = ex("wo-w40-samecap");
      String ack = s.throwTo(sender, target, payload);
      check("samecap: delivered synchronously", "delivered".equals(ack), "ack=" + ack);
      check("samecap: raise committed", target.deliveringAsync && target.raised == payload,
          "raised=" + target.raised);
      check("samecap: sender never parked",
          sender.blockedOn == null && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      if (fast) {
        check("samecap: zero-alloc direct (no harness record)",
            s.caps.get(1).async.lastRaised() == null,
            "last=" + s.caps.get(1).async.lastRaised());
      } else {
        check("samecap: slow mode keeps harness record",
            s.caps.get(1).async.lastRaised() != null,
            "no slow-path record");
      }
      check("samecap: index untouched", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      // MVar-blocked leg: interruptible park on the shared capability.
      MVar m = new MVar();
      Fiber parked = s.newFiber(1);
      parked.next = ContinueResume.frame();
      clearRunq(s, 0);
      clearRunq(s, 1);
      check("samecap: take parks", m.take(parked) == Abi.BLOCK, "no park");
      Fiber sender2 = s.newFiber(1);
      clearRunq(s, 0);
      clearRunq(s, 1);
      HsException payload2 = ex("wo-w40-samecap-mvar");
      String ack2 = s.throwTo(sender2, parked, payload2);
      check("samecap: mvar delivered", "delivered".equals(ack2), "ack=" + ack2);
      check("samecap: mvar raise committed", parked.deliveringAsync && parked.raised == payload2,
          "raised=" + parked.raised);
      check("samecap: mvar waiter unlinked", m.waiters() == 0, "waiters=" + m.waiters());
      if (fast) {
        check("samecap: mvar still zero-alloc direct",
            s.caps.get(1).async.lastRaised() == null,
            "last=" + s.caps.get(1).async.lastRaised());
      }
      // Cross-capability declines to the exact slow path bit-for-bit.
      Fiber far = s.newFiber(0);
      Fiber sender3 = s.newFiber(1);
      clearRunq(s, 0);
      clearRunq(s, 1);
      far.mask = Abi.UNMASKED;
      String ack3 = s.throwTo(sender3, far, ex("wo-w40-far"));
      check("samecap: cross-cap declines to slow path", "blocked".equals(ack3), "ack=" + ack3);
      check("samecap: cross-cap sender parked",
          sender3.blockedOn instanceof ThrowToBlocker,
          "blockedOn=" + sender3.blockedOn);
      s.releaseThrowToSender(sender3, far, "samecap-test");
      check("samecap: cross-cap sender released",
          sender3.blockedOn == null && sender3.state == FiberState.READY,
          "blockedOn=" + sender3.blockedOn + " state=" + sender3.state);
    } finally {
      s.unbindCarrier(1);
    }
  }

  /** (+) Synchronous raise releases the sender with a RAISED claim. */
  private static void raiseReleasesSender() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.UNMASKED;
      String ack = s.throwTo(sender, target, ex("now"));
      check("raise: delivered synchronously", "delivered".equals(ack), "ack=" + ack);
      check("raise: sender never parked",
          !(sender.blockedOn instanceof ThrowToBlocker) && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check("raise: target raised", target.raised != null, "");
      check("raise: index untouched", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      // Self-throw arms RAISE under every mask without parking.
      Fiber self = s.newFiber(0);
      clearRunq(s, 0);
      self.mask = Abi.MASKED_INTERRUPTIBLE;
      HsException selfEx = ex("self");
      check("raise: self delivered", "delivered".equals(s.throwTo(self, self, selfEx))
          && self.raised == selfEx, "raised=" + self.raised);
      check("raise: index empty after self", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * (+) Deferred LOST token and inbox-pending requests drain on death:
   * every unraised request is claimed RELEASED, every sender released, and
   * no raise lands on the DONE target.
   */
  private static void deferredLostAndPendingDrain() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber a = s.newFiber(0);
      Fiber b = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check("drain: a blocked", "blocked".equals(s.throwTo(a, target, ex("a"))), "");
      check("drain: b blocked", "blocked".equals(s.throwTo(b, target, ex("b"))), "");
      // Snapshot the queued requests without disturbing membership.
      List<AsyncReq> queued = new ArrayList<>(target.drainPendingAsync());
      for (AsyncReq r : queued) {
        target.enqueueAsync(r);
      }
      // The deferred sender is intentionally distinct from the parked pair:
      // when a deferred release wakes a sender whose own pending request is
      // still queued, that wake's cancel legitimately claims REVOKED before
      // the drain loop reaches it (verified identical on pristine classes).
      Fiber deferredSender = s.newFiber(0);
      AsyncReq lost = new AsyncReq(99L, ex("lost"), "lost", deferredSender);
      synchronized (RtsLock.LOCK) {
        target.deferredAsync = lost;
        target.deferredLostToken = b.waitToken;
      }
      check("drain: setup holds pending + deferred",
          target.pendingAsyncCount() == 2 && target.deferredAsync == lost
              && queued.size() == 2,
          "pending=" + target.pendingAsyncCount());
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check("drain: deferred RELEASED", lost.state() == AsyncReq.State.RELEASED,
          "state=" + lost.state());
      check("drain: pending RELEASED",
          queued.stream().allMatch(r -> r.state() == AsyncReq.State.RELEASED),
          "states=" + queued);
      check("drain: deferred cleared", target.deferredAsync == null
          && target.deferredLostToken == null && target.pendingAsyncCount() == 0,
          "pending=" + target.pendingAsyncCount());
      check("drain: senders released", a.blockedOn == null && b.blockedOn == null,
          "a=" + a.blockedOn + " b=" + b.blockedOn);
      check("drain: no raise on DONE", target.raised == null, "raised=" + target.raised);
      check("drain: index empty", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** (+) {@code !allowUserFfi} trace parity: death emits the release line. */
  private static void noFfiTraceParity() {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", new String("false"));
    // WO-W40-CATCH-P4: per-scheduler trace oracle (immune to harness
    // class-load order, unlike the static fast flags): under
    // -Dghcjvm.fastRuntime=true this scheduler discards tracing by design.
    try {
      Scheduler s = new Scheduler(1);
      boolean fast = !s.recordsTrace();
      s.bindCarrier(0);
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        clearRunq(s, 0);
        target.mask = Abi.MASKED_UNINTERRUPTIBLE;
        s.throwTo(sender, target, ex("t"));
        synchronized (RtsLock.LOCK) {
          target.state = FiberState.DONE;
        }
        s.ackThrowers(target, "dead");
        if (fast) {
          // Fast runtime discards tracing by design (recordTrace false with
          // a discarding trace list), so the release line is never recorded;
          // the death must still release the waiter, exactly like the
          // allowUserFfi leg below.
          check("trace: fast mode trace stays empty", s.trace.size() == 0,
              "size=" + s.trace.size());
          check("trace: fast mode still releases the waiter", sender.blockedOn == null,
              "blockedOn=" + sender.blockedOn);
        } else {
          String want = "throwto-release " + target.id + " dead";
          boolean found;
          synchronized (RtsLock.LOCK) {
            found = s.trace.contains(want);
          }
          check("trace: release line present", found, "trace=" + s.trace);
        }
      } finally {
        s.unbindCarrier(0);
      }
      // Negative leg: with the flag true the trace discards and the death
      // still releases the waiter.
      System.setProperty("ghcjvm.allowUserFfi", new String("true"));
      Scheduler p = new Scheduler(1);
      p.bindCarrier(0);
      try {
        Fiber target = p.newFiber(0);
        Fiber sender = p.newFiber(0);
        clearRunq(p, 0);
        target.mask = Abi.MASKED_UNINTERRUPTIBLE;
        p.throwTo(sender, target, ex("t"));
        synchronized (RtsLock.LOCK) {
          target.state = FiberState.DONE;
        }
        p.ackThrowers(target, "dead");
        check("trace: production trace stays empty", p.trace.size() == 0,
            "size=" + p.trace.size());
        check("trace: waiter still released", sender.blockedOn == null,
            "blockedOn=" + sender.blockedOn);
      } finally {
        p.unbindCarrier(0);
      }
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }

  /**
   * (-) Dead or faulted targets never link a wait: the handshake answers
   * {@code dead} with no park, no edge, and no message left behind.
   */
  private static void deadTargetNegative() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber done = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      synchronized (RtsLock.LOCK) {
        done.state = FiberState.DONE;
      }
      check("neg: dead target answers dead",
          "dead".equals(s.throwTo(sender, done, ex("x"))) && sender.blockedOn == null,
          "blockedOn=" + sender.blockedOn);
      Fiber faulted = s.newFiber(0);
      clearRunq(s, 0);
      faulted.fault("boom");
      check("neg: faulted target answers dead",
          "dead".equals(s.throwTo(sender, faulted, ex("y"))) && sender.blockedOn == null,
          "blockedOn=" + sender.blockedOn);
      check("neg: index empty", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      // Unknown edges unlink idempotently without touching the count.
      int before = s.throwToWaitIndex.size();
      s.throwToWaitIndex.unlink(done, sender);
      List<Fiber> none;
      synchronized (RtsLock.LOCK) {
        none = s.throwToWaitIndex.removeAll(done);
      }
      check("neg: unknown unlink is a no-op", none == null
          && s.throwToWaitIndex.size() == before, "");
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** (-) Scheduler shutdown settles every wait edge at once. */
  private static void shutdownClearsIndex() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      s.throwTo(sender, target, ex("s"));
      check("shutdown: edge indexed", s.throwToWaitIndex.size() == 1,
          "size=" + s.throwToWaitIndex.size());
      s.unbindCarrier(0);
      s.shutdown();
      check("shutdown: index cleared", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      check("shutdown: wait pointer cleared",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound before shutdown.
      }
    }
  }

  /**
   * (+) Cross-scheduler shutdown while a sender is parked on a foreign
   * target: the edge lives in the TARGET scheduler's index, so shutting down
   * the sender scheduler must unlink it there — no {@code (target,
   * deadSender)} retention in any foreign index.
   */
  private static void crossSchedulerShutdownUnlinksForeign() {
    Scheduler senderSched = new Scheduler(1);
    Scheduler targetSched = new Scheduler(1);
    senderSched.bindCarrier(0);
    try {
      Fiber target = targetSched.newFiber(0);
      Fiber sender = senderSched.newFiber(0);
      synchronized (RtsLock.LOCK) {
        senderSched.caps.get(0).runq.clear();
        targetSched.caps.get(0).runq.clear();
      }
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      // Genuine API path: arrangePark with a blocker owned by the target
      // scheduler, so the edge is indexed in the FOREIGN index.
      HsException e = ex("xsend");
      AsyncReq req = new AsyncReq(0L, e, "xsend", sender);
      ThrowToBlocker blocker =
          new ThrowToBlocker(targetSched, new MessageThrowTo(target, sender, e, true), req, false);
      ThrowToBlocker.arrangePark(sender, blocker);
      check(
          "xshutdown: edge indexed in foreign (target) scheduler only",
          senderSched.throwToWaitIndex.isEmpty()
              && targetSched.throwToWaitIndex.size() == 1
              && targetSched.throwToWaitIndex.hasWaiters(target),
          "senderIdx=" + senderSched.throwToWaitIndex.size()
              + " targetIdx=" + targetSched.throwToWaitIndex.size());
      senderSched.unbindCarrier(0);
      senderSched.shutdown();
      check(
          "xshutdown: foreign index retains no dead sender",
          targetSched.throwToWaitIndex.isEmpty(),
          "size=" + targetSched.throwToWaitIndex.size());
      check(
          "xshutdown: sender settled",
          sender.blockedOn == null && sender.state == FiberState.DONE,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check(
          "xshutdown: wait pointer cleared",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
      check(
          "xshutdown: foreign target untouched",
          target.state != FiberState.DONE,
          "state=" + target.state);
    } finally {
      try {
        senderSched.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound before shutdown.
      }
    }
  }

  /**
   * (+) Cross-scheduler replacement re-park: a sender parked on scheduler A's
   * target that re-parks onto scheduler B's target without cancelling A's
   * blocker must leave no stale edge in A's index — checked immediately after
   * the re-park completes, after B's wait completes, and after the sender
   * scheduler shuts down. Covers both the {@link ThrowToBlocker#arrangePark}
   * shape and the generic {@link Fiber#park} plus legacy direct
   * {@code blockedOn == target} ({@link Scheduler#linkDirectThrowToWait})
   * shape.
   */
  private static void crossSchedulerReplacementRepark() {
    // Leg 1: arrangePark onto A, then arrangePark onto B.
    Scheduler schedA = new Scheduler(1);
    Scheduler schedB = new Scheduler(1);
    Scheduler senderSched = new Scheduler(1);
    schedA.bindCarrier(0);
    schedB.bindCarrier(0);
    senderSched.bindCarrier(0);
    try {
      Fiber targetA = schedA.newFiber(0);
      Fiber targetB = schedB.newFiber(0);
      Fiber sender = senderSched.newFiber(0);
      synchronized (RtsLock.LOCK) {
        schedA.caps.get(0).runq.clear();
        schedB.caps.get(0).runq.clear();
        senderSched.caps.get(0).runq.clear();
      }
      targetA.mask = Abi.MASKED_UNINTERRUPTIBLE;
      targetB.mask = Abi.MASKED_UNINTERRUPTIBLE;
      AsyncReq reqA = new AsyncReq(0L, ex("xa"), "xa", sender);
      ThrowToBlocker blockerA =
          new ThrowToBlocker(
              schedA, new MessageThrowTo(targetA, sender, ex("xa"), true), reqA, false);
      ThrowToBlocker.arrangePark(sender, blockerA);
      check(
          "xrepark-arrange: first wait indexed in A only",
          schedA.throwToWaitIndex.size() == 1
              && schedB.throwToWaitIndex.isEmpty()
              && senderSched.throwToWaitIndex.isEmpty(),
          "A=" + schedA.throwToWaitIndex.size()
              + " B=" + schedB.throwToWaitIndex.size());
      AsyncReq reqB = new AsyncReq(1L, ex("xb"), "xb", sender);
      ThrowToBlocker blockerB =
          new ThrowToBlocker(
              schedB, new MessageThrowTo(targetB, sender, ex("xb"), true), reqB, false);
      ThrowToBlocker.arrangePark(sender, blockerB);
      check(
          "xrepark-arrange: re-park prunes A immediately, B holds the live wait",
          schedA.throwToWaitIndex.isEmpty()
              && schedB.throwToWaitIndex.size() == 1
              && senderSched.throwToWaitIndex.isEmpty()
              && sender.blockedOn == blockerB,
          "A=" + schedA.throwToWaitIndex.size()
              + " B=" + schedB.throwToWaitIndex.size());
      schedB.releaseThrowToSender(sender, targetB, "test");
      check(
          "xrepark-arrange: B completion leaves both indexes empty",
          schedA.throwToWaitIndex.isEmpty()
              && schedB.throwToWaitIndex.isEmpty()
              && sender.blockedOn == null,
          "A=" + schedA.throwToWaitIndex.size()
              + " B=" + schedB.throwToWaitIndex.size()
              + " blockedOn=" + sender.blockedOn);
      check(
          "xrepark-arrange: wait pointer cleared on wake",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
      senderSched.unbindCarrier(0);
      senderSched.shutdown();
      check(
          "xrepark-arrange: sender shutdown keeps both indexes empty",
          schedA.throwToWaitIndex.isEmpty() && schedB.throwToWaitIndex.isEmpty(),
          "A=" + schedA.throwToWaitIndex.size()
              + " B=" + schedB.throwToWaitIndex.size());
      check(
          "xrepark-arrange: sender settled",
          sender.blockedOn == null && sender.state == FiberState.DONE,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check(
          "xrepark-arrange: wait pointer cleared",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
    } finally {
      try {
        schedA.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound above; the binding is per-capability-loop.
      }
      try {
        schedB.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound above; the binding is per-capability-loop.
      }
      try {
        senderSched.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound before shutdown.
      }
    }
    // Leg 2: generic Fiber.park onto C, then legacy direct pin onto D.
    Scheduler schedC = new Scheduler(1);
    Scheduler schedD = new Scheduler(1);
    Scheduler senderSched2 = new Scheduler(1);
    schedC.bindCarrier(0);
    schedD.bindCarrier(0);
    senderSched2.bindCarrier(0);
    try {
      Fiber targetC = schedC.newFiber(0);
      Fiber targetD = schedD.newFiber(0);
      Fiber sender = senderSched2.newFiber(0);
      synchronized (RtsLock.LOCK) {
        schedC.caps.get(0).runq.clear();
        schedD.caps.get(0).runq.clear();
        senderSched2.caps.get(0).runq.clear();
      }
      targetC.mask = Abi.MASKED_UNINTERRUPTIBLE;
      targetD.mask = Abi.MASKED_UNINTERRUPTIBLE;
      sender.next = ReEnter.frame();
      AsyncReq req = new AsyncReq(9L, ex("xc"), "xc", sender);
      ThrowToBlocker tbC =
          new ThrowToBlocker(schedC, new MessageThrowTo(targetC, sender, ex("xc"), true), req, false);
      WaitEdge edge =
          new WaitEdge(
              WaitEdge.Kind.THROWTO_SENDER,
              WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              targetC,
              sender,
              sender.id);
      Fiber.park(sender, tbC, edge);
      check(
          "xrepark-direct: generic park indexed in C only",
          schedC.throwToWaitIndex.size() == 1
              && schedD.throwToWaitIndex.isEmpty()
              && senderSched2.throwToWaitIndex.isEmpty(),
          "C=" + schedC.throwToWaitIndex.size()
              + " D=" + schedD.throwToWaitIndex.size());
      synchronized (RtsLock.LOCK) {
        sender.blockedOn = targetD;
        sender.waitToken = new Object();
        sender.state = FiberState.BLOCKED;
        schedD.linkDirectThrowToWait(targetD, sender);
      }
      check(
          "xrepark-direct: direct re-park prunes C immediately, D holds the live pin",
          schedC.throwToWaitIndex.isEmpty()
              && schedD.throwToWaitIndex.size() == 1
              && senderSched2.throwToWaitIndex.isEmpty(),
          "C=" + schedC.throwToWaitIndex.size()
              + " D=" + schedD.throwToWaitIndex.size());
      check(
          "xrepark-direct: clear reports REMOVED",
          sender.clearBlockForAsync() == CancelResult.REMOVED,
          "");
      check(
          "xrepark-direct: clear leaves both indexes empty",
          schedC.throwToWaitIndex.isEmpty() && schedD.throwToWaitIndex.isEmpty()
              && sender.blockedOn == null && sender.state == FiberState.READY,
          "C=" + schedC.throwToWaitIndex.size()
              + " D=" + schedD.throwToWaitIndex.size()
              + " blockedOn=" + sender.blockedOn);
    } finally {
      try {
        schedC.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound above; the binding is per-capability-loop.
      }
      try {
        schedD.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound above; the binding is per-capability-loop.
      }
      try {
        senderSched2.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound above; the binding is per-capability-loop.
      }
    }
  }

  /**
   * (+) Concurrent {@code ghcjvm.allowUserFfi} toggle stress: the
   * {@code (raw, enabled)} snapshot is published atomically, so a reader
   * that observes a stable property value always agrees with {@link
   * Boolean#getBoolean}, and quiesced reads stick both ways (a torn cache
   * would poison all future calls).
   */
  private static void allowUserFfiToggleStress() throws Exception {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    try {
      int togglers = 2;
      int readers = 4;
      int iters = 25_000;
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(togglers + readers);
      List<String> torn = java.util.Collections.synchronizedList(new ArrayList<>());
      for (int t = 0; t < togglers; t++) {
        Thread th =
            new Thread(
                () -> {
                  try {
                    start.await(10, TimeUnit.SECONDS);
                    for (int i = 0; i < iters; i++) {
                      System.setProperty(
                          "ghcjvm.allowUserFfi", new String(i % 2 == 0 ? "true" : "false"));
                    }
                  } catch (Exception e) {
                    torn.add("toggle-" + e);
                  } finally {
                    done.countDown();
                  }
                });
        th.setDaemon(true);
        th.start();
      }
      for (int r = 0; r < readers; r++) {
        Thread th =
            new Thread(
                () -> {
                  try {
                    start.await(10, TimeUnit.SECONDS);
                    for (int i = 0; i < iters; i++) {
                      String before = System.getProperty("ghcjvm.allowUserFfi");
                      boolean got = Scheduler.isAllowUserFfi();
                      String after = System.getProperty("ghcjvm.allowUserFfi");
                      // Reference stability (not equals): the togglers always
                      // store a fresh String, so before == after means no
                      // toggle landed between the two reads and isAllowUserFfi
                      // sampled that same reference. An equals check would be
                      // unsound here — "false" -> "true" -> "false" brackets
                      // equal values around a genuine toggle.
                      if (before == after
                          && after != null
                          && got != "true".equalsIgnoreCase(after)) {
                        torn.add(
                            "torn: got=" + got + " prop=" + after);
                        return;
                      }
                    }
                  } catch (Exception e) {
                    torn.add("read-" + e);
                  } finally {
                    done.countDown();
                  }
                });
        th.setDaemon(true);
        th.start();
      }
      start.countDown();
      check(
          "ffi-stress: hammer finished",
          done.await(120, TimeUnit.SECONDS),
          "timeout");
      check("ffi-stress: no torn (raw, enabled) reads", torn.isEmpty(), String.valueOf(torn));
      // Quiesced determinism both ways: a torn cache would stick forever.
      System.setProperty("ghcjvm.allowUserFfi", new String("false"));
      boolean allFalse = true;
      for (int i = 0; i < 10_000; i++) {
        allFalse &= !Scheduler.isAllowUserFfi();
      }
      check("ffi-stress: quiesced false sticks", allFalse, "");
      System.setProperty("ghcjvm.allowUserFfi", new String("true"));
      boolean allTrue = true;
      for (int i = 0; i < 10_000; i++) {
        allTrue &= Scheduler.isAllowUserFfi();
      }
      check("ffi-stress: quiesced true sticks", allTrue, "");
      System.clearProperty("ghcjvm.allowUserFfi");
      check("ffi-stress: absent reads false", !Scheduler.isAllowUserFfi(), "");
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }

  /**
   * (+) Same sender, overlapping {@link ThrowToBlocker} waits on one target:
   * cancelling the older registration removes ONLY its own edge — the newer
   * active wait stays indexed, so target death still releases the sender.
   */
  private static void sameSenderOverlappingCancelPreservesNewer() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check(
          "overlap: blocked",
          "blocked".equals(s.throwTo(sender, target, ex("one"))),
          "");
      ThrowToBlocker tb1 = (ThrowToBlocker) sender.blockedOn;
      Object token1 = sender.waitToken;
      check(
          "overlap: first wait indexed",
          s.throwToWaitIndex.size() == 1 && s.throwToWaitIndex.hasWaiters(target),
          "size=" + s.throwToWaitIndex.size());
      // Second park on the SAME target without cancelling the first.
      AsyncReq req2 = new AsyncReq(1L, ex("two"), "two", sender);
      ThrowToBlocker tb2 =
          new ThrowToBlocker(
              s, new MessageThrowTo(target, sender, ex("two"), true), req2, false);
      ThrowToBlocker.arrangePark(sender, tb2);
      check(
          "overlap: re-park supersedes with one edge",
          sender.blockedOn == tb2 && s.throwToWaitIndex.size() == 1,
          "blockedOn=" + sender.blockedOn + " size=" + s.throwToWaitIndex.size());
      check(
          "overlap: stale cancel reports REMOVED",
          tb1.cancel(sender, token1) == CancelResult.REMOVED,
          "");
      check(
          "overlap: newer edge survives stale cancel",
          s.throwToWaitIndex.size() == 1
              && s.throwToWaitIndex.hasWaiters(target)
              && sender.blockedOn == tb2
              && sender.state == FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn
              + " state=" + sender.state
              + " size=" + s.throwToWaitIndex.size());
      check(
          "overlap: stale cancel keeps newer wait pointer",
          sender.lastThrowToWaitIndex == s.throwToWaitIndex,
          "last=" + sender.lastThrowToWaitIndex);
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check(
          "overlap: death still releases sender via newer wait",
          sender.blockedOn == null && sender.state == FiberState.READY,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check(
          "overlap: index empty",
          s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      check(
          "overlap: wait pointer cleared on death release",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * (+) Same sender re-parked on a replacement target without cancelling the
   * old wait: linking the new wait prunes the stale {@code (oldTarget,
   * sender)} edge, so completing the replacement wait leaves nothing behind
   * on the old target.
   */
  private static void reparkReplacementLeavesNoStale() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber oldTarget = s.newFiber(0);
      Fiber newTarget = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      oldTarget.mask = Abi.MASKED_UNINTERRUPTIBLE;
      newTarget.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check(
          "repark: blocked on old",
          "blocked".equals(s.throwTo(sender, oldTarget, ex("o"))),
          "");
      check(
          "repark: old wait indexed",
          s.throwToWaitIndex.hasWaiters(oldTarget),
          "size=" + s.throwToWaitIndex.size());
      AsyncReq reqN = new AsyncReq(7L, ex("n"), "new", sender);
      ThrowToBlocker tbN =
          new ThrowToBlocker(
              s, new MessageThrowTo(newTarget, sender, ex("n"), true), reqN, false);
      ThrowToBlocker.arrangePark(sender, tbN);
      check("repark: sender moved", sender.blockedOn == tbN, "blockedOn=" + sender.blockedOn);
      check(
          "repark: old edge pruned at park",
          !s.throwToWaitIndex.hasWaiters(oldTarget) && s.throwToWaitIndex.size() == 1,
          "size=" + s.throwToWaitIndex.size());
      s.releaseThrowToSender(sender, newTarget, "test");
      check(
          "repark: sender released",
          sender.blockedOn == null && sender.state == FiberState.READY,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check(
          "repark: wait pointer cleared on release",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
      check(
          "repark: old target clean after replacement completes",
          !s.throwToWaitIndex.hasWaiters(oldTarget),
          "size=" + s.throwToWaitIndex.size());
      check(
          "repark: index empty",
          s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * (+) Generic {@link Fiber#park} with a {@link ThrowToBlocker} (via {@link
   * ThrowToBlocker#link}, not {@code arrangePark}) indexes the wait, so
   * target death wakes the sender through the death drain.
   */
  private static void genericFiberParkIndexesAndWakes() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      sender.next = ReEnter.frame();
      HsException e = ex("g");
      AsyncReq req = new AsyncReq(9L, e, "gen", sender);
      ThrowToBlocker tb =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, e, true), req, false);
      WaitEdge edge =
          new WaitEdge(
              WaitEdge.Kind.THROWTO_SENDER,
              WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              target,
              sender,
              sender.id);
      Fiber.park(sender, tb, edge);
      check(
          "genpark: parked",
          sender.state == FiberState.BLOCKED && sender.blockedOn == tb,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check(
          "genpark: link indexed the wait",
          s.throwToWaitIndex.size() == 1 && s.throwToWaitIndex.hasWaiters(target),
          "size=" + s.throwToWaitIndex.size());
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check(
          "genpark: death releases generic-park sender",
          sender.blockedOn == null && sender.state == FiberState.READY,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check(
          "genpark: wait pointer cleared on death release",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
      check(
          "genpark: index empty",
          s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * (+) Legacy direct {@code blockedOn == target} pin indexed via {@link
   * Scheduler#linkDirectThrowToWait} unlinks cleanly in {@link
   * Fiber#clearBlockForAsync}.
   */
  private static void directPinClearBlockForAsync() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      synchronized (RtsLock.LOCK) {
        sender.blockedOn = target;
        sender.waitToken = new Object();
        sender.state = FiberState.BLOCKED;
        s.linkDirectThrowToWait(target, sender);
      }
      check(
          "direct: pin indexed",
          s.throwToWaitIndex.size() == 1 && s.throwToWaitIndex.hasWaiters(target),
          "size=" + s.throwToWaitIndex.size());
      check(
          "direct: clear reports REMOVED",
          sender.clearBlockForAsync() == CancelResult.REMOVED,
          "");
      check(
          "direct: sender settled",
          sender.blockedOn == null && sender.waitToken == null && sender.state == FiberState.READY,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check(
          "direct: edge unlinked",
          s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      check(
          "direct: wait pointer cleared on clearBlockForAsync",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * (+) A waiter that faults (DONE) while parked: the death drain skips it
   * for release but must still drop its wait pointer (it holds no edge after
   * the drain), and shutdown must clear the pointer even for DONE fibers it
   * otherwise skips.
   */
  private static void doneWaiterDeathAndShutdownClearsPointer() {
    // Leg 1: DONE waiter at target death — drain skips release, clears pointer.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check("donewait: blocked",
          "blocked".equals(s.throwTo(sender, target, ex("d"))), "");
      synchronized (RtsLock.LOCK) {
        sender.state = FiberState.DONE;
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check("donewait: index empty", s.throwToWaitIndex.isEmpty(),
          "size=" + s.throwToWaitIndex.size());
      check("donewait: death clears DONE waiter pointer",
          sender.lastThrowToWaitIndex == null,
          "last=" + sender.lastThrowToWaitIndex);
    } finally {
      s.unbindCarrier(0);
    }
    // Leg 2: DONE waiter at shutdown — shutdown settles no DONE fiber but
    // must still drop its pointer.
    Scheduler p = new Scheduler(1);
    p.bindCarrier(0);
    Fiber sender2;
    try {
      Fiber target = p.newFiber(0);
      sender2 = p.newFiber(0);
      clearRunq(p, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      check("doneshutdown: blocked",
          "blocked".equals(p.throwTo(sender2, target, ex("d"))), "");
      synchronized (RtsLock.LOCK) {
        sender2.state = FiberState.DONE;
      }
      check("doneshutdown: pointer live while parked",
          sender2.lastThrowToWaitIndex == p.throwToWaitIndex,
          "last=" + sender2.lastThrowToWaitIndex);
      p.unbindCarrier(0);
      p.shutdown();
      check("doneshutdown: index cleared", p.throwToWaitIndex.isEmpty(),
          "size=" + p.throwToWaitIndex.size());
      check("doneshutdown: shutdown clears DONE waiter pointer",
          sender2.lastThrowToWaitIndex == null,
          "last=" + sender2.lastThrowToWaitIndex);
    } finally {
      try {
        p.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Already unbound before shutdown.
      }
    }
  }

  /**
   * (+) Scaling regression: 5,000 exits after {@code throwToEverUsed} with
   * {@code allowUserFfi = true} complete in well under 500 ms; the registry
   * keeps every administrative (DONE) entry while the index ends empty.
   */
  private static void scalingRegression() {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", new String("true"));
    try {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        // Mark throwTo as used so exits take the production slow path.
        Fiber warmTarget = s.newFiber(0);
        Fiber warmSender = s.newFiber(0);
        clearRunq(s, 0);
        warmTarget.mask = Abi.MASKED_UNINTERRUPTIBLE;
        s.throwTo(warmSender, warmTarget, ex("warm"));
        synchronized (RtsLock.LOCK) {
          warmTarget.state = FiberState.DONE;
        }
        s.ackThrowers(warmTarget, "dead");
        int base = s.fibersSnapshot().size();
        int n = 5_000;
        long started = System.nanoTime();
        for (int i = 0; i < n; i++) {
          Fiber f = s.newFiber(0);
          synchronized (RtsLock.LOCK) {
            f.state = FiberState.DONE;
          }
          s.ackThrowers(f, "dead");
        }
        long elapsed = System.nanoTime() - started;
        check("scale: 5000 exits under 500 ms", elapsed < 500_000_000L,
            "elapsedMs=" + elapsed / 1_000_000L);
        check("scale: registry retains DONE entries (INV-HEAP-002)",
            s.fibersSnapshot().size() == base + n,
            "size=" + s.fibersSnapshot().size() + " base=" + base);
        check("scale: index empty", s.throwToWaitIndex.isEmpty(),
            "size=" + s.throwToWaitIndex.size());
        System.out.println("scale: 5000 exits in " + elapsed / 1_000_000L + " ms");
      } finally {
        s.unbindCarrier(0);
      }
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }
}
