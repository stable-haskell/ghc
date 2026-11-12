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
        s.throwToWaitIndex.link(target, legacy);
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
    } finally {
      s.unbindCarrier(0);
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
    try {
      Scheduler s = new Scheduler(1);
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
        String want = "throwto-release " + target.id + " dead";
        boolean found;
        synchronized (RtsLock.LOCK) {
          found = s.trace.contains(want);
        }
        check("trace: release line present", found, "trace=" + s.trace);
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
    } finally {
      try {
        s.unbindCarrier(0);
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
