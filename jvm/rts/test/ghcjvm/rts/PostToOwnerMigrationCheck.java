// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.management.ThreadInfo;
import java.lang.management.ThreadMXBean;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * D-015 publication-routing regression check (WriterC, bounded, source-only).
 *
 * <p>A {@link Scheduler#postToOwner} that loses the {@link Scheduler#migrate}
 * race must still publish exactly once to the current owner. The single-wake
 * case below pins the losing interleaving: the poster blocks on
 * {@link RtsLock#LOCK} inside {@code postToOwner} (observed, never slept
 * past), the controller migrates the parked fiber reentrantly, and only then
 * is the poster released.
 *
 * <p><b>Execution status: RUN.</b> Reproduced RED locally (Temurin 25:
 * {@code singleWakeMigration} failed at {@code woken fiber completes} with
 * {@code state=BLOCKED}). The valueless scheduler wake correctly leaves the
 * staged take retry pending, so the take re-parks on the still-empty cell
 * instead of completing. The tail now fills the cell through the production
 * {@code MVar.put} path before stepping, and the check passes.
 */
public final class PostToOwnerMigrationCheck {
  private PostToOwnerMigrationCheck() {}

  private static final long WAIT_MILLIS = 2_000;
  private static final int GATE_DEPTH = 16;
  private static final int MAX_STEPS = 8;
  private static final ThreadMXBean THREADS = ManagementFactory.getThreadMXBean();

  private static void check(String name, boolean condition, String detail) {
    if (!condition) {
      throw new AssertionError(name + ": " + detail);
    }
  }

  /**
   * (a) Prewarm the monitoring path ({@link ThreadMXBean#getThreadInfo} with
   * depth on this thread) and the post path (one sacrificial
   * {@code postToOwner} on a throwaway scheduler, discarded with it) so the
   * bounded gate below measures the interleaving, not class-load/JIT latency.
   */
  private static void prewarmMonitorAndPost() {
    THREADS.getThreadInfo(Thread.currentThread().threadId(), GATE_DEPTH);
    Scheduler warm = new Scheduler(1);
    Fiber f = warm.newFiber(0);
    warm.postToOwner(f, new MessageWakeup(f, new Object()));
  }

  /** True only for a {@code Scheduler.postToOwner} frame on the stack. */
  private static boolean hasPostToOwnerFrame(ThreadInfo info) {
    for (StackTraceElement frame : info.getStackTrace()) {
      if (frame.getClassName().equals(Scheduler.class.getName())
          && frame.getMethodName().equals("postToOwner")) {
        return true;
      }
    }
    return false;
  }

  /**
   * (a) True only while the poster is BLOCKED on the exact
   * {@link RtsLock#LOCK} identity owned by this thread AND inside
   * {@code Scheduler.postToOwner}. Early completion returns false (the caller
   * fails it); BLOCKED at any other monitor/site fails loudly; the bounded
   * deadline throws. No sleeps, no private JVM API.
   */
  private static boolean awaitPostGateOrCompletion(Thread poster, CountDownLatch completed) {
    long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(WAIT_MILLIS);
    for (;;) {
      ThreadInfo info = THREADS.getThreadInfo(poster.threadId(), GATE_DEPTH);
      if (info != null && info.getThreadState() == Thread.State.BLOCKED) {
        boolean owned = info.getLockOwnerId() == Thread.currentThread().threadId();
        boolean locked = info.getLockInfo() != null
            && info.getLockInfo().getIdentityHashCode() == System.identityHashCode(RtsLock.LOCK);
        if (owned && locked && hasPostToOwnerFrame(info)) {
          return true;
        }
        throw new AssertionError("post gate: poster BLOCKED at wrong monitor/site"
            + " lock=" + info.getLockInfo()
            + " owner=" + info.getLockOwnerId());
      }
      if (completed.getCount() == 0) {
        return false;
      }
      if (System.nanoTime() >= deadline) {
        throw new AssertionError("post gate: poster neither reached RtsLock.LOCK nor completed");
      }
      Thread.yield();
    }
  }

  /** Join only after releasing the gate, preserving poster -> gate lock order. */
  private static void joinBounded(Thread poster) throws InterruptedException {
    poster.join(WAIT_MILLIS);
    if (poster.isAlive()) {
      poster.interrupt();
      throw new AssertionError(poster.getName() + " exceeded bounded join");
    }
  }

  private static int runqOccurrences(Scheduler s, int cap, Fiber f) {
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (Fiber g : s.caps.get(cap).runq) {
        if (g == f) {
          n++;
        }
      }
      return n;
    }
  }

  private static void unbindQuietly(Scheduler s, int cap) {
    try {
      s.unbindCarrier(cap);
    } catch (RuntimeException ignored) {
      // Already unbound; bindings stay clean either way.
    }
  }

  /**
   * (b)(c)(d) Single-wake migration race. One fiber parked on cap0 via an
   * empty {@link MVar#take}; M1 built before the poster starts; the poster
   * calls ONLY {@code postToOwner} while the controller holds the lock,
   * observes the gate, and migrates idle to cap1 reentrantly.
   */
  private static void singleWakeMigration() throws InterruptedException {
    prewarmMonitorAndPost();
    Scheduler s = new Scheduler(2);

    // (b) One fiber on cap0, parked via an empty MVar.take.
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    MVar m = new MVar(s.trace);
    check("park returns BLOCK", m.take(f) == Abi.BLOCK, "rc");
    Object token = f.waitToken;
    check("park retains exact wait token", token != null, "token=" + token);
    check("park BLOCKED", f.state == FiberState.BLOCKED, "state=" + f.state);
    check("park linked to MVar", f.blockedOn == m, "blockedOn=" + f.blockedOn);
    check("park off cap0 runq", runqOccurrences(s, 0, f) == 0, "still queued");
    check("park off cap1 runq", runqOccurrences(s, 1, f) == 0, "on dest early");

    // (c) M1 constructed BEFORE the poster starts.
    Message m1 = new MessageWakeup(f, token);
    CountDownLatch started = new CountDownLatch(1);
    CountDownLatch completed = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread poster = new Thread(() -> {
      started.countDown();
      try {
        s.postToOwner(f, m1);
      } catch (Throwable thrown) {
        failure.set(thrown);
      } finally {
        completed.countDown();
      }
    }, "post-owner-m1");
    poster.setDaemon(true);
    // The bounded join must run even when the gate below times out, asserts,
    // or is interrupted — and always AFTER RtsLock is released, never under
    // it. The gate failure stays primary when cleanup also fails (suppressed).
    Throwable gateFailure = null;
    synchronized (RtsLock.LOCK) {
      try {
        poster.start();
        check("poster started", started.await(WAIT_MILLIS, TimeUnit.MILLISECONDS), "latch");
        check("poster gated on RtsLock in postToOwner",
            awaitPostGateOrCompletion(poster, completed), "completed before the gate");
        s.migrate(f, 1);
        check("migrate owner 1", f.capId == 1, "capId=" + f.capId);
        check("migrate rebinds destination harness",
            f.asyncHarness == s.caps.get(1).async, "harness=" + f.asyncHarness);
        check("migrate keeps BLOCKED", f.state == FiberState.BLOCKED, "state=" + f.state);
        check("migrate keeps wait token", f.waitToken == token, "token=" + f.waitToken);
        check("migrate keeps blocker", f.blockedOn == m, "blockedOn=" + f.blockedOn);
      } catch (RuntimeException | Error | InterruptedException gateThrown) {
        gateFailure = gateThrown;
      }
    }
    try {
      joinBounded(poster);
    } catch (RuntimeException | Error | InterruptedException cleanupThrown) {
      if (gateFailure != null) {
        gateFailure.addSuppressed(cleanupThrown);
      } else {
        gateFailure = cleanupThrown;
      }
    }
    if (gateFailure instanceof InterruptedException interrupted) {
      throw interrupted;
    }
    if (gateFailure instanceof RuntimeException gateRuntime) {
      throw gateRuntime;
    }
    if (gateFailure instanceof Error gateError) {
      throw gateError;
    }
    check("poster clean", failure.get() == null, String.valueOf(failure.get()));

    // (d) Route to the current owner: old inbox empty, destination holds M1 once.
    //
    // (e) Stranded-wake note: postToOwner snapshots fiber.capId BEFORE
    // acquiring RtsLock.LOCK, so a poster that loses the migrate race above
    // appends to the former-owner inbox; the wake then STRANDS there until
    // that capability drains (drain re-routes by current capId via the
    // forward rule). Stranded, never irretrievably lost: the message stays a
    // well-formed inbox entry and is forwarded, not dropped, once serviced.
    synchronized (RtsLock.LOCK) {
      check("old inbox empty",
          s.caps.get(0).inbox.isEmpty(), "size=" + s.caps.get(0).inbox.size());
      check("destination inbox exactly M1 once",
          s.caps.get(1).inbox.size() == 1 && s.caps.get(1).inbox.getFirst() == m1,
          "inbox=" + s.caps.get(1).inbox);
    }

    // Bind/drain ONLY cap1; the old source is never serviced here.
    s.bindCarrier(1);
    try {
      s.caps.get(1).drainInbox();
    } finally {
      s.unbindCarrier(1);
    }
    check("wake READY", f.state == FiberState.READY, "state=" + f.state);
    check("wake clears wait token", f.waitToken == null, "token=" + f.waitToken);
    check("wake clears blocker", f.blockedOn == null, "blockedOn=" + f.blockedOn);
    check("wake unlinks MVar", m.waiters() == 0, "waiters=" + m.waiters());
    check("destination runq single entry",
        runqOccurrences(s, 1, f) == 1, "occurrences=" + runqOccurrences(s, 1, f));

    // A second drain must not duplicate the wake.
    s.bindCarrier(1);
    try {
      s.caps.get(1).drainInbox();
    } finally {
      s.unbindCarrier(1);
    }
    check("second drain no duplicate",
        f.state == FiberState.READY && runqOccurrences(s, 1, f) == 1,
        "state=" + f.state + " occurrences=" + runqOccurrences(s, 1, f));

    // The valueless scheduler wake readied the fiber without fabricating an
    // MVar value, so the staged take retry is still pending (r[1] holds the
    // cell) and stepping now would correctly re-park on the empty cell.
    // Complete the take through the production path instead: a standalone
    // producer (never enqueued, so the runq census below stays exact) fills
    // the cell, and the migrated fiber's staged retry claims the exact
    // value on cap1 and runs to DONE.
    Object cellValue = new Object();
    Fiber producer = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    producer.pushInfo(Stop.frame(0, 1));
    producer.r[1] = cellValue;
    check("producer fills cell", m.put(producer) == Abi.CONTINUE,
        "put refused");
    // Step cap1 to completion with no further dispatch and no fault.
    int rounds = 0;
    while (f.state != FiberState.DONE && rounds < MAX_STEPS) {
      s.stepCapability(1);
      rounds++;
    }
    check("take claimed exact value", f.r[0] == cellValue, "r0=" + f.r[0]);
    unbindQuietly(s, 1);
    check("woken fiber completes", f.state == FiberState.DONE, "state=" + f.state);
    check("completion without fault",
        s.exitStatus() != Abi.EXIT_FAULT, "exit=" + s.exitStatus());
    check("no further dispatch", !s.stepCapability(1), "dispatched after DONE");
    unbindQuietly(s, 1);
    System.out.println("ok post-to-owner single-wake migration");
  }

  /**
   * (f) Independent ordering case: a queued splice/order positive, NOT a
   * forced two-message publication-race proof. The M1 poster is joined BEFORE
   * migrate, so M1 is definitely published pre-migration and no race is
   * forced here; M2 posts after. The destination must hold exactly [M1, M2]
   * by identity with the old inbox empty and two messages total across
   * inboxes. Kept separate from the single-wake case so M2 can never conceal
   * a lost M1 there (and vice versa).
   */
  private static void orderingAfterJoin() throws InterruptedException {
    Scheduler s = new Scheduler(2);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    MVar m = new MVar(s.trace);
    check("order park BLOCKED", m.take(f) == Abi.BLOCK, "rc");
    Object token = f.waitToken;
    check("order park keeps token", token != null, "token=null");
    Message m1 = new MessageWakeup(f, token);
    Message m2 = new MessageWakeup(f, token);
    CountDownLatch completed = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread poster = new Thread(() -> {
      try {
        s.postToOwner(f, m1);
      } catch (Throwable thrown) {
        failure.set(thrown);
      } finally {
        completed.countDown();
      }
    }, "post-owner-order-m1");
    poster.setDaemon(true);
    poster.start();
    joinBounded(poster);
    check("order poster clean", failure.get() == null, String.valueOf(failure.get()));
    s.migrate(f, 1);
    s.postToOwner(f, m2);
    synchronized (RtsLock.LOCK) {
      int total = s.caps.get(0).inbox.size() + s.caps.get(1).inbox.size();
      Object[] dest = s.caps.get(1).inbox.toArray();
      check("order old inbox empty",
          s.caps.get(0).inbox.isEmpty(), "size=" + s.caps.get(0).inbox.size());
      check("order total 2 across inboxes", total == 2, "total=" + total);
      check("order destination identity [M1,M2]",
          dest.length == 2 && dest[0] == m1 && dest[1] == m2,
          "dest=" + s.caps.get(1).inbox);
    }
    s.bindCarrier(1);
    try {
      s.caps.get(1).drainInbox();
    } finally {
      s.unbindCarrier(1);
    }
    check("order single wake READY",
        f.state == FiberState.READY && runqOccurrences(s, 1, f) == 1,
        "state=" + f.state + " occurrences=" + runqOccurrences(s, 1, f));
    System.out.println("ok post-to-owner ordering after join");
  }

  /**
   * (g) Positives and boundaries, each on independent fibers/schedulers: idle
   * queued migration with harness rebinding, no-migration routing on BOTH
   * caps, invalid-cap publication refusal, and duplicate/stale-token wakes.
   * Compiled-Haskell migration/profile acceptance stays separate and unrun;
   * nothing here covers it.
   */
  private static void boundaryCases() {
    // Idle queued migration: a RUNNING fiber that never dispatched moves
    // queues and re-points its harness to the destination capability.
    Scheduler idle = new Scheduler(2);
    Fiber g = idle.newFiber(0);
    idle.migrate(g, 1);
    check("idle migrate owner 1", g.capId == 1, "capId=" + g.capId);
    check("idle migrate rebinds harness",
        g.asyncHarness == idle.caps.get(1).async, "harness=" + g.asyncHarness);
    check("idle migrate leaves old runq",
        runqOccurrences(idle, 0, g) == 0, "still on cap0");
    check("idle migrate joins dest runq",
        runqOccurrences(idle, 1, g) == 1, "occurrences=" + runqOccurrences(idle, 1, g));
    check("idle migrate stays RUNNING",
        g.state == FiberState.RUNNING, "state=" + g.state);

    // No-migration routing on BOTH caps: each wake lands in its own owner inbox.
    Scheduler local = new Scheduler(2);
    Fiber a = local.newFiber(0);
    a.next = ContinueResume.frame();
    MVar ma = new MVar(local.trace);
    ma.take(a);
    Fiber b = local.newFiber(1);
    b.next = ContinueResume.frame();
    MVar mb = new MVar(local.trace);
    mb.take(b);
    Message wa = new MessageWakeup(a, a.waitToken);
    Message wb = new MessageWakeup(b, b.waitToken);
    local.postToOwner(a, wa);
    local.postToOwner(b, wb);
    synchronized (RtsLock.LOCK) {
      check("cap0 routes to cap0 inbox",
          local.caps.get(0).inbox.size() == 1 && local.caps.get(0).inbox.getFirst() == wa,
          "inbox=" + local.caps.get(0).inbox);
      check("cap1 routes to cap1 inbox",
          local.caps.get(1).inbox.size() == 1 && local.caps.get(1).inbox.getFirst() == wb,
          "inbox=" + local.caps.get(1).inbox);
    }
    local.bindCarrier(0);
    try {
      local.caps.get(0).drainInbox();
    } finally {
      local.unbindCarrier(0);
    }
    local.bindCarrier(1);
    try {
      local.caps.get(1).drainInbox();
    } finally {
      local.unbindCarrier(1);
    }
    check("cap0 wake READY",
        a.state == FiberState.READY && runqOccurrences(local, 0, a) == 1,
        "state=" + a.state);
    check("cap1 wake READY",
        b.state == FiberState.READY && runqOccurrences(local, 1, b) == 1,
        "state=" + b.state);

    // Invalid cap: refusal with no publication anywhere.
    Scheduler bad = new Scheduler(2);
    Fiber z = bad.newFiber(0);
    Message mz = new MessageWakeup(z, new Object());
    z.capId = bad.caps.size() + 90;
    boolean refused = false;
    try {
      bad.postToOwner(z, mz);
    } catch (IllegalArgumentException expected) {
      refused = true;
    }
    check("invalid cap refused", refused, "posted without refusal");
    synchronized (RtsLock.LOCK) {
      check("invalid cap no publication",
          bad.caps.get(0).inbox.isEmpty() && bad.caps.get(1).inbox.isEmpty(),
          "cap0=" + bad.caps.get(0).inbox + " cap1=" + bad.caps.get(1).inbox);
    }

    // Stale token while BLOCKED is refused without unlinking; a duplicate of
    // the live wake afterwards is a no-op without a second enqueue.
    Scheduler stale = new Scheduler(2);
    Fiber v = stale.newFiber(0);
    v.next = ContinueResume.frame();
    MVar mv = new MVar(stale.trace);
    mv.take(v);
    Object live = v.waitToken;
    int refusedBefore = stale.staleWakeRefused;
    stale.postToOwner(v, new MessageWakeup(v, new Object()));
    stale.bindCarrier(0);
    try {
      stale.caps.get(0).drainInbox();
    } finally {
      stale.unbindCarrier(0);
    }
    check("stale token refused", stale.staleWakeRefused == refusedBefore + 1,
        "refused=" + stale.staleWakeRefused);
    check("stale keeps BLOCKED", v.state == FiberState.BLOCKED, "state=" + v.state);
    check("stale keeps live token", v.waitToken == live, "token=" + v.waitToken);
    check("stale keeps link", v.blockedOn == mv, "blockedOn=" + v.blockedOn);
    Message liveWake = new MessageWakeup(v, live);
    stale.postToOwner(v, liveWake);
    stale.bindCarrier(0);
    try {
      stale.caps.get(0).drainInbox();
    } finally {
      stale.unbindCarrier(0);
    }
    check("live wake READY",
        v.state == FiberState.READY && runqOccurrences(stale, 0, v) == 1,
        "state=" + v.state);
    stale.postToOwner(v, liveWake);
    stale.bindCarrier(0);
    try {
      stale.caps.get(0).drainInbox();
    } finally {
      stale.unbindCarrier(0);
    }
    check("duplicate wake no second enqueue",
        v.state == FiberState.READY && runqOccurrences(stale, 0, v) == 1,
        "state=" + v.state + " occurrences=" + runqOccurrences(stale, 0, v));
    check("duplicate wake unlinks once", mv.waiters() == 0, "waiters=" + mv.waiters());
    System.out.println("ok post-to-owner boundaries");
  }

  public static void main(String[] args) throws Exception {
    singleWakeMigration();
    orderingAfterJoin();
    boundaryCases();
    System.out.println("ok post-to-owner-migration-check");
  }
}
