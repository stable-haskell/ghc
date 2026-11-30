// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Slot-5 ordered try-lock commit (Note [Slot-5 Ordered Try-Lock Commit] in
 * {@link StmTxn}) behavioral lock-in for the multi-carrier locked 2-TVar STM
 * commit path.
 *
 * <p>Semantics are intentionally identical to the blocking commit: every leg
 * below passes both with and without the try-lock/spin acquisition (it is a
 * characterization suite, not a bug reproducer). The discriminating
 * regression — the ordered try-lock acquisition with bounded spinning,
 * stale-observation early abort, blocking fallback, and plain-load validation
 * exists on the 2-TVar path — is asserted structurally by
 * {@code tests/bench/test_stm_contended_bank_sub2x_triad.py}. This class pins
 * the behavior the optimization must preserve: conservation on the 2-TVar
 * transfer shape, progress when a commit lock is briefly held elsewhere,
 * stale abort with zero partial publish, retry/ABA wake delivery, nested
 * {@code orElse} parks, orphan-waiter and async-cancel cleanup with zero
 * waiter residue, and multi-threaded ring conservation under real
 * commit-lock contention (both lock directions, so the {@code lockOrderId}
 * ordering never deadlocks).
 *
 * <p>All transactions here are parentless with {@code singleCapMounted == false}
 * (fresh {@code new StmTxn(...)} roots), so every commit exercises the
 * converted multi-carrier locked path ({@code finishInline2}).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.Slot5StmContendedBankSub2xCheck}.
 */
public final class Slot5StmContendedBankSub2xCheck {
  private Slot5StmContendedBankSub2xCheck() {}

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

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    return f;
  }

  // ------------------------------------------------------------ + positive

  /** 2-TVar bank transfers conserve funds (the transfer shape). */
  private static void twoTVarConservation() {
    TVar from = new TVar(1000L, StmTxn.NO_TRACE);
    TVar to = new TVar(0L, StmTxn.NO_TRACE);
    boolean allCommitted = true;
    for (int i = 0; i < 500; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      long va = (Long) txn.read(from);
      long vb = (Long) txn.read(to);
      txn.write(from, va - 1);
      txn.write(to, vb + 1);
      if (txn.finish(null, false) != StmTxn.Outcome.COMMITTED) {
        allCommitted = false;
        break;
      }
    }
    check("slot5: 2tvar 500 transfers commit", allCommitted, "uncontended commit failed");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long fa = (Long) q.read(from);
    long ta = (Long) q.read(to);
    check("slot5: 2tvar conservation",
        q.finish(null, false) == StmTxn.Outcome.COMMITTED && fa == 500L && ta == 500L,
        "from=" + fa + " to=" + ta);
  }

  /** Traced 2-TVar commits still emit stm-write/stm-commit. */
  private static void tracedCommitNotes() {
    List<String> trace = new ArrayList<>();
    TVar x0 = new TVar(5L, trace);
    TVar x1 = new TVar(6L, trace);
    StmTxn t = new StmTxn(trace);
    t.read(x0);
    t.read(x1);
    t.write(x0, 7L);
    t.write(x1, 8L);
    boolean committed = t.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("slot5: traced 2tvar commits", committed, "traced commit failed");
    check("slot5: traced commit notes",
        trace.contains("stm-commit") && trace.contains("stm-write"), trace.toString());
  }

  /**
   * A commit whose second lock is briefly held elsewhere still commits once
   * the holder releases (blocking fallback progress — never a lost commit).
   */
  private static void heldLockCommitCompletes() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    // Creation order fixes lockOrderId order: a is first, b is second.
    CountDownLatch held = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Thread holder = new Thread(() -> {
      b.commitLock.lock();
      try {
        held.countDown();
        try {
          if (!release.await(10, TimeUnit.SECONDS)) {
            return;
          }
          Thread.sleep(200);
        } catch (InterruptedException problem) {
          Thread.currentThread().interrupt();
        }
      } finally {
        b.commitLock.unlock();
      }
    });
    holder.setDaemon(true);
    holder.start();
    if (!held.await(10, TimeUnit.SECONDS)) {
      check("slot5: held-lock commit completes", false, "holder never took the lock");
      return;
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.read(a);
    txn.read(b);
    txn.write(a, 10L);
    txn.write(b, 20L);
    release.countDown();
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    holder.join(10_000);
    check("slot5: held-lock commit completes", committed && !holder.isAlive(),
        "committed=" + committed);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("slot5: held-lock commit visible",
        Long.valueOf(10L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /** A parked retry is woken by a 2-TVar commit draining its watch. */
  private static void watcherWakeDelivered() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("slot5: retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 1L);
    check("slot5: waking commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "waker failed");
    check("slot5: canonical edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.clearWatchesOnWake(waiter);
    StmTxn.cancelWatches(waiter);
    StmTxn reread = new StmTxn(StmTxn.NO_TRACE);
    Object v = reread.read(a);
    check("slot5: woken value visible",
        Long.valueOf(1L).equals(v)
            && reread.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /**
   * ABA on the watched value still wakes exactly once: the wake is
   * version-driven, and the second commit drains no orphaned watcher.
   */
  private static void abaStillWakes() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("slot5: aba retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    StmTxn w1 = new StmTxn(StmTxn.NO_TRACE);
    w1.read(a);
    w1.write(a, 1L);
    check("slot5: aba first commit commits",
        w1.finish(fiber(), false) == StmTxn.Outcome.COMMITTED, "first wake-write failed");
    check("slot5: aba still wakes",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn w2 = new StmTxn(StmTxn.NO_TRACE);
    w2.read(a);
    w2.write(a, 0L);
    check("slot5: aba second commit commits",
        w2.finish(fiber(), false) == StmTxn.Outcome.COMMITTED, "aba writeback failed");
    check("slot5: aba drains no orphan watcher", !a.hasWatchers(), "watcher residue");
    StmTxn.cancelWatches(waiter);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("slot5: aba value visible",
        Long.valueOf(0L).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** orElse with a retrying left branch commits the live right branch. */
  private static void orElsePicksLiveBranch() {
    List<String> trace = new ArrayList<>();
    TVar gate = new TVar(0, trace);
    TVar published = new TVar(0, trace);
    Fiber f = fiber();
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            trace,
            txn -> {
              int value = (Integer) txn.read(gate);
              if (value <= 0) {
                Stm.retry();
              }
              txn.write(published, 1);
            },
            txn -> {
              txn.read(gate);
              txn.write(published, 2);
            });
    check("slot5: orelse picks live branch", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    StmTxn q = new StmTxn(trace);
    Object v = q.read(published);
    check("slot5: orelse published value",
        Integer.valueOf(2).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Opposite insertion orders share one lock direction: no ABBA deadlock. */
  private static void oppositeOrderNeverDeadlocks() throws Exception {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    int iters = 500;
    AtomicLong done = new AtomicLong();
    Thread t1 =
        new Thread(
            () -> {
              Fiber f = fiber();
              for (int k = 0; k < iters; k++) {
                StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                long va = (Long) txn.read(a);
                long vb = (Long) txn.read(b);
                txn.write(a, va + 1);
                txn.write(b, vb - 1);
                if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                  done.incrementAndGet();
                }
              }
            });
    Thread t2 =
        new Thread(
            () -> {
              Fiber f = fiber();
              for (int k = 0; k < iters; k++) {
                StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                long vb = (Long) txn.read(b);
                long va = (Long) txn.read(a);
                txn.write(b, vb + 1);
                txn.write(a, va - 1);
                if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                  done.incrementAndGet();
                }
              }
            });
    t1.setDaemon(true);
    t2.setDaemon(true);
    t1.start();
    t2.start();
    t1.join(60_000);
    t2.join(60_000);
    check("slot5: opposite-order pairs join", !t1.isAlive() && !t2.isAlive(), "pair stuck");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long va = (Long) q.read(a);
    long vb = (Long) q.read(b);
    check("slot5: opposite-order pairs conserve",
        q.finish(null, false) == StmTxn.Outcome.COMMITTED && va + vb == 0L,
        "a=" + va + " b=" + vb + " done=" + done.get());
  }

  /** Multi-threaded ring conservation under real commit-lock contention. */
  private static void concurrentRingConservation() throws Exception {
    int workers = 8;
    int transfers = 2000;
    TVar[] acc = new TVar[workers];
    for (int i = 0; i < workers; i++) {
      acc[i] = new TVar(2L * transfers, StmTxn.NO_TRACE);
    }
    AtomicLong aborts = new AtomicLong();
    Thread[] threads = new Thread[workers];
    for (int w = 0; w < workers; w++) {
      final TVar from = acc[w];
      final TVar to = acc[(w + 1) % workers];
      threads[w] =
          new Thread(
              () -> {
                Fiber f = fiber();
                for (int k = 0; k < transfers; ) {
                  StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                  long va = (Long) txn.read(from);
                  long vb = (Long) txn.read(to);
                  txn.write(from, va - 1);
                  txn.write(to, vb + 1);
                  if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                    k++;
                  } else {
                    aborts.incrementAndGet();
                  }
                }
              });
      threads[w].setDaemon(true);
    }
    for (Thread t : threads) {
      t.start();
    }
    for (Thread t : threads) {
      t.join(120_000);
    }
    boolean alive = false;
    for (Thread t : threads) {
      alive |= t.isAlive();
    }
    check("slot5: 8-thread ring joins", !alive, "worker stuck");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long total = 0;
    boolean negative = false;
    for (TVar tv : acc) {
      long v = (Long) q.read(tv);
      total += v;
      negative |= v < 0;
    }
    boolean conserved =
        q.finish(null, false) == StmTxn.Outcome.COMMITTED
            && total == (long) workers * 2L * transfers
            && !negative;
    check("slot5: 8-thread ring conserves", conserved,
        "total=" + total + " aborts=" + aborts.get());
  }

  // ------------------------------------------------------------ - negative

  /** A stale 2-TVar commit aborts at validation and publishes nothing. */
  private static void staleAbortsWithoutPartialPublish() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    try {
      if (!a.applyWriteLocked(a.version(), 10L, deferred)) {
        throw new AssertionError("external bump A failed");
      }
    } finally {
      a.commitLock.unlock();
    }
    b.commitLock.lock();
    try {
      if (!b.applyWriteLocked(b.version(), 20L, deferred)) {
        throw new AssertionError("external bump B failed");
      }
    } finally {
      b.commitLock.unlock();
    }
    check("slot5: stale 2tvar aborts",
        stale.finish(null, false) == StmTxn.Outcome.ABORTED, "stale commit survived");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("slot5: no partial publish",
        Long.valueOf(10L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /**
   * A stale commit whose first lock is held elsewhere still aborts (early,
   * without publishing) instead of hanging on the held lock.
   */
  private static void staleUnderHeldLockAborts() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    List<TVar.Watch> deferred = new ArrayList<>();
    b.commitLock.lock();
    try {
      if (!b.applyWriteLocked(b.version(), 20L, deferred)) {
        throw new AssertionError("external bump B failed");
      }
    } finally {
      b.commitLock.unlock();
    }
    CountDownLatch held = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Thread holder =
        new Thread(
            () -> {
              a.commitLock.lock();
              try {
                held.countDown();
                try {
                  release.await(10, TimeUnit.SECONDS);
                } catch (InterruptedException problem) {
                  Thread.currentThread().interrupt();
                }
              } finally {
                a.commitLock.unlock();
              }
            });
    holder.setDaemon(true);
    holder.start();
    if (!held.await(10, TimeUnit.SECONDS)) {
      check("slot5: stale under held lock aborts", false, "holder never took the lock");
      return;
    }
    StmTxn.Outcome out = stale.finish(null, false);
    release.countDown();
    holder.join(10_000);
    check("slot5: stale under held lock aborts",
        out == StmTxn.Outcome.ABORTED && !holder.isAlive(), "out=" + out);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("slot5: stale under held lock published nothing",
        Long.valueOf(1L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /** Empty-read-set retry aborts instead of parking forever (M9). */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("slot5: empty retry aborts",
        txn.finish(fiber(), true) == StmTxn.Outcome.ABORTED, "empty retry parked");
  }

  /**
   * Orphan-waiter cleanup: cancelling a parked 2-TVar retry (the async
   * throwTo abort entry {@link Stm#cancel}) releases the fiber and leaves
   * zero watcher residue, so the next park starts clean.
   */
  private static void orphanWaiterCleanup() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    park.read(b);
    check("slot5: 2tvar retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    Stm.cancel(waiter);
    check("slot5: throwTo abort releases park",
        waiter.state == FiberState.READY && waiter.blockedOn == null
            && waiter.waitToken == null,
        "state=" + waiter.state);
    check("slot5: throwTo abort drained watchers",
        !a.hasWatchers() && !b.hasWatchers(), "watcher residue");
    Fiber waiter2 = fiber();
    StmTxn park2 = new StmTxn(StmTxn.NO_TRACE);
    park2.read(a);
    park2.read(b);
    check("slot5: re-park after throwTo abort",
        park2.finish(waiter2, true) == StmTxn.Outcome.RETRY
            && waiter2.state == FiberState.BLOCKED,
        "state=" + waiter2.state);
    StmTxn.cancelWatches(waiter2);
  }

  /** Nested orElse that retries both branches parks, then cancels clean. */
  private static void nestedOrElseParkCleanup() {
    List<String> trace = new ArrayList<>();
    TVar gate = new TVar(0, trace);
    TVar alternative = new TVar(0, trace);
    Fiber waiter = fiber();
    StmTxn.Outcome out =
        Stm.orElse(
            waiter,
            trace,
            txn -> {
              int value = (Integer) txn.read(gate);
              if (value <= 0) {
                Stm.retry();
              }
            },
            txn -> {
              int value = (Integer) txn.read(alternative);
              if (value <= 0) {
                Stm.retry();
              }
            });
    check("slot5: nested orelse parks", out == StmTxn.Outcome.RETRY
        && waiter.state == FiberState.BLOCKED, "out=" + out);
    Stm.cancel(waiter);
    check("slot5: nested orelse cancels clean",
        waiter.state == FiberState.READY && waiter.blockedOn == null
            && waiter.waitToken == null
            && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty())
            && !gate.hasWatchers() && !alternative.hasWatchers(),
        "state=" + waiter.state);
  }

  public static void main(String[] args) throws Exception {
    twoTVarConservation();
    tracedCommitNotes();
    heldLockCommitCompletes();
    watcherWakeDelivered();
    abaStillWakes();
    orElsePicksLiveBranch();
    oppositeOrderNeverDeadlocks();
    concurrentRingConservation();
    staleAbortsWithoutPartialPublish();
    staleUnderHeldLockAborts();
    emptyRetryAborts();
    orphanWaiterCleanup();
    nestedOrElseParkCleanup();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("slot5-stm-contended-bank-cases " + passed);
  }
}
