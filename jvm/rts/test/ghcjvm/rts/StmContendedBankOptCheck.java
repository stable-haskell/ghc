// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Contended-bank STM optimization lock-in (Note [Single-Held Pre-Check Before
 * the Second Try-Lock] in {@link StmTxn}).
 *
 * <p>Covers the {@code stm-contended-bank} transfer shape at RTS level (2-TVar
 * read/write/commit with conservation across multi-threaded contended
 * rings), the retry / {@code orElse} / {@code catchSTM} coordination the
 * benchmark's barrier round exercises, rollback on conflict or exception, and
 * negative/adversarial refusal legs (stale commits abort with zero partial
 * publish, locks released, waiter residue zero).
 *
 * <p>Semantics are identical with and without the single-held pre-check: the
 * pre-check is a heuristic-only plain-load probe (versions increase
 * monotonically, so staleness implies the authoritative validation would fail
 * too; freshness proves nothing and the authoritative acquire-load check
 * under both held locks still runs). Every leg below passes on either tree;
 * the discriminating regression — the pre-check code and its Note exist and
 * are absent pre-change — is asserted structurally by
 * {@code tests/bench/test_perf_stm_contended_opt_triad.py}. All transactions
 * here are parentless roots over {@code NO_TRACE}, so every 2-TVar commit
 * exercises the multi-carrier locked pair path ({@code finishInline2}).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.StmContendedBankOptCheck}.
 */
public final class StmContendedBankOptCheck {
  private StmContendedBankOptCheck() {}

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

  /** One 2-TVar transfer commits with exact balance movement. */
  private static void singleTransferCommits() {
    TVar from = new TVar(4000L, StmTxn.NO_TRACE);
    TVar to = new TVar(4000L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long va = (Long) txn.read(from);
    long vb = (Long) txn.read(to);
    txn.write(from, va - 1);
    txn.write(to, vb + 1);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object ra = q.read(from);
    Object rb = q.read(to);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("opt: single 2tvar transfer commits",
        committed && Long.valueOf(3999L).equals(ra) && Long.valueOf(4001L).equals(rb) && readsOk,
        "committed=" + committed + " from=" + ra + " to=" + rb);
  }

  /** Multi-threaded contended ring conserves funds (the benchmark shape). */
  private static void contendedRingConserves() throws Exception {
    int workers = 4;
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
    check("opt: 4-thread ring joins", !alive, "worker stuck");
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
    check("opt: 4-thread ring conserves",
        conserved, "total=" + total + " aborts=" + aborts.get());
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
              for (int i = 0; i < iters; ) {
                StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                long va = (Long) txn.read(a);
                long vb = (Long) txn.read(b);
                txn.write(a, va + 1);
                txn.write(b, vb - 1);
                if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                  i++;
                }
              }
              done.incrementAndGet();
            });
    Thread t2 =
        new Thread(
            () -> {
              Fiber f = fiber();
              for (int i = 0; i < iters; ) {
                StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                // Reverse insertion order: b first, then a.
                long vb = (Long) txn.read(b);
                long va = (Long) txn.read(a);
                txn.write(b, vb + 1);
                txn.write(a, va - 1);
                if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                  i++;
                }
              }
              done.incrementAndGet();
            });
    t1.setDaemon(true);
    t2.setDaemon(true);
    t1.start();
    t2.start();
    t1.join(60_000);
    t2.join(60_000);
    check("opt: opposite-order pairs join",
        !t1.isAlive() && !t2.isAlive() && done.get() == 2, "stuck or lost");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long va = (Long) q.read(a);
    long vb = (Long) q.read(b);
    boolean conserved =
        q.finish(null, false) == StmTxn.Outcome.COMMITTED && va + vb == 0;
    check("opt: opposite-order pairs conserve", conserved, "a=" + va + " b=" + vb);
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
    check("opt: orelse picks live branch", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    StmTxn q = new StmTxn(trace);
    Object v = q.read(published);
    check("opt: orelse published value",
        Integer.valueOf(2).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** A parked retry is woken by a funding commit; the value is visible. */
  private static void retryParksThenWakes() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("opt: retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 7L);
    check("opt: funding commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "waker failed");
    check("opt: waiter edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.clearWatchesOnWake(waiter);
    StmTxn.cancelWatches(waiter);
    StmTxn reread = new StmTxn(StmTxn.NO_TRACE);
    Object v = reread.read(a);
    check("opt: funded value visible",
        Long.valueOf(7L).equals(v)
            && reread.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** catchSTM child validates and merges; the parent commit publishes both. */
  private static void catchStmChildMerges() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    parent.read(a);
    parent.write(a, 10L);
    StmTxn child = parent.beginOrElse();
    long vb = (Long) child.read(b);
    child.write(b, vb + 1);
    boolean merged = parent.commitChild(child);
    check("opt: catchstm child merges", merged, "merge failed");
    boolean committed = parent.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rb = q.read(b);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("opt: catchstm merged writes visible",
        committed && Long.valueOf(10L).equals(ra) && Long.valueOf(3L).equals(rb) && readsOk,
        "a=" + ra + " b=" + rb);
  }

  /** A stale child re-runs (RETRY_CHILD) while a valid ancestor stands. */
  private static void catchStmStaleChildRetries() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn parent = new StmTxn(StmTxn.NO_TRACE);
    parent.read(b);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    // Bump a behind the child's back: only the child goes stale.
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 100L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.ChildCommit verdict = parent.commitChildEx(child);
    check("opt: catchstm stale child retries",
        bumped && verdict == StmTxn.ChildCommit.RETRY_CHILD, "verdict=" + verdict);
  }

  /** An invalid ancestor forces the outer restart (never a fresh-child loop). */
  private static void catchStmStaleAncestorRestarts() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn parent = new StmTxn(StmTxn.NO_TRACE);
    parent.read(a);
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 100L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    // The child itself is fresh (reads only b), but the ancestor went stale.
    StmTxn child = parent.beginOrElse();
    child.read(b);
    StmTxn.ChildCommit verdict = parent.commitChildEx(child);
    check("opt: catchstm stale ancestor restarts",
        bumped && verdict == StmTxn.ChildCommit.RESTART_OUTER, "verdict=" + verdict);
  }

  /**
   * Aborting a catchSTM child retains its reads in the parent and discards
   * its writes (exception rollback).
   */
  private static void catchStmAbortRollsBack() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    parent.read(a);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    child.write(a, 999L);
    StmCatchOps.abortChild(parent, child);
    boolean committed = parent.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("opt: catchstm abort rolls back",
        committed && Long.valueOf(1L).equals(v) && readsOk, "a=" + v);
  }

  /**
   * A fresh 2-TVar commit whose second lock is briefly held elsewhere still
   * commits once the holder releases (blocking-fallback progress preserved
   * by the single-held pre-check: fresh versions pass straight through it).
   */
  private static void heldSecondFreshCommitCompletes() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    CountDownLatch held = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Thread holder =
        new Thread(
            () -> {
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
      check("opt: held-second fresh commit completes", false, "holder never took the lock");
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
    check("opt: held-second fresh commit completes",
        committed && !holder.isAlive(), "committed=" + committed);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("opt: held-second commit visible",
        Long.valueOf(10L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  // ------------------------------------------------------------ - negative

  /** A stale 2-TVar commit aborts on free locks with zero partial publish. */
  private static void stalePairAbortsClean() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 10L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = stale.finish(null, false);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    // Both locks must be free afterward (released on the abort path).
    boolean locksFree = a.commitLock.tryLock();
    if (locksFree) {
      a.commitLock.unlock();
    }
    boolean secondFree = b.commitLock.tryLock();
    if (secondFree) {
      b.commitLock.unlock();
    }
    check("opt: stale pair aborts",
        bumped && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("opt: stale pair publishes nothing",
        Long.valueOf(10L).equals(va) && Long.valueOf(2L).equals(vb) && readsOk,
        "a=" + va + " b=" + vb);
    check("opt: stale pair releases both locks", locksFree && secondFree, "lock retained");
  }

  /**
   * A doomed 2-TVar commit whose second lock is held elsewhere aborts
   * without ever blocking on (or acquiring) the second lock: the
   * single-held pre-check fires while only the first lock is held.
   */
  private static void stalePairSecondHeldAborts() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(b);
    bump.write(b, 20L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    b.commitLock.lock();
    StmTxn.Outcome out;
    try {
      // Same-thread: if the commit blocked on b, this test would deadlock,
      // so a return at all proves the non-blocking abort.
      out = stale.finish(null, false);
    } finally {
      b.commitLock.unlock();
    }
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    boolean firstFree = a.commitLock.tryLock();
    if (firstFree) {
      a.commitLock.unlock();
    }
    check("opt: stale pair with held second aborts",
        bumped && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("opt: held-second abort publishes nothing",
        Long.valueOf(1L).equals(va) && Long.valueOf(20L).equals(vb) && readsOk,
        "a=" + va + " b=" + vb);
    check("opt: held-second abort releases first", firstFree, "first retained");
  }

  /**
   * A doomed commit whose first lock is held elsewhere aborts (spin-path
   * stale probe) without acquiring the second lock and without publishing.
   */
  private static void stalePairFirstHeldAborts() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 10L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    a.commitLock.lock();
    StmTxn.Outcome out;
    try {
      out = stale.finish(null, false);
    } finally {
      a.commitLock.unlock();
    }
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    boolean secondFree = b.commitLock.tryLock();
    if (secondFree) {
      b.commitLock.unlock();
    }
    check("opt: stale pair with held first aborts",
        bumped && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("opt: held-first abort publishes nothing",
        Long.valueOf(10L).equals(va) && Long.valueOf(2L).equals(vb) && readsOk,
        "a=" + va + " b=" + vb);
    check("opt: held-first abort never takes second", secondFree, "second retained");
  }

  /** Empty-read-set retry aborts (M9) instead of parking forever. */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("opt: empty retry aborts",
        txn.finish(fiber(), true) == StmTxn.Outcome.ABORTED, "empty retry parked");
  }

  /**
   * Cancelling a dual-branch orElse park leaves zero watcher residue on
   * every TVar involved.
   */
  private static void orElseParkCancelsClean() {
    List<String> trace = new ArrayList<>();
    TVar gateC = new TVar(0, trace);
    TVar gateD = new TVar(0, trace);
    Fiber waiter = fiber();
    StmTxn.Outcome parked =
        Stm.orElse(
            waiter,
            trace,
            txn -> {
              int v = (Integer) txn.read(gateC);
              if (v < 1) {
                Stm.retry();
              }
            },
            txn -> {
              int v = (Integer) txn.read(gateD);
              if (v < 1) {
                Stm.retry();
              }
            });
    boolean wasParked =
        parked == StmTxn.Outcome.RETRY && waiter.state == FiberState.BLOCKED;
    StmTxn.cancelWatches(waiter);
    check("opt: orelse dual retry parks", wasParked, "out=" + parked);
    check("opt: orelse park cancels clean",
        !gateC.hasWatchers() && !gateD.hasWatchers(), "watcher residue");
  }

  /**
   * Inconsistent nested observations condemn the nest: the outer commit
   * fails and nothing is published.
   */
  private static void conflictingChildrenCondemn() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn parent = new StmTxn(StmTxn.NO_TRACE);
    parent.read(a);
    StmTxn left = parent.beginOrElse();
    left.read(a);
    left.write(a, 111L);
    // Bump a behind both logs, then merge a consistent-with-new child: the
    // parent snapshot (v1) disagrees with the child (v2) and condemns.
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 50L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn right = parent.beginOrElse();
    right.read(a);
    parent.mergeChild(right);
    parent.mergeChild(left);
    StmTxn.Outcome out = parent.finish(null, false);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("opt: conflicting children condemn",
        bumped
            && (out == StmTxn.Outcome.ABORTED || out == StmTxn.Outcome.CONFLICT),
        "out=" + out);
    check("opt: condemned nest publishes nothing",
        Long.valueOf(50L).equals(v) && readsOk, "a=" + v);
  }

  /**
   * TVar versions increase by exactly one per commit: the monotonicity the
   * single-held pre-check (and every other staleness probe) relies on.
   */
  private static void versionsIncreaseMonotonically() {
    TVar a = new TVar(5L, StmTxn.NO_TRACE);
    long v0 = a.version();
    StmTxn t1 = new StmTxn(StmTxn.NO_TRACE);
    t1.read(a);
    t1.write(a, 6L);
    boolean c1 = t1.finish(null, false) == StmTxn.Outcome.COMMITTED;
    long v1 = a.version();
    StmTxn t2 = new StmTxn(StmTxn.NO_TRACE);
    t2.read(a);
    t2.write(a, 7L);
    boolean c2 = t2.finish(null, false) == StmTxn.Outcome.COMMITTED;
    long v2 = a.version();
    check("opt: versions increase monotonically",
        c1 && c2 && v1 == v0 + 1 && v2 == v1 + 1,
        "v0=" + v0 + " v1=" + v1 + " v2=" + v2);
  }

  public static void main(String[] args) throws Exception {
    singleTransferCommits();
    contendedRingConserves();
    oppositeOrderNeverDeadlocks();
    orElsePicksLiveBranch();
    retryParksThenWakes();
    catchStmChildMerges();
    catchStmStaleChildRetries();
    catchStmStaleAncestorRestarts();
    catchStmAbortRollsBack();
    heldSecondFreshCommitCompletes();
    stalePairAbortsClean();
    stalePairSecondHeldAborts();
    stalePairFirstHeldAborts();
    emptyRetryAborts();
    orElseParkCancelsClean();
    conflictingChildrenCondemn();
    versionsIncreaseMonotonically();
    if (!FAILURES.isEmpty()) {
      System.out.println("stm-contended-bank-opt-cases FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-contended-bank-opt-cases " + passed);
  }
}
