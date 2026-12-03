// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * P0 stm-var-atomically-opt behavioral lock-in.
 * See Note [TTAS Ordered-Pair Acquisition] in StmTxn.
 * See Note [Single-TVar Inline Commit and Park] in StmTxn.
 *
 * <p>Covers the two general (cardinality-only, workload-independent) fast
 * paths added on top of the slot-5 pair commit: the test-and-test-and-set
 * ordered-pair acquisition for multi-carrier 2-TVar commits (volatile
 * {@code isLocked()} spin, CAS only when apparently free, stale-version
 * early abort, blocking {@code lock()} fallback) and the dedicated
 * single-TVar inline commit ({@code finishInline1}) and retry park
 * ({@code parkInline1}).
 *
 * <p>Semantics are intentionally identical to the general inline paths these
 * refine: every leg below passes both with and without the optimization (it
 * is a characterization suite, not a bug reproducer). The discriminating
 * regression — the TTAS spin shape and the single-TVar gates exist on the
 * 2-TVar/1-TVar paths and are absent pre-change — is asserted structurally
 * by {@code tests/bench/test_stm_var_atomically_opt_triad.py}. This class
 * pins the behavior the optimization must preserve: single-TVar fund
 * conservation (written and read-only), traced-path parity, 1-TVar
 * retry-park/wake delivery with zero waiter residue, opposite-order and
 * ring conservation under real commit-lock contention, stale-abort with
 * zero partial publish on every new path, H3 conflict on a stale 1-TVar
 * park, and async-cancel cleanup.
 *
 * <p>All transactions here are parentless with {@code singleCapMounted ==
 * false} (fresh {@code new StmTxn(...)} roots), so every commit exercises
 * the multi-carrier locked paths.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.StmVarAtomicallyOptCheck}.
 */
public final class StmVarAtomicallyOptCheck {
  private StmVarAtomicallyOptCheck() {}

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

  /** Single-TVar write transactions conserve funds through finishInline1. */
  private static void oneTVarWriteConserves() {
    TVar a = new TVar(1000L, StmTxn.NO_TRACE);
    boolean allCommitted = true;
    for (int i = 0; i < 200; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      long v = (Long) txn.read(a);
      txn.write(a, v - 1);
      if (txn.finish(null, false) != StmTxn.Outcome.COMMITTED) {
        allCommitted = false;
        break;
      }
    }
    check("p0: 1tvar 200 writes commit", allCommitted, "uncontended 1-TVar commit failed");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("p0: 1tvar conservation",
        Long.valueOf(800L).equals(v) && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + v);
  }

  /** Read-only single-TVar transactions validate and commit with no publish. */
  private static void oneTVarReadOnlyCommits() {
    TVar a = new TVar(7L, StmTxn.NO_TRACE);
    boolean allCommitted = true;
    for (int i = 0; i < 200; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      long v = (Long) txn.read(a);
      if (v != 7L) {
        allCommitted = false;
        break;
      }
      if (txn.finish(null, false) != StmTxn.Outcome.COMMITTED) {
        allCommitted = false;
        break;
      }
    }
    check("p0: 1tvar read-only commits", allCommitted, "read-only 1-TVar commit failed");
    check("p0: 1tvar read-only published nothing",
        Long.valueOf(7L).equals(a.readRaw()), "a=" + a.readRaw());
  }

  /** Traced 1-TVar commits ride the general path with identical notes. */
  private static void oneTVarTracedRidesGeneral() {
    List<String> trace = new ArrayList<>();
    TVar a = new TVar(5L, trace);
    StmTxn t = new StmTxn(trace);
    t.read(a);
    t.write(a, 6L);
    boolean committed = t.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("p0: traced 1tvar commits", committed, "traced 1-TVar commit failed");
    check("p0: traced 1tvar commit notes",
        trace.contains("stm-commit") && trace.contains("stm-write"), trace.toString());
  }

  /** A parked 1-TVar retry is woken by a 1-TVar commit draining its watch. */
  private static void oneTVarParkWakes() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("p0: 1tvar retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 1L);
    check("p0: waking 1tvar commit commits",
        w.finish(fiber(), false) == StmTxn.Outcome.COMMITTED, "waker failed");
    check("p0: 1tvar canonical edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.clearWatchesOnWake(waiter);
    StmTxn.cancelWatches(waiter);
    StmTxn reread = new StmTxn(StmTxn.NO_TRACE);
    Object v = reread.read(a);
    check("p0: 1tvar woken value visible",
        Long.valueOf(1L).equals(v)
            && reread.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
    check("p0: 1tvar wake drains watchers", !a.hasWatchers(), "watcher residue");
  }

  /** 2-TVar bank transfers still conserve through the TTAS pair path. */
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
    check("p0: 2tvar 500 transfers commit", allCommitted, "uncontended commit failed");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object fa = q.read(from);
    Object ta = q.read(to);
    check("p0: 2tvar conservation",
        Long.valueOf(500L).equals(fa) && Long.valueOf(500L).equals(ta)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "from=" + fa + " to=" + ta);
  }

  /**
   * A 2-TVar commit whose second lock is briefly held elsewhere still
   * commits once the holder releases (TTAS blocking-fallback progress —
   * never a lost commit).
   */
  private static void heldSecondLockCommits() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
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
      check("p0: held-lock pair commit completes", false, "holder never took the lock");
      return;
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.read(a);
    txn.read(b);
    txn.write(a, 10L);
    txn.write(b, 20L);
    StmTxn.Outcome out = txn.finish(null, false);
    release.countDown();
    holder.join(10_000);
    check("p0: held-lock pair commit completes",
        out == StmTxn.Outcome.COMMITTED && !holder.isAlive(), "out=" + out);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("p0: held-lock pair commit visible",
        Long.valueOf(10L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /** Opposite insertion orders share one lock direction: no ABBA deadlock. */
  private static void oppositeOrderPairJoins() throws Exception {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    int iters = 500;
    CountDownLatch go = new CountDownLatch(1);
    Thread t1 = new Thread(() -> {
      try {
        go.await(10, TimeUnit.SECONDS);
      } catch (InterruptedException problem) {
        Thread.currentThread().interrupt();
        return;
      }
      Fiber f = fiber();
      for (int k = 0; k < iters; k++) {
        StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
        long va = (Long) txn.read(a);
        long vb = (Long) txn.read(b);
        txn.write(a, va + 1);
        txn.write(b, vb + 1);
        txn.finish(f, false);
      }
    });
    Thread t2 = new Thread(() -> {
      try {
        go.await(10, TimeUnit.SECONDS);
      } catch (InterruptedException problem) {
        Thread.currentThread().interrupt();
        return;
      }
      Fiber f = fiber();
      for (int k = 0; k < iters; k++) {
        StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
        long vb = (Long) txn.read(b);
        long va = (Long) txn.read(a);
        txn.write(b, vb + 1);
        txn.write(a, va + 1);
        txn.finish(f, false);
      }
    });
    t1.setDaemon(true);
    t2.setDaemon(true);
    t1.start();
    t2.start();
    go.countDown();
    t1.join(30_000);
    t2.join(30_000);
    check("p0: opposite-order pairs join", !t1.isAlive() && !t2.isAlive(), "pair stuck");
  }

  /** A 4-thread transfer ring conserves under real commit-lock contention. */
  private static void ringConservation() throws Exception {
    int n = 4;
    int transfers = 2000;
    TVar[] acc = new TVar[n];
    for (int i = 0; i < n; i++) {
      acc[i] = new TVar(2L * transfers, StmTxn.NO_TRACE);
    }
    Thread[] ts = new Thread[n];
    for (int w = 0; w < n; w++) {
      final TVar from = acc[w];
      final TVar to = acc[(w + 1) % n];
      ts[w] = new Thread(() -> {
        Fiber f = fiber();
        for (int k = 0; k < transfers; ) {
          StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
          long va = (Long) txn.read(from);
          long vb = (Long) txn.read(to);
          txn.write(from, va - 1);
          txn.write(to, vb + 1);
          if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
            k++;
          }
        }
      });
      ts[w].setDaemon(true);
      ts[w].start();
    }
    boolean alive = false;
    for (Thread t : ts) {
      t.join(60_000);
      alive |= t.isAlive();
    }
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long total = 0;
    for (TVar tv : acc) {
      total += (Long) q.read(tv);
    }
    check("p0: 4-thread ring joins", !alive, "worker stuck");
    check("p0: 4-thread ring conserves",
        q.finish(null, false) == StmTxn.Outcome.COMMITTED
            && total == (long) n * 2L * transfers,
        "total=" + total);
  }

  /** The AtomicallyFrame push/finishInline path commits a 1-TVar body. */
  private static void frameSingleTvarCommits() {
    Fiber f = fiber();
    int d0 = f.stackDepthRefs();
    TVar a = new TVar(10L, StmTxn.NO_TRACE);
    Object action = new Object();
    boolean pushed = AtomicallyFrame.push(f, action);
    check("p0: frame 1tvar pushes", pushed, "push declined");
    if (!pushed) {
      return;
    }
    StmTxn txn = f.currentTxn;
    long v = (Long) txn.read(a);
    txn.write(a, v + 5);
    int st = AtomicallyFrame.finishInline(f, d0 + 3);
    boolean fastRuntime =
        Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
    int expectedSt = (fastRuntime && !f.checking) ? Integer.MIN_VALUE : Abi.RETURN;
    check("p0: frame 1tvar commits", st == expectedSt && f.currentTxn == null, "st=" + st);
    check("p0: frame 1tvar pops frame", f.stackDepthRefs() == d0,
        "depth=" + f.stackDepthRefs());
    check("p0: frame 1tvar value visible", Long.valueOf(15L).equals(a.readRaw()),
        "a=" + a.readRaw());
  }

  // ------------------------------------------------------------ - negative

  /** A stale 1-TVar commit aborts with zero partial publish. */
  private static void staleOneTvarAborts() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.write(a, 100L);
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    try {
      if (!a.applyWriteLocked(a.version(), 10L, deferred)) {
        throw new AssertionError("external bump failed");
      }
    } finally {
      a.commitLock.unlock();
    }
    check("p0: stale 1tvar aborts",
        stale.finish(null, false) == StmTxn.Outcome.ABORTED, "stale commit survived");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("p0: stale 1tvar published nothing",
        Long.valueOf(10L).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + v);
  }

  /**
   * A stale 2-TVar commit whose first lock is held elsewhere aborts (early,
   * without publishing) instead of hanging on the held lock — the TTAS
   * stale probe fires while spinning on the held first lock.
   */
  private static void staleFirstWhileSpinningAborts() throws Exception {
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
    CountDownLatch held = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Thread holder = new Thread(() -> {
      // Hold whichever lock the pair acquisition attempts first; the stale
      // probe must abort the doomed commit without waiting for release.
      // Creation order fixes lockOrderId order: a is first.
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
      check("p0: stale first-while-spinning aborts", false, "holder never took the lock");
      return;
    }
    StmTxn.Outcome out = stale.finish(null, false);
    release.countDown();
    holder.join(10_000);
    check("p0: stale first-while-spinning aborts",
        out == StmTxn.Outcome.ABORTED && !holder.isAlive(), "out=" + out);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("p0: stale first-while-spinning published nothing",
        Long.valueOf(10L).equals(va) && Long.valueOf(2L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /**
   * A stale 2-TVar commit whose second lock is held elsewhere aborts and
   * releases the first lock — the TTAS second-leg stale probe fires while
   * spinning, and the partial acquisition unwinds.
   */
  private static void staleSecondWhileSpinningAborts() throws Exception {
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
    Thread holder = new Thread(() -> {
      b.commitLock.lock();
      try {
        held.countDown();
        try {
          release.await(10, TimeUnit.SECONDS);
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
      check("p0: stale second-while-spinning aborts", false, "holder never took the lock");
      return;
    }
    StmTxn.Outcome out = stale.finish(null, false);
    release.countDown();
    holder.join(10_000);
    check("p0: stale second-while-spinning aborts",
        out == StmTxn.Outcome.ABORTED && !holder.isAlive(), "out=" + out);
    // The first lock must have unwound: immediately acquirable, and no
    // partial publish escaped.
    check("p0: stale second-while-spinning released first",
        a.commitLock.tryLock(), "first lock still held");
    if (a.commitLock.isHeldByCurrentThread()) {
      a.commitLock.unlock();
    }
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("p0: stale second-while-spinning published nothing",
        Long.valueOf(1L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /** A stale 1-TVar park reports CONFLICT (ST4-3), never a lost retry. */
  private static void staleOneTvarParkConflicts() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    try {
      if (!a.applyWriteLocked(a.version(), 10L, deferred)) {
        throw new AssertionError("external bump failed");
      }
    } finally {
      a.commitLock.unlock();
    }
    StmTxn.Outcome out = park.finish(waiter, true);
    check("p0: stale 1tvar park conflicts", out == StmTxn.Outcome.CONFLICT,
        "out=" + out);
    check("p0: stale 1tvar park registers nothing", !a.hasWatchers(), "watcher residue");
  }

  /** Cancelling a parked 1-TVar retry releases the fiber with zero residue. */
  private static void oneTvarParkCancelClean() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("p0: 1tvar retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    Stm.cancel(waiter);
    check("p0: 1tvar cancel releases park",
        waiter.state == FiberState.READY && waiter.blockedOn == null
            && waiter.waitToken == null
            && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty())
            && !a.hasWatchers(),
        "state=" + waiter.state);
  }

  public static void main(String[] args) throws Exception {
    oneTVarWriteConserves();
    oneTVarReadOnlyCommits();
    oneTVarTracedRidesGeneral();
    oneTVarParkWakes();
    twoTVarConservation();
    heldSecondLockCommits();
    oppositeOrderPairJoins();
    ringConservation();
    frameSingleTvarCommits();
    staleOneTvarAborts();
    staleFirstWhileSpinningAborts();
    staleSecondWhileSpinningAborts();
    staleOneTvarParkConflicts();
    oneTvarParkCancelClean();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-var-atomically-opt-cases " + passed);
  }
}
