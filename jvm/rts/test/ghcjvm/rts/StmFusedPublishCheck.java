// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Wave 45 fused-publish (validate-once-then-{@link TVar#publishWriteLocked})
 * behavioral lock-in for the multi-carrier locked STM commit paths.
 *
 * <p>Semantics are intentionally identical to the pre-fusion commit: every leg
 * below passes both with and without the fused publish (it is a characterization
 * suite, not a bug reproducer). The discriminating regression — the fused
 * method exists and every locked commit path publishes through it with no
 * residual version re-check — is asserted structurally by
 * {@code tests/bench/test_stm_mvar_multicarrier_sub2x_triad.py}. This class
 * pins the behavior the fusion must preserve: conservation on every inline
 * size plus overflow, traced commit/abort notes, watcher drain with exact
 * wake delivery, stale-version abort with zero partial publish, empty-read
 * retry abort, park/cancel hygiene, and multi-threaded bank conservation
 * under real commit-lock contention.
 *
 * <p>All transactions here are parentless with {@code singleCapMounted == false}
 * (fresh {@code new StmTxn(...)} roots), so every commit exercises the
 * converted multi-carrier locked paths ({@code finishInline2Locked},
 * {@code finishInlineGeneral}, {@code commitUnderLocks},
 * {@code commitUnderLocksFlat}, {@code applyWritesTracedLocked}).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.StmFusedPublishCheck}.
 */
public final class StmFusedPublishCheck {
  private StmFusedPublishCheck() {}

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

  /** 2-TVar bank transfers conserve funds (the stm-contended-bank shape). */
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
    check("fused: 2tvar 500 transfers commit", allCommitted, "uncontended commit failed");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long fa = (Long) q.read(from);
    long ta = (Long) q.read(to);
    check("fused: 2tvar conservation",
        q.finish(null, false) == StmTxn.Outcome.COMMITTED && fa == 500L && ta == 500L,
        "from=" + fa + " to=" + ta);
  }

  /** 1/3/8-TVar commits ride the general inline path; 9 TVars spill over. */
  private static void inlineSizesCommit() {
    TVar solo = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn one = new StmTxn(StmTxn.NO_TRACE);
    one.read(solo);
    one.write(solo, 2L);
    check("fused: 1tvar commits", one.finish(null, false) == StmTxn.Outcome.COMMITTED, "1tvar");
    TVar[] three = {new TVar(1L, StmTxn.NO_TRACE), new TVar(2L, StmTxn.NO_TRACE),
        new TVar(3L, StmTxn.NO_TRACE)};
    StmTxn t3 = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : three) {
      t3.read(tv);
    }
    t3.write(three[0], 10L);
    t3.write(three[2], 30L);
    check("fused: 3tvar commits", t3.finish(null, false) == StmTxn.Outcome.COMMITTED, "3tvar");
    TVar[] eight = new TVar[8];
    for (int i = 0; i < 8; i++) {
      eight[i] = new TVar((long) i, StmTxn.NO_TRACE);
    }
    StmTxn t8 = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : eight) {
      t8.read(tv);
    }
    for (TVar tv : eight) {
      t8.write(tv, 100L);
    }
    check("fused: 8tvar commits", t8.finish(null, false) == StmTxn.Outcome.COMMITTED, "8tvar");
    TVar[] nine = new TVar[9];
    for (int i = 0; i < 9; i++) {
      nine[i] = new TVar((long) i, StmTxn.NO_TRACE);
    }
    StmTxn t9 = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : nine) {
      t9.read(tv);
    }
    for (TVar tv : nine) {
      t9.write(tv, 7L);
    }
    check("fused: 9tvar overflow commits",
        t9.finish(null, false) == StmTxn.Outcome.COMMITTED, "overflow");
    StmTxn verify = new StmTxn(StmTxn.NO_TRACE);
    boolean allSeven = true;
    for (TVar tv : nine) {
      allSeven &= Long.valueOf(7L).equals(verify.read(tv));
    }
    allSeven &= verify.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("fused: 9tvar overflow visible", allSeven, "overflow writeback lost");
  }

  /** Traced commits still emit stm-write/stm-commit through the fused publish. */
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
    check("fused: traced 2tvar commits", committed, "traced commit failed");
    check("fused: traced commit notes",
        trace.contains("stm-commit") && trace.contains("stm-write"), trace.toString());
  }

  /**
   * A parked retry is woken by a fused-publish commit draining its watch:
   * the canonical edge settles AWAKE exactly as with the checked write.
   */
  private static void watcherWakeDelivered() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("fused: retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 1L);
    check("fused: waking commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "waker failed");
    check("fused: canonical edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.clearWatchesOnWake(waiter);
    StmTxn.cancelWatches(waiter);
    check("fused: cancel releases",
        waiter.state == FiberState.READY && waiter.blockedOn == null
            && waiter.waitToken == null,
        "state=" + waiter.state);
    StmTxn reread = new StmTxn(StmTxn.NO_TRACE);
    Object v = reread.read(a);
    check("fused: woken value visible",
        Long.valueOf(1L).equals(v)
            && reread.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Multi-threaded ring conservation under real commit-lock contention. */
  private static void concurrentBankConservation() throws Exception {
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
      threads[w] = new Thread(() -> {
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
    check("fused: 4-thread bank joins", !alive, "worker stuck");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long total = 0;
    for (TVar tv : acc) {
      total += (Long) q.read(tv);
    }
    boolean conserved = q.finish(null, false) == StmTxn.Outcome.COMMITTED
        && total == (long) workers * 2L * transfers;
    check("fused: 4-thread bank conserves", conserved,
        "total=" + total + " aborts=" + aborts.get());
  }

  // ------------------------------------------------------------ - negative

  /**
   * A transaction that went stale before commit aborts at validation and
   * publishes nothing: the fused path never runs on stale data.
   */
  private static void staleAbortsWithoutPartialPublish() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    // External locked write bumps both versions past the snapshots above.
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
    check("fused: stale 2tvar aborts",
        stale.finish(null, false) == StmTxn.Outcome.ABORTED, "stale commit survived");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("fused: no partial publish",
        Long.valueOf(10L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /** Empty-read-set retry aborts instead of parking forever (M9). */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("fused: empty retry aborts",
        txn.finish(fiber(), true) == StmTxn.Outcome.ABORTED, "empty retry parked");
  }

  /** Traced stale commits abort with an stm-abort note (validation guards). */
  private static void tracedStaleAbortNote() {
    List<String> trace = new ArrayList<>();
    TVar a = new TVar(1L, trace);
    StmTxn stale = new StmTxn(trace);
    stale.read(a);
    stale.write(a, 99L);
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    try {
      if (!a.applyWriteLocked(a.version(), 2L, deferred)) {
        throw new AssertionError("external bump failed");
      }
    } finally {
      a.commitLock.unlock();
    }
    check("fused: traced stale aborts",
        stale.finish(null, false) == StmTxn.Outcome.ABORTED, "traced stale survived");
    check("fused: traced abort noted", trace.contains("stm-abort"), trace.toString());
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("fused: traced stale published nothing",
        Long.valueOf(2L).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Parked watches cancel exactly and leave no residue for the next park. */
  private static void parkCancelHygiene() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    park.read(b);
    check("fused: 2tvar retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    StmTxn.cancelWatches(waiter);
    check("fused: cancel releases park",
        waiter.state == FiberState.READY && waiter.blockedOn == null
            && waiter.waitToken == null,
        "state=" + waiter.state);
    check("fused: cancel drained watchers", !a.hasWatchers() && !b.hasWatchers(),
        "watcher residue");
    Fiber waiter2 = fiber();
    StmTxn park2 = new StmTxn(StmTxn.NO_TRACE);
    park2.read(a);
    park2.read(b);
    check("fused: re-park after cancel",
        park2.finish(waiter2, true) == StmTxn.Outcome.RETRY
            && waiter2.state == FiberState.BLOCKED,
        "state=" + waiter2.state);
    StmTxn.cancelWatches(waiter2);
  }

  public static void main(String[] args) throws Exception {
    twoTVarConservation();
    inlineSizesCommit();
    tracedCommitNotes();
    watcherWakeDelivered();
    concurrentBankConservation();
    staleAbortsWithoutPartialPublish();
    emptyRetryAborts();
    tracedStaleAbortNote();
    parkCancelHygiene();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-fused-publish-cases " + passed);
  }
}
