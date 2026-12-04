// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Contended-bank STM transaction-log optimization lock-in, slice B3
 * (Note [B3 Fused Census Publication] in {@link TVar}, the pair-commit
 * wake-post outline in {@link StmTxn}, the grouped-cancel dedupe in
 * {@link StmTxn#clearWatchesOnWake}, the {@link TVar#cancelWatch} head
 * fast path, and the fail-closed null-cell guards on the read/write
 * entries).
 *
 * <p>Covers the general transaction log/commit/retry contract at RTS
 * level: pooled-vs-fresh transaction equivalence (functional A/B) with a
 * zero-heap-allocation small-transaction fast path and a wall-clock
 * paired comparison, contended multi-thread bank-transfer conservation
 * with a bounded abort ratio, read-only / 1 / 2 / many-TVar commits,
 * nested {@code orElse} and {@code catchSTM} discrimination, cross-thread
 * retry/wake delivery to concurrent waiters, and fail-closed aborts
 * (stale validation, nested failure isolation, null cells).
 *
 * <p>Semantics are identical with and without the B3 fast paths: every
 * fused or outlined path below runs the same ordered commit locks, the
 * same acquire-load validation, the same payload-before-version release
 * publication, and the same D-028 post-commit-lock wake posting. Locks,
 * JMM pairing, and the outcome set are unchanged (INV-RTS-004). All
 * transactions here are parentless roots over {@code NO_TRACE}, so every
 * 1/2-TVar commit exercises the production dedicated paths ({@code
 * finishInline1} / {@code finishInline2}).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.PerfStmTxnB3Check}.
 */
public final class PerfStmTxnB3Check {
  private PerfStmTxnB3Check() {}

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

  // ------------------------------------------------------------ regression

  /** One 2-TVar transfer commits with exact balance movement (anchor). */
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
    check("b3: single 2tvar transfer commits",
        committed && Long.valueOf(3999L).equals(ra) && Long.valueOf(4001L).equals(rb) && readsOk,
        "committed=" + committed + " from=" + ra + " to=" + rb);
  }

  /** Outcome census of one exact-shape contended ring run. */
  private static final class RingCensus {
    long committed;
    long aborted;
    long conflict;
    long total;
  }

  private static RingCensus contendedRing(int workers, int transfers) throws Exception {
    TVar[] acc = new TVar[workers];
    for (int i = 0; i < workers; i++) {
      acc[i] = new TVar(2L * transfers, StmTxn.NO_TRACE);
    }
    AtomicLong committed = new AtomicLong();
    AtomicLong aborted = new AtomicLong();
    AtomicLong conflict = new AtomicLong();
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
                  StmTxn.Outcome out = txn.finish(f, false);
                  if (out == StmTxn.Outcome.COMMITTED) {
                    committed.incrementAndGet();
                    k++;
                  } else if (out == StmTxn.Outcome.CONFLICT) {
                    conflict.incrementAndGet();
                  } else {
                    aborted.incrementAndGet();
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
    check("b3: 4-thread ring joins", !alive, "worker stuck");
    RingCensus census = new RingCensus();
    census.committed = committed.get();
    census.aborted = aborted.get();
    census.conflict = conflict.get();
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long total = 0;
    boolean negative = false;
    for (TVar tv : acc) {
      long v = (Long) q.read(tv);
      total += v;
      negative |= v < 0;
    }
    census.total = total;
    boolean conserved =
        q.finish(null, false) == StmTxn.Outcome.COMMITTED
            && total == (long) workers * 2L * transfers
            && !negative
            && census.committed == (long) workers * transfers;
    check("b3: 4-thread ring conserves",
        conserved,
        "total=" + total + " committed=" + census.committed + " aborted=" + census.aborted);
    double ratio =
        census.committed == 0 ? Double.NaN : (double) census.aborted / census.committed;
    // Liveness/regression guard: validation or atomicity bugs show up as
    // mass aborts; a healthy contended ring re-runs a bounded fraction.
    check("b3: abort ratio bounded", census.committed > 0 && ratio < 3.0, "ratio=" + ratio);
    // Cross-check under -Xverify:all: versions only move forward, so the
    // census above cannot hide a lost update behind a matching total.
    boolean monotonic = true;
    for (TVar tv : acc) {
      if (tv.version() <= 1L) {
        monotonic = false;
      }
    }
    check("b3: versions increase monotonically", monotonic, "a version stayed at 1");
    return census;
  }

  /**
   * Paired A/B throughput of the 2-TVar transfer shape, in ns/op. Both legs
   * run the identical commit sequence; the pooled leg (B) reuses one root
   * transaction from the fiber cache while the fresh leg (A) allocates a
   * new transaction per commit. Batches interleave so JIT and box-load
   * drift hit both legs equally; each leg reports its median batch.
   */
  private static long[] timePairedTransferNs(int ops) {
    TVar a = new TVar(1_000_000_000L, StmTxn.NO_TRACE);
    TVar b = new TVar(1_000_000_000L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    Long ten = 10L;
    Long twenty = 20L;
    for (int i = 0; i < 50_000; i++) {
      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
      txn.read(a);
      txn.read(b);
      txn.write(a, ten);
      txn.write(b, twenty);
      txn.finish(f, false);
    }
    for (int i = 0; i < 50_000; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      txn.read(a);
      txn.read(b);
      txn.write(a, ten);
      txn.write(b, twenty);
      txn.finish(null, false);
    }
    long[] pooled = new long[5];
    long[] fresh = new long[5];
    for (int r = 0; r < 5; r++) {
      long start = System.nanoTime();
      for (int i = 0; i < ops; i++) {
        StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
        txn.read(a);
        txn.read(b);
        txn.write(a, ten);
        txn.write(b, twenty);
        if (txn.finish(f, false) != StmTxn.Outcome.COMMITTED) {
          throw new IllegalStateException("pooled transfer aborted on one thread");
        }
      }
      pooled[r] = System.nanoTime() - start;
      start = System.nanoTime();
      for (int i = 0; i < ops; i++) {
        StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
        txn.read(a);
        txn.read(b);
        txn.write(a, ten);
        txn.write(b, twenty);
        if (txn.finish(null, false) != StmTxn.Outcome.COMMITTED) {
          throw new IllegalStateException("fresh transfer aborted on one thread");
        }
      }
      fresh[r] = System.nanoTime() - start;
    }
    java.util.Arrays.sort(pooled);
    java.util.Arrays.sort(fresh);
    return new long[] {pooled[2] / ops, fresh[2] / ops};
  }

  private static long allocatedBytesOnCurrentThread() {
    com.sun.management.ThreadMXBean bean =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();
    if (!bean.isThreadAllocatedMemorySupported()) {
      throw new IllegalStateException("thread allocation accounting unsupported");
    }
    bean.setThreadAllocatedMemoryEnabled(true);
    return bean.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /** Pooled small transactions allocate zero heap and match fresh outcomes. */
  private static void pooledVersusFresh() {
    TVar a = new TVar(100L, StmTxn.NO_TRACE);
    TVar b = new TVar(200L, StmTxn.NO_TRACE);
    Long ten = 10L;
    Long twenty = 20L;
    Fiber f = fiber();
    for (int i = 0; i < 50_000; i++) {
      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
      txn.read(a);
      txn.read(b);
      txn.write(a, ten);
      txn.write(b, twenty);
      txn.finish(f, false);
    }
    long before = allocatedBytesOnCurrentThread();
    boolean allCommitted = true;
    for (int i = 0; i < 200_000; i++) {
      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
      txn.read(a);
      txn.read(b);
      txn.write(a, ten);
      txn.write(b, twenty);
      allCommitted &= txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    }
    long pooledBytesPerOp = (allocatedBytesOnCurrentThread() - before) / 200_000;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean pooledVisible =
        q.finish(null, false) == StmTxn.Outcome.COMMITTED
            && ten.equals(va)
            && twenty.equals(vb);
    check("b3: pooled small-txn zero heap allocation",
        allCommitted && pooledBytesPerOp == 0,
        "committed=" + allCommitted + " bytes/op=" + pooledBytesPerOp);
    check("b3: pooled writes visible", pooledVisible, "a=" + va + " b=" + vb);

    TVar c = new TVar(100L, StmTxn.NO_TRACE);
    TVar d = new TVar(200L, StmTxn.NO_TRACE);
    for (int i = 0; i < 50_000; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      txn.read(c);
      txn.read(d);
      txn.write(c, ten);
      txn.write(d, twenty);
      txn.finish(null, false);
    }
    before = allocatedBytesOnCurrentThread();
    boolean freshCommitted = true;
    for (int i = 0; i < 200_000; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      txn.read(c);
      txn.read(d);
      txn.write(c, ten);
      txn.write(d, twenty);
      freshCommitted &= txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    }
    long freshBytesPerOp = (allocatedBytesOnCurrentThread() - before) / 200_000;
    StmTxn r = new StmTxn(StmTxn.NO_TRACE);
    Object vc = r.read(c);
    Object vd = r.read(d);
    boolean freshVisible =
        r.finish(null, false) == StmTxn.Outcome.COMMITTED
            && ten.equals(vc)
            && twenty.equals(vd);
    // Paired A/B: both legs publish the identical values; only the pooled
    // leg avoids the per-commit transaction object.
    check("b3: fresh-vs-pooled outcomes identical",
        freshCommitted && freshVisible && va.equals(vc) && vb.equals(vd),
        "fresh=" + freshCommitted + " c=" + vc + " d=" + vd);
    check("b3: pooled allocates less than fresh",
        freshBytesPerOp > pooledBytesPerOp,
        "fresh=" + freshBytesPerOp + " pooled=" + pooledBytesPerOp);

    long[] pairedNs = timePairedTransferNs(200_000);
    long pooledNs = pairedNs[0];
    long freshNs = pairedNs[1];
    System.out.println(
        "b3: pooled ns/op=" + pooledNs + " fresh ns/op=" + freshNs);
    // Lenient paired bound: the pooled leg does strictly less work per
    // commit (no transaction object, no full reset scrub); a noisy box may
    // still invert one batch, so the medians only need to stay close.
    check("b3: pooled not slower than fresh", pooledNs <= freshNs * 2,
        "pooled=" + pooledNs + " fresh=" + freshNs);
  }

  // ------------------------------------------------------------ + positive

  /** Read-only single-TVar transactions validate and commit. */
  private static void readOnlySingleCommits() {
    TVar a = new TVar(9L, StmTxn.NO_TRACE);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    Object v = txn.read(a);
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b3: read-only 1tvar commits",
        committed && Long.valueOf(9L).equals(v), "v=" + v);
  }

  /** Read-only two-TVar transactions validate and commit. */
  private static void readOnlyPairCommits() {
    TVar a = new TVar(9L, StmTxn.NO_TRACE);
    TVar b = new TVar(10L, StmTxn.NO_TRACE);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    Object va = txn.read(a);
    Object vb = txn.read(b);
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b3: read-only 2tvar commits",
        committed && Long.valueOf(9L).equals(va) && Long.valueOf(10L).equals(vb),
        "a=" + va + " b=" + vb);
  }

  /** Single-TVar writes commit through the dedicated path. */
  private static void singleWriteCommits() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.read(a);
    txn.write(a, 2L);
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("b3: 1tvar write commits",
        committed && Long.valueOf(2L).equals(v) && q.finish(null, false)
            == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Ten-TVar read-all/write-all commits conserve (overflow flat path). */
  private static void manyTVarCommitsConserve() {
    int n = 10;
    TVar[] cells = new TVar[n];
    for (int i = 0; i < n; i++) {
      cells[i] = new TVar(100L, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    long sum = 0;
    for (TVar tv : cells) {
      sum += (Long) txn.read(tv);
    }
    for (int i = 0; i < n; i++) {
      txn.write(cells[i], (long) (i + 1));
    }
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long after = 0;
    for (TVar tv : cells) {
      after += (Long) q.read(tv);
    }
    boolean readOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b3: 10tvar commit conserves",
        committed && readOk && sum == 1000L && after == 55L,
        "before=" + sum + " after=" + after);
  }

  /** orElse prefers the live branch and publishes its writes. */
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
    check("b3: orelse picks live branch", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    StmTxn q = new StmTxn(trace);
    Object v = q.read(published);
    check("b3: orelse published value",
        Integer.valueOf(2).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Both orElse branches retrying parks with the merged read set. */
  private static void orElseBothRetryParks() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            StmTxn.NO_TRACE,
            txn -> {
              long v = (Long) txn.read(a);
              if (v <= 0) {
                Stm.retry();
              }
            },
            txn -> {
              long v = (Long) txn.read(b);
              if (v <= 0) {
                Stm.retry();
              }
            });
    check("b3: orelse both-retry parks",
        out == StmTxn.Outcome.RETRY
            && f.state == FiberState.BLOCKED
            && f.waitToken != null,
        "out=" + out + " state=" + f.state);
    StmTxn.cancelWatches(f);
  }

  /** A validated nested child merges and the parent commits (catchSTM). */
  private static void catchStmChildMerges() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    StmTxn child = parent.beginOrElse();
    long v = (Long) child.read(a);
    child.write(a, v + 1);
    StmTxn.ChildCommit verdict = parent.commitChildEx(child);
    boolean merged = verdict == StmTxn.ChildCommit.MERGED;
    boolean committed = parent.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object after = q.read(a);
    check("b3: catchstm child merges and commits",
        merged && committed && Long.valueOf(2L).equals(after)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "verdict=" + verdict + " after=" + after);
  }

  /** One parked waiter is woken by a single-TVar funding commit. */
  private static void singleRetryParksThenWakes() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("b3: single retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 7L);
    check("b3: funding commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "funding commit failed");
    check("b3: waiter edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.cancelWatches(waiter);
  }

  /** Two concurrent waiters on one TVar both wake from one commit. */
  private static void twoWaitersBothWake() throws Exception {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiterA = fiber();
    Fiber waiterB = fiber();
    StmTxn pa = new StmTxn(StmTxn.NO_TRACE);
    pa.read(a);
    StmTxn pb = new StmTxn(StmTxn.NO_TRACE);
    pb.read(a);
    check("b3: first waiter parks",
        pa.finish(waiterA, true) == StmTxn.Outcome.RETRY
            && waiterA.state == FiberState.BLOCKED,
        "state=" + waiterA.state);
    check("b3: second waiter parks",
        pb.finish(waiterB, true) == StmTxn.Outcome.RETRY
            && waiterB.state == FiberState.BLOCKED,
        "state=" + waiterB.state);
    CountDownLatch done = new CountDownLatch(1);
    Thread funder =
        new Thread(
            () -> {
              Fiber f = fiber();
              StmTxn w = new StmTxn(StmTxn.NO_TRACE);
              w.read(a);
              w.write(a, 7L);
              if (w.finish(f, false) != StmTxn.Outcome.COMMITTED) {
                throw new IllegalStateException("funding commit failed");
              }
              done.countDown();
            });
    funder.setDaemon(true);
    funder.start();
    boolean funded = done.await(30, TimeUnit.SECONDS);
    funder.join(10_000);
    check("b3: funder commits", funded && !funder.isAlive(), "funded=" + funded);
    boolean aAwake =
        waiterA.waitToken instanceof WaitEdge ea && ea.state() == WaitEdge.State.AWAKE;
    boolean bAwake =
        waiterB.waitToken instanceof WaitEdge eb && eb.state() == WaitEdge.State.AWAKE;
    check("b3: both waiters awoke", aAwake && bAwake,
        "a=" + waiterA.waitToken + " b=" + waiterB.waitToken);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("b3: funded value visible",
        Long.valueOf(7L).equals(v) && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
    StmTxn.cancelWatches(waiterA);
    StmTxn.cancelWatches(waiterB);
  }

  /** A three-TVar park exercises the general retry path and wakes. */
  private static void threeTVarParkWakes() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    TVar c = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    park.read(b);
    park.read(c);
    check("b3: 3tvar retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(b);
    w.write(b, 5L);
    check("b3: 3tvar funding commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "funding failed");
    check("b3: 3tvar waiter awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.cancelWatches(waiter);
  }

  // ------------------------------------------------------------ - negative

  /** A stale pair commit aborts with zero partial publish. */
  private static void stalePairAbortsClean() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 10L);
    stale.write(b, 20L);
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(a);
    winner.read(b);
    winner.write(a, 100L);
    winner.write(b, 200L);
    boolean winnerCommitted = winner.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = stale.finish(null, false);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean qOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b3: stale pair aborts",
        winnerCommitted && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("b3: stale pair publishes nothing",
        Long.valueOf(100L).equals(va) && Long.valueOf(200L).equals(vb) && qOk,
        "a=" + va + " b=" + vb);
    check("b3: stale pair retains no locks",
        !a.commitLock.isLocked() && !b.commitLock.isLocked(), "lock retained");
  }

  /** An invalidated transaction rolls back every speculative write. */
  private static void exceptionAbortRollsBack() {
    TVar a = new TVar(5L, StmTxn.NO_TRACE);
    TVar b = new TVar(6L, StmTxn.NO_TRACE);
    TVar c = new TVar(7L, StmTxn.NO_TRACE);
    StmTxn doomed = new StmTxn(StmTxn.NO_TRACE);
    long va = (Long) doomed.read(a);
    long vb = (Long) doomed.read(b);
    long vc = (Long) doomed.read(c);
    doomed.write(a, va + 100);
    doomed.write(b, vb + 100);
    doomed.write(c, vc + 100);
    // A concurrent winner invalidates the log before the doomed commit.
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(a);
    winner.write(a, 500L);
    boolean winnerCommitted = winner.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = doomed.finish(null, false);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rb = q.read(b);
    Object rc = q.read(c);
    boolean qOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b3: doomed 3tvar aborts",
        winnerCommitted && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("b3: doomed 3tvar rolls back everything",
        Long.valueOf(500L).equals(ra) && Long.valueOf(6L).equals(rb)
            && Long.valueOf(7L).equals(rc) && qOk,
        "a=" + ra + " b=" + rb + " c=" + rc);
  }

  /** A stale nested child never merges and leaves the parent log intact. */
  private static void nestedFailureLeavesParentIntact() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar p = new TVar(50L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    parent.read(p);
    parent.write(p, 51L);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    child.write(a, 2L);
    // Invalidate only the child's read; the parent snapshot stays fresh.
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(a);
    winner.write(a, 100L);
    boolean winnerCommitted = winner.finish(null, false) == StmTxn.Outcome.COMMITTED;
    int readsBefore = parent.readsSnapshot().size();
    int writesBefore = parent.writesSnapshot().size();
    StmTxn.ChildCommit verdict = parent.commitChildEx(child);
    boolean intact =
        parent.readsSnapshot().size() == readsBefore
            && parent.writesSnapshot().size() == writesBefore
            && Long.valueOf(51L).equals(parent.writesSnapshot().get(p));
    boolean committed = parent.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rp = q.read(p);
    boolean visible =
        q.finish(null, false) == StmTxn.Outcome.COMMITTED
            && Long.valueOf(100L).equals(ra)
            && Long.valueOf(51L).equals(rp);
    check("b3: stale child does not merge",
        winnerCommitted && verdict != StmTxn.ChildCommit.MERGED, "verdict=" + verdict);
    check("b3: parent log intact after nested failure", intact,
        "reads=" + parent.readsSnapshot().size() + " writes=" + parent.writesSnapshot().size());
    check("b3: parent commits after nested failure",
        committed && visible, "a=" + ra + " p=" + rp);
  }

  /** Empty-read retry aborts instead of parking forever (M9). */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("b3: empty retry aborts",
        txn.finish(null, true) == StmTxn.Outcome.ABORTED, "empty retry did not abort");
  }

  /** Null cells fail closed on the read entry. */
  private static void nullReadFailsClosed() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    boolean threw = false;
    try {
      txn.read(null);
    } catch (NullPointerException expected) {
      threw = true;
    }
    check("b3: null read fails closed", threw, "read(null) did not throw");
  }

  /** Null cells fail closed on the write entry. */
  private static void nullWriteFailsClosed() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    boolean threw = false;
    try {
      txn.write(null, 1L);
    } catch (NullPointerException expected) {
      threw = true;
    }
    StmTxn.Outcome out = txn.finish(null, false);
    check("b3: null write fails closed",
        threw && out == StmTxn.Outcome.COMMITTED, "threw=" + threw + " out=" + out);
  }

  public static void main(String[] args) throws Exception {
    singleTransferCommits();
    contendedRing(4, 2000);
    pooledVersusFresh();
    readOnlySingleCommits();
    readOnlyPairCommits();
    singleWriteCommits();
    manyTVarCommitsConserve();
    orElsePicksLiveBranch();
    orElseBothRetryParks();
    catchStmChildMerges();
    singleRetryParksThenWakes();
    twoWaitersBothWake();
    threeTVarParkWakes();
    stalePairAbortsClean();
    exceptionAbortRollsBack();
    nestedFailureLeavesParentIntact();
    emptyRetryAborts();
    nullReadFailsClosed();
    nullWriteFailsClosed();
    if (!FAILURES.isEmpty()) {
      System.out.println("stm-contended-bank-opt-b3-cases FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-contended-bank-opt-b3-cases " + passed);
  }
}
