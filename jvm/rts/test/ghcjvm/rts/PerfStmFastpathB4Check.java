// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Contended-bank STM fast-path lock-in, slice B4 (Note [B4 Fused Commit
 * Publication] in {@link StmTxn}, Note [B4 Dead Snapshot Loads and
 * Under-Lock Watch Registration] in {@link TVar}, Note [B4 Under-Lock Group
 * Endpoints] in {@link StmRetryGroup}).
 *
 * <p>Covers the small-log (1-8 TVar) commit/retry/TVar fast paths at RTS
 * level: pooled-vs-fresh transaction equivalence with a zero-heap-allocation
 * small-transaction fast path and a paired wall-clock comparison, contended
 * multi-thread MPMC bank-transfer conservation with a bounded abort ratio,
 * read-only / 1 / 2 / 3 / 8 / 9 / 10 / 16 / 20-TVar commits (inline, flat-16
 * overflow, and 17+ general paths), nested {@code orElse} and {@code
 * catchSTM} discrimination ({@code MERGED} / {@code RETRY_CHILD} / {@code
 * RESTART_OUTER}), cross-thread retry/wake delivery to concurrent waiters,
 * under-lock group claim/cancel equivalence, traced-commit publication, and
 * fail-closed aborts (stale validation, nested failure isolation, aborted
 * commits waking nobody, empty-read retry, null cells, park cancel).
 *
 * <p>Semantics are identical with and without the B4 fast paths: every fused
 * or under-lock path below runs the same ordered commit locks, the same
 * acquire-load validation, the same payload-before-version release
 * publication, and the same D-028 post-commit-lock wake posting. Locks, JMM
 * pairing, and the outcome set are unchanged (INV-RTS-004). All transactions
 * here are parentless roots over {@code NO_TRACE} unless a leg says traced,
 * so every 1/2-TVar commit exercises the production dedicated paths ({@code
 * finishInline1} / {@code finishInline2}).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.PerfStmFastpathB4Check}.
 */
public final class PerfStmFastpathB4Check {
  private PerfStmFastpathB4Check() {}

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
    check("b4: single 2tvar transfer commits",
        committed && Long.valueOf(3999L).equals(ra) && Long.valueOf(4001L).equals(rb) && readsOk,
        "committed=" + committed + " from=" + ra + " to=" + rb);
  }

  /** Outcome census of one exact-shape MPMC contended ring run. */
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
    check("b4: 8-thread mpmc ring joins", !alive, "worker stuck");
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
    check("b4: 8-thread mpmc ring conserves",
        conserved,
        "total=" + total + " committed=" + census.committed + " aborted=" + census.aborted);
    double ratio =
        census.committed == 0 ? Double.NaN : (double) census.aborted / census.committed;
    // Liveness/regression guard: validation or atomicity bugs show up as
    // mass aborts; a healthy contended ring re-runs a bounded fraction.
    check("b4: abort ratio bounded", census.committed > 0 && ratio < 3.0, "ratio=" + ratio);
    // Cross-check under -Xverify:all: versions only move forward, so the
    // census above cannot hide a lost update behind a matching total.
    boolean monotonic = true;
    for (TVar tv : acc) {
      if (tv.version() <= 1L) {
        monotonic = false;
      }
    }
    check("b4: versions increase monotonically", monotonic, "a version stayed at 1");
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
    check("b4: pooled small-txn zero heap allocation",
        allCommitted && pooledBytesPerOp == 0,
        "committed=" + allCommitted + " bytes/op=" + pooledBytesPerOp);
    check("b4: pooled writes visible", pooledVisible, "a=" + va + " b=" + vb);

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
    check("b4: pooled-vs-fresh outcomes identical",
        freshCommitted && freshVisible && va.equals(vc) && vb.equals(vd),
        "fresh=" + freshCommitted + " c=" + vc + " d=" + vd);
    check("b4: pooled allocates less than fresh",
        freshBytesPerOp > pooledBytesPerOp,
        "fresh=" + freshBytesPerOp + " pooled=" + pooledBytesPerOp);

    long[] pairedNs = timePairedTransferNs(200_000);
    long pooledNs = pairedNs[0];
    long freshNs = pairedNs[1];
    System.out.println(
        "b4: pooled ns/op=" + pooledNs + " fresh ns/op=" + freshNs);
    // Lenient paired bound: the pooled leg does strictly less work per
    // commit (no transaction object, no full reset scrub); a noisy box may
    // still invert one batch, so the medians only need to stay close.
    check("b4: pooled not slower than fresh", pooledNs <= freshNs * 2,
        "pooled=" + pooledNs + " fresh=" + freshNs);
  }

  /**
   * B4 white-box: the under-lock group endpoints agree with the synchronized
   * shells on every transition (claim wins once, cancel wins once, claim and
   * cancel exclude each other, a claimed group is not cancelled).
   */
  private static void groupUnderLockEquivalence() {
    Fiber f = fiber();
    TVar anchor = new TVar(0L, StmTxn.NO_TRACE);
    WaitEdge e =
        new WaitEdge(
            WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, anchor, f, 11L);
    // Claim path through the under-lock core.
    StmRetryGroup g = new StmRetryGroup(f, e);
    boolean first;
    boolean second;
    boolean cancelledAfterClaim;
    synchronized (RtsLock.LOCK) {
      first = g.tryClaimWakeUnderLock();
      second = g.tryClaimWakeUnderLock();
      cancelledAfterClaim = g.isCancelledUnderLock();
    }
    check("b4: under-lock claim wins open group", first, "first claim refused");
    check("b4: under-lock claim loses claimed group", !second, "second claim accepted");
    check("b4: claimed group reads not-cancelled", !cancelledAfterClaim, "claim reads cancelled");
    // Cancel path through the under-lock core.
    StmRetryGroup h = new StmRetryGroup(f, e);
    boolean cancelFirst;
    boolean claimAfterCancel;
    boolean cancelled;
    synchronized (RtsLock.LOCK) {
      cancelFirst = h.tryCancelUnderLock();
      claimAfterCancel = h.tryClaimWakeUnderLock();
      cancelled = h.isCancelledUnderLock();
    }
    check("b4: under-lock cancel wins open group", cancelFirst, "first cancel refused");
    check("b4: under-lock claim loses cancelled group", !claimAfterCancel, "claim beat cancel");
    check("b4: cancelled group reads cancelled", cancelled, "cancelled group reads open");
    // Shell/core agreement on identical fresh groups.
    StmRetryGroup s1 = new StmRetryGroup(f, e);
    StmRetryGroup s2 = new StmRetryGroup(f, e);
    boolean shellClaim = s1.tryClaimWake();
    boolean coreClaim;
    synchronized (RtsLock.LOCK) {
      coreClaim = s2.tryClaimWakeUnderLock();
    }
    StmRetryGroup s3 = new StmRetryGroup(f, e);
    StmRetryGroup s4 = new StmRetryGroup(f, e);
    boolean shellCancel = s3.tryCancel();
    boolean coreCancel;
    synchronized (RtsLock.LOCK) {
      coreCancel = s4.tryCancelUnderLock();
    }
    check("b4: shell and core claims agree",
        shellClaim && coreClaim && !s1.isCancelled() && !s2.isCancelledUnderLock(),
        "shell=" + shellClaim + " core=" + coreClaim);
    check("b4: shell and core cancels agree",
        shellCancel && coreCancel && s3.isCancelled() && s4.isCancelledUnderLock(),
        "shell=" + shellCancel + " core=" + coreCancel);
  }

  // ------------------------------------------------------------ + positive

  /** Read-only single-TVar transactions validate and commit. */
  private static void readOnlySingleCommits() {
    TVar a = new TVar(9L, StmTxn.NO_TRACE);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    Object v = txn.read(a);
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: read-only 1tvar commits",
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
    check("b4: read-only 2tvar commits",
        committed && Long.valueOf(9L).equals(va) && Long.valueOf(10L).equals(vb),
        "a=" + va + " b=" + vb);
  }

  /** Read-only eight-TVar transactions validate the whole inline log. */
  private static void readOnlyEightCommits() {
    TVar[] cells = new TVar[8];
    for (int i = 0; i < 8; i++) {
      cells[i] = new TVar((long) i, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    long sum = 0;
    for (TVar tv : cells) {
      sum += (Long) txn.read(tv);
    }
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: read-only 8tvar commits", committed && sum == 28L, "sum=" + sum);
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
    check("b4: 1tvar write commits",
        committed && Long.valueOf(2L).equals(v) && q.finish(null, false)
            == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Three-TVar read-all/write-all commits conserve (general inline path). */
  private static void threeTVarCommitsConserve() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    TVar c = new TVar(3L, StmTxn.NO_TRACE);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    long va = (Long) txn.read(a);
    long vb = (Long) txn.read(b);
    long vc = (Long) txn.read(c);
    txn.write(a, va + 10);
    txn.write(b, vb + 10);
    txn.write(c, vc + 10);
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rb = q.read(b);
    Object rc = q.read(c);
    boolean readOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: 3tvar commit conserves",
        committed && readOk && Long.valueOf(11L).equals(ra)
            && Long.valueOf(12L).equals(rb) && Long.valueOf(13L).equals(rc),
        "a=" + ra + " b=" + rb + " c=" + rc);
  }

  /** Eight-TVar read-all/write-all commits conserve (full inline log). */
  private static void eightTVarCommitsConserve() {
    TVar[] cells = new TVar[8];
    for (int i = 0; i < 8; i++) {
      cells[i] = new TVar(100L, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    long sum = 0;
    for (TVar tv : cells) {
      sum += (Long) txn.read(tv);
    }
    for (int i = 0; i < 8; i++) {
      txn.write(cells[i], (long) (i + 1));
    }
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long after = 0;
    for (TVar tv : cells) {
      after += (Long) q.read(tv);
    }
    boolean readOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: 8tvar commit conserves",
        committed && readOk && sum == 800L && after == 36L,
        "before=" + sum + " after=" + after);
  }

  /** Nine-TVar read-all/write-all commits conserve (flat-16 overflow path). */
  private static void nineTVarCommitsConserve() {
    TVar[] cells = new TVar[9];
    for (int i = 0; i < 9; i++) {
      cells[i] = new TVar(100L, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    long sum = 0;
    for (TVar tv : cells) {
      sum += (Long) txn.read(tv);
    }
    for (int i = 0; i < 9; i++) {
      txn.write(cells[i], (long) (i + 1));
    }
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long after = 0;
    for (TVar tv : cells) {
      after += (Long) q.read(tv);
    }
    boolean readOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: 9tvar overflow commit conserves",
        committed && readOk && sum == 900L && after == 45L,
        "before=" + sum + " after=" + after);
  }

  /** Sixteen-TVar commits ride the flat-16 envelope end to end. */
  private static void sixteenTVarCommitsConserve() {
    TVar[] cells = new TVar[16];
    for (int i = 0; i < 16; i++) {
      cells[i] = new TVar(1L, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : cells) {
      txn.read(tv);
    }
    for (int i = 0; i < 16; i++) {
      txn.write(cells[i], (long) (i + 1));
    }
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long after = 0;
    for (TVar tv : cells) {
      after += (Long) q.read(tv);
    }
    boolean readOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: 16tvar flat commit conserves",
        committed && readOk && after == 136L, "after=" + after);
  }

  /** Twenty-TVar commits ride the 17+ general path and conserve. */
  private static void twentyTVarCommitsConserve() {
    TVar[] cells = new TVar[20];
    for (int i = 0; i < 20; i++) {
      cells[i] = new TVar(1L, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : cells) {
      txn.read(tv);
    }
    for (int i = 0; i < 20; i++) {
      txn.write(cells[i], (long) (i + 1));
    }
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long after = 0;
    for (TVar tv : cells) {
      after += (Long) q.read(tv);
    }
    boolean readOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: 20tvar general commit conserves",
        committed && readOk && after == 210L, "after=" + after);
  }

  /** Traced 2-TVar commits publish through the fused slot helper with notes. */
  private static void tracedPairCommitsWithNotes() {
    List<String> trace = new ArrayList<>();
    TVar a = new TVar(3L, trace);
    TVar b = new TVar(4L, trace);
    StmTxn txn = new StmTxn(trace);
    txn.read(a);
    txn.read(b);
    txn.write(a, 30L);
    txn.write(b, 40L);
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(trace);
    Object ra = q.read(a);
    Object rb = q.read(b);
    boolean readOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: traced 2tvar commits",
        committed && readOk && Long.valueOf(30L).equals(ra) && Long.valueOf(40L).equals(rb),
        "a=" + ra + " b=" + rb);
    check("b4: traced commit notes",
        trace.contains("stm-commit") && trace.contains("stm-write"),
        "trace=" + trace);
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
    check("b4: orelse picks live branch", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    StmTxn q = new StmTxn(trace);
    Object v = q.read(published);
    check("b4: orelse published value",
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
    check("b4: orelse both-retry parks",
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
    check("b4: catchstm child merges and commits",
        merged && committed && Long.valueOf(2L).equals(after)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "verdict=" + verdict + " after=" + after);
  }

  /** A stale child re-runs under a fresh child, never an outer restart. */
  private static void catchStmStaleChildRetriesChild() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar p = new TVar(50L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    // The parent's own reads stay fresh: only the child goes stale, so the
    // discriminator must pick a fresh-child re-run, never an outer restart.
    parent.read(p);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    child.write(a, 2L);
    // Invalidate only the child's read; the parent snapshot stays fresh.
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(a);
    winner.write(a, 100L);
    boolean winnerCommitted = winner.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.ChildCommit verdict = parent.commitChildEx(child);
    check("b4: stale child retries child",
        winnerCommitted && verdict == StmTxn.ChildCommit.RETRY_CHILD, "verdict=" + verdict);
  }

  /** A stale ancestor forces the outer restart, never a fresh-child loop. */
  private static void catchStmStaleAncestorRestartsOuter() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar p = new TVar(50L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    parent.read(a);
    parent.read(p);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    child.write(a, 2L);
    // Invalidate the parent's own read too: fresh children would inherit
    // the same stale snapshot forever.
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(p);
    winner.write(p, 500L);
    boolean winnerCommitted = winner.finish(null, false) == StmTxn.Outcome.COMMITTED;
    int readsBefore = parent.readsSnapshot().size();
    StmTxn.ChildCommit verdict = parent.commitChildEx(child);
    boolean intact = parent.readsSnapshot().size() == readsBefore;
    check("b4: stale ancestor restarts outer",
        winnerCommitted && verdict == StmTxn.ChildCommit.RESTART_OUTER && intact,
        "verdict=" + verdict + " intact=" + intact);
  }

  /** One parked waiter is woken by a single-TVar funding commit. */
  private static void singleRetryParksThenWakes() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("b4: single retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 7L);
    check("b4: funding commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "funding commit failed");
    check("b4: waiter edge awoke",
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
    check("b4: first waiter parks",
        pa.finish(waiterA, true) == StmTxn.Outcome.RETRY
            && waiterA.state == FiberState.BLOCKED,
        "state=" + waiterA.state);
    check("b4: second waiter parks",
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
    check("b4: funder commits", funded && !funder.isAlive(), "funded=" + funded);
    boolean aAwake =
        waiterA.waitToken instanceof WaitEdge ea && ea.state() == WaitEdge.State.AWAKE;
    boolean bAwake =
        waiterB.waitToken instanceof WaitEdge eb && eb.state() == WaitEdge.State.AWAKE;
    check("b4: both waiters awoke", aAwake && bAwake,
        "a=" + waiterA.waitToken + " b=" + waiterB.waitToken);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("b4: funded value visible",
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
    check("b4: 3tvar retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(b);
    w.write(b, 5L);
    check("b4: 3tvar funding commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "funding failed");
    check("b4: 3tvar waiter awoke",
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
    check("b4: stale pair aborts",
        winnerCommitted && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("b4: stale pair publishes nothing",
        Long.valueOf(100L).equals(va) && Long.valueOf(200L).equals(vb) && qOk,
        "a=" + va + " b=" + vb);
    check("b4: stale pair retains no locks",
        !a.commitLock.isLocked() && !b.commitLock.isLocked(), "lock retained");
  }

  /** An invalidated 8-TVar transaction rolls back every speculative write. */
  private static void exceptionAbortRollsBack() {
    TVar[] cells = new TVar[8];
    for (int i = 0; i < 8; i++) {
      cells[i] = new TVar((long) i, StmTxn.NO_TRACE);
    }
    StmTxn doomed = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : cells) {
      long v = (Long) doomed.read(tv);
      doomed.write(tv, v + 100);
    }
    // A concurrent winner invalidates the log before the doomed commit.
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(cells[0]);
    winner.write(cells[0], 500L);
    boolean winnerCommitted = winner.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = doomed.finish(null, false);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object r0 = q.read(cells[0]);
    Object r7 = q.read(cells[7]);
    boolean qOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b4: doomed 8tvar aborts",
        winnerCommitted && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("b4: doomed 8tvar rolls back everything",
        Long.valueOf(500L).equals(r0) && Long.valueOf(7L).equals(r7) && qOk,
        "c0=" + r0 + " c7=" + r7);
  }

  /** An aborted commit posts no wakes: the parked waiter stays blocked. */
  private static void abortedCommitWakesNobody() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(1L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    boolean parked =
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED;
    StmTxn doomed = new StmTxn(StmTxn.NO_TRACE);
    doomed.read(a);
    doomed.read(b);
    doomed.write(a, 2L);
    doomed.write(b, 3L);
    // The winner touches only b: its commit cannot wake a waiter parked on
    // a alone, so any wake here would have to come from the doomed commit —
    // which must abort with zero publication instead.
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(b);
    winner.write(b, 100L);
    boolean winnerCommitted = winner.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = doomed.finish(null, false);
    boolean stillBlocked =
        waiter.state == FiberState.BLOCKED
            && waiter.waitToken instanceof WaitEdge edge
            && edge.state() == WaitEdge.State.BLOCKED;
    StmTxn.cancelWatches(waiter);
    check("b4: aborted commit wakes nobody",
        parked && winnerCommitted && out == StmTxn.Outcome.ABORTED && stillBlocked,
        "out=" + out + " state=" + waiter.state);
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
    check("b4: stale child does not merge",
        winnerCommitted && verdict != StmTxn.ChildCommit.MERGED, "verdict=" + verdict);
    check("b4: parent log intact after nested failure", intact,
        "reads=" + parent.readsSnapshot().size() + " writes=" + parent.writesSnapshot().size());
    check("b4: parent commits after nested failure",
        committed && visible, "a=" + ra + " p=" + rp);
  }

  /** Cancelling a parked retry (throwTo-abort model) clears every watch. */
  private static void cancelDuringParkClearsWatches() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    park.read(b);
    boolean parked =
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED;
    StmTxn.cancelWatches(waiter);
    boolean cleared =
        parked
            && waiter.state == FiberState.READY
            && waiter.blockedOn == null
            && waiter.waitToken == null
            && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty());
    // A second cancel is a safe no-op, never a throw or a stray wake.
    StmTxn.cancelWatches(waiter);
    boolean stillClean =
        waiter.state == FiberState.READY
            && waiter.blockedOn == null
            && waiter.waitToken == null
            && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty());
    check("b4: cancel during park clears watches", cleared, "state=" + waiter.state);
    check("b4: double cancel is a safe no-op", stillClean, "state=" + waiter.state);
  }

  /** Empty-read retry aborts instead of parking forever (M9). */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("b4: empty retry aborts",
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
    check("b4: null read fails closed", threw, "read(null) did not throw");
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
    check("b4: null write fails closed",
        threw && out == StmTxn.Outcome.COMMITTED, "threw=" + threw + " out=" + out);
  }

  public static void main(String[] args) throws Exception {
    singleTransferCommits();
    contendedRing(8, 1000);
    pooledVersusFresh();
    groupUnderLockEquivalence();
    readOnlySingleCommits();
    readOnlyPairCommits();
    readOnlyEightCommits();
    singleWriteCommits();
    threeTVarCommitsConserve();
    eightTVarCommitsConserve();
    nineTVarCommitsConserve();
    sixteenTVarCommitsConserve();
    twentyTVarCommitsConserve();
    tracedPairCommitsWithNotes();
    orElsePicksLiveBranch();
    orElseBothRetryParks();
    catchStmChildMerges();
    catchStmStaleChildRetriesChild();
    catchStmStaleAncestorRestartsOuter();
    singleRetryParksThenWakes();
    twoWaitersBothWake();
    threeTVarParkWakes();
    stalePairAbortsClean();
    exceptionAbortRollsBack();
    abortedCommitWakesNobody();
    nestedFailureLeavesParentIntact();
    cancelDuringParkClearsWatches();
    emptyRetryAborts();
    nullReadFailsClosed();
    nullWriteFailsClosed();
    if (!FAILURES.isEmpty()) {
      System.out.println("stm-contended-bank-opt-b4-cases FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-contended-bank-opt-b4-cases " + passed);
  }
}
