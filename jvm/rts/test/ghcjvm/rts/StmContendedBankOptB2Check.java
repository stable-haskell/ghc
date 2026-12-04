// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Contended-bank STM optimization lock-in, slice B2 (Note [Pair-Commit
 * Pre-Lock Staleness Probe] plus the widened TTAS spin budget in {@link
 * StmTxn}).
 *
 * <p>Covers the 2-TVar transfer shape at RTS level: the fused pre-lock
 * probe aborts already-doomed pair commits with zero lock traffic (no
 * {@code tryLock} CAS, no AQS queue/park churn, no single-held window),
 * fresh commits keep the exact ordered try-lock/TTAS/single-held-probe
 * discipline with its blocking fallback, and conservation, retry wake
 * delivery, nested {@code orElse}, traced commits, and version
 * monotonicity are unchanged.
 *
 * <p>Semantics are identical with and without the fused probe: the probe
 * is a heuristic-only plain-load check (versions increase monotonically,
 * so staleness implies the authoritative validation would fail too;
 * freshness proves nothing and the authoritative acquire-load check
 * under both held locks still runs). Every leg below passes on either
 * tree; the discriminating regression — the probe code and its Note exist
 * and are absent pre-change — is asserted structurally by
 * {@code tests/bench/test_perf_stm_bank_opt_b2_triad.py}. All
 * transactions here are parentless roots over {@code NO_TRACE}, so every
 * 2-TVar commit exercises the production pair path ({@code
 * finishInline2}).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.StmContendedBankOptB2Check}.
 */
public final class StmContendedBankOptB2Check {
  private StmContendedBankOptB2Check() {}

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
    check("b2: single 2tvar transfer commits",
        committed && Long.valueOf(3999L).equals(ra) && Long.valueOf(4001L).equals(rb) && readsOk,
        "committed=" + committed + " from=" + ra + " to=" + rb);
  }

  /** Multi-threaded contended ring conserves funds (the transfer shape). */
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
    check("b2: 4-thread ring joins", !alive, "worker stuck");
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
    check("b2: 4-thread ring conserves",
        conserved, "total=" + total + " aborts=" + aborts.get());
  }

  /** Opposite insertion orders share one lock direction: no ABBA deadlock. */
  private static void oppositeOrderNeverDeadlocks() throws Exception {
    TVar a = new TVar(1000L, StmTxn.NO_TRACE);
    TVar b = new TVar(1000L, StmTxn.NO_TRACE);
    AtomicLong aborts = new AtomicLong();
    Thread fwd =
        new Thread(
            () -> {
              Fiber f = fiber();
              for (int k = 0; k < 500; ) {
                StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                long va = (Long) txn.read(a);
                long vb = (Long) txn.read(b);
                txn.write(a, va - 1);
                txn.write(b, vb + 1);
                if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                  k++;
                } else {
                  aborts.incrementAndGet();
                }
              }
            });
    Thread rev =
        new Thread(
            () -> {
              Fiber f = fiber();
              for (int k = 0; k < 500; ) {
                StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                long vb = (Long) txn.read(b);
                long va = (Long) txn.read(a);
                txn.write(b, vb - 1);
                txn.write(a, va + 1);
                if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                  k++;
                } else {
                  aborts.incrementAndGet();
                }
              }
            });
    fwd.setDaemon(true);
    rev.setDaemon(true);
    fwd.start();
    rev.start();
    fwd.join(120_000);
    rev.join(120_000);
    boolean stuck = fwd.isAlive() || rev.isAlive();
    check("b2: opposite-order pairs join", !stuck, "deadlock or livelock");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long va = (Long) q.read(a);
    long vb = (Long) q.read(b);
    boolean conserved =
        q.finish(null, false) == StmTxn.Outcome.COMMITTED && va + vb == 2000L;
    check("b2: opposite-order pairs conserve",
        conserved && !stuck, "a=" + va + " b=" + vb + " aborts=" + aborts.get());
  }

  /**
   * A fresh pair commit whose locks are briefly held elsewhere still
   * commits once both holders release (blocking fallback progress — the
   * fused probe observes fresh versions and proceeds; never a lost
   * commit).
   */
  private static void freshCommitBothLocksHeldCompletes() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    // Creation order fixes lockOrderId order: a is first, b is second.
    CountDownLatch held = new CountDownLatch(2);
    CountDownLatch release = new CountDownLatch(1);
    Thread holderA =
        new Thread(
            () -> {
              a.commitLock.lock();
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
                a.commitLock.unlock();
              }
            });
    Thread holderB =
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
    holderA.setDaemon(true);
    holderB.setDaemon(true);
    holderA.start();
    holderB.start();
    if (!held.await(10, TimeUnit.SECONDS)) {
      check("b2: fresh both-held commit completes", false, "holders never took the locks");
      return;
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.read(a);
    txn.read(b);
    txn.write(a, 10L);
    txn.write(b, 20L);
    release.countDown();
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    holderA.join(10_000);
    holderB.join(10_000);
    check("b2: fresh both-held commit completes",
        committed && !holderA.isAlive() && !holderB.isAlive(), "committed=" + committed);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("b2: fresh both-held commit visible",
        Long.valueOf(10L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /**
   * A fresh pair commit with only the first lock held still commits once
   * the holder releases (first-lock blocking fallback retained).
   */
  private static void freshCommitFirstHeldCompletes() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    CountDownLatch held = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Thread holder =
        new Thread(
            () -> {
              a.commitLock.lock();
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
                a.commitLock.unlock();
              }
            });
    holder.setDaemon(true);
    holder.start();
    if (!held.await(10, TimeUnit.SECONDS)) {
      check("b2: fresh first-held commit completes", false, "holder never took the lock");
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
    check("b2: fresh first-held commit completes",
        committed && !holder.isAlive(), "committed=" + committed);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    check("b2: fresh first-held commit visible",
        Long.valueOf(10L).equals(va) && Long.valueOf(20L).equals(vb)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "a=" + va + " b=" + vb);
  }

  /** A parked retry is woken by a 2-TVar commit draining its watch. */
  private static void retryParksThenWakes() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(a);
    check("b2: retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 7L);
    check("b2: funding commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "funding commit failed");
    check("b2: waiter edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    check("b2: funded value visible",
        Long.valueOf(7L).equals(v) && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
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
    check("b2: orelse picks live branch", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    StmTxn q = new StmTxn(trace);
    Object v = q.read(published);
    check("b2: orelse published value",
        Integer.valueOf(2).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Traced 2-TVar commits ride the general path, unaffected by the probe. */
  private static void tracedTwoVarCommits() {
    List<String> trace = new ArrayList<>();
    TVar a = new TVar(1L, trace);
    TVar b = new TVar(2L, trace);
    StmTxn txn = new StmTxn(trace);
    txn.read(a);
    txn.read(b);
    txn.write(a, 10L);
    txn.write(b, 20L);
    boolean committed = txn.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b2: traced 2tvar commits", committed, "traced commit failed");
    check("b2: traced commit notes",
        trace.contains("stm-commit") && trace.contains("stm-write"), trace.toString());
  }

  // ------------------------------------------------------------ - negative

  /**
   * A stale pair commit aborts with zero partial publish and releases no
   * locks (it never takes any on the fused-probe path).
   */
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
    check("b2: stale pair aborts",
        winnerCommitted && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("b2: stale pair publishes nothing",
        Long.valueOf(100L).equals(va) && Long.valueOf(200L).equals(vb) && qOk,
        "a=" + va + " b=" + vb);
    check("b2: stale pair retains no locks",
        !a.commitLock.isLocked() && !b.commitLock.isLocked(), "lock retained");
  }

  /**
   * A stale pair commit with both locks held elsewhere returns ABORTED
   * promptly: it never waits for the holders (fused probe fires first),
   * publishes nothing, and the holders release undisturbed.
   */
  private static void stalePairBothHeldAbortsPromptly() throws Exception {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 10L);
    stale.write(b, 20L);
    // Invalidate after the stale log was taken.
    StmTxn winner = new StmTxn(StmTxn.NO_TRACE);
    winner.read(a);
    winner.write(a, 100L);
    if (winner.finish(null, false) != StmTxn.Outcome.COMMITTED) {
      check("b2: stale both-held aborts promptly", false, "winner failed");
      return;
    }
    CountDownLatch held = new CountDownLatch(2);
    CountDownLatch release = new CountDownLatch(1);
    Thread holderA =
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
    Thread holderB =
        new Thread(
            () -> {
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
    holderA.setDaemon(true);
    holderB.setDaemon(true);
    holderA.start();
    holderB.start();
    if (!held.await(10, TimeUnit.SECONDS)) {
      check("b2: stale both-held aborts promptly", false, "holders never took the locks");
      return;
    }
    StmTxn.Outcome[] out = new StmTxn.Outcome[1];
    boolean[] done = new boolean[1];
    Thread committer =
        new Thread(
            () -> {
              out[0] = stale.finish(null, false);
              done[0] = true;
            });
    committer.setDaemon(true);
    committer.start();
    // The fused probe aborts without touching either lock: the committer
    // is done while both holders still hold.
    committer.join(10_000);
    boolean prompt = done[0];
    release.countDown();
    holderA.join(10_000);
    holderB.join(10_000);
    check("b2: stale both-held aborts promptly",
        prompt && out[0] == StmTxn.Outcome.ABORTED, "done=" + done[0] + " out=" + out[0]);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean qOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b2: stale both-held publishes nothing",
        Long.valueOf(100L).equals(va) && Long.valueOf(2L).equals(vb) && qOk,
        "a=" + va + " b=" + vb);
    check("b2: stale both-held retains no locks",
        !holderA.isAlive() && !holderB.isAlive()
            && !a.commitLock.isLocked() && !b.commitLock.isLocked(),
        "lock retained");
  }

  /** A stale abort leaves versions usable: a fresh retry commits. */
  private static void staleAbortThenFreshCommits() {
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
    if (winner.finish(null, false) != StmTxn.Outcome.COMMITTED) {
      check("b2: fresh retry after stale abort commits", false, "winner failed");
      return;
    }
    if (stale.finish(null, false) != StmTxn.Outcome.ABORTED) {
      check("b2: fresh retry after stale abort commits", false, "stale did not abort");
      return;
    }
    StmTxn retry = new StmTxn(StmTxn.NO_TRACE);
    long va = (Long) retry.read(a);
    long vb = (Long) retry.read(b);
    retry.write(a, va + 1);
    retry.write(b, vb + 1);
    boolean committed = retry.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rb = q.read(b);
    boolean qOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("b2: fresh retry after stale abort commits",
        committed && Long.valueOf(101L).equals(ra) && Long.valueOf(201L).equals(rb) && qOk,
        "a=" + ra + " b=" + rb);
  }

  /** Empty-read-set retry aborts rather than parking forever (M9). */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.requestRetry();
    check("b2: empty retry aborts",
        txn.finish(fiber(), true) == StmTxn.Outcome.ABORTED, "empty retry parked");
  }

  /** Committed versions increase monotonically (probe premise). */
  private static void versionsIncreaseMonotonically() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    long prev = 1L;
    boolean ok = true;
    for (int k = 0; k < 8; k++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      txn.read(a);
      txn.write(a, (long) k);
      if (txn.finish(null, false) != StmTxn.Outcome.COMMITTED) {
        ok = false;
        break;
      }
      if (a.version() != prev + 1) {
        ok = false;
        break;
      }
      prev = a.version();
    }
    check("b2: versions increase monotonically", ok, "version=" + a.version());
  }

  public static void main(String[] args) throws Exception {
    singleTransferCommits();
    contendedRingConserves();
    oppositeOrderNeverDeadlocks();
    freshCommitBothLocksHeldCompletes();
    freshCommitFirstHeldCompletes();
    retryParksThenWakes();
    orElsePicksLiveBranch();
    tracedTwoVarCommits();
    stalePairAbortsClean();
    stalePairBothHeldAbortsPromptly();
    staleAbortThenFreshCommits();
    emptyRetryAborts();
    versionsIncreaseMonotonically();
    if (!FAILURES.isEmpty()) {
      System.out.println("stm-contended-bank-opt-b2-cases FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-contended-bank-opt-b2-cases " + passed);
  }
}
