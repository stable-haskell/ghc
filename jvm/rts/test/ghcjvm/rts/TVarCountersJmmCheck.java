// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Deep JMM / retry-group / counter audit for the TVar commit-to-wake family
 * (lane rts-tvar-counters-jmm).
 *
 * <p>Verifies the contract of Note [TVar Commit-to-Wake Lock Order and
 * Watcher Census] in {@link TVar} end to end: the {@code commitLock ->
 * RtsLock -> edge} acquisition order, the VarHandle barrier table
 * (payload-before-version publication, acquire triples, volatile watcher
 * census, exactly-once CAS edge settlement), the group pre-cancel cancel
 * boundary, and the fail-closed {@link RtsCounters} gate. Deterministic and
 * single-threaded except for one bounded conservation hammer (guarded joins,
 * no unbounded spins); uses only pre-existing seams, no new production
 * hooks. No workload, symbol, or constant identity appears anywhere on
 * these paths (INV-QUAL-006).
 */
public final class TVarCountersJmmCheck {
  private TVarCountersJmmCheck() {}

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

  private static long wakeCount(List<String> t) {
    long n = 0;
    for (String e : t) {
      if ("stm-wake".equals(e)) {
        n++;
      }
    }
    return n;
  }

  /** Regression: a fresh cell carries no census and no live edges. */
  private static void freshCellClean() {
    TVar tv = new TVar(Integer.valueOf(0), StmTxn.NO_TRACE);
    check("tcj:census-fresh-empty", !tv.hasWatchers() && tv.waitEdges().isEmpty(),
        "hasWatchers=" + tv.hasWatchers() + " edges=" + tv.waitEdges().size());
    check("tcj:version-starts-one", tv.version() == 1L, "version=" + tv.version());
  }

  /** Regression: legacy link is visible in the census and pruned on cancel. */
  private static void watchCancelCensus() {
    Scheduler s = new Scheduler(1);
    TVar tv = new TVar(Integer.valueOf(0), StmTxn.NO_TRACE);
    Fiber f = s.newFiber(0);
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, f, 41L);
    tv.watch(f, edge);
    check("tcj:census-watch-visible", tv.hasWatchers(), "census lost the link");
    check("tcj:edges-watch-live",
        tv.waitEdges().size() == 1 && tv.waitEdges().get(0).resource == tv,
        "edges=" + tv.waitEdges());
    check("tcj:cancel-once-true", tv.cancelWatch(f, 41L), "first cancel refused");
    check("tcj:cancel-twice-false", !tv.cancelWatch(f, 41L), "double cancel accepted");
    check("tcj:cancel-prunes-edges",
        !tv.hasWatchers() && tv.waitEdges().isEmpty(), "residue after cancel");
  }

  /** Negative (-): unknown tokens never remove anything. */
  private static void cancelUnknownRefuses() {
    Scheduler s = new Scheduler(1);
    TVar tv = new TVar(Integer.valueOf(0), StmTxn.NO_TRACE);
    Fiber f = s.newFiber(0);
    check("tcj:cancel-unknown-false", !tv.cancelWatch(f, 999L), "phantom cancel accepted");
    check("tcj:cancel-unknown-clean", !tv.hasWatchers(), "phantom cancel dirtied census");
  }

  /** Regression: edge settlement is exactly once in both directions. */
  private static void edgeExactlyOnce() {
    Scheduler s = new Scheduler(1);
    TVar tv = new TVar(Integer.valueOf(0), StmTxn.NO_TRACE);
    Fiber f = s.newFiber(0);
    WaitEdge e1 = new WaitEdge(WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, f, 1L);
    check("tcj:edge-awake-once", e1.tryAwake(), "first awake refused");
    check("tcj:edge-awake-twice-false", !e1.tryAwake(), "second awake accepted");
    check("tcj:edge-cancel-after-awake-false", !e1.tryCancel(), "cancel beat awake");
    WaitEdge e2 = new WaitEdge(WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, f, 2L);
    check("tcj:edge-cancel-once", e2.tryCancel(), "first cancel refused");
    check("tcj:edge-awake-after-cancel-false", !e2.tryAwake(), "awake beat cancel");
    check("tcj:edge-cancel-twice-false", !e2.tryCancel(), "second cancel accepted");
    WaitEdge e3 = new WaitEdge(WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, f, 3L);
    synchronized (RtsLock.LOCK) {
      e3.awakeUnderLock();
    }
    check("tcj:edge-underlock-awake", e3.state() == WaitEdge.State.AWAKE,
        "state=" + e3.state());
    check("tcj:edge-underlock-terminal", !e3.tryCancel(), "cancel beat locked awake");
  }

  /** Regression (+/-): group claim/cancel races resolve exactly once. */
  private static void groupClaimCancel() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = new TVar(Integer.valueOf(0), StmTxn.NO_TRACE);
    WaitEdge canon = new WaitEdge(WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, f, 7L);
    StmRetryGroup g = new StmRetryGroup(f, canon);
    check("tcj:group-claim-once", g.tryClaimWake(), "first claim refused");
    check("tcj:group-claim-twice-false", !g.tryClaimWake(), "second claim accepted");
    check("tcj:group-cancel-after-claim-false", !g.tryCancel(), "cancel beat claim");
    check("tcj:group-claimed-not-cancelled", !g.isCancelled(), "claimed group reads cancelled");
    StmRetryGroup h = new StmRetryGroup(f, canon);
    check("tcj:group-cancel-first", h.tryCancel(), "first cancel refused");
    check("tcj:group-claim-after-cancel-false", !h.tryClaimWake(), "claim beat cancel");
    check("tcj:group-cancelled", h.isCancelled(), "cancelled group reads open");
    boolean npeFiber = false;
    try {
      new StmRetryGroup(null, canon);
    } catch (NullPointerException expected) {
      npeFiber = true;
    }
    check("tcj:group-null-fiber-npe", npeFiber, "null fiber accepted");
    boolean npeCanon = false;
    try {
      new StmRetryGroup(f, null);
    } catch (NullPointerException expected) {
      npeCanon = true;
    }
    check("tcj:group-null-canonical-npe", npeCanon, "null canonical accepted");
  }

  /** Park on reads [a, b] (read order fixes the canonical first edge). */
  private static StmTxn.Outcome parkAB(Fiber f, TVar a, TVar b, List<String> t) {
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.read(b);
    return txn.finish(f, true);
  }

  private static StmTxn.Outcome commitWrite(Fiber w, TVar tv, Object v, List<String> t) {
    StmTxn txn = new StmTxn(t);
    txn.write(tv, v);
    return txn.finish(w, false);
  }

  /** Positive (+): grouped park wakes exactly once with a clean census. */
  private static void groupedParkOneWakeClean() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("tcj:park-retry", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    check("tcj:park-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
    check("tcj:park-census-set", a.hasWatchers() && b.hasWatchers(), "park lost census");
    Fiber w = s.newFiber(0);
    check("tcj:park-commit", commitWrite(w, b, Integer.valueOf(1), t)
        == StmTxn.Outcome.COMMITTED, t.toString());
    check("tcj:park-one-wake", wakeCount(t) == 1, t.toString());
    check("tcj:park-version-pairs", a.version() == 1L && b.version() == 2L,
        "a=" + a.version() + " b=" + b.version());
    s.caps.get(0).drainInbox();
    check("tcj:park-ready",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
    check("tcj:park-census-clean", !a.hasWatchers() && !b.hasWatchers(), "watcher residue");
    check("tcj:park-edges-pruned", a.waitEdges().isEmpty() && b.waitEdges().isEmpty(),
        "a=" + a.waitEdges().size() + " b=" + b.waitEdges().size());
  }

  /** Negative (-): a cancelled park commits with no stale wake and no residue. */
  private static void cancelBeforeCommitNoWake() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("tcj:cancel-park-retry", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY,
        "f=" + f.state);
    StmTxn.cancelWatches(f);
    check("tcj:cancel-unparks",
        f.state == FiberState.READY && f.waitToken == null, "state=" + f.state);
    Fiber w = s.newFiber(0);
    check("tcj:cancel-commit", commitWrite(w, a, Integer.valueOf(5), t)
        == StmTxn.Outcome.COMMITTED, t.toString());
    check("tcj:cancel-no-stale-wake", wakeCount(t) == 0, t.toString());
    check("tcj:cancel-census-clean", !a.hasWatchers() && !b.hasWatchers(), "residue");
    check("tcj:cancel-edges-clean", a.waitEdges().isEmpty() && b.waitEdges().isEmpty(),
        "edge residue");
  }

  /** Positive (+): a fresh generation after cancel wakes exactly once. */
  private static void reparkGenerationOneWake() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("tcj:repark-first", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    StmTxn.cancelWatches(f);
    check("tcj:repark-second", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY,
        "f=" + f.state);
    Fiber w = s.newFiber(0);
    check("tcj:repark-commit", commitWrite(w, a, Integer.valueOf(9), t)
        == StmTxn.Outcome.COMMITTED, t.toString());
    check("tcj:repark-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check("tcj:repark-ready-clean",
        f.state == FiberState.READY && !a.hasWatchers() && !b.hasWatchers()
            && a.waitEdges().isEmpty() && b.waitEdges().isEmpty(),
        "state=" + f.state + " t=" + t);
  }

  /** Regression: the unwatched locked fast path needs no deferred list. */
  private static void unwatchedApplyNullDeferred() {
    TVar u = new TVar(Long.valueOf(0L), StmTxn.NO_TRACE);
    check("tcj:unwatched-apply-true", u.applyWriteLocked(u.version(), Long.valueOf(1L), null),
        "fast path refused");
    TVar.Snapshot snap = u.snapshot();
    check("tcj:unwatched-pair-coherent",
        snap.version == 2L && Long.valueOf(1L).equals(snap.value)
            && snap.value == u.readRaw() && snap.version == u.version(),
        "v=" + snap.version + " val=" + snap.value);
  }

  /** Regression: snapshot pairs track the committed version sequence. */
  private static void snapshotVersionPairs() {
    TVar v = new TVar(Long.valueOf(10L), StmTxn.NO_TRACE);
    for (long i = 1; i <= 3; i++) {
      boolean ok = v.applyWriteLocked(v.version(), Long.valueOf(10L + i), null);
      if (!ok) {
        check("tcj:snapshot-seq-apply", false, "apply " + i + " refused");
        return;
      }
    }
    TVar.Snapshot snap = v.snapshot();
    check("tcj:snapshot-seq-version", snap.version == 4L, "v=" + snap.version);
    check("tcj:snapshot-seq-value", Long.valueOf(13L).equals(snap.value), "val=" + snap.value);
  }

  /**
   * Positive (+): one-shot seam hooks observe the historical timing and the
   * returned pair stays coherent (never torn new-version/old-value).
   */
  private static void seamHooksOnceCoherent() {
    TVar c = new TVar("v0", StmTxn.NO_TRACE);
    int[] runs = new int[2];
    TVar.Snapshot snap = c.snapshotSeam(
        () -> {
          runs[0]++;
          c.applyWriteLocked(c.version(), "v1", null);
        },
        () -> runs[1]++);
    check("tcj:seam-first-hook-once", runs[0] == 1, "runs=" + runs[0]);
    check("tcj:seam-retry-hook-once", runs[1] == 1, "runs=" + runs[1]);
    check("tcj:seam-pair-coherent",
        snap.version == c.version() && snap.value == c.readRaw()
            && "v1".equals(snap.value) && snap.version == 2L,
        "v=" + snap.version + " val=" + snap.value);
  }

  /**
   * Counters: structural shape plus the fail-closed gate, then the live
   * JSON line the triad parses in enabled and disabled modes.
   */
  private static void countersShapeAndGate() {
    String json = RtsCounters.reportJson();
    String[] keys = {
        "throwToDirect", "throwToMaskedSlot", "throwToSlowBlocked",
        "throwToSlowDelivered", "throwToDead", "fiberPark", "fiberWake",
        "carrierPoolHit", "carrierPoolMiss", "syncHandlerTransfer",
        "syncPapFallback", "stmRootStarted", "stmFlatCommit",
        "stmGeneralCommit", "stmConflictRetry", "stmRetryPark", "stmAbort",
        "stmDirectCommit", "blackholeClaim", "updateFramePush"};
    check("tcj:counters-json-braces",
        json.startsWith("{") && json.endsWith("}"), json);
    boolean ordered = true;
    int at = -1;
    for (String k : keys) {
      int next = json.indexOf("\"" + k + "\":", at + 1);
      if (next <= at) {
        ordered = false;
        break;
      }
      at = next;
    }
    check("tcj:counters-keys-ordered", ordered, json);
    check("tcj:counters-gate-consistent",
        RtsCounters.ENABLED
            == "true".equalsIgnoreCase(System.getProperty(RtsCounters.PROPERTY)),
        "ENABLED=" + RtsCounters.ENABLED);
    System.out.println("tcj:counters-json " + json);
  }

  /** Positive (+, enabled) / negative (-, disabled) counter movement. */
  private static void countersMoveOnlyWhenEnabled() {
    if (!RtsCounters.ENABLED) {
      String json = RtsCounters.reportJson();
      boolean zeros = json.contains("\"stmRootStarted\":0");
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      TVar a = Stm.newTVar(0, t);
      Fiber w = s.newFiber(0);
      commitWrite(w, a, Integer.valueOf(1), t);
      check("tcj:counters-disabled-silent",
          zeros && RtsCounters.reportJson().equals(json), RtsCounters.reportJson());
      return;
    }
    RtsCounters.resetForTest();
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    Fiber w = s.newFiber(0);
    // Root-start attribution fires on the pooled acquire path (the manual
    // `new StmTxn` constructor used elsewhere in this check is uncounted).
    StmTxn txn = StmTxn.acquire(w, t);
    txn.write(a, Integer.valueOf(1));
    check("tcj:counters-commit", txn.finish(w, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    String json = RtsCounters.reportJson();
    System.out.println("tcj:counters-json " + json);
    check("tcj:counters-root-bumped", json.contains("\"stmRootStarted\":1"), json);
    check("tcj:counters-flat-bumped", json.contains("\"stmFlatCommit\":1"), json);
  }

  /**
   * Positive (+): bounded conservation hammer over the shared commit path
   * (commitLock -> RtsLock nesting under contention; a lock-order inversion
   * would wedge a guarded join instead of passing silently).
   */
  private static void contendedConservation() throws InterruptedException {
    final Scheduler s = new Scheduler(1);
    final TVar counter = Stm.newTVar(Integer.valueOf(0), StmTxn.NO_TRACE);
    final int workers = 4;
    final int perWorker = 250;
    final CountDownLatch gate = new CountDownLatch(1);
    final AtomicReference<Throwable> err = new AtomicReference<>();
    List<Thread> threads = new ArrayList<>();
    for (int k = 0; k < workers; k++) {
      Thread t = new Thread(
          () -> {
            try {
              gate.await();
              Fiber self = s.newFiber(0);
              for (int i = 0; i < perWorker; i++) {
                for (int attempt = 0; ; attempt++) {
                  if (attempt >= 100_000) {
                    throw new AssertionError("increment never landed");
                  }
                  StmTxn txn = StmTxn.acquire(self, StmTxn.NO_TRACE);
                  int v = ((Integer) txn.read(counter)).intValue();
                  txn.write(counter, Integer.valueOf(v + 1));
                  if (txn.finish(self, false) == StmTxn.Outcome.COMMITTED) {
                    break;
                  }
                }
              }
            } catch (Throwable th) {
              err.compareAndSet(null, th);
            }
          },
          "tcj-counter-" + k);
      threads.add(t);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    boolean stuck = false;
    for (Thread t : threads) {
      t.join(60_000);
      if (t.isAlive()) {
        stuck = true;
      }
    }
    check("tcj:contended-no-stall", !stuck, "worker join timed out");
    check("tcj:contended-no-error", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    StmTxn probe = new StmTxn(StmTxn.NO_TRACE);
    Object sum = probe.read(counter);
    check("tcj:contended-sum-conserved",
        Integer.valueOf(workers * perWorker).equals(sum), "sum=" + sum);
  }

  public static void main(String[] args) throws InterruptedException {
    freshCellClean();
    watchCancelCensus();
    cancelUnknownRefuses();
    edgeExactlyOnce();
    groupClaimCancel();
    groupedParkOneWakeClean();
    cancelBeforeCommitNoWake();
    reparkGenerationOneWake();
    unwatchedApplyNullDeferred();
    snapshotVersionPairs();
    seamHooksOnceCoherent();
    countersShapeAndGate();
    countersMoveOnlyWhenEnabled();
    contendedConservation();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("tvar-counters-jmm-cases ok " + passed);
  }
}
