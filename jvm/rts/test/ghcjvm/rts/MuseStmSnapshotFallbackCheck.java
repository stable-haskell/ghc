// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * D007 bounded snapshot fallback: {@link TVar#snapshotSeam} attempts a finite
 * prefix of the value/version/value acquire triple, then falls back to a
 * single coherent read under this TVar's {@link TVar#commitLock commitLock}.
 *
 * <p>Deterministic controls only, no sleeps for correctness. The churn legs
 * race a bounded series of versioned commits against main-thread snapshots;
 * every assertion is schedule-independent (snapshot membership in the
 * published pair set, one-shot callback counts, lock-freedom of callbacks),
 * so no leg depends on timing. Joins are bounded only as a liveness
 * backstop, never as a correctness signal.
 *
 * <p>Source-only check (host hold: EXECUTION UNRUN). Uses only pre-existing
 * seams ({@link TVar}, {@link StmTxn}, {@link Stm}, {@link Scheduler}); no
 * new production hooks. Reuses the protected R-5 oracle
 * ({@link StmCheck#runR5SnapshotSerializability}) without modifying it.
 */
public final class MuseStmSnapshotFallbackCheck {
  private MuseStmSnapshotFallbackCheck() {}

  /** Bounded churn commits per leg; small enough to stay fast, large enough to overlap. */
  private static final int CHURN_COMMITS = 200;

  /** Main-thread snapshots per churn run (leg b). */
  private static final int CHURN_SNAPSHOTS = 400;

  /** Join cap per churn thread: liveness backstop only, not a correctness signal. */
  private static final long JOIN_SECONDS = 30;

  private static final List<String> FAILURES = Collections.synchronizedList(new ArrayList<>());
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    noChurnControl();
    coherentUnderChurn();
    seamOneShotAndLockFree();
    r5Oracle();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("snapshot-fallback-cases " + passed);
  }

  /**
   * (a) No-churn control: a fresh TVar snapshots to exactly (version 1, initial).
   * Deterministic: no threads involved.
   */
  private static void noChurnControl() {
    List<String> trace = new ArrayList<>();
    Object initial = new String("snap-init-a");
    TVar tv = Stm.newTVar(initial, trace);
    TVar.Snapshot snap = tv.snapshot();
    check("snapshot-fallback-no-churn", snap.version == 1L && snap.value == initial,
        "version=" + snap.version + " value=" + snap.value);
  }

  /** Single-commit writer used by the churn legs; records any non-commit outcome. */
  private static StmTxn.Outcome commitWrite(Fiber fiber, TVar tv, Object value, List<String> trace) {
    StmTxn txn = new StmTxn(trace);
    txn.write(tv, value);
    return txn.finish(fiber, false);
  }

  private static boolean joinBounded(Thread thread, String detail) throws InterruptedException {
    thread.join(TimeUnit.SECONDS.toMillis(JOIN_SECONDS));
    boolean done = !thread.isAlive();
    check("snapshot-fallback-" + detail + "-joined", done, "churn thread still alive");
    return done;
  }

  /** True when every observed snapshot is a published (version, value) pair. */
  private static boolean allMember(List<TVar.Snapshot> observed, Object[] published) {
    for (TVar.Snapshot s : observed) {
      if (s.version < 1L || s.version > published.length) {
        return false;
      }
      if (s.value != published[(int) s.version - 1]) {
        return false;
      }
    }
    return true;
  }

  /**
   * (b) Coherence under concurrent commits: a churn thread commits a bounded
   * number of distinct versioned values while the main thread snapshots.
   * Schedule-independent: each snapshot must be a member of the published
   * pair set (initial plus every commit), whatever the interleaving.
   */
  private static void coherentUnderChurn() throws InterruptedException {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    Object[] published = new Object[CHURN_COMMITS + 1];
    published[0] = new String("snap-init-b");
    for (int k = 1; k <= CHURN_COMMITS; k++) {
      published[k] = new String("snap-v" + k);
    }
    TVar tv = Stm.newTVar(published[0], trace);
    Scheduler scheduler = new Scheduler(1);
    Fiber churnFiber = scheduler.newFiber(0);
    AtomicInteger aborted = new AtomicInteger(0);
    Thread churn =
        new Thread(
            () -> {
              for (int k = 1; k <= CHURN_COMMITS; k++) {
                if (commitWrite(churnFiber, tv, published[k], trace) != StmTxn.Outcome.COMMITTED) {
                  aborted.incrementAndGet();
                }
              }
            },
            "snapshot-fallback-churn");
    churn.start();
    List<TVar.Snapshot> observed = new ArrayList<>(CHURN_SNAPSHOTS);
    for (int i = 0; i < CHURN_SNAPSHOTS; i++) {
      observed.add(tv.snapshot());
    }
    if (!joinBounded(churn, "churn")) {
      return;
    }
    check("snapshot-fallback-churn-committed", aborted.get() == 0, "aborted=" + aborted.get());
    check("snapshot-fallback-coherent", allMember(observed, published),
        "observed=" + observed.size() + " snapshots");
  }

  /**
   * (c)+(d) One-shot seam callbacks during churn, run lock-free: a single
   * {@code snapshotSeam} call races the churn thread with counting callbacks
   * that also record whether this thread ever held the TVar's commitLock.
   * Each callback runs at most once (one-shot); neither ever observes the
   * fallback lock held (the fallback path invokes no callbacks); and the
   * returned snapshot stays coherent. All three assertions hold in every
   * schedule, including schedules where no callback fires.
   */
  private static void seamOneShotAndLockFree() throws InterruptedException {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    Object[] published = new Object[CHURN_COMMITS + 1];
    published[0] = new String("snap-init-cd");
    for (int k = 1; k <= CHURN_COMMITS; k++) {
      published[k] = new String("snap-cd" + k);
    }
    TVar tv = Stm.newTVar(published[0], trace);
    Scheduler scheduler = new Scheduler(1);
    Fiber churnFiber = scheduler.newFiber(0);
    Thread churn =
        new Thread(
            () -> {
              for (int k = 1; k <= CHURN_COMMITS; k++) {
                commitWrite(churnFiber, tv, published[k], trace);
              }
            },
            "snapshot-fallback-seam-churn");
    AtomicInteger afterCount = new AtomicInteger(0);
    AtomicInteger retryCount = new AtomicInteger(0);
    AtomicBoolean callbackSawLock = new AtomicBoolean(false);
    churn.start();
    TVar.Snapshot snap =
        tv.snapshotSeam(
            () -> {
              afterCount.incrementAndGet();
              if (tv.commitLock.isHeldByCurrentThread()) {
                callbackSawLock.set(true);
              }
            },
            () -> {
              retryCount.incrementAndGet();
              if (tv.commitLock.isHeldByCurrentThread()) {
                callbackSawLock.set(true);
              }
            });
    List<TVar.Snapshot> observed = new ArrayList<>(1);
    observed.add(snap);
    if (!joinBounded(churn, "seam-churn")) {
      return;
    }
    check("snapshot-fallback-seam-one-shot",
        afterCount.get() <= 1 && retryCount.get() <= 1,
        "after=" + afterCount.get() + " retry=" + retryCount.get());
    check("snapshot-fallback-seam-lock-free", !callbackSawLock.get(),
        "seam callback ran under commitLock");
    check("snapshot-fallback-seam-coherent", allMember(observed, published),
        "version=" + snap.version + " value=" + snap.value);
  }

  /**
   * (e) Reuse the protected R-5 oracle unchanged: its seam callbacks commit
   * under the seam, which also proves no deadlock from a
   * callback-under-fallback-lock inversion (callbacks never run under the
   * fallback lock, so their commits cannot nest inside it).
   */
  private static void r5Oracle() {
    boolean ok = StmCheck.runR5SnapshotSerializability();
    check("snapshot-fallback-r5-oracle", ok, "R-5 serializability violated");
  }
}
