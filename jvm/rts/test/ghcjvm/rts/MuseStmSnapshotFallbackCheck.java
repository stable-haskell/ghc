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
 * every assertion is schedule-independent (publish-order validity of each
 * snapshot, one-shot callback counts, lock-freedom of callbacks), so no leg
 * depends on timing. Joins are bounded only as a liveness backstop, never as
 * a correctness signal.
 *
 * <p>Publish-order contract (darwin-5 job-0062; ADR 0013 L1, StmCheck C3,
 * {@link TVar#snapshot}): the writer publishes payload before the version
 * bump, so a concurrent VALUE/VERSION/VALUE triple can observe the new
 * payload with the still-old version (old-ver/new-val) when it straddles the
 * two stores — {@link StmTxn} validation turns that case into a safe abort.
 * The reverse (new-ver/old-val) would commit stale data and is forbidden;
 * the triple provably excludes it (the closing read must observe the
 * published payload whenever the version read does). Exact (version, value)
 * pair membership is therefore NOT asserted for concurrently raced
 * snapshots: it is unobservable by design under the mandated writer order,
 * and the churn legs pin the publish-order direction instead, which still
 * fails closed on any genuine publication bug. Deterministic legs (no churn,
 * synthetic torn pairs, the retained R-5 oracle) pin exactness where the
 * schedule allows it.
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
    predicateRefusals();
    seamNoChurn();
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

  /**
   * Bounded retry-to-commit writer for the churn legs. A torn transaction
   * read (the accepted old-ver/new-val window) fails validation with ABORTED
   * without changing anything; production {@code atomically} retries exactly
   * this way. The loop asserts liveness (every value eventually commits, so
   * the published sequence stays exactly aligned), never zero tears.
   */
  private static StmTxn.Outcome commitWriteBounded(Fiber fiber, TVar tv, Object value, List<String> trace) {
    for (int attempt = 0; attempt < 100; attempt++) {
      StmTxn.Outcome outcome = commitWrite(fiber, tv, value, trace);
      if (outcome == StmTxn.Outcome.COMMITTED) {
        return outcome;
      }
    }
    return StmTxn.Outcome.ABORTED;
  }

  private static boolean joinBounded(Thread thread, String detail) throws InterruptedException {
    thread.join(TimeUnit.SECONDS.toMillis(JOIN_SECONDS));
    boolean done = !thread.isAlive();
    check("snapshot-fallback-" + detail + "-joined", done, "churn thread still alive");
    return done;
  }

  /**
   * Publish-order validity for one snapshot against the published sequence
   * (see the class contract note): the version is published, the value is a
   * published identity, and the value is not older than the version. The
   * accepted old-ver/new-val window (value slot at or after the version
   * slot) passes; the forbidden new-ver/old-val tear, an unknown value, and
   * an out-of-range version fail.
   */
  private static boolean publishOrderCoherent(TVar.Snapshot s, Object[] published) {
    if (s.version < 1L || s.version > published.length) {
      return false;
    }
    int slot = -1;
    for (int k = 0; k < published.length; k++) {
      if (s.value == published[k]) {
        slot = k;
        break;
      }
    }
    if (slot < 0) {
      return false;
    }
    return slot >= s.version - 1;
  }

  /** First publish-order violation for diagnostics (null when all valid). */
  private static String firstViolation(List<TVar.Snapshot> observed, Object[] published) {
    for (TVar.Snapshot s : observed) {
      if (publishOrderCoherent(s, published)) {
        continue;
      }
      int slot = -1;
      for (int k = 0; k < published.length; k++) {
        if (s.value == published[k]) {
          slot = k;
          break;
        }
      }
      String dir;
      if (s.version < 1L || s.version > published.length || slot < 0) {
        dir = "OUT-OF-RANGE-OR-UNKNOWN";
      } else if (slot < s.version - 1) {
        dir = "NEW-VER-OLD-VAL";
      } else {
        dir = "UNREACHABLE";
      }
      return "version=" + s.version + " valueSlot=" + slot + " dir=" + dir;
    }
    return null;
  }

  /**
   * (b) Coherence under concurrent commits: a churn thread commits a bounded
   * number of distinct versioned values while the main thread snapshots.
   * Schedule-independent: every snapshot satisfies the publish-order contract
   * (no new-ver/old-val tear in any interleaving), and every churn value
   * eventually commits, so the published sequence stays exactly aligned.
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
    AtomicInteger notCommitted = new AtomicInteger(0);
    Thread churn =
        new Thread(
            () -> {
              for (int k = 1; k <= CHURN_COMMITS; k++) {
                if (commitWriteBounded(churnFiber, tv, published[k], trace)
                    != StmTxn.Outcome.COMMITTED) {
                  notCommitted.incrementAndGet();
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
    check("snapshot-fallback-churn-committed", notCommitted.get() == 0,
        "uncommitted=" + notCommitted.get());
    String violation = firstViolation(observed, published);
    check("snapshot-fallback-coherent", violation == null,
        "observed=" + observed.size() + " snapshots first-violation=" + violation);
  }

  /**
   * (b-neg) The oracle still refuses the dangerous direction: synthetic torn
   * pairs prove the publish-order predicate fails closed on new-ver/old-val,
   * unknown values, and out-of-range versions, while accepting exact pairs
   * and the architecturally accepted old-ver/new-val window. Deterministic,
   * no threads: this is the anti-weakening proof for the churn predicate.
   */
  private static void predicateRefusals() {
    Object[] published = new Object[] {new String("p0"), new String("p1"), new String("p2")};
    check("snapshot-pred-exact-1",
        publishOrderCoherent(new TVar.Snapshot(1L, published[0]), published), "v1/p0 refused");
    check("snapshot-pred-exact-2",
        publishOrderCoherent(new TVar.Snapshot(2L, published[1]), published), "v2/p1 refused");
    check("snapshot-pred-exact-3",
        publishOrderCoherent(new TVar.Snapshot(3L, published[2]), published), "v3/p2 refused");
    check("snapshot-pred-accept-old-ver-new-val",
        publishOrderCoherent(new TVar.Snapshot(1L, published[2]), published),
        "accepted window refused");
    check("snapshot-pred-refuse-new-ver-old-val",
        !publishOrderCoherent(new TVar.Snapshot(3L, published[0]), published),
        "new-ver/old-val accepted");
    check("snapshot-pred-refuse-unknown-value",
        !publishOrderCoherent(new TVar.Snapshot(2L, new String("nope")), published),
        "unknown value accepted");
    check("snapshot-pred-refuse-version-low",
        !publishOrderCoherent(new TVar.Snapshot(0L, published[0]), published),
        "version 0 accepted");
    check("snapshot-pred-refuse-version-high",
        !publishOrderCoherent(new TVar.Snapshot(4L, published[2]), published),
        "version 4 accepted");
  }

  /**
   * (c)+(d) One-shot seam callbacks during churn, run lock-free: a single
   * {@code snapshotSeam} call races the churn thread with counting callbacks
   * that also record whether this thread ever held the TVar's commitLock.
   * Each callback runs at most once (one-shot); neither ever observes the
   * fallback lock held (the fallback path invokes no callbacks); and the
   * returned snapshot satisfies the publish-order contract (same direction as
   * leg (b): exact membership is unobservable by design for a raced snapshot).
   * All three assertions hold in every schedule, including schedules where no
   * callback fires.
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
                commitWriteBounded(churnFiber, tv, published[k], trace);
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
    String violation = firstViolation(observed, published);
    check("snapshot-fallback-seam-coherent", violation == null,
        "version=" + snap.version + " value=" + snap.value + " violation=" + violation);
  }

  /**
   * (c0) Deterministic no-churn seam control (positive leg): with no
   * contention the single {@code snapshotSeam} call runs the after-hook
   * exactly once, never the retry hook, never under the fallback lock, and
   * returns the exact (version 1, initial) pair.
   */
  private static void seamNoChurn() {
    List<String> trace = new ArrayList<>();
    Object initial = new String("snap-init-seam0");
    TVar tv = Stm.newTVar(initial, trace);
    AtomicInteger afterCount = new AtomicInteger(0);
    AtomicInteger retryCount = new AtomicInteger(0);
    AtomicBoolean callbackSawLock = new AtomicBoolean(false);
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
    check("snapshot-fallback-seam0-exact",
        snap.version == 1L && snap.value == initial,
        "version=" + snap.version + " value=" + snap.value);
    check("snapshot-fallback-seam0-one-shot",
        afterCount.get() == 1 && retryCount.get() == 0,
        "after=" + afterCount.get() + " retry=" + retryCount.get());
    check("snapshot-fallback-seam0-lock-free", !callbackSawLock.get(),
        "seam callback ran under commitLock");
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
