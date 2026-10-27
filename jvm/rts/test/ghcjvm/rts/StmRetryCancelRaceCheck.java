// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * D-028 lane-E residual: async-cancel vs concurrent commit-wake interleaving.
 *
 * <p>Fiber parks on reads [a, b] (group OPEN); a commit writes {@code a}
 * (drains watches, claims the group via {@link TVar#collectRetryWakesSeam}
 * with a hook, defers post) raced against an async cancel of the same fiber
 * ({@code cancelWatches}/{@code clearWatchesOnWake} group pre-cancel).
 * Deterministic, single-threaded, ordered via the seam hook; pre-existing
 * seams only, no new production hooks. The sibling {@code StmMultiTVarRetryCheck}
 * never orders a cancel through {@code afterSuccessfulClaim}; this lane pins
 * exactly that boundary.
 *
 * <p>Independent oracle (pinned wake-set model, asserted against trace markers
 * and the seam outputs — never against production internals):
 *
 * <ul>
 *   <li>a write to any read TVar wakes the retry exactly once;
 *   <li>a won cancel suppresses the wake (claim loses, hook never fires);
 *   <li>cancel-after-claim never unposts (pending wake survives, posts once);
 *   <li>no loss, no duplication, no wake-after-cancel-executed.
 * </ul>
 *
 * <p>Verdict from the trace: the protocol holds in every deterministic order
 * the seam allows (cancel before claim loses the claim; cancel inside the
 * claim section loses {@code tryCancel} against {@code WAKE_CLAIMED} while the
 * canonical edge survives; cancel after claim/cleanup/post finds empty tokens
 * and cannot retract the pending wake; a repeat collect claims nothing). No
 * production change — this check is the closing regression.
 */
public final class StmRetryCancelRaceCheck {
  private StmRetryCancelRaceCheck() {}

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
    for (String s : t) {
      if ("stm-wake".equals(s)) {
        n++;
      }
    }
    return n;
  }

  /** Park {@code f} on reads [a, b] (read order fixes the canonical first edge). */
  private static StmTxn.Outcome parkAB(Fiber f, TVar a, TVar b, List<String> t) {
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.read(b);
    return txn.finish(f, true);
  }

  /** Drain a single write of {@code v} into {@code tv} without waking. */
  private static boolean drainWrite(TVar tv, Object v, List<TVar.Watch> deferred) {
    tv.commitLock.lock();
    try {
      return tv.applyWriteLocked(tv.snapshot().version, v, deferred);
    } finally {
      tv.commitLock.unlock();
    }
  }

  /**
   * Cancel wins the race: drain, then cancel, then collect with a hook. The
   * CANCELLED group must claim nothing: hook never fires, no pending wake, no
   * trace wake — including for a later write to the other read TVar.
   */
  private static void cancelBeforeClaimSuppressesWake() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("rcr-pre-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    check("rcr-pre-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
    List<TVar.Watch> deferred = new ArrayList<>();
    check("rcr-pre-drained", drainWrite(a, 1, deferred) && deferred.size() == 1,
        "n=" + deferred.size());
    Stm.cancel(f);
    check("rcr-pre-cancelled",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
    int[] hookRan = {0};
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakesSeam(deferred, pending, () -> hookRan[0]++);
    check("rcr-pre-hook-suppressed", hookRan[0] == 0, "hookRan=" + hookRan[0]);
    check("rcr-pre-no-claim", pending.isEmpty(), "n=" + pending.size());
    TVar.postRetryWakes(pending, t);
    check("rcr-pre-no-wake", wakeCount(t) == 0, t.toString());
    s.caps.get(0).drainInbox();
    check("rcr-pre-still-ready",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state);
    // A later write to the other read TVar wakes nothing: no watches remain.
    Fiber w = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.write(b, 2);
    check("rcr-pre-late-commit", txn.finish(w, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check("rcr-pre-late-no-wake", wakeCount(t) == 0, t.toString());
  }

  /**
   * Claim wins with the cancel ordered inside the claim section: the hook runs
   * exactly once and cancels the fiber, but {@code tryCancel} loses against
   * the {@code WAKE_CLAIMED} group, so the claimed wake still posts exactly
   * once and a repeat collect posts nothing more.
   */
  private static void cancelInsideClaimLoses() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("rcr-in-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    List<TVar.Watch> deferred = new ArrayList<>();
    check("rcr-in-drained", drainWrite(a, 1, deferred) && deferred.size() == 1,
        "n=" + deferred.size());
    int[] hookRan = {0};
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakesSeam(deferred, pending, () -> {
      hookRan[0]++;
      Stm.cancel(f);
    });
    check("rcr-in-hook-once", hookRan[0] == 1, "hookRan=" + hookRan[0]);
    check("rcr-in-one-claim",
        pending.size() == 1 && pending.get(0).target() == f,
        "n=" + pending.size());
    TVar.postRetryWakes(pending, t);
    check("rcr-in-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check("rcr-in-ready",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
    // Repeat collect: the claimed group claims nothing more.
    List<MessageWakeup> again = new ArrayList<>();
    TVar.collectRetryWakesSeam(deferred, again, () -> hookRan[0]++);
    TVar.postRetryWakes(again, t);
    check("rcr-in-no-dup",
        again.isEmpty() && hookRan[0] == 1 && wakeCount(t) == 1,
        "again=" + again.size() + " hookRan=" + hookRan[0] + " " + t);
  }

  /**
   * Cancel after claim (and again after post) never unposts: the pending wake
   * survives every late cancel and posts exactly once.
   */
  private static void cancelAfterClaimNeverUnposts() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("rcr-post-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    List<TVar.Watch> deferred = new ArrayList<>();
    check("rcr-post-drained", drainWrite(a, 1, deferred) && deferred.size() == 1,
        "n=" + deferred.size());
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakes(deferred, pending);
    check("rcr-post-claimed",
        pending.size() == 1 && pending.get(0).target() == f,
        "n=" + pending.size());
    // Late cancel: must not retract the claimed wake.
    Stm.cancel(f);
    check("rcr-post-cancelled", f.state == FiberState.READY, "state=" + f.state);
    TVar.postRetryWakes(pending, t);
    check("rcr-post-one-wake", wakeCount(t) == 1, t.toString());
    // Cancel after delivery is likewise harmless.
    Stm.cancel(f);
    s.caps.get(0).drainInbox();
    check("rcr-post-ready",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state);
    check("rcr-post-still-one-wake", wakeCount(t) == 1, t.toString());
  }

  public static void main(String[] args) {
    cancelBeforeClaimSuppressesWake();
    cancelInsideClaimLoses();
    cancelAfterClaimNeverUnposts();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-retry-cancel-race-cases " + passed);
  }
}
