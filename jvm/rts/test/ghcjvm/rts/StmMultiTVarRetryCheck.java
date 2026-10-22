// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * D-028 family regression: multi-TVar retry must not drop (or duplicate) the
 * wake.
 *
 * <p>Source-only check (host hold: EXECUTION UNRUN). Deterministic,
 * single-threaded, isolated per case (fresh scheduler, trace, and TVars).
 * Uses only pre-existing seams: {@link StmTxn}, {@link TVar}, {@link Stm},
 * {@link Scheduler}, {@link MessageWakeup}, {@link RootSnapshot}. No new
 * mutable production test hooks.
 */
public final class StmMultiTVarRetryCheck {
  private StmMultiTVarRetryCheck() {}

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

  private static StmTxn.Outcome commitWrite(Fiber w, TVar tv, Object v, List<String> t) {
    StmTxn txn = new StmTxn(t);
    txn.write(tv, v);
    return txn.finish(w, false);
  }

  /** Non-last write of [a, b] must wake the retry (D-028 drop). */
  private static void writeFirstWakes() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-write-a-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    check("mtr-write-a-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
    Fiber w = s.newFiber(0);
    check(
        "mtr-write-a-commit",
        commitWrite(w, a, 1, t) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check("mtr-write-a-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check(
        "mtr-write-a-ready",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
  }

  /** Last-write control: must keep waking. */
  private static void writeLastWakes() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-write-b-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Fiber w = s.newFiber(0);
    check(
        "mtr-write-b-commit",
        commitWrite(w, b, 1, t) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check("mtr-write-b-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check(
        "mtr-write-b-ready",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
  }

  /** One commit writing both TVars must post exactly one wake. */
  private static void bothWritesOneWake() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-both-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Fiber w = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.write(a, 1);
    txn.write(b, 2);
    check("mtr-both-commit", txn.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("mtr-both-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check("mtr-both-ready", f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state);
    s.caps.get(0).drainInbox();
    check("mtr-both-still-one-wake", wakeCount(t) == 1, t.toString());
  }

  /** Deferred drain of both watchers before any owner apply: exactly one wake. */
  private static void deferredBeforeApplyOneWake() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-deferred-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    boolean appliedA;
    try {
      appliedA = a.applyWriteLocked(a.snapshot().version, 1, deferred);
    } finally {
      a.commitLock.unlock();
    }
    b.commitLock.lock();
    boolean appliedB;
    try {
      appliedB = b.applyWriteLocked(b.snapshot().version, 2, deferred);
    } finally {
      b.commitLock.unlock();
    }
    check("mtr-deferred-drained", appliedA && appliedB && deferred.size() == 2,
        "a=" + appliedA + " b=" + appliedB + " n=" + deferred.size());
    TVar.wakeDeferred(deferred, t);
    check("mtr-deferred-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check("mtr-deferred-ready", f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state);
  }

  /** Cancel before any write: no wake may follow. */
  private static void cancelBeforeWriteNoWake() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-cancel-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Stm.cancel(f);
    check(
        "mtr-cancel-detached",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state);
    Fiber w = s.newFiber(0);
    check(
        "mtr-cancel-commit",
        commitWrite(w, a, 1, t) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check("mtr-cancel-no-wake", wakeCount(t) == 0, t.toString());
    s.caps.get(0).drainInbox();
    check("mtr-cancel-still-ready", f.state == FiberState.READY, "state=" + f.state);
  }

  /**
   * Coordinated cancel-vs-write: the write drains (deferred node leaves the
   * queue) before cancel runs, and the wake step runs after cancel. No wake
   * may be posted for the dead retry.
   */
  private static void cancelVsWriteCoordinated() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-race-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    boolean applied;
    try {
      applied = a.applyWriteLocked(a.snapshot().version, 1, deferred);
    } finally {
      a.commitLock.unlock();
    }
    check("mtr-race-drained", applied && deferred.size() == 1, "n=" + deferred.size());
    Stm.cancel(f);
    check("mtr-race-cancelled", f.state == FiberState.READY, "state=" + f.state);
    TVar.wakeDeferred(deferred, t);
    check("mtr-race-no-wake", wakeCount(t) == 0, t.toString());
    s.caps.get(0).drainInbox();
    check("mtr-race-still-ready", f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state);
  }

  /** An old canonical token posted after a fresh retry must go stale. */
  private static void oldTokenStaleAfterFreshRetry() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-stale-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Object oldToken = f.waitToken;
    check("mtr-stale-token-set", oldToken != null, "token=" + oldToken);
    Fiber w = s.newFiber(0);
    commitWrite(w, b, 1, t);
    s.caps.get(0).drainInbox();
    check("mtr-stale-first-ready", f.state == FiberState.READY, "state=" + f.state);
    int[] entries = {0};
    StmTxn.Outcome[] reparked = {null};
    Code repark = new Code() {
      private final Info entry = Info.block(
          this, 0, Abi.RETURN_POINT, "<stm-multi-tvar-repark>", 0, 0, 0, 0);

      @Override
      public Info info(int label) {
        return entry;
      }

      @Override
      public int run(int label, Fiber current) {
        if (label != 0 || current != f || ++entries[0] != 1) {
          throw new AssertionError("fresh retry must have one owner entry");
        }
        check("mtr-stale-repark-entry-running", current.state == FiberState.RUNNING,
            "state=" + current.state);
        current.next = ContinueResume.frame();
        reparked[0] = parkAB(current, a, b, t);
        if (reparked[0] != StmTxn.Outcome.RETRY) {
          throw new AssertionError("fresh retry did not park: " + reparked[0]);
        }
        return Abi.BLOCK;
      }
    };
    f.next = repark.info(0);
    try {
      // The writer is already queued before the woken waiter. Enter through
      // Dispatcher so READY becomes RUNNING before TVar.link re-parks it.
      for (int step = 0; step < 2 && entries[0] == 0; step++) {
        s.stepCapability(0);
      }
      check("mtr-stale-repark-one-entry", entries[0] == 1, "entries=" + entries[0]);
      check("mtr-stale-repark", reparked[0] == StmTxn.Outcome.RETRY, "f=" + f.state);
      check("mtr-stale-repark-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
      check("mtr-stale-token-fresh", f.waitToken != null && f.waitToken != oldToken,
          "token=" + f.waitToken);
      s.postToOwner(f, new MessageWakeup(f, oldToken));
      s.caps.get(0).drainInbox();
      check(
          "mtr-stale-refused",
          f.state == FiberState.BLOCKED && f.waitToken != null,
          "state=" + f.state);
      commitWrite(w, b, 2, t);
      s.caps.get(0).drainInbox();
      check("mtr-stale-fresh-wakes", f.state == FiberState.READY, "state=" + f.state);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Claim/settle atomicity: collect (claim + settle, no post), then
   * cancel, then post/apply. The old gap let cancel poison a claimed
   * edge between claim and settle; now the claimed wake survives with
   * the canonical AWAKE and posts exactly once, and a second
   * collect-cancel-post round posts nothing more. Deterministic
   * single-threaded lock-in of the corrected order (the race itself
   * is closed by the atomic section, audited by lock coverage).
   */
  private static void claimSettleAtomicVsCancel() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-atomic-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Object canonical = f.waitToken;
    check("mtr-atomic-token", canonical != null, "token=" + canonical);
    List<TVar.Watch> deferred = new ArrayList<>();
    a.commitLock.lock();
    boolean applied;
    try {
      applied = a.applyWriteLocked(a.snapshot().version, 1, deferred);
    } finally {
      a.commitLock.unlock();
    }
    check("mtr-atomic-drained", applied && deferred.size() == 1, "n=" + deferred.size());
    // Claim + settle WITHOUT posting.
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakes(deferred, pending);
    check("mtr-atomic-collected", pending.size() == 1, "n=" + pending.size());
    check(
        "mtr-atomic-owner",
        !pending.isEmpty() && pending.get(0).target() == f,
        "pending=" + pending);
    check(
        "mtr-atomic-canonical-awake",
        canonical instanceof WaitEdge we && we.state() == WaitEdge.State.AWAKE,
        "token=" + canonical);
    // Cancel AFTER claim/settle: must not undo the claimed wake.
    Stm.cancel(f);
    check(
        "mtr-atomic-still-awake",
        canonical instanceof WaitEdge we2 && we2.state() == WaitEdge.State.AWAKE,
        "token=" + canonical);
    TVar.postRetryWakes(pending, t);
    check("mtr-atomic-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check(
        "mtr-atomic-ready",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state);
    // Second round posts nothing more: no duplicate wake.
    List<MessageWakeup> pending2 = new ArrayList<>();
    TVar.collectRetryWakes(deferred, pending2);
    Stm.cancel(f);
    TVar.postRetryWakes(pending2, t);
    check("mtr-atomic-no-dup", wakeCount(t) == 1, t.toString());
  }

  /**
   * Cancel-before-collect: park on [a, b] (canonical is a's edge),
   * drain the NON-CANONICAL sibling b into deferred WITHOUT
   * collecting, then cancel (removes queued canonical a and
   * pre-cancels the group), then collect the deferred b-node. The
   * CANCELLED group must claim nothing: no pending wake, canonical
   * CANCELLED, no wake posted. Honest order: cancel runs before
   * COLLECT, after the write/drain — the deferred group is genuinely
   * exercised, never an empty collect.
   */
  private static void cancelFirstThenCollectNoWake() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-cfirst-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Object canonical = f.waitToken;
    check("mtr-cfirst-token", canonical != null, "token=" + canonical);
    List<TVar.Watch> deferred = new ArrayList<>();
    b.commitLock.lock();
    boolean applied;
    try {
      applied = b.applyWriteLocked(b.snapshot().version, 1, deferred);
    } finally {
      b.commitLock.unlock();
    }
    check("mtr-cfirst-drained", applied && deferred.size() == 1, "n=" + deferred.size());
    Stm.cancel(f);
    check("mtr-cfirst-cancelled", f.state == FiberState.READY, "state=" + f.state);
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakes(deferred, pending);
    check("mtr-cfirst-no-claim", pending.isEmpty(), "n=" + pending.size());
    check(
        "mtr-cfirst-canonical-cancelled",
        canonical instanceof WaitEdge we && we.state() == WaitEdge.State.CANCELLED,
        "token=" + canonical);
    TVar.postRetryWakes(pending, t);
    check("mtr-cfirst-no-wake", wakeCount(t) == 0, t.toString());
  }

  /**
   * Both deferred orders post exactly one wake; repeated cleanup and a
   * duplicate collect post nothing more.
   */
  private static void deferredOrdersAndRepeatCleanup() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-ord-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    List<TVar.Watch> deferred = new ArrayList<>();
    b.commitLock.lock();
    boolean appliedB;
    try {
      appliedB = b.applyWriteLocked(b.snapshot().version, 2, deferred);
    } finally {
      b.commitLock.unlock();
    }
    a.commitLock.lock();
    boolean appliedA;
    try {
      appliedA = a.applyWriteLocked(a.snapshot().version, 1, deferred);
    } finally {
      a.commitLock.unlock();
    }
    check("mtr-ord-drained", appliedA && appliedB && deferred.size() == 2,
        "n=" + deferred.size());
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakes(deferred, pending);
    TVar.postRetryWakes(pending, t);
    check("mtr-ord-one-wake", wakeCount(t) == 1 && pending.size() == 1, t.toString());
    s.caps.get(0).drainInbox();
    check("mtr-ord-ready", f.state == FiberState.READY, "state=" + f.state);
    // Repeat cleanup and duplicate collect: nothing further posts.
    StmTxn.clearWatchesOnWake(f);
    List<MessageWakeup> again = new ArrayList<>();
    TVar.collectRetryWakes(deferred, again);
    TVar.postRetryWakes(again, t);
    check("mtr-ord-no-dup", again.isEmpty() && wakeCount(t) == 1, t.toString());
  }

  /** Pre-group (null-group) records still clean up through cancelWatch only. */
  private static void legacyNullGroupCleanup() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.STM_RETRY,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        a,
        f,
        4242L);
    a.watch(f, edge);
    f.stmWatchTokens = new ArrayList<>();
    f.stmWatchTokens.add(new StmTxn.StmWatch(a, 4242L));
    StmTxn.clearWatchesOnWake(f);
    check(
        "mtr-legacy-cleaned",
        f.stmWatchTokens.isEmpty() && edge.state() == WaitEdge.State.CANCELLED,
        "tokens=" + f.stmWatchTokens.size() + " edge=" + edge.state());
  }

  /** Per-TVar edges and RootSnapshot roots survive the group contract. */
  private static void edgesAndRootsPreserved() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("mtr-meta-park", parkAB(f, a, b, t) == StmTxn.Outcome.RETRY, "f=" + f.state);
    List<WaitEdge> ea = a.waitEdges();
    List<WaitEdge> eb = b.waitEdges();
    check("mtr-meta-edge-a", ea.size() == 1
        && ea.get(0).kind == WaitEdge.Kind.STM_RETRY
        && ea.get(0).edgeClass == WaitEdge.EdgeClass.RESOURCE_TO_WAITER
        && ea.get(0).resource == a
        && ea.get(0).waiter == f, ea.toString());
    check("mtr-meta-edge-b", eb.size() == 1
        && eb.get(0).kind == WaitEdge.Kind.STM_RETRY
        && eb.get(0).edgeClass == WaitEdge.EdgeClass.RESOURCE_TO_WAITER
        && eb.get(0).resource == b
        && eb.get(0).waiter == f, eb.toString());
    check("mtr-meta-canonical-first", f.waitToken == ea.get(0),
        "waitToken=" + f.waitToken + " edgeA=" + ea.get(0));
    check(
        "mtr-meta-watch-roots",
        f.stmWatchTokens != null && f.stmWatchTokens.size() == 2,
        "watches=" + f.stmWatchTokens);
    f.next = ContinueResume.frame();
    RootSnapshot snap = null;
    String snapDetail = "";
    try {
      snap = new RootSnapshot.Builder().addFiber(f).build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      snapDetail = String.valueOf(e.getMessage());
    }
    check("mtr-meta-snap-captured", snap != null, snapDetail);
    if (snap == null) {
      return;
    }
    RootSnapshot.FiberRoots roots = null;
    for (RootSnapshot.FiberRoots fr : snap.fibers()) {
      if (fr.fiberId == f.id) {
        roots = fr;
      }
    }
    check("mtr-meta-snap-fiber", roots != null, "id=" + f.id);
    check(
        "mtr-meta-snap-conditional",
        roots != null && roots.park == RootSnapshot.ParkClass.CONDITIONAL,
        "park=" + (roots == null ? "none" : roots.park));
    check(
        "mtr-meta-snap-watches",
        roots != null && roots.stmWatches.size() == 2,
        "watches=" + (roots == null ? "none" : roots.stmWatches));
    boolean hasA = false;
    boolean hasB = false;
    for (RootSnapshot.Wait wd : snap.waits()) {
      if (wd.resource == a) {
        hasA = true;
      }
      if (wd.resource == b) {
        hasB = true;
      }
    }
    check("mtr-meta-snap-waits", hasA && hasB, snap.waits().toString());
  }

  public static void main(String[] args) {
    writeFirstWakes();
    writeLastWakes();
    bothWritesOneWake();
    deferredBeforeApplyOneWake();
    cancelBeforeWriteNoWake();
    cancelVsWriteCoordinated();
    oldTokenStaleAfterFreshRetry();
    edgesAndRootsPreserved();
    claimSettleAtomicVsCancel();
    cancelFirstThenCollectNoWake();
    deferredOrdersAndRepeatCleanup();
    legacyNullGroupCleanup();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-multi-tvar-retry-cases " + passed);
  }
}
