// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave 308 slot 07: STM retry watch-edge cleanup + fail-closed null guards.
 *
 * <p>Regression: the watch-less timeout park (empty read set,
 * {@code blockedOn instanceof StmRetryGroup}, no TVar watches) left its
 * canonical {@link WaitEdge} BLOCKED and its {@link StmRetryGroup} OPEN
 * forever on async cancel, because {@code clearWatchesOnWake} returns
 * early on an empty watch list and nothing else settled the group — a
 * zombie wait edge. {@code Stm.cancel(null)} likewise NPEd past its
 * half-written null guard.
 *
 * <p>Positive: a watched multi-TVar retry park still deregisters every
 * edge exactly once on cancel, and a wake-claimed group keeps its AWAKE
 * canonical edge across a late cancel. Negative: null waiter/kind edges
 * and null-parent/null-raised catchSTM entries refuse deterministically.
 *
 * <p>W308 follow-up (AsyncHarness.currentWaitInterruptible omission): the
 * same watch-less group park reported non-interruptible because it fell
 * through to the {@code stmWatchTokens} check, which is empty by
 * construction — masked-interruptible delivery was stranded even though
 * {@code Fiber.clearBlockForAsync} settles the shape REMOVED via
 * {@code Stm.cancel}. Regression leg drives actual delivery and cleanup
 * under MASKED_INTERRUPTIBLE; positives cover unmasked watch-less and
 * watched delivery with no lost watches; the negative leg proves a fully
 * masked (MASKED_UNINTERRUPTIBLE) fiber is left untouched and pending.
 */
public final class StmRetryW308Check {
  private StmRetryW308Check() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) {
      failures++;
    }
  }

  /** Regression: watch-less group park must settle on Stm.cancel. */
  private static void watchlessGroupSettlesOnCancel() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, 308L);
    StmRetryGroup group = new StmRetryGroup(f, edge);
    edge.resource = group;
    f.blockedOn = group;
    f.waitToken = edge;
    f.state = FiberState.BLOCKED;
    Stm.cancel(f);
    check(
        "reg-watchless-group-settles",
        group.isCancelled() && edge.state() == WaitEdge.State.CANCELLED,
        "cancelled=" + group.isCancelled() + " edge=" + edge.state());
    // Second cancel is a no-op: no double-settle, no throw.
    Stm.cancel(f);
    check(
        "reg-watchless-double-cancel",
        edge.state() == WaitEdge.State.CANCELLED,
        "edge=" + edge.state());
  }

  /** Park {@code f} exactly as the watch-less empty-read-set retry does. */
  private static Fiber parkWatchless(Scheduler s, long seq) {
    Fiber f = s.newFiber(0);
    if (f.asyncHarness == null) {
      f.asyncHarness = new AsyncHarness();
    }
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, seq);
    StmRetryGroup group = new StmRetryGroup(f, edge);
    edge.resource = group;
    f.blockedOn = group;
    f.waitToken = edge;
    f.state = FiberState.BLOCKED;
    return f;
  }

  /**
   * Regression: masked-interruptible delivery to a watch-less group park
   * must actually raise and settle group+edge+park (not just predicate-ok).
   */
  private static void maskedInterruptibleWatchlessDelivers() {
    Fiber f = parkWatchless(new Scheduler(1), 310L);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    StmRetryGroup group = (StmRetryGroup) f.blockedOn;
    WaitEdge edge = group.canonical();
    check("reg-mi-watchless-interruptible",
        AsyncHarness.currentWaitInterruptible(f) && AsyncHarness.maskAllows(f),
        "interruptible=" + AsyncHarness.currentWaitInterruptible(f)
            + " maskAllows=" + AsyncHarness.maskAllows(f));
    HsException ex = new HsException(HsException.USER, "w308-mi");
    f.asyncHarness.throwTo(f, ex, "w308-reg");
    check("reg-mi-watchless-deliverable", AsyncHarness.deliverable(f),
        "pending=" + f.pendingAsyncCount());
    int rc = f.asyncHarness.tryDeliver(f, "w308-reg");
    check("reg-mi-watchless-delivers", rc == Abi.RAISE && f.raised == ex,
        "rc=" + rc + " raised=" + (f.raised == ex));
    check("reg-mi-watchless-cleanup",
        group.isCancelled() && edge.state() == WaitEdge.State.CANCELLED
            && f.blockedOn == null && f.waitToken == null && f.state == FiberState.READY,
        "cancelled=" + group.isCancelled() + " edge=" + edge.state()
            + " blockedOn=" + f.blockedOn + " state=" + f.state);
  }

  /** Positive: unmasked watch-less delivery raises with the same cleanup. */
  private static void unmaskedWatchlessDelivers() {
    Fiber f = parkWatchless(new Scheduler(1), 311L);
    f.mask = Abi.UNMASKED;
    StmRetryGroup group = (StmRetryGroup) f.blockedOn;
    WaitEdge edge = group.canonical();
    HsException ex = new HsException(HsException.USER, "w308-unmasked");
    f.asyncHarness.throwTo(f, ex, "w308-pos");
    int rc = f.asyncHarness.tryDeliver(f, "w308-pos");
    check("pos-unmasked-watchless-delivers", rc == Abi.RAISE && f.raised == ex,
        "rc=" + rc + " raised=" + (f.raised == ex));
    check("pos-unmasked-watchless-cleanup",
        group.isCancelled() && edge.state() == WaitEdge.State.CANCELLED
            && f.blockedOn == null && f.waitToken == null && f.state == FiberState.READY,
        "cancelled=" + group.isCancelled() + " edge=" + edge.state()
            + " blockedOn=" + f.blockedOn + " state=" + f.state);
  }

  /** Positive: watched sibling park delivers under MI with no lost watches. */
  private static void watchedParkDeliversNoLostWatches() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    if (f.asyncHarness == null) {
      f.asyncHarness = new AsyncHarness();
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.read(b);
    boolean parked = txn.finish(f, true) == StmTxn.Outcome.RETRY;
    List<WaitEdge> edges = new ArrayList<>(a.waitEdges());
    edges.addAll(b.waitEdges());
    StmRetryGroup group =
        f.stmWatchTokens == null || f.stmWatchTokens.isEmpty() ? null : f.stmWatchTokens.get(0).group;
    HsException ex = new HsException(HsException.USER, "w308-watched");
    if (parked) {
      f.asyncHarness.throwTo(f, ex, "w308-pos-watched");
    }
    int rc = parked ? f.asyncHarness.tryDeliver(f, "w308-pos-watched") : -99;
    boolean settled = edges.stream().allMatch(e -> e.state() == WaitEdge.State.CANCELLED);
    check("pos-watched-delivers-cleanup",
        parked && rc == Abi.RAISE && f.raised == ex && settled
            && a.waitEdges().isEmpty() && b.waitEdges().isEmpty()
            && (f.stmWatchTokens == null || f.stmWatchTokens.isEmpty())
            && (group == null || group.isCancelled())
            && f.blockedOn == null && f.state == FiberState.READY,
        "parked=" + parked + " rc=" + rc + " settled=" + settled
            + " watches=" + (f.stmWatchTokens == null ? -1 : f.stmWatchTokens.size())
            + " blockedOn=" + f.blockedOn + " state=" + f.state);
  }

  /** Negative: fully masked watch-less park refuses delivery, stays pending. */
  private static void fullyMaskedWatchlessRefuses() {
    Fiber f = parkWatchless(new Scheduler(1), 312L);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    StmRetryGroup group = (StmRetryGroup) f.blockedOn;
    WaitEdge edge = group.canonical();
    HsException ex = new HsException(HsException.USER, "w308-mu");
    f.asyncHarness.throwTo(f, ex, "w308-neg");
    int rc = f.asyncHarness.tryDeliver(f, "w308-neg");
    check("neg-mu-watchless-refuses",
        rc == -1 && f.raised == null && !AsyncHarness.maskAllows(f)
            && !AsyncHarness.deliverable(f),
        "rc=" + rc + " raised=" + f.raised
            + " maskAllows=" + AsyncHarness.maskAllows(f));
    check("neg-mu-watchless-untouched",
        !group.isCancelled() && edge.state() == WaitEdge.State.BLOCKED
            && f.blockedOn == group && f.waitToken == edge
            && f.state == FiberState.BLOCKED && f.pendingAsyncCount() == 1,
        "cancelled=" + group.isCancelled() + " edge=" + edge.state()
            + " pending=" + f.pendingAsyncCount() + " state=" + f.state);
  }

  /** Regression: Stm.cancel(null) is a no-op, not an NPE. */
  private static void cancelNullIsNoop() {
    boolean ok = true;
    try {
      Stm.cancel(null);
    } catch (RuntimeException e) {
      ok = false;
    }
    check("reg-cancel-null-noop", ok, "threw");
  }

  /** Positive: watched park deregisters all edges exactly once on cancel. */
  private static void watchedParkDeregisters() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.read(b);
    check("pos-park", txn.finish(f, true) == StmTxn.Outcome.RETRY, "state=" + f.state);
    List<WaitEdge> edges = new ArrayList<>(a.waitEdges());
    edges.addAll(b.waitEdges());
    check("pos-park-edges", edges.size() == 2, "n=" + edges.size());
    Stm.cancel(f);
    boolean settled = edges.stream().allMatch(e -> e.state() == WaitEdge.State.CANCELLED);
    check("pos-cancel-settles", settled && a.waitEdges().isEmpty() && b.waitEdges().isEmpty(),
        "settled=" + settled + " a=" + a.waitEdges().size() + " b=" + b.waitEdges().size());
    check("pos-cancel-ready", f.state == FiberState.READY, "state=" + f.state);
  }

  /** Positive: a claimed wake survives a late cancel (no un-wake). */
  private static void claimedWakeSurvivesCancel() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, 309L);
    StmRetryGroup group = new StmRetryGroup(f, edge);
    edge.resource = group;
    boolean claimed = group.tryClaimWake() && edge.tryAwake();
    f.blockedOn = group;
    f.waitToken = edge;
    Stm.cancel(f);
    check(
        "pos-claimed-wake-survives",
        claimed && !group.isCancelled() && edge.state() == WaitEdge.State.AWAKE,
        "cancelled=" + group.isCancelled() + " edge=" + edge.state());
  }

  /** Negative: null guards fail closed deterministically. */
  private static void nullGuardsFailClosed() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    boolean edgeNullWaiter = throwsNpe(
        () -> new WaitEdge(WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, null, 1L));
    boolean edgeNullKind = throwsNpe(
        () -> new WaitEdge(null, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, 1L));
    check("neg-edge-null-waiter/kind", edgeNullWaiter && edgeNullKind,
        "waiter=" + edgeNullWaiter + " kind=" + edgeNullKind);
    int rerun = StmCatchOps.rerun(f, null, new Object(), new Object());
    check("neg-rerun-null-parent", rerun == Abi.FAULT, "rv=" + rerun);
    int handler = StmCatchOps.enterHandler(f, new Object(), null);
    check("neg-handler-null-raised", handler == Abi.FAULT, "rv=" + handler);
  }

  private static boolean throwsNpe(Runnable r) {
    try {
      r.run();
      return false;
    } catch (NullPointerException e) {
      return true;
    }
  }

  public static void main(String[] args) {
    watchlessGroupSettlesOnCancel();
    maskedInterruptibleWatchlessDelivers();
    unmaskedWatchlessDelivers();
    watchedParkDeliversNoLostWatches();
    fullyMaskedWatchlessRefuses();
    cancelNullIsNoop();
    watchedParkDeregisters();
    claimedWakeSurvivesCancel();
    nullGuardsFailClosed();
    if (failures != 0) {
      System.out.println("w308-stm-retry FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w308-stm-retry PASS");
  }
}
