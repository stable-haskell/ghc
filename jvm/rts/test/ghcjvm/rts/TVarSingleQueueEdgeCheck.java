// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W162 single-queue retry wait edges (Note [Single-Queue Retry Wait Edges] in
 * {@link TVar}) behavioral lock-in: the retired parallel {@code edges} list is
 * gone, and {@link TVar#waitEdges} derives the live BLOCKED edges from the
 * single watcher queue.
 *
 * <p>Semantics are intentionally identical to the dual-list shape: every leg
 * below passes both before and after the list removal (it is a
 * characterization suite, not a bug reproducer). The discriminating
 * regression — the parallel list, its per-park growth, and its per-cancel /
 * per-drained-watch prune scans are gone — is asserted structurally by
 * {@code tests/foundation/test_rts_w162_stm_perf_triad.py}. This class pins
 * the behavior the removal must preserve: per-TVar wait-edge identity, kind,
 * class, resource, waiter, and canonical-first order while parked; empty
 * wait-edge views after wake and after async cancel with zero waiter
 * residue; fail-closed cancel of unknown, foreign, and already-settled
 * tokens; empty-read retry abort; and multi-threaded ring conservation on
 * the 2-TVar transfer shape.
 *
 * <p>Deterministic and single-threaded except for the bounded ring leg
 * (daemon workers, join-bounded, conservation asserted after all joins).
 * Uses only pre-existing seams: {@link StmTxn}, {@link TVar}, {@link Stm},
 * {@link Scheduler}, {@link Fiber}. No new mutable production test hooks.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.TVarSingleQueueEdgeCheck}.
 */
public final class TVarSingleQueueEdgeCheck {
  private TVarSingleQueueEdgeCheck() {}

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

  /** Park {@code f} on reads [a, b] (read order fixes the canonical first edge). */
  private static StmTxn.Outcome parkAB(Fiber f, TVar a, TVar b) {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.read(a);
    txn.read(b);
    return txn.finish(f, true);
  }

  // ------------------------------------------------------------ + positive

  /** Parked wait edges keep identity, kind, class, resource, and waiter. */
  private static void parkedEdgesKeepIdentity() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("sq: parkAB parks", parkAB(f, a, b) == StmTxn.Outcome.RETRY, "f=" + f.state);
    List<WaitEdge> ea = a.waitEdges();
    List<WaitEdge> eb = b.waitEdges();
    check("sq: edge-a one live",
        ea.size() == 1
            && ea.get(0).kind == WaitEdge.Kind.STM_RETRY
            && ea.get(0).edgeClass == WaitEdge.EdgeClass.RESOURCE_TO_WAITER
            && ea.get(0).resource == a
            && ea.get(0).waiter == f,
        ea.toString());
    check("sq: edge-b one live",
        eb.size() == 1
            && eb.get(0).kind == WaitEdge.Kind.STM_RETRY
            && eb.get(0).edgeClass == WaitEdge.EdgeClass.RESOURCE_TO_WAITER
            && eb.get(0).resource == b
            && eb.get(0).waiter == f,
        eb.toString());
    check("sq: canonical first", f.waitToken == ea.get(0),
        "waitToken=" + f.waitToken + " edgeA=" + ea.get(0));
  }

  /** A waking commit drains both wait-edge views with zero residue. */
  private static void wakeDrainsEdges() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("sq: wake park", parkAB(f, a, b) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Fiber w = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.write(a, 1);
    check("sq: wake commit", txn.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    s.caps.get(0).drainInbox();
    check("sq: wake ready",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
    check("sq: edge-a drained", a.waitEdges().isEmpty(), a.waitEdges().toString());
    check("sq: edge-b drained", b.waitEdges().isEmpty(), b.waitEdges().toString());
    check("sq: no waiter residue",
        f.stmWatchTokens == null || f.stmWatchTokens.isEmpty(),
        "watches=" + f.stmWatchTokens);
  }

  /** Fan-out: one commit wakes every fiber parked on the same TVars. */
  private static void fanoutWakeDrainsAll() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    int parked = 4;
    Fiber[] fs = new Fiber[parked];
    for (int i = 0; i < parked; i++) {
      fs[i] = s.newFiber(0);
      if (parkAB(fs[i], a, b) != StmTxn.Outcome.RETRY) {
        check("sq: fanout park " + i, false, "state=" + fs[i].state);
        return;
      }
    }
    check("sq: fanout edges-a live", a.waitEdges().size() == parked, a.waitEdges().toString());
    check("sq: fanout edges-b live", b.waitEdges().size() == parked, b.waitEdges().toString());
    Fiber w = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.write(a, 7);
    check("sq: fanout commit", txn.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    s.caps.get(0).drainInbox();
    boolean ready = true;
    for (int i = 0; i < parked; i++) {
      ready &= fs[i].state == FiberState.READY;
    }
    check("sq: fanout all ready", ready, "states woken by one commit");
    check("sq: fanout edges-a empty", a.waitEdges().isEmpty(), a.waitEdges().toString());
    check("sq: fanout edges-b empty", b.waitEdges().isEmpty(), b.waitEdges().toString());
  }

  /** Multi-threaded ring conservation on the 2-TVar transfer shape. */
  private static void concurrentRingConservation() throws Exception {
    int workers = 8;
    int transfers = 500;
    TVar[] acc = new TVar[workers];
    for (int i = 0; i < workers; i++) {
      acc[i] = new TVar(2L * transfers, StmTxn.NO_TRACE);
    }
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
                  }
                }
              });
      threads[w].setDaemon(true);
    }
    for (Thread th : threads) {
      th.start();
    }
    for (Thread th : threads) {
      th.join(120_000);
    }
    boolean alive = false;
    for (Thread th : threads) {
      alive |= th.isAlive();
    }
    check("sq: ring joins", !alive, "worker stuck");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long total = 0;
    boolean negative = false;
    for (TVar tv : acc) {
      long v = (Long) q.read(tv);
      total += v;
      negative |= v < 0;
    }
    check("sq: ring conserves",
        q.finish(null, false) == StmTxn.Outcome.COMMITTED
            && total == (long) workers * 2L * transfers
            && !negative,
        "total=" + total);
  }

  // ------------------------------------------------------------ - negative

  /** Unknown-token cancel fails closed with no mutation. */
  private static void unknownTokenCancelRefused() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("sq: unknown park", parkAB(f, a, b) == StmTxn.Outcome.RETRY, "f=" + f.state);
    check("sq: unknown token false", !a.cancelWatch(f, 9999L), "cancelled a live watch");
    check("sq: unknown no mutation",
        a.waitEdges().size() == 1 && b.waitEdges().size() == 1,
        "a=" + a.waitEdges() + " b=" + b.waitEdges());
    Stm.cancel(f);
    check("sq: unknown cleanup", a.waitEdges().isEmpty() && b.waitEdges().isEmpty(),
        "a=" + a.waitEdges() + " b=" + b.waitEdges());
  }

  /** A settled token cancels exactly once; the repeat fails closed. */
  private static void doubleCancelRefused() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    check("sq: single park", txn.finish(f, true) == StmTxn.Outcome.RETRY, "f=" + f.state);
    long token = f.waitToken instanceof WaitEdge e ? e.cancelToken : -1L;
    check("sq: first cancel true", a.cancelWatch(f, token), "live cancel refused");
    check("sq: second cancel false", !a.cancelWatch(f, token), "double cancel accepted");
    check("sq: double drained", a.waitEdges().isEmpty(), a.waitEdges().toString());
    Stm.cancel(f);
  }

  /** A foreign fiber cannot cancel another fiber's watch. */
  private static void foreignCancelRefused() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    Fiber g = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    check("sq: foreign park", txn.finish(f, true) == StmTxn.Outcome.RETRY, "f=" + f.state);
    long token = f.waitToken instanceof WaitEdge e ? e.cancelToken : -1L;
    check("sq: foreign cancel false", !a.cancelWatch(g, token), "foreign cancel accepted");
    check("sq: foreign no mutation", a.waitEdges().size() == 1, a.waitEdges().toString());
    Stm.cancel(f);
  }

  /** Owner-side async cancel drains both views with zero residue. */
  private static void asyncCancelDrainsEdges() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    check("sq: async park", parkAB(f, a, b) == StmTxn.Outcome.RETRY, "f=" + f.state);
    Stm.cancel(f);
    check("sq: async edges-a empty", a.waitEdges().isEmpty(), a.waitEdges().toString());
    check("sq: async edges-b empty", b.waitEdges().isEmpty(), b.waitEdges().toString());
    check("sq: async ready",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
  }

  /** Empty-read-set retry aborts instead of parking forever. */
  private static void emptyRetryAborts() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("sq: empty retry aborts",
        txn.finish(f, true) == StmTxn.Outcome.ABORTED, "empty retry parked");
  }

  public static void main(String[] args) throws Exception {
    parkedEdgesKeepIdentity();
    wakeDrainsEdges();
    fanoutWakeDrainsAll();
    concurrentRingConservation();
    unknownTokenCancelRefused();
    doubleCancelRefused();
    foreignCancelRefused();
    asyncCancelDrainsEdges();
    emptyRetryAborts();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("tvar-single-queue-edge-cases " + passed);
  }
}
