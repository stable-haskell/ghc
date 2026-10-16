// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.HashSet;
import java.util.Map;
import java.util.Set;

/**
 * {@link ThreadObserveOps#listThreads} direct-Java legs plus the M1 census /
 * collection legs over the real semantic pass.
 *
 * <p>Seed legs: empty, single, multi-fiber cross-capability, snapshot
 * stability, DONE inclusion while eligible (starts eligible), concurrent-
 * spawn coherence, carrier blindness (INV-RTS-001: no Java-thread identity
 * leaks), detached-fiber handling, failure legs, and fresh-array identity.
 *
 * <p>M1 legs (all through {@link ThreadCensus#collect} or the epoch protocol
 * with real {@link WeakSnapshotTaker#take} / {@link WeakTrace#runPass} passes
 * — never a registry-only listing, never a host {@code System.gc}
 * substitution): (1) a live MVar-gated child stays listed across a successful
 * collection while the old array is independent of a newly spawned child;
 * (2) a DONE holder rooted in live state is kept across collection with
 * membership and canonical identity; (3) a rooted returned array alone keeps
 * its DONE holders listed; (4) dropping all holders/arrays and keeping only a
 * copied numeric/text id lets a successful collection remove that id (no
 * ordering or count assumption); aborts, snapshot failures, and stale/
 * consumed/unbound/wrong-snapshot epochs preserve the prior census.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.ThreadObserveCheck}.
 */
public final class ThreadObserveCheck {
  private ThreadObserveCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static void emptyScheduler() {
    Scheduler s = new Scheduler(1);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("empty-length", got.length() == 0);
    check("empty-capacity", got.capacity() == 0);
    check("empty-frozen", got.isFrozen());
  }

  private static void singleFiber() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    HsArray got = ThreadObserveOps.listThreads(f);
    check("single-length", got.length() == 1);
    check("single-frozen", got.isFrozen());
    check("single-canonical", got.read(0) == ThreadId.forFiber(f));
    HsArray viaSched = ThreadObserveOps.listThreads(s);
    check("single-sched-agrees", viaSched.length() == 1 && viaSched.read(0) == got.read(0));
    check("single-fresh", viaSched != got);
  }

  private static void crossCapability() {
    Scheduler s = new Scheduler(2);
    Fiber a = s.newFiber(0);
    Fiber b = s.newFiber(1);
    Fiber c = s.newFiber(0);
    HsArray got = ThreadObserveOps.listThreads(a);
    check("cross-length", got.length() == 3);
    check("cross-spawn-order",
        got.read(0) == ThreadId.forFiber(a)
            && got.read(1) == ThreadId.forFiber(b)
            && got.read(2) == ThreadId.forFiber(c));
    check("cross-ids-ascending", a.id == 1 && b.id == 2 && c.id == 3);
    check("cross-caps", a.capId == 0 && b.capId == 1 && c.capId == 0);
  }

  private static void snapshotStability() {
    Scheduler s = new Scheduler(1);
    Fiber a = s.newFiber(0);
    HsArray before = ThreadObserveOps.listThreads(s);
    Fiber b = s.newFiber(0);
    Fiber c = s.newFiber(0);
    check("stability-before-unchanged",
        before.length() == 1 && before.read(0) == ThreadId.forFiber(a));
    HsArray after = ThreadObserveOps.listThreads(s);
    check("stability-after-grows", after.length() == 3);
    check("stability-prefix",
        after.read(0) == before.read(0)
            && after.read(1) == ThreadId.forFiber(b)
            && after.read(2) == ThreadId.forFiber(c));
  }

  private static void doneIncluded() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    ThreadId holder = ThreadId.forFiber(f);
    f.state = FiberState.DONE;
    HsArray got = ThreadObserveOps.listThreads(s);
    check("done-listed", got.length() == 1 && got.read(0) == holder);
  }

  /** Every observed snapshot is coherent: non-null canonical holders, unique ids. */
  private static void assertCoherent(HsArray got) {
    Set<ThreadId> seen = new HashSet<>();
    for (int i = 0; i < got.length(); i++) {
      Object o = got.read(i);
      if (!(o instanceof ThreadId t)) {
        throw new AssertionError("snapshot element " + i + " not a ThreadId");
      }
      if (!seen.add(t)) {
        throw new AssertionError("duplicate holder in snapshot");
      }
    }
  }

  private static void concurrentSpawn() throws Exception {
    Scheduler s = new Scheduler(2);
    s.newFiber(0);
    int spawners = 4;
    int perSpawner = 25;
    Thread[] threads = new Thread[spawners];
    for (int k = 0; k < spawners; k++) {
      final int cap = k % 2;
      threads[k] = new Thread(() -> {
        for (int i = 0; i < perSpawner; i++) {
          s.newFiber(cap);
        }
      });
      threads[k].start();
    }
    for (int i = 0; i < 200; i++) {
      assertCoherent(ThreadObserveOps.listThreads(s));
    }
    for (Thread t : threads) {
      t.join();
    }
    check("concurrent-coherent", true);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("concurrent-total", got.length() == 1 + spawners * perSpawner);
    Set<Long> ids = new HashSet<>();
    for (int i = 0; i < got.length(); i++) {
      ids.add(((ThreadId) got.read(i)).id);
    }
    boolean domain = ids.size() == got.length();
    for (long id = 1; id <= got.length() && domain; id++) {
      domain = ids.contains(id);
    }
    check("concurrent-id-domain", domain);
  }

  private static void carrierBlind() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    HsArray before = ThreadObserveOps.listThreads(s);
    s.bindCarrier(0);
    try {
      HsArray during = ThreadObserveOps.listThreads(s);
      check("carrier-blind",
          during.length() == before.length() && during.read(0) == before.read(0)
              && during.read(0) == ThreadId.forFiber(f));
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void detachedFiber() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    Fiber detached = new Fiber(1000, 64, false);
    detached.scheduler = s;
    HsArray got = ThreadObserveOps.listThreads(detached);
    check("detached-registry-only",
        got.length() == 1 && got.read(0) == ThreadId.forFiber(f));
  }

  private static void failures() {
    expectThrow("fail-null-fiber", NullPointerException.class,
        () -> ThreadObserveOps.listThreads((Fiber) null));
    expectThrow("fail-null-scheduler", NullPointerException.class,
        () -> ThreadObserveOps.listThreads((Scheduler) null));
    Fiber orphan = new Fiber(1000, 64, false);
    expectThrow("fail-orphan-fiber", IllegalStateException.class,
        () -> ThreadObserveOps.listThreads(orphan));
  }

  // ---- M1 census / collection legs (real semantic passes) ----

  private static Linker programLinker() {
    try {
      return new Linker(Map.of());
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
  }

  /** A scheduler ready for real collections: program attached, weak registry reset. */
  private static Scheduler collectingScheduler(int ncaps) {
    Scheduler s = new Scheduler(ncaps);
    s.attachProgram(programLinker());
    Weak.resetForTest();
    return s;
  }

  /** Pass-gate fiber: BLOCKED with a resume descriptor (the runPass RC-2 gate). */
  private static Fiber gateFiber() {
    Fiber gate = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gate.pushInfo(Stop.frame(0, 1));
    gate.state = FiberState.BLOCKED;
    gate.next = ReEnter.frame();
    return gate;
  }

  private static ThreadCensus.CollectResult collectNow(Scheduler s) {
    return ThreadCensus.collect(s, gateFiber());
  }

  private static boolean containsId(HsArray got, long id) {
    for (int i = 0; i < got.length(); i++) {
      if (((ThreadId) got.read(i)).id == id) {
        return true;
      }
    }
    return false;
  }

  private static boolean containsHolder(HsArray got, ThreadId holder) {
    for (int i = 0; i < got.length(); i++) {
      if (got.read(i) == holder) {
        return true;
      }
    }
    return false;
  }

  /** Probe 1: a live MVar-gated child stays listed across a real collection. */
  private static void collectMvarGated() {
    Scheduler s = collectingScheduler(1);
    Fiber main = s.newFiber(0);
    MVar gate = new MVar();
    Fiber child = s.newFiber(0);
    child.next = ReEnter.frame();
    int st = gate.take(child);
    check("mvar-park-block", st == Abi.BLOCK && child.state == FiberState.BLOCKED);
    // Root the gate in main's live lane so the wait edge can fire.
    main.next = ReEnter.frame();
    main.r[0] = gate;
    HsArray before = ThreadObserveOps.listThreads(s);
    check("mvar-before-both",
        before.length() == 2 && containsHolder(before, ThreadId.forFiber(child)));
    ThreadCensus.CollectResult r = collectNow(s);
    check("mvar-published", r.published() && !r.pass.aborted);
    HsArray after = ThreadObserveOps.listThreads(s);
    check("mvar-after-both",
        after.length() == 2 && containsHolder(after, ThreadId.forFiber(child)));
    s.newFiber(0);
    check("mvar-before-stable", before.length() == 2);
  }

  /** Probe 2: a DONE holder rooted in live state is kept, canonically. */
  private static void collectDoneKept() {
    Scheduler s = collectingScheduler(1);
    Fiber main = s.newFiber(0);
    Fiber child = s.newFiber(0);
    ThreadId holder = ThreadId.forFiber(child);
    child.state = FiberState.DONE;
    main.next = ReEnter.frame();
    main.r[0] = holder;
    ThreadCensus.CollectResult r = collectNow(s);
    check("kept-published", r.published() && !r.pass.aborted);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("kept-member", containsHolder(got, holder));
    check("kept-canonical", ThreadId.forFiber(child) == holder);
    check("kept-memo", child.threadId == holder);
    check("kept-main-listed", containsId(got, main.id));
  }

  /** Probe 3: a rooted returned array alone keeps its DONE holders listed. */
  private static void collectArrayKeeps() {
    Scheduler s = collectingScheduler(1);
    Fiber main = s.newFiber(0);
    Fiber child = s.newFiber(0);
    child.state = FiberState.DONE;
    HsArray arr = ThreadObserveOps.listThreads(s);
    check("array-pre-member", containsId(arr, child.id));
    // Root ONLY the array in live state; no bare holder is rooted.
    main.next = ReEnter.frame();
    main.r[0] = arr;
    ThreadCensus.CollectResult r = collectNow(s);
    check("array-published", r.published() && !r.pass.aborted);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("array-kept", containsId(got, child.id));
    check("array-canonical",
        containsHolder(got, ThreadId.forFiber(child))
            && containsHolder(arr, ThreadId.forFiber(child)));
  }

  /** Probe 4: only a copied id/text survives; collection removes the id. */
  private static void collectDropped() {
    Scheduler s = collectingScheduler(1);
    Fiber main = s.newFiber(0);
    Fiber child = s.newFiber(0);
    // Keep only copied scalar data; no holder or array is rooted in live state
    // (main's live prefix is empty: next == null).
    long idCopy = ThreadId.forFiber(child).id;
    String text = ThreadId.forFiber(child).toString();
    child.state = FiberState.DONE;
    ThreadCensus.CollectResult r = collectNow(s);
    check("dropped-published", r.published() && !r.pass.aborted);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("dropped-removed", !containsId(got, idCopy));
    check("dropped-main-listed", containsId(got, main.id));
    check("dropped-text", text.equals("ThreadId " + idCopy));
  }

  /** An aborted pass publishes nothing; a later success still applies. */
  private static void collectAbortPreserves() {
    Scheduler s = collectingScheduler(1);
    Fiber main = s.newFiber(0);
    Fiber child = s.newFiber(0);
    child.state = FiberState.DONE;
    main.next = ReEnter.frame();
    main.r[0] = new Object();
    ThreadCensus.CollectResult bad = collectNow(s);
    check("abort-outcome", bad.outcome == ThreadCensus.Outcome.ABORTED && bad.pass.aborted);
    check("abort-reason", bad.reason != null && bad.reason.contains("unclassified value"));
    check("abort-preserved", containsId(ThreadObserveOps.listThreads(s), child.id));
    main.r[0] = null;
    ThreadCensus.CollectResult good = collectNow(s);
    check("abort-then-published", good.published());
    check("abort-then-removed", !containsId(ThreadObserveOps.listThreads(s), child.id));
  }

  /** A snapshot failure runs no pass and preserves the census. */
  private static void collectSnapshotFailed() {
    Scheduler s = new Scheduler(1);
    Fiber main = s.newFiber(0);
    Fiber child = s.newFiber(0);
    child.state = FiberState.DONE;
    ThreadCensus.CollectResult r = collectNow(s);
    check("snapfail-outcome",
        r.outcome == ThreadCensus.Outcome.SNAPSHOT_FAILED && r.pass == null);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("snapfail-preserved",
        containsId(got, child.id) && containsId(got, main.id));
  }

  /** Stale, consumed, and unbound epochs publish nothing; the live one applies. */
  private static void epochStale() throws Exception {
    Scheduler s = collectingScheduler(1);
    s.newFiber(0);
    Fiber child = s.newFiber(0);
    child.state = FiberState.DONE;
    ThreadCensus.Epoch stale = ThreadCensus.begin(s);
    ThreadCensus.Epoch live = ThreadCensus.begin(s);
    RootSnapshot snap = WeakSnapshotTaker.take(s);
    stale.bind(snap);
    live.bind(snap);
    WeakTrace.PassResult pass = WeakTrace.runPass(gateFiber(), snap);
    check("epoch-pass-ok", !pass.aborted);
    check("epoch-stale-false", !stale.publish(pass));
    check("epoch-stale-preserved", containsId(ThreadObserveOps.listThreads(s), child.id));
    check("epoch-live-true", live.publish(pass));
    check("epoch-live-removed", !containsId(ThreadObserveOps.listThreads(s), child.id));
    check("epoch-consumed-false", !live.publish(pass));
    ThreadCensus.Epoch unbound = ThreadCensus.begin(s);
    try {
      check("epoch-unbound-false", !unbound.publish(pass));
    } finally {
      unbound.close();
    }
    stale.close();
    live.close();
  }

  /** Evidence tied to another snapshot publishes nothing. */
  private static void epochWrongSnapshot() throws Exception {
    Scheduler s = collectingScheduler(1);
    s.newFiber(0);
    Fiber child = s.newFiber(0);
    child.state = FiberState.DONE;
    RootSnapshot snapA = WeakSnapshotTaker.take(s);
    WeakTrace.PassResult passA = WeakTrace.runPass(gateFiber(), snapA);
    check("wrongsnap-pass-ok", !passA.aborted);
    RootSnapshot snapB = WeakSnapshotTaker.take(s);
    WeakTrace.PassResult passB = WeakTrace.runPass(gateFiber(), snapB);
    check("wrongsnap-passB-ok", !passB.aborted);
    ThreadCensus.Epoch e = ThreadCensus.begin(s);
    try {
      e.bind(snapA);
      check("wrongsnap-false", !e.publish(passB));
      check("wrongsnap-preserved", containsId(ThreadObserveOps.listThreads(s), child.id));
    } finally {
      e.close();
    }
  }

  /** An aborted result carries no evidence and publishes nothing. */
  private static void epochAbortResult() throws Exception {
    Scheduler s = collectingScheduler(1);
    Fiber main = s.newFiber(0);
    Fiber child = s.newFiber(0);
    child.state = FiberState.DONE;
    main.next = ReEnter.frame();
    main.r[0] = new Object();
    ThreadCensus.Epoch e = ThreadCensus.begin(s);
    try {
      RootSnapshot snap = WeakSnapshotTaker.take(s);
      e.bind(snap);
      WeakTrace.PassResult aborted = WeakTrace.runPass(gateFiber(), snap);
      check("epochabort-aborted", aborted.aborted);
      check("epochabort-false", !e.publish(aborted));
      check("epochabort-preserved", containsId(ThreadObserveOps.listThreads(s), child.id));
    } finally {
      e.close();
    }
  }

  /** Epoch/collection failure legs. */
  private static void epochFailures() {
    expectThrow("epochfail-begin-null", NullPointerException.class,
        () -> ThreadCensus.begin(null));
    expectThrow("epochfail-collect-null-sched", NullPointerException.class,
        () -> ThreadCensus.collect(null, gateFiber()));
    expectThrow("epochfail-collect-null-parked", NullPointerException.class,
        () -> ThreadCensus.collect(new Scheduler(1), null));
    Scheduler s = collectingScheduler(1);
    s.newFiber(0);
    ThreadCensus.Epoch e = ThreadCensus.begin(s);
    expectThrow("epochfail-bind-null", NullPointerException.class, () -> e.bind(null));
    expectThrow("epochfail-publish-null", NullPointerException.class, () -> e.publish(null));
    e.close();
    RootSnapshot emptySnap;
    try {
      emptySnap = new RootSnapshot.Builder().build();
    } catch (RootSnapshot.SnapshotFailedException ex) {
      throw new AssertionError(ex);
    }
    final RootSnapshot closedBindSnap = emptySnap;
    expectThrow("epochfail-bind-after-close", IllegalStateException.class,
        () -> e.bind(closedBindSnap));
    check("epochfail-publish-after-close", !e.publish(mkAbortedForPublish()));
    Scheduler other = collectingScheduler(1);
    other.newFiber(0);
    ThreadCensus.Epoch cross = ThreadCensus.begin(s);
    try {
      RootSnapshot foreignSnap = WeakSnapshotTaker.take(other);
      expectThrow("epochfail-bind-foreign", IllegalArgumentException.class,
          () -> cross.bind(foreignSnap));
    } catch (RootSnapshot.SnapshotFailedException ex) {
      throw new AssertionError(ex);
    } finally {
      cross.close();
    }
    // A RUNNING gate is refused loudly by the pass and propagates; the token
    // still closes (no census change, no hang).
    Scheduler refusal = collectingScheduler(1);
    Fiber running = refusal.newFiber(0);
    try {
      ThreadCensus.collect(refusal, running);
      check("epochfail-gate-refused", false);
    } catch (IllegalStateException ex) {
      check("epochfail-gate-refused",
          ex.getMessage() != null && ex.getMessage().startsWith("REFUSED"));
    }
  }

  /** An aborted result to exercise publish-after-close (carries no evidence). */
  private static WeakTrace.PassResult mkAbortedForPublish() {
    // Build through a real aborted pass, never by hand: an unclassified park
    // blocks the snapshot, so abort via an unsupported live value instead.
    Scheduler s = collectingScheduler(1);
    Fiber main = s.newFiber(0);
    main.next = ReEnter.frame();
    main.r[0] = new Object();
    try {
      RootSnapshot snap = WeakSnapshotTaker.take(s);
      WeakTrace.PassResult aborted = WeakTrace.runPass(gateFiber(), snap);
      if (!aborted.aborted) {
        throw new AssertionError("expected an aborted pass");
      }
      return aborted;
    } catch (RootSnapshot.SnapshotFailedException ex) {
      throw new AssertionError(ex);
    }
  }

  private static void run() throws Exception {
    emptyScheduler();
    singleFiber();
    crossCapability();
    snapshotStability();
    doneIncluded();
    concurrentSpawn();
    carrierBlind();
    detachedFiber();
    failures();
    collectMvarGated();
    collectDoneKept();
    collectArrayKeeps();
    collectDropped();
    collectAbortPreserves();
    collectSnapshotFailed();
    epochStale();
    epochWrongSnapshot();
    epochAbortResult();
    epochFailures();
    System.out.println("threadobserve-checks " + checks);
  }

  public static void main(String[] args) throws Exception {
    run();
  }
}
