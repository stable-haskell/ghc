// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Behavioral INV-QUAL-007 triad for the pinned {@code hs_try_putmvar}
 * lane (rts/RtsAPI.c + Threads.c performTryPutMVar, T15427) over {@link
 * StablePtrOps#hsTryPutMVar} on a two-capability scheduler.
 *
 * <ul>
 *   <li>owner-deferred (every capability, incl. idle/same-thread): the
 *       specified call is bounded-asynchronous, so a submission is claimed
 *       and queued invisibly — no idle borrow — until the target owner
 *       drains at a safe point, which fills the shared unit exactly once,
 *       consumes the carrier, honors modulo/negative normalization, never
 *       overwrites a full MVar (carrier still consumed), and hands off to
 *       a parked taker only at drain.
 *   <li>busy capability: a dispatching fiber (or a carrier bound to
 *       another thread) likewise defers — the claimed carrier stays rooted
 *       by the pending entry refusing both {@code deRef} and {@code free},
 *       the pending witness raised, a second claim refused — until the
 *       owner drain performs and frees; a queued put stays bound to its
 *       target across caller migration, and two capabilities progress
 *       independently (draining one never performs the other's put).
 *   <li>owner wake: enqueue signals bound carriers, so a carrier parked
 *       in {@code awaitCarrierSignal} wakes on submission (before any
 *       perform).
 *   <li>concurrency/linearizability: concurrent claims produce exactly
 *       one winner; {@code free}-vs-claim and {@code deRef}-vs-claim races
 *       resolve to exactly one linearization (winner consumes/fills once,
 *       loser refuses, never a post-put throw); the legacy foreign lane
 *       racing a compiled claim either wins alone (immediate upcall put)
 *       or no-ops without consuming/applying, and after a lost claim it
 *       stays a harmless silent no-op while the owner drain performs.
 *   <li>negative: null / non-carrier / raw-word / stale carriers, wrapped
 *       (non-direct) and non-MVar referents, and a null fiber all refuse
 *       loudly with the carrier left live and MVar state untouched; the
 *       legacy lane on a stale id is a silent no-op.
 * </ul>
 *
 * <p>Every line printed starts with {@code ok } on success; any failure
 * prints {@code FAIL ...} and the process exits nonzero.
 */
public final class StablePtrTryPutMVarCheck {
  private StablePtrTryPutMVarCheck() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private interface Run {
    void run();
  }

  private static boolean refused(Run r) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null;
    }
  }

  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    return f;
  }

  private static boolean isUnit(Object v) {
    return v instanceof Con c
        && c.info != null
        && "ghc-internal:GHC.Internal.Tuple.()".equals(c.info.name);
  }

  // A poll or an unrelated pending inbox can decline tryReadSyncFast
  // even when the MVar is full. Observe the cell independently and
  // use the total nonblocking read for owner-drain assertions.
  private static boolean isEmpty(MVar mv, Fiber reader) {
    return mv.isEmpty() && mv.tryRead(reader) == Abi.CONTINUE && reader.w[0] == 0;
  }

  private static boolean holdsUnit(MVar mv, Fiber reader) {
    return mv.isFull() && mv.tryRead(reader) == Abi.CONTINUE
        && reader.w[0] == 1 && reader.r[0] == MallocOps.HS_UNIT;
  }

  private static void setDispatching(Capability c, Fiber f) {
    synchronized (RtsLock.LOCK) {
      c.dispatchingFiber = f;
    }
  }

  public static void main(String[] args) throws Exception {
    Scheduler s = new Scheduler(2);
    Capability cap0 = s.caps.get(0);
    Capability cap1 = s.caps.get(1);
    Fiber caller0 = newUnqueued(s, 0);
    Fiber caller1 = newUnqueued(s, 1);

    // (+) Regression: same-thread submission to an idle capability is
    // owner-deferred (bounded-asynchronous, no idle borrow): invisible
    // until the owner drains, then filled with the shared unit.
    MVar mv = new MVar();
    Object carrier = StablePtrOps.make(mv);
    long id = ((StableTable.StablePtr) carrier).id;
    check("neg-release-unclaimed", refused(() -> StableTable.RUNTIME.freeClaimed(id))
        && StablePtrOps.deRef(carrier) == mv);
    check("neg-raw-live-id",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, Long.valueOf(id)))
            && StablePtrOps.deRef(carrier) == mv && !cap0.hasPendingWork());
    StablePtrOps.hsTryPutMVar(caller0, 0, carrier);
    check("pos-same-cap-owner-deferred", isEmpty(mv, newUnqueued(s, 0)));
    check(
        "pos-claimed-carrier-rooted-pending",
        refused(() -> StablePtrOps.deRef(carrier))
            && refused(() -> StablePtrOps.free(carrier))
            && isEmpty(mv, newUnqueued(s, 0))
            && cap0.tryPutPending
            && cap0.hasPendingWork());
    check(
        "neg-double-call-claimed",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, carrier))
            && isEmpty(mv, newUnqueued(s, 0)));
    cap0.drainInbox();
    check("pos-empty-fill-unit", isUnit(mv.tryReadSyncFast(newUnqueued(s, 0))));
    check(
        "pos-unit-shared-identity",
        mv.tryReadSyncFast(newUnqueued(s, 0)) == MallocOps.HS_UNIT);
    check("pos-carrier-consumed", refused(() -> StablePtrOps.deRef(carrier)));
    check(
        "neg-double-call-stale",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, carrier))
            && isUnit(mv.tryReadSyncFast(newUnqueued(s, 0))));

    // (+) Capability normalization: modulo enabled count (7 % 2 = 1),
    // deferred to cap1's owner like every submission.
    MVar mvMod = new MVar();
    StablePtrOps.hsTryPutMVar(caller0, 7, StablePtrOps.make(mvMod));
    check(
        "pos-cap-modulo-deferred",
        isEmpty(mvMod, newUnqueued(s, 0)) && cap1.hasPendingWork());
    cap1.drainInbox();
    check("pos-cap-modulo", isUnit(mvMod.tryReadSyncFast(newUnqueued(s, 0))));

    // (+) Full MVar: pinned void call never overwrites, carrier still consumed.
    MVar mvFull = new MVar();
    Fiber pf = newUnqueued(s, 0);
    pf.r[1] = "sentinel";
    mvFull.tryPut(pf);
    Object fullCarrier = StablePtrOps.make(mvFull);
    StablePtrOps.hsTryPutMVar(caller0, 0, fullCarrier);
    cap0.drainInbox();
    check(
        "pos-full-no-overwrite",
        "sentinel".equals(mvFull.tryReadSyncFast(newUnqueued(s, 0))));
    check("pos-full-carrier-consumed", refused(() -> StablePtrOps.deRef(fullCarrier)));

    // (+) Parked taker: hand-off only at the owner drain, never at submit.
    MVar mvWait = new MVar();
    Fiber taker = newUnqueued(s, 0);
    int takeStatus = mvWait.take(taker);
    check("pos-taker-parked", takeStatus == Abi.BLOCK);
    StablePtrOps.hsTryPutMVar(caller0, 0, StablePtrOps.make(mvWait));
    check("pos-taker-deferred-before-drain", !isUnit(taker.r[0]));
    cap0.drainInbox();
    check("pos-waiting-taker-handoff", isUnit(taker.r[0]));

    // (+) Busy capability (dispatching fiber): put deferred until owner drain.
    Fiber busy1 = newUnqueued(s, 1);
    setDispatching(cap1, busy1);
    MVar mvBusy = new MVar();
    Object busyCarrier = StablePtrOps.make(mvBusy);
    StablePtrOps.hsTryPutMVar(caller1, 7, busyCarrier); // 7 % 2 = 1 (busy)
    check("pos-busy-deferred-invisible", isEmpty(mvBusy, newUnqueued(s, 0)));
    check(
        "neg-busy-claimed-deref-refused",
        refused(() -> StablePtrOps.deRef(busyCarrier)));
    check(
        "neg-busy-claimed-free-refused",
        refused(() -> StablePtrOps.free(busyCarrier))
            && isEmpty(mvBusy, newUnqueued(s, 0)));
    check("pos-busy-pending-witness", cap1.hasPendingWork() && cap1.tryPutPending);
    check(
        "neg-busy-double-claim",
        refused(() -> StablePtrOps.hsTryPutMVar(caller1, 1, busyCarrier))
            && isEmpty(mvBusy, newUnqueued(s, 0)));
    setDispatching(cap1, null);
    cap1.drainInbox();
    check(
        "pos-busy-drain-performs",
        holdsUnit(mvBusy, newUnqueued(s, 0)));
    check("pos-busy-drain-frees-carrier", refused(() -> StablePtrOps.deRef(busyCarrier)));
    check(
        "pos-busy-witness-cleared",
        !cap1.tryPutPending && !cap1.hasPendingWork());

    // (+) Busy capability with parked taker: hand-off only at drain.
    MVar mvBusyWait = new MVar();
    Fiber busyTaker = newUnqueued(s, 1);
    check("pos-busy-taker-parked", mvBusyWait.take(busyTaker) == Abi.BLOCK);
    setDispatching(cap1, busy1);
    StablePtrOps.hsTryPutMVar(caller1, 1, StablePtrOps.make(mvBusyWait));
    check("pos-busy-taker-deferred", !isUnit(busyTaker.r[0]));
    setDispatching(cap1, null);
    cap1.drainInbox();
    check("pos-busy-taker-handoff-on-drain", isUnit(busyTaker.r[0]));

    // (+) Negative capability routes to the caller's (busy) capability.
    setDispatching(cap1, busy1);
    MVar mvNegCap = new MVar();
    StablePtrOps.hsTryPutMVar(caller1, -1, StablePtrOps.make(mvNegCap));
    cap0.drainInbox(); // wrong capability: must not perform
    check(
        "pos-cap-negative-routes-caller-cap",
        isEmpty(mvNegCap, newUnqueued(s, 0)));
    setDispatching(cap1, null);
    cap1.drainInbox();
    check(
        "pos-negcap-drain-performs",
        mvNegCap.tryReadSyncFast(newUnqueued(s, 0)) == MallocOps.HS_UNIT);

    // (+) Queued put stays bound to its target capability across caller migration.
    setDispatching(cap1, busy1);
    MVar mvMig = new MVar();
    StablePtrOps.hsTryPutMVar(caller1, 1, StablePtrOps.make(mvMig));
    caller1.capId = 0; // caller migrates after enqueue; put must not follow
    setDispatching(cap1, null);
    cap1.drainInbox();
    caller1.capId = 1;
    check(
        "pos-queued-put-survives-caller-migration",
        mvMig.tryReadSyncFast(newUnqueued(s, 0)) == MallocOps.HS_UNIT);

    // (+) Two queued puts to one busy capability both drain FIFO.
    setDispatching(cap1, busy1);
    MVar mvQ1 = new MVar();
    MVar mvQ2 = new MVar();
    StablePtrOps.hsTryPutMVar(caller1, 1, StablePtrOps.make(mvQ1));
    StablePtrOps.hsTryPutMVar(caller1, 1, StablePtrOps.make(mvQ2));
    setDispatching(cap1, null);
    cap1.drainInbox();
    check(
        "pos-busy-two-queued-drain",
        mvQ1.tryReadSyncFast(newUnqueued(s, 0)) == MallocOps.HS_UNIT
            && mvQ2.tryReadSyncFast(newUnqueued(s, 0)) == MallocOps.HS_UNIT);

    // (+) Busy via carrier bound to another thread: deferred, then drained.
    Thread otherCarrier = new Thread(() -> {});
    cap1.casBind(otherCarrier);
    MVar mvBound = new MVar();
    StablePtrOps.hsTryPutMVar(caller1, 1, StablePtrOps.make(mvBound));
    check("pos-carrierbound-deferred", isEmpty(mvBound, newUnqueued(s, 0)));
    cap1.casUnbind(otherCarrier);
    cap1.drainInbox();
    check(
        "pos-carrierbound-drain-performs",
        mvBound.tryReadSyncFast(newUnqueued(s, 0)) == MallocOps.HS_UNIT);

    // (+) Concurrent claims on one carrier: exactly one winner.
    MVar mvRace = new MVar();
    Object raceCarrier = StablePtrOps.make(mvRace);
    int racers = 8;
    CountDownLatch start = new CountDownLatch(1);
    AtomicInteger wins = new AtomicInteger();
    AtomicInteger refusals = new AtomicInteger();
    Thread[] threads = new Thread[racers];
    for (int i = 0; i < racers; i++) {
      threads[i] =
          new Thread(
              () -> {
                try {
                  start.await();
                } catch (InterruptedException e) {
                  Thread.currentThread().interrupt();
                  return;
                }
                try {
                  StablePtrOps.hsTryPutMVar(caller0, 0, raceCarrier);
                  wins.incrementAndGet();
                } catch (Throwable e) {
                  refusals.incrementAndGet();
                }
              });
      threads[i].start();
    }
    start.countDown();
    for (Thread t : threads) {
      t.join();
    }
    check(
        "pos-concurrent-single-winner",
        wins.get() == 1
            && refusals.get() == racers - 1
            && isEmpty(mvRace, caller0));
    cap0.drainInbox();
    check(
        "pos-concurrent-winner-drain-performs",
        mvRace.tryReadSyncFast(caller0) == MallocOps.HS_UNIT
            && refused(() -> StablePtrOps.deRef(raceCarrier)));

    // (+) Two capabilities progress independently: draining cap1 performs
    // only cap1's put; cap0's stays queued until its owner drains.
    MVar mvCapA = new MVar();
    MVar mvCapB = new MVar();
    StablePtrOps.hsTryPutMVar(caller0, 0, StablePtrOps.make(mvCapA));
    StablePtrOps.hsTryPutMVar(caller1, 1, StablePtrOps.make(mvCapB));
    check(
        "pos-two-cap-both-pending",
        isEmpty(mvCapA, caller0)
            && isEmpty(mvCapB, caller0)
            && cap0.hasPendingWork()
            && cap1.hasPendingWork());
    cap1.drainInbox();
    check(
        "pos-two-cap-independent-drain",
        holdsUnit(mvCapB, caller0)
            && isEmpty(mvCapA, caller0)
            && cap0.hasPendingWork());
    cap0.drainInbox();
    check(
        "pos-two-cap-owner-progress",
        mvCapA.tryReadSyncFast(caller0) == MallocOps.HS_UNIT
            && !cap0.hasPendingWork()
            && !cap1.hasPendingWork());

    // (+) Owner wake (regression): enqueue signals a bound carrier parked
    // in awaitCarrierSignal — it wakes before (and without) the perform.
    Fiber boundFiber = newUnqueued(s, 1);
    boundFiber.osBound = true;
    BoundTask wakeTask = new BoundTask();
    Thread wakeCarrier =
        new Thread(() -> {}, "tryput-wake-carrier");
    wakeTask.attach(boundFiber, wakeCarrier);
    synchronized (RtsLock.LOCK) {
      s.registerBoundTaskLocked(boundFiber, wakeTask);
    }
    long wakeGen0 = wakeTask.carrierSignalGeneration();
    Thread wakeWaiter =
        new Thread(() -> wakeTask.awaitCarrierSignal(wakeGen0), "tryput-wake-waiter");
    wakeWaiter.start();
    Thread.sleep(150);
    MVar mvWake = new MVar();
    StablePtrOps.hsTryPutMVar(caller1, 1, StablePtrOps.make(mvWake));
    wakeWaiter.join(3000);
    boolean wakeSignalled =
        !wakeWaiter.isAlive() && wakeTask.carrierSignalGeneration() != wakeGen0;
    synchronized (RtsLock.LOCK) {
      s.unregisterBoundTaskLocked(boundFiber, wakeTask);
    }
    check(
        "pos-owner-wake-signal",
        wakeSignalled && isEmpty(mvWake, caller0) && cap1.hasPendingWork());
    cap1.drainInbox();
    check(
        "pos-owner-wake-drain-performs",
        mvWake.tryReadSyncFast(caller0) == MallocOps.HS_UNIT);

    // (+) Claim/free/deRef linearizability races (one RtsLock): every
    // iteration resolves to exactly one winner with no post-put throw.
    boolean freeRaceOk = true;
    for (int it = 0; it < 40; it++) {
      MVar mvR = new MVar();
      Object carrierR = StablePtrOps.make(mvR);
      CountDownLatch go = new CountDownLatch(1);
      java.util.concurrent.atomic.AtomicBoolean claimWin =
          new java.util.concurrent.atomic.AtomicBoolean();
      java.util.concurrent.atomic.AtomicBoolean freeWin =
          new java.util.concurrent.atomic.AtomicBoolean();
      Thread claimer =
          new Thread(
              () -> {
                try {
                  go.await();
                  StablePtrOps.hsTryPutMVar(caller0, 0, carrierR);
                  claimWin.set(true);
                } catch (Throwable e) {
                  // loser refuses; outcome judged below
                }
              });
      Thread freer =
          new Thread(
              () -> {
                try {
                  go.await();
                  StablePtrOps.free(carrierR);
                  freeWin.set(true);
                } catch (Throwable e) {
                  // loser refuses
                }
              });
      claimer.start();
      freer.start();
      go.countDown();
      claimer.join();
      freer.join();
      cap0.drainInbox();
      boolean filledNow = mvR.tryReadSyncFast(caller0) == MallocOps.HS_UNIT;
      boolean consumedNow = refused(() -> StablePtrOps.deRef(carrierR));
      boolean iterOk =
          claimWin.get()
              ? (!freeWin.get() && filledNow && consumedNow)
              : (freeWin.get() && !filledNow && consumedNow && isEmpty(mvR, caller0));
      freeRaceOk = freeRaceOk && iterOk;
    }
    check("pos-free-claim-race-linearizable", freeRaceOk && !cap0.hasPendingWork());

    boolean derefRaceOk = true;
    for (int it = 0; it < 40; it++) {
      MVar mvR = new MVar();
      Object carrierR = StablePtrOps.make(mvR);
      CountDownLatch go = new CountDownLatch(1);
      java.util.concurrent.atomic.AtomicBoolean claimWin =
          new java.util.concurrent.atomic.AtomicBoolean();
      java.util.concurrent.atomic.AtomicReference<Object> derefResult =
          new java.util.concurrent.atomic.AtomicReference<>();
      java.util.concurrent.atomic.AtomicBoolean derefRefused =
          new java.util.concurrent.atomic.AtomicBoolean();
      Thread claimer =
          new Thread(
              () -> {
                try {
                  go.await();
                  StablePtrOps.hsTryPutMVar(caller0, 0, carrierR);
                  claimWin.set(true);
                } catch (Throwable e) {
                  // judged below
                }
              });
      Thread derefer =
          new Thread(
              () -> {
                try {
                  go.await();
                  derefResult.set(StablePtrOps.deRef(carrierR));
                } catch (Throwable e) {
                  derefRefused.set(true);
                }
              });
      claimer.start();
      derefer.start();
      go.countDown();
      claimer.join();
      derefer.join();
      cap0.drainInbox();
      boolean iterOk =
          claimWin.get()
              && mvR.tryReadSyncFast(caller0) == MallocOps.HS_UNIT
              && refused(() -> StablePtrOps.deRef(carrierR))
              && (derefRefused.get() || derefResult.get() == mvR);
      derefRaceOk = derefRaceOk && iterOk;
    }
    check("pos-deref-claim-race-linearizable", derefRaceOk && !cap0.hasPendingWork());

    // (+) Legacy foreign lane after a lost claim: harmless silent no-op —
    // neither consumes nor applies; the owner drain performs exactly once.
    MVar mvLegacy = new MVar();
    Object legacyCarrier = StablePtrOps.make(mvLegacy);
    long legacyId = ((StableTable.StablePtr) legacyCarrier).id;
    StablePtrOps.hsTryPutMVar(caller0, 0, legacyCarrier);
    boolean legacyThrew = false;
    try {
      MallocOps.hsTryPutMvarUpcall(0, legacyId);
    } catch (Throwable e) {
      legacyThrew = true;
    }
    check(
        "neg-legacy-claimed-noop",
        !legacyThrew
            && isEmpty(mvLegacy, caller0)
            && refused(() -> StablePtrOps.deRef(legacyCarrier)));
    cap0.drainInbox();
    check(
        "pos-legacy-claimed-drain-performs",
        mvLegacy.tryReadSyncFast(caller0) == MallocOps.HS_UNIT
            && refused(() -> StablePtrOps.deRef(legacyCarrier)));

    // (+) Legacy stale ids stay silent no-ops towards the C caller.
    boolean staleThrew = false;
    try {
      MallocOps.hsTryPutMvarUpcall(0, 987654321L);
      MallocOps.hsTryPutMvarUpcall(0, 0L);
    } catch (Throwable e) {
      staleThrew = true;
    }
    check("pos-legacy-stale-noop", !staleThrew);

    // (+) Legacy-vs-claimed race: exactly one applier — legacy wins alone
    // (immediate upcall put, claim refuses) or loses as a no-op (empty
    // until the owner drain fills exactly once).
    boolean legacyRaceOk = true;
    for (int it = 0; it < 40; it++) {
      MVar mvR = new MVar();
      Object carrierR = StablePtrOps.make(mvR);
      long idR = ((StableTable.StablePtr) carrierR).id;
      CountDownLatch go = new CountDownLatch(1);
      java.util.concurrent.atomic.AtomicBoolean claimWin =
          new java.util.concurrent.atomic.AtomicBoolean();
      Thread claimer =
          new Thread(
              () -> {
                try {
                  go.await();
                  StablePtrOps.hsTryPutMVar(caller0, 0, carrierR);
                  claimWin.set(true);
                } catch (Throwable e) {
                  // legacy won
                }
              });
      Thread legacy =
          new Thread(
              () -> {
                try {
                  go.await();
                } catch (InterruptedException e) {
                  Thread.currentThread().interrupt();
                  return;
                }
                MallocOps.hsTryPutMvarUpcall(0, idR);
              });
      claimer.start();
      legacy.start();
      go.countDown();
      claimer.join();
      legacy.join();
      boolean filledBeforeDrain = mvR.tryReadSyncFast(caller0) == MallocOps.HS_UNIT;
      cap0.drainInbox();
      boolean iterOk =
          mvR.tryReadSyncFast(caller0) == MallocOps.HS_UNIT
              && refused(() -> StablePtrOps.deRef(carrierR))
              && (claimWin.get() != filledBeforeDrain);
      legacyRaceOk = legacyRaceOk && iterOk;
    }
    check("pos-legacy-claim-race-linearizable", legacyRaceOk && !cap0.hasPendingWork());

    // (-) Deterministic refusals before any claim: carriers stay live.
    MVar mvNeg2 = new MVar();
    check("neg-null-carrier", refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, null)));
    check(
        "neg-noncarrier",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, new Object())));
    check(
        "neg-raw-word-carrier",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, Addr.pure(42L))));
    check(
        "neg-boxed-id-carrier",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, Long.valueOf(42L))));
    Object stale = StablePtrOps.make(mvNeg2);
    StablePtrOps.free(stale);
    check(
        "neg-stale-carrier",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, stale))
            && isEmpty(mvNeg2, newUnqueued(s, 0)));
    Object wrongRef = StablePtrOps.make("not-an-mvar");
    check(
        "neg-non-mvar-referent",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, wrongRef))
            && "not-an-mvar".equals(StablePtrOps.deRef(wrongRef)));
    StablePtrOps.free(wrongRef);
    MVar mvWrap = new MVar();
    Info wrapInfo =
        Info.constructor("test:PrimMVarWrap", 1, new byte[] {Abi.REP_REF});
    Object wrapped = new Con.R1(wrapInfo, mvWrap);
    Object wrapCarrier = StablePtrOps.make(wrapped);
    check(
        "neg-wrapped-referent-untouched",
        refused(() -> StablePtrOps.hsTryPutMVar(caller0, 0, wrapCarrier))
            && StablePtrOps.deRef(wrapCarrier) == wrapped
            && isEmpty(mvWrap, newUnqueued(s, 0)));
    StablePtrOps.free(wrapCarrier);
    Object nullFiberCarrier = StablePtrOps.make(mvNeg2);
    check(
        "neg-null-fiber-carrier-live",
        refused(() -> StablePtrOps.hsTryPutMVar(null, 0, nullFiberCarrier))
            && StablePtrOps.deRef(nullFiberCarrier) == mvNeg2);
    StablePtrOps.free(nullFiberCarrier);
    check("neg-state-intact", isEmpty(mvNeg2, newUnqueued(s, 0)));

    if (failures != 0) {
      System.out.println("stable-ptr-try-put-mvar FAIL " + failures);
      System.exit(1);
    }
    System.out.println("stable-ptr-try-put-mvar PASS");
  }
}
