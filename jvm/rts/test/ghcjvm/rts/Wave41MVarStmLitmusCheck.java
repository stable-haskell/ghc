// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 41 (WO-P9) Gate-2: multi-thread JCStress-style weak-memory litmus
 * actors plus deterministic {@code throwTo} schedule permutations for the
 * MVar / STM fast paths.
 *
 * <ul>
 *   <li>MVar: flat put/take/tryRead ping-pong across threads (contention
 *   drives {@code tryPut}/{@code tryTake} through the contended slow-path
 *   installs) with exact-once value conservation and terminal quiescence
 *   (empty, zero waiters), plus a deterministic parked-taker hand-off leg
 *   covering the {@code Contended} install/transition explicitly.</li>
 *   <li>P9-1 carrier-identity litmus: a bound single-carrier fiber drives
 *   blind-path put/take while a second OS thread races the same cell with
 *   a fiber mounted on another {@code Scheduler(1)} (non-null {@code
 *   mountedCap} while {@code SP_SINGLE_CAPABILITY} still holds). The gate
 *   ({@code isSingleCarrierCapability}, see Note [Single-Carrier Identity
 *   for Non-CAS MVar/STM Fast Paths] in {@link RtsSwitchPoints}) must route
 *   the foreign fiber to CAS, so no blind overwrite can duplicate or lose a
 *   value: every transferred value is observed exactly once.</li>
 *   <li>STM: 6-TVar opacity/atomicity — concurrent transfer writers preserve
 *   the bank sum while reader transactions never observe a torn pair.</li>
 *   <li>Deterministic {@code throwTo}-vs-{@code MVar.put}: wake-first and
 *   throwTo-first both retire the waiter token with {@link CancelResult#LOST},
 *   and the cell keeps working afterwards.</li>
 *   <li>Deterministic {@code throwTo} vs STM retry-park/commit wake/cancel
 *   across the inline (6-TVar) and general (9-TVar) paths, under {@link
 *   Abi#UNMASKED}, {@link Abi#MASKED_INTERRUPTIBLE}, and {@link
 *   Abi#MASKED_UNINTERRUPTIBLE}: interruptible masks deliver and clear the
 *   watches; masked-uninterruptible defers ({@code "blocked"}) with the
 *   park intact until the mask lifts.</li>
 * </ul>
 *
 * <p>Runs in both default and {@code fastRuntime} modes: throwTo takes the
 * fused direct path in fast mode and the harness slow path otherwise, with
 * identical verdicts.
 */
public final class Wave41MVarStmLitmusCheck {
  private Wave41MVarStmLitmusCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static Fiber bareFiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("w41:" + name + "-joins", !t.isAlive(), "thread still alive after 120s");
  }

  public static void main(String[] args) throws Exception {
    failures = 0;
    checkMVarFlatRaceLitmus();
    checkSingleCarrierVsForeignRacer();
    checkStmOpacityAtomicity();
    checkThrowToVsMVarPutLost();
    checkThrowToVsStmParkCancel();
    checkThrowToMaskingPermutations();
    checkThrowToVsCommitWake();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("wave41-mvar-stm-litmus-cases ok");
  }

  // ------------------------------------------- MVar flat race litmus (JCStress-style)

  private static void checkMVarFlatRaceLitmus() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int producers = 3;
    final int perProducer = 2_000;
    final int total = producers * perProducer;
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(total));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int p = 0; p < producers; p++) {
      final int base = p * perProducer;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  for (int i = 0; i < perProducer; i++) {
                    Integer v = Integer.valueOf(base + i);
                    while (mv.tryPutDirect(f, v) != 1L) {
                      if ((i & 63) == 0) {
                        mv.tryRead(f);
                      }
                      Thread.yield();
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w41-produce" + p);
      threads.add(t);
      Thread c =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  for (int i = 0; i < perProducer; i++) {
                    for (;;) {
                      mv.tryTake(f);
                      if (f.w[0] == 1L) {
                        break;
                      }
                      Thread.yield();
                    }
                    received.add((Integer) f.r[0]);
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w41-consume" + p);
      threads.add(c);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    for (Thread t : threads) {
      joinGuarded(t, "flat-" + t.getName());
    }
    check("w41:flat-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w41:flat-count", received.size() == total, "got=" + received.size());
    boolean[] seen = new boolean[total];
    boolean dup = false;
    for (int v : received) {
      if (v < 0 || v >= total || seen[v]) {
        dup = true;
        break;
      }
      seen[v] = true;
    }
    boolean all = !dup;
    for (int i = 0; all && i < total; i++) {
      all = seen[i];
    }
    check("w41:flat-exactlyOnce", all, "dup=" + dup);
    check("w41:flat-quiescent", mv.isEmpty() && mv.waiters() == 0,
        "waiters=" + mv.waiters());
    // Deterministic contended-episode transition: parked takers force the
    // Contended install; hand-offs preserve FIFO and the cell quiesces.
    checkMVarContendedTransition();
  }

  private static void checkMVarContendedTransition() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Capability cap = sched.caps.get(0);
    MVar mv = new MVar();
    Fiber[] takers = new Fiber[3];
    for (int i = 0; i < takers.length; i++) {
      takers[i] = mounted(sched, cap);
      takers[i].pushInfo(Stop.frame(0, 1));
      takers[i].next = ContinueResume.frame();
      check("w41:contended-park[" + i + "]", mv.take(takers[i]) == Abi.BLOCK, "");
    }
    check("w41:contended-queued", mv.waiters() == 3, "waiters=" + mv.waiters());
    Fiber putter = mounted(sched, cap);
    String[] vals = {"c1", "c2", "c3"};
    for (int i = 0; i < vals.length; i++) {
      putter.r[1] = vals[i];
      check("w41:contended-put[" + i + "]", mv.put(putter) == Abi.CONTINUE, "");
      check("w41:contended-handoff[" + i + "]",
          vals[i].equals(takers[i].readHandoffRef(0)),
          "got=" + takers[i].readHandoffRef(0));
    }
    check("w41:contended-drained", mv.waiters() == 0 && mv.isEmpty(),
        "waiters=" + mv.waiters());
    check("w41:contended-empty-bit", mv.isEmpty() && !mv.isFull(), "");
  }

  // ----------------------- P9-1: single-carrier vs second-OS-thread racer
  //
  // The bound carrier produces N unique values with blind-path stores while
  // two consumer threads race the takes: one drives a fiber mounted on a
  // second Scheduler(1) (non-null mountedCap while SP_SINGLE_CAPABILITY
  // still holds — the exact pre-fix blind-take shape), the other a bare
  // fiber. Every take must observe a distinct produced value exactly once:
  // a blind double-take would duplicate a payload (and starve another),
  // and a blind EMPTY store racing a fresh put would silently lose one.
  // Post-fix the foreign fiber is routed to CAS, so conservation holds on
  // every schedule.

  private static void checkSingleCarrierVsForeignRacer() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final Scheduler schedA = new Scheduler(1);
    final Scheduler schedB = new Scheduler(1);
    schedA.bindCarrier(0);
    try {
      final Capability capA = schedA.caps.get(0);
      final Capability capB = schedB.caps.get(0);
      // The gate must discriminate: carrier thread takes the blind path,
      // every other OS thread (even with a mounted fiber) takes CAS.
      check("w41:carrier-blind-here", RtsSwitchPoints.isSingleCarrierCapability(), "");
      final MVar mv = new MVar();
      final int total = 20_000;
      final int half = total / 2;
      final AtomicReference<Throwable> err = new AtomicReference<>();
      final CountDownLatch gate = new CountDownLatch(1);
      final List<Integer> takenA = Collections.synchronizedList(new ArrayList<>(half));
      final List<Integer> takenB = Collections.synchronizedList(new ArrayList<>(half));
      Thread racerMounted =
          new Thread(
              () -> {
                try {
                  check("w41:racer-not-carrier",
                      !RtsSwitchPoints.isSingleCarrierCapability(), "");
                  Fiber f = mounted(schedB, capB);
                  gate.await();
                  for (int i = 0; i < half; i++) {
                    for (;;) {
                      mv.tryTake(f);
                      if (f.w[0] == 1L) {
                        break;
                      }
                      Thread.yield();
                    }
                    takenA.add((Integer) f.r[0]);
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w41-racer-mounted");
      Thread racerBare =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  gate.await();
                  for (int i = 0; i < half; i++) {
                    for (;;) {
                      mv.tryTake(f);
                      if (f.w[0] == 1L) {
                        break;
                      }
                      Thread.yield();
                    }
                    takenB.add((Integer) f.r[0]);
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w41-racer-bare");
      racerMounted.start();
      racerBare.start();
      Fiber cf = mounted(schedA, capA);
      gate.countDown();
      for (int i = 0; i < total; i++) {
        Integer v = Integer.valueOf(i);
        while (mv.tryPutDirect(cf, v) != 1L) {
          Thread.yield();
        }
      }
      joinGuarded(racerMounted, "carrier-racerMounted");
      joinGuarded(racerBare, "carrier-racerBare");
      check("w41:carrier-noError", err.get() == null,
          err.get() == null ? "" : err.get().toString());
      check("w41:carrier-count",
          takenA.size() + takenB.size() == total,
          takenA.size() + "+" + takenB.size());
      boolean[] seen = new boolean[total];
      boolean dup = false;
      for (int v : takenA) {
        if (v < 0 || v >= total || seen[v]) {
          dup = true;
          break;
        }
        seen[v] = true;
      }
      for (int v : takenB) {
        if (v < 0 || v >= total || seen[v]) {
          dup = true;
          break;
        }
        seen[v] = true;
      }
      boolean all = !dup;
      for (int i = 0; all && i < total; i++) {
        all = seen[i];
      }
      check("w41:carrier-exactlyOnce", all, "dup=" + dup);
      check("w41:carrier-quiescent", mv.isEmpty() && mv.waiters() == 0,
          "waiters=" + mv.waiters());
    } finally {
      try {
        schedA.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------------------------ STM 6-TVar opacity / atomicity litmus

  private static TVar[] newTVars(int n, long base) {
    TVar[] out = new TVar[n];
    for (int i = 0; i < n; i++) {
      out[i] = Stm.newTVar(Long.valueOf(base + i));
    }
    return out;
  }

  private static void checkStmOpacityAtomicity() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final Scheduler sched = new Scheduler(1);
    // Three (from, to) pairs: pair i holds (2i, 2i+1) with pair sum 4i+1.
    final TVar[] acc = newTVars(6, 0L);
    final long[] pairSum = new long[3];
    for (int i = 0; i < 3; i++) {
      pairSum[i] = 4L * i + 1L;
    }
    final int writers = 3;
    final int moves = 1_000;
    final int readers = 2;
    final Fiber[] fibers = new Fiber[writers + readers];
    for (int i = 0; i < fibers.length; i++) {
      fibers[i] = sched.newFiber(0);
    }
    final AtomicLong opacityViolations = new AtomicLong();
    final AtomicLong committed = new AtomicLong();
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int w = 0; w < writers; w++) {
      final int id = w;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = fibers[id];
                  for (int m = 0; m < moves; m++) {
                    int pair = (id + m) % 3;
                    int a = 2 * pair;
                    int b = 2 * pair + 1;
                    for (;;) {
                      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                      long va = ((Long) txn.read(acc[a])).longValue();
                      long vb = ((Long) txn.read(acc[b])).longValue();
                      if (va > 0) {
                        txn.write(acc[a], Long.valueOf(va - 1));
                        txn.write(acc[b], Long.valueOf(vb + 1));
                      }
                      StmTxn.Outcome o = txn.finish(f, false);
                      if (o == StmTxn.Outcome.COMMITTED) {
                        committed.incrementAndGet();
                        break;
                      }
                      if (o != StmTxn.Outcome.ABORTED && o != StmTxn.Outcome.CONFLICT) {
                        throw new AssertionError("unexpected STM outcome: " + o);
                      }
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w41-stmwriter" + w);
      threads.add(t);
    }
    // Opacity readers: every 6-TVar snapshot must show intact pairs.
    for (int r = 0; r < readers; r++) {
      final int rid = r;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = fibers[writers + rid];
                  for (int m = 0; m < moves; m++) {
                    for (;;) {
                      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                      long[] v = new long[6];
                      for (int i = 0; i < 6; i++) {
                        v[i] = ((Long) txn.read(acc[i])).longValue();
                      }
                      StmTxn.Outcome o = txn.finish(f, false);
                      if (o == StmTxn.Outcome.COMMITTED) {
                        for (int p = 0; p < 3; p++) {
                          if (v[2 * p] + v[2 * p + 1] !=
                              (p == 0 ? 1L : p == 1 ? 5L : 9L)) {
                            opacityViolations.incrementAndGet();
                          }
                        }
                        break;
                      }
                      if (o != StmTxn.Outcome.ABORTED && o != StmTxn.Outcome.CONFLICT) {
                        throw new AssertionError("unexpected STM outcome: " + o);
                      }
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w41-stmreader" + r);
      threads.add(t);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    for (Thread t : threads) {
      joinGuarded(t, "stm-" + t.getName());
    }
    check("w41:stm-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w41:stm-opacity", opacityViolations.get() == 0,
        "violations=" + opacityViolations.get());
    Fiber reader = sched.newFiber(0);
    StmTxn audit = StmTxn.acquire(reader, StmTxn.NO_TRACE);
    long sum = 0L;
    for (int i = 0; i < 6; i++) {
      sum += ((Long) audit.read(acc[i])).longValue();
    }
    check("w41:stm-auditCommits",
        audit.finish(reader, false) == StmTxn.Outcome.COMMITTED, "");
    check("w41:stm-conservation", sum == 15L, "sum=" + sum);
  }

  // --------------------------------- deterministic throwTo vs MVar.put (LOST)

  private static Fiber parkedPutter(Scheduler sched, Capability cap, Object v) {
    Fiber f = mounted(sched, cap);
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    f.r[1] = v;
    return f;
  }

  private static void checkThrowToVsMVarPutLost() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      // Wake-first: take the putter's value, then cancel reports LOST.
      MVar mv = new MVar();
      Fiber filler = mounted(s, cap);
      filler.r[1] = "first";
      check("w41:lost-fill", mv.put(filler) == Abi.CONTINUE, "");
      Fiber putter = parkedPutter(s, cap, "second");
      check("w41:lost-park", mv.put(putter) == Abi.BLOCK && putter.blockedOn == mv, "");
      Object token = putter.waitToken;
      Fiber taker = mounted(s, cap);
      taker.pushInfo(Stop.frame(0, 1));
      taker.next = ContinueResume.frame();
      check("w41:lost-take", mv.take(taker) == Abi.CONTINUE && "first".equals(taker.r[0]), "");
      check("w41:lost-wake-first",
          mv.cancel(putter, token) == CancelResult.LOST, "");
      // ThrowTo-first: async cancel unlinks the putter; the stale token is LOST.
      MVar mv2 = new MVar();
      Fiber filler2 = mounted(s, cap);
      filler2.r[1] = "f1";
      check("w41:lost-fill2", mv2.put(filler2) == Abi.CONTINUE, "");
      Fiber putter2 = parkedPutter(s, cap, "f2");
      check("w41:lost-park2", mv2.put(putter2) == Abi.BLOCK && putter2.blockedOn == mv2, "");
      Object token2 = putter2.waitToken;
      Fiber sender = mounted(s, cap);
      String res = s.throwTo(sender, putter2, new HsException(HsException.USER, "w41"));
      check("w41:lost-throwto", "delivered".equals(res), "res=" + res);
      check("w41:lost-unlinked", mv2.waiters() == 0 && putter2.blockedOn == null,
          "waiters=" + mv2.waiters());
      check("w41:lost-throwto-first",
          mv2.cancel(putter2, token2) == CancelResult.LOST, "");
      check("w41:lost-raised", putter2.raised != null && putter2.deliveringAsync, "");
      // The cell keeps working after both races: no stranded waiter state.
      Fiber drain = mounted(s, cap);
      drain.pushInfo(Stop.frame(0, 1));
      drain.next = ContinueResume.frame();
      check("w41:lost-drain",
          mv2.take(drain) == Abi.CONTINUE && "f1".equals(drain.r[0])
              && mv.take(taker) == Abi.CONTINUE,
          "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // --------------------------- deterministic throwTo vs STM park / commit

  private static TVar[] tracedTVars(int n, long base, List<String> t) {
    TVar[] out = new TVar[n];
    for (int i = 0; i < n; i++) {
      out[i] = Stm.newTVar(Long.valueOf(base + i), t);
    }
    return out;
  }

  private static void checkThrowToVsStmParkCancel() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      // 6-TVar inline park: throwTo delivers and clears the whole watch set.
      TVar[] six = tracedTVars(6, 0L, t);
      Fiber waiter = s.newFiber(0);
      StmTxn r = StmTxn.acquire(waiter, t);
      for (TVar tv : six) {
        r.read(tv);
      }
      check("w41:park6-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
      check("w41:park6-blocked",
          waiter.state == FiberState.BLOCKED && waiter.blockedOn == six[0], "");
      check("w41:park6-watches", waiter.stmWatchTokens != null && !waiter.stmWatchTokens.isEmpty(),
          "");
      Fiber sender = mounted(s, s.caps.get(0));
      String res = s.throwTo(sender, waiter, new HsException(HsException.USER, "w41"));
      check("w41:park6-throwto", "delivered".equals(res), "res=" + res);
      check("w41:park6-unlinked",
          waiter.blockedOn == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "blockedOn=" + waiter.blockedOn);
      check("w41:park6-ready",
          waiter.state == FiberState.READY || waiter.deliveringAsync, "" + waiter.state);
      // 9-TVar general park (union-set path): same wake/cancel contract.
      TVar[] nine = tracedTVars(9, 100L, t);
      Fiber waiter9 = s.newFiber(0);
      StmTxn r9 = StmTxn.acquire(waiter9, t);
      for (TVar tv : nine) {
        r9.read(tv);
      }
      check("w41:park9-parks", r9.finish(waiter9, true) == StmTxn.Outcome.RETRY, "");
      check("w41:park9-blocked",
          waiter9.state == FiberState.BLOCKED && waiter9.blockedOn == nine[0], "");
      Fiber sender9 = mounted(s, s.caps.get(0));
      String res9 = s.throwTo(sender9, waiter9, new HsException(HsException.USER, "w41"));
      check("w41:park9-throwto", "delivered".equals(res9), "res=" + res9);
      check("w41:park9-unlinked",
          waiter9.blockedOn == null
              && (waiter9.stmWatchTokens == null || waiter9.stmWatchTokens.isEmpty()),
          "blockedOn=" + waiter9.blockedOn);
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  private static void checkThrowToMaskingPermutations() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    // MASKED_INTERRUPTIBLE + STM retry park: interruptible, delivers.
    {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        TVar[] six = tracedTVars(6, 0L, t);
        Fiber waiter = s.newFiber(0);
        waiter.mask = Abi.MASKED_INTERRUPTIBLE;
        StmTxn r = StmTxn.acquire(waiter, t);
        for (TVar tv : six) {
          r.read(tv);
        }
        check("w41:mask-mi-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
        Fiber sender = mounted(s, s.caps.get(0));
        String res = s.throwTo(sender, waiter, new HsException(HsException.USER, "w41"));
        check("w41:mask-mi-delivers", "delivered".equals(res), "res=" + res);
        check("w41:mask-mi-cleared",
            waiter.blockedOn == null
                && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
            "blockedOn=" + waiter.blockedOn);
      } finally {
        try {
          s.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      }
    }
    // MASKED_INTERRUPTIBLE + MVar put park: interruptible, delivers.
    {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability cap = s.caps.get(0);
        MVar mv = new MVar();
        Fiber filler = mounted(s, cap);
        filler.r[1] = "m";
        check("w41:mask-mvar-fill", mv.put(filler) == Abi.CONTINUE, "");
        Fiber putter = parkedPutter(s, cap, "n");
        putter.mask = Abi.MASKED_INTERRUPTIBLE;
        check("w41:mask-mvar-parks", mv.put(putter) == Abi.BLOCK, "");
        Fiber sender = mounted(s, cap);
        String res = s.throwTo(sender, putter, new HsException(HsException.USER, "w41"));
        check("w41:mask-mvar-delivers", "delivered".equals(res), "res=" + res);
        check("w41:mask-mvar-unlinked", mv.waiters() == 0 && putter.blockedOn == null, "");
      } finally {
        try {
          s.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      }
    }
    // MASKED_UNINTERRUPTIBLE + STM retry park: defers ("blocked"), park
    // intact; lifting the mask delivers on the next throwTo.
    {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        TVar[] six = tracedTVars(6, 0L, t);
        Fiber waiter = s.newFiber(0);
        waiter.mask = Abi.MASKED_UNINTERRUPTIBLE;
        StmTxn r = StmTxn.acquire(waiter, t);
        for (TVar tv : six) {
          r.read(tv);
        }
        check("w41:mask-mu-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
        int watches = waiter.stmWatchTokens == null ? 0 : waiter.stmWatchTokens.size();
        Fiber sender = mounted(s, s.caps.get(0));
        String res = s.throwTo(sender, waiter, new HsException(HsException.USER, "w41"));
        check("w41:mask-mu-defers", "blocked".equals(res), "res=" + res);
        check("w41:mask-mu-intact",
            waiter.state == FiberState.BLOCKED && waiter.blockedOn == six[0]
                && waiter.stmWatchTokens != null && waiter.stmWatchTokens.size() == watches,
            "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
        waiter.mask = Abi.UNMASKED;
        Fiber sender2 = mounted(s, s.caps.get(0));
        String res2 = s.throwTo(sender2, waiter, new HsException(HsException.USER, "w41b"));
        check("w41:mask-mu-delivers", "delivered".equals(res2), "res=" + res2);
        check("w41:mask-mu-cleared",
            waiter.blockedOn == null
                && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
            "blockedOn=" + waiter.blockedOn);
      } finally {
        try {
          s.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      }
    }
    // MASKED_UNINTERRUPTIBLE + MVar put park: defers, waiter stays queued.
    {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability cap = s.caps.get(0);
        MVar mv = new MVar();
        Fiber filler = mounted(s, cap);
        filler.r[1] = "m";
        check("w41:mask-mu-mvar-fill", mv.put(filler) == Abi.CONTINUE, "");
        Fiber putter = parkedPutter(s, cap, "n");
        putter.mask = Abi.MASKED_UNINTERRUPTIBLE;
        check("w41:mask-mu-mvar-parks", mv.put(putter) == Abi.BLOCK, "");
        Fiber sender = mounted(s, cap);
        String res = s.throwTo(sender, putter, new HsException(HsException.USER, "w41"));
        check("w41:mask-mu-mvar-defers", "blocked".equals(res), "res=" + res);
        check("w41:mask-mu-mvar-queued",
            mv.waiters() == 1 && putter.blockedOn == mv
                && putter.state == FiberState.BLOCKED,
            "waiters=" + mv.waiters());
      } finally {
        try {
          s.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      }
    }
  }

  private static void checkThrowToVsCommitWake() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      // Wake-first: a 6-TVar commit wakes the retry waiter; a later throwTo
      // delivers to the unblocked fiber without disturbing the commit.
      TVar[] six = tracedTVars(6, 10L, t);
      Fiber waiter = s.newFiber(0);
      StmTxn r = StmTxn.acquire(waiter, t);
      for (TVar tv : six) {
        r.read(tv);
      }
      check("w41:commitwake-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
      Fiber committer = s.newFiber(0);
      StmTxn c = StmTxn.acquire(committer, t);
      c.write(six[0], Long.valueOf(999L));
      check("w41:commitwake-commits", c.finish(committer, false) == StmTxn.Outcome.COMMITTED,
          "");
      check("w41:commitwake-value", Long.valueOf(999L).equals(six[0].readRaw()), "");
      cap.drainInbox();
      check("w41:commitwake-ready",
          waiter.state == FiberState.READY && waiter.blockedOn == null
              && waiter.waitToken == null,
          "state=" + waiter.state);
      Fiber sender = mounted(s, cap);
      String res = s.throwTo(sender, waiter, new HsException(HsException.USER, "w41"));
      check("w41:commitwake-throwto", "delivered".equals(res), "res=" + res);
      // ThrowTo-first: the pending retry is cancelled; a later commit over
      // the same TVars still commits exactly once.
      TVar[] sixB = tracedTVars(6, 20L, t);
      Fiber waiterB = s.newFiber(0);
      StmTxn rB = StmTxn.acquire(waiterB, t);
      for (TVar tv : sixB) {
        rB.read(tv);
      }
      check("w41:commitcancel-parks", rB.finish(waiterB, true) == StmTxn.Outcome.RETRY, "");
      Fiber senderB = mounted(s, cap);
      String resB = s.throwTo(senderB, waiterB, new HsException(HsException.USER, "w41"));
      check("w41:commitcancel-throwto", "delivered".equals(resB), "res=" + resB);
      Fiber committerB = s.newFiber(0);
      StmTxn cB = StmTxn.acquire(committerB, t);
      cB.write(sixB[1], Long.valueOf(777L));
      check("w41:commitcancel-commits",
          cB.finish(committerB, false) == StmTxn.Outcome.COMMITTED, "");
      check("w41:commitcancel-value", Long.valueOf(777L).equals(sixB[1].readRaw()), "");
      check("w41:commitcancel-norepark",
          waiterB.blockedOn == null
              && (waiterB.stmWatchTokens == null || waiterB.stmWatchTokens.isEmpty()),
          "blockedOn=" + waiterB.blockedOn);
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }
}
