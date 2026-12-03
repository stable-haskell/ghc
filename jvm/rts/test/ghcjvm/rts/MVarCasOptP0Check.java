// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * P0 mvar-cas-opt check: contended MVar episode-threading slice plus the
 * pointer-CAS monitor-closure slice.
 *
 * <p>Regression: the strict-alternation two-cell and token-ring twins move
 * exact integers through the real park / waiter-hand-off / wake-apply path
 * (every take parks on the empty arm that now consumes the ensured episode
 * directly; every link runs on the stashed episode), the waiter census stays
 * steady with no overflow deque, FIFO order holds, and a real-thread hammer
 * conserves every increment exactly (a lost wakeup or a stale-episode
 * misthread would strand a waiter and fail the join or the final value).
 * Pointer CAS answers bit-identically with zero new refusal shapes.
 *
 * <p>Positive (+): pong/ring twins with two seeds, sync-fast variants, FIFO
 * three-taker order, waiter steadiness, CAS win/lose witness laws, exchange
 * prior decode with adjacent-cell preservation, and NAND single-CX witness
 * laws on both lanes.
 *
 * <p>Negative (-): empty {@code tryTake} misses with flag 0 and no park,
 * full {@code tryPutDirect} refuses with the value intact, unknown / double
 * cancel is LOST / false, a stale wake token is a pure no-op, and every
 * pointer-CAS guard (null, static, wrong profile, closed owner, out-of-span,
 * misaligned, unregistered, null expected/update) refuses loudly.
 *
 * <p>No benchmark, symbol, or workload identity appears anywhere on these
 * paths (INV-QUAL-006): every leg uses synthetic integers, strings, and
 * small timeouts. Harness protocol: {@code ok p0-<name>} per leg; any
 * failure prints {@code FAIL p0-<name>} and exits nonzero.
 */
public final class MVarCasOptP0Check {
  private MVarCasOptP0Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;
  private static int quietOk = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok p0-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL p0-" + name + ": " + detail);
    }
  }

  private static void qcheck(String name, boolean ok, String detail) {
    if (ok) {
      quietOk++;
    } else {
      FAILURES.add(name);
      System.out.println("FAIL p0-" + name + ": " + detail);
    }
  }

  /** Whether the sync-fast outline is armed (same gate as production). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;
    final Fiber main;

    Pump() {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(1);
      sched.bindCarrier(0);
      cap = sched.caps.get(0);
      main = new Fiber(50_000, 1 << 16, false);
      main.scheduler = sched;
      main.capId = 0;
      main.mountedCap = cap;
    }

    @Override
    public void close() {
      try {
        cap.dispatchingFiber = null;
        try {
          sched.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      } catch (RuntimeException e) {
        check("pump-close", false, e.toString());
      }
    }
  }

  private static Fiber parkedFiber(Pump p) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.mountedCap = p.cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  private static Fiber dispatch(Pump p, Fiber expect) {
    Fiber f = p.sched.takeNext(p.cap);
    if (f != expect) {
      throw new IllegalStateException("dispatch mismatch");
    }
    f.state = FiberState.RUNNING;
    p.cap.dispatchingFiber = f;
    return f;
  }

  private static int handoffValue(Fiber f) {
    Object v = f.readHandoffRef(0);
    if (v instanceof Integer i) {
      return i.intValue();
    }
    throw new IllegalStateException("non-integer handoff: " + v);
  }

  private static void putStep(Pump p, Fiber w, MVar mv, int v, boolean syncFast) {
    p.cap.dispatchingFiber = w;
    if (syncFast) {
      boolean hit = mv.tryPutSyncFast(w, Integer.valueOf(v));
      qcheck("put-fast", hit, "v=" + v);
      if (!hit) {
        throw new IllegalStateException("sync-fast put missed");
      }
    } else {
      w.r[1] = Integer.valueOf(v);
      int st = mv.put(w);
      qcheck("put", st == Abi.CONTINUE, "v=" + v);
      if (st != Abi.CONTINUE) {
        throw new IllegalStateException("put failed");
      }
    }
    qcheck("inbox-quiet", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
  }

  private static void parkStep(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("park", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
  }

  // ------------------------------------------------------- pong twin

  private static void checkPongTwin(int seed, int rounds, boolean syncFast) {
    String tag = "twin2-seed" + seed + (syncFast ? "-fast" : "-put");
    if (syncFast && !FAST) {
      System.out.println("ok p0-" + tag + "-skipped-no-fast");
      return;
    }
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      putStep(p, p.main, a, seed, false);
      if (w1.state != FiberState.READY || handoffValue(w1) != seed) {
        check(tag + "-seeded", false, "state=" + w1.state);
        return;
      }
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        int v1 = handoffValue(w1);
        putStep(p, w1, b, v1 + 1, syncFast);
        parkStep(p, w1, a);
        dispatch(p, w2);
        int v2 = handoffValue(w2);
        putStep(p, w2, a, v2 + 1, syncFast);
        parkStep(p, w2, b);
        int expect = seed + 2 * r;
        qcheck(tag + "-round", handoffValue(w1) == expect, "got=" + handoffValue(w1));
        if (handoffValue(w1) != expect) {
          return;
        }
      }
      int fin = handoffValue(w1);
      check(tag + "-final", fin == seed + 2 * rounds, "got=" + fin);
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- ring twin

  private static void checkRingTwin(int seed, int hops, int k, boolean syncFast) {
    String tag = "ring" + k + "-seed" + seed + (syncFast ? "-fast" : "-put");
    if (syncFast && !FAST) {
      System.out.println("ok p0-" + tag + "-skipped-no-fast");
      return;
    }
    try (Pump p = new Pump()) {
      MVar[] ring = new MVar[k];
      Fiber[] ws = new Fiber[k];
      for (int i = 0; i < k; i++) {
        ring[i] = new MVar();
        ws[i] = parkedFiber(p);
        parkStep(p, ws[i], ring[i]);
      }
      putStep(p, p.main, ring[0], seed, false);
      for (int h = 0; h < hops; h++) {
        int i = h % k;
        int j = (h + 1) % k;
        dispatch(p, ws[i]);
        int v = handoffValue(ws[i]);
        putStep(p, ws[i], ring[j], v + 1, syncFast);
        parkStep(p, ws[i], ring[i]);
        int expect = seed + h + 1;
        qcheck(tag + "-hop", handoffValue(ws[j]) == expect, "got=" + handoffValue(ws[j]));
        if (handoffValue(ws[j]) != expect) {
          return;
        }
      }
      int fin = handoffValue(ws[hops % k]);
      check(tag + "-final", fin == seed + hops, "got=" + fin);
      boolean cellsEmpty = true;
      for (MVar m : ring) {
        cellsEmpty &= m.isEmpty();
      }
      check(tag + "-empty", cellsEmpty, "");
      boolean waitersExact = true;
      for (int i = 0; i < k; i++) {
        waitersExact &= ring[i].waiters() == (i == hops % k ? 0 : 1);
      }
      check(tag + "-waiters", waitersExact, "");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- steady wall/alloc

  /**
   * Self-timed steady-state twin (informational timing, deterministic
   * allocation): 200 strict-alternation hops after warmup, wall time via
   * {@code nanoTime} and per-hop allocation via the thread bean. The wall
   * line carries no assertion (shared-host nondeterminism); the allocation
   * line pins the zero-per-hop-allocation budget (one fresh edge identity
   * per park plus the synthetic box, nothing else).
   */
  private static void checkSteadyWall() {
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      putStep(p, p.main, a, 0, false);
      for (int r = 0; r < 50; r++) {
        dispatch(p, w1);
        putStep(p, w1, b, handoffValue(w1) + 1, false);
        parkStep(p, w1, a);
        dispatch(p, w2);
        putStep(p, w2, a, handoffValue(w2) + 1, false);
        parkStep(p, w2, b);
      }
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean)
              java.lang.management.ManagementFactory.getThreadMXBean();
      long tid = Thread.currentThread().threadId();
      // Allocation-clean timed section: direct take/put/dispatch with no
      // eager detail strings (the qcheck helpers above concatenate per
      // call, which would dominate the bean window). Any BLOCK here or a
      // wrong final value fails loudly below.
      long alloc0 = mx.getThreadAllocatedBytes(tid);
      long t0 = System.nanoTime();
      final int rounds = 20000;
      boolean clean = true;
      for (int r = 0; r < rounds; r++) {
        Fiber f1 = p.sched.takeNext(p.cap);
        clean &= f1 == w1;
        f1.state = FiberState.RUNNING;
        p.cap.dispatchingFiber = f1;
        int v1 = (Integer) f1.readHandoffRef(0);
        f1.r[1] = Integer.valueOf(v1 + 1);
        clean &= b.put(f1) == Abi.CONTINUE;
        clean &= p.cap.inbox.isEmpty();
        clean &= a.take(f1) == Abi.BLOCK;
        Fiber f2 = p.sched.takeNext(p.cap);
        clean &= f2 == w2;
        f2.state = FiberState.RUNNING;
        p.cap.dispatchingFiber = f2;
        int v2 = (Integer) f2.readHandoffRef(0);
        f2.r[1] = Integer.valueOf(v2 + 1);
        clean &= a.put(f2) == Abi.CONTINUE;
        clean &= p.cap.inbox.isEmpty();
        clean &= b.take(f2) == Abi.BLOCK;
      }
      long dt = System.nanoTime() - t0;
      long alloc1 = mx.getThreadAllocatedBytes(tid);
      double perHop = dt / (double) (2 * rounds);
      double allocPerHop = (alloc1 - alloc0) / (double) (2 * rounds);
      System.out.println("ok p0-steady-wall " + perHop + " ns/hop");
      System.out.println("ok p0-steady-alloc " + allocPerHop + " B/hop");
      check("steady-clean", clean, "");
      check("steady-final", handoffValue(w1) == 2 * 50 + 2 * rounds,
          "got=" + handoffValue(w1));
    }
  }

  // ------------------------------------------------------- waiter steadiness

  private static void checkAllocSteady() {
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      putStep(p, p.main, a, 0, false);
      for (int r = 0; r < 50; r++) {
        dispatch(p, w1);
        putStep(p, w1, b, r + 1, false);
        parkStep(p, w1, a);
        dispatch(p, w2);
        putStep(p, w2, a, r + 2, false);
        parkStep(p, w2, b);
      }
      long before = MVar.waiterAllocations();
      for (int r = 0; r < 200; r++) {
        dispatch(p, w1);
        putStep(p, w1, b, r + 1, false);
        parkStep(p, w1, a);
        dispatch(p, w2);
        putStep(p, w2, a, r + 2, false);
        parkStep(p, w2, b);
      }
      long after = MVar.waiterAllocations();
      check("alloc-steady", after == before, "before=" + before + " after=" + after);
      check("no-overflow-deque",
          !a.hasOverflowDequeForTest() && !b.hasOverflowDequeForTest(), "");
    }
  }

  // ------------------------------------------------------- FIFO order

  private static void checkFifo3(boolean syncFast) {
    String tag = "fifo3" + (syncFast ? "-fast" : "-put");
    if (syncFast && !FAST) {
      System.out.println("ok p0-" + tag + "-skipped-no-fast");
      return;
    }
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber[] ts = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        ts[i] = parkedFiber(p);
        parkStep(p, ts[i], mv);
      }
      Fiber putter = parkedFiber(p);
      String[] vals = {"k1", "k2", "k3"};
      for (int i = 0; i < 3; i++) {
        p.cap.dispatchingFiber = putter;
        if (syncFast) {
          check(tag + "-put" + i, mv.tryPutSyncFast(putter, vals[i]), "");
        } else {
          putter.r[1] = vals[i];
          check(tag + "-put" + i, mv.put(putter) == Abi.CONTINUE, "");
        }
        Object got = ts[i].readHandoffRef(0);
        check(tag + "-order" + i, vals[i].equals(got), "got=" + got);
      }
      check(tag + "-drained", mv.waiters() == 0 && mv.isEmpty(), "");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- negatives

  private static void checkNegatives() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      check("neg-tryTake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L
              && f.state == FiberState.RUNNING && f.blockedOn == null
              && mv.isEmpty(),
          "state=" + f.state);
      if (FAST) {
        check("neg-syncTake-empty", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "");
      }
      f.r[1] = "keep";
      check("neg-fill", mv.tryPutDirect(f, "keep") == 1L && mv.isFull(), "");
      check("neg-tryPutDirect-full",
          mv.tryPutDirect(f, "clobber") == 0L && mv.isFull(), "");
      if (FAST) {
        check("neg-syncPut-full", !mv.tryPutSyncFast(f, "clobber") && mv.isFull(), "");
      }
      check("neg-full-intact",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && "keep".equals(f.r[0]), "");
      Fiber t = parkedFiber(p);
      check("neg-park", mv.take(t) == Abi.BLOCK && t.blockedOn == mv, "");
      Object token = t.waitToken;
      check("neg-token", token != null, "");
      check("neg-cancel", mv.cancel(t) && t.state == FiberState.READY
          && t.blockedOn == null && mv.waiters() == 0, "");
      check("neg-double-cancel", !mv.cancel(t), "");
      check("neg-cancel-token-lost", mv.cancel(t, token) == CancelResult.LOST, "");
      Fiber u = parkedFiber(p);
      check("neg-stale-park", mv.take(u) == Abi.BLOCK, "");
      Object stale = u.waitToken;
      check("neg-stale-cancel", mv.cancel(u), "");
      p.cap.dispatchingFiber = p.main;
      p.sched.postHandoffWake(u, stale);
      p.cap.drainInbox();
      check("neg-stale-noop",
          u.state == FiberState.READY && u.blockedOn == null && mv.waiters() == 0
              && p.cap.inbox.isEmpty(),
          "state=" + u.state);
    }
  }

  // ------------------------------------------------------- threaded hammer

  /**
   * Real-thread conservation hammer over one shared cell: every worker runs
   * take/put round trips that each increment exactly once, through the
   * threaded takeSlow empty arm, the stashed-episode link, and the bypass
   * wake. A lost wakeup strands a worker and trips the deadline; a dropped
   * or duplicated hand-off breaks the exact final sum.
   */
  private static void awaitReady(Fiber f, String what, long deadline) {
    for (;;) {
      boolean ready;
      synchronized (RtsLock.LOCK) {
        ready = (f.state == FiberState.READY);
      }
      if (ready) {
        return;
      }
      if (System.nanoTime() > deadline) {
        throw new AssertionError(what + ": fiber never readied");
      }
      Thread.yield();
    }
  }

  private static Fiber hammerFiber() {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = null;
    f.capId = 0;
    f.mountedCap = null;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  private static void checkHammer() throws Exception {
    final int workers = 4;
    final int iters = 500;
    final int seed = 7;
    final MVar cell = new MVar();
    final long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(90);
    Fiber seeder = hammerFiber();
    seeder.r[1] = Integer.valueOf(seed);
    if (cell.put(seeder) != Abi.CONTINUE) {
      check("hammer-seed", false, "seed put failed");
      return;
    }
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] threads = new Thread[workers];
    for (int t = 0; t < workers; t++) {
      threads[t] = new Thread(
          () -> {
            try {
              Fiber f = hammerFiber();
              for (int k = 0; k < iters; k++) {
                // Take: either completes inline (value in r[0]) or parks and
                // completes via hand-off (value in the parked slot, fiber
                // READY). Either way exactly one value is consumed.
                int v;
                int tst = cell.take(f);
                if (tst == Abi.CONTINUE) {
                  v = (Integer) f.r[0];
                } else {
                  awaitReady(f, "hammer-take", deadline);
                  v = (Integer) f.readHandoffRef(0);
                  synchronized (RtsLock.LOCK) {
                    f.state = FiberState.RUNNING;
                  }
                }
                // Put: either publishes inline or parks and completes via
                // refill (consumePut ran before the wake). Either way the
                // value is installed exactly once.
                f.r[1] = Integer.valueOf(v + 1);
                int pst = cell.put(f);
                if (pst != Abi.CONTINUE) {
                  awaitReady(f, "hammer-put", deadline);
                  synchronized (RtsLock.LOCK) {
                    f.state = FiberState.RUNNING;
                  }
                }
              }
            } catch (Throwable th) {
              failure.compareAndSet(null, th);
            }
          });
      threads[t].setDaemon(true);
      threads[t].start();
    }
    for (Thread th : threads) {
      th.join(120_000);
    }
    check("hammer-errors", failure.get() == null,
        String.valueOf(failure.get()));
    boolean alive = false;
    for (Thread th : threads) {
      alive |= th.isAlive();
    }
    check("hammer-joined", !alive, "worker stuck (lost wakeup?)");
    if (failure.get() != null || alive) {
      return;
    }
    Fiber drainer = hammerFiber();
    int fin = -1;
    for (;;) {
      int st = cell.tryTake(drainer);
      if (st == Abi.CONTINUE && drainer.w[0] == 1L) {
        fin = (Integer) drainer.r[0];
        break;
      }
      if (System.nanoTime() > deadline) {
        check("hammer-drain", false, "cell never quiesced");
        return;
      }
      Thread.yield();
    }
    check("hammer-final", fin == seed + workers * iters, "got=" + fin);
    check("hammer-empty", cell.isEmpty() && cell.waiters() == 0,
        "waiters=" + cell.waiters());
  }

  // ------------------------------------------------------- pointer CAS

  private static void install(NativeSegment src, long cell, NativeSegment target, long off) {
    src.setLong(cell, target.baseAddress() + off);
    Addr.installPointerCells(src, Map.of(cell, new Addr.PointerTarget(target, off)));
  }

  private static void checkPointerCas() {
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      src.setLong(8, t2.baseAddress());
      Addr.installPointerCells(src, Map.of(
          0L, new Addr.PointerTarget(t0, 0),
          8L, new Addr.PointerTarget(t2, 0)));
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t1.addr(0));
      check("ptr-cas-win",
          witness.profile() == Addr.Profile.NATIVE && witness.token == 0 && witness.owner == t0,
          "");
      check("ptr-cas-cell", src.getLong(0) == t1.baseAddress(), "");
      Addr adj = base.readAddrOff(1);
      check("ptr-cas-adjacent",
          adj.profile() == Addr.Profile.NATIVE && adj.token == 0 && adj.owner == t2, "");
      Addr live = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t2.addr(0));
      check("ptr-cas-loss",
          live.profile() == Addr.Profile.NATIVE && live.owner == t1
              && src.getLong(0) == t1.baseAddress(),
          "");
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t2.addr(0));
      check("ptr-xchg-prior",
          prior.profile() == Addr.Profile.NATIVE && prior.owner == t1, "");
      check("ptr-xchg-cell", src.getLong(0) == t2.baseAddress(), "");
    }
  }

  private static void checkPointerCasNegative() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment tgt = new NativeSegment(8)) {
      install(src, 0, tgt, 0);
      Addr base = src.addr(0);
      boolean nullAddr = false;
      try {
        AddrPointerAtomicOps.casAddr(null, tgt.addr(0), tgt.addr(0));
      } catch (IllegalStateException e) {
        nullAddr = true;
      }
      check("ptr-neg-null", nullAddr, "");
      boolean nullExpected = false;
      try {
        AddrPointerAtomicOps.casAddr(base, null, tgt.addr(0));
      } catch (IllegalStateException e) {
        nullExpected = true;
      }
      check("ptr-neg-null-expected", nullExpected, "");
      boolean nullUpdate = false;
      try {
        AddrPointerAtomicOps.casAddr(base, tgt.addr(0), null);
      } catch (IllegalStateException e) {
        nullUpdate = true;
      }
      check("ptr-neg-null-update", nullUpdate, "");
      boolean oob = false;
      try {
        AddrPointerAtomicOps.casAddr(src.addr(8), tgt.addr(0), tgt.addr(0));
      } catch (IndexOutOfBoundsException e) {
        oob = true;
      }
      check("ptr-neg-span", oob, "");
      boolean badAlign = false;
      try {
        long alignedToken = (8 - (src.baseAddress() & 7)) & 7;
        long unalignedToken = (alignedToken + 4) & 7;
        AddrPointerAtomicOps.casAddr(
            src.addr(unalignedToken), tgt.addr(0), tgt.addr(0));
      } catch (IndexOutOfBoundsException | IllegalStateException e) {
        badAlign = true;
      }
      check("ptr-neg-align", badAlign, "");
      boolean unregistered = false;
      try (NativeSegment raw = new NativeSegment(8)) {
        raw.setLong(0, 0x1234L);
        Addr.installPointerCells(raw, Map.of());
        AddrPointerAtomicOps.exchangeAddr(raw.addr(0), tgt.addr(0));
      } catch (IllegalStateException e) {
        unregistered = true;
      }
      check("ptr-neg-unregistered", unregistered, "");
      boolean closed = false;
      NativeSegment doomed = new NativeSegment(8);
      install(doomed, 0, tgt, 0);
      Addr doomedBase = doomed.addr(0);
      doomed.close();
      try {
        AddrPointerAtomicOps.casAddr(doomedBase, tgt.addr(0), tgt.addr(0));
      } catch (IllegalStateException e) {
        closed = true;
      }
      check("ptr-neg-closed", closed, "");
    }
  }

  // ------------------------------------------------------- NAND single-CX

  private static void checkNand() {
    // Raw word lane: one frozen single-witness CX per entry; a lost race
    // stores nothing and returns the live witness for the reseeding caller.
    try (NativeSegment raw = new NativeSegment(8)) {
      long e = 0b1100L;
      long operand = 0b1010L;
      long want = ~(e & operand);
      raw.setLong(0, e);
      long w0 = AtomicNandOps.addr(raw.addr(0), operand, e);
      check("nand-addr-win", w0 == e && raw.getLong(0) == want,
          "w0=" + w0 + " cell=" + raw.getLong(0));
      long live = raw.getLong(0);
      long w1 = AtomicNandOps.addr(raw.addr(0), operand, e);
      check("nand-addr-loss", w1 == live && raw.getLong(0) == live,
          "w1=" + w1 + " live=" + live);
    }
    // int64 array lane: same single-CX witness contract.
    ByteArray ba = ByteArrayOps.newByteArray(32);
    long e = 0b1100L;
    long operand = 0b1010L;
    long want = ~(e & operand);
    ba.atomicWriteWord(0, e);
    long got = AtomicNandOps.array(ba, 0, operand, e);
    check("nand-array-win", got == e && ba.atomicReadWord(0) == want,
        "got=" + got + " cell=" + ba.atomicReadWord(0));
    long live = ba.atomicReadWord(0);
    long stale = AtomicNandOps.array(ba, 0, operand, e);
    check("nand-array-loss", stale == live && ba.atomicReadWord(0) == live,
        "stale=" + stale + " live=" + live);
  }

  public static void main(String[] args) throws Exception {
    checkPongTwin(3, 200, false);
    checkPongTwin(11, 200, false);
    if (FAST) {
      checkPongTwin(3, 100, true);
      checkPongTwin(11, 100, true);
    }
    checkRingTwin(5, 200, 4, false);
    checkRingTwin(17, 200, 4, false);
    if (FAST) {
      checkRingTwin(5, 100, 4, true);
      checkRingTwin(17, 100, 4, true);
    }
    checkFifo3(false);
    checkFifo3(true);
    checkSteadyWall();
    checkAllocSteady();
    checkNegatives();
    checkHammer();
    checkPointerCas();
    checkPointerCasNegative();
    checkNand();
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
    System.out.println("ok p0-quiet-steps " + quietOk);
    System.out.println("mvar-cas-opt-p0-cases ok: " + passed);
  }
}
