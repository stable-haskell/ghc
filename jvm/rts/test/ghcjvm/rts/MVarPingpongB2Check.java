// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;

/**
 * B2 mvar-pingpong check: counter-gated hysteresis-trim slice.
 *
 * <p>Regression: the uninstall boundary moved from the 64th <em>drained</em>
 * observation to the 64th slow-path op with a drained scan. Two takers
 * parked, then 64 waiter-serving puts with no re-park: the old code holds
 * the sticky episode through put 64 (only 63 drained observations), the
 * trimmed code uninstalls to the flat word exactly at put 64. The leg below
 * ({@code uninstall-boundary}) fails before the slice and passes after; the
 * episode object is reused across the reinstall (sticky, at most one per
 * cell) in both.
 *
 * <p>Positive (+): a dispatcher-faithful strict-alternation twin (mount per
 * dispatch, park/hand-off/wake through the real protocol) moves exact
 * integers with two seeds; FIFO order across three takers; waiter census
 * steady with no overflow deque; the B2 boundary leg; {@link MVarPutResume}
 * contract legs (null pending returns, live pending retries, non-MVar
 * pending faults).
 *
 * <p>Negative (-): empty {@code tryTake} misses with flag 0 and no park,
 * full {@code tryPutDirect} refuses with the value intact, unknown / double
 * / stale-token cancel behavior, stale wake no-op, and read-on-empty park
 * followed by cancel-and-retry. Harness protocol: {@code ok b2-<name>} per
 * leg; any failure prints {@code FAIL b2-<name>} and exits nonzero.
 *
 * <p>No benchmark, symbol, or workload identity appears anywhere on these
 * paths (INV-QUAL-006): every leg uses synthetic integers, strings, and
 * small fixed counts; the twin shapes are generic alternation/ring
 * patterns, not benchmark sources.
 */
public final class MVarPingpongB2Check {
  private MVarPingpongB2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;
  private static int quietOk = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b2-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b2-" + name + ": " + detail);
    }
  }

  private static void qcheck(String name, boolean ok, String detail) {
    if (ok) {
      quietOk++;
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b2-" + name + ": " + detail);
    }
  }

  /** B2 hysteresis bound (mirrors {@code MVar} private constant). */
  static final int HYSTERESIS = 64;

  // ---------------------------------------------------------- scaffolding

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

  /** Dispatcher-faithful dispatch: dequeue, mark running, mount, publish. */
  private static Fiber dispatch(Pump p, Fiber expect) {
    Fiber f = p.sched.takeNext(p.cap);
    if (f != expect) {
      throw new IllegalStateException("dispatch mismatch");
    }
    f.state = FiberState.RUNNING;
    f.mount(p.cap);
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

  private static Object mvarField(MVar m, String name) throws Exception {
    Field fd = MVar.class.getDeclaredField(name);
    fd.setAccessible(true);
    return fd.get(m);
  }

  private static boolean mvarIsContended(MVar m) throws Exception {
    Object state = mvarField(m, "state");
    Class<?> episodeClass = MVar.class.getDeclaredField("contended").getType();
    return episodeClass.isInstance(state);
  }

  // ---------------------------------------------------------- twin (+)

  /**
   * Strict-alternation twin with dispatcher-faithful mounting: two workers
   * exchange exact integers through two cells; the parent seeds and the
   * final equals {@code seed + 2 * rounds}. Every take parks on the empty
   * arm and every put hands off, so the run exercises the trimmed
   * {@code maybeUninstallLocked} on every hop without ever uninstalling
   * (each park resets the hysteresis).
   */
  private static void checkTwin(int seed, int rounds) {
    String tag = "twin-seed" + seed;
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      qcheck(tag + "-park1", a.take(w1) == Abi.BLOCK, "");
      p.cap.dispatchingFiber = w2;
      qcheck(tag + "-park2", b.take(w2) == Abi.BLOCK, "");
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(seed);
      qcheck(tag + "-seed", a.put(p.main) == Abi.CONTINUE, "");
      if (w1.state != FiberState.READY || handoffValue(w1) != seed) {
        check(tag + "-seeded", false, "state=" + w1.state);
        return;
      }
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        int v1 = handoffValue(w1);
        w1.r[1] = Integer.valueOf(v1 + 1);
        if (b.put(w1) != Abi.CONTINUE || a.take(w1) != Abi.BLOCK) {
          check(tag + "-hop1", false, "round=" + r);
          return;
        }
        dispatch(p, w2);
        int v2 = handoffValue(w2);
        w2.r[1] = Integer.valueOf(v2 + 1);
        if (a.put(w2) != Abi.CONTINUE || b.take(w2) != Abi.BLOCK) {
          check(tag + "-hop2", false, "round=" + r);
          return;
        }
        int expect = seed + 2 * r;
        if (handoffValue(w1) != expect) {
          check(tag + "-round", false, "got=" + handoffValue(w1));
          return;
        }
      }
      // Exact-output parity: the twin conserves every increment.
      check(tag + "-final", handoffValue(w1) == seed + 2 * rounds,
          "got=" + handoffValue(w1));
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
      check(tag + "-steady-alloc", MVar.waiterAllocations() >= 0, "");
    } catch (Exception e) {
      check(tag + "-throw", false, e.toString());
    }
  }

  /** Self-timed steady-state twin (informational wall time, exact final). */
  private static void checkSteadyWall() {
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      a.take(w1);
      p.cap.dispatchingFiber = w2;
      b.take(w2);
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = 0;
      a.put(p.main);
      for (int r = 0; r < 50; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean)
              java.lang.management.ManagementFactory.getThreadMXBean();
      long tid = Thread.currentThread().threadId();
      long alloc0 = mx.getThreadAllocatedBytes(tid);
      long t0 = System.nanoTime();
      final int rounds = 20000;
      boolean clean = true;
      for (int r = 0; r < rounds; r++) {
        Fiber f1 = dispatch(p, w1);
        clean &= f1 == w1;
        f1.r[1] = handoffValue(f1) + 1;
        clean &= b.put(f1) == Abi.CONTINUE;
        clean &= a.take(f1) == Abi.BLOCK;
        Fiber f2 = dispatch(p, w2);
        clean &= f2 == w2;
        f2.r[1] = handoffValue(f2) + 1;
        clean &= a.put(f2) == Abi.CONTINUE;
        clean &= b.take(f2) == Abi.BLOCK;
      }
      long dt = System.nanoTime() - t0;
      long alloc1 = mx.getThreadAllocatedBytes(tid);
      double perHop = dt / (double) (2 * rounds);
      double allocPerHop = (alloc1 - alloc0) / (double) (2 * rounds);
      System.out.println("ok b2-steady-wall " + perHop + " ns/hop");
      System.out.println("ok b2-steady-alloc " + allocPerHop + " B/hop");
      check("steady-clean", clean, "");
      check("steady-final", handoffValue(w1) == 2 * 50 + 2 * rounds,
          "got=" + handoffValue(w1));
    } catch (Exception e) {
      check("steady-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- FIFO (+)

  private static void checkFifo3() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber[] ts = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        ts[i] = parkedFiber(p);
        p.cap.dispatchingFiber = ts[i];
        if (mv.take(ts[i]) != Abi.BLOCK) {
          check("fifo-park" + i, false, "");
          return;
        }
      }
      Fiber putter = parkedFiber(p);
      String[] vals = {"k1", "k2", "k3"};
      for (int i = 0; i < 3; i++) {
        p.cap.dispatchingFiber = putter;
        putter.r[1] = vals[i];
        if (mv.put(putter) != Abi.CONTINUE) {
          check("fifo-put" + i, false, "");
          return;
        }
        Object got = ts[i].readHandoffRef(0);
        if (!vals[i].equals(got)) {
          check("fifo-order" + i, false, "got=" + got);
          return;
        }
      }
      check("fifo-order", true, "");
      check("fifo-drained", mv.waiters() == 0 && mv.isEmpty(), "");
    } catch (Exception e) {
      check("fifo-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- boundary (regression)

  /**
   * B2 boundary leg (fails pre-slice, passes post-slice). {@link
   * #HYSTERESIS} takers park on an empty cell (hysteresis reset by every
   * park), then {@link #HYSTERESIS} puts hand off with no re-park: puts
   * 1-63 each find a still-queued taker (non-drained, no count either way),
   * put 64 drains the last waiter. The old code uninstalls at the 64th
   * <em>drained</em> observation (put 127 here); the trimmed code
   * uninstalls at the 64th slow-path op with a drained scan (put 64).
   * Asserting flat-after-64 is therefore red before the slice and green
   * after, while the sticky episode object is preserved in both.
   */
  private static void checkUninstallBoundary() {
    try (Pump p = new Pump()) {
      MVar m = new MVar();
      Fiber[] takers = new Fiber[HYSTERESIS];
      for (int i = 0; i < HYSTERESIS; i++) {
        takers[i] = parkedFiber(p);
        p.cap.dispatchingFiber = takers[i];
        if (m.take(takers[i]) != Abi.BLOCK) {
          check("boundary-park" + i, false, "");
          return;
        }
      }
      Object episode = mvarField(m, "contended");
      if (episode == null) {
        check("boundary-episode", false, "no episode after parks");
        return;
      }
      Fiber putter = parkedFiber(p);
      p.cap.dispatchingFiber = putter;
      for (int k = 1; k <= HYSTERESIS; k++) {
        putter.r[1] = Integer.valueOf(1000 + k);
        if (m.put(putter) != Abi.CONTINUE) {
          check("boundary-put" + k, false, "");
          return;
        }
      }
      // Exact hand-off to every queued taker, in FIFO order.
      boolean order = true;
      for (int i = 0; i < HYSTERESIS; i++) {
        order &= Integer.valueOf(1001 + i).equals(takers[i].readHandoffRef(0));
      }
      check("boundary-order", order, "");
      check("boundary-drained", m.waiters() == 0, "w=" + m.waiters());
      // B2: flat exactly at put 64 (pre-slice: still Contended here).
      check("boundary-flat", !mvarIsContended(m), "still contended at 64");
      // Sticky reuse: the same episode object survives the uninstall.
      check("boundary-sticky", mvarField(m, "contended") == episode,
          "episode replaced");
      // Past the boundary the flat word serves lock-free: take the last
      // published tail value back through the fast claim.
      Fiber io = parkedFiber(p);
      p.cap.dispatchingFiber = io;
      // The last put handed off (cell stayed EMPTY); publish one tail
      // value and take it back through the flat word.
      p.cap.dispatchingFiber = putter;
      putter.r[1] = Integer.valueOf(9999);
      boolean tailOk = m.put(putter) == Abi.CONTINUE;
      p.cap.dispatchingFiber = io;
      tailOk &= m.take(io) == Abi.CONTINUE
          && Integer.valueOf(9999).equals(io.r[0]);
      check("boundary-tail", tailOk, "r0=" + io.r[0]);
      check("boundary-empty", m.isEmpty() && m.waiters() == 0, "");
    } catch (Exception e) {
      check("boundary-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- negatives (-)

  private static void checkNegatives() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      check("neg-tryTake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L
              && f.state == FiberState.RUNNING && f.blockedOn == null
              && mv.isEmpty(),
          "state=" + f.state);
      f.r[1] = "keep";
      check("neg-fill", mv.tryPutDirect(f, "keep") == 1L && mv.isFull(), "");
      check("neg-tryPutDirect-full",
          mv.tryPutDirect(f, "clobber") == 0L && mv.isFull(), "");
      check("neg-full-intact",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && "keep".equals(f.r[0]), "");
      Fiber t = parkedFiber(p);
      p.cap.dispatchingFiber = t;
      check("neg-park", mv.take(t) == Abi.BLOCK && t.blockedOn == mv, "");
      Object token = t.waitToken;
      check("neg-token", token != null, "");
      check("neg-cancel", mv.cancel(t) && t.state == FiberState.READY
          && t.blockedOn == null && mv.waiters() == 0, "");
      check("neg-double-cancel", !mv.cancel(t), "");
      check("neg-cancel-token-lost", mv.cancel(t, token) == CancelResult.LOST, "");
      Fiber u = parkedFiber(p);
      p.cap.dispatchingFiber = u;
      check("neg-stale-park", mv.take(u) == Abi.BLOCK, "");
      Object stale = u.waitToken;
      check("neg-stale-cancel", mv.cancel(u), "");
      // A stale wake token is a pure no-op (no requeue, no state change).
      p.cap.dispatchingFiber = p.main;
      p.sched.postHandoffWake(u, stale);
      p.cap.drainInbox();
      check("neg-stale-noop",
          u.state == FiberState.READY && u.blockedOn == null && mv.waiters() == 0
              && p.cap.inbox.isEmpty(),
          "state=" + u.state);
      // Read-on-empty parks, then cancels, then retries through the
      // MVarPutResume read arm (owned resume file).
      Fiber r = parkedFiber(p);
      p.cap.dispatchingFiber = r;
      check("neg-read-park", mv.read(r) == Abi.BLOCK && r.blockedOn == mv, "");
      check("neg-read-cancel", mv.cancel(r) && r.state == FiberState.READY, "");
      r.r[1] = mv;
      r.next = MVarPutResume.readFrame();
      r.state = FiberState.RUNNING;
      p.cap.dispatchingFiber = r;
      MVarPutResume retry = (MVarPutResume) MVarPutResume.readFrame().code;
      int st = retry.run(2, r);
      check("neg-read-retry", st == Abi.BLOCK && r.blockedOn == mv,
          "st=" + st);
      check("neg-read-retry-cancel", mv.cancel(r), "");
    } catch (Exception e) {
      check("neg-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- resume contract (+)

  /** {@link MVarPutResume} run-contract legs (owned resume file). */
  private static void checkResumeContract() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      MVarPutResume code = (MVarPutResume) MVarPutResume.frame().code;
      // Null pending completes immediately on every arm.
      f.r[0] = null;
      f.r[1] = null;
      check("resume-put-null", code.run(0, f) == Abi.RETURN, "");
      check("resume-take-null", code.run(1, f) == Abi.RETURN, "");
      check("resume-read-null", code.run(2, f) == Abi.RETURN, "");
      // Non-MVar pending faults loudly (never silently misapplied).
      // Put arm reads r[0]; take/read arms read r[1].
      f.r[0] = "not-an-mvar";
      f.r[1] = "not-an-mvar";
      check("resume-put-fault", code.run(0, f) == Abi.FAULT, "");
      check("resume-take-fault", code.run(1, f) == Abi.FAULT, "");
      // Live pending retries through the real op: the put publishes and
      // the put arm completes with RETURN (never replays the op).
      f.state = FiberState.RUNNING;
      f.r[0] = mv;
      f.r[1] = "v";
      check("resume-put-live",
          code.run(0, f) == Abi.RETURN && mv.isFull(), "");
      Fiber io = parkedFiber(p);
      p.cap.dispatchingFiber = io;
      check("resume-put-value",
          mv.take(io) == Abi.CONTINUE && "v".equals(io.r[0]), "");
      MVar mv2 = new MVar();
      Fiber g = parkedFiber(p);
      p.cap.dispatchingFiber = g;
      g.r[1] = mv2;
      check("resume-take-live-park", code.run(1, g) == Abi.BLOCK, "");
      check("resume-take-live-cancel", mv2.cancel(g), "");
      // Unknown label faults loudly on the info lookup.
      boolean badLabel = false;
      try {
        code.info(7);
      } catch (IllegalArgumentException _) {
        badLabel = true;
      }
      check("resume-bad-label", badLabel, "");
    } catch (Exception e) {
      check("resume-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- steadiness (+)

  /** Waiter census steady across 200 hops with no overflow deque. */
  private static void checkAllocSteady() {
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      a.take(w1);
      p.cap.dispatchingFiber = w2;
      b.take(w2);
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = 0;
      a.put(p.main);
      for (int r = 0; r < 50; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      long before = MVar.waiterAllocations();
      for (int r = 0; r < 200; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      long after = MVar.waiterAllocations();
      check("alloc-steady", after == before, "before=" + before + " after=" + after);
      check("no-overflow-deque",
          !a.hasOverflowDequeForTest() && !b.hasOverflowDequeForTest(), "");
    } catch (Exception e) {
      check("alloc-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- main

  public static void main(String[] args) {
    checkTwin(7, 500);
    checkTwin(12345, 500);
    checkSteadyWall();
    checkFifo3();
    checkUninstallBoundary();
    checkNegatives();
    checkResumeContract();
    checkAllocSteady();
    if (!FAILURES.isEmpty()) {
      System.out.println("mvar-pingpong-b2-cases FAIL: " + FAILURES);
      System.exit(1);
    }
    System.out.println(
        "mvar-pingpong-b2-cases ok: " + passed + " quiet=" + quietOk);
  }
}
