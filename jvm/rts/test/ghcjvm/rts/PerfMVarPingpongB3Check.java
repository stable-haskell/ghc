// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;

/**
 * B3 mvar-pingpong check: hot/cold inline-budget splits slice.
 *
 * <p>The slice (See Note [B3 Hot-Cold Inline Splits] in {@link MVar}) keeps
 * every hot check inline and outlines its cold tail: the already-installed
 * episode hit ({@code ensureContendedCold}), the uninstall counter gate
 * ({@code uninstallColdLocked}), the single-waiter slot polls
 * ({@code pollTakerDeque}/{@code pollPutterDeque}), the reader-broadcast
 * call guard in {@code putIntoEmptyLocked}, the {@link MVarPutResume}
 * pending selection, and the {@link FunctionalInterface} pin on
 * {@link Waker}. (The take-park staging stays duplicated in {@code takeSlow}
 * on purpose: the Wave42 gate pins {@code takeSlow} above the C2 inline
 * budget so it never inlines into {@code take}.) Pure code motion:
 * same locks, order, volatile/CAS operations, waiter FIFO, trace lines, and
 * bank writes (INV-RTS-001..004, INV-HEAP-002, INV-STACK-001..005). Zero new
 * flags, zero benchmark/symbol/workload identity (INV-QUAL-006).
 *
 * <p>Regression: the split shape exists only with the slice (the
 * {@code split-shape} leg fails before it via reflection); the
 * multi-fiber contention twins conserve exact values; the waiter fast path
 * allocates no fresh waiter across steady hops; the steady wall/alloc lines
 * feed the paired A/B leg. No benchmark, symbol, or workload identity
 * appears anywhere on these paths (INV-QUAL-006): every leg uses synthetic
 * integers, strings, and small fixed counts.
 *
 * <p>Positive (+): empty/full transitions, tryTake/tryPut/tryRead/read,
 * take+put swap composition, null-payload round-trip, deterministic
 * multi-producer multi-consumer conservation, a three-fiber ring, throwTo
 * cancellation while blocked (async unlink + cell consistency +
 * documented payload preservation), MVarPutResume contract legs, and the
 * retained MVar checks on both flag modes.
 *
 * <p>Negative (-): null pending completes on every resume arm, non-MVar
 * pending faults loudly, stale wakeups are pure no-ops, unknown /
 * double / stale-token cancels lose cleanly, an interrupted waiter
 * re-parks and still receives its value (no lost wakeup, no deadlock),
 * and a take with no producer stays parked until cancelled. Harness
 * protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero.
 */
public final class PerfMVarPingpongB3Check {
  private PerfMVarPingpongB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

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
    Class<?> episodeClass = Class.forName("ghcjvm.rts.MVar$Contended");
    return episodeClass.isInstance(state);
  }

  // ---------------------------------------------------------- regression: split shape

  /**
   * B3 split shape (fails pre-slice, passes post-slice): the hot/cold
   * outlines exist with their exact arities, and {@link Waker} carries the
   * single-method pin. Pure shape pin — behavior is asserted by the legs
   * below.
   */
  private static void checkSplitShape() {
    try {
      Method ensureCold =
          MVar.class.getDeclaredMethod("ensureContendedCold", Object.class);
      check("split-ensure", ensureCold.getReturnType().getName().endsWith("MVar$Contended"), "");
      Class<?> contended = Class.forName("ghcjvm.rts.MVar$Contended");
      MVar.class.getDeclaredMethod("uninstallColdLocked", contended);
      check("split-uninstall", true, "");
      MVar.class.getDeclaredMethod("pollTakerDeque");
      MVar.class.getDeclaredMethod("pollPutterDeque");
      check("split-polls", true, "");
      check("split-waker",
          Waker.class.isAnnotationPresent(FunctionalInterface.class)
              && Waker.class.getMethods().length == 1, "");
    } catch (ReflectiveOperationException e) {
      check("split-shape", false, e.toString());
    }
  }

  // ---------------------------------------------------------- regression: twins

  /** Strict-alternation twin with dispatcher-faithful mounting. */
  private static void checkTwin(int seed, int rounds, String tag) {
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      if (a.take(w1) != Abi.BLOCK) {
        check(tag + "-park1", false, "");
        return;
      }
      p.cap.dispatchingFiber = w2;
      if (b.take(w2) != Abi.BLOCK) {
        check(tag + "-park2", false, "");
        return;
      }
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(seed);
      if (a.put(p.main) != Abi.CONTINUE) {
        check(tag + "-seed", false, "");
        return;
      }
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
        if (handoffValue(w1) != seed + 2 * r) {
          check(tag + "-round", false, "got=" + handoffValue(w1));
          return;
        }
      }
      check(tag + "-final", handoffValue(w1) == seed + 2 * rounds,
          "got=" + handoffValue(w1));
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    } catch (Exception e) {
      check(tag + "-throw", false, e.toString());
    }
  }

  /** Three-fiber ring: multi-fiber contention stress with exact final. */
  private static void checkRing(int seed, int rounds) {
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      MVar c = new MVar();
      Fiber f0 = parkedFiber(p);
      Fiber f1 = parkedFiber(p);
      Fiber f2 = parkedFiber(p);
      p.cap.dispatchingFiber = f0;
      if (a.take(f0) != Abi.BLOCK) {
        check("ring-park0", false, "");
        return;
      }
      p.cap.dispatchingFiber = f1;
      if (b.take(f1) != Abi.BLOCK) {
        check("ring-park1", false, "");
        return;
      }
      p.cap.dispatchingFiber = f2;
      if (c.take(f2) != Abi.BLOCK) {
        check("ring-park2", false, "");
        return;
      }
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(seed);
      if (a.put(p.main) != Abi.CONTINUE) {
        check("ring-seed", false, "");
        return;
      }
      for (int r = 0; r < rounds; r++) {
        dispatch(p, f0);
        f0.r[1] = Integer.valueOf(handoffValue(f0) + 1);
        if (b.put(f0) != Abi.CONTINUE || a.take(f0) != Abi.BLOCK) {
          check("ring-hop0", false, "round=" + r);
          return;
        }
        dispatch(p, f1);
        f1.r[1] = Integer.valueOf(handoffValue(f1) + 1);
        if (c.put(f1) != Abi.CONTINUE || b.take(f1) != Abi.BLOCK) {
          check("ring-hop1", false, "round=" + r);
          return;
        }
        dispatch(p, f2);
        f2.r[1] = Integer.valueOf(handoffValue(f2) + 1);
        if (a.put(f2) != Abi.CONTINUE || c.take(f2) != Abi.BLOCK) {
          check("ring-hop2", false, "round=" + r);
          return;
        }
      }
      check("ring-final", handoffValue(f0) == seed + 3 * rounds,
          "got=" + handoffValue(f0));
      check("ring-cells", a.isEmpty() && b.isEmpty() && c.isEmpty(), "");
    } catch (Exception e) {
      check("ring-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- regression: FIFO

  /** FIFO across three parked takers (exercises the slot + deque split). */
  private static void checkFifoTakers() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber[] ts = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        ts[i] = parkedFiber(p);
        p.cap.dispatchingFiber = ts[i];
        if (mv.take(ts[i]) != Abi.BLOCK) {
          check("fifo-taker-park" + i, false, "");
          return;
        }
      }
      Fiber putter = parkedFiber(p);
      String[] vals = {"k1", "k2", "k3"};
      for (int i = 0; i < 3; i++) {
        p.cap.dispatchingFiber = putter;
        putter.r[1] = vals[i];
        if (mv.put(putter) != Abi.CONTINUE) {
          check("fifo-taker-put" + i, false, "");
          return;
        }
        if (!vals[i].equals(ts[i].readHandoffRef(0))) {
          check("fifo-taker-order" + i, false, "got=" + ts[i].readHandoffRef(0));
          return;
        }
      }
      check("fifo-taker-order", true, "");
      check("fifo-taker-drained", mv.waiters() == 0 && mv.isEmpty(), "");
    } catch (Exception e) {
      check("fifo-taker-throw", false, e.toString());
    }
  }

  /**
   * FIFO across three parked putters via take-refill (exercises the putter
   * slot + deque split): every take refills from the oldest putter and the
   * cell stays FULL until the queue drains.
   */
  private static void checkFifoPutters() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber seed = parkedFiber(p);
      p.cap.dispatchingFiber = seed;
      seed.r[1] = "seed";
      if (mv.put(seed) != Abi.CONTINUE || !mv.isFull()) {
        check("fifo-put-seed", false, "");
        return;
      }
      Fiber[] ps = new Fiber[3];
      String[] vals = {"p0", "p1", "p2"};
      for (int i = 0; i < 3; i++) {
        ps[i] = parkedFiber(p);
        p.cap.dispatchingFiber = ps[i];
        ps[i].r[1] = vals[i];
        if (mv.put(ps[i]) != Abi.BLOCK) {
          check("fifo-put-park" + i, false, "");
          return;
        }
      }
      Fiber io = parkedFiber(p);
      p.cap.dispatchingFiber = io;
      // Take the seed, then each putter payload in FIFO order; the cell
      // stays FULL until the last putter drains.
      String[] expect = {"seed", "p0", "p1"};
      for (int i = 0; i < 3; i++) {
        if (mv.take(io) != Abi.CONTINUE || !expect[i].equals(io.r[0])) {
          check("fifo-put-take" + i, false, "got=" + io.r[0]);
          return;
        }
        if (!mv.isFull()) {
          check("fifo-put-still-full" + i, false, "");
          return;
        }
      }
      if (mv.take(io) != Abi.CONTINUE || !"p2".equals(io.r[0]) || !mv.isEmpty()) {
        check("fifo-put-tail", false, "got=" + io.r[0]);
        return;
      }
      check("fifo-put-order", true, "");
      check("fifo-put-drained", mv.waiters() == 0 && mv.isEmpty(), "");
    } catch (Exception e) {
      check("fifo-put-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- regression: zero-alloc fast paths

  /**
   * Uncontended flat-word hammering allocates no fresh waiter and never
   * installs an episode: the zero-alloc fast path without queue/list work.
   */
  private static void checkFlatZeroAlloc() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber io = parkedFiber(p);
      p.cap.dispatchingFiber = io;
      // Warm the flat path, then measure waiter allocation across 10k
      // uncontended put/take pairs (never contended: no waiter ever parks).
      for (int i = 0; i < 100; i++) {
        io.r[1] = Integer.valueOf(i);
        if (mv.put(io) != Abi.CONTINUE || mv.take(io) != Abi.CONTINUE
            || !Integer.valueOf(i).equals(io.r[0])) {
          check("flat-warm", false, "i=" + i);
          return;
        }
      }
      long before = MVar.waiterAllocations();
      for (int i = 0; i < 10_000; i++) {
        io.r[1] = Integer.valueOf(i);
        if (mv.put(io) != Abi.CONTINUE) {
          check("flat-put", false, "i=" + i);
          return;
        }
        if (mv.take(io) != Abi.CONTINUE || !Integer.valueOf(i).equals(io.r[0])) {
          check("flat-take", false, "i=" + i + " got=" + io.r[0]);
          return;
        }
      }
      long after = MVar.waiterAllocations();
      check("flat-final", Integer.valueOf(9999).equals(io.r[0]), "");
      check("flat-zero-waiter-alloc", after == before,
          "before=" + before + " after=" + after);
      check("flat-never-contended", !mvarIsContended(mv), "");
      check("flat-empty", mv.isEmpty() && mv.waiters() == 0, "");
    } catch (Exception e) {
      check("flat-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- regression: steady wall/alloc

  /**
   * Self-timed steady-state twin: wall time is evidence only (shared-host
   * nondeterminism), allocation is the hard budget. {@code onlyLong} runs
   * the long phase for the PrintInlining proof leg.
   */
  private static void checkSteady(boolean onlyLong) {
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
      int warm = onlyLong ? 20_000 : 500;
      int rounds = onlyLong ? 300_000 : 60_000;
      for (int r = 0; r < warm; r++) {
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
      long before = MVar.waiterAllocations();
      long t0 = System.nanoTime();
      for (int r = 0; r < rounds; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      long dt = System.nanoTime() - t0;
      long after = MVar.waiterAllocations();
      long alloc1 = mx.getThreadAllocatedBytes(tid);
      double perHop = dt / (double) (2 * rounds);
      double allocPerHop = (alloc1 - alloc0) / (double) (2 * rounds);
      System.out.println("ok b3-steady-wall " + perHop + " ns/hop");
      System.out.println("ok b3-steady-alloc " + allocPerHop + " B/hop");
      if (!onlyLong) {
        check("steady-final", handoffValue(w1) == 2 * warm + 2 * rounds,
            "got=" + handoffValue(w1));
        check("steady-alloc-zero-waiter", after == before,
            "before=" + before + " after=" + after);
        check("steady-no-overflow-deque",
            !a.hasOverflowDequeForTest() && !b.hasOverflowDequeForTest(), "");
      }
    } catch (Exception e) {
      check("steady-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- positive (+)

  /** Empty/full transitions across every try/put/take entry. */
  private static void checkEmptyFull() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      check("plus-start-empty", mv.isEmpty() && !mv.isFull(), "");
      check("plus-tryTake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L
              && f.state == FiberState.RUNNING && f.blockedOn == null,
          "");
      check("plus-tryRead-empty-flag",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 0L, "");
      f.r[1] = "v";
      check("plus-tryPut-empty",
          mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L && mv.isFull(), "");
      Fiber g = parkedFiber(p);
      p.cap.dispatchingFiber = g;
      g.r[1] = "clobber";
      check("plus-tryPut-full",
          mv.tryPut(g) == Abi.CONTINUE && g.w[0] == 0L && mv.isFull(), "");
      check("plus-full-intact",
          mv.tryTake(g) == Abi.CONTINUE && g.w[0] == 1L && "v".equals(g.r[0])
              && mv.isEmpty(), "");
      check("plus-end-empty", mv.isEmpty() && mv.waiters() == 0, "");
    } catch (Exception e) {
      check("plus-emptyfull-throw", false, e.toString());
    }
  }

  /** readMVar#/tryReadMVar# observe without consuming. */
  private static void checkRead() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      check("plus-read-empty-miss", mv.tryReadSyncFast(f) == MVar.FAST_MISS
          || (mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 0L), "");
      check("plus-read-park", mv.read(f) == Abi.BLOCK && f.blockedOn == mv, "");
      check("plus-read-cancel", mv.cancel(f) && mv.waiters() == 0, "");
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      w.r[1] = "kept";
      check("plus-read-fill", mv.put(w) == Abi.CONTINUE && mv.isFull(), "");
      p.cap.dispatchingFiber = f;
      check("plus-read-full",
          mv.read(f) == Abi.CONTINUE && "kept".equals(f.r[0]) && mv.isFull(), "");
      check("plus-tryRead-full",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 1L
              && "kept".equals(f.r[0]) && mv.isFull(), "");
      check("plus-read-nonconsuming",
          mv.take(f) == Abi.CONTINUE && "kept".equals(f.r[0])
              && mv.isEmpty(), "");
    } catch (Exception e) {
      check("plus-read-throw", false, e.toString());
    }
  }

  /** take+put swap composition (the swapMVar# shape) with exact values. */
  private static void checkSwap() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      f.r[1] = "old";
      if (mv.put(f) != Abi.CONTINUE) {
        check("plus-swap-fill", false, "");
        return;
      }
      Object prev;
      if (mv.take(f) != Abi.CONTINUE) {
        check("plus-swap-take", false, "");
        return;
      }
      prev = f.r[0];
      f.r[1] = "new";
      if (mv.put(f) != Abi.CONTINUE) {
        check("plus-swap-put", false, "");
        return;
      }
      if (mv.take(f) != Abi.CONTINUE) {
        check("plus-swap-retake", false, "");
        return;
      }
      check("plus-swap-values",
          "old".equals(prev) && "new".equals(f.r[0]) && mv.isEmpty(), "");
    } catch (Exception e) {
      check("plus-swap-throw", false, e.toString());
    }
  }

  /** Null payload round-trips through the NULL_VALUE encoding. */
  private static void checkNullPayload() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      f.r[1] = null;
      check("plus-null-put", mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
      check("plus-null-take",
          mv.take(f) == Abi.CONTINUE && f.r[0] == null && mv.isEmpty(), "");
    } catch (Exception e) {
      check("plus-null-throw", false, e.toString());
    }
  }

  /**
   * Deterministic multi-producer multi-consumer conservation: two producers
   * feed disjoint ranges through one cell to two consumers in FIFO order;
   * every value arrives exactly once.
   */
  private static void checkMpmc() {
    final int n = 100;
    try (Pump p = new Pump()) {
      MVar m = new MVar();
      Fiber c0 = parkedFiber(p);
      Fiber c1 = parkedFiber(p);
      Fiber p0 = parkedFiber(p);
      Fiber p1 = parkedFiber(p);
      p.cap.dispatchingFiber = c0;
      if (m.take(c0) != Abi.BLOCK) {
        check("mpmc-park0", false, "");
        return;
      }
      p.cap.dispatchingFiber = c1;
      if (m.take(c1) != Abi.BLOCK) {
        check("mpmc-park1", false, "");
        return;
      }
      long sum0 = 0;
      long sum1 = 0;
      for (int i = 0; i < n; i++) {
        p.cap.dispatchingFiber = p0;
        p0.r[1] = Integer.valueOf(1000 + i);
        if (m.put(p0) != Abi.CONTINUE) {
          check("mpmc-put0", false, "i=" + i);
          return;
        }
        if (c0.state != FiberState.READY || !(c0.readHandoffRef(0) instanceof Integer)) {
          check("mpmc-got0", false, "i=" + i + " state=" + c0.state);
          return;
        }
        sum0 += handoffValue(c0);
        dispatch(p, c0);
        if (m.take(c0) != Abi.BLOCK) {
          check("mpmc-repark0", false, "i=" + i);
          return;
        }
        p.cap.dispatchingFiber = p1;
        p1.r[1] = Integer.valueOf(2000 + i);
        if (m.put(p1) != Abi.CONTINUE) {
          check("mpmc-put1", false, "i=" + i);
          return;
        }
        if (c1.state != FiberState.READY || !(c1.readHandoffRef(0) instanceof Integer)) {
          check("mpmc-got1", false, "i=" + i + " state=" + c1.state);
          return;
        }
        sum1 += handoffValue(c1);
        dispatch(p, c1);
        if (m.take(c1) != Abi.BLOCK) {
          check("mpmc-repark1", false, "i=" + i);
          return;
        }
      }
      long expect0 = 100L * 1000 + (long) n * (n - 1) / 2;
      long expect1 = 100L * 2000 + (long) n * (n - 1) / 2;
      check("mpmc-sum0", sum0 == expect0, "got=" + sum0);
      check("mpmc-sum1", sum1 == expect1, "got=" + sum1);
      check("mpmc-parked", m.waiters() == 2 && m.isEmpty(), "");
      check("mpmc-cancel0", m.cancel(c0) && m.cancel(c1), "");
      check("mpmc-drained", m.waiters() == 0, "");
    } catch (Exception e) {
      check("mpmc-throw", false, e.toString());
    }
  }

  /**
   * throwTo cancellation while blocked (INV-RTS-002): the async unlink
   * path ({@link Fiber#clearBlockForAsync}) removes the waiter, keeps the
   * cell consistent, preserves the staged put payload for retry (the
   * documented {@link MVarPutResume} contract), and the waiter re-parks
   * cleanly.
   */
  private static void checkThrowToCancel() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber t = parkedFiber(p);
      p.cap.dispatchingFiber = t;
      if (mv.take(t) != Abi.BLOCK) {
        check("async-park", false, "");
        return;
      }
      CancelResult cr = t.clearBlockForAsync();
      check("async-unlink",
          cr == CancelResult.REMOVED && mv.waiters() == 0
              && t.state == FiberState.READY && t.blockedOn == null
              && mv.isEmpty(),
          "cr=" + cr + " waiters=" + mv.waiters());
      // The putter side: a blocked put unlinks with its payload preserved
      // for retry (see MVarPutResume: "Queue removal for async cancellation
      // preserves both [registers] so an AP_STACK can retry the put").
      Fiber seed = parkedFiber(p);
      p.cap.dispatchingFiber = seed;
      seed.r[1] = "seed";
      if (mv.put(seed) != Abi.CONTINUE) {
        check("async-fill", false, "");
        return;
      }
      Fiber q = parkedFiber(p);
      p.cap.dispatchingFiber = q;
      q.r[1] = "qp";
      if (mv.put(q) != Abi.BLOCK) {
        check("async-put-park", false, "");
        return;
      }
      CancelResult crq = q.clearBlockForAsync();
      check("async-put-unlink",
          crq == CancelResult.REMOVED && mv.waiters() == 0 && mv.isFull(),
          "cr=" + crq + " waiters=" + mv.waiters());
      check("async-put-payload-preserved", "qp".equals(q.readHandoffRef(1)),
          "got=" + q.readHandoffRef(1));
      // The interrupted taker re-parks and still receives its value: no
      // lost wakeup, no deadlock. Drain the seed first (the cell is FULL
      // from the fill above), then re-park t on the empty cell.
      Fiber drain = parkedFiber(p);
      p.cap.dispatchingFiber = drain;
      if (mv.take(drain) != Abi.CONTINUE || !"seed".equals(drain.r[0])) {
        check("async-drain", false, "got=" + drain.r[0]);
        return;
      }
      p.cap.dispatchingFiber = t;
      t.state = FiberState.RUNNING;
      if (mv.take(t) != Abi.BLOCK) {
        check("async-repark", false, "");
        return;
      }
      p.cap.dispatchingFiber = seed;
      seed.r[1] = "after";
      if (mv.put(seed) != Abi.CONTINUE || t.state != FiberState.READY
          || !"after".equals(t.readHandoffRef(0))) {
        check("async-redeliver", false, "state=" + t.state);
        return;
      }
      check("async-redeliver-ok", true, "");
    } catch (Exception e) {
      check("async-throw", false, e.toString());
    }
  }

  /** {@link MVarPutResume} run-contract legs (owned resume file). */
  private static void checkResumeContract() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      MVarPutResume code = (MVarPutResume) MVarPutResume.frame().code;
      f.r[0] = null;
      f.r[1] = null;
      check("resume-put-null", code.run(0, f) == Abi.RETURN, "");
      check("resume-take-null", code.run(1, f) == Abi.RETURN, "");
      check("resume-read-null", code.run(2, f) == Abi.RETURN, "");
      f.r[0] = "not-an-mvar";
      f.r[1] = "not-an-mvar";
      check("resume-put-fault", code.run(0, f) == Abi.FAULT, "");
      check("resume-take-fault", code.run(1, f) == Abi.FAULT, "");
      check("resume-read-fault", code.run(2, f) == Abi.FAULT, "");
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

  // ---------------------------------------------------------- negatives (-)

  private static void checkNegatives() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      // Null MVar pending completes immediately on every arm (null
      // MVar/closure handled, never a fault).
      f.r[0] = null;
      f.r[1] = null;
      MVarPutResume code = (MVarPutResume) MVarPutResume.frame().code;
      check("neg-null-put", code.run(0, f) == Abi.RETURN, "");
      check("neg-null-take", code.run(1, f) == Abi.RETURN, "");
      check("neg-null-read", code.run(2, f) == Abi.RETURN, "");
      // A take with no producer stays parked (no spurious completion,
      // no deadlock trip): the waiter is real and cancellable.
      Fiber t = parkedFiber(p);
      p.cap.dispatchingFiber = t;
      check("neg-park", mv.take(t) == Abi.BLOCK && t.blockedOn == mv
          && mv.waiters() == 1, "");
      Object token = t.waitToken;
      check("neg-token", token != null, "");
      // Unknown-fiber and double cancels fail closed.
      Fiber stranger = parkedFiber(p);
      check("neg-stranger-cancel", !mv.cancel(stranger), "");
      check("neg-cancel", mv.cancel(t) && t.state == FiberState.READY
          && t.blockedOn == null && mv.waiters() == 0, "");
      check("neg-double-cancel", !mv.cancel(t), "");
      check("neg-stale-token-lost", mv.cancel(t, token) == CancelResult.LOST, "");
      // Stale wakeup after cancel is a pure no-op.
      Fiber u = parkedFiber(p);
      p.cap.dispatchingFiber = u;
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
      // Full-cell tryPutDirect refuses with the value intact.
      p.cap.dispatchingFiber = f;
      check("neg-fill", mv.tryPutDirect(f, "keep") == 1L && mv.isFull(), "");
      check("neg-tryPutDirect-full",
          mv.tryPutDirect(f, "clobber") == 0L && mv.isFull(), "");
      check("neg-full-intact",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && "keep".equals(f.r[0]), "");
      // Interrupted waiter re-parks and receives: fail closed, then recover.
      Fiber v = parkedFiber(p);
      p.cap.dispatchingFiber = v;
      check("neg-repark-park", mv.take(v) == Abi.BLOCK, "");
      check("neg-repark-unlink", v.clearBlockForAsync() == CancelResult.REMOVED, "");
      v.state = FiberState.RUNNING;
      p.cap.dispatchingFiber = v;
      check("neg-repark-again", mv.take(v) == Abi.BLOCK && mv.waiters() == 1, "");
      p.cap.dispatchingFiber = f;
      f.r[1] = "rescue";
      check("neg-repark-deliver",
          mv.put(f) == Abi.CONTINUE && v.state == FiberState.READY
              && "rescue".equals(v.readHandoffRef(0)),
          "state=" + v.state);
      check("neg-end-clean", mv.waiters() == 0 && mv.isEmpty(), "");
    } catch (Exception e) {
      check("neg-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- main

  /**
   * Runs every leg by default. {@code steady-only} runs just the long
   * steady phase (for the PrintInlining proof leg, which needs a hot
   * compilation of the steady trajectory).
   */
  public static void main(String[] args) {
    boolean onlyLong = args.length > 0 && "steady-only".equals(args[0]);
    if (onlyLong) {
      checkSteady(true);
      if (!FAILURES.isEmpty()) {
        System.out.println("mvar-pingpong-b3-cases FAIL: " + FAILURES);
        System.exit(1);
      }
      System.out.println("mvar-pingpong-b3-steady ok");
      return;
    }
    checkSplitShape();
    checkTwin(7, 500, "twin-seed7");
    checkTwin(12345, 500, "twin-seed12345");
    checkRing(5, 300);
    checkFifoTakers();
    checkFifoPutters();
    checkFlatZeroAlloc();
    checkSteady(false);
    checkEmptyFull();
    checkRead();
    checkSwap();
    checkNullPayload();
    checkMpmc();
    checkThrowToCancel();
    checkResumeContract();
    checkNegatives();
    if (!FAILURES.isEmpty()) {
      System.out.println("mvar-pingpong-b3-cases FAIL: " + FAILURES);
      System.exit(1);
    }
    System.out.println("mvar-pingpong-b3-cases ok: " + passed);
  }
}
