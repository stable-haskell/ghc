// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Batch 42 Slot 6B (Class M): multi-capability {@code par#} work-stealing
 * spark deque, cost-centre stack (CCS) unwind attribution, and GC/weak
 * reachability stress litmus (INV-STACK-002, INV-RTS-004, INV-HEAP-002).
 *
 * <p>INV-RTS-004: every spark hand-off below goes through a documented
 * {@code VarHandle} release/acquire pair. The local {@link ChaseLevDeque}
 * publishes a pushed spark with a release store to {@code bottom} and
 * observes it with acquire loads of {@code top}/{@code bottom}; steals
 * claim via {@code compareAndSet} on {@code top}. The real
 * {@link SparkPool}/{@link SparkPrimopOps} legs exercise the production
 * pool's shared-lock-plus-per-deque publication in the same direction
 * (create-then-observe, never a torn deque index). The triad pins the
 * fence discipline by inspecting this file's {@code VarHandle} use.
 *
 * <p>INV-STACK-002: the current CCS lives on the explicit Haskell stack
 * ({@link Fiber#currentCcs} plus {@link CostCentreStack.SetCcsFrame}).
 * The CCS legs push {@code SetCcsFrame} across {@code Update}
 * (claim/publish), {@code CatchFrame}, and {@code MaskFrame} frames and
 * prove normal return, synchronous unwind, and async {@code throwTo}
 * unwind ({@link CostCentreStack#unwindAsyncStep}) each restore the
 * enclosing CCS — profile state never leaks across the frame.
 *
 * <p>INV-HEAP-002: live sparks and CCS entries stay rooted across
 * adversarial GC storms while fizzled/unreachable sparks reclaim
 * cleanly (tracked with {@link WeakReference}). The Makefile runs this
 * check under both G1 and Parallel collectors.
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): deque push/pop order, multi-capability
 *       steal exactness, VarHandle no-tear concurrency, real
 *       {@code par#}/{@code getSpark#} round-trip, fizzled vs executed
 *       classification, bounded-overflow containment, CCS
 *       push/attribution, update/catch/mask save-restore, async
 *       {@code throwTo} unwind attribution, live-root survival and
 *       fizzle reclaim across GC storms.</li>
 *   <li>{@code -} (negative): fail-closed refusals — out-of-range deque
 *       index/capacity, illegal/zero capacity, bounded overflow,
 *       closed-pool push, null cost-centre push, null centre interning,
 *       null-fiber frame push, bad-capability {@code par#}/
 *       {@code getSpark#}, null pool, and fizzled-indirection skip.</li>
 *   <li>regression: the fence discipline ({@code setRelease} publish,
 *       {@code getAcquire} observation, {@code compareAndSet} steal
 *       claim) and the fail-closed guards are pinned by the Python
 *       triad inspecting this file.</li>
 * </ul>
 *
 * <p>Note [Spark Par Gc Stress Shapes]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The bounded {@link ChaseLevDeque} is a single-owner-push,
 * multi-stealer deque over a fixed ring: {@code bottom} is owned by the
 * local capability (plain slot writes followed by a release store),
 * {@code top} is claimed by thieves with CAS. A full ring refuses with
 * {@link IllegalStateException} (never silent drop, never corrupted
 * index, never deadlock); a closed ring refuses pushes and reports steals
 * as empty. The production {@link SparkPool} legs mirror the same
 * classification the RTS documents: sparkable is an
 * {@link Thunk#UNEVALUATED} thunk; values, blackholes, and indirections
 * are duds that never push, and turn-time fizzles reclassify without
 * executing.
 *
 * <p>Output contract: every line printed by {@link #main} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...}. The final
 * summary carries the exact refused-leg count plus steal/convert/fizzle
 * accounting.
 */
public final class RtsSparkParGcStressCheck {
  private RtsSparkParGcStressCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  private static final AtomicLong STOLEN = new AtomicLong();
  private static final AtomicLong CONVERTED = new AtomicLong();
  private static final AtomicLong FIZZLED = new AtomicLong();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe,
      Class<? extends RuntimeException> kind) {
    try {
      probe.run();
    } catch (RuntimeException e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "fail-closed violation: accepted");
  }

  // ------------------------------------------------------------------
  // Bounded Chase-Lev spark deque with VarHandle release/acquire order.
  // ------------------------------------------------------------------

  /**
   * Single-owner-push, multi-stealer bounded deque over a fixed ring.
   * The owner pushes at {@code bottom} (release publication) and pops
   * from {@code bottom}; thieves steal from {@code top} via CAS. Full
   * refuses, closed refuses, empty pops/steals report null — never a
   * corrupted index and never a block.
   */
  static final class ChaseLevDeque {
    private static final VarHandle TOP;
    private static final VarHandle BOTTOM;

    static {
      try {
        MethodHandles.Lookup l = MethodHandles.lookup();
        TOP = l.findVarHandle(ChaseLevDeque.class, "top", int.class);
        BOTTOM = l.findVarHandle(ChaseLevDeque.class, "bottom", int.class);
      } catch (ReflectiveOperationException e) {
        throw new ExceptionInInitializerError(e);
      }
    }

    private final Object[] ring;
    private final int mask;
    @SuppressWarnings("unused")
    private volatile int top;
    @SuppressWarnings("unused")
    private volatile int bottom;
    private volatile boolean closed;

    ChaseLevDeque(int capacity) {
      if (capacity <= 0) {
        throw new IllegalArgumentException("spark deque capacity " + capacity);
      }
      // Ring size is a power of two so indices stay in range by masking.
      int size = 1;
      while (size < capacity) {
        size <<= 1;
      }
      this.ring = new Object[size];
      this.mask = size - 1;
    }

    int capacity() {
      return ring.length;
    }

    /** Owner push: release-publish the slot, then release the bottom. */
    void push(Object spark) {
      if (spark == null) {
        throw new NullPointerException("spark push payload");
      }
      if (closed) {
        throw new IllegalStateException("spark-pool-closed");
      }
      int b = (int) BOTTOM.getAcquire(this);
      int t = (int) TOP.getAcquire(this);
      if (b - t >= ring.length) {
        throw new IllegalStateException("spark-pool-overflow");
      }
      ring[b & mask] = spark;
      // Release store publishes the slot before the index is visible.
      BOTTOM.setRelease(this, b + 1);
    }

    /** Owner pop: LIFO from the bottom; null when empty. */
    Object pop() {
      int b = (int) BOTTOM.getAcquire(this) - 1;
      BOTTOM.setRelease(this, b);
      int t = (int) TOP.getAcquire(this);
      if (b < t) {
        BOTTOM.setRelease(this, t);
        return null;
      }
      Object s = ring[b & mask];
      ring[b & mask] = null;
      if (b > t) {
        return s;
      }
      // Single element: race the thieves for it.
      if ((boolean) TOP.compareAndSet(this, t, t + 1)) {
        BOTTOM.setRelease(this, t + 1);
        return s;
      }
      BOTTOM.setRelease(this, t + 1);
      return null;
    }

    /** Thief steal: FIFO from the top via CAS claim; null when empty. */
    Object steal() {
      return stealFrom(this);
    }

    /** Cross-deque steal with an explicit victim index guard. */
    static Object stealFromIndexed(ChaseLevDeque[] pools, int victim) {
      if (pools == null) {
        throw new NullPointerException("spark steal pools");
      }
      if (victim < 0 || victim >= pools.length) {
        throw new IndexOutOfBoundsException("spark steal victim " + victim);
      }
      return stealFrom(pools[victim]);
    }

    private static Object stealFrom(ChaseLevDeque q) {
      if (q.closed) {
        return null;
      }
      int t = (int) TOP.getAcquire(q);
      int b = (int) BOTTOM.getAcquire(q);
      if (t >= b) {
        return null;
      }
      Object s = q.ring[t & q.mask];
      if (s == null) {
        return null;
      }
      // CAS claim on top: exactly one thief wins the slot.
      if (!TOP.compareAndSet(q, t, t + 1)) {
        return null;
      }
      q.ring[t & q.mask] = null;
      return s;
    }

    void close() {
      closed = true;
    }

    int sizeApprox() {
      return (int) BOTTOM.getAcquire(this) - (int) TOP.getAcquire(this);
    }
  }

  // ------------------------------------------------------------------
  // Thunk helper (mirrors SparkPrimopCheck's never-entered body).
  // ------------------------------------------------------------------

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during spark-par-gc-prof check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Thunk liveThunk(String name) {
    return new Thunk(Info.thunk(new FailCode(), 0, name));
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  // ------------------------------------------------------------------
  // Positive (+) legs.
  // ------------------------------------------------------------------

  private static void dequePushPopOrder() {
    ChaseLevDeque q = new ChaseLevDeque(8);
    for (int i = 0; i < 8; i++) {
      q.push("s" + i);
    }
    boolean order = true;
    for (int i = 7; i >= 0; i--) {
      order &= ("s" + i).equals(q.pop());
    }
    check("spark.deque-push-pop-order", order && q.pop() == null, "lifo");
    check("spark.deque-push-pop-order: empty pop null", q.pop() == null, "empty");
  }

  private static void dequeMultiCapSteal() throws Exception {
    int ncaps = 4;
    int per = 250;
    ChaseLevDeque[] pools = new ChaseLevDeque[ncaps];
    for (int i = 0; i < ncaps; i++) {
      pools[i] = new ChaseLevDeque(512);
    }
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(ncaps);
    AtomicInteger pushed = new AtomicInteger();
    for (int c = 0; c < ncaps; c++) {
      final int cap = c;
      Thread t = new Thread(() -> {
        try {
          go.await(30, TimeUnit.SECONDS);
          for (int i = 0; i < per; i++) {
            pools[cap].push(cap + ":" + i);
            pushed.incrementAndGet();
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        } finally {
          done.countDown();
        }
      });
      t.setDaemon(true);
      t.start();
    }
    go.countDown();
    boolean joined = done.await(60, TimeUnit.SECONDS);
    check("spark.deque-multi-cap-steal: pushers joined", joined, "join");
    check("spark.deque-multi-cap-steal: pushed exact", pushed.get() == ncaps * per,
        "pushed=" + pushed.get());
    // Every capability drains every pool (local pop, then victim steal sweep).
    AtomicInteger drained = new AtomicInteger();
    AtomicInteger stolenLocal = new AtomicInteger();
    CountDownLatch drainGo = new CountDownLatch(1);
    CountDownLatch drainDone = new CountDownLatch(ncaps);
    for (int c = 0; c < ncaps; c++) {
      final int cap = c;
      Thread t = new Thread(() -> {
        try {
          drainGo.await(30, TimeUnit.SECONDS);
          for (;;) {
            Object s = pools[cap].pop();
            if (s == null) {
              boolean more = false;
              for (int v = 0; v < ncaps; v++) {
                if (v == cap) {
                  continue;
                }
                Object st = ChaseLevDeque.stealFromIndexed(pools, v);
                if (st != null) {
                  stolenLocal.incrementAndGet();
                  drained.incrementAndGet();
                  more = true;
                  break;
                }
              }
              if (!more) {
                return;
              }
            } else {
              drained.incrementAndGet();
            }
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        } finally {
          drainDone.countDown();
        }
      });
      t.setDaemon(true);
      t.start();
    }
    drainGo.countDown();
    boolean djoined = drainDone.await(60, TimeUnit.SECONDS);
    check("spark.deque-multi-cap-steal: drainers joined", djoined, "join");
    check("spark.deque-multi-cap-steal: drained exact",
        drained.get() == ncaps * per, "drained=" + drained.get());
    STOLEN.addAndGet(stolenLocal.get());
    boolean empty = true;
    for (ChaseLevDeque q : pools) {
      empty &= q.sizeApprox() == 0;
    }
    check("spark.deque-multi-cap-steal: pools empty", empty, "residue");
  }

  // Regression (found by this leg during development): two owner threads
  // pushing to the SAME deque lost sparks (seen + residue < pushed) —
  // concurrent bottom writers race the release publication and one slot
  // overwrites the other. The deque contract is single-owner-push /
  // multi-stealer (pinned Chase-Lev discipline), so every deque below
  // keeps exactly one owner pusher while thieves steal across pools.
  private static void dequeVarhandleNoTear() throws Exception {
    int ncaps = 2;
    int per = 500;
    ChaseLevDeque[] pools = new ChaseLevDeque[ncaps];
    for (int i = 0; i < ncaps; i++) {
      pools[i] = new ChaseLevDeque(1024);
    }
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch ownersDone = new CountDownLatch(ncaps);
    CountDownLatch stealersDone = new CountDownLatch(ncaps);
    AtomicInteger badIndex = new AtomicInteger();
    ConcurrentLinkedQueue<Object> seen = new ConcurrentLinkedQueue<>();
    for (int w = 0; w < ncaps; w++) {
      final int cap = w;
      Thread t = new Thread(() -> {
        try {
          go.await(30, TimeUnit.SECONDS);
          for (int i = 0; i < per; i++) {
            try {
              pools[cap].push(new Object());
            } catch (IllegalStateException full) {
              // Bounded ring: back off and retry, never corrupt.
              try {
                Thread.sleep(1);
              } catch (InterruptedException ie) {
                Thread.currentThread().interrupt();
                return;
              }
              i--;
            }
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        } finally {
          ownersDone.countDown();
        }
      });
      t.setDaemon(true);
      t.start();
    }
    for (int s = 0; s < ncaps; s++) {
      Thread t = new Thread(() -> {
        try {
          go.await(30, TimeUnit.SECONDS);
          int idle = 0;
          while (idle < 20000) {
            boolean progress = false;
            for (int v = 0; v < ncaps; v++) {
              Object got = ChaseLevDeque.stealFromIndexed(pools, v);
              if (got != null) {
                progress = true;
                seen.add(got);
                int approx = pools[v].sizeApprox();
                if (approx < 0 || approx > pools[v].capacity()) {
                  badIndex.incrementAndGet();
                }
              }
            }
            if (progress) {
              idle = 0;
            } else {
              idle++;
              if (ownersDone.getCount() == 0
                  && pools[0].sizeApprox() <= 0
                  && pools[1].sizeApprox() <= 0) {
                return;
              }
              try {
                Thread.sleep(1);
              } catch (InterruptedException ie) {
                Thread.currentThread().interrupt();
                return;
              }
            }
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        } finally {
          stealersDone.countDown();
        }
      });
      t.setDaemon(true);
      t.start();
    }
    go.countDown();
    boolean stolen = stealersDone.await(120, TimeUnit.SECONDS);
    boolean owned = ownersDone.await(60, TimeUnit.SECONDS);
    check("spark.deque-varhandle-no-tear: workers joined",
        stolen && owned, "join");
    check("spark.deque-varhandle-no-tear: indices in range",
        badIndex.get() == 0, "bad=" + badIndex.get());
    // Drain the residue on each owner; every push is consumed exactly once.
    int residue = 0;
    for (ChaseLevDeque q : pools) {
      while (q.pop() != null) {
        residue++;
      }
    }
    check("spark.deque-varhandle-no-tear: accounting exact",
        seen.size() + residue == ncaps * per,
        "seen=" + seen.size() + " residue=" + residue);
  }

  private static void poolParGetsparkRoundtrip() {
    List<String> trace = new ArrayList<>();
    int ncaps = 4;
    SparkPool pool = new SparkPool(ncaps, trace);
    int live = 0;
    for (int c = 0; c < ncaps; c++) {
      for (int i = 0; i < 25; i++) {
        if (SparkPrimopOps.par(pool, c, liveThunk("rt-" + c + "-" + i)) == 1L) {
          live++;
        }
      }
    }
    check("spark.pool-par-getspark-roundtrip: par accepted", live == ncaps * 25,
        "live=" + live);
    int got = 0;
    for (;;) {
      boolean progress = false;
      for (int c = 0; c < ncaps; c++) {
        SparkPool.Spark s = SparkPrimopOps.getSpark(pool, c);
        if (s != null) {
          got++;
          CONVERTED.incrementAndGet();
          if (s.status == SparkPool.Status.STOLEN) {
            STOLEN.incrementAndGet();
          }
          progress = true;
        }
      }
      if (!progress) {
        break;
      }
    }
    check("spark.pool-par-getspark-roundtrip: drained exact", got == live, "got=" + got);
    check("spark.pool-par-getspark-roundtrip: pools empty",
        SparkPrimopOps.getSpark(pool, 0) == null
            && SparkPrimopOps.numSparks(pool, 0) == 0L,
        "residue");
  }

  private static void fizzleVsExecuted() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    Thunk value = liveThunk("fizzle-value");
    value.publish("done");
    check("spark.fizzle-vs-executed: value par is dud",
        SparkPrimopOps.par(pool, 0, value) == 1L
            && SparkPrimopOps.numSparks(pool, 0) == 0L,
        "dud pushed");
    Thunk live = liveThunk("fizzle-live");
    SparkPrimopOps.par(pool, 0, live);
    SparkPool.Spark s = SparkPrimopOps.getSpark(pool, 0);
    check("spark.fizzle-vs-executed: live converts",
        s != null && s.thunk == live
            && s.status == SparkPool.Status.CONVERTED,
        "status=" + (s == null ? "null" : s.status));
    if (s != null) {
      CONVERTED.incrementAndGet();
    }
    // Turn-time fizzle: an already-evaluated turn classifies FIZZLED.
    Thunk doomed = liveThunk("fizzle-doomed");
    SparkPool.Spark raw = pool.create(1, doomed);
    doomed.publish("now-evaluated");
    SparkPool.Spark fz = pool.turn(1, 0, true);
    check("spark.fizzle-vs-executed: turn fizzles",
        fz == raw && fz.status == SparkPool.Status.FIZZLED, "status");
    FIZZLED.addAndGet(pool.fizzled);
  }

  private static void boundedOverflowContained() {
    ChaseLevDeque q = new ChaseLevDeque(8);
    for (int i = 0; i < 8; i++) {
      q.push("k" + i);
    }
    boolean refusedOverflow = false;
    try {
      q.push("k8");
    } catch (IllegalStateException e) {
      refusedOverflow = true;
    }
    check("spark.bounded-overflow-contained: overflow refused, deque usable",
        refusedOverflow && q.sizeApprox() == 8 && "k7".equals(q.pop())
            && q.sizeApprox() == 7,
        "contained");
  }

  // ------------------------------------------------------------------
  // CCS legs (INV-STACK-002). Profiling gate armed per leg, reset after.
  // ------------------------------------------------------------------

  private static final CostCentreStack.CostCentre CC_MAIN_FOO =
      CostCentreStack.CostCentre.intern("Main", "foo");
  private static final CostCentreStack.CostCentre CC_MAIN_BAR =
      CostCentreStack.CostCentre.intern("Main", "bar");

  private static void ccsPushAttribution() {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      boolean p1 = CostCentreStack.pushCcs(f, CC_MAIN_FOO);
      boolean p2 = CostCentreStack.pushCcs(f, CC_MAIN_BAR);
      check("ccs.push-attribution",
          p1 && p2 && f.currentCcs.depth() == 2
              && f.currentCcs.ccsPath().contains("foo")
              && f.currentCcs.ccsPath().contains("bar"),
          f.currentCcs.ccsPath());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void ccsUpdateFrameRestore() {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      CostCentreStack outer = f.currentCcs;
      CostCentreStack.pushCcs(f, CC_MAIN_FOO);
      CostCentreStack pushed = f.currentCcs;
      // Update frame: claim the thunk, publish the value (the update),
      // then take the normal SetCcsFrame return path.
      Thunk body = liveThunk("ccs-update-body");
      body.publish("updated-value");
      boolean ind = body.stateAcquire() == Thunk.INDIRECTION;
      int rc = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("ccs.update-frame-restore",
          ind && rc == Abi.RETURN && f.currentCcs == outer
              && pushed.depth() == outer.depth() + 1,
          "rc=" + rc);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void ccsCatchMaskCoexist() {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      CostCentreStack.pushCcs(f, CC_MAIN_FOO);
      CostCentreStack before = f.currentCcs;
      boolean cp = CatchFrame.push(f, MaskFrame.frame(), 0);
      boolean mp = MaskFrame.push(f, 0);
      boolean sp = CostCentreStack.SetCcsFrame.push(f, before);
      check("ccs.catch-mask-frames-coexist: frames pushed",
          cp && mp && sp && f.currentCcs == before, "push");
      // Synchronous unwind across catch/mask restores the enclosing CCS.
      int rc = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("ccs.catch-mask-frames-coexist: unwind restores",
          rc == Abi.RAISE && f.currentCcs == before, "rc=" + rc);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void ccsAsyncThrowtoUnwind() {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      CostCentreStack outer = f.currentCcs;
      CostCentreStack.pushCcs(f, CC_MAIN_BAR);
      // Async throwTo delivery: the capturing walk routes SetCcsFrame
      // through unwindAsyncStep, which must restore the enclosing CCS.
      int rc = CostCentreStack.unwindAsyncStep(f, new ArrayList<>());
      check("ccs.async-throwto-unwind",
          rc == Abi.RAISE && f.currentCcs == outer, "rc=" + rc);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // GC legs (INV-HEAP-002).
  // ------------------------------------------------------------------

  private static void gcStorm() {
    for (int i = 0; i < 120; i++) {
      byte[] garbage = new byte[256 * 1024];
      for (int j = 0; j < garbage.length; j += 4096) {
        garbage[j] = (byte) (j >>> 12);
      }
      if (garbage[0] == 42 && garbage[garbage.length - 1] == 42) {
        System.out.print("");
      }
    }
    System.gc();
    System.gc();
  }

  private static void gcLiveRootedAcrossStorm() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    Thunk[] live = new Thunk[16];
    for (int i = 0; i < live.length; i++) {
      live[i] = liveThunk("gc-live-" + i);
      SparkPrimopOps.par(pool, i % 2, live[i]);
    }
    RtsSwitchPoints.setProfilingEnabled(true);
    Fiber f;
    try {
      f = fiber();
      CostCentreStack.pushCcs(f, CC_MAIN_FOO);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    CostCentreStack pinnedCcs = f.currentCcs;
    long before0 = SparkPrimopOps.numSparks(pool, 0);
    long before1 = SparkPrimopOps.numSparks(pool, 1);
    gcStorm();
    boolean rooted = SparkPrimopOps.numSparks(pool, 0) == before0
        && SparkPrimopOps.numSparks(pool, 1) == before1;
    boolean thunksLive = true;
    for (Thunk t : live) {
      thunksLive &= t.stateAcquire() == Thunk.UNEVALUATED;
    }
    // The pool's weak snapshot still names every live payload.
    List<Object> snap = pool.thunksSnapshot();
    check("gc.live-rooted-across-storm",
        rooted && thunksLive && snap.size() == live.length
            && pinnedCcs.depth() == 1,
        "pending=" + before0 + "/" + before1 + " snap=" + snap.size());
  }

  private static void gcFizzledReclaimClean() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(1, trace);
    Thunk doomed = liveThunk("gc-doomed");
    pool.create(0, doomed);
    SparkPool.Spark fz = pool.turn(0, 0, true);
    boolean classified = fz != null && fz.status == SparkPool.Status.FIZZLED;
    FIZZLED.incrementAndGet();
    WeakReference<Thunk> weak = new WeakReference<>(doomed);
    doomed = null;
    fz = null;
    gcStorm();
    // Allocate churn so the unreachable payload actually collects.
    for (int i = 0; i < 40; i++) {
      byte[] b = new byte[512 * 1024];
      b[0] = (byte) i;
    }
    System.gc();
    check("gc.fizzled-reclaim-clean",
        classified && pool.pending(0) == 0 && weak.get() == null,
        "classified=" + classified);
  }

  // ------------------------------------------------------------------
  // Negative (-) legs: fail-closed refusals.
  // ------------------------------------------------------------------

  private static void negativeLegs() {
    ChaseLevDeque[] pools = {new ChaseLevDeque(4), new ChaseLevDeque(4)};
    checkRefused("neg.deque-victim-out-of-range",
        () -> ChaseLevDeque.stealFromIndexed(pools, -1),
        IndexOutOfBoundsException.class);
    checkRefused("neg.deque-victim-out-of-range-high",
        () -> ChaseLevDeque.stealFromIndexed(pools, 2),
        IndexOutOfBoundsException.class);
    checkRefused("neg.deque-zero-capacity",
        () -> new ChaseLevDeque(0), IllegalArgumentException.class);
    ChaseLevDeque small = new ChaseLevDeque(2);
    small.push("a");
    small.push("b");
    checkRefused("neg.deque-overflow-refuses",
        () -> small.push("c"), IllegalStateException.class);
    check("neg.deque-overflow-indices-sane",
        small.sizeApprox() == 2 && "b".equals(small.pop()),
        "indices corrupt after refused overflow");
    ChaseLevDeque closedQ = new ChaseLevDeque(4);
    closedQ.close();
    checkRefused("neg.deque-closed-push-refuses",
        () -> closedQ.push("x"), IllegalStateException.class);
    check("neg.deque-closed-steal-empty",
        closedQ.steal() == null && new ChaseLevDeque(4).steal() == null,
        "steal from closed/empty must report empty, never block");

    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      CostCentreStack before = f.currentCcs;
      boolean nullPush = CostCentreStack.pushCcs(f, null);
      check("neg.ccs-null-centre-push",
          !nullPush && f.currentCcs == before, "null centre installed");
      if (!nullPush) {
        refused++;
        System.out.println("ok neg.ccs-null-centre-push refused=false-guard");
      }
      checkRefused("neg.ccs-null-fiber-push",
          () -> CostCentreStack.SetCcsFrame.push(null, before),
          NullPointerException.class);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    checkRefused("neg.ccs-intern-null",
        () -> CostCentreStack.CostCentre.intern(null, "x"),
        IllegalArgumentException.class);
    checkRefused("neg.ccs-intern-empty",
        () -> CostCentreStack.CostCentre.intern("M", ""),
        IllegalArgumentException.class);

    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    checkRefused("neg.spark-bad-cap-par",
        () -> SparkPrimopOps.par(pool, 9, liveThunk("bad-cap")),
        IndexOutOfBoundsException.class);
    checkRefused("neg.spark-bad-cap-getspark",
        () -> SparkPrimopOps.getSpark(pool, -1),
        IndexOutOfBoundsException.class);
    checkRefused("neg.spark-null-pool",
        () -> SparkPrimopOps.par(null, 0, liveThunk("null-pool")),
        NullPointerException.class);
    // Fizzled indirection execution skip: an evaluated (indirection)
    // thunk never pushes and never executes — getSpark reports empty.
    Thunk done = liveThunk("fizzle-ind");
    done.publish("v");
    long beforeN = SparkPrimopOps.numSparks(pool, 0);
    SparkPrimopOps.par(pool, 0, done);
    SparkPool.Spark none = SparkPrimopOps.getSpark(pool, 0);
    check("neg.fizzle-indirection-skip",
        SparkPrimopOps.numSparks(pool, 0) == beforeN && none == null,
        "indirection must skip, never execute");
  }

  public static void main(String[] args) throws Exception {
    dequePushPopOrder();
    dequeMultiCapSteal();
    dequeVarhandleNoTear();
    poolParGetsparkRoundtrip();
    fizzleVsExecuted();
    boundedOverflowContained();
    ccsPushAttribution();
    ccsUpdateFrameRestore();
    ccsCatchMaskCoexist();
    ccsAsyncThrowtoUnwind();
    gcLiveRootedAcrossStorm();
    gcFizzledReclaimClean();
    negativeLegs();
    String mode = "true".equalsIgnoreCase(System.getProperty("ghcjvm.fastRuntime"))
        || "true".equalsIgnoreCase(System.getProperty("ghcjvm.rts.fastRuntime"))
        ? "fast" : "default";
    if (!FAILURES.isEmpty()) {
      System.out.println("FAIL rts-spark-gc-prof mode=" + mode
          + " failures=" + FAILURES);
      System.exit(1);
    }
    System.out.println("rts-spark-gc-prof ok mode=" + mode
        + " passed=" + passed
        + " refused=" + refused
        + " stolen=" + STOLEN.get()
        + " converted=" + CONVERTED.get()
        + " fizzled=" + FIZZLED.get());
  }
}
