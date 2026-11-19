// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.CancelResult;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stm;
import ghcjvm.rts.StmTxn;
import ghcjvm.rts.TVar;
import ghcjvm.rts.WaitEdge;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;

/**
 * Wave 29F verification: zero-{@code Snapshot} inline {@link StmTxn} slots,
 * the unwatched {@code TVar} commit fast path (no {@code RtsLock}, no
 * {@code ArrayList}), lock-free {@link WaitEdge} CAS settlement, and the
 * contended {@link MVar} fast paths.
 *
 * <p>Covers the 2-TVar transfer steady state ({@code stm-contended-bank}
 * shape) with thread-allocation accounting, {@code orElse} / {@code retry}
 * wakeup, traced vs {@code NO_TRACE} parity, {@code retainLogForInspection},
 * multi-thread fund conservation, a concurrent {@code tryAwake} vs {@code
 * tryCancel} litmus over 10,000 edges, and 1-cell / 4-cell {@code MVar}
 * ping-pong with steady-state {@code Waiter} census plus park/cancel
 * delivery while parked on {@code MVar} and STM (the exact {@code
 * Blocker.cancel} / {@code Stm.cancel} entry points async {@code throwTo}
 * delivery funnels into; scheduler-level {@code throwTo} delivery itself
 * stays covered by {@code ActiveInboxThrowToCheck}).
 */
public final class Wave29FRtsStmAndMVarZeroAllocCheck {
  private static int checks;

  private static void check(String label, boolean ok, String detail) {
    checks++;
    if (!ok) {
      throw new AssertionError(
          "Wave29FRtsStmAndMVarZeroAllocCheck failed: " + label + " (" + detail + ")");
    }
  }

  private Wave29FRtsStmAndMVarZeroAllocCheck() {}

  // ------------------------------------------------ reflection over RTS seams

  /** The shared {@code StmTxn.NO_TRACE} singleton (package-private in RTS). */
  @SuppressWarnings("unchecked")
  private static List<String> noTrace() throws Exception {
    Field f = StmTxn.class.getDeclaredField("NO_TRACE");
    f.setAccessible(true);
    return (List<String>) f.get(null);
  }

  private static void setRetainLogForInspection(boolean retain) throws Exception {
    Method m = StmTxn.class.getDeclaredMethod("setRetainLogForInspection", boolean.class);
    m.setAccessible(true);
    m.invoke(null, retain);
  }

  private static long waiterAllocations() throws Exception {
    Method m = MVar.class.getDeclaredMethod("waiterAllocations");
    m.setAccessible(true);
    return (Long) m.invoke(null);
  }

  private static Object stmTxnCache(Fiber f) throws Exception {
    Field fld = Fiber.class.getDeclaredField("stmTxnCache");
    fld.setAccessible(true);
    return fld.get(f);
  }

  private static com.sun.management.ThreadMXBean allocationBean() {
    return (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
  }

  private static int wakeCount(List<String> trace) {
    int n = 0;
    for (String e : trace) {
      if ("stm-wake".equals(e)) {
        n++;
      }
    }
    return n;
  }

  // ------------------------------------------- Test 1: zero-alloc STM commits

  /** 2-TVar transfer body ({@code stm-contended-bank} shape): no boxing, no capture alloc. */
  private static Consumer<StmTxn> transferBody(TVar from, TVar to) {
    return txn -> {
      int[] a = (int[]) txn.read(from);
      int[] b = (int[]) txn.read(to);
      a[0] -= 10;
      b[0] += 10;
      txn.write(from, a);
      txn.write(to, b);
    };
  }

  /**
   * Copy-on-write variant for contended runs. The in-place body above is sound
   * only without aborts; under contention an aborted transaction must not have
   * mutated the shared payload (Haskell values are immutable), so each commit
   * publishes fresh cells. Payload copies are test-body allocation, not RTS
   * overhead.
   */
  private static Consumer<StmTxn> transferBodyCopying(TVar from, TVar to) {
    return txn -> {
      int[] a = (int[]) txn.read(from);
      int[] b = (int[]) txn.read(to);
      txn.write(from, new int[] {a[0] - 10});
      txn.write(to, new int[] {b[0] + 10});
    };
  }

  private static void stmZeroAllocTransfers() throws Exception {
    List<String> nt = noTrace();
    TVar from = Stm.newTVar(new int[] {50_000});
    TVar to = Stm.newTVar(new int[] {0});
    Fiber f = new Fiber(1024, 1 << 14, false);
    Consumer<StmTxn> body = transferBody(from, to);
    for (int i = 0; i < 20_000; i++) {
      if (Stm.atomically(f, nt, body) != StmTxn.Outcome.COMMITTED) {
        check("w29f-transfer-warmup", false, "iter=" + i);
        return;
      }
    }
    com.sun.management.ThreadMXBean bean = allocationBean();
    if (!bean.isThreadAllocatedMemorySupported()) {
      check("w29f-transfer-alloc-supported", false, "thread allocated memory unsupported");
      return;
    }
    // Sacrificial read settles per-thread accounting; the minimum over rounds
    // filters JIT and sampling noise (same shape as Wave16ConBoxEscapeCheck).
    bean.getCurrentThreadAllocatedBytes();
    int rounds = 5;
    int perRound = 5_000;
    long minDelta = Long.MAX_VALUE;
    for (int r = 0; r < rounds; r++) {
      long before = bean.getCurrentThreadAllocatedBytes();
      for (int i = 0; i < perRound; i++) {
        Stm.atomically(f, nt, body);
      }
      long delta = bean.getCurrentThreadAllocatedBytes() - before;
      if (delta < minDelta) {
        minDelta = delta;
      }
    }
    int[] a = (int[]) from.readRaw();
    int[] b = (int[]) to.readRaw();
    check("w29f-transfer-conserved", a[0] + b[0] == 50_000, "a=" + a[0] + " b=" + b[0]);
    // Pre-W29F this loop allocated 2 Snapshot (~32B each) + 1 ArrayList per
    // commit (~120B/commit, ~600KB/round). Any surviving per-commit object
    // shows up here; the bound is generous absolute noise headroom.
    check("w29f-transfer-zero-alloc", minDelta <= 5_000L, "minDelta=" + minDelta);
    System.out.println("w29f-transfer: minDeltaBytes=" + minDelta + " over " + perRound);
  }

  private static void stmOrElseRetryWakeAndParity() throws Exception {
    List<String> nt = noTrace();
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar tv = Stm.newTVar("A", t);
    Fiber f = s.newFiber(0);
    // orElse: left retries, right commits.
    StmTxn.Outcome o =
        Stm.orElse(
            f,
            t,
            l -> {
              l.read(tv);
              l.requestRetry();
            },
            r -> r.write(tv, "B"));
    check("w29f-orelse-committed", o == StmTxn.Outcome.COMMITTED, "got " + o);
    check("w29f-orelse-value", "B".equals(tv.readRaw()), "got " + tv.readRaw());
    // Retry park, then a single-TVar write wakes exactly once.
    Fiber p = s.newFiber(0);
    StmTxn park = new StmTxn(t);
    park.read(tv);
    check("w29f-retry-park", park.finish(p, true) == StmTxn.Outcome.RETRY, "state=" + p.state);
    check("w29f-retry-blocked", p.state == FiberState.BLOCKED, "state=" + p.state);
    Fiber w = s.newFiber(0);
    StmTxn commit = new StmTxn(t);
    commit.write(tv, "C");
    check(
        "w29f-retry-commit", commit.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("w29f-retry-one-wake", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check(
        "w29f-retry-ready",
        p.state == FiberState.READY && p.blockedOn == null && p.waitToken == null,
        "state=" + p.state + " blockedOn=" + p.blockedOn);
    // NO_TRACE vs traced parity: same body, same outcome and values; the
    // NO_TRACE singleton retains nothing.
    TVar x = Stm.newTVar("v0");
    TVar y = Stm.newTVar("v0", t);
    Fiber f1 = new Fiber(1024, 1 << 14, false);
    Fiber f2 = new Fiber(1024, 1 << 14, false);
    Consumer<StmTxn> bx = txn -> txn.write(x, "v1");
    Consumer<StmTxn> by = txn -> txn.write(y, "v1");
    check(
        "w29f-parity-outcome",
        Stm.atomically(f1, nt, bx) == Stm.atomically(f2, t, by),
        "outcomes differ");
    check(
        "w29f-parity-values",
        "v1".equals(x.readRaw()) && "v1".equals(y.readRaw()),
        "x=" + x.readRaw() + " y=" + y.readRaw());
    check("w29f-parity-traced", t.contains("stm-commit"), t.toString());
    check("w29f-parity-untraced", nt.size() == 0, "size=" + nt.size());
  }

  private static void stmRetainLogAndMultithread() throws Exception {
    List<String> nt = noTrace();
    setRetainLogForInspection(true);
    try {
      Fiber f = new Fiber(1024, 1 << 14, false);
      TVar tv = Stm.newTVar("x");
      StmTxn txn = new StmTxn(nt);
      txn.read(tv);
      check("w29f-retain-commit", txn.finish(f, false) == StmTxn.Outcome.COMMITTED, "no commit");
      Object cached = stmTxnCache(f);
      check("w29f-retain-cached", cached instanceof StmTxn, "cache=" + cached);
      Map<TVar, TVar.Snapshot> reads = ((StmTxn) cached).readsSnapshot();
      check("w29f-retain-log", reads.containsKey(tv), "reads=" + reads.size());
      check(
          "w29f-retain-value",
          "x".equals(reads.get(tv).value),
          "value=" + reads.get(tv).value);
    } finally {
      setRetainLogForInspection(false);
    }
    // The next acquire scrubs the retained log: zero guest references kept.
    Fiber f2 = new Fiber(1024, 1 << 14, false);
    StmTxn fresh = StmTxn.acquire(f2, nt);
    check("w29f-retain-scrubbed", fresh.readsSnapshot().isEmpty(), "reads retained");
    StmTxn finished = new StmTxn(nt);
    check("w29f-retain-finish-empty", finished.readsSnapshot().isEmpty(), "fresh not empty");
    // Multi-thread fund conservation: 4 fibers x 2000 2-TVar transfers.
    TVar from = Stm.newTVar(new int[] {8_000});
    TVar to = Stm.newTVar(new int[] {0});
    int threads = 4;
    int perThread = 2_000;
    AtomicInteger failures = new AtomicInteger();
    Thread[] ts = new Thread[threads];
    for (int k = 0; k < threads; k++) {
      ts[k] =
          new Thread(
              () -> {
                try {
                  Fiber self = new Fiber(1024, 1 << 14, false);
                  Consumer<StmTxn> body = transferBodyCopying(from, to);
                  for (int i = 0; i < perThread; i++) {
                    // Under contention a commit can abort on validation (the
                    // body holds no retry, so only ABORTED recurs): re-run
                    // the transfer until it commits, exactly like the
                    // production atomically# loop does around CONFLICT.
                    int spins = 0;
                    StmTxn.Outcome o;
                    do {
                      o = Stm.atomically(self, nt, body);
                      spins++;
                    } while (o != StmTxn.Outcome.COMMITTED && spins < 10_000);
                    if (o != StmTxn.Outcome.COMMITTED) {
                      failures.incrementAndGet();
                    }
                  }
                } catch (Throwable th) {
                  failures.incrementAndGet();
                }
              });
      ts[k].setDaemon(true);
    }
    for (Thread th : ts) {
      th.start();
    }
    for (Thread th : ts) {
      th.join(120_000);
    }
    int[] a = (int[]) from.readRaw();
    int[] b = (int[]) to.readRaw();
    check("w29f-mt-no-failure", failures.get() == 0, "failures=" + failures.get());
    check("w29f-mt-conserved", a[0] + b[0] == 8_000, "a=" + a[0] + " b=" + b[0]);
    check(
        "w29f-mt-versions",
        from.version() == 1L + threads * perThread && to.version() == 1L + threads * perThread,
        "from=" + from.version() + " to=" + to.version());
  }

  // --------------------------------- Test 2: WaitEdge concurrent settle race

  private static void waitEdgeRaceLitmus() throws Exception {
    // Sequential semantics: exactly-once settlement, losers observe false.
    Fiber dummy = new Fiber(1024, 1024, false);
    WaitEdge e1 =
        new WaitEdge(
            WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "s1", dummy, 1L);
    check("w29f-edge-awake", e1.tryAwake(), "first awake lost");
    check("w29f-edge-awake-once", !e1.tryAwake() && !e1.tryCancel(), "double settle");
    check("w29f-edge-awake-state", e1.state() == WaitEdge.State.AWAKE, "state=" + e1.state());
    WaitEdge e2 =
        new WaitEdge(
            WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "s2", dummy, 2L);
    check("w29f-edge-cancel", e2.tryCancel(), "first cancel lost");
    check("w29f-edge-cancel-once", !e2.tryAwake() && !e2.tryCancel(), "double settle");
    check(
        "w29f-edge-cancel-state",
        e2.state() == WaitEdge.State.CANCELLED,
        "state=" + e2.state());
    // Concurrent litmus: one awakener vs one canceller per edge; exactly one
    // wins, never both-true or both-false.
    int n = 10_000;
    ExecutorService pool = Executors.newFixedThreadPool(8);
    try {
      int bothTrue = 0;
      int bothFalse = 0;
      int mismatch = 0;
      for (int i = 0; i < n; i++) {
        WaitEdge e =
            new WaitEdge(
                WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "r" + i, dummy, i);
        CountDownLatch gate = new CountDownLatch(1);
        Future<Boolean> awake =
            pool.submit(
                () -> {
                  gate.await();
                  return e.tryAwake();
                });
        Future<Boolean> cancel =
            pool.submit(
                () -> {
                  gate.await();
                  return e.tryCancel();
                });
        gate.countDown();
        boolean wonAwake = awake.get(30, TimeUnit.SECONDS);
        boolean wonCancel = cancel.get(30, TimeUnit.SECONDS);
        if (wonAwake && wonCancel) {
          bothTrue++;
        } else if (!wonAwake && !wonCancel) {
          bothFalse++;
        } else if ((wonAwake && e.state() != WaitEdge.State.AWAKE)
            || (wonCancel && e.state() != WaitEdge.State.CANCELLED)) {
          mismatch++;
        }
      }
      check("w29f-edge-race-mutex", bothTrue == 0 && bothFalse == 0,
          "bothTrue=" + bothTrue + " bothFalse=" + bothFalse);
      check("w29f-edge-race-state", mismatch == 0, "mismatch=" + mismatch);
    } finally {
      pool.shutdownNow();
    }
    System.out.println("w29f-edge-race: " + n + " edges, exactly-once each");
  }

  // ---------------------------------- Test 3: MVar ping-pong and contention

  private static void mvarPingPongAndOrdering() throws Exception {
    // 1-cell strict-alternation ping-pong over the lock-free flat word.
    MVar m = new MVar();
    Fiber fa = new Fiber(1024, 1 << 14, false);
    Fiber fb = new Fiber(1024, 1 << 14, false);
    fa.r[1] = "v0";
    check("w29f-pp-seed", m.put(fa) == Abi.CONTINUE, "seed put blocked");
    long w0 = waiterAllocations();
    int rounds = 20_000;
    for (int i = 0; i < rounds; i++) {
      check("w29f-pp-take", m.take(fb) == Abi.CONTINUE, "iter=" + i);
      Object v = fb.r[0];
      fb.r[1] = v;
      check("w29f-pp-put", m.put(fb) == Abi.CONTINUE, "iter=" + i);
      check("w29f-pp-take2", m.take(fa) == Abi.CONTINUE, "iter=" + i);
      Object v2 = fa.r[0];
      fa.r[1] = v2;
      check("w29f-pp-put2", m.put(fa) == Abi.CONTINUE, "iter=" + i);
    }
    long w1 = waiterAllocations();
    // The cell ends FULL with the ping-ponged value (put clears the fiber
    // result bank via consumePut, so observe it with a final take).
    check("w29f-pp-take-final", m.take(fa) == Abi.CONTINUE, "final take blocked");
    check("w29f-pp-value", "v0".equals(fa.r[0]), "got " + fa.r[0]);
    check("w29f-pp-no-waiter", w1 == w0, "waiters grew: " + w0 + " -> " + w1);
    // 4-cell ring hand-off (thread-ring shape, single-threaded lock-free).
    MVar[] ring = new MVar[] {new MVar(), new MVar(), new MVar(), new MVar()};
    Fiber fr = new Fiber(1024, 1 << 14, false);
    fr.r[1] = "ring";
    check("w29f-ring-seed", ring[0].put(fr) == Abi.CONTINUE, "seed blocked");
    for (int i = 0; i < 5_000; i++) {
      check("w29f-ring-take", ring[i % 4].take(fr) == Abi.CONTINUE, "iter=" + i);
      fr.r[1] = fr.r[0];
      check("w29f-ring-put", ring[(i + 1) % 4].put(fr) == Abi.CONTINUE, "iter=" + i);
    }
    long w2 = waiterAllocations();
    check("w29f-ring-no-waiter", w2 == w1, "waiters grew: " + w1 + " -> " + w2);
    // 5000 puts land the value in ring[5000 % 4] == ring[0].
    check("w29f-ring-take-final", ring[0].take(fr) == Abi.CONTINUE, "final take blocked");
    check("w29f-ring-value", "ring".equals(fr.r[0]), "got " + fr.r[0]);
    // Ordering: two readers park on empty; one put wakes both (LIFO readers
    // share the value, cell stays FULL); taker FIFO hands to the first taker.
    Scheduler s = new Scheduler(1);
    MVar cell = new MVar(s.trace);
    Fiber r1 = s.newFiber(0);
    Fiber r2 = s.newFiber(0);
    r1.next = ContinueResume.frame();
    r2.next = ContinueResume.frame();
    check("w29f-ord-r1-park", cell.read(r1) == Abi.BLOCK, "r1 not parked");
    check("w29f-ord-r2-park", cell.read(r2) == Abi.BLOCK, "r2 not parked");
    Fiber p = s.newFiber(0);
    p.r[1] = "shared";
    check("w29f-ord-put", cell.put(p) == Abi.CONTINUE, "put blocked");
    check("w29f-ord-full", cell.isFull(), "cell not FULL after readers-only put");
    s.caps.get(0).drainInbox();
    check("w29f-ord-r1-ready", r1.state == FiberState.READY, "r1=" + r1.state);
    check("w29f-ord-r2-ready", r2.state == FiberState.READY, "r2=" + r2.state);
    check("w29f-ord-r1-val", "shared".equals(r1.r[0]), "r1=" + r1.r[0]);
    check("w29f-ord-r2-val", "shared".equals(r2.r[0]), "r2=" + r2.r[0]);
    Fiber t1 = s.newFiber(0);
    Fiber t2 = s.newFiber(0);
    t1.next = ContinueResume.frame();
    t2.next = ContinueResume.frame();
    MVar fifo = new MVar(s.trace);
    check("w29f-fifo-t1-park", fifo.take(t1) == Abi.BLOCK, "t1 not parked");
    check("w29f-fifo-t2-park", fifo.take(t2) == Abi.BLOCK, "t2 not parked");
    Fiber wp = s.newFiber(0);
    wp.r[1] = "first";
    check("w29f-fifo-put", fifo.put(wp) == Abi.CONTINUE, "put blocked");
    s.caps.get(0).drainInbox();
    check(
        "w29f-fifo-order",
        t1.state == FiberState.READY && t2.state == FiberState.BLOCKED,
        "t1=" + t1.state + " t2=" + t2.state);
    check("w29f-fifo-value", "first".equals(t1.r[0]), "t1=" + t1.r[0]);
  }

  private static void mvarAndStmCancelWhileParked() {
    // Async-cancel entry points while parked: MVar Blocker.cancel (what
    // Fiber.clearBlockForAsync funnels throwTo into) and Stm.cancel.
    Scheduler s = new Scheduler(1);
    List<String> t = new ArrayList<>();
    MVar m = new MVar(t);
    Fiber taker = s.newFiber(0);
    taker.next = ContinueResume.frame();
    check("w29f-cancel-park", m.take(taker) == Abi.BLOCK, "taker not parked");
    check("w29f-cancel-blocked", taker.state == FiberState.BLOCKED, "state=" + taker.state);
    Object token = taker.waitToken;
    check("w29f-cancel-token", token != null, "no link-time token");
    // Blocker-interface cancel (the exact unlink async delivery requests):
    // removed from the queue, nothing left waiting.
    check("w29f-cancel-iface", m.cancel(taker, token) == CancelResult.REMOVED, "not removed");
    check("w29f-cancel-unlinked", m.waiters() == 0, "waiters=" + m.waiters());
    // Fiber-level cancel performs the same unlink plus the owner-side fiber
    // cleanup Fiber.clearBlockForAsync runs on REMOVED (READY, no stale
    // blockedOn/waitToken): re-park first, since the interface cancel above
    // already unlinked this waiter.
    Fiber taker2 = s.newFiber(0);
    taker2.next = ContinueResume.frame();
    check("w29f-cancel-park2", m.take(taker2) == Abi.BLOCK, "taker2 not parked");
    check("w29f-cancel-owner", m.cancel(taker2), "not waiting");
    check(
        "w29f-cancel-ready",
        taker2.state == FiberState.READY
            && taker2.blockedOn == null
            && taker2.waitToken == null,
        "state=" + taker2.state);
    // No lost wakeup: the cell still round-trips after the cancel.
    Fiber p = s.newFiber(0);
    p.r[1] = "after-cancel";
    check("w29f-cancel-put", m.put(p) == Abi.CONTINUE, "put blocked");
    Fiber t2 = s.newFiber(0);
    check("w29f-cancel-take", m.take(t2) == Abi.CONTINUE, "take blocked");
    check("w29f-cancel-value", "after-cancel".equals(t2.r[0]), "got " + t2.r[0]);
    // STM: park on retry, cancel, then a later commit finds no stuck watcher.
    TVar tv = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    StmTxn park = new StmTxn(t);
    park.read(tv);
    check("w29f-stm-park", park.finish(f, true) == StmTxn.Outcome.RETRY, "no RETRY");
    check("w29f-stm-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
    Stm.cancel(f);
    check(
        "w29f-stm-cancelled",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state);
    check(
        "w29f-stm-watches-clear",
        f.stmWatchTokens == null || f.stmWatchTokens.isEmpty(),
        "watches=" + f.stmWatchTokens);
    int wakesBefore = wakeCount(t);
    Fiber w = s.newFiber(0);
    StmTxn commit = new StmTxn(t);
    commit.write(tv, 1);
    check("w29f-stm-commit", commit.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("w29f-stm-no-stuck-wake", wakeCount(t) == wakesBefore, t.toString());
    s.caps.get(0).drainInbox();
    check("w29f-stm-still-ready", f.state == FiberState.READY, "state=" + f.state);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29FRtsStmAndMVarZeroAllocCheck");
    }
    stmZeroAllocTransfers();
    stmOrElseRetryWakeAndParity();
    stmRetainLogAndMultithread();
    waitEdgeRaceLitmus();
    mvarPingPongAndOrdering();
    mvarAndStmCancelWhileParked();
    System.out.println("Wave29FRtsStmAndMVarZeroAllocCheck: " + checks + " checks passed");
  }
}
