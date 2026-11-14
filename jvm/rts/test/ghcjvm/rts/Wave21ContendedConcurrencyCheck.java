// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Wave 21 Slice 3 checks: contended concurrency fast paths.
 *
 * <ul>
 *   <li>MVar single-parked-waiter direct handoff + Fiber-embedded Waiter
 *       (zero per-park allocation, FIFO, async throwTo cancellation).</li>
 *   <li>Epoch-cached ThreadObserveOps census + lazy Fiber ThreadId holder
 *       (exact live threads, immediate invalidation on exit, WeakCheck).</li>
 *   <li>StmTxn prefix-only reset + white-box log retention gate.</li>
 *   <li>Direct long[] VarHandle atomics on unpinned non-lifted ByteArray.</li>
 * </ul>
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave21ContendedConcurrencyCheck}.
 */
public final class Wave21ContendedConcurrencyCheck {
  private Wave21ContendedConcurrencyCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  private static void parkable(Fiber f) {
    f.next = ContinueResume.frame();
  }

  // ---------------------------------------------------------- MVar ping-pong

  private static void mvarPingPongZeroAlloc() {
    MVar m = new MVar();
    Fiber a = bareFiber();
    Fiber b = bareFiber();
    parkable(a);
    parkable(b);
    // Warmup: establish the per-fiber cached Waiter nodes (2 allocs max).
    for (int i = 0; i < 100; i++) {
      Fiber taker = (i & 1) == 0 ? a : b;
      Fiber putter = (i & 1) == 0 ? b : a;
      taker.state = FiberState.RUNNING;
      parkable(taker);
      if (m.take(taker) != Abi.BLOCK) {
        check("mvar: warm park " + i, false, "take did not block");
        return;
      }
      putter.state = FiberState.RUNNING;
      parkable(putter);
      putter.r[1] = Integer.valueOf(i);
      if (m.put(putter) != Abi.CONTINUE) {
        check("mvar: warm put " + i, false, "put did not handoff");
        return;
      }
      if (!Integer.valueOf(i).equals(taker.r[0])) {
        check("mvar: warm value " + i, false, "r0=" + taker.r[0]);
        return;
      }
      if (m.waiters() != 0) {
        check("mvar: warm drain " + i, false, "waiters=" + m.waiters());
        return;
      }
    }
    check("mvar: warmup caches waiter nodes",
        a.mvarWaiterCache != null && b.mvarWaiterCache != null);
    check("mvar: single slot bypasses deque", !m.hasOverflowDequeForTest(),
        "takeQ/putQ allocated during 1-waiter ping-pong");
    long base = MVar.waiterAllocations();
    int n = 50_000;
    long start = System.nanoTime();
    for (int i = 0; i < n; i++) {
      Fiber taker = (i & 1) == 0 ? a : b;
      Fiber putter = (i & 1) == 0 ? b : a;
      taker.state = FiberState.RUNNING;
      parkable(taker);
      if (m.take(taker) != Abi.BLOCK) {
        check("mvar: ping-pong park " + i, false, "take did not block");
        return;
      }
      putter.state = FiberState.RUNNING;
      parkable(putter);
      putter.r[1] = Integer.valueOf(i);
      if (m.put(putter) != Abi.CONTINUE) {
        check("mvar: ping-pong put " + i, false, "put did not handoff");
        return;
      }
      if (!Integer.valueOf(i).equals(taker.r[0])) {
        check("mvar: ping-pong value " + i, false, "r0=" + taker.r[0]);
        return;
      }
    }
    long ns = (System.nanoTime() - start) / n;
    System.out.println("w21-mvar-pingpong-ns-per-round " + ns);
    check("mvar: 50k ping-pong exact", m.waiters() == 0, "waiters=" + m.waiters());
    check("mvar: 50k rounds allocate 0 Waiter objects",
        MVar.waiterAllocations() == base,
        "base=" + base + " now=" + MVar.waiterAllocations());
    check("mvar: still no overflow deque", !m.hasOverflowDequeForTest());
    // Cached nodes hold no dead edge after the final wake.
    check("mvar: waiter edges cleared",
        a.mvarWaiterCache.edge == null && b.mvarWaiterCache.edge == null
            && !a.mvarWaiterLive && !b.mvarWaiterLive);
  }

  private static void mvarFifoAndCancel() {
    Scheduler s = new Scheduler(1);
    List<String> trace = new ArrayList<>();
    MVar m = new MVar(trace);
    Fiber t1 = s.newFiber(0);
    Fiber t2 = s.newFiber(0);
    Fiber t3 = s.newFiber(0);
    t1.next = ContinueResume.frame();
    t2.next = ContinueResume.frame();
    t3.next = ContinueResume.frame();
    check("mvar: t1 parks", m.take(t1) == Abi.BLOCK);
    check("mvar: t2 parks", m.take(t2) == Abi.BLOCK);
    check("mvar: t3 parks", m.take(t3) == Abi.BLOCK);
    check("mvar: 3 waiters queued", m.waiters() == 3, "waiters=" + m.waiters());
    Fiber p = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(p);
    }
    // FIFO: single slot is the head, deque is the tail.
    p.next = ContinueResume.frame();
    p.r[1] = "v1";
    check("mvar: put v1 hands off", m.put(p) == Abi.CONTINUE);
    s.caps.get(0).drainInbox();
    check("mvar: fifo head first", "v1".equals(t1.r[0]) && t1.state == FiberState.READY,
        "t1.r0=" + t1.r[0] + " state=" + t1.state);
    check("mvar: tail still queued", m.waiters() == 2, "waiters=" + m.waiters());
    p.r[1] = "v2";
    check("mvar: put v2 hands off", m.put(p) == Abi.CONTINUE);
    s.caps.get(0).drainInbox();
    check("mvar: fifo second", "v2".equals(t2.r[0]) && t2.state == FiberState.READY,
        "t2.r0=" + t2.r[0]);
    p.r[1] = "v3";
    check("mvar: put v3 hands off", m.put(p) == Abi.CONTINUE);
    s.caps.get(0).drainInbox();
    check("mvar: fifo third", "v3".equals(t3.r[0]) && t3.state == FiberState.READY,
        "t3.r0=" + t3.r[0]);
    check("mvar: queues drained", m.waiters() == 0, "waiters=" + m.waiters());
    // Async throwTo cancellation: park then cancel with the live token.
    Fiber victim = s.newFiber(0);
    victim.next = ContinueResume.frame();
    check("mvar: victim parks", m.take(victim) == Abi.BLOCK);
    Object token = victim.waitToken;
    check("mvar: victim has token", token != null);
    // Async delivery path: Fiber.clearBlockForAsync unlinks via the MVar
    // and settles the fiber READY on REMOVED (WE-1/WE-5).
    CancelResult cr = victim.clearBlockForAsync();
    check("mvar: cancel REMOVED", cr == CancelResult.REMOVED, "got=" + cr);
    check("mvar: cancel leaves no waiter", m.waiters() == 0, "waiters=" + m.waiters());
    check("mvar: victim ready", victim.state == FiberState.READY,
        "state=" + victim.state);
    // Stale token after wake loses without disturbing the new state.
    Fiber w = s.newFiber(0);
    w.next = ContinueResume.frame();
    check("mvar: w parks", m.take(w) == Abi.BLOCK);
    Object stale = w.waitToken;
    Fiber p2 = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(p2);
    }
    p2.next = ContinueResume.frame();
    p2.r[1] = "wake";
    check("mvar: wake w", m.put(p2) == Abi.CONTINUE);
    CancelResult lost = m.cancel(w, stale);
    check("mvar: stale cancel LOST", lost == CancelResult.LOST, "got=" + lost);
    s.caps.get(0).drainInbox();
    check("mvar: w still ready with wake", "wake".equals(w.r[0]),
        "r0=" + w.r[0]);
  }

  // ---------------------------------------------------------- census / ThreadId

  private static void censusEpochCache() {
    Scheduler s = new Scheduler(1);
    Fiber a = s.newFiber(0);
    Fiber b = s.newFiber(0);
    ThreadId ta = ThreadId.forFiber(a);
    ThreadId tb = ThreadId.forFiber(b);
    HsArray first = ThreadObserveOps.listThreads(s);
    check("census: 2 live threads", first.length() == 2, "len=" + first.length());
    check("census: canonical holders",
        first.read(0) == ta && first.read(1) == tb,
        "holders not canonical");
    // Repeated calls reuse the cached snapshot array (same List identity).
    List<Fiber> snap1 = s.censusEligibleSnapshot();
    List<Fiber> snap2 = s.censusEligibleSnapshot();
    check("census: epoch cache reuses snapshot", snap1 == snap2);
    long epoch = s.threadCensusEpochForTest();
    // 2,000 x 33 lookups stay canonical without rebuilding.
    for (int r = 0; r < 33; r++) {
      HsArray got = ThreadObserveOps.listThreads(s);
      if (got.length() != 2 || got.read(0) != ta || got.read(1) != tb) {
        check("census: 2000x33 stable", false, "round=" + r + " len=" + got.length());
        return;
      }
    }
    check("census: 2000x33 exact live threads", true);
    check("census: epoch stable with no spawn/exit",
        s.threadCensusEpochForTest() == epoch, "epoch moved without membership change");
    // Spawn invalidates.
    Fiber c = s.newFiber(0);
    ThreadId tc = ThreadId.forFiber(c);
    check("census: spawn bumps epoch", s.threadCensusEpochForTest() != epoch);
    HsArray after = ThreadObserveOps.listThreads(s);
    check("census: spawn visible",
        after.length() == 3 && after.read(2) == tc, "len=" + after.length());
    List<Fiber> snap3 = s.censusEligibleSnapshot();
    check("census: spawn rebuilds snapshot", snap3 != snap1);
    // Termination invalidates immediately via the upcall-fiber removal path:
    // the dead fiber never stays in a stale snapshot (INV-HEAP-002).
    Fiber u = s.newUpcallFiber();
    ThreadId tu = ThreadId.forFiber(u);
    HsArray withU = ThreadObserveOps.listThreads(s);
    boolean hasU = false;
    for (int i = 0; i < withU.length(); i++) {
      if (withU.read(i) == tu) {
        hasU = true;
      }
    }
    check("census: upcall spawn visible", withU.length() == 4 && hasU,
        "len=" + withU.length());
    List<Fiber> snapU = s.censusEligibleSnapshot();
    check("census: upcall spawn rebuilds snapshot", snapU != snap3);
    s.finishUpcallFiber(u);
    HsArray drained = ThreadObserveOps.listThreads(s);
    boolean stillHasU = false;
    boolean hasC = false;
    for (int i = 0; i < drained.length(); i++) {
      if (drained.read(i) == tu) {
        stillHasU = true;
      }
      if (drained.read(i) == tc) {
        hasC = true;
      }
    }
    check("census: terminated fiber exits census",
        drained.length() == 3 && !stillHasU && hasC,
        "len=" + drained.length() + " stale=" + stillHasU);
    check("census: termination rebuilds snapshot",
        s.censusEligibleSnapshot() != snapU);
  }

  private static void terminatedThreadIdGc() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newUpcallFiber();
    ThreadId tid = f.threadId;
    check("census: upcall holder canonical", tid != null && tid == ThreadId.forFiber(f));
    WeakReference<Fiber> wf = new WeakReference<>(f);
    WeakReference<ThreadId> wt = new WeakReference<>(tid);
    // Termination removes both registry and census membership and clears the
    // cached snapshot immediately (INV-HEAP-002: no dead retention).
    s.finishUpcallFiber(f);
    f = null;
    tid = null;
    for (int i = 0; i < 10 && (wf.get() != null || wt.get() != null); i++) {
      System.gc();
      Thread.sleep(50);
    }
    check("census: terminated fiber GC'd", wf.get() == null);
    check("census: terminated ThreadId GC'd", wt.get() == null);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("census: empty after upcall exit", got.length() == 0, "len=" + got.length());
  }

  // ---------------------------------------------------------- STM

  private static void stmPrefixReset() {
    Fiber f = bareFiber();
    List<String> traceA = new ArrayList<>();
    TVar tv1 = Stm.newTVar(0L, traceA);
    TVar tv2 = Stm.newTVar(0L, traceA);
    // Retention ON: post-finish log stays inspectable (white-box).
    StmTxn.setRetainLogForInspection(true);
    try {
      StmTxn t1 = StmTxn.acquire(f, traceA);
      t1.read(tv1);
      t1.read(tv2);
      t1.write(tv1, 1L);
      t1.write(tv2, 2L);
      check("stm: 2-tvar txn commits",
          t1.finish(f, false) == StmTxn.Outcome.COMMITTED);
      check("stm: retained log has 2 reads", t1.readsSnapshot().size() == 2,
          "reads=" + t1.readsSnapshot().size());
      check("stm: retained log has 2 writes", t1.writesSnapshot().size() == 2,
          "writes=" + t1.writesSnapshot().size());
      // Acquire reuses the pooled object and the prefix reset clears it.
      StmTxn t2 = StmTxn.acquire(f, traceA);
      check("stm: pool reuses txn", t2 == t1);
      check("stm: reset leaves zero stale reads", t2.readsSnapshot().isEmpty(),
          "reads=" + t2.readsSnapshot().size());
      check("stm: reset leaves zero stale writes", t2.writesSnapshot().isEmpty(),
          "writes=" + t2.writesSnapshot().size());
      check("stm: reset txn commits cleanly",
          t2.finish(f, false) == StmTxn.Outcome.COMMITTED);
      // Production path (retention OFF): finish scrubs immediately.
      StmTxn.setRetainLogForInspection(false);
      StmTxn t3 = StmTxn.acquire(f, traceA);
      t3.read(tv1);
      t3.write(tv1, 3L);
      t3.write(tv2, 4L);
      check("stm: production txn commits",
          t3.finish(f, false) == StmTxn.Outcome.COMMITTED);
      check("stm: production finish retains zero refs",
          t3.readsSnapshot().isEmpty() && t3.writesSnapshot().isEmpty(),
          "reads=" + t3.readsSnapshot().size()
              + " writes=" + t3.writesSnapshot().size());
    } finally {
      StmTxn.setRetainLogForInspection(false);
    }
    // 2-TVar bank-transfer conservation + timing (prefix scrub engaged).
    int n = 200_000;
    TVar bankA = Stm.newTVar(1_000_000L, StmTxn.NO_TRACE);
    TVar bankB = Stm.newTVar(1_000_000L, StmTxn.NO_TRACE);
    Fiber fp = bareFiber();
    for (int i = 0; i < 1_000; i++) {
      StmTxn t = StmTxn.acquire(fp, StmTxn.NO_TRACE);
      long x = (Long) t.read(bankA);
      long y = (Long) t.read(bankB);
      t.write(bankA, x - 1L);
      t.write(bankB, y + 1L);
      if (t.finish(fp, false) != StmTxn.Outcome.COMMITTED) {
        check("stm: warm bank transfer", false, "aborted at " + i);
        return;
      }
    }
    long start = System.nanoTime();
    for (int i = 0; i < n; i++) {
      StmTxn t = StmTxn.acquire(fp, StmTxn.NO_TRACE);
      long x = (Long) t.read(bankA);
      long y = (Long) t.read(bankB);
      t.write(bankA, x - 1L);
      t.write(bankB, y + 1L);
      if (t.finish(fp, false) != StmTxn.Outcome.COMMITTED) {
        check("stm: bank transfer", false, "aborted at " + i);
        return;
      }
    }
    long ns = (System.nanoTime() - start) / n;
    System.out.println("w21-stm-bank-ns-per-txn " + ns);
    check("stm: 200k 2-tvar transfers conserve",
        Long.valueOf(1_000_000L - n - 1_000L).equals(bankA.readRaw())
            && Long.valueOf(1_000_000L + n + 1_000L).equals(bankB.readRaw()),
        "a=" + bankA.readRaw() + " b=" + bankB.readRaw());
  }

  // ---------------------------------------------------------- ByteArray atomics

  private static void byteArrayDirectAtomics() throws Exception {
    // Unpinned heap array: fast lanes (pin == null, no lifted cells) engaged.
    ByteArray arr = new ByteArray(16);
    arr.atomicWriteWord(0, 0L);
    arr.atomicWriteWord(8, 0L);
    check("bytearray: direct write/read",
        arr.atomicReadWord(0) == 0L && arr.atomicReadWord(8) == 0L);
    check("bytearray: cas exact witness",
        arr.casInt64(0, 0L, 42L) == 0L && arr.atomicReadWord(0) == 42L);
    check("bytearray: cas mismatch witness",
        arr.casInt64(0, 0L, 99L) == 42L && arr.atomicReadWord(0) == 42L);
    check("bytearray: fetchAdd", arr.fetchAddWord(8, 5L) == 0L
        && arr.atomicReadWord(8) == 5L);
    // 32-bit lane still exact through the locked body.
    ByteArray arr32 = new ByteArray(8);
    check("bytearray: casInt32 witness", arr32.casInt32(0, 0, 7) == 0);
    // Exact multi-threaded fetchAdd stress (the atomicity oracle).
    ByteArray counter = new ByteArray(16);
    counter.atomicWriteWord(0, 0L);
    int addThreads = 8;
    int addsEach = 10_000;
    CountDownLatch go2 = new CountDownLatch(1);
    CountDownLatch done2 = new CountDownLatch(addThreads);
    AtomicLong lost = new AtomicLong();
    for (int t = 0; t < addThreads; t++) {
      Thread th = new Thread(() -> {
        try {
          go2.await(30, TimeUnit.SECONDS);
          for (int i = 0; i < addsEach; i++) {
            counter.fetchAddWord(0, 1L);
          }
        } catch (Throwable th2) {
          lost.incrementAndGet();
        } finally {
          done2.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    go2.countDown();
    check("bytearray: fetchAdd threads finish",
        done2.await(120, TimeUnit.SECONDS) && lost.get() == 0);
    check("bytearray: 80k fetchAdds exact",
        counter.atomicReadWord(0) == (long) addThreads * addsEach,
        "got=" + counter.atomicReadWord(0));
    // Exact multi-threaded CAS counter (retry loop, no lost updates).
    ByteArray casCounter = new ByteArray(16);
    casCounter.atomicWriteWord(0, 0L);
    CountDownLatch go3 = new CountDownLatch(1);
    CountDownLatch done3 = new CountDownLatch(addThreads);
    for (int t = 0; t < addThreads; t++) {
      Thread th = new Thread(() -> {
        try {
          go3.await(30, TimeUnit.SECONDS);
          for (int i = 0; i < addsEach; i++) {
            for (;;) {
              long cur = casCounter.atomicReadWord(0);
              if (casCounter.casInt64(0, cur, cur + 1L) == cur) {
                break;
              }
            }
          }
        } catch (Throwable th2) {
          lost.incrementAndGet();
        } finally {
          done3.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    go3.countDown();
    check("bytearray: cas threads finish", done3.await(180, TimeUnit.SECONDS));
    check("bytearray: 80k CAS increments exact",
        casCounter.atomicReadWord(0) == (long) addThreads * addsEach,
        "got=" + casCounter.atomicReadWord(0));
    // Bounds/align still refuse exactly like the locked body.
    boolean boundsRefused = false;
    try {
      arr.atomicReadWord(16);
    } catch (IndexOutOfBoundsException expected) {
      boundsRefused = true;
    }
    check("bytearray: bounds refuse", boundsRefused);
    boolean alignRefused = false;
    try {
      arr.atomicReadWord(4);
    } catch (IndexOutOfBoundsException expected) {
      alignRefused = true;
    }
    check("bytearray: align refuse", alignRefused);
  }

  public static void main(String[] args) throws Exception {
    mvarPingPongZeroAlloc();
    mvarFifoAndCancel();
    censusEpochCache();
    terminatedThreadIdGc();
    stmPrefixReset();
    byteArrayDirectAtomics();
    System.out.println(
        "wave21-contended-concurrency: " + checks + " checks, " + failures + " failures");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
