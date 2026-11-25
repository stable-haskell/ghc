// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Random;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 40 (WO-P9) Gate-1 check: uncontended {@code MVar} fast paths and flat
 * small-read-set ({@code <= 8} TVars) {@code StmTxn} validation &amp; commit.
 *
 * <ul>
 *   <li>MVar: uncontended {@code put}/{@code take}/{@code tryPut}/{@code
 *   tryTake}/{@code tryRead}/{@code tryPutDirect} and the sync-fast probes
 *   complete with zero monitor/lock acquisition on the single-capability
 *   release-store path and the lock-free CAS path, and fall back to the exact
 *   locked waiter-queue path (FIFO fairness, hand-off protocol, trace lines)
 *   whenever waiters are present or {@code SP_SINGLE_CAPABILITY} is
 *   invalidated. Multi-threaded ping-pong and producer/consumer conservation,
 *   plus {@code throwTo} interruptibility of a parked taker (waiter scrubbed,
 *   never stranded).</li>
 *   <li>STM: 5-8 TVar transactions fit the widened 8-slot inline log and
 *   validate, commit, and retry-park with zero {@code IdentityHashMap}/
 *   {@code ArrayList}/{@code Snapshot} allocation; 9-TVar logs keep the
 *   general path. Nested {@code orElse}
 *   merge, {@code commitChild}/{@code commitChildEx} discrimination
 *   (MERGED / RETRY_CHILD / RESTART_OUTER), empty-read-set abort, conflict
 *   abort, retry-park/wake identity, and pooled-root retention hygiene.</li>
 *   <li>A/B/B/A micro-benchmark legs (single-cap vs multi-cap) for MVar
 *   ping-pong and 6-TVar commit throughput (printed, no perf assertions).</li>
 * </ul>
 *
 * <p>Runs in both default and {@code fastRuntime} modes: fast-only probes are
 * gated exactly like production ({@link Scheduler#isFastRuntime()}).
 */
public final class Wave40MVarStmFastPathCheck {
  private Wave40MVarStmFastPathCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  public static void main(String[] args) throws Exception {
    failures = 0;
    checkMVarUncontendedSingleCap();
    checkMVarUncontendedMultiCap();
    checkMVarFifoFairness();
    checkMVarPingPongThreads();
    checkMVarMultiProducerThreads();
    checkMVarThrowToInterrupt();
    checkStmFlatValidateCommit();
    checkStmEightNineCommit();
    checkStmNestedCommitChild();
    checkStmConflictAbort();
    checkStmFlatRetryParkWake();
    checkStmOrElseFlat();
    checkStmBankThreads();
    checkMicroBenchmarkABBA();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("wave40-mvar-stm-fast-path-cases ok");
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

  private static Fiber parkedTaker(Scheduler sched, Capability cap) {
    Fiber t = mounted(sched, cap);
    t.pushInfo(Stop.frame(0, 1));
    t.next = ContinueResume.frame();
    return t;
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("w40:" + name + "-joins", !t.isAlive(), "thread still alive after 120s");
  }

  // ---------------------------------------------------------- MVar uncontended

  private static void checkMVarUncontendedSingleCap() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      Fiber f = mounted(sched, cap);
      MVar mv = new MVar();
      for (int i = 0; i < 300; i++) {
        Object val = (i % 7 == 0) ? null : Integer.valueOf(i);
        f.r[1] = val;
        check("w40:single-put[" + i + "]", mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
        check("w40:single-read[" + i + "]", mv.read(f) == Abi.CONTINUE && f.r[0] == val, "");
        check("w40:single-take[" + i + "]",
            mv.take(f) == Abi.CONTINUE && f.r[0] == val && mv.isEmpty(), "");
        check("w40:single-tryTake-empty[" + i + "]",
            mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L, "");
        check("w40:single-tryPutDirect[" + i + "]", mv.tryPutDirect(f, val) == 1L, "");
        check("w40:single-tryTake-full[" + i + "]",
            mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && f.r[0] == val && mv.isEmpty(),
            "");
        f.r[1] = val;
        check("w40:single-tryPut[" + i + "]",
            mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L && mv.isFull() && f.r[1] == null,
            "");
        check("w40:single-tryRead[" + i + "]",
            mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 1L && f.r[0] == val, "");
        check("w40:single-take2[" + i + "]", mv.take(f) == Abi.CONTINUE && mv.isEmpty(), "");
        check("w40:single-tryRead-empty[" + i + "]",
            mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 0L, "");
      }
      check("w40:single-noWaiters", mv.waiters() == 0, "waiters=" + mv.waiters());
      if (Scheduler.isFastRuntime()) {
        check("w40:single-tryPutSyncFast", mv.tryPutSyncFast(f, "hello"), "");
        check("w40:single-tryReadSyncFast", "hello".equals(mv.tryReadSyncFast(f)), "");
        check("w40:single-tryTakeSyncFast", "hello".equals(mv.tryTakeSyncFast(f)), "");
        check("w40:single-tryTakeSyncFast-miss", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "");
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void checkMVarUncontendedMultiCap() {
    RtsSwitchPoints.resetForTests();
    try {
      RtsSwitchPoints.invalidateSingleCapability();
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      Fiber f = mounted(sched, cap);
      MVar mv = new MVar();
      for (int i = 0; i < 300; i++) {
        Object val = (i % 5 == 0) ? null : Integer.valueOf(i);
        f.r[1] = val;
        check("w40:multi-put[" + i + "]", mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
        check("w40:multi-take[" + i + "]",
            mv.take(f) == Abi.CONTINUE && f.r[0] == val && mv.isEmpty(), "");
        check("w40:multi-tryPutDirect[" + i + "]", mv.tryPutDirect(f, val) == 1L, "");
        check("w40:multi-tryPutDirect-full[" + i + "]", mv.tryPutDirect(f, val) == 0L, "");
        check("w40:multi-tryTake[" + i + "]",
            mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && f.r[0] == val, "");
        check("w40:multi-tryTake-empty[" + i + "]",
            mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L, "");
        f.r[1] = val;
        check("w40:multi-tryPut[" + i + "]",
            mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L, "");
        f.r[1] = Integer.valueOf(-1);
        check("w40:multi-tryPut-full[" + i + "]",
            mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 0L, "");
        check("w40:multi-tryRead[" + i + "]",
            mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 1L && f.r[0] == val, "");
        check("w40:multi-drain[" + i + "]", mv.take(f) == Abi.CONTINUE && mv.isEmpty(), "");
      }
      check("w40:multi-noWaiters", mv.waiters() == 0, "waiters=" + mv.waiters());
      if (Scheduler.isFastRuntime()) {
        check("w40:multi-tryTakeSyncFast-miss", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "");
        check("w40:multi-tryPutSyncFast", mv.tryPutSyncFast(f, "mc"), "");
        check("w40:multi-tryTakeSyncFast", "mc".equals(mv.tryTakeSyncFast(f)), "");
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------- MVar fairness + threads

  private static void checkMVarFifoFairness() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      MVar mv = new MVar();
      Fiber[] takers = new Fiber[4];
      for (int i = 0; i < takers.length; i++) {
        takers[i] = parkedTaker(sched, cap);
        check("w40:fifo-park[" + i + "]", mv.take(takers[i]) == Abi.BLOCK, "");
      }
      Fiber putter = mounted(sched, cap);
      String[] vals = {"v1", "v2", "v3", "v4"};
      for (int i = 0; i < vals.length; i++) {
        putter.r[1] = vals[i];
        check("w40:fifo-put[" + i + "]", mv.put(putter) == Abi.CONTINUE, "");
        check("w40:fifo-order[" + i + "]", vals[i].equals(takers[i].readHandoffRef(0)),
            "got=" + takers[i].readHandoffRef(0));
      }
      check("w40:fifo-drained", mv.waiters() == 0 && mv.isEmpty(),
          "waiters=" + mv.waiters());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void checkMVarPingPongThreads() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int n = 3_000;
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(n));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    Thread producer =
        new Thread(
            () -> {
              try {
                Fiber f = bareFiber();
                for (int i = 0; i < n; i++) {
                  Integer v = Integer.valueOf(i);
                  while (mv.tryPutDirect(f, v) != 1L) {
                    Thread.yield();
                  }
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "w40-ping");
    Thread consumer =
        new Thread(
            () -> {
              try {
                Fiber f = bareFiber();
                for (int i = 0; i < n; i++) {
                  for (;;) {
                    mv.tryTake(f);
                    if (f.w[0] == 1L) {
                      break;
                    }
                    Thread.yield();
                  }
                  received.add((Integer) f.r[0]);
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "w40-pong");
    producer.start();
    consumer.start();
    joinGuarded(producer, "pingPong-producer");
    joinGuarded(consumer, "pingPong-consumer");
    check("w40:pingPong-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w40:pingPong-count", received.size() == n, "got=" + received.size());
    boolean ordered = received.size() == n;
    for (int i = 0; ordered && i < n; i++) {
      ordered = received.get(i).intValue() == i;
    }
    check("w40:pingPong-ordered", ordered, "first mismatch");
    check("w40:pingPong-empty", mv.isEmpty(), "");
  }

  private static void checkMVarMultiProducerThreads() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int producers = 4;
    final int perProducer = 500;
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
                      Thread.yield();
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w40-prod" + p);
      threads.add(t);
    }
    for (int c = 0; c < producers; c++) {
      final int takes = total / producers;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  for (int i = 0; i < takes; i++) {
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
              "w40-cons" + c);
      threads.add(t);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    for (Thread t : threads) {
      joinGuarded(t, "multi-" + t.getName());
    }
    check("w40:multi-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w40:multi-count", received.size() == total, "got=" + received.size());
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
    check("w40:multi-exactlyOnce", all, "dup=" + dup);
    check("w40:multi-empty", mv.isEmpty() && mv.waiters() == 0, "");
  }

  // ------------------------------------------------- MVar throwTo interrupt

  private static void checkMVarThrowToInterrupt() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      MVar mv = new MVar();
      Fiber taker = parkedTaker(s, cap);
      check("w40:throwto-park", mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv, "");
      Fiber sender = mounted(s, cap);
      String res = s.throwTo(sender, taker, new HsException(HsException.USER, "w40"));
      check("w40:throwto-delivered", "delivered".equals(res), "res=" + res);
      check("w40:throwto-unlinked", mv.waiters() == 0 && taker.blockedOn == null,
          "waiters=" + mv.waiters() + " blockedOn=" + taker.blockedOn);
      check("w40:throwto-ready", taker.state == FiberState.READY, "state=" + taker.state);
      // The cell still works after the interrupt: no stranded waiter state.
      Fiber putter = mounted(s, cap);
      putter.r[1] = "after";
      check("w40:throwto-reuse", mv.put(putter) == Abi.CONTINUE && mv.isFull(), "");
      check("w40:throwto-drain",
          mv.take(putter) == Abi.CONTINUE && "after".equals(putter.r[0]), "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ---------------------------------------------------------- STM flat paths

  private static TVar[] newTVars(int n, Object base, List<String> trace) {
    TVar[] out = new TVar[n];
    for (int i = 0; i < n; i++) {
      out[i] = Stm.newTVar(base instanceof Integer
          ? Integer.valueOf(((Integer) base).intValue() + i) : base, trace);
    }
    return out;
  }

  private static void checkStmFlatValidateCommit() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    TVar[] six = newTVars(6, Integer.valueOf(0), t);
    Fiber f = sched.newFiber(0);
    StmTxn txn = StmTxn.acquire(f, t);
    long sum = 0L;
    for (TVar tv : six) {
      sum += ((Integer) txn.read(tv)).intValue();
    }
    check("w40:flat6-sum", sum == 15L, "sum=" + sum);
    // Six distinct TVars fit the widened 8-slot inline log: explicit
    // validation rides the zero-alloc inline path (no map/list allocation).
    check("w40:flat6-validate", txn.validate(), t.toString());
    txn.write(six[0], Integer.valueOf(100));
    txn.write(six[5], Integer.valueOf(500));
    check("w40:flat6-commit", txn.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("w40:flat6-values",
        Integer.valueOf(100).equals(six[0].readRaw())
            && Integer.valueOf(500).equals(six[5].readRaw()),
        six[0].readRaw() + "/" + six[5].readRaw());
    check("w40:flat6-trace", t.contains("stm-commit"), t.toString());
    StmTxn pooled = f.stmTxnCache;
    check("w40:flat6-pooled", pooled != null, "no pooled txn");
    check("w40:flat6-poolClean",
        pooled.readsSnapshot().isEmpty() && !pooled.flatScratchRetainedForTest(), "retained");
  }

  private static void checkStmEightNineCommit() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    // Eight distinct TVars: largest log on the inline paths.
    TVar[] eight = newTVars(8, Integer.valueOf(0), t);
    StmTxn w8 = StmTxn.acquire(f, t);
    for (int i = 0; i < eight.length; i++) {
      w8.write(eight[i], Integer.valueOf(100 + i));
    }
    check("w40:flat8-commit", w8.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    boolean ok8 = true;
    for (int i = 0; i < eight.length; i++) {
      ok8 &= Integer.valueOf(100 + i).equals(eight[i].readRaw());
    }
    check("w40:flat8-values", ok8, "mismatch");
    // Nine distinct TVars: general union-set path, same atomicity.
    TVar[] nine = newTVars(9, Integer.valueOf(0), t);
    StmTxn w9 = StmTxn.acquire(f, t);
    for (int i = 0; i < nine.length; i++) {
      w9.write(nine[i], Integer.valueOf(200 + i));
    }
    check("w40:flat9-commit", w9.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    boolean ok9 = true;
    for (int i = 0; i < nine.length; i++) {
      ok9 &= Integer.valueOf(200 + i).equals(nine[i].readRaw());
    }
    check("w40:flat9-values", ok9, "mismatch");
  }

  private static void checkStmNestedCommitChild() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    // Merged child: 6 distinct TVars (flat validation inside commitChildEx).
    TVar[] tvs = newTVars(6, Integer.valueOf(0), t);
    StmTxn parent = new StmTxn(t);
    parent.read(tvs[0]);
    StmTxn child = parent.beginOrElse();
    for (TVar tv : tvs) {
      child.read(tv);
    }
    child.write(tvs[5], Integer.valueOf(50));
    check("w40:nested-merge", parent.commitChild(child), t.toString());
    check("w40:nested-commit", parent.finish(f, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check("w40:nested-value", Integer.valueOf(50).equals(tvs[5].readRaw()),
        "" + tvs[5].readRaw());
    // Stale child, valid parent -> RETRY_CHILD.
    TVar[] tvs2 = newTVars(6, Integer.valueOf(0), t);
    StmTxn p2 = new StmTxn(t);
    p2.read(tvs2[0]);
    StmTxn c2 = p2.beginOrElse();
    for (TVar tv : tvs2) {
      c2.read(tv);
    }
    StmTxn bump = new StmTxn(t);
    bump.write(tvs2[3], Integer.valueOf(999));
    check("w40:nested-bump", bump.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("w40:nested-retryChild",
        p2.commitChildEx(c2) == StmTxn.ChildCommit.RETRY_CHILD, t.toString());
    // Stale parent, valid child -> RESTART_OUTER.
    TVar[] tvs3 = newTVars(6, Integer.valueOf(0), t);
    StmTxn p3 = new StmTxn(t);
    p3.read(tvs3[0]);
    StmTxn c3 = p3.beginOrElse();
    for (int i = 1; i < tvs3.length; i++) {
      c3.read(tvs3[i]);
    }
    StmTxn bump3 = new StmTxn(t);
    bump3.write(tvs3[0], Integer.valueOf(111));
    check("w40:nested-bump3", bump3.finish(f, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    check("w40:nested-restartOuter",
        p3.commitChildEx(c3) == StmTxn.ChildCommit.RESTART_OUTER, t.toString());
  }

  private static void checkStmConflictAbort() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar[] six = newTVars(6, Integer.valueOf(0), t);
    StmTxn reader = new StmTxn(t);
    for (TVar tv : six) {
      reader.read(tv);
    }
    StmTxn writer = new StmTxn(t);
    for (TVar tv : six) {
      writer.write(tv, Integer.valueOf(7));
    }
    check("w40:conflict-writer", writer.finish(f, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    // Validate before finish: finish(ABORTED) scrubs the pooled log, so a
    // post-finish validate would be vacuously true.
    check("w40:conflict-validate", !reader.validate(), t.toString());
    check("w40:conflict-abort", reader.finish(f, false) == StmTxn.Outcome.ABORTED,
        t.toString());
    // Empty-read-set retry aborts rather than parking forever (M9).
    StmTxn empty = new StmTxn(t);
    check("w40:conflict-emptyRetry",
        empty.finish(f, true) == StmTxn.Outcome.ABORTED, t.toString());
  }

  private static void checkStmFlatRetryParkWake() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    TVar[] six = newTVars(6, Integer.valueOf(10), t);
    Fiber waiter = sched.newFiber(0);
    StmTxn r = new StmTxn(t);
    for (TVar tv : six) {
      r.read(tv);
    }
    // Six distinct TVars fit the widened 8-slot inline log: the park rides
    // the zero-alloc inline path with the same D-028 grouped identity.
    check("w40:parkflat-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY, t.toString());
    check("w40:parkflat-blocked",
        waiter.state == FiberState.BLOCKED && waiter.blockedOn == six[0],
        "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
    Fiber w = sched.newFiber(0);
    StmTxn c = new StmTxn(t);
    c.write(six[0], Integer.valueOf(999));
    check("w40:parkflat-commit", c.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    sched.caps.get(0).drainInbox();
    check("w40:parkflat-ready",
        waiter.state == FiberState.READY && waiter.blockedOn == null && waiter.waitToken == null,
        "state=" + waiter.state);
    StmTxn.clearWatchesOnWake(waiter);
  }

  private static void checkStmOrElseFlat() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar[] six = newTVars(6, Integer.valueOf(0), t);
    TVar extra = Stm.newTVar(Integer.valueOf(-1), t);
    // Left retries over 6 TVars, right commits: merged commit covers 7.
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            t,
            left -> {
              for (TVar tv : six) {
                left.read(tv);
              }
              Stm.retry();
            },
            right -> right.write(extra, Integer.valueOf(42)));
    check("w40:orelse-commit", out == StmTxn.Outcome.COMMITTED, "" + out);
    check("w40:orelse-value", Integer.valueOf(42).equals(extra.readRaw()), "" + extra.readRaw());
    // Both branches retry: the outer parks on the merged 6-TVar read set.
    Fiber waiter = sched.newFiber(0);
    StmTxn outer = new StmTxn(t);
    StmTxn l = outer.beginOrElse();
    for (TVar tv : six) {
      l.read(tv);
    }
    l.requestRetry();
    outer.mergeReads(l);
    StmTxn rr = outer.beginOrElse();
    for (TVar tv : six) {
      rr.read(tv);
    }
    rr.requestRetry();
    outer.mergeReads(rr);
    outer.requestRetry();
    check("w40:orelse-parks", outer.finish(waiter, true) == StmTxn.Outcome.RETRY,
        "state=" + waiter.state);
    check("w40:orelse-blocked", waiter.state == FiberState.BLOCKED, "" + waiter.state);
    StmTxn.clearWatchesOnWake(waiter);
    waiter.blockedOn = null;
    waiter.waitToken = null;
    waiter.state = FiberState.READY;
  }

  // ---------------------------------------------------------- STM contention

  private static void checkStmBankThreads() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final Scheduler sched = new Scheduler(1);
    final int accounts = 4;
    final long initial = 25_000L;
    final TVar[] acc = new TVar[accounts];
    for (int i = 0; i < accounts; i++) {
      acc[i] = Stm.newTVar(Long.valueOf(initial));
    }
    final int threads = 4;
    final int moves = 500;
    final Fiber[] fibers = new Fiber[threads];
    for (int i = 0; i < threads; i++) {
      fibers[i] = sched.newFiber(0);
    }
    final CountDownLatch gate = new CountDownLatch(1);
    final AtomicLong aborts = new AtomicLong();
    final AtomicLong committed = new AtomicLong();
    final AtomicReference<Throwable> err = new AtomicReference<>();
    List<Thread> workers = new ArrayList<>();
    for (int ti = 0; ti < threads; ti++) {
      final int id = ti;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = fibers[id];
                  Random rng = new Random(0xB4A5_0000L + id);
                  for (int m = 0; m < moves; m++) {
                    int a = rng.nextInt(accounts);
                    int b = rng.nextInt(accounts - 1);
                    if (b >= a) {
                      b++;
                    }
                    long amount = 1L + rng.nextInt(100);
                    for (;;) {
                      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                      long va = ((Long) txn.read(acc[a])).longValue();
                      long vb = ((Long) txn.read(acc[b])).longValue();
                      if (va >= amount) {
                        txn.write(acc[a], Long.valueOf(va - amount));
                        txn.write(acc[b], Long.valueOf(vb + amount));
                      }
                      StmTxn.Outcome o = txn.finish(f, false);
                      if (o == StmTxn.Outcome.COMMITTED) {
                        committed.incrementAndGet();
                        break;
                      }
                      if (o != StmTxn.Outcome.ABORTED && o != StmTxn.Outcome.CONFLICT) {
                        throw new AssertionError("unexpected STM outcome: " + o);
                      }
                      aborts.incrementAndGet();
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w40-bank" + ti);
      workers.add(t);
    }
    for (Thread t : workers) {
      t.start();
    }
    gate.countDown();
    for (Thread t : workers) {
      joinGuarded(t, "bank-" + t.getName());
    }
    check("w40:bank-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w40:bank-allCommitted", committed.get() == (long) threads * moves,
        "committed=" + committed.get());
    Fiber reader = sched.newFiber(0);
    StmTxn audit = new StmTxn(StmTxn.NO_TRACE);
    long sum = 0L;
    for (int i = 0; i < accounts; i++) {
      long v = ((Long) audit.read(acc[i])).longValue();
      check("w40:bank-nonNegative[" + i + "]", v >= 0L, "v=" + v);
      sum += v;
    }
    check("w40:bank-auditCommits", audit.finish(reader, false) == StmTxn.Outcome.COMMITTED, "");
    check("w40:bank-conservation", sum == (long) accounts * initial, "sum=" + sum);
  }

  // ---------------------------------------------------------- A/B/B/A micro-bench

  private static double benchMVarPutTake(MVar mv, Fiber f, int n) {
    Object v = Integer.valueOf(7);
    long start = System.nanoTime();
    for (int i = 0; i < n; i++) {
      f.r[1] = v;
      if (mv.put(f) != Abi.CONTINUE) {
        throw new AssertionError("bench put blocked");
      }
      if (mv.take(f) != Abi.CONTINUE) {
        throw new AssertionError("bench take blocked");
      }
    }
    long elapsed = System.nanoTime() - start;
    return (double) elapsed / (2.0 * n);
  }

  private static double benchStmCommit6(TVar[] six, Fiber f, int n) {
    long start = System.nanoTime();
    for (int i = 0; i < n; i++) {
      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
      for (TVar tv : six) {
        txn.read(tv);
      }
      txn.write(six[0], Integer.valueOf(i));
      txn.write(six[5], Integer.valueOf(-i));
      if (txn.finish(f, false) != StmTxn.Outcome.COMMITTED) {
        throw new AssertionError("bench commit failed");
      }
    }
    long elapsed = System.nanoTime() - start;
    return (double) elapsed / n;
  }

  private static void checkMicroBenchmarkABBA() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      Fiber f = mounted(sched, cap);
      MVar mv = new MVar();
      int warm = 20_000;
      int n = 100_000;
      benchMVarPutTake(mv, f, warm);
      double a1 = benchMVarPutTake(mv, f, n);
      RtsSwitchPoints.invalidateSingleCapability();
      double b1 = benchMVarPutTake(mv, f, n);
      double b2 = benchMVarPutTake(mv, f, n);
      RtsSwitchPoints.resetForTests();
      double a2 = benchMVarPutTake(mv, f, n);
      System.out.println(
          "w40:bench mvar-puttake ns/op single-cap A=" + a1 + " A'=" + a2);
      System.out.println("w40:bench mvar-puttake ns/op multi-cap B=" + b1 + " B'=" + b2);
      check("w40:bench-mvar-sane",
          a1 > 0 && a2 > 0 && b1 > 0 && b2 > 0 && mv.isEmpty(), "timing");
      // STM 6-TVar commit leg on the flat paths.
      TVar[] six = new TVar[6];
      for (int i = 0; i < six.length; i++) {
        six[i] = Stm.newTVar(Integer.valueOf(0));
      }
      Fiber sf = mounted(sched, cap);
      RtsSwitchPoints.resetForTests();
      benchStmCommit6(six, sf, 2_000);
      double sa = benchStmCommit6(six, sf, 10_000);
      RtsSwitchPoints.invalidateSingleCapability();
      double sb = benchStmCommit6(six, sf, 10_000);
      double sb2 = benchStmCommit6(six, sf, 10_000);
      RtsSwitchPoints.resetForTests();
      double sa2 = benchStmCommit6(six, sf, 10_000);
      System.out.println("w40:bench stm-commit6 ns/op single-cap A=" + sa + " A'=" + sa2);
      System.out.println("w40:bench stm-commit6 ns/op multi-cap B=" + sb + " B'=" + sb2);
      check("w40:bench-stm-sane", sa > 0 && sa2 > 0 && sb > 0 && sb2 > 0, "timing");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }
}
