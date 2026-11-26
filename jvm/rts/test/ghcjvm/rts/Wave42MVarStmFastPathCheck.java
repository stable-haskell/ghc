// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Lane 5C ({@code WO-RTS-MVAR-STM-FASTPATH}) Gate-1 check: uncontended
 * {@code MVar} take/put {@code VarHandle} CAS fast path with the waiter-queue
 * slow paths outlined (hot entries under C2 {@code FreqInlineSize}, 325 B),
 * zero-allocation 2-slot inline {@code StmTxn} read/write-set reuse on the
 * pooled {@code Fiber} root, and preserved JMM acquire/release ordering plus
 * {@code throwTo} interruptibility.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression (failing-first): the hot {@code MVar.put}/{@code take}
 *   entries measure at/under 325 B of {@code Code} while the waiter-queue
 *   slow paths live out of line ({@code takeSlow}/{@code putSlow} exist as
 *   separate methods, and {@code takeSlow} stays above budget so C2 never
 *   inlines the park arms into the uncontended CAS caller); the pooled
 *   {@code StmTxn} root is the identical instance across consecutive
 *   {@code acquire} calls with a scrubbed log (zero retained guest
 *   references).</li>
 *   <li>Positive ({@code +}): single-thread put/take/read round trips
 *   (including a null payload); 2-thread strict-alternation ping-pong with
 *   exact ordering, exactly-once delivery, and zero waiter-node allocation
 *   growth; 2-TVar STM commit with pooled reuse; {@code orElse} left-retry
 *   falling through to a right-branch commit; {@code retry} park followed by
 *   a committing write that wakes the waiter; conflicting-reader abort that
 *   publishes nothing.</li>
 *   <li>Negative ({@code -}): {@code tryTake} on empty fails closed
 *   (flag 0, no park); {@code tryPutDirect} on full misses without
 *   publishing; blocking {@code take} on empty parks and is then cancelled
 *   with zero stranded waiters; empty-read-set {@code retry} aborts instead
 *   of parking forever; both-branches-retry {@code orElse} parks instead of
 *   committing; a stale reader validates false and aborts.</li>
 *   <li>Interruptibility: {@code throwTo} into a fiber blocked in
 *   {@code takeMVar} unlinks the waiter, readies the fiber, and leaves the
 *   cell reusable.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave42MVarStmFastPathCheck} (also with
 * {@code -Dghcjvm.fastRuntime=true}).
 */
public final class Wave42MVarStmFastPathCheck {
  private Wave42MVarStmFastPathCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  /** C2 {@code FreqInlineSize}: methods above this never inline when hot. */
  private static final int FREQ_INLINE_SIZE = 325;

  public static void main(String[] args) throws Exception {
    failures = 0;
    regressionHotPathBudgets();
    regressionPooledTxnReuse();
    plusSingleThreadFastPath();
    plusPingPongThreads();
    plusStmTwoSlotCommit();
    plusStmOrElseLeftRetry();
    plusStmRetryParkWake();
    plusStmConflictRollback();
    minusRefusals();
    minusStmRefusals();
    interruptThrowToBlockedTake();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("wave42-mvar-stm-fastpath-cases ok");
  }

  private static Fiber bareFiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  /** Fiber staged to park: return frame plus the resume point. */
  private static Fiber parkedTaker(Scheduler sched, Capability cap) {
    Fiber t = mounted(sched, cap);
    t.pushInfo(Stop.frame(0, 1));
    t.next = ContinueResume.frame();
    return t;
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("w42fp:" + name + "-joins", !t.isAlive(), "thread still alive after 120s");
  }

  /** {@code Code} length per method, keyed by JVM name+descriptor. */
  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static int codeLenByName(Map<String, Integer> lens, String name) {
    int best = -1;
    for (Map.Entry<String, Integer> e : lens.entrySet()) {
      if (e.getKey().startsWith(name + "(")) {
        best = Math.max(best, e.getValue());
      }
    }
    return best;
  }

  // ---------------------------------------------------------- regression pins

  private static void regressionHotPathBudgets() throws Exception {
    RtsSwitchPoints.resetForTests();
    try {
      Map<String, Integer> lens = codeLengths(MVar.class);
      int putLen = codeLenByName(lens, "put");
      int takeLen = codeLenByName(lens, "take");
      int takeSlowLen = codeLenByName(lens, "takeSlow");
      int putSlowLen = codeLenByName(lens, "putSlow");
      check("w42fp:put-under-budget", putLen >= 0 && putLen <= FREQ_INLINE_SIZE,
          "put Code=" + putLen + "B");
      check("w42fp:take-under-budget", takeLen >= 0 && takeLen <= FREQ_INLINE_SIZE,
          "take Code=" + takeLen + "B");
      // The waiter-queue slow paths are outlined: they exist as separate
      // methods, and the take park arms stay above the inline budget so C2
      // never inlines them into the uncontended CAS caller.
      check("w42fp:takeSlow-outlined", takeSlowLen > FREQ_INLINE_SIZE,
          "takeSlow Code=" + takeSlowLen + "B");
      check("w42fp:putSlow-outlined", putSlowLen > 0, "putSlow Code=" + putSlowLen + "B");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void regressionPooledTxnReuse() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar a = Stm.newTVar(Integer.valueOf(1), t);
    TVar b = Stm.newTVar(Integer.valueOf(2), t);
    // Two consecutive 2-slot transactions reuse the identical pooled root
    // with zero reallocation of the transaction object itself.
    StmTxn first = StmTxn.acquire(f, StmTxn.NO_TRACE);
    first.read(a);
    first.write(b, Integer.valueOf(20));
    check("w42fp:pool-commit1",
        first.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    StmTxn pooled = f.stmTxnCache;
    check("w42fp:pool-stashed", pooled != null, "no pooled txn");
    StmTxn second = StmTxn.acquire(f, StmTxn.NO_TRACE);
    check("w42fp:pool-same-instance", second == pooled, "reallocated pooled root");
    second.read(a);
    second.read(b);
    check("w42fp:pool-commit2",
        second.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("w42fp:pool-values",
        Integer.valueOf(1).equals(a.readRaw()) && Integer.valueOf(20).equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
    StmTxn retained = f.stmTxnCache;
    check("w42fp:pool-clean",
        retained != null
            && retained.readsSnapshot().isEmpty()
            && !retained.flatScratchRetainedForTest(),
        "pooled root retains guest references");
  }

  // ---------------------------------------------------- positive: uncontended

  private static void plusSingleThreadFastPath() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      Fiber f = mounted(sched, cap);
      MVar mv = new MVar();
      for (int i = 0; i < 200; i++) {
        Object val = (i % 9 == 0) ? null : Integer.valueOf(i);
        f.r[1] = val;
        check("w42fp:fast-put[" + i + "]",
            mv.put(f) == Abi.CONTINUE && mv.isFull(), "i=" + i);
        check("w42fp:fast-read[" + i + "]",
            mv.read(f) == Abi.CONTINUE && f.r[0] == val, "i=" + i);
        check("w42fp:fast-take[" + i + "]",
            mv.take(f) == Abi.CONTINUE && f.r[0] == val && mv.isEmpty(), "i=" + i);
      }
      check("w42fp:fast-noWaiters", mv.waiters() == 0, "waiters=" + mv.waiters());
      check("w42fp:fast-noOverflowDeque", !mv.hasOverflowDequeForTest(), "deque allocated");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------ positive: contended ping-pong

  private static void plusPingPongThreads() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int n = 2000;
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(n));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    long waiterAllocsBefore = MVar.waiterAllocations();
    Thread producer =
        new Thread(
            () -> {
              try {
                gate.await();
                Fiber f = bareFiber();
                for (int i = 0; i < n; i++) {
                  while (mv.tryPutDirect(f, Integer.valueOf(i)) != 1L) {
                    Thread.yield();
                  }
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "w42fp-ping");
    Thread consumer =
        new Thread(
            () -> {
              try {
                gate.await();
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
            "w42fp-pong");
    producer.start();
    consumer.start();
    gate.countDown();
    joinGuarded(producer, "pingPong-producer");
    joinGuarded(consumer, "pingPong-consumer");
    check("w42fp:pong-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w42fp:pong-count", received.size() == n, "got=" + received.size());
    boolean ordered = received.size() == n;
    for (int i = 0; ordered && i < n; i++) {
      ordered = received.get(i).intValue() == i;
    }
    // Strict-alternation ordering across two OS threads proves the JMM
    // acquire/release pairing on the cell word end to end.
    check("w42fp:pong-ordered", ordered, "first mismatch");
    check("w42fp:pong-empty", mv.isEmpty() && mv.waiters() == 0, "");
    // Lock-free ping-pong parks nothing: zero waiter-node allocation.
    check("w42fp:pong-zeroWaiterAlloc",
        MVar.waiterAllocations() == waiterAllocsBefore,
        "delta=" + (MVar.waiterAllocations() - waiterAllocsBefore));
  }

  // ------------------------------------------------------- positive: STM log

  private static void plusStmTwoSlotCommit() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar a = Stm.newTVar(Integer.valueOf(10), t);
    TVar b = Stm.newTVar(Integer.valueOf(20), t);
    StmTxn txn = StmTxn.acquire(f, t);
    check("w42fp:stm2-read",
        Integer.valueOf(10).equals(txn.read(a)) && Integer.valueOf(20).equals(txn.read(b)),
        t.toString());
    txn.write(a, Integer.valueOf(11));
    txn.write(b, Integer.valueOf(22));
    check("w42fp:stm2-commit",
        txn.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("w42fp:stm2-values",
        Integer.valueOf(11).equals(a.readRaw()) && Integer.valueOf(22).equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
    check("w42fp:stm2-trace", t.contains("stm-commit"), t.toString());
  }

  private static void plusStmOrElseLeftRetry() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar extra = Stm.newTVar(Integer.valueOf(-1), t);
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            t,
            left -> {
              left.read(extra);
              Stm.retry();
            },
            right -> right.write(extra, Integer.valueOf(42)));
    check("w42fp:orelse-commit", out == StmTxn.Outcome.COMMITTED, "" + out);
    check("w42fp:orelse-value",
        Integer.valueOf(42).equals(extra.readRaw()), "" + extra.readRaw());
  }

  private static void plusStmRetryParkWake() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    TVar tv = Stm.newTVar(Integer.valueOf(10), t);
    Fiber waiter = sched.newFiber(0);
    StmTxn r = new StmTxn(t);
    r.read(tv);
    check("w42fp:retry-parks",
        r.finish(waiter, true) == StmTxn.Outcome.RETRY, t.toString());
    check("w42fp:retry-blocked",
        waiter.state == FiberState.BLOCKED && waiter.blockedOn == tv,
        "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
    Fiber w = sched.newFiber(0);
    StmTxn c = new StmTxn(t);
    c.write(tv, Integer.valueOf(999));
    check("w42fp:retry-commit",
        c.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    sched.caps.get(0).drainInbox();
    check("w42fp:retry-ready",
        waiter.state == FiberState.READY && waiter.blockedOn == null && waiter.waitToken == null,
        "state=" + waiter.state);
    StmTxn.clearWatchesOnWake(waiter);
  }

  private static void plusStmConflictRollback() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar a = Stm.newTVar(Integer.valueOf(1), t);
    TVar b = Stm.newTVar(Integer.valueOf(2), t);
    // Stale reader stages a write, then a concurrent writer commits first:
    // the reader aborts and publishes nothing (atomic rollback).
    StmTxn reader = new StmTxn(t);
    reader.read(a);
    reader.read(b);
    reader.write(a, Integer.valueOf(111));
    StmTxn writer = new StmTxn(t);
    writer.write(a, Integer.valueOf(7));
    writer.write(b, Integer.valueOf(8));
    check("w42fp:rollback-writer",
        writer.finish(f, false) == StmTxn.Outcome.COMMITTED, t.toString());
    check("w42fp:rollback-validate", !reader.validate(), t.toString());
    check("w42fp:rollback-abort",
        reader.finish(f, false) == StmTxn.Outcome.ABORTED, t.toString());
    check("w42fp:rollback-values",
        Integer.valueOf(7).equals(a.readRaw()) && Integer.valueOf(8).equals(b.readRaw()),
        a.readRaw() + "/" + b.readRaw());
  }

  // ------------------------------------------------------- negative: refuse

  private static void minusRefusals() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      Fiber f = mounted(sched, cap);
      MVar mv = new MVar();
      // tryTake on empty fails closed: flag 0, no park, no waiter.
      check("w42fp:neg-tryTake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L && mv.waiters() == 0, "");
      // tryPutDirect on full misses without publishing or parking.
      f.r[1] = Integer.valueOf(1);
      check("w42fp:neg-put-full-setup",
          mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
      check("w42fp:neg-tryPutDirect-full",
          mv.tryPutDirect(f, Integer.valueOf(2)) != 1L, "");
      check("w42fp:neg-full-kept",
          mv.isFull() && mv.read(f) == Abi.CONTINUE && Integer.valueOf(1).equals(f.r[0]),
          "r0=" + f.r[0]);
      // Drain the full cell first; the blocking take below runs on empty.
      check("w42fp:neg-drain",
          mv.take(f) == Abi.CONTINUE && Integer.valueOf(1).equals(f.r[0])
              && mv.isEmpty(),
          "r0=" + f.r[0]);
      // Blocking take on empty parks, then cancels with zero residue.
      Fiber taker = parkedTaker(sched, cap);
      check("w42fp:neg-take-parks",
          mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv, "");
      check("w42fp:neg-cancel", mv.cancel(taker) && mv.waiters() == 0,
          "waiters=" + mv.waiters());
      check("w42fp:neg-cancel-unlinked", taker.blockedOn == null, "");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void minusStmRefusals() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    // Empty-read-set retry aborts rather than parking forever (M9).
    StmTxn empty = new StmTxn(t);
    check("w42fp:neg-emptyRetry",
        empty.finish(f, true) == StmTxn.Outcome.ABORTED, t.toString());
    // Both orElse branches retry: the outer parks, never commits.
    TVar a = Stm.newTVar(Integer.valueOf(0), t);
    TVar b = Stm.newTVar(Integer.valueOf(0), t);
    Fiber waiter = sched.newFiber(0);
    StmTxn outer = new StmTxn(t);
    StmTxn l = outer.beginOrElse();
    l.read(a);
    l.requestRetry();
    outer.mergeReads(l);
    StmTxn rr = outer.beginOrElse();
    rr.read(b);
    rr.requestRetry();
    outer.mergeReads(rr);
    outer.requestRetry();
    check("w42fp:neg-orelse-parks",
        outer.finish(waiter, true) == StmTxn.Outcome.RETRY, "state=" + waiter.state);
    check("w42fp:neg-orelse-blocked",
        waiter.state == FiberState.BLOCKED, "" + waiter.state);
    StmTxn.clearWatchesOnWake(waiter);
    waiter.blockedOn = null;
    waiter.waitToken = null;
    waiter.state = FiberState.READY;
  }

  // -------------------------------------------- interruptibility: throwTo

  private static void interruptThrowToBlockedTake() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      MVar mv = new MVar();
      Fiber taker = parkedTaker(s, cap);
      check("w42fp:throwto-park",
          mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv, "");
      Fiber sender = mounted(s, cap);
      String res = s.throwTo(sender, taker, new HsException(HsException.USER, "w42fp"));
      check("w42fp:throwto-delivered", "delivered".equals(res), "res=" + res);
      check("w42fp:throwto-unlinked",
          mv.waiters() == 0 && taker.blockedOn == null,
          "waiters=" + mv.waiters() + " blockedOn=" + taker.blockedOn);
      check("w42fp:throwto-ready",
          taker.state == FiberState.READY, "state=" + taker.state);
      // The cell still works after the interrupt: no stranded waiter state.
      Fiber putter = mounted(s, cap);
      putter.r[1] = "after";
      check("w42fp:throwto-reuse",
          mv.put(putter) == Abi.CONTINUE && mv.isFull(), "");
      check("w42fp:throwto-drain",
          mv.take(putter) == Abi.CONTINUE && "after".equals(putter.r[0]), "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }
}
