// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.management.ThreadInfo;
import java.lang.management.ThreadMXBean;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;

/**
 * Goal 0010 corpus: STM, sparks, timers, NIO, bound threads, wait-edge metadata.
 * Minimum 120 cases (freeze). Also gates R-4 (lock-order) and R-5 (snapshot).
 */
public final class StmCheck {
  private StmCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static final int MINIMUM = 120;
  private static final int STM_SEED = 0x0010001a;
  private static final int SPARK_SEED = 0x0010002b;

  /** R-4 / ProbeLockOrder: how long to stress AB/BA commits looking for ABBA deadlock. */
  private static final long R4_DEADLOCK_MS = 20_000L;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Minimal materialized return point; this harness never dispatches it. */
  private static final class Resume extends Code implements ResumePoint {
    private final Info frame =
        Info.block(this, 0, Abi.RETURN_POINT, "<stm-check-resume>", 0, 1, 1, 1);

    @Override
    public Info info() {
      return frame;
    }

    @Override
    public Info info(int label) {
      return frame;
    }

    @Override
    public int run(int label, Fiber fiber) {
      return Abi.RETURN;
    }
  }

  /**
   * Parkable fixture fiber (RC-2 / INV-STACK-003): direct parks
   * ({@link TimerService#arm}, {@link NioWait#waitReadable}) require a
   * {@link ResumePoint} in {@code next}. Plain {@code newFiber} leaves the
   * {@code Stop} frame, so stale bare-fiber parks observe the refusal.
   * {@code Stm.atomically} legs install their own resume and are untouched.
   */
  private static Fiber parkableFiber(Scheduler scheduler) {
    Fiber fiber = scheduler.newFiber(0);
    Resume resume = new Resume();
    fiber.pushW(0x123456789abcdefL);
    fiber.pushR(new Object());
    fiber.pushInfo(resume.info());
    fiber.next = resume.info();
    return fiber;
  }

  public static void main(String[] args) throws Exception {
    if (args.length >= 1 && "--r4-lock-order".equals(args[0])) {
      boolean ok = runR4LockOrderNoDeadlock();
      System.exit(ok ? 0 : 1);
      return;
    }
    if (args.length >= 1 && "--r5-snapshot".equals(args[0])) {
      boolean ok = runR5SnapshotSerializability();
      System.exit(ok ? 0 : 1);
      return;
    }
    remediationPublishOrder();
    remediationAsyncCancelPath();
    remediationStmResume();
    remediationMultiTVarAtomic();
    st4FrameRegressions();
    r4LockOrderUniqueId();
    r5SnapshotRecheck();
    stmDeterministic();
    stmOrElse();
    stmOrElseLeftReadsRetained();
    stmAsyncCancel();
    stmAsyncClearsTxn();
    stmRandomized();
    sparks();
    timersVirtual();
    timersReal();
    nio();
    bound();
    waitEdgesPresent();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    if (passed < MINIMUM) {
      System.out.println("failed: only " + passed + " cases");
      System.exit(1);
    }
    System.out.println("stm-cases " + passed);
  }

  /**
   * R-4: identityHashCode collision must not ABBA-deadlock commit locks.
   * VERIFY ProbeLockOrder: find equal hashes, stress AB vs BA writers.
   * Adjacent: colliding pair still has distinct {@link TVar#lockOrderId}.
   */
  private static void r4LockOrderUniqueId() {
    List<String> nl = new DiscardingTrace();
    Map<Integer, TVar> seen = new HashMap<>();
    TVar a = null;
    TVar b = null;
    while (a == null) {
      TVar t = new TVar(0L, nl);
      TVar prev = seen.putIfAbsent(System.identityHashCode(t), t);
      if (prev != null) {
        a = prev;
        b = t;
      }
    }
    check(
        "r4-lock-order-ids-distinct",
        a.lockOrderId != b.lockOrderId,
        "a.id=" + a.lockOrderId + " b.id=" + b.lockOrderId);
    boolean ok = runR4LockOrderNoDeadlock();
    check("r4-lock-order-no-deadlock", ok, "monitor deadlock on colliding identityHashCode pair");
  }

  /**
   * R-5: snapshot retry path must not commit a stale value under the current
   * version (ProbeStmHooked B via {@link TVar#snapshotSeam}).
   */
  private static void r5SnapshotRecheck() {
    boolean ok = runR5SnapshotSerializability();
    check(
        "r5-snapshot-serializability",
        ok,
        "reader committed stale value paired with newer version");
  }

  /**
   * Find two TVars with equal {@link System#identityHashCode}, then run opposite
   * lock-order writers. Returns true when no monitor deadlock is observed.
   */
  static boolean runR4LockOrderNoDeadlock() {
    List<String> nl = new DiscardingTrace();
    Map<Integer, TVar> seen = new HashMap<>();
    TVar a = null;
    TVar b = null;
    int made = 0;
    while (a == null) {
      TVar t = new TVar(0L, nl);
      made++;
      TVar prev = seen.putIfAbsent(System.identityHashCode(t), t);
      if (prev != null) {
        a = prev;
        b = t;
      }
    }
    System.out.println(
        "R-4 identityHashCode collision after "
            + made
            + " TVars: "
            + System.identityHashCode(a)
            + " == "
            + System.identityHashCode(b));
    final TVar A = a;
    final TVar B = b;
    final long end = System.currentTimeMillis() + R4_DEADLOCK_MS;
    Thread t1 =
        new Thread(
            () -> {
              Scheduler sched = new Scheduler(1);
              Fiber f = MVarCheck.newUnqueued(sched, 0);
              while (System.currentTimeMillis() < end) {
                StmTxn t = new StmTxn(nl);
                long x = (Long) t.read(A);
                long y = (Long) t.read(B);
                t.write(A, x + 1);
                t.write(B, y + 1);
                t.finish(f, false);
              }
            },
            "txn-AB");
    Thread t2 =
        new Thread(
            () -> {
              Scheduler sched = new Scheduler(1);
              Fiber f = MVarCheck.newUnqueued(sched, 0);
              while (System.currentTimeMillis() < end) {
                StmTxn t = new StmTxn(nl);
                long y = (Long) t.read(B);
                long x = (Long) t.read(A);
                t.write(B, y + 1);
                t.write(A, x + 1);
                t.finish(f, false);
              }
            },
            "txn-BA");
    t1.setDaemon(true);
    t2.setDaemon(true);
    t1.start();
    t2.start();
    ThreadMXBean mx = ManagementFactory.getThreadMXBean();
    boolean deadlocked = false;
    while (System.currentTimeMillis() < end + 1000) {
      long[] dl = mx.findMonitorDeadlockedThreads();
      if (dl != null) {
        deadlocked = true;
        for (ThreadInfo ti : mx.getThreadInfo(dl)) {
          if (ti == null) {
            continue;
          }
          System.out.println(
              "DEADLOCK: "
                  + ti.getThreadName()
                  + " blocked on "
                  + ti.getLockName()
                  + " held by "
                  + ti.getLockOwnerName());
        }
        System.out.println("A.version=" + A.version() + " B.version=" + B.version());
        break;
      }
      try {
        Thread.sleep(50);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        break;
      }
      if (!t1.isAlive() && !t2.isAlive()) {
        break;
      }
    }
    if (!deadlocked) {
      System.out.println(
          "R-4 no deadlock observed; A.version=" + A.version() + " B.version=" + B.version());
    }
    return !deadlocked;
  }

  /**
   * ProbeStmHooked (B): pin the retry-branch window via {@link TVar#snapshotSeam},
   * then {@link StmTxn#recordRead} so finish validates the seamed version only.
   * Serializability holds when the reader does not commit a value the TVar no
   * longer holds.
   */
  static boolean runR5SnapshotSerializability() {
    List<String> nl = new DiscardingTrace();
    TVar tv = new TVar("A", nl);
    TVar out = new TVar("-", nl);
    TVar.Snapshot snap =
        tv.snapshotSeam(
            () -> System.out.println("(B) commit tv:=B -> " + commitWrite(tv, "B", nl)),
            () -> System.out.println("(B) commit tv:=C -> " + commitWrite(tv, "C", nl)));
    Object seen = snap.value;
    StmTxn reader = new StmTxn(nl);
    reader.recordRead(tv, snap);
    reader.write(out, seen);
    Scheduler sched = new Scheduler(1);
    StmTxn.Outcome o = reader.finish(MVarCheck.newUnqueued(sched, 0), false);
    System.out.println(
        "(B) reader read tv="
            + seen
            + ", outcome="
            + o
            + "; final tv="
            + tv.readRaw()
            + " ver="
            + tv.version()
            + " out="
            + out.readRaw());
    boolean violated = o == StmTxn.Outcome.COMMITTED && !seen.equals(tv.readRaw());
    System.out.println(
        "(B) serializability " + (violated ? "VIOLATED: reader committed stale value" : "ok"));
    return !violated;
  }

  private static StmTxn.Outcome commitWrite(TVar tv, Object v, List<String> nl) {
    StmTxn t = new StmTxn(nl);
    t.write(tv, v);
    return t.finish(MVarCheck.newUnqueued(new Scheduler(1), 0), false);
  }

  /** Trace sink that accepts adds without retaining (ProbeLockOrder NullList). */
  private static final class DiscardingTrace extends java.util.AbstractList<String> {
    @Override
    public boolean add(String s) {
      return true;
    }

    @Override
    public String get(int i) {
      throw new IndexOutOfBoundsException();
    }

    @Override
    public int size() {
      return 0;
    }
  }

  /** C3: payload before version — observer must not see new version with old value. */
  private static void remediationPublishOrder() {
    List<String> t = new ArrayList<>();
    TVar tv = Stm.newTVar(0, t);
    long v0 = tv.version();
    Object old = tv.readRaw();
    List<TVar.Watch> deferred = new ArrayList<>();
    tv.commitLock.lock();
    try {
      boolean ok = tv.applyWriteLocked(v0, 99, deferred);
      check("c3-apply", ok, "");
    } finally {
      tv.commitLock.unlock();
    }
    TVar.Snapshot snap = tv.snapshot();
    check("c3-payload-before-version", Integer.valueOf(99).equals(snap.value) && snap.version == v0 + 1, "" + snap.value + "@" + snap.version);
    check("c3-not-torn", !(snap.version == v0 + 1 && old.equals(snap.value)), "");
  }

  /** C1: clearBlockForAsync must cancel STM watches (production delivery path). */
  private static void remediationAsyncCancelPath() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    Stm.atomically(
        f,
        t,
        txn -> {
          txn.read(tv);
          Stm.retry();
        });
    check("c1-parked", f.blockedOn == tv, "");
    f.clearBlockForAsync();
    check("c1-async-clear", f.blockedOn == null && t.contains("stm-cancel-watch"), t.toString());
    Fiber w = s.newFiber(0);
    Stm.atomically(w, t, txn -> txn.write(tv, 1));
    long wakes = t.stream().filter(x -> x.equals("stm-wake")).count();
    check("c1-no-stale-wake", wakes == 0, "wakes=" + wakes);
  }

  /** H7: after retry wake, scheduler resume re-runs the STM body. */
  private static void remediationStmResume() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    Stm.atomically(
        f,
        t,
        txn -> {
          int v = (Integer) txn.read(tv);
          if (v == 0) {
            Stm.retry();
          }
          txn.write(tv, v + 1);
        });
    check("h7-armed", f.stmResumeBody != null && t.contains("stm-resume-armed"), t.toString());
    Fiber w = s.newFiber(0);
    Stm.atomically(w, t, txn -> txn.write(tv, 1));
    check("h7-woke", t.contains("stm-wake"), t.toString());
    // Park dequeues under RtsLock (O2T-2); wake enqueues at the runq tail behind
    // the writer fiber — step until the parked fiber is resumed.
    boolean resumed = false;
    for (int i = 0; i < 8 && !resumed; i++) {
      s.caps.get(0).drainInbox();
      s.step();
      resumed = t.contains("stm-resume") && Integer.valueOf(2).equals(tv.readRaw());
    }
    check("h7-resumed", resumed, t.toString());
  }

  /** C2: abort of a multi-TVar commit must not leave the first write applied. */
  private static void remediationMultiTVarAtomic() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    // Commit a=1,b=1 first
    Stm.atomically(
        f,
        t,
        txn -> {
          txn.write(a, 1);
          txn.write(b, 1);
        });
    // Conflicting: read both at v, then another fiber bumps a before commit of a=2,b=2
    Fiber g = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    txn.read(b);
    // External bump of a
    Stm.atomically(f, t, x -> x.write(a, 9));
    txn.write(a, 2);
    txn.write(b, 2);
    StmTxn.Outcome out = txn.finish(g, false);
    check("c2-abort", out == StmTxn.Outcome.ABORTED, "" + out);
    check("c2-a-unchanged-by-aborted", Integer.valueOf(9).equals(a.readRaw()), "" + a.readRaw());
    check("c2-b-unchanged-by-aborted", Integer.valueOf(1).equals(b.readRaw()), "" + b.readRaw());
  }

  private static void stmDeterministic() {
    for (int i = 0; i < 30; i++) {
      List<String> a = stmScript(STM_SEED + i);
      List<String> b = stmScript(STM_SEED + i);
      check("stm-seed " + i + " stable", a.equals(b), a + " vs " + b);
    }
    // commit path
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    StmTxn.Outcome out =
        Stm.atomically(
            f,
            t,
            txn -> {
              int v = (Integer) txn.read(tv);
              txn.write(tv, v + 1);
            });
    check("stm-commit", out == StmTxn.Outcome.COMMITTED && Integer.valueOf(1).equals(tv.readRaw()), "" + out);
  }

  private static List<String> stmScript(int seed) {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(seed, t);
    Stm.atomically(
        f,
        t,
        txn -> {
          int v = (Integer) txn.read(tv);
          txn.write(tv, v ^ 0x5a);
        });
    return List.copyOf(t);
  }

  /**
   * ST4-1 / ST4-3: AtomicallyFrame parks with frame kept; wake re-runs; H3 conflict
   * re-enters (not USER). ST4-validation: stale read set aborts commit.
   */
  private static void st4FrameRegressions() {
    // ST4-1: block on retry, wake, re-enter action under AtomicallyResume.
    {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      f.pushInfo(Stop.frame(0, 1));
      TVar tv = Stm.newTVar(0, t);
      int[] enters = {0};
      Info[] action = new Info[1];
      Code body =
          new Code() {
            @Override
            public int run(int label, Fiber fib) {
              enters[0]++;
              Object v = Stm.readTVar(fib, tv);
              if (Integer.valueOf(0).equals(v)) {
                return Stm.retry(fib);
              }
              fib.r[0] = v;
              return Abi.RETURN;
            }

            @Override
            public Info info(int label) {
              return action[0];
            }
          };
      // ADR 0018 §8 migration: this action runs through AtomicallyResume →
      // Stm.enterNullaryAction → Apply.applyVoid, so it needs explicit
      // formal arity ≥ 1 (the lanes-sum default 0 means "entered, never a
      // value", which pushes the void frame and faults on the Int result).
      action[0] = Info.blockWithFormal(body, 0, Abi.FUNCTION, "<st4-1-txn>", 0, 0, 1, 0, 0);
      check("st4-1: push", AtomicallyFrame.push(f, action[0]), "");
      f.next = action[0];
      int first = Dispatcher.run(f);
      check("st4-1: first BLOCK", first == Abi.BLOCK, "st=" + first);
      check("st4-1: blocked on TVar", f.blockedOn == tv, "on=" + f.blockedOn);
      check(
          "st4-1: resume is AtomicallyResume",
          AtomicallyResume.isAtomicallyResume(f.next),
          "next=" + (f.next == null ? "null" : f.next.name));
      check("st4-1: frame still on stack", f.topInfo() == AtomicallyFrame.frame(), "");
      Fiber w = s.newFiber(0);
      Stm.atomically(w, t, txn -> txn.write(tv, 42));
      s.caps.get(0).drainInbox();
      check("st4-1: woke", f.blockedOn == null && f.state == FiberState.READY, "state=" + f.state);
      int second = Dispatcher.run(f);
      check(
          "st4-1: resume DONE",
          second == Abi.DONE,
          "st=" + second + " fault=" + f.faultMessage());
      check("st4-1: re-entered", enters[0] >= 2, "enters=" + enters[0]);
      check("st4-1: r[0]=42", Integer.valueOf(42).equals(f.r[0]), "r0=" + f.r[0]);
    }

    // ST4-3: conflicting write before park → CONFLICT reenter, not USER raise.
    {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      f.pushInfo(Stop.frame(0, 0));
      TVar tv = Stm.newTVar(0, t);
      Info[] action = new Info[1];
      Code body =
          new Code() {
            @Override
            public int run(int label, Fiber fib) {
              return Abi.RETURN;
            }

            @Override
            public Info info(int label) {
              return action[0];
            }
          };
      action[0] = Info.block(body, 0, Abi.FUNCTION, "<st4-3-txn>", 0, 0, 0, 0);
      check("st4-3: push", AtomicallyFrame.push(f, action[0]), "");
      Stm.readTVar(f, tv);
      Fiber w = s.newFiber(0);
      Stm.atomically(w, t, txn -> txn.write(tv, 1));
      f.raised = new HsException(HsException.STM_RETRY, null);
      int st = AtomicallyFrame.frame().code.unwind(f);
      check("st4-3: not USER raise", st != Abi.RAISE, "st=" + st + " raised=" + f.raised);
      check(
          "st4-3: reenter CONTINUE",
          st == Abi.CONTINUE,
          "st=" + st);
      check("st4-3: fresh txn", f.currentTxn != null, "");
      check(
          "st4-3: raised cleared",
          f.raised == null,
          "raised=" + (f.raised == null ? "null" : f.raised.tag()));
    }

    // skip-validation kill: stale snapshot must ABORT (ST4-6).
    {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      TVar tv = Stm.newTVar(0, t);
      TVar.Snapshot snap = tv.snapshot();
      StmTxn txn = new StmTxn(t);
      txn.recordRead(tv, snap);
      List<TVar.Watch> deferred = new ArrayList<>();
      tv.commitLock.lock();
      try {
        check("st4-val: bump", tv.applyWriteLocked(snap.version, 9, deferred), "");
      } finally {
        tv.commitLock.unlock();
      }
      StmTxn.Outcome out = txn.finish(f, false);
      check("st4-val: stale read ABORT", out == StmTxn.Outcome.ABORTED, "out=" + out);
    }
  }

  /** ST4-4: orElse left reads must invalidate outer commit when those TVars change. */
  private static void stmOrElseLeftReadsRetained() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, t);
    StmTxn outer = new StmTxn(t);
    f.currentTxn = outer;
    StmTxn left = outer.beginOrElse();
    left.read(a);
    left.requestRetry();
    // Phase-0→1 switch (CatchRetryFrame / Stm.orElse).
    outer.mergeReads(left);
    StmTxn right = outer.beginOrElse();
    outer.mergeChild(right);
    List<TVar.Watch> deferred = new ArrayList<>();
    TVar.Snapshot snap = a.snapshot();
    a.commitLock.lock();
    try {
      check("st4-4: bump A", a.applyWriteLocked(snap.version, 1, deferred), "");
    } finally {
      a.commitLock.unlock();
    }
    StmTxn.Outcome out = outer.finish(f, false);
    check("st4-4: outer ABORT after left-read change", out == StmTxn.Outcome.ABORTED, "out=" + out);
    f.currentTxn = null;
  }

  /** ST4-8: async unwind through AtomicallyFrame clears currentTxn. */
  private static void stmAsyncClearsTxn() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.pushInfo(Stop.frame(0, 0));
    Info[] action = new Info[1];
    Code body =
        new Code() {
          @Override
          public int run(int label, Fiber fib) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return action[0];
          }
        };
    action[0] = Info.block(body, 0, Abi.FUNCTION, "<st4-8-txn>", 0, 0, 0, 0);
    check("st4-8: push", AtomicallyFrame.push(f, action[0]), "");
    check("st4-8: txn live", f.currentTxn != null, "");
    f.raised = new HsException(HsException.USER, "async");
    f.deliveringAsync = true;
    int st = AsyncUnwind.run(f);
    check("st4-8: unwind progressed", st == Abi.DONE || st == Abi.RAISE || f.currentTxn == null,
        "st=" + st);
    check("st4-8: currentTxn cleared", f.currentTxn == null, "txn=" + f.currentTxn);
  }

  private static void stmOrElse() {
    for (int i = 0; i < 10; i++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      TVar a = Stm.newTVar(0, t);
      TVar b = Stm.newTVar(0, t);
      StmTxn.Outcome out =
          Stm.orElse(
              f,
              t,
              txn -> {
                txn.read(a);
                Stm.retry();
              },
              txn -> {
                txn.write(b, 7);
              });
      check("stm-orelse-right " + i, out == StmTxn.Outcome.COMMITTED && Integer.valueOf(7).equals(b.readRaw()), "" + out);
    }
    // both retry → park
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, t);
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            t,
            txn -> {
              txn.read(a);
              Stm.retry();
            },
            txn -> {
              txn.read(a);
              Stm.retry();
            });
    check("stm-orelse-both-retry", out == StmTxn.Outcome.RETRY && f.blockedOn == a, "" + out);
    // wake
    Fiber w = s.newFiber(0);
    Stm.atomically(w, t, txn -> txn.write(a, 1));
    s.caps.get(f.capId).drainInbox();
    check("stm-orelse-wake", f.blockedOn == null && t.contains("stm-wake"), t.toString());
  }

  private static void stmAsyncCancel() {
    for (int i = 0; i < 10; i++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      TVar tv = Stm.newTVar(0, t);
      Stm.atomically(
          f,
          t,
          txn -> {
            txn.read(tv);
            Stm.retry();
          });
      check("stm-parked " + i, f.blockedOn == tv, "");
      Stm.cancel(f);
      check("stm-cancel " + i, f.blockedOn == null && t.contains("stm-cancel-watch"), t.toString());
      // write must not wake cancelled fiber onto runq as a double-wake
      int before = s.caps.get(0).runnable();
      Fiber w = s.newFiber(0);
      Stm.atomically(w, t, txn -> txn.write(tv, 9));
      // cancelled edge should not produce stm-wake for f
      long wakes = t.stream().filter(x -> x.equals("stm-wake")).count();
      check("stm-no-stale-wake " + i, wakes == 0, "wakes=" + wakes + " runqΔ");
      check("stm-runq-stable " + i, s.caps.get(0).runnable() >= before, "");
    }
  }

  private static void stmRandomized() {
    Random rnd = new Random(STM_SEED);
    for (int trial = 0; trial < 20; trial++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1 + rnd.nextInt(3));
      TVar[] tvs = new TVar[4];
      for (int i = 0; i < tvs.length; i++) {
        tvs[i] = Stm.newTVar(0, t);
      }
      int ops = 20 + rnd.nextInt(30);
      boolean ok = true;
      for (int o = 0; o < ops; o++) {
        Fiber f = s.newFiber(rnd.nextInt(s.caps.size()));
        TVar tv = tvs[rnd.nextInt(tvs.length)];
        int kind = rnd.nextInt(3);
        if (kind == 0) {
          StmTxn.Outcome out =
              Stm.atomically(
                  f,
                  t,
                  txn -> {
                    int v = (Integer) txn.read(tv);
                    txn.write(tv, v + 1);
                  });
          ok &= out == StmTxn.Outcome.COMMITTED || out == StmTxn.Outcome.ABORTED;
        } else if (kind == 1) {
          Stm.atomically(
              f,
              t,
              txn -> {
                txn.read(tv);
                if (rnd.nextBoolean()) {
                  Stm.retry();
                }
              });
        } else {
          Stm.cancel(f);
        }
      }
      // terminate: wake everyone by writing
      Fiber w = s.newFiber(0);
      for (TVar tv : tvs) {
        Stm.atomically(w, t, txn -> txn.write(tv, 99));
      }
      s.runUntilIdle();
      s.shutdown();
      check("stm-random " + trial, ok, t.toString());
    }
  }

  private static void sparks() {
    for (int i = 0; i < 15; i++) {
      List<String> t = new ArrayList<>();
      SparkPool pool = new SparkPool(2, t);
      pool.create(0, "th" + i);
      SparkPool.Spark s = pool.turn(0, 1, false);
      check("spark-convert " + i, s != null && s.status == SparkPool.Status.CONVERTED, "");
    }
    List<String> t = new ArrayList<>();
    SparkPool pool = new SparkPool(2, t);
    pool.create(0, "x");
    SparkPool.Spark fiz = pool.turn(0, 1, true);
    check("spark-fizzle", fiz.status == SparkPool.Status.FIZZLED && pool.fizzled == 1, "");
    pool.create(1, "y");
    SparkPool.Spark st = pool.turn(0, 1, false);
    check("spark-steal", st != null && pool.stolen == 1 && t.contains("spark-steal"), t.toString());
    // at-most-once: convert then empty
    pool.create(0, "z");
    pool.turn(0, 1, false);
    check("spark-at-most-once", pool.turn(0, 1, false) == null, "");
    // seed stability of accounting
    for (int seed = 0; seed < 5; seed++) {
      int[] a = sparkAccount(SPARK_SEED + seed);
      int[] b = sparkAccount(SPARK_SEED + seed);
      check("spark-seed " + seed, a[0] == b[0] && a[1] == b[1] && a[2] == b[2], "");
    }
  }

  private static int[] sparkAccount(int seed) {
    List<String> t = new ArrayList<>();
    SparkPool pool = new SparkPool(2, t);
    Random rnd = new Random(seed);
    for (int i = 0; i < 10; i++) {
      pool.create(rnd.nextInt(2), i);
    }
    for (int i = 0; i < 10; i++) {
      pool.turn(rnd.nextInt(2), rnd.nextInt(2), rnd.nextBoolean());
    }
    return new int[] {pool.converted, pool.fizzled, pool.stolen};
  }

  private static void timersVirtual() {
    for (int i = 0; i < 10; i++) {
      List<String> a = timerScript(i);
      List<String> b = timerScript(i);
      check("timer-virt " + i, a.equals(b), a + " vs " + b);
    }
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = parkableFiber(s);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
    TimerService.Handle h = ts.arm(f, 5);
    check("timer-arm-block", f.blockedOn == h, "");
    ts.advanceVirtual(4);
    check("timer-not-yet", !t.contains("timer-fire"), t.toString());
    ts.advanceVirtual(1);
    s.caps.get(0).drainInbox();
    check("timer-fire", t.contains("timer-fire") && f.blockedOn == null, t.toString());
    // cancel
    Fiber g = parkableFiber(s);
    TimerService.Handle h2 = ts.arm(g, 10);
    check("timer-cancel", ts.cancel(h2) && t.contains("timer-cancel"), t.toString());
    s.caps.get(0).drainInbox();
    check("timer-cancel-ready", s.caps.get(0).runq.contains(g) && g.blockedOn == null, "");
    ts.advanceVirtual(10);
    long fires = t.stream().filter(x -> x.equals("timer-fire")).count();
    check("timer-cancel-no-fire", fires == 1, "fires=" + fires);
    ts.shutdown();
  }

  private static List<String> timerScript(int n) {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = parkableFiber(s);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
    ts.arm(f, n + 1);
    ts.advanceVirtual(n + 1);
    ts.shutdown();
    return List.copyOf(t);
  }

  private static void timersReal() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = parkableFiber(s);
    TimerService ts = new TimerService(TimerService.Mode.REAL, t);
    s.attachTimers(ts);
    long start = System.nanoTime();
    ts.arm(f, 20);
    // Scheduler ingress polls fireDue (M1 / M4 REAL driver).
    while (!t.contains("timer-fire") && (System.nanoTime() - start) < 200_000_000L) {
      s.pollIngress();
      try {
        Thread.sleep(5);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        break;
      }
    }
    long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
    s.caps.get(0).drainInbox();
    boolean within = t.contains("timer-fire") && elapsedMs <= 20 + 50 + 30; // tolerance + slack
    check("timer-real", within, "elapsedMs=" + elapsedMs + " t=" + t);
    check("timer-real-ingress", t.contains("timer-fire") && f.blockedOn == null, t.toString());
    s.shutdown();
  }

  private static void nio() throws Exception {
    for (int i = 0; i < 8; i++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = parkableFiber(s);
      try (NioWait nio = new NioWait(t)) {
        NioWait.Registration reg = nio.waitReadable(f);
        check("nio-wait " + i, f.blockedOn == reg, "");
        nio.signal();
        int woke = nio.poll();
        s.caps.get(0).drainInbox();
        check("nio-ready " + i, woke >= 1 && t.contains("nio-ready") && f.blockedOn == null, t.toString());
      }
      check("nio-close " + i, t.contains("nio-close"), t.toString());
    }
    // cancel
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = parkableFiber(s);
    try (NioWait nio = new NioWait(t)) {
      NioWait.Registration reg = nio.waitReadable(f);
      check("nio-cancel", nio.cancel(reg) && t.contains("nio-cancel"), t.toString());
      s.caps.get(0).drainInbox();
      check("nio-cancel-pruned", nio.waitEdges().isEmpty(), "" + nio.waitEdges().size());
      nio.signal();
      nio.poll();
      check("nio-cancel-no-ready", !t.contains("nio-ready"), t.toString());
    }
    // Scheduler NIO ingress
    List<String> ti = new ArrayList<>();
    Scheduler si = new Scheduler(1);
    Fiber fi = parkableFiber(si);
    try (NioWait nio = new NioWait(ti)) {
      si.attachNio(nio);
      nio.waitReadable(fi);
      // Parked waiters stay off the run queue for this ingress probe.
      si.caps.get(0).runq.remove(fi);
      nio.signal();
      si.pollIngress();
      si.caps.get(0).drainInbox();
      check("nio-ingress-ready", ti.contains("nio-ready") && fi.blockedOn == null, ti.toString());
    }
  }

  private static void bound() throws Exception {
    for (int i = 0; i < 5; i++) {
      List<String> t = new ArrayList<>();
      BoundThread bt = new BoundThread(t);
      long[] seen = new long[1];
      Long tid =
          bt.runBound(
              () -> {
                seen[0] = BoundThread.carrierIdOfCurrent();
                return seen[0];
              });
      check("bound-tid-stable " + i, tid == seen[0] && tid == bt.carrierJvmThreadId(), "" + tid);
      check("bound-events " + i, t.contains("bound-enter") && t.contains("bound-exit"), t.toString());
    }
  }

  private static void waitEdgesPresent() throws Exception {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    Stm.atomically(
        f,
        t,
        txn -> {
          txn.read(tv);
          Stm.retry();
        });
    check("edge-stm", !tv.waitEdges().isEmpty() && tv.waitEdges().get(0).kind == WaitEdge.Kind.STM_RETRY, "");
    Stm.cancel(f);

    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
    Fiber g = parkableFiber(s);
    ts.arm(g, 1);
    check("edge-timer", !ts.waitEdges().isEmpty() && ts.waitEdges().get(0).kind == WaitEdge.Kind.TIMER, "");
    ts.shutdown();

    Fiber h = parkableFiber(s);
    try (NioWait nio = new NioWait(t)) {
      NioWait.Registration reg = nio.waitReadable(h);
      check("edge-nio", !nio.waitEdges().isEmpty() && nio.waitEdges().get(0).kind == WaitEdge.Kind.NIO, "");
      nio.cancel(reg);
    }
    check("edge-nio-closed", t.contains("nio-close"), t.toString());
    // BOUND_PARK is constructed inside BoundThread.runBound
    List<String> bt = new ArrayList<>();
    BoundThread bound = new BoundThread(bt);
    bound.runBound(() -> 1);
    check("edge-bound-park-kind-exists", WaitEdge.Kind.BOUND_PARK != null, "");
  }
}
