// SPDX-License-Identifier: Apache-2.0
// Read-only adversarial probe for agent/grok/0010-repair3 @ 27fe23bf.
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;

public final class Probe {
  public static void main(String[] args) throws Exception {
    String which = args.length > 0 ? args[0] : "all";
    if (eq(which, "mvar-stress")) mvarStress();
    if (eq(which, "mvar-twoput")) mvarTwoPutters();
    if (eq(which, "timer-mvar")) timerAroundTakeMVar();
    if (eq(which, "timer-mvar-rev")) timerBeforeTakeMVar();
    if (eq(which, "stm-2tvar")) stmRetryTwoTVars();
    if (eq(which, "stm-3tvar")) stmRetryThreeTVars();
    if (eq(which, "stm-orelse2")) orElseTwoTVars();
    if (eq(which, "timeout-stm")) timeoutAroundAtomicallyRetry();
    if (eq(which, "orelse-unbounded")) orElseUnbounded();
    if (eq(which, "throwto-sender-async")) throwToSenderGetsAsync();
    if (eq(which, "bh-two-threads")) blackHoleTwoThreads();
    if (eq(which, "bh-self")) blackHoleSelfEntry();
    if (eq(which, "bh-revert-ready")) revertBlackholeReady();
  }

  private static boolean eq(String w, String c) {
    return w.equals("all") || w.equals(c);
  }

  private static void say(String s) {
    System.out.println(s);
  }

  // ------------------------------------------------------------------ MVar

  /** N putters / N takers on one MVar, real platform threads. */
  private static void mvarStress() throws Exception {
    final int rounds = 200;
    final int n = 4;
    int lost = 0, dup = 0, nulls = 0, roundsWithProblem = 0;
    for (int r = 0; r < rounds; r++) {
      List<String> trace = Collections.synchronizedList(new ArrayList<>());
      MVar m = new MVar(trace);
      CountDownLatch go = new CountDownLatch(1);
      List<Object> got = Collections.synchronizedList(new ArrayList<>());
      AtomicInteger putsDone = new AtomicInteger();
      List<Thread> ts = new ArrayList<>();
      for (int i = 0; i < n; i++) {
        final String v = "v" + r + "-" + i;
        ts.add(new Thread(() -> {
          await(go);
          Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
          f.r[1] = v;
          for (int spin = 0; spin < 2_000_000; spin++) {
            int st = m.tryPut(f);
            if (st == Abi.CONTINUE && f.w[0] == 1) {
              putsDone.incrementAndGet();
              return;
            }
            Thread.onSpinWait();
          }
        }, "put" + i));
      }
      for (int i = 0; i < n; i++) {
        ts.add(new Thread(() -> {
          await(go);
          Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
          for (int spin = 0; spin < 2_000_000; spin++) {
            int st = m.tryTake(f);
            if (st == Abi.CONTINUE && f.w[0] == 1) {
              got.add(f.r[0]);
              return;
            }
            Thread.onSpinWait();
          }
        }, "take" + i));
      }
      for (Thread t : ts) t.start();
      go.countDown();
      for (Thread t : ts) t.join(10_000);
      Set<Object> seen = new HashSet<>();
      int rl = 0, rd = 0, rn = 0;
      for (Object o : got) {
        if (o == null) rn++;
        else if (!seen.add(o)) rd++;
      }
      rl = putsDone.get() - got.size() + rd; // values put but never received
      if (rn > 0 || rd > 0) roundsWithProblem++;
      nulls += rn;
      dup += rd;
      if (rl > 0) lost += rl;
    }
    say("PROBE mvar-stress rounds=" + rounds + " n=" + n
        + " nullTakes=" + nulls + " duplicatedValues=" + dup + " lostValues=" + lost
        + " roundsWithProblem=" + roundsWithProblem);
  }

  /** Two concurrent putters onto an EMPTY MVar: does the loser clobber `value`? */
  private static void mvarTwoPutters() throws Exception {
    final int rounds = 100_000;
    int clobbered = 0, takenNull = 0;
    for (int r = 0; r < rounds; r++) {
      List<String> trace = Collections.synchronizedList(new ArrayList<>());
      MVar m = new MVar(trace);
      CountDownLatch go = new CountDownLatch(1);
      AtomicInteger okA = new AtomicInteger(-1);
      AtomicInteger okB = new AtomicInteger(-1);
      Thread a = new Thread(() -> {
        await(go);
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        f.r[1] = "A";
        m.tryPut(f);
        okA.set((int) f.w[0]);
      });
      Thread b = new Thread(() -> {
        await(go);
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        f.r[1] = "B";
        m.tryPut(f);
        okB.set((int) f.w[0]);
      });
      a.start();
      b.start();
      go.countDown();
      a.join();
      b.join();
      Fiber t = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      m.tryTake(t);
      Object v = t.r[0];
      if (t.w[0] == 1) {
        if (v == null) takenNull++;
        else {
          // the winner (w[0]==1) must be the one whose value is in the cell
          boolean aWon = okA.get() == 1;
          boolean bWon = okB.get() == 1;
          if (aWon && !bWon && !"A".equals(v)) clobbered++;
          if (bWon && !aWon && !"B".equals(v)) clobbered++;
        }
      }
    }
    say("PROBE mvar-twoput rounds=" + rounds
        + " valueClobberedByLosingPutter=" + clobbered
        + " takeReturnedNull=" + takenNull);
  }

  // --------------------------------------------------------- timer + MVar

  /** M10 composite: takeMVar first, then arm a timeout. Timer fires. */
  private static void timerAroundTakeMVar() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
    s.attachTimers(ts);
    Fiber f = s.newFiber(0);
    MVar m = new MVar(t);
    int st = m.take(f);                 // blockedOn = m, in takeQ
    TimerService.Handle h = ts.arm(f, 5); // blockedOn stays m (R2-2 rule)
    ts.advanceVirtual(10);              // timer fires
    boolean stillQueued = m.waiters() == 1;
    Object blocked = f.blockedOn;
    boolean onRunq = s.caps.get(0).runq.contains(f);
    // now somebody fills the MVar
    Fiber p = s.newFiber(0);
    p.r[1] = "LOST?";
    m.put(p);
    say("PROBE timer-mvar st=" + st
        + " afterTimer blockedOn=" + (blocked == null ? "null" : blocked.getClass().getSimpleName())
        + " stillInTakeQ=" + stillQueued + " readied=" + onRunq
        + " | afterPut fiberR0=" + f.r[0] + " mvarFull=" + m.isFull()
        + " waiters=" + m.waiters()
        + " trace=" + t);
  }

  /** Reverse order: arm timer first, then takeMVar; MVar wins, timer still armed. */
  private static void timerBeforeTakeMVar() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
    s.attachTimers(ts);
    Fiber f = s.newFiber(0);
    MVar m = new MVar(t);
    TimerService.Handle h = ts.arm(f, 5);   // blockedOn = handle
    int st = m.take(f);                     // blockedOn overwritten with m
    Fiber p = s.newFiber(0);
    p.r[1] = "V";
    m.put(p);                               // hand-off: blockedOn=null, ready(f)
    Object afterPut = f.blockedOn;
    // f now blocks on a *second* MVar
    MVar m2 = new MVar(t);
    m2.take(f);                             // blockedOn = m2
    ts.advanceVirtual(10);                  // stale timer fires
    say("PROBE timer-mvar-rev afterPut r0=" + f.r[0] + " blockedOn=" + afterPut
        + " | afterStaleTimer blockedOn="
        + (f.blockedOn == null ? "null" : f.blockedOn.getClass().getSimpleName())
        + " m2waiters=" + m2.waiters()
        + " onRunq=" + s.caps.get(0).runq.contains(f)
        + " edge=" + h.edge.state()
        + " trace=" + t);
  }

  // ------------------------------------------------------------------ STM

  private static void stmRetryTwoTVars() {
    for (int wake = 0; wake < 2; wake++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      TVar a = Stm.newTVar(0, t);
      TVar b = Stm.newTVar(0, t);
      StmTxn.Outcome out = Stm.atomically(f, t, txn -> { txn.read(a); txn.read(b); Stm.retry(); });
      int wa = a.watchCountForTest(f);
      int wb = b.watchCountForTest(f);
      Fiber w = s.newFiber(0);
      TVar target = wake == 0 ? a : b;
      Stm.atomically(w, t, txn -> txn.write(target, 1));
      boolean woke = t.contains("stm-wake");
      say("PROBE stm-2tvar wakeThrough=" + (wake == 0 ? "a" : "b")
          + " out=" + out + " watchA=" + wa + " watchB=" + wb
          + " woke=" + woke + " blockedOn=" + (f.blockedOn == null ? "null" : "set"));
    }
  }

  private static void stmRetryThreeTVars() {
    for (int wake = 0; wake < 3; wake++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      TVar[] v = {Stm.newTVar(0, t), Stm.newTVar(0, t), Stm.newTVar(0, t)};
      Stm.atomically(f, t, txn -> { txn.read(v[0]); txn.read(v[1]); txn.read(v[2]); Stm.retry(); });
      int[] w = {v[0].watchCountForTest(f), v[1].watchCountForTest(f), v[2].watchCountForTest(f)};
      Fiber wr = s.newFiber(0);
      final TVar target = v[wake];
      Stm.atomically(wr, t, txn -> txn.write(target, 1));
      say("PROBE stm-3tvar wakeThrough=" + wake
          + " watches=" + w[0] + "," + w[1] + "," + w[2]
          + " woke=" + t.contains("stm-wake")
          + " blockedOn=" + (f.blockedOn == null ? "null" : "set"));
    }
  }

  private static void orElseTwoTVars() {
    for (int wake = 0; wake < 2; wake++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      TVar a = Stm.newTVar(0, t);
      TVar b = Stm.newTVar(0, t);
      StmTxn.Outcome out = Stm.orElse(f, t,
          txn -> { txn.read(a); Stm.retry(); },
          txn -> { txn.read(b); Stm.retry(); });
      int wa = a.watchCountForTest(f);
      int wb = b.watchCountForTest(f);
      Fiber w = s.newFiber(0);
      TVar target = wake == 0 ? a : b;
      Stm.atomically(w, t, txn -> txn.write(target, 1));
      say("PROBE stm-orelse2 wakeThrough=" + (wake == 0 ? "a" : "b")
          + " out=" + out + " watchA=" + wa + " watchB=" + wb
          + " woke=" + t.contains("stm-wake")
          + " blockedOn=" + (f.blockedOn == null ? "null" : "set"));
    }
  }

  /** timeout (timer) around atomically-retry, both registration orders. */
  private static void timeoutAroundAtomicallyRetry() {
    for (boolean timerFirst : new boolean[] {true, false}) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      TVar tv = Stm.newTVar(0, t);
      TimerService.Handle h;
      if (timerFirst) {
        h = ts.arm(f, 5);
        Stm.atomically(f, t, txn -> { txn.read(tv); Stm.retry(); });
      } else {
        Stm.atomically(f, t, txn -> { txn.read(tv); Stm.retry(); });
        h = ts.arm(f, 5);
      }
      int watchesBefore = tv.watchCountForTest(f);
      ts.advanceVirtual(10); // timeout fires: the STM retry should be abandoned
      int watchesAfter = tv.watchCountForTest(f);
      boolean readied = s.caps.get(0).runq.contains(f);
      boolean resumeArmed = f.stmResumeBody != null;
      say("PROBE timeout-stm timerFirst=" + timerFirst
          + " watchesBefore=" + watchesBefore + " watchesAfterTimeout=" + watchesAfter
          + " blockedOn=" + (f.blockedOn == null ? "null" : f.blockedOn.getClass().getSimpleName())
          + " readied=" + readied + " stmResumeStillArmed=" + resumeArmed
          + " tokens=" + (f.stmWatchTokens == null ? 0 : f.stmWatchTokens.size()));
      // Now a writer commits: does the abandoned watch still fire?
      Fiber w = s.newFiber(0);
      Stm.atomically(w, t, txn -> txn.write(tv, 1));
      say("   ... afterWrite stmWake=" + t.contains("stm-wake")
          + " blockedOn=" + (f.blockedOn == null ? "null" : "set"));
    }
  }

  /** R2-3: is the per-call `reruns` counter actually a bound? */
  private static void orElseUnbounded() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    Fiber w = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    final int[] seen = {0};
    Throwable threw = null;
    StmTxn.Outcome out = null;
    try {
      out = Stm.orElse(f, t,
          txn -> { txn.read(tv); Stm.retry(); },
          txn -> {
            txn.read(tv);
            // ALWAYS invalidate at park time -> unbounded conflict rerun
            seen[0]++;
            Stm.atomically(w, t, x -> x.write(tv, seen[0]));
            Stm.retry();
          });
    } catch (Throwable e) {
      threw = e;
    }
    say("PROBE orelse-unbounded attempts=" + seen[0] + " out=" + out
        + " threw=" + (threw == null ? "null" : threw.getClass().getName()));
  }

  /** Sender blocked in throwTo receives its own async exception. */
  private static void throwToSenderGetsAsync() {
    Scheduler s = new Scheduler(1);
    Fiber target = s.newFiber(0);
    target.mask = Abi.MASKED_UNINTERRUPTIBLE;
    Fiber sender = s.newFiber(0);
    String ack = s.throwTo(sender, target, new HsException(HsException.USER, "hold"));
    // Someone throws to the sender while it is parked in throwTo.
    Fiber killer = s.newFiber(0);
    s.throwTo(killer, sender, new HsException(HsException.USER, "kill-sender"));
    // sender unwinds and dies
    sender.completed = true;
    s.ackThrowers(sender, "dead");
    // Now target unmasks and the original exception is delivered.
    target.mask = Abi.UNMASKED;
    int st = s.async.tryDeliver(target, "probe");
    boolean senderOnRunq = s.caps.get(0).runq.contains(sender);
    say("PROBE throwto-sender-async ack=" + ack + " deliverSt=" + st
        + " senderCompleted=" + sender.completed
        + " senderReadiedAfterDeath=" + senderOnRunq
        + " senderBlockedOn=" + (sender.blockedOn == null ? "null" : "set")
        + " trace=" + s.trace);
  }

  // --------------------------------------------------------------- Thunk

  private static Info thunkInfo(String name, Object v, AtomicInteger evals) {
    Code c = new Code() {
      @Override
      public int run(int label, Fiber f) {
        if (evals != null) evals.incrementAndGet();
        f.r[0] = v;
        return Abi.RETURN;
      }

      @Override
      public Info info(int label) {
        return null;
      }
    };
    return Info.block(c, 0, Abi.THUNK, name, 0, 0, 0, 0);
  }

  /** Two real threads entering one thunk: exactly one evaluation, other parks. */
  private static void blackHoleTwoThreads() throws Exception {
    int evalNot1 = 0, lostWake = 0;
    final int rounds = 5000;
    for (int r = 0; r < rounds; r++) {
      AtomicInteger evals = new AtomicInteger();
      final Object val = "V" + r;
      Info info = thunkInfo("<probe>", val, evals);
      Thunk th = new Thunk(info);
      Scheduler s = new Scheduler(1);
      Fiber f1 = s.newFiber(0);
      Fiber f2 = s.newFiber(0);
      CountDownLatch go = new CountDownLatch(1);
      int[] st = new int[2];
      Thread t1 = new Thread(() -> { await(go); st[0] = th.enter(f1); });
      Thread t2 = new Thread(() -> { await(go); st[1] = th.enter(f2); });
      t1.start(); t2.start(); go.countDown(); t1.join(5000); t2.join(5000);
      // finish the evaluation by publishing, as the update frame would
      if (th.stateAcquire() == Thunk.BLACKHOLE) {
        th.publish(val);
      }
      boolean parked = st[0] == Abi.BLOCK || st[1] == Abi.BLOCK;
      if (parked) {
        Fiber w = st[0] == Abi.BLOCK ? f1 : f2;
        if (w.blockedOn != null) lostWake++;
      }
    }
    say("PROBE bh-two-threads rounds=" + rounds
        + " waiterStillBlockedAfterPublish=" + lostWake);
  }

  /** RC-3: self-entry of a black hole owned by the entering fiber. */
  private static void blackHoleSelfEntry() {
    Info info = thunkInfo("<self>", "V", null);
    Thunk th = new Thunk(info);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int first = th.enter(f);     // claims, owner = f
    int second = th.enter(f);    // self-entry
    say("PROBE bh-self first=" + first + " second=" + second
        + " raised=" + (f.raised == null ? "null" : f.raised.tag())
        + " (RAISE=" + Abi.RAISE + ")");
    // A *different* fiber must park, not raise.
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int other = th.enter(g);
    say("   ... otherFiber=" + other + " (BLOCK=" + Abi.BLOCK + ") raised="
        + (g.raised == null ? "null" : g.raised.tag()));
  }

  /** RC-1 on revert: are waiters readied through the scheduler on revertBlackhole? */
  private static void revertBlackholeReady() {
    List<String> t = new ArrayList<>();
    Info info = thunkInfo("<rev>", "V", null);
    Thunk th = new Thunk(info);
    Scheduler s = new Scheduler(1);
    Fiber owner = s.newFiber(0);
    Fiber waiter = s.newFiber(0);
    th.enter(owner);
    int st = th.enter(waiter);
    s.caps.get(0).runq.remove(waiter);
    th.revertBlackhole(owner);
    say("PROBE bh-revert-ready waiterSt=" + st + " (BLOCK=" + Abi.BLOCK + ")"
        + " blockedOn=" + (waiter.blockedOn == null ? "null" : "set")
        + " readied=" + s.caps.get(0).runq.contains(waiter)
        + " state=" + th.stateAcquire());
    // and on async unwind of the owner (RC-6): ApStack publish path
    Scheduler s2 = new Scheduler(1);
    Thunk th2 = new Thunk(info);
    Fiber o2 = s2.newFiber(0);
    Fiber w2 = s2.newFiber(0);
    th2.enter(o2);
    th2.enter(w2);
    s2.caps.get(0).runq.remove(w2);
    th2.publishApStack(new ApStack(new ArrayList<>()));
    say("   ... apstackPublish waiterBlockedOn="
        + (w2.blockedOn == null ? "null" : "set")
        + " readied=" + s2.caps.get(0).runq.contains(w2));
  }

  private static void await(CountDownLatch l) {
    try {
      l.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }
}
