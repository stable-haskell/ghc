// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * W1.2-r3 ownership probes: Decisions 1–5 + A/B/C. O2R-1..O2R-10 failing-first
 * vs tip {@code c9bb75b3}; mutations M1..M8 plus unlock / foreign-ready /
 * stale-token. Not counted by {@link SelfCheck} / e2e EXPECTED_CHECKS.
 */
public final class OwnershipCheck {
  private OwnershipCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Race sample for Decision-1 lost-wakeup (reviewer N=20000). */
  private static final int LOST_WAKEUP_RACES = 20000;

  /**
   * FN bound (stated): against a strand rate ≥ 65/20000 (reviewer's
   * delete-recheck mutant), P(0 hits in N) ≤ (1 − 65/20000)^20000 ≈ e^{−65}
   * &lt; 10^{−28}. Tip must report 0 strands at this N.
   */
  private static final String LOST_WAKEUP_FN_BOUND =
      "N=20000; FN≤(1-65/20000)^20000≈e^-65<1e-28 vs mutant rate 65/20000";

  /**
   * R-3 / ProbeAsyncRace budget (re-cut onto W1.6 Slice B ThrowToBlocker design):
   * two foreign carriers × {@code per} throwTo × {@code rounds}. Foreign callers
   * must not mutate shared {@link AsyncHarness} / {@code target.pending}.
   */
  private static final int R3_THROWTO_PER = 2000;

  private static final int R3_THROWTO_ROUNDS = 200;

  public static int run() {
    FAILURES.clear();
    wakeSitesPostToOwner();
    parkTwiceViaStepDrain();
    applyWakeNoOpWhenNotBlocked();
    o2r1NoWakeCreditPoison();
    decision1LostWakeupClosed();
    o2r2TokenInMessageUnlink();
    o2r3TraceTwoThread();
    o2r4ReadyOwnerOnly();
    try {
      o2r5CloseShutdownPosts();
    } catch (Exception e) {
      check("O2R-5: exception", false, e.toString());
    }
    o2r6ForwardFifo();
    r7CarrierLoopFaultSettlesFiber();
    o2r8ClearWatchesLeavesBlockedOn();
    o2r11ParkResumeDispatcher();
    o2t3ParkRequiresResumeInfo();
    o2t3ParkResumeReentersBody();
    waitEpochDeleted();
    shutdownSettlesParked();
    ownerOnlyDrainInStep();
    mutationDrainAtSafePointPinned();
    mutationStaleTokenPinned();
    mutationStepOwnerDrainPinned();
    mutationUnlockCheckLinkBlockedPinned();
    mutationForeignReadyPinned();
    o2t2CarrierReadyOwnerCheck();
    o2t2ProducersDequeueUnderLock();
    o2tD1BindCarrierCas();
    o2tD2LoopBindingAndUnboundReady();
    o2t1ThrowToUnboundPostsAndReachesDone();
    ou2DeferredLostThrowToNoThrow();
    r3ForeignThrowToAsyncHarnessRace();
    realThreadTwoCapValueConservation();
    ownerStepPhasesPresent();
    ot2PoolLoopUnbindsInFinally();
    MVarCheck.OwnershipCheckHarness sink = (name, ok, detail) -> check(name, ok, detail);
    MVarCheck.putHandOffReadersThenTaker(sink);
    MVarCheck.takeRefillLeavesFull(sink);
    MVarCheck.readerWakeOrderLifo(sink);
    MVarCheck.takerFifoOrder(sink);
    MVarCheck.tryReadAndIsEmpty(sink);
    MVarCheck.cancelTakesRtsLock(sink);
    MVarCheck.nxnTwoCapValueConservation(sink);
    MVarCheck.o2t4NoNullContinue(sink);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (args.length >= 1 && "--o2t4-dual".equals(args[0])) {
      // RF-1 dual evidence: bare + registered null-CONTINUE counts (same claim).
      int bare = MVarCheck.o2t4NullTakes(MVarCheck.O2T4_SAMPLE, false);
      int reg = MVarCheck.o2t4NullTakes(MVarCheck.O2T4_SAMPLE, true);
      System.out.println("o2t4-dual-bare nulls=" + bare + "/" + MVarCheck.O2T4_SAMPLE);
      System.out.println("o2t4-dual-registered nulls=" + reg + "/" + MVarCheck.O2T4_SAMPLE);
      if (bare != 0 || reg != 0) {
        System.exit(1);
      }
      System.out.println("o2t4-dual-ok");
      return;
    }
    if (args.length >= 2 && "--ot2-stress".equals(args[0])) {
      int n = Integer.parseInt(args[1]);
      int fails = 0;
      for (int i = 0; i < n; i++) {
        FAILURES.clear();
        realThreadTwoCapValueConservation();
        ot2PoolLoopUnbindsInFinally();
        if (!FAILURES.isEmpty()) {
          fails++;
          System.out.println("ot2-stress FAIL iter=" + (i + 1) + " " + FAILURES);
        } else if ((i + 1) % 10 == 0) {
          System.out.println("ot2-stress progress " + (i + 1) + "/" + n);
        }
      }
      if (fails != 0) {
        System.out.println("ot2-stress-failed " + fails + "/" + n);
        System.exit(1);
      }
      System.out.println("ot2-stress-ok " + n + "/" + n);
      return;
    }
    if (args.length >= 1 && "--r3-async-race".equals(args[0])) {
      int per = args.length >= 2 ? Integer.parseInt(args[1]) : R3_THROWTO_PER;
      int rounds = args.length >= 3 ? Integer.parseInt(args[2]) : R3_THROWTO_ROUNDS;
      R3RaceStats stats = runR3ForeignThrowToRace(per, rounds);
      System.out.println(stats.summaryLine());
      if (stats.firstBad != null) {
        System.out.println("  first bad " + stats.firstBad);
      }
      System.exit(stats.badRounds == 0 ? 0 : 1);
      return;
    }
    if (args.length >= 1 && "--r7-carrier-fault".equals(args[0])) {
      boolean ok = runR7CarrierLoopFaultOnce();
      System.out.println(ok ? "R-7-carrier-fault ok" : "R-7-carrier-fault FAIL");
      System.exit(ok ? 0 : 1);
      return;
    }
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("ownership-ok " + 34);
    System.out.println("lost-wakeup-fn-bound " + LOST_WAKEUP_FN_BOUND);
    System.out.println("o2t4-fn-bound " + MVarCheck.O2T4_FN_BOUND);
  }

  /** O2-1: production wake helpers post; bare ready is not the wake success path. */
  private static void wakeSitesPostToOwner() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    MVar m = new MVar(s.trace);
    Fiber waiter = s.newFiber(0);
    waiter.next = ContinueResume.frame();
    int st = m.take(waiter);
    check("wake-site: MVar.take parks BLOCK", st == Abi.BLOCK, "st=" + st);
    check("wake-site: MVar.take BLOCKED", waiter.state == FiberState.BLOCKED, "got " + waiter.state);
    Fiber putter = s.newFiber(0);
    putter.r[1] = "v";
    m.put(putter);
    check(
        "wake-site: MVar.put posted handoff",
        s.trace.stream().anyMatch(t -> t.startsWith("post MessageHandOffComplete")),
        "trace=" + s.trace);
    s.caps.get(0).drainInbox();
    check("wake-site: owner handoff READY", waiter.state == FiberState.READY, "got " + waiter.state);
    check("wake-site: owner cleared blockedOn", waiter.blockedOn == null, "left " + waiter.blockedOn);
    check("wake-site: unlinked from takeQ", m.waiters() == 0, "waiters=" + m.waiters());

    Fiber blocked = s.newFiber(0);
    StubBlocker b = new StubBlocker();
    blocked.next = reparkInfo(b, "bare");
    s.caps.get(0).runq.remove(blocked);
    Dispatcher.run(blocked);
    boolean refused = !s.ready(blocked);
    check(
        "wake-site: bare ready returns false when BLOCKED",
        refused,
        "ready returned true");
    check(
        "wake-site: bare ready leaves BLOCKED",
        blocked.state == FiberState.BLOCKED,
        "got " + blocked.state);
    synchronized (RtsLock.LOCK) {
      check(
          "wake-site: bare ready not on runq",
          !s.caps.get(0).runq.contains(blocked),
          "enqueued while BLOCKED");
    }
  }

  /** Decision 1: concurrent EMPTY-take vs put never strands under re-check. */
  private static void decision1LostWakeupClosed() {
    check(
        "D1: lost-wakeup closed (" + LOST_WAKEUP_RACES + " races)",
        !lostWakeupStrands(LOST_WAKEUP_RACES),
        "stranded taker on FULL MVar; " + LOST_WAKEUP_FN_BOUND);
    decision1DeterministicRecheck();
  }

  /**
   * Deterministic Decision-1 pin: hold {@link RtsLock}, start take (CAS miss →
   * waits on lock), put under the held lock, release; production re-check must
   * CONTINUE with the value (reviewer O2T-9).
   */
  private static void decision1DeterministicRecheck() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber taker = newUnqueued(s, 0);
    taker.next = ContinueResume.frame();
    AtomicReference<Integer> st = new AtomicReference<>();
    AtomicReference<Throwable> boom = new AtomicReference<>();
    Thread t =
        new Thread(
            () -> {
              try {
                st.set(Integer.valueOf(m.take(taker)));
              } catch (Throwable e) {
                boom.set(e);
              }
            },
            "d1-det-take");
    synchronized (RtsLock.LOCK) {
      t.start();
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5);
      while (t.isAlive()
          && t.getState() != Thread.State.BLOCKED
          && System.nanoTime() < deadline) {
        Thread.yield();
      }
      check(
          "D1: deterministic taker blocked on RtsLock",
          t.getState() == Thread.State.BLOCKED,
          "state=" + t.getState());
      Fiber putter = newUnqueued(s, 0);
      putter.r[1] = "DET-V";
      putter.next = ContinueResume.frame();
      int pst = m.put(putter);
      check("D1: deterministic put CONTINUE", pst == Abi.CONTINUE, "st=" + pst);
    }
    try {
      t.join(5000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("D1: deterministic no throw", boom.get() == null, String.valueOf(boom.get()));
    check(
        "D1: deterministic re-check CONTINUE",
        st.get() != null && st.get().intValue() == Abi.CONTINUE && "DET-V".equals(taker.r[0]),
        "st=" + st.get() + " r0=" + taker.r[0]);
  }

  /** O2R-1: deleted wakeCredits — empty MVar take always BLOCKs. */
  private static void o2r1NoWakeCreditPoison() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    // Simulate the r2 shape: a non-BLOCKED wake must not grant a credit that
    // lets the next empty take return CONTINUE with a stale register.
    Object junk = new Object();
    f.waitToken = null;
    s.postToOwner(f, new MessageWakeup(f, junk));
    s.caps.get(0).drainInbox();
    check("O2R-1: non-BLOCKED wake is noop", f.state == FiberState.RUNNING, "got " + f.state);
    check(
        "O2R-1: noop traced",
        s.trace.stream().anyMatch(t -> t.startsWith("wakeup-noop")),
        "trace=" + s.trace);
    MVar empty = new MVar(s.trace);
    f.r[0] = "STALE-REGISTER";
    f.next = ContinueResume.frame();
    int st = empty.take(f);
    check("O2R-1: empty take BLOCKs", st == Abi.BLOCK, "st=" + st);
    check("O2R-1: still BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
    check("O2R-1: linked", empty.waiters() == 1, "waiters=" + empty.waiters());
    check("O2R-1: r[0] untouched", "STALE-REGISTER".equals(f.r[0]), "r0=" + f.r[0]);
  }

  /** O2R-2 / Decision 5: token from link-time Waiter; unlink; stale counted. */
  private static void o2r2TokenInMessageUnlink() {
    Scheduler s = new Scheduler(1);
    MVar a = new MVar(s.trace);
    MVar b = new MVar(s.trace);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    a.take(f);
    Object tokenA = f.waitToken;
    check("O2R-2: parked on A", f.state == FiberState.BLOCKED && a.waiters() == 1, "");
    // Owner wake with A's link token (as put would post).
    s.postToOwner(f, new MessageHandOffComplete(f, tokenA, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    check("O2R-2: woke from A", f.state == FiberState.READY && a.waiters() == 0, "waiters=" + a.waiters());
    // Re-park on B (owner-side RUNNING) without going through Dispatcher.
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    b.take(f);
    Object tokenB = f.waitToken;
    check("O2R-2: parked on B", f.state == FiberState.BLOCKED && tokenB != tokenA, "");
    // Stale A token must not steal B's wait.
    int before = s.staleWakeRefused;
    s.postToOwner(f, new MessageHandOffComplete(f, tokenA, Integer.valueOf(0)));
    s.caps.get(0).drainInbox();
    check("O2R-2: stale A refused", f.state == FiberState.BLOCKED, "got " + f.state);
    check("O2R-2: still on B", b.waiters() == 1, "waiters=" + b.waiters());
    check(
        "O2R-2: stale counted",
        s.staleWakeRefused == before + 1,
        "before=" + before + " after=" + s.staleWakeRefused);
  }

  /** O2R-3: synchronized trace + locked MVar queues under two carriers. */
  private static void o2r3TraceTwoThread() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    m.put(fiberWith(s, "seed"));
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> boom = new AtomicReference<>();
    AtomicInteger ops = new AtomicInteger();
    ExecutorService pool = Executors.newFixedThreadPool(2);
    try {
      for (int t = 0; t < 2; t++) {
        pool.execute(
            () -> {
              try {
                start.await();
                for (int i = 0; i < 2000; i++) {
                  Fiber f = s.newFiber(0);
                  synchronized (RtsLock.LOCK) {
                    s.caps.get(0).runq.remove(f);
                  }
                  f.r[1] = "v" + i;
                  f.next = ContinueResume.frame();
                  if ((i & 1) == 0) {
                    m.put(f);
                  } else {
                    m.take(f);
                  }
                  ops.incrementAndGet();
                }
              } catch (Throwable e) {
                boom.set(e);
              }
            });
      }
      start.countDown();
      pool.shutdown();
      check("O2R-3: pool ok", pool.awaitTermination(60, TimeUnit.SECONDS), "timeout");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("O2R-3: interrupted", false, e.toString());
      return;
    }
    check("O2R-3: no exception", boom.get() == null, String.valueOf(boom.get()));
    int nulls = 0;
    synchronized (s.trace) {
      for (String line : s.trace) {
        if (line == null) {
          nulls++;
        }
      }
    }
    check("O2R-3: no null trace entries", nulls == 0, "nulls=" + nulls);
    check("O2R-3: ops ran", ops.get() == 4000, "ops=" + ops.get());
  }

  /** O2R-4: ready refuses BLOCKED and does not enqueue. */
  private static void o2r4ReadyOwnerOnly() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    f.next = reparkInfo(b, "o2r4");
    s.caps.get(0).runq.remove(f);
    Dispatcher.run(f);
    check("O2R-4: parked", f.state == FiberState.BLOCKED, "got " + f.state);
    check("O2R-4: ready returns false", !s.ready(f), "ready returned true");
    synchronized (RtsLock.LOCK) {
      check("O2R-4: not enqueued", !s.caps.get(0).runq.contains(f), "on runq");
    }
    check("O2R-4: still BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
    check(
        "O2R-4: refuse traced",
        s.trace.stream().anyMatch(t -> t.equals("ready-refuse-blocked " + f.id)),
        "trace=" + s.trace);
  }

  /** O2R-5: close/shutdown post; never leave BLOCKED stranded. */
  private static void o2r5CloseShutdownPosts() throws Exception {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    Fiber ft = s.newFiber(0);
    ft.next = ReEnter.frame(); // adopted arm validation (RC-2): ResumePoint required
    ts.arm(ft, 100);
    check("O2R-5: timer parked", ft.state == FiberState.BLOCKED, "got " + ft.state);
    ts.shutdown();
    check(
        "O2R-5: timer posted closed",
        s.trace.stream().anyMatch(t -> t.startsWith("post MessageBlockedIndefinitely")),
        "trace=" + s.trace);
    s.caps.get(0).drainInbox();
    check(
        "O2R-5: timer not stranded BLOCKED",
        ft.state != FiberState.BLOCKED,
        "state=" + ft.state + " blockedOn=" + ft.blockedOn);

    Scheduler s2 = new Scheduler(1);
    Fiber fn = s2.newFiber(0);
    fn.next = ReEnter.frame(); // adopted arm validation (RC-2): ResumePoint required
    try (NioWait nio = new NioWait(s2.trace)) {
      nio.waitReadable(fn);
      check("O2R-5: nio parked", fn.state == FiberState.BLOCKED, "got " + fn.state);
    }
    check(
        "O2R-5: nio posted closed",
        s2.trace.stream().anyMatch(t -> t.startsWith("post MessageBlockedIndefinitely")),
        "trace=" + s2.trace);
    s2.caps.get(0).drainInbox();
    check(
        "O2R-5: nio not stranded BLOCKED",
        fn.state != FiberState.BLOCKED,
        "state=" + fn.state);
    check(
        "O2R-5: exception tag RESOURCE_CLOSED",
        HsException.RESOURCE_CLOSED.equals("resourceClosed"),
        HsException.RESOURCE_CLOSED);
  }

  /** O2R-6 / Addition B.1: forward preserves FIFO (append at tail). */
  private static void o2r6ForwardFifo() {
    Scheduler s = new Scheduler(2);
    Fiber f = s.newFiber(0);
    Object t1 = new Object();
    Object t2 = new Object();
    Message m1 = new MessageWakeup(f, t1);
    Message m2 = new MessageWakeup(f, t2);
    // Pretend messages arrived on cap1 while fiber lives on cap0 — forward both.
    f.capId = 0;
    s.applyInboxMessage(s.caps.get(1), m1);
    s.applyInboxMessage(s.caps.get(1), m2);
    List<Object> tokens = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (Message m : s.caps.get(0).inbox) {
        if (m instanceof MessageWakeup w) {
          tokens.add(w.token());
        }
      }
    }
    check("O2R-6: FIFO order", tokens.equals(List.of(t1, t2)), "order=" + tokens);
  }

  /**
   * R-7 / Goal 0023: {@link Scheduler#runOne} must catch a Java {@link Exception}
   * from {@link Dispatcher#run}, mark the fiber DONE with a fault, record a
   * driver-visible status mappable to {@link Abi#EXIT_FAULT} (exit 4), and let
   * sibling fibers continue. Does not rewrite {@code ackThrowers} (W1.6 owns).
   */
  private static void r7CarrierLoopFaultSettlesFiber() {
    boolean ok = runR7CarrierLoopFaultOnce();
    check(
        "R-7: carrier-loop fault settles fiber + exit 4 + sibling",
        ok,
        "escaped Exception, fiber not DONE+fault, exit!=4, or sibling stuck"
            + " (see --r7-carrier-fault)");
  }

  /**
   * One R-7 probe. Returns true when the faulting fiber is DONE with a fault
   * message, {@link Scheduler#exitStatus()} is {@link Abi#EXIT_FAULT}, the sibling
   * still runs to DONE, and no Exception escapes the carrier loop.
   */
  private static boolean runR7CarrierLoopFaultOnce() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber faulting = s.newFiber(0);
      Fiber sibling = s.newFiber(0);
      // Drain initial runq; re-enqueue faulting then sibling only.
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.clear();
      }

      faulting.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber f) {
                  Math.toIntExact(1L << 32); // throws ArithmeticException
                  return Abi.DONE;
                }

                @Override
                public Info info(int label) {
                  return Info.block(this, 0, Abi.FUNCTION, "r7-fault", 0, 0, 0, 0);
                }
              },
              0,
              Abi.FUNCTION,
              "r7-fault",
              0,
              0,
              0,
              0);
      sibling.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber f) {
                  return Abi.DONE;
                }

                @Override
                public Info info(int label) {
                  return Info.block(this, 0, Abi.FUNCTION, "r7-sib", 0, 0, 0, 0);
                }
              },
              0,
              Abi.FUNCTION,
              "r7-sib",
              0,
              0,
              0,
              0);

      synchronized (RtsLock.LOCK) {
        // Remove-then-add: idempotent like the scheduler API.
        s.caps.get(0).runq.remove(faulting);
        s.caps.get(0).runq.addLast(faulting);
        faulting.runQueueCap = 0;
        s.caps.get(0).runq.remove(sibling);
        s.caps.get(0).runq.addLast(sibling);
        sibling.runQueueCap = 0;
      }

      Throwable escaped = null;
      try {
        int guard = 0;
        while (s.step()) {
          if (++guard > 100) {
            break;
          }
        }
      } catch (Throwable t) {
        escaped = t;
      }

      boolean faultDone =
          faulting.state == FiberState.DONE
              && faulting.faultMessage() != null
              && faulting.faultMessage().contains("ArithmeticException");
      boolean siblingOk = sibling.state == FiberState.DONE;
      int exit = readSchedulerExitStatus(s);
      boolean exitFault = exit == Abi.EXIT_FAULT;
      boolean noEscape = escaped == null;
      System.out.println(
          "R-7-probe escaped="
              + (escaped == null ? "null" : escaped.getClass().getName())
              + " faulting.state="
              + faulting.state
              + " fault="
              + faulting.faultMessage()
              + " sibling.state="
              + sibling.state
              + " exitStatus="
              + exit);
      return faultDone && siblingOk && exitFault && noEscape;
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Driver-visible scheduler exit (R-7). Absent method ⇒ {@link Abi#EXIT_OK}
   * so the RED parent fails the exit-4 arm without requiring the seam yet.
   */
  private static int readSchedulerExitStatus(Scheduler s) {
    try {
      return (int) Scheduler.class.getMethod("exitStatus").invoke(s);
    } catch (ReflectiveOperationException e) {
      return Abi.EXIT_OK;
    }
  }

  /** O2R-8 / Addition B.2: clearWatchesOnWake does not clear blockedOn. */
  private static void o2r8ClearWatchesLeavesBlockedOn() {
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
    check("O2R-8: parked on TVar", f.blockedOn == tv, "blockedOn=" + f.blockedOn);
    StmTxn.clearWatchesOnWake(f);
    check("O2R-8: blockedOn retained", f.blockedOn == tv, "cleared by clearWatchesOnWake");
  }

  /** O2R-11 / Addition B.3: real park+resume through Dispatcher.run. */
  private static void o2r11ParkResumeDispatcher() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber taker = s.newFiber(0);
    taker.next = ContinueResume.frame();
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(taker);
    }
    int st = m.take(taker);
    check("O2R-11: take BLOCK", st == Abi.BLOCK, "st=" + st);
    Fiber putter = s.newFiber(0);
    putter.r[1] = "THE-VALUE";
    m.put(putter);
    s.caps.get(0).drainInbox();
    check("O2R-11: READY with value", taker.state == FiberState.READY, "got " + taker.state);
    check("O2R-11: value in r[0]", "THE-VALUE".equals(taker.r[0]), "r0=" + taker.r[0]);
    // ContinueResume → RETURN → Stop on the stack (newFiber pushed Stop).
    int run = Dispatcher.run(taker);
    check("O2R-11: Dispatcher DONE", run == Abi.DONE, "st=" + run + " fault=" + taker.faultMessage());
    check("O2R-11: value survived", "THE-VALUE".equals(taker.r[0]), "r0=" + taker.r[0]);
  }

  /** Addition B.4: waitEpoch deleted. */
  private static void waitEpochDeleted() {
    boolean present = false;
    try {
      Fiber.class.getDeclaredField("waitEpoch");
      present = true;
    } catch (NoSuchFieldException e) {
      present = false;
    }
    check("O2R-13: waitEpoch deleted", !present, "field still present");
    boolean credits = false;
    try {
      Fiber.class.getDeclaredField("wakeCredits");
      credits = true;
    } catch (NoSuchFieldException e) {
      credits = false;
    }
    check("O2R-1: wakeCredits deleted", !credits, "field still present");
  }

  private static void applyWakeNoOpWhenNotBlocked() {
    Scheduler s = new Scheduler(1);
    Fiber sender = s.newFiber(0);
    Fiber target = s.newFiber(0);
    sender.blockedOn = target;
    Object tok = new Object();
    sender.waitToken = null;
    s.postToOwner(sender, new MessageWakeup(sender, tok));
    s.caps.get(0).drainInbox();
    check(
        "O2-3: RUNNING wake is noop not READY",
        sender.state == FiberState.RUNNING,
        "state=" + sender.state);
    check("O2-3: blockedOn preserved", sender.blockedOn == target, "cleared");
  }

  private static void shutdownSettlesParked() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    f.next = reparkInfo(b, "shut");
    s.caps.get(0).runq.pollFirst();
    Dispatcher.run(f);
    check("O2-6: parked before shutdown", f.state == FiberState.BLOCKED, "");
    s.shutdown();
    check("O2-6: shutdown DONE", f.state == FiberState.DONE, "got " + f.state);
  }

  private static void ownerOnlyDrainInStep() {
    Scheduler s = new Scheduler(2);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(1);
    f.next = reparkInfo(b, "own");
    synchronized (RtsLock.LOCK) {
      s.caps.get(1).runq.remove(f);
    }
    Dispatcher.run(f);
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    check("O2-10: message on cap1", !s.caps.get(1).inbox.isEmpty(), "empty");
    s.caps.get(0).drainInbox();
    check("O2-10: still BLOCKED after foreign drain", f.state == FiberState.BLOCKED, "got " + f.state);
    check("O2-10: message still on cap1", !s.caps.get(1).inbox.isEmpty(), "stolen");
    s.caps.get(1).drainInbox();
    check("O2-10: owner drain READY", f.state == FiberState.READY, "got " + f.state);
  }

  private static void mutationDrainAtSafePointPinned() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    AtomicInteger parks = new AtomicInteger();
    f.next = reparkInfoCounting(b, parks, "m2a", 1L);
    s.caps.get(0).runq.pollFirst();
    Dispatcher.run(f);
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    f.next = reparkInfoCounting(b, parks, "m2b", 2L);
    int st = Dispatcher.run(f);
    check("mut-M2: safe-point drain repark BLOCK", st == Abi.BLOCK, "st=" + st);
    check("mut-M2: parked twice", parks.get() == 2, "parks=" + parks.get());
  }

  private static void mutationStaleTokenPinned() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    f.next = reparkInfo(b, "m5");
    s.caps.get(0).runq.pollFirst();
    Dispatcher.run(f);
    Object first = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, first));
    s.caps.get(0).drainInbox();
    check("mut-M5: first wake READY", f.state == FiberState.READY, "got " + f.state);
    f.next = reparkInfo(b, "m5b");
    Dispatcher.run(f);
    Object second = f.waitToken;
    check("mut-M5: reparks", f.state == FiberState.BLOCKED && second != first, "");
    int before = s.staleWakeRefused;
    s.postToOwner(f, new MessageWakeup(f, first));
    s.caps.get(0).drainInbox();
    check(
        "mut-M5: stale refused still BLOCKED",
        f.state == FiberState.BLOCKED,
        "got " + f.state + " trace=" + s.trace);
    check(
        "mut-M5: stale traced",
        s.trace.stream().anyMatch(t -> t.equals("wakeup-stale " + f.id)),
        "trace=" + s.trace);
    check("mut-M5: stale counted", s.staleWakeRefused == before + 1, "count=" + s.staleWakeRefused);
  }

  private static void mutationStepOwnerDrainPinned() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    AtomicInteger parks = new AtomicInteger();
    f.next = reparkInfoCounting(b, parks, "m1a", 1L);
    boolean progressed = s.step();
    check("mut-M1: first step parks", progressed && f.state == FiberState.BLOCKED, "state=" + f.state);
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    f.next = reparkInfoCounting(b, parks, "m1b", 2L);
    progressed = s.step();
    check(
        "mut-M1: step drain applies wake",
        progressed && parks.get() == 2 && f.state == FiberState.BLOCKED,
        "state=" + f.state + " parks=" + parks.get() + " trace=" + s.trace);
    check(
        "mut-M1: wakeup applied traced",
        s.trace.stream().anyMatch(t -> t.startsWith("wakeup " + f.id)),
        "trace=" + s.trace);
  }

  /**
   * Addition C unlock pin: production never strands under re-check (N races +
   * deterministic). Scripted mutant {@code delete-take-recheck} goes RED via
   * {@code make rts-mutation-check}.
   */
  private static void mutationUnlockCheckLinkBlockedPinned() {
    check(
        "mut-unlock: production never strands",
        !lostWakeupStrands(LOST_WAKEUP_RACES),
        "stranded under re-check; " + LOST_WAKEUP_FN_BOUND);
  }

  /**
   * Race EMPTY-take vs put. Returns true if a taker was left BLOCKED on a FULL
   * MVar (lost wakeup).
   */
  private static boolean lostWakeupStrands(int attempts) {
    for (int i = 0; i < attempts; i++) {
      Scheduler s = new Scheduler(1);
      MVar m = new MVar(s.trace);
      Fiber taker = newUnqueued(s, 0);
      taker.next = ContinueResume.frame();
      CountDownLatch gate = new CountDownLatch(1);
      AtomicReference<Integer> st = new AtomicReference<>();
      AtomicReference<Throwable> boom = new AtomicReference<>();
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.countDown();
                  st.set(Integer.valueOf(m.take(taker)));
                } catch (Throwable e) {
                  boom.set(e);
                }
              },
              "lost-wakeup-take");
      t.start();
      try {
        gate.await();
        Thread.yield();
        Fiber putter = newUnqueued(s, 0);
        putter.r[1] = "v";
        putter.next = ContinueResume.frame();
        m.put(putter);
        t.join(5000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return false;
      }
      if (boom.get() != null) {
        continue;
      }
      s.caps.get(0).drainInbox();
      if (taker.state == FiberState.BLOCKED
          && m.isFull()
          && st.get() != null
          && st.get().intValue() == Abi.BLOCK) {
        return true;
      }
    }
    return false;
  }

  /**
   * Addition C foreign-ready pin: production refuses BLOCKED and foreign
   * carrier of a RUNNING fiber. Scripted mutant {@code ready-enqueue-blocked}
   * goes RED via {@code make rts-mutation-check}.
   */
  private static void mutationForeignReadyPinned() {
    try {
      var ready = Scheduler.class.getDeclaredMethod("ready", Fiber.class);
      check(
          "mut-foreign-ready: ready not public",
          !java.lang.reflect.Modifier.isPublic(ready.getModifiers()),
          "ready is public");
    } catch (NoSuchMethodException e) {
      check("mut-foreign-ready: ready present", false, e.toString());
    }

    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    f.next = reparkInfo(b, "foreign-ready");
    s.caps.get(0).runq.remove(f);
    Dispatcher.run(f);
    check("mut-foreign-ready: parked", f.state == FiberState.BLOCKED, "got " + f.state);

    AtomicReference<Throwable> boom = new AtomicReference<>();
    Thread foreign =
        new Thread(
            () -> {
              try {
                s.ready(f);
              } catch (Throwable t) {
                boom.set(t);
              }
            },
            "foreign-ready");
    foreign.start();
    try {
      foreign.join(5000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("mut-foreign-ready: joined", !foreign.isAlive(), "still running");
    check("mut-foreign-ready: no throw", boom.get() == null, String.valueOf(boom.get()));
    synchronized (RtsLock.LOCK) {
      check("mut-foreign-ready: production not on runq", !s.caps.get(0).runq.contains(f), "enqueued");
    }
    check("mut-foreign-ready: still BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
  }

  /** O2T-2: carrier identity; foreign ready of RUNNING refused; BLOCKED refused. */
  private static void o2t2CarrierReadyOwnerCheck() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    Fiber running = s.newFiber(0);
    running.state = FiberState.READY;
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(running);
    }
    AtomicReference<Throwable> boom = new AtomicReference<>();
    CountDownLatch done = new CountDownLatch(1);
    Thread foreign =
        new Thread(
            () -> {
              try {
                s.ready(running);
              } catch (Throwable t) {
                boom.set(t);
              } finally {
                done.countDown();
              }
            },
            "foreign-ready-running");
    foreign.start();
    try {
      check("O2T-2: foreign ready joined", done.await(5, TimeUnit.SECONDS), "timeout");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("O2T-2: foreign ready no throw", boom.get() == null, String.valueOf(boom.get()));
    synchronized (RtsLock.LOCK) {
      check(
          "O2T-2: foreign ready did not enqueue RUNNING",
          !s.caps.get(0).runq.contains(running),
          "enqueued");
    }
    check(
        "O2T-2: foreign refuse traced",
        s.trace.stream().anyMatch(t -> t.equals("ready-refuse-foreign " + running.id)),
        "trace=" + s.trace);

    running.state = FiberState.READY;
    s.ready(running);
    synchronized (RtsLock.LOCK) {
      check("O2T-2: owner ready enqueues", s.caps.get(0).runq.contains(running), "missing");
    }
  }

  /** O2T-2: Timer/NIO/TVar dequeue under lock; throwTo→arm→step does not re-enter BLOCKED. */
  private static void o2t2ProducersDequeueUnderLock() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    Fiber ft = s.newFiber(0);
    ft.next = ReEnter.frame(); // adopted arm validation (RC-2): ResumePoint required
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    ts.arm(ft, 100);
    check("O2T-2: timer BLOCKED", ft.state == FiberState.BLOCKED, "got " + ft.state);
    synchronized (RtsLock.LOCK) {
      check("O2T-2: timer dequeued", !s.caps.get(0).runq.contains(ft), "still on runq");
    }

    Scheduler s2 = new Scheduler(1);
    s2.bindCarrier(0);
    Fiber fn = s2.newFiber(0);
    fn.next = ReEnter.frame(); // adopted arm validation (RC-2): ResumePoint required
    try {
      try (NioWait nio = new NioWait(s2.trace)) {
        nio.waitReadable(fn);
        check("O2T-2: nio BLOCKED", fn.state == FiberState.BLOCKED, "got " + fn.state);
        synchronized (RtsLock.LOCK) {
          check("O2T-2: nio dequeued", !s2.caps.get(0).runq.contains(fn), "still on runq");
        }
      }
    } catch (Exception e) {
      check("O2T-2: nio exception", false, e.toString());
    }

    Scheduler s3 = new Scheduler(1);
    s3.bindCarrier(0);
    Fiber fstm = s3.newFiber(0);
    TVar tv = Stm.newTVar(0, s3.trace);
    Stm.atomically(
        fstm,
        s3.trace,
        txn -> {
          txn.read(tv);
          Stm.retry();
        });
    check("O2T-2: tvar BLOCKED", fstm.state == FiberState.BLOCKED, "got " + fstm.state);
    synchronized (RtsLock.LOCK) {
      check("O2T-2: tvar dequeued", !s3.caps.get(0).runq.contains(fstm), "still on runq");
    }

    // throwTo must not bypass owner check: bind carrier on this thread, foreign throwTo.
    Scheduler s4 = new Scheduler(1);
    Fiber target = s4.newFiber(0);
    Fiber sender = s4.newFiber(0);
    s4.bindCarrier(0);
    AtomicReference<String> ack = new AtomicReference<>();
    Thread foreign =
        new Thread(
            () ->
                ack.set(
                    s4.throwTo(sender, target, new HsException(HsException.USER, "x"))),
            "foreign-throwto");
    foreign.start();
    try {
      foreign.join(5000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("O2T-2: foreign throwTo blocked ack", "blocked".equals(ack.get()), "ack=" + ack.get());
    check(
        "O2T-2: foreign throwTo posted",
        s4.trace.stream().anyMatch(t -> t.startsWith("post MessageThrowTo")),
        "trace=" + s4.trace);
    TimerService ts4 = new TimerService(TimerService.Mode.VIRTUAL, s4.trace);
    target.next = ReEnter.frame(); // adopted arm validation (RC-2): ResumePoint required
    ts4.arm(target, 50);
    check("O2T-2: after arm still BLOCKED", target.state == FiberState.BLOCKED, "got " + target.state);
    synchronized (RtsLock.LOCK) {
      check("O2T-2: after arm dequeued", !s4.caps.get(0).runq.contains(target), "on runq");
    }
    AtomicReference<Throwable> stepBoom = new AtomicReference<>();
    try {
      s4.stepCapability(0);
    } catch (Throwable t) {
      stepBoom.set(t);
    }
    check("O2T-2: step after arm did not die",
        stepBoom.get() == null,
        String.valueOf(stepBoom.get()));
    s4.unbindCarrier(0);
  }

  /**
   * O2T-D1: two-thread bindCarrier CAS — second binder always faults (reviewer
   * observed silent double-binds under volatile read-then-write).
   */
  private static final int BIND_CAS_RACES = 2000;

  private static void o2tD1BindCarrierCas() {
    int okRaces = 0;
    int silentDouble = 0;
    int otherBad = 0;
    for (int i = 0; i < BIND_CAS_RACES; i++) {
      Scheduler s = new Scheduler(1);
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch bothAttempted = new CountDownLatch(2);
      CountDownLatch release = new CountDownLatch(1);
      AtomicInteger successes = new AtomicInteger();
      AtomicInteger faults = new AtomicInteger();
      AtomicReference<Throwable> unexpected = new AtomicReference<>();
      Runnable race =
          () -> {
            try {
              start.await();
              try {
                s.bindCarrier(0);
                successes.incrementAndGet();
              } catch (IllegalStateException e) {
                if (e.getMessage() != null && e.getMessage().contains("second carrier")) {
                  faults.incrementAndGet();
                } else {
                  unexpected.compareAndSet(null, e);
                }
              }
              bothAttempted.countDown();
              // Stay alive until peer has attempted bind (CAS vs dead-thread replace).
              release.await();
            } catch (Throwable t) {
              unexpected.compareAndSet(null, t);
              bothAttempted.countDown();
            }
          };
      Thread t1 = new Thread(race, "bind-a-" + i);
      Thread t2 = new Thread(race, "bind-b-" + i);
      t1.start();
      t2.start();
      start.countDown();
      try {
        if (!bothAttempted.await(5, TimeUnit.SECONDS)) {
          otherBad++;
          release.countDown();
          t1.join(1000);
          t2.join(1000);
          continue;
        }
        release.countDown();
        t1.join(5000);
        t2.join(5000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        check("O2T-D1: interrupted", false, e.toString());
        return;
      }
      if (t1.isAlive() || t2.isAlive()) {
        otherBad++;
        continue;
      }
      if (unexpected.get() != null) {
        otherBad++;
        continue;
      }
      if (successes.get() == 1 && faults.get() == 1) {
        okRaces++;
      } else if (successes.get() == 2 && faults.get() == 0) {
        silentDouble++;
      } else {
        otherBad++;
      }
    }
    check(
        "O2T-D1: every race one bind + one loud fault",
        okRaces == BIND_CAS_RACES && silentDouble == 0 && otherBad == 0,
        "ok="
            + okRaces
            + "/"
            + BIND_CAS_RACES
            + " silentDouble="
            + silentDouble
            + " otherBad="
            + otherBad);
    System.out.println(
        "o2t-d1-cas-proof ok="
            + okRaces
            + "/"
            + BIND_CAS_RACES
            + " silentDouble="
            + silentDouble
            + " otherBad="
            + otherBad);
  }

  /**
   * O2T-D2: binding stays across stepCapability; unbound ready refuses loudly;
   * foreign ready between steps refuses while owner remains bound.
   */
  private static void o2tD2LoopBindingAndUnboundReady() {
    Scheduler s = new Scheduler(1);
    Fiber idle = s.newFiber(0);
    idle.next = Stop.frame(0, 0);
    check("O2T-D2: first step", s.stepCapability(0), "no progress");
    Thread owner = s.caps.get(0).carrier;
    check(
        "O2T-D2: carrier still bound after step",
        owner == Thread.currentThread(),
        "carrier=" + owner);

    Fiber readyFiber = s.newFiber(0);
    readyFiber.state = FiberState.READY;
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(readyFiber);
    }
    AtomicReference<Throwable> boom = new AtomicReference<>();
    CountDownLatch done = new CountDownLatch(1);
    Thread foreign =
        new Thread(
            () -> {
              try {
                s.ready(readyFiber);
              } catch (Throwable t) {
                boom.set(t);
              } finally {
                done.countDown();
              }
            },
            "foreign-between-steps");
    foreign.start();
    try {
      check("O2T-D2: foreign between steps joined", done.await(5, TimeUnit.SECONDS), "timeout");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("O2T-D2: foreign between steps no throw", boom.get() == null, String.valueOf(boom.get()));
    synchronized (RtsLock.LOCK) {
      check(
          "O2T-D2: foreign between steps not enqueued",
          !s.caps.get(0).runq.contains(readyFiber),
          "enqueued");
    }
    check(
        "O2T-D2: foreign refuse traced",
        s.trace.stream().anyMatch(t -> t.equals("ready-refuse-foreign " + readyFiber.id)),
        "trace=" + s.trace);
    check(
        "O2T-D2: still bound after foreign ready",
        s.caps.get(0).carrier == Thread.currentThread(),
        "carrier=" + s.caps.get(0).carrier);

    s.unbindCarrier(0);
    check("O2T-D2: unbound after unbindCarrier", s.caps.get(0).carrier == null, "still bound");

    Scheduler s2 = new Scheduler(1);
    Fiber unbound = s2.newFiber(0);
    unbound.state = FiberState.READY;
    synchronized (RtsLock.LOCK) {
      s2.caps.get(0).runq.remove(unbound);
    }
    boolean unboundOk = s2.ready(unbound);
    check("O2T-D2: unbound ready returns false", !unboundOk, "ready returned true");
    synchronized (RtsLock.LOCK) {
      check("O2T-D2: unbound ready not enqueued", !s2.caps.get(0).runq.contains(unbound), "enqueued");
    }
    check(
        "O2T-D2: unbound ready refuse traced",
        s2.trace.stream().anyMatch(t -> t.equals("ready-refuse-unbound " + unbound.id)),
        "trace=" + s2.trace);
    System.out.println(
        "o2t-d2-unbound-ready-refuse evidence=ready-refuse-unbound fiber=" + unbound.id);
  }

  /**
   * OT-1: throwTo to a fiber on an unbound capability must post MessageThrowTo
   * (not sync-deliver+ready). After the owner binds and drains, the target
   * reaches DONE. P1: single unbound cap. P2: bound cap-0 throws to idle cap-1.
   * Positive: bound owner same-cap delivers and enqueues.
   */
  private static void o2t1ThrowToUnboundPostsAndReachesDone() {
    // P1: unbound cap — post, then bind+drain+run to DONE.
    Scheduler s1 = new Scheduler(1);
    Fiber target1 = s1.newFiber(0);
    Fiber sender1 = s1.newFiber(0);
    StubBlocker b1 = new StubBlocker();
    target1.next = reparkInfo(b1, "ot1-p1");
    synchronized (RtsLock.LOCK) {
      s1.caps.get(0).runq.remove(target1);
      s1.caps.get(0).runq.remove(sender1);
    }
    Dispatcher.run(target1);
    check("OT-1 P1: parked", target1.state == FiberState.BLOCKED, "got " + target1.state);
    String ack1 = null;
    Throwable p1Boom = null;
    try {
      ack1 = s1.throwTo(sender1, target1, new HsException(HsException.USER, "p1"));
    } catch (IllegalStateException e) {
      // OU-5: unbound-as-owner mutant sync-delivers then ready() refuses unbound —
      // surface as the named OT-1 P1 FAIL (not an uncaught exception).
      p1Boom = e;
    }
    check(
        "OT-1 P1: unbound throwTo blocked ack",
        p1Boom == null && "blocked".equals(ack1),
        p1Boom != null ? ("threw " + p1Boom) : ("ack=" + ack1));
    if (p1Boom != null || !"blocked".equals(ack1)) {
      // Mutant / wrong-ack path: named check RED; skip rest of OT-1 to avoid cascade.
      return;
    }
    check(
        "OT-1 P1: posted MessageThrowTo",
        s1.trace.stream().anyMatch(t -> t.startsWith("post MessageThrowTo")),
        "trace=" + s1.trace);
    synchronized (RtsLock.LOCK) {
      check("OT-1 P1: not on runq before drain", !s1.caps.get(0).runq.contains(target1), "on runq");
      check("OT-1 P1: inbox pending", !s1.caps.get(0).inbox.isEmpty(), "inbox empty");
    }
    s1.bindCarrier(0);
    try {
      target1.next = Stop.frame(0, 0);
      s1.runUntilIdle();
    } finally {
      s1.unbindCarrier(0);
    }
    check("OT-1 P1: target DONE after owner drain", target1.state == FiberState.DONE, "got " + target1.state);

    // P2: bound on cap0, target on unbound cap1.
    Scheduler s2 = new Scheduler(2);
    s2.bindCarrier(0);
    Fiber target2 = s2.newFiber(1);
    Fiber sender2 = s2.newFiber(0);
    StubBlocker b2 = new StubBlocker();
    target2.next = reparkInfo(b2, "ot1-p2");
    synchronized (RtsLock.LOCK) {
      s2.caps.get(1).runq.remove(target2);
      s2.caps.get(0).runq.remove(sender2);
    }
    Dispatcher.run(target2);
    check("OT-1 P2: parked on cap1", target2.state == FiberState.BLOCKED, "got " + target2.state);
    String ack2 = s2.throwTo(sender2, target2, new HsException(HsException.USER, "p2"));
    check("OT-1 P2: cross-cap unbound ack blocked", "blocked".equals(ack2), "ack=" + ack2);
    synchronized (RtsLock.LOCK) {
      check("OT-1 P2: not on either runq", !s2.caps.get(0).runq.contains(target2)
          && !s2.caps.get(1).runq.contains(target2), "on runq");
      check("OT-1 P2: inbox1 pending", !s2.caps.get(1).inbox.isEmpty(), "inbox1 empty");
    }
    // Cap0 still bound; step cap1 via runCapabilityLoop (unbinds in finally).
    target2.next = Stop.frame(0, 0);
    s2.runCapabilityLoop(
        1,
        () -> {
          for (int i = 0; i < 50; i++) {
            if (!s2.stepCapability(1) && s2.caps.get(1).inbox.isEmpty()) {
              break;
            }
          }
        });
    check("OT-1 P2: target DONE after cap1 drain", target2.state == FiberState.DONE, "got " + target2.state);
    s2.unbindCarrier(0);

    // Positive: bound owner same-cap delivers and enqueues on runq.
    Scheduler s3 = new Scheduler(1);
    s3.bindCarrier(0);
    try {
      Fiber target3 = s3.newFiber(0);
      Fiber sender3 = s3.newFiber(0);
      StubBlocker b3 = new StubBlocker();
      target3.next = reparkInfo(b3, "ot1-pos");
      synchronized (RtsLock.LOCK) {
        s3.caps.get(0).runq.remove(target3);
        s3.caps.get(0).runq.remove(sender3);
      }
      Dispatcher.run(target3);
      String ack3 = s3.throwTo(sender3, target3, new HsException(HsException.USER, "pos"));
      check("OT-1 +: bound throwTo delivered", "delivered".equals(ack3), "ack=" + ack3);
      synchronized (RtsLock.LOCK) {
        check("OT-1 +: on runq after deliver", s3.caps.get(0).runq.contains(target3), "missing");
      }
      target3.next = Stop.frame(0, 0);
      s3.runUntilIdle();
      check("OT-1 +: target DONE", target3.state == FiberState.DONE, "got " + target3.state);
    } finally {
      s3.unbindCarrier(0);
    }
  }

  /**
   * OU-2 / P5: bound carrier; UNMASKED MVar.take → BLOCK; put hands off
   * undrained; throwTo A → blocked (LOST deferred); throwTo B must not throw
   * IllegalStateException; A acked after deferred RAISE while still linked.
   */
  private static void ou2DeferredLostThrowToNoThrow() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar(s.trace);
      Fiber taker = s.newFiber(0);
      taker.mask = Abi.UNMASKED;
      taker.next = ContinueResume.frame();
      taker.scheduler = s;
      int park = m.take(taker);
      check("OU-2 P5: take BLOCK", park == Abi.BLOCK, "st=" + park);
      check("OU-2 P5: taker BLOCKED", taker.state == FiberState.BLOCKED, "got " + taker.state);

      Fiber putter = s.newFiber(0);
      putter.r[1] = "V";
      putter.scheduler = s;
      int putSt = m.put(putter);
      check("OU-2 P5: put CONTINUE", putSt == Abi.CONTINUE, "st=" + putSt);
      check(
          "OU-2 P5: hand-off posted undrained",
          s.trace.stream().anyMatch(t -> t.startsWith("post MessageHandOffComplete")),
          "trace=" + s.trace);
      check(
          "OU-2 P5: taker still BLOCKED pre-drain",
          taker.state == FiberState.BLOCKED && taker.waitToken != null,
          "state=" + taker.state + " token=" + taker.waitToken);

      Fiber senderA = s.newFiber(0);
      Fiber senderB = s.newFiber(0);
      HsException e1 = new HsException(HsException.USER, "E1");
      HsException e2 = new HsException(HsException.USER, "E2");

      String ackA = s.throwTo(senderA, taker, e1);
      check("OU-2 P5: A blocked (LOST deferred)", "blocked".equals(ackA), "ackA=" + ackA);
      check("OU-2 P5: A deferred present", taker.deferredAsync != null, "no deferred");
      // W0.7 freeze Rev 1 (DO-1 / FR-2): per-request Blocker ≠ target and ≠ taker's wait (MVar).
      Object takerWait = taker.blockedOn;
      check(
          "OU-2 P5: A blocked on throwTo Blocker",
          senderA.blockedOn instanceof Blocker
              && senderA.blockedOn != taker
              && senderA.blockedOn != takerWait,
          "A.blockedOn=" + senderA.blockedOn + " takerWait=" + takerWait);

      String ackB = null;
      Throwable boom = null;
      try {
        ackB = s.throwTo(senderB, taker, e2);
      } catch (Throwable t) {
        boom = t;
      }
      check(
          "OU-2 P5: B throwTo no IllegalStateException",
          boom == null,
          boom == null ? "" : boom.toString());
      check("OU-2 P5: B blocked ack", "blocked".equals(ackB), "ackB=" + ackB);
      check("OU-2 P5: raised is A's E1", taker.raised == e1, "raised=" + taker.raised);
      check(
          "OU-2 P5: A acked (blockedOn cleared)",
          senderA.blockedOn == null,
          "A.blockedOn=" + senderA.blockedOn);
      check(
          "OU-2 P5: B waits on throwTo Blocker pending",
          senderB.blockedOn instanceof Blocker
              && senderB.blockedOn != taker
              && senderB.blockedOn != takerWait
              && taker.pendingAsyncCount() == 1,
          "B.blockedOn=" + senderB.blockedOn + " pending=" + taker.pendingAsyncCount());
      boolean aAcked =
          s.trace.stream().anyMatch(t -> t.equals("throwto-ack " + senderA.id + " delivered"));
      check("OU-2 P5: trace acks A", aAcked, "trace=" + s.trace);

      s.caps.get(0).drainInbox();
      check(
          "OU-2 P5: after drain READY with E1",
          taker.state == FiberState.READY && taker.raised == e1,
          "state=" + taker.state + " raised=" + taker.raised);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * R-3: ProbeAsyncRace re-cut onto ThrowToBlocker park SPI. Two foreign carriers
   * call {@link Scheduler#throwTo} concurrently against one fiber on an unbound
   * capability. Foreign callers must not mutate shared {@link AsyncHarness} /
   * {@code target.pending} — only {@link ThrowToBlocker#link} →
   * {@link Scheduler#postToOwner} → owner {@code applyThrowToMessage} may enqueue.
   */
  private static void r3ForeignThrowToAsyncHarnessRace() {
    R3RaceStats stats = runR3ForeignThrowToRace(R3_THROWTO_PER, R3_THROWTO_ROUNDS);
    System.out.println(stats.summaryLine());
    if (stats.firstBad != null) {
      System.out.println("  first bad " + stats.firstBad);
    }
    check(
        "R-3: foreign throwTo AsyncHarness race 0 corrupt",
        stats.badRounds == 0,
        "badRounds="
            + stats.badRounds
            + "/"
            + R3_THROWTO_ROUNDS
            + " eventsCorrupt(NPE)="
            + stats.npeRounds
            + " foreignPendingLeak="
            + stats.pendingLeakRounds
            + " duplicateSeq="
            + stats.dupRounds
            + " targetPendingDequeCorrupt="
            + stats.pqRounds
            + " drainMismatch="
            + stats.drainMismatchRounds);
  }

  /** Aggregate counters for R-3 ProbeAsyncRace budget runs. */
  private static final class R3RaceStats {
    final int per;
    final int rounds;
    int badRounds;
    int npeRounds;
    int pqRounds;
    int pendingLeakRounds;
    int dupRounds;
    int drainMismatchRounds;
    String firstBad;

    R3RaceStats(int per, int rounds) {
      this.per = per;
      this.rounds = rounds;
    }

    String summaryLine() {
      return "R-3-async-race rounds="
          + rounds
          + " per-thread throwTo="
          + per
          + " badRounds="
          + badRounds
          + " eventsCorrupt(NPE)="
          + npeRounds
          + " foreignPendingLeak="
          + pendingLeakRounds
          + " duplicateSeq="
          + dupRounds
          + " targetPendingDequeCorrupt="
          + pqRounds
          + " drainMismatch="
          + drainMismatchRounds;
    }
  }

  /**
   * One ProbeAsyncRace-equivalent campaign. Tip success: after concurrent foreign
   * throwTo, inbox holds all messages and AsyncHarness/pending are untouched;
   * owner drain then yields exactly {@code 2*per} enqueued events and
   * pending+raised+deferred slots, with no duplicate seqs or collection corruption.
   */
  private static R3RaceStats runR3ForeignThrowToRace(int per, int rounds) {
    R3RaceStats stats = new R3RaceStats(per, rounds);
    for (int r = 0; r < rounds; r++) {
      Scheduler s = new Scheduler(3);
      Fiber target = s.newFiber(2); // unbound cap → foreign path for every caller
      // MU: owner enqueue must not raise during drain (events == 2*per enqueues only).
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      Fiber s0 = s.newFiber(0);
      Fiber s1 = s.newFiber(1);
      CyclicBarrier bar = new CyclicBarrier(2);
      List<Throwable> errs = new CopyOnWriteArrayList<>();
      Runnable body0 =
          () -> {
            try {
              bar.await();
              for (int i = 0; i < per; i++) {
                s.throwTo(s0, target, new HsException(HsException.USER, "x"));
              }
            } catch (Throwable e) {
              errs.add(e);
            }
          };
      Runnable body1 =
          () -> {
            try {
              bar.await();
              for (int i = 0; i < per; i++) {
                s.throwTo(s1, target, new HsException(HsException.USER, "y"));
              }
            } catch (Throwable e) {
              errs.add(e);
            }
          };
      Thread a = new Thread(body0, "r3-throwto-a");
      Thread b = new Thread(body1, "r3-throwto-b");
      a.start();
      b.start();
      try {
        a.join();
        b.join();
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        errs.add(ie);
      }

      int pending = target.pendingAsyncCount();
      int events = -1;
      String evErr = null;
      try {
        events = target.asyncHarness.events().size();
      } catch (NullPointerException npe) {
        evErr = "events() NPE: null slot in shared ArrayList";
      }

      // Foreign path must not enqueue: pending/events stay 0 until owner drain.
      boolean pendingLeak = pending != 0 || (evErr == null && events != 0);

      int inbox;
      synchronized (RtsLock.LOCK) {
        inbox = s.caps.get(2).inbox.size();
      }
      boolean inboxWrong = inbox != 2 * per;

      int dupSeq = 0;
      String pqErr = null;
      int drainedPending = -1;
      int drainedEvents = -1;
      int slots = -1;
      try {
        s.bindCarrier(2);
        try {
          s.caps.get(2).drainInbox();
        } finally {
          s.unbindCarrier(2);
        }
        drainedPending = target.pendingAsyncCount();
        try {
          drainedEvents = target.asyncHarness.events().size();
        } catch (NullPointerException npe) {
          if (evErr == null) {
            evErr = "events() NPE after drain";
          }
        }
        slots =
            drainedPending
                + (target.raised != null ? 1 : 0)
                + (target.deferredAsync != null ? 1 : 0);
        Set<Long> seqs = new HashSet<>();
        try {
          AsyncReq q;
          while ((q = target.pollAsync()) != null) {
            if (!seqs.add(q.seq)) {
              dupSeq++;
            }
          }
          if (target.deferredAsync != null && !seqs.add(target.deferredAsync.seq)) {
            dupSeq++;
          }
        } catch (RuntimeException ex) {
          pqErr = ex.toString();
        }
      } catch (RuntimeException ex) {
        pqErr = "drain: " + ex;
      }

      boolean drainOk =
          evErr == null
              && pqErr == null
              && drainedEvents == 2 * per
              && slots == 2 * per
              && dupSeq == 0;
      if (!drainOk) {
        stats.drainMismatchRounds++;
      }
      if (evErr != null) {
        stats.npeRounds++;
      }
      if (pqErr != null) {
        stats.pqRounds++;
      }
      if (pendingLeak) {
        stats.pendingLeakRounds++;
      }
      if (dupSeq != 0) {
        stats.dupRounds++;
      }

      boolean bad = pendingLeak || inboxWrong || !drainOk || !errs.isEmpty();
      if (bad) {
        stats.badRounds++;
        if (stats.firstBad == null) {
          stats.firstBad =
              "round "
                  + r
                  + ": expectedInbox="
                  + (2 * per)
                  + " inbox="
                  + inbox
                  + " pendingPre="
                  + pending
                  + " eventsPre="
                  + events
                  + " pendingPost="
                  + drainedPending
                  + " eventsPost="
                  + drainedEvents
                  + " slotsPost="
                  + slots
                  + " dupSeq="
                  + dupSeq
                  + " evErr="
                  + evErr
                  + " pqErr="
                  + pqErr
                  + " errs="
                  + (errs.isEmpty() ? "none" : errs.get(0).toString());
        }
      }
    }
    return stats;
  }

  /**
   * OT-2: after a pool loop that uses {@link Scheduler#runCapabilityLoop}, both
   * caps are unbound before settle; a forgetting loop leaves the cap bound and
   * a foreign bind faults loudly.
   */
  private static void ot2PoolLoopUnbindsInFinally() {
    Scheduler s = new Scheduler(2);
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> boom = new AtomicReference<>();
    ExecutorService pool = Executors.newFixedThreadPool(2);
    try {
      for (int cap = 0; cap < 2; cap++) {
        final int c = cap;
        pool.execute(
            () -> {
              try {
                start.await();
                s.runCapabilityLoop(
                    c,
                    () -> {
                      for (int r = 0; r < 20; r++) {
                        s.stepCapability(c);
                      }
                    });
              } catch (Throwable t) {
                boom.compareAndSet(null, t);
              }
            });
      }
      start.countDown();
      pool.shutdown();
      check("OT-2: pool terminated", pool.awaitTermination(30, TimeUnit.SECONDS), "timeout");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("OT-2: interrupted", false, e.toString());
      return;
    }
    check("OT-2: no pool exception", boom.get() == null, String.valueOf(boom.get()));
    check("OT-2: cap0 unbound after loop", s.caps.get(0).carrier == null, "bound");
    check("OT-2: cap1 unbound after loop", s.caps.get(1).carrier == null, "bound");

    // Negative: forget unbind → foreign bind faults.
    Scheduler s2 = new Scheduler(1);
    CountDownLatch bound = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Thread sticky =
        new Thread(
            () -> {
              s2.bindCarrier(0);
              bound.countDown();
              try {
                release.await();
              } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
              }
            },
            "sticky-owner");
    sticky.start();
    try {
      check("OT-2: sticky bound", bound.await(5, TimeUnit.SECONDS), "timeout");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    boolean faulted = false;
    try {
      s2.bindCarrier(0);
    } catch (IllegalStateException e) {
      faulted = e.getMessage() != null && e.getMessage().contains("second carrier");
    }
    release.countDown();
    try {
      sticky.join(5000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("OT-2: foreign bind while sticky faults", faulted, "no second-carrier fault");
  }

  /**
   * O2T-3 (−): take without resume Info faults loudly (no silent ContinueResume).
   */
  private static void o2t3ParkRequiresResumeInfo() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber f = newUnqueued(s, 0);
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                // Deliberately no RETURN_POINT before take.
                return m.take(fiber);
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "no-resume", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "no-resume",
            0,
            0,
            0,
            0);
    boolean threw = false;
    String msg = "";
    try {
      Dispatcher.run(f);
    } catch (IllegalStateException e) {
      threw = true;
      msg = e.getMessage() == null ? "" : e.getMessage();
    }
    check(
        "O2T-3: missing resume faults loudly",
        threw && msg.contains("ResumePoint"),
        "threw=" + threw + " msg=" + msg);
  }

  /**
   * O2T-3 (+): take that parks and resumes re-enters the body's continuation with
   * the value.
   */
  private static void o2t3ParkResumeReentersBody() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    AtomicInteger entries = new AtomicInteger();
    AtomicReference<Object> seen = new AtomicReference<>();
    Fiber taker = s.newFiber(0);
    taker.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                entries.incrementAndGet();
                if (label == 1) {
                  seen.set(fiber.r[0]);
                  fiber.next = Stop.frame(0, 0);
                  return Abi.DONE;
                }
                Info resume =
                    Info.block(this, 1, Abi.RETURN_POINT, "body-resume", 0, 1, 0, 0);
                fiber.next = resume;
                int st = m.take(fiber);
                if (st == Abi.CONTINUE) {
                  seen.set(fiber.r[0]);
                  fiber.next = Stop.frame(0, 0);
                  return Abi.DONE;
                }
                return Abi.BLOCK;
              }

              @Override
              public Info info(int label) {
                return Info.block(
                    this,
                    label,
                    label == 1 ? Abi.RETURN_POINT : Abi.FUNCTION,
                    label == 1 ? "body-resume" : "body",
                    0,
                    label == 1 ? 1 : 0,
                    0,
                    0);
              }
            },
            0,
            Abi.FUNCTION,
            "body",
            0,
            0,
            0,
            0);
    check("O2T-3: first step parks", s.step() && taker.state == FiberState.BLOCKED, "state=" + taker.state);
    Fiber putter = newUnqueued(s, 0);
    putter.r[1] = "REENTER-V";
    putter.next = ContinueResume.frame();
    m.put(putter);
    s.caps.get(0).drainInbox();
    check("O2T-3: woken READY", taker.state == FiberState.READY, "got " + taker.state);
    check("O2T-3: second step DONE", s.step() && taker.state == FiberState.DONE, "state=" + taker.state);
    check(
        "O2T-3: body re-entered with value",
        entries.get() >= 2 && "REENTER-V".equals(seen.get()),
        "entries=" + entries.get() + " seen=" + seen.get());
  }

  /**
   * O2R-10: two capabilities, one carrier each. Park takers first (deterministic),
   * put via unqueued fibers, then concurrent stepCapability. Value conservation
   * equals taker count; no stranded BLOCKED; no carrier exceptions.
   */
  private static void realThreadTwoCapValueConservation() {
    final int takersPerCap = 8;
    Scheduler s = new Scheduler(2);
    List<Fiber> takers = new ArrayList<>();
    List<MVar> slots = new ArrayList<>();
    AtomicInteger delivered = new AtomicInteger();
    for (int i = 0; i < takersPerCap * 2; i++) {
      int cap = i % 2;
      MVar slot = new MVar(s.trace);
      slots.add(slot);
      Fiber f = s.newFiber(cap);
      final MVar mySlot = slot;
      f.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber fiber) {
                  if (label == 1) {
                    if (fiber.r[0] != null) {
                      delivered.incrementAndGet();
                    }
                    fiber.next = Stop.frame(0, 0);
                    return Abi.DONE;
                  }
                  Info resume =
                      Info.block(this, 1, Abi.RETURN_POINT, "taker-resume", 0, 1, 0, 0);
                  fiber.next = resume;
                  int st = mySlot.take(fiber);
                  if (st == Abi.CONTINUE && fiber.r[0] != null) {
                    delivered.incrementAndGet();
                    fiber.next = Stop.frame(0, 0);
                    return Abi.DONE;
                  }
                  if (st == Abi.BLOCK) {
                    return Abi.BLOCK;
                  }
                  fiber.next = Stop.frame(0, 0);
                  return Abi.DONE;
                }

                @Override
                public Info info(int label) {
                  return Info.block(
                      this,
                      label,
                      label == 1 ? Abi.RETURN_POINT : Abi.FUNCTION,
                      label == 1 ? "taker-resume" : "taker",
                      0,
                      label == 1 ? 1 : 0,
                      0,
                      0);
                }
              },
              0,
              Abi.FUNCTION,
              "taker",
              0,
              0,
              0,
              0);
      takers.add(f);
    }

    // Phase 1 (single-threaded): park every taker on its private empty MVar.
    for (Fiber f : takers) {
      int guard = 0;
      while (f.state != FiberState.BLOCKED && f.state != FiberState.DONE) {
        if (!s.stepCapability(f.capId)) {
          break;
        }
        if (++guard > 100) {
          check("O2R-10: park phase stuck", false, "fiber " + f.id + " state=" + f.state);
          return;
        }
      }
      check("O2R-10: taker parked", f.state == FiberState.BLOCKED, "id=" + f.id + " state=" + f.state);
    }
    // O2T-D2 / OT-2: park phase leaves the main thread bound; release before foreign carriers.
    s.unbindCarrier(0);
    s.unbindCarrier(1);

    // Phase 2: one put per slot via unqueued putters (never on runq).
    AtomicInteger puts = new AtomicInteger();
    for (int i = 0; i < takers.size(); i++) {
      Fiber taker = takers.get(i);
      Fiber p = newUnqueued(s, taker.capId);
      p.r[1] = Integer.valueOf(puts.incrementAndGet());
      p.next = ContinueResume.frame();
      int st = slots.get(i).put(p);
      check("O2R-10: put CONTINUE", st == Abi.CONTINUE, "st=" + st);
    }

    // Phase 3: two carriers step concurrently until idle (OT-2: unbind in finally).
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> boom = new AtomicReference<>();
    ExecutorService pool = Executors.newFixedThreadPool(2);
    try {
      for (int cap = 0; cap < 2; cap++) {
        final int c = cap;
        pool.execute(
            () -> {
              try {
                start.await();
                s.runCapabilityLoop(
                    c,
                    () -> {
                      for (int r = 0; r < 200; r++) {
                        if (!s.stepCapability(c)) {
                          s.caps.get(c).drainInbox();
                          if (!s.stepCapability(c)) {
                            Thread.yield();
                          }
                        }
                      }
                    });
              } catch (Throwable t) {
                boom.compareAndSet(null, t);
              }
            });
      }
      start.countDown();
      pool.shutdown();
      check("O2R-10: pool terminated", pool.awaitTermination(60, TimeUnit.SECONDS), "timeout");
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("O2R-10: interrupted", false, e.toString());
      return;
    }
    check("O2R-10: no carrier exception", boom.get() == null, String.valueOf(boom.get()));
    check("O2R-10: cap0 unbound after pool", s.caps.get(0).carrier == null, "still bound");
    check("O2R-10: cap1 unbound after pool", s.caps.get(1).carrier == null, "still bound");

    // Single-threaded settle (caps unbound; bind per settle step via stepCapability loop API).
    s.runCapabilityLoop(
        0,
        () -> {
          for (int i = 0; i < 200; i++) {
            s.caps.get(0).drainInbox();
            if (!s.stepCapability(0)) {
              break;
            }
          }
        });
    s.runCapabilityLoop(
        1,
        () -> {
          for (int i = 0; i < 200; i++) {
            s.caps.get(1).drainInbox();
            if (!s.stepCapability(1)) {
              break;
            }
          }
        });

    Set<Fiber> seen = new HashSet<>();
    int dequeued = 0;
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : List.copyOf(c.runq)) {
          dequeued++;
          if (!seen.add(f)) {
            check("O2R-10: duplicate on runq", false, "fiber " + f.id);
          }
        }
      }
    }
    check(
        "O2R-10: no duplicates",
        seen.size() == dequeued,
        "dequeued=" + dequeued + " distinct=" + seen.size());
    int values = delivered.get();
    check(
        "O2R-10: value conservation",
        values == takers.size() && values == puts.get(),
        "delivered=" + values + " takers=" + takers.size() + " puts=" + puts.get());
    int stranded = 0;
    for (Fiber f : takers) {
      if (f.state == FiberState.BLOCKED) {
        stranded++;
      }
    }
    check("O2R-10: no stranded BLOCKED takers", stranded == 0, "stranded=" + stranded);
    int doneOnRunq = 0;
    synchronized (RtsLock.LOCK) {
      for (Fiber f : takers) {
        if (f.state == FiberState.DONE && s.caps.get(f.capId).runq.contains(f)) {
          doneOnRunq++;
        }
      }
    }
    check("O2R-10: not DONE resurrect", doneOnRunq == 0, "count=" + doneOnRunq);
  }

  /** Task item 8: owner-step phases exist and are package-private. */
  private static void ownerStepPhasesPresent() {
    try {
      var take = Scheduler.class.getDeclaredMethod("takeNext", Capability.class);
      var resume = Scheduler.class.getDeclaredMethod("resumeStm", Fiber.class);
      var runOne = Scheduler.class.getDeclaredMethod("runOne", Capability.class, Fiber.class);
      check("phases: takeNext package", !java.lang.reflect.Modifier.isPublic(take.getModifiers()), "");
      check("phases: resumeStm package", !java.lang.reflect.Modifier.isPublic(resume.getModifiers()), "");
      check("phases: runOne package", !java.lang.reflect.Modifier.isPublic(runOne.getModifiers()), "");
    } catch (NoSuchMethodException e) {
      check("phases: methods present", false, e.toString());
    }
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    AtomicInteger parks = new AtomicInteger();
    f.next = reparkInfoCounting(b, parks, "phase", 1L);
    check("phases: step uses phases", s.step() && parks.get() == 1, "parks=" + parks.get());
  }

  private static void parkTwiceViaStepDrain() {
    Scheduler s = new Scheduler(1);
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    AtomicInteger parks = new AtomicInteger();
    f.next = reparkInfoCounting(b, parks, "f7d1", 10L);
    s.step();
    check("F7D-1r2: parked", f.state == FiberState.BLOCKED && parks.get() == 1, "p=" + parks.get());
    Object token = f.waitToken;
    s.postToOwner(f, new MessageWakeup(f, token));
    f.next = reparkInfoCounting(b, parks, "f7d1b", 11L);
    s.step();
    check("F7D-1r2: woke and ran", parks.get() == 2 && f.state == FiberState.BLOCKED, "p=" + parks.get());
  }

  private static Fiber fiberWith(Scheduler s, Object v) {
    Fiber f = newUnqueued(s, 0);
    f.r[1] = v;
    f.next = ContinueResume.frame();
    return f;
  }

  /** Spawn then dequeue — replaces production {@code newUnqueuedFiber} hook. */
  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    return f;
  }

  private static Info reparkInfo(StubBlocker b, String name) {
    return reparkInfoCounting(b, new AtomicInteger(), name, 1L);
  }

  private static Info reparkInfoCounting(
      StubBlocker b, AtomicInteger parks, String name, long edgeTok) {
    return Info.block(
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            fiber.next = ContinueResume.frame();
            WaitEdge edge =
                new WaitEdge(
                    WaitEdge.Kind.MVAR,
                    WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                    name,
                    fiber,
                    edgeTok);
            Fiber.park(fiber, b, edge);
            parks.incrementAndGet();
            return fiber.state == FiberState.BLOCKED ? Abi.BLOCK : Abi.CONTINUE;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
          }
        },
        0,
        Abi.FUNCTION,
        name,
        0,
        0,
        0,
        0);
  }

  private static final class StubBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }
}
