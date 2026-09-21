// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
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
    o2r8ClearWatchesLeavesBlockedOn();
    o2r11ParkResumeDispatcher();
    waitEpochDeleted();
    shutdownSettlesParked();
    ownerOnlyDrainInStep();
    mutationDrainAtSafePointPinned();
    mutationStaleTokenPinned();
    mutationStepOwnerDrainPinned();
    mutationUnlockCheckLinkBlockedPinned();
    mutationForeignReadyPinned();
    realThreadTwoCapValueConservation();
    ownerStepPhasesPresent();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("ownership-ok " + 22);
  }

  /** O2-1: production wake helpers post; bare ready is not the wake success path. */
  private static void wakeSitesPostToOwner() {
    Scheduler s = new Scheduler(1);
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
    s.ready(blocked);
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
        "D1: lost-wakeup closed (200 races)",
        !lostWakeupStrands(false, 200),
        "stranded taker on FULL MVar");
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
    StubBlocker b = new StubBlocker();
    Fiber f = s.newFiber(0);
    f.next = reparkInfo(b, "o2r4");
    s.caps.get(0).runq.remove(f);
    Dispatcher.run(f);
    check("O2R-4: parked", f.state == FiberState.BLOCKED, "got " + f.state);
    s.ready(f);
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
   * Addition C unlock pin: production re-check CONTINUEs on FULL; enabling
   * {@link MVar#bypassRecheckForMutationPin} parks on FULL (pin goes red).
   */
  private static void mutationUnlockCheckLinkBlockedPinned() {
    // Concurrent races must not strand under production re-check.
    check(
        "mut-unlock: production never strands",
        !lostWakeupStrands(false, 200),
        "stranded under re-check");

    // Deterministic mutant pin: FULL MVar + takeAfterCasMiss.
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber filler = s.newUnqueuedFiber(0);
    filler.r[1] = "seed";
    filler.next = ContinueResume.frame();
    check("mut-unlock: seed put", m.put(filler) == Abi.CONTINUE && m.isFull(), "");

    Fiber prod = s.newUnqueuedFiber(0);
    prod.next = ContinueResume.frame();
    MVar.bypassRecheckForMutationPin = false;
    int stProd = m.takeAfterCasMiss(prod);
    check(
        "mut-unlock: production re-check CONTINUE",
        stProd == Abi.CONTINUE && "seed".equals(prod.r[0]),
        "st=" + stProd + " r0=" + prod.r[0]);

    Fiber refill = s.newUnqueuedFiber(0);
    refill.r[1] = "seed2";
    refill.next = ContinueResume.frame();
    m.put(refill);
    Fiber mutant = s.newUnqueuedFiber(0);
    mutant.next = ContinueResume.frame();
    MVar.bypassRecheckForMutationPin = true;
    try {
      int stMut = m.takeAfterCasMiss(mutant);
      check(
          "mut-unlock: bypass parks on FULL (pin RED if re-check deleted)",
          stMut == Abi.BLOCK && mutant.state == FiberState.BLOCKED && m.isFull(),
          "st=" + stMut + " state=" + mutant.state + " full=" + m.isFull());
    } finally {
      MVar.bypassRecheckForMutationPin = false;
    }
  }

  /**
   * Race EMPTY-take vs put. Returns true if a taker was left BLOCKED on a FULL
   * MVar (lost wakeup).
   */
  private static boolean lostWakeupStrands(boolean bypass, int attempts) {
    MVar.bypassRecheckForMutationPin = bypass;
    try {
      for (int i = 0; i < attempts; i++) {
        Scheduler s = new Scheduler(1);
        MVar m = new MVar(s.trace);
        Fiber taker = s.newUnqueuedFiber(0);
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
          Fiber putter = s.newUnqueuedFiber(0);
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
    } finally {
      MVar.bypassRecheckForMutationPin = false;
    }
  }

  /**
   * Addition C foreign-ready pin: production refuses BLOCKED; enabling
   * {@link Scheduler#mutationReadyEnqueueBlocked} enqueues (pin goes red).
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

    // Mutant pin: old public-ready behaviour enqueues BLOCKED → would go red for
    // the production assertion above; prove the mutant path is live.
    Fiber f2 = s.newFiber(0);
    f2.next = reparkInfo(b, "foreign-ready-mut");
    s.caps.get(0).runq.remove(f2);
    Dispatcher.run(f2);
    Scheduler.mutationReadyEnqueueBlocked = true;
    try {
      s.ready(f2);
      synchronized (RtsLock.LOCK) {
        check(
            "mut-foreign-ready: mutant enqueues BLOCKED (pin RED if refuse deleted)",
            s.caps.get(0).runq.contains(f2),
            "mutant did not enqueue");
      }
    } finally {
      Scheduler.mutationReadyEnqueueBlocked = false;
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(f2);
      }
    }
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

    // Phase 2: one put per slot via unqueued putters (never on runq).
    AtomicInteger puts = new AtomicInteger();
    for (int i = 0; i < takers.size(); i++) {
      Fiber taker = takers.get(i);
      Fiber p = s.newUnqueuedFiber(taker.capId);
      p.r[1] = Integer.valueOf(puts.incrementAndGet());
      p.next = ContinueResume.frame();
      int st = slots.get(i).put(p);
      check("O2R-10: put CONTINUE", st == Abi.CONTINUE, "st=" + st);
    }

    // Phase 3: two carriers step concurrently until idle.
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
                for (int r = 0; r < 200; r++) {
                  if (!s.stepCapability(c)) {
                    s.caps.get(c).drainInbox();
                    if (!s.stepCapability(c)) {
                      Thread.yield();
                    }
                  }
                }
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

    // Single-threaded settle.
    for (int i = 0; i < 200; i++) {
      s.caps.get(0).drainInbox();
      s.caps.get(1).drainInbox();
      boolean a = s.stepCapability(0);
      boolean b = s.stepCapability(1);
      if (!a && !b) {
        break;
      }
    }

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
    Fiber f = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(f);
    }
    f.r[1] = v;
    f.next = ContinueResume.frame();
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
