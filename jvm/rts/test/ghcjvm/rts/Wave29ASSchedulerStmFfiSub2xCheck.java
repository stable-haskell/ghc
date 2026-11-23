// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 29AS standalone check for WO-W29AS: single-capability scheduler
 * handoff fusion, contended STM commit/retry, and the ForeignPtr C-finalizer
 * fast path.
 *
 * <p>Verifies the WO-W29AS targets in pure in-process Java with no
 * wall-clock dependence:
 *
 * <ul>
 *   <li>Scheduler: 1-cap and 4-cap {@code MVar} ping-pong (10,000 hops each),
 *       a 64-fiber {@code MVar} token ring, timer wake ({@code arm} is the
 *       {@code registerDelay} leg, the timer park the {@code threadDelay}
 *       leg) delivered while the run queue is non-empty and again once it is
 *       empty, {@code BlockedIndefinitelyOnMVar} deadlock detection through
 *       the exact-token owner close (plus the stale-token refusal), and async
 *       {@code throwTo} delivered to a fiber blocked in {@code stepCapability}.
 *       The ping-pong runs both without any fast-runtime flags (inbox
 *       fallback) and with {@code ghcjvm.allowUserFfi=true} (fused direct
 *       handoff) with identical hop counts, proving no handoff slot is gated
 *       on {@code fastRuntimeAtInit}.</li>
 *   <li>STM: a 4-thread contended 8-account bank (10,000 transfers, exact sum
 *       conservation), {@code retry} plus wake on a 2-{@code TVar} watch set,
 *       nested {@code orElse} rollback (left writes discarded, right writes
 *       kept), and synchronous-exception abort inside {@code atomically}
 *       (writes discarded).</li>
 *   <li>ForeignPtr finalizers: 1,000 {@code mkNoFinalizer} plus one-C-finalizer
 *       plus explicit-finalize cycles (the {@code foreignptr-finalize}
 *       subvariant shape: allocation, single-finalizer attach, exactly-once
 *       execution, sweep), multi-finalizer newest-first (LIFO) order and
 *       full-list execution, and double-finalize idempotence; plus the
 *       {@code malloc}/{@code free} round trip (including {@code malloc(0)},
 *       silent double-free, silent null free) and the {@code invokeCFinalizer}
 *       null/zero no-op and double-invoke idempotence that guard the cached
 *       per-function-pointer downcall-handle fast path.</li>
 * </ul>
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29ASSchedulerStmFfiSub2xCheck}.
 */
public final class Wave29ASSchedulerStmFfiSub2xCheck {
  private Wave29ASSchedulerStmFfiSub2xCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Fiber unqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
      f.runQueueCap = -1;
    }
    return f;
  }

  private static Fiber parked(Scheduler s, int cap) {
    Fiber f = unqueued(s, cap);
    f.next = ContinueResume.frame();
    return f;
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  private static void drainAll(Scheduler s) {
    for (int i = 0; i < s.caps.size(); i++) {
      s.caps.get(i).drainInbox();
    }
  }

  private static void unbindQuietly(Scheduler s) {
    for (int cap = 0; cap < s.caps.size(); cap++) {
      try {
        s.unbindCarrier(cap);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  private static void assertCapClean(String tag, Scheduler s, int cap) {
    Capability c = s.caps.get(cap);
    check(tag + " runq empty", c.runq.isEmpty(), "runq=" + c.runq.size());
    check(tag + " dispatchingFiber null",
        c.dispatchingFiber == null, "dispatchingFiber=" + c.dispatchingFiber);
    check(tag + " ownerActivityDepth 0",
        c.ownerActivityDepth == 0, "depth=" + c.ownerActivityDepth);
  }

  /**
   * Strict-alternation ping-pong over two fibers/MVars. Works identically
   * through the inbox fallback (no flags) and the fused single-lock direct
   * handoff (fast flags with carrier/dispatch simulation); both legs assert
   * the same hop count, so no runnable fiber is ever hidden behind a
   * flag-gated slot.
   */
  private static int pingPong(Scheduler s, int capA, int capB, int rounds, int seed) {
    Capability a = s.caps.get(capA);
    Capability b = s.caps.get(capB);
    MVar ma = new MVar();
    MVar mb = new MVar();
    Fiber fa = parked(s, capA);
    Fiber fb = parked(s, capB);
    Fiber putter = parked(s, capA);
    Thread self = Thread.currentThread();
    Thread savedA = a.carrier;
    Thread savedB = b.carrier;
    a.carrier = self;
    if (b != a) {
      b.carrier = self;
    }
    try {
      enterRunning(fa);
      if (ma.take(fa) != Abi.BLOCK) {
        check("w29as-pingpong-park-a", false, "state=" + fa.state);
        return -1;
      }
      enterRunning(fb);
      if (mb.take(fb) != Abi.BLOCK) {
        check("w29as-pingpong-park-b", false, "state=" + fb.state);
        return -1;
      }
      enterRunning(putter);
      putter.r[1] = Integer.valueOf(seed);
      a.dispatchingFiber = putter;
      try {
        if (ma.put(putter) != Abi.CONTINUE) {
          check("w29as-pingpong-seed", false, "put failed");
          return -1;
        }
      } finally {
        a.dispatchingFiber = null;
      }
      drainAll(s);
      if (fa.state != FiberState.READY) {
        check("w29as-pingpong-seed-handoff", false, "state=" + fa.state);
        return -1;
      }
      int v = seed;
      for (int k = 0; k < rounds; k++) {
        enterRunning(fa);
        fa.r[1] = Integer.valueOf(v + 1);
        a.dispatchingFiber = fa;
        try {
          if (mb.put(fa) != Abi.CONTINUE) {
            check("w29as-pingpong-a-put", false, "k=" + k);
            return -1;
          }
        } finally {
          a.dispatchingFiber = null;
        }
        drainAll(s);
        enterRunning(fa);
        if (ma.take(fa) != Abi.BLOCK) {
          check("w29as-pingpong-a-retake", false, "k=" + k + " state=" + fa.state);
          return -1;
        }
        enterRunning(fb);
        fb.r[1] = Integer.valueOf(v + 2);
        b.dispatchingFiber = fb;
        try {
          if (ma.put(fb) != Abi.CONTINUE) {
            check("w29as-pingpong-b-put", false, "k=" + k);
            return -1;
          }
        } finally {
          b.dispatchingFiber = null;
        }
        drainAll(s);
        if (k + 1 < rounds) {
          enterRunning(fb);
          if (mb.take(fb) != Abi.BLOCK) {
            check("w29as-pingpong-b-retake", false, "k=" + k + " state=" + fb.state);
            return -1;
          }
        }
        v += 2;
      }
      synchronized (RtsLock.LOCK) {
        a.runq.remove(fa);
        fa.runQueueCap = -1;
        b.runq.remove(fb);
        fb.runQueueCap = -1;
      }
      check("w29as-pingpong-no-waiter-leak", ma.waiters() == 0 && mb.waiters() == 0,
          "waiters=" + ma.waiters() + "/" + mb.waiters());
      boolean inboxQuiet = true;
      for (int i = 0; i < s.caps.size(); i++) {
        Capability c = s.caps.get(i);
        inboxQuiet &= c.inbox.isEmpty() && !c.inboxPending;
      }
      check("w29as-pingpong-no-inbox", inboxQuiet, "inbox traffic retained");
      return v;
    } finally {
      a.dispatchingFiber = null;
      b.dispatchingFiber = null;
      a.carrier = savedA;
      b.carrier = savedB;
    }
  }

  /** 1-capability MVar ping-pong: 10,000 hops without and with fast flags. */
  private static void pingPong1Cap() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      int v = pingPong(s, 0, 0, 10_000, 0);
      check("w29as-pingpong-1cap-10k-value", v == 20_000, "v=" + v);
      check("w29as-pingpong-1cap-idle-step-false", !s.stepCapability(0), "idle stepped");
      assertCapClean("w29as-pingpong-1cap", s, 0);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    RtsSwitchPoints.resetForTests();
    Scheduler fast = new Scheduler(1);
    try {
      int v = pingPong(fast, 0, 0, 10_000, 0);
      check("w29as-pingpong-1cap-fast-10k-value", v == 20_000, "v=" + v);
    } finally {
      unbindQuietly(fast);
      fast.shutdown();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
      RtsSwitchPoints.resetForTests();
    }
  }

  /** 4-capability MVar ping-pong across caps 0 and 2: 10,000 hops. */
  private static void pingPong4Cap() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(4);
    try {
      int v = pingPong(s, 0, 2, 10_000, 0);
      check("w29as-pingpong-4cap-10k-value", v == 20_000, "v=" + v);
      assertCapClean("w29as-pingpong-4cap-0", s, 0);
      assertCapClean("w29as-pingpong-4cap-2", s, 2);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** 64-fiber MVar token ring: every round chains 64 park/wake hops. */
  private static void threadRing64() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      final int n = 64;
      final int rounds = 100;
      MVar[] cells = new MVar[n];
      Fiber[] fibers = new Fiber[n];
      for (int i = 0; i < n; i++) {
        cells[i] = new MVar();
        fibers[i] = parked(s, 0);
      }
      Capability cap = s.caps.get(0);
      Thread self = Thread.currentThread();
      Thread savedCarrier = cap.carrier;
      cap.carrier = self;
      try {
        for (int i = 0; i < n; i++) {
          enterRunning(fibers[i]);
          if (cells[i].take(fibers[i]) != Abi.BLOCK) {
            check("w29as-ring-park", false, "i=" + i + " state=" + fibers[i].state);
            return;
          }
        }
        Fiber putter = parked(s, 0);
        enterRunning(putter);
        putter.r[1] = Long.valueOf(0L);
        cap.dispatchingFiber = putter;
        try {
          if (cells[0].put(putter) != Abi.CONTINUE) {
            check("w29as-ring-seed", false, "put failed");
            return;
          }
        } finally {
          cap.dispatchingFiber = null;
        }
        drainAll(s);
        long[] held = new long[n];
        Object seedHandoff = fibers[0].readHandoffRef(0);
        if (!(seedHandoff instanceof Long)) {
          check("w29as-ring-seed-handoff", false, "handoff=" + seedHandoff);
          return;
        }
        held[0] = (Long) seedHandoff;
        long hops = 0;
        for (int r = 0; r < rounds; r++) {
          for (int i = 0; i < n; i++) {
            int j = (i + 1) % n;
            Fiber f = fibers[i];
            enterRunning(f);
            f.r[1] = Long.valueOf(held[i] + 1);
            cap.dispatchingFiber = f;
            try {
              if (cells[j].put(f) != Abi.CONTINUE) {
                check("w29as-ring-put", false, "r=" + r + " i=" + i);
                return;
              }
            } finally {
              cap.dispatchingFiber = null;
            }
            hops++;
            drainAll(s);
            Object handoff = fibers[j].readHandoffRef(0);
            if (!(handoff instanceof Long)) {
              check("w29as-ring-handoff", false, "r=" + r + " j=" + j);
              return;
            }
            held[j] = (Long) handoff;
            enterRunning(f);
            if (cells[i].take(f) != Abi.BLOCK) {
              check("w29as-ring-retake", false, "r=" + r + " i=" + i);
              return;
            }
          }
        }
        check("w29as-ring-hops", hops == (long) n * rounds, "hops=" + hops);
        check("w29as-ring-token", held[0] == (long) n * rounds, "token=" + held[0]);
        // Re-park the final token holder so the ring settles fully parked.
        Fiber holder = fibers[0];
        enterRunning(holder);
        if (cells[0].take(holder) != Abi.BLOCK) {
          check("w29as-ring-final-park", false, "state=" + holder.state);
          return;
        }
        boolean settled = true;
        for (int i = 0; i < n; i++) {
          settled &= fibers[i].state == FiberState.BLOCKED
              && cells[i].waiters() == 1
              && cells[i].isEmpty();
        }
        check("w29as-ring-settled", settled, "ring did not settle parked");
      } finally {
        cap.dispatchingFiber = null;
        cap.carrier = savedCarrier;
      }
      assertCapClean("w29as-ring", s, 0);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * Timer wake while the run queue is non-empty and again once it is empty.
   * {@code arm} is the {@code registerDelay} leg; the timer park is the
   * {@code threadDelay} leg.
   */
  private static void timerWakeRunqStates() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      List<String> trace = new ArrayList<>();
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, trace);
      s.attachTimers(ts);
      Fiber queued = s.newFiber(0);
      queued.next = ContinueResume.frame();
      Fiber sleeper = s.newFiber(0);
      sleeper.next = ContinueResume.frame();
      WaitEdge edge = ts.arm(sleeper, 50L).edge;
      check("w29as-timer-armed", ts.peekNextDeadline() == 50L, "next=" + ts.peekNextDeadline());
      check("w29as-timer-runq-nonempty",
          !s.caps.get(0).runq.isEmpty() && sleeper.state == FiberState.BLOCKED,
          "runq empty or sleeper=" + sleeper.state);
      ts.advanceVirtual(49L);
      check("w29as-timer-not-due", edge.state() == WaitEdge.State.BLOCKED, "edge=" + edge.state());
      ts.advanceVirtual(1L);
      check("w29as-timer-edge-awake", edge.state() == WaitEdge.State.AWAKE, "edge=" + edge.state());
      drainAll(s);
      check("w29as-timer-wake-nonempty-runq",
          sleeper.state == FiberState.READY && s.caps.get(0).runq.contains(sleeper),
          "sleeper=" + sleeper.state);
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(queued);
        queued.runQueueCap = -1;
        s.caps.get(0).runq.remove(sleeper);
        sleeper.runQueueCap = -1;
      }
      check("w29as-timer-runq-empty", s.caps.get(0).runq.isEmpty(), "runq not empty");
      Fiber sleeper2 = s.newFiber(0);
      sleeper2.next = ContinueResume.frame();
      WaitEdge edge2 = ts.arm(sleeper2, 10L).edge;
      ts.advanceVirtual(10L);
      check("w29as-timer-edge2-awake", edge2.state() == WaitEdge.State.AWAKE,
          "edge=" + edge2.state());
      drainAll(s);
      check("w29as-timer-wake-empty-runq",
          sleeper2.state == FiberState.READY && s.caps.get(0).runq.contains(sleeper2),
          "sleeper2=" + sleeper2.state);
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(sleeper2);
        sleeper2.runQueueCap = -1;
      }
      assertCapClean("w29as-timer", s, 0);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * {@code BlockedIndefinitelyOnMVar} deadlock detection through the
   * exact-token owner close, plus the stale-token refusal that keeps a
   * superseded wait parked.
   */
  private static void deadlockDetection() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      Fiber t = parked(s, 0);
      MVar mv = new MVar();
      enterRunning(t);
      check("w29as-deadlock-parked", mv.take(t) == Abi.BLOCK, "state=" + t.state);
      Object token = t.waitToken;
      int staleBefore = s.staleWakeRefused;
      s.postToOwner(t, new MessageBlockedIndefinitely(
          t, new HsException(HsException.USER, RtsExceptions.blockedIndefinitelyOnMVar()), token));
      drainAll(s);
      check("w29as-deadlock-exact-close",
          t.state == FiberState.READY && t.hasPendingAsync()
              && s.caps.get(0).runq.contains(t),
          "state=" + t.state);
      Fiber u = parked(s, 0);
      enterRunning(u);
      check("w29as-deadlock-parked2", mv.take(u) == Abi.BLOCK, "state=" + u.state);
      s.postToOwner(u, new MessageBlockedIndefinitely(u,
          new HsException(HsException.USER, RtsExceptions.blockedIndefinitelyOnMVar()),
          new Object()));
      drainAll(s);
      check("w29as-deadlock-stale-refused",
          u.state == FiberState.BLOCKED && s.staleWakeRefused == staleBefore + 1,
          "state=" + u.state);
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(t);
        t.runQueueCap = -1;
      }
      assertCapClean("w29as-deadlock", s, 0);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Async-delivery handler: records the payload, then completes. */
  private static final class KillSeen extends Code {
    final AtomicReference<String> seen;
    Info self;

    KillSeen(AtomicReference<String> seen) {
      this.seen = seen;
    }

    @Override
    public int run(int label, Fiber f) {
      if (f.r[0] instanceof String s) {
        seen.set(s);
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Async {@code throwTo} delivered to a fiber blocked in step. */
  private static void asyncThrowToInStep() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar();
      AtomicReference<String> seen = new AtomicReference<>();
      KillSeen handler = new KillSeen(seen);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "w29as-tt", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.UNMASKED);
      t.mask = Abi.UNMASKED;
      t.next = ContinueResume.frame();
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(t);
        t.runQueueCap = -1;
      }
      check("w29as-throwto-parked",
          m.take(t) == Abi.BLOCK && t.state == FiberState.BLOCKED, "state=" + t.state);
      Fiber snd = unqueued(s, 0);
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "w29as-kill"));
      check("w29as-throwto-delivered", "delivered".equals(ack), "ack=" + ack);
      for (int i = 0; i < 20 && t.state != FiberState.DONE; i++) {
        s.stepCapability(0);
      }
      check("w29as-throwto-handler", "w29as-kill".equals(seen.get()), "seen=" + seen.get());
      check("w29as-throwto-done-faultfree",
          t.state == FiberState.DONE && t.faultMessage() == null,
          "state=" + t.state + " fault=" + t.faultMessage());
      check("w29as-throwto-mvar-empty", m.isEmpty(), "full=" + m.isFull());
      assertCapClean("w29as-throwto", s, 0);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** 4-thread contended 8-account bank: 10,000 transfers, exact conservation. */
  private static void stmBank() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    final int accounts = 8;
    final long initial = 1_000L;
    final TVar[] bank = new TVar[accounts];
    for (int i = 0; i < accounts; i++) {
      bank[i] = new TVar(Long.valueOf(initial), StmTxn.NO_TRACE);
    }
    final int threads = 4;
    final int transfersPerThread = 2_500;
    final AtomicLong committed = new AtomicLong();
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] workers = new Thread[threads];
    for (int w = 0; w < threads; w++) {
      final int me = w;
      workers[w] = new Thread(() -> {
        try {
          Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
          for (int k = 0; k < transfersPerThread; k++) {
            final int src = (me + k) % accounts;
            final int dst = (me + k + 3) % accounts;
            for (int attempt = 0; ; attempt++) {
              fiber.fuel = Abi.DEFAULT_FUEL;
              StmTxn.Outcome out = Stm.atomically(fiber, StmTxn.NO_TRACE, txn -> {
                long a = (Long) txn.read(bank[src]);
                long b = (Long) txn.read(bank[dst]);
                if (a > 0) {
                  txn.write(bank[src], Long.valueOf(a - 1));
                  txn.write(bank[dst], Long.valueOf(b + 1));
                }
              });
              if (out == StmTxn.Outcome.COMMITTED) {
                committed.incrementAndGet();
                break;
              }
              if (out != StmTxn.Outcome.ABORTED || attempt > 10_000) {
                throw new IllegalStateException("bank transfer did not commit: " + out);
              }
              Thread.onSpinWait();
            }
          }
        } catch (Throwable e) {
          failure.compareAndSet(null, e);
        }
      });
      workers[w].setDaemon(true);
    }
    for (Thread worker : workers) {
      worker.start();
    }
    boolean joined = true;
    for (Thread worker : workers) {
      try {
        worker.join(120_000);
        if (worker.isAlive()) {
          joined = false;
        }
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        joined = false;
      }
    }
    check("w29as-bank-joined", joined && failure.get() == null,
        String.valueOf(failure.get()));
    check("w29as-bank-committed",
        committed.get() == (long) threads * transfersPerThread,
        "committed=" + committed.get());
    long sum = 0;
    boolean nonNegative = true;
    for (int i = 0; i < accounts; i++) {
      long v = (Long) Stm.readTVarIO(bank[i]);
      sum += v;
      nonNegative &= v >= 0;
    }
    check("w29as-bank-conservation", sum == (long) accounts * initial, "sum=" + sum);
    check("w29as-bank-nonnegative", nonNegative, "an account went negative");
    RtsSwitchPoints.resetForTests();
  }

  /** {@code retry} plus wake on a 2-TVar watch set, then resume and commit. */
  private static void stmRetryWake() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      TVar tx = new TVar(Long.valueOf(0L), StmTxn.NO_TRACE);
      TVar ty = new TVar(Long.valueOf(0L), StmTxn.NO_TRACE);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(a);
        a.runQueueCap = -1;
      }
      StmTxn.Outcome parked = Stm.atomically(a, StmTxn.NO_TRACE, txn -> {
        long x = (Long) txn.read(tx);
        txn.read(ty);
        if (x == 0L) {
          Stm.retry();
        }
      });
      check("w29as-retry-parked",
          parked == StmTxn.Outcome.RETRY && a.state == FiberState.BLOCKED,
          "out=" + parked + " state=" + a.state);
      Fiber b = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      StmTxn.Outcome wrote = Stm.atomically(b, StmTxn.NO_TRACE, txn -> {
        txn.read(tx);
        txn.write(tx, Long.valueOf(1L));
      });
      check("w29as-retry-writer-committed", wrote == StmTxn.Outcome.COMMITTED, "out=" + wrote);
      drainAll(s);
      check("w29as-retry-woken",
          a.state == FiberState.READY && s.caps.get(0).runq.contains(a),
          "state=" + a.state);
      StmTxn.Outcome resumed = Stm.resumeIfPending(a);
      check("w29as-retry-resumed", resumed == StmTxn.Outcome.COMMITTED, "out=" + resumed);
      check("w29as-retry-value", ((Long) Stm.readTVarIO(tx)).longValue() == 1L,
          "x=" + Stm.readTVarIO(tx));
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(a);
        a.runQueueCap = -1;
      }
      assertCapClean("w29as-retry", s, 0);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Nested {@code orElse} rollback: left writes discarded, right writes kept. */
  private static void stmOrElseRollback() {
    RtsSwitchPoints.resetForTests();
    try {
      TVar ta = new TVar("a0", StmTxn.NO_TRACE);
      TVar tb = new TVar("b0", StmTxn.NO_TRACE);
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      StmTxn.Outcome out = Stm.orElse(fiber, StmTxn.NO_TRACE,
          left -> {
            left.read(ta);
            left.write(tb, "left");
            Stm.retry();
          },
          right -> right.write(tb, "right"));
      check("w29as-orelse-committed", out == StmTxn.Outcome.COMMITTED, "out=" + out);
      check("w29as-orelse-right-kept", "right".equals(Stm.readTVarIO(tb)),
          "tb=" + Stm.readTVarIO(tb));
      check("w29as-orelse-left-clean", "a0".equals(Stm.readTVarIO(ta)),
          "ta=" + Stm.readTVarIO(ta));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Synchronous exception inside {@code atomically} aborts with no writes. */
  private static void stmExceptionAbort() {
    RtsSwitchPoints.resetForTests();
    try {
      TVar ta = new TVar("keep", StmTxn.NO_TRACE);
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      boolean escaped = false;
      try {
        Stm.atomically(fiber, StmTxn.NO_TRACE, txn -> {
          txn.read(ta);
          txn.write(ta, "boom");
          throw new IllegalStateException("w29as-abort");
        });
      } catch (IllegalStateException expected) {
        escaped = "w29as-abort".equals(expected.getMessage());
      }
      check("w29as-abort-escaped", escaped, "exception did not propagate");
      check("w29as-abort-discarded", "keep".equals(Stm.readTVarIO(ta)),
          "ta=" + Stm.readTVarIO(ta));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("Wave29AS.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Fiber bareFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /**
   * ForeignPtr finalizer lifecycle: 1,000 allocate plus attach plus explicit
   * finalize cycles (the {@code foreignptr-finalize} subvariant shape),
   * multi-finalizer newest-first (LIFO) order with full-list execution,
   * double-finalize idempotence, the {@code malloc}/{@code free} round trip,
   * and the cached downcall-handle no-op guards.
   */
  private static void mallocFinalize() {
    Weak.resetForTest();
    try {
      Addr release = LibdwDisabled.poolReleaseAddress();
      Addr free = LibdwDisabled.backtraceFreeAddress();
      boolean roundsOk = true;
      for (int k = 0; k < 1_000; k++) {
        Fiber f = bareFiber();
        if (Weak.mkNoFinalizer(f, box("k"), box("v")) != Abi.RETURN
            || !(f.r[0] instanceof Weak)) {
          roundsOk = false;
          break;
        }
        Weak w = (Weak) f.r[0];
        if (Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w) != Abi.RETURN
            || w.cFinalizerCount() != 1) {
          roundsOk = false;
          break;
        }
        if (Weak.finalizeExplicit(f, w) != Abi.RETURN || f.w[0] != 0
            || f.r[0] != Weak.DUMMY || Weak.registrySize() != 0) {
          roundsOk = false;
          break;
        }
        if (Weak.finalizeExplicit(f, w) != Abi.RETURN || f.w[0] != 0
            || f.r[0] != Weak.DUMMY) {
          roundsOk = false;
          break;
        }
      }
      check("w29as-finalize-1000-rounds", roundsOk, "round failed");
      check("w29as-finalize-registry-swept", Weak.registrySize() == 0,
          "size=" + Weak.registrySize());
      Fiber g = bareFiber();
      check("w29as-finalize-mk",
          Weak.mkNoFinalizer(g, box("k2"), box("v2")) == Abi.RETURN
              && g.r[0] instanceof Weak,
          "mkNoFinalizer refused");
      Weak w2 = (Weak) g.r[0];
      Weak.addC(g, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w2);
      Weak.addC(g, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w2);
      Weak.addC(g, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w2);
      List<Weak.CFinalizer> peek = Weak.peekCFinalizers(w2);
      check("w29as-finalize-lifo-order",
          peek.size() == 3 && peek.get(0).fp == release && peek.get(1).fp == free
              && peek.get(2).fp == release,
          "size=" + peek.size());
      boolean ranAll = true;
      try {
        Weak.runCFinalizers(peek);
      } catch (Throwable e) {
        ranAll = false;
      }
      check("w29as-finalize-run-all", ranAll, "runCFinalizers threw");
      check("w29as-finalize-multi-swept",
          Weak.finalizeExplicit(g, w2) == Abi.RETURN && g.w[0] == 0
              && g.r[0] == Weak.DUMMY && Weak.registrySize() == 0,
          "w0=" + g.w[0]);
      boolean allocOk = true;
      long[] sizes = {0L, 1L, 8L, 64L, 4_096L};
      for (int k = 0; k < 1_000; k++) {
        Addr p = MallocOps.malloc(sizes[k % sizes.length]);
        if (p == null) {
          allocOk = false;
          break;
        }
        MallocOps.free(p);
        if (k % 100 == 0) {
          MallocOps.free(p);
        }
      }
      check("w29as-malloc-1000-cycles", allocOk, "round failed");
      boolean nullsOk = true;
      try {
        MallocOps.free(null);
        MallocOps.free(Addr.nullAddr());
        MallocOps.invokeCFinalizer(null, Addr.nullAddr(), 0L, Addr.nullAddr());
        MallocOps.invokeCFinalizer(Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nullAddr());
        MallocOps.invokeCFinalizer(null, Addr.nullAddr(), 0L, Addr.nullAddr());
      } catch (Throwable e) {
        nullsOk = false;
      }
      check("w29as-finalize-noop-idempotent", nullsOk, "no-op path threw");
    } finally {
      Weak.resetForTest();
    }
  }

  public static void main(String[] args) {
    pingPong1Cap();
    pingPong4Cap();
    threadRing64();
    timerWakeRunqStates();
    deadlockDetection();
    asyncThrowToInStep();
    stmBank();
    stmRetryWake();
    stmOrElseRollback();
    stmExceptionAbort();
    mallocFinalize();
    System.out.println(
        "Wave29ASSchedulerStmFfiSub2xCheck: " + checks + " passed, " + failures + " failed");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
