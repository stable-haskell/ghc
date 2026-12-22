// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 scheduler direct-handoff + C2/Graal budget check (P0
 * {@code perf-parity-100pct}, {@code mvar-pingpong} / {@code thread-ring} /
 * {@code stm-contended-bank} scheduler loops).
 *
 * <p>Slice under test (only {@code Scheduler.java} changes, plus this
 * check):
 *
 * <ul>
 *   <li>Note [B3 Direct Handoff Slot]: the single-fiber stash for the
 *   single-capability ping-pong shape. The fused {@link
 *   Scheduler#postHandoffWakeLocked} bypass stashes the woken fiber when
 *   the run queue is empty instead of the {@code runq.addLast} /
 *   {@code pollFirst} round-trip; {@link Scheduler#takeNext}, {@link
 *   Scheduler#tryBeginFastDispatch}, and {@link
 *   Scheduler#tryChainNextLocked} consume it first. Slot membership is
 *   queue membership at the {@code enqueueLocked} / {@code dequeueLocked}
 *   choke points, and every occupancy probe (batch entry, slow entry,
 *   idle, shutdown) observes it (See Note [B3 Handoff Visibility]).
 *   Strict FIFO holds: the slot fills only on an empty queue and is
 *   consumed before it, so the stashed fiber is logically enqueued
 *   first — no sibling can starve.
 *   <li>Wave B3 budget outlines: the {@link Scheduler#stepCapability}
 *   slow body ({@code stepCapabilitySlow} + {@code stepCapabilityServe},
 *   shared with {@code step()}), and the {@link
 *   Scheduler#finishFastDispatchSlow} terminal halves ({@code
 *   finishPrepublishTerminal} + {@code finishTerminalArms}), so every
 *   hot dispatch/handoff method stays under HotSpot C2 {@code
 *   FreqInlineSize} (325 B) with {@code runFastDispatchBatch} inside its
 *   300 B chain budget.
 * </ul>
 *
 * <p>All legs use synthetic integers, fixed seeds, and small fixed
 * counts; no benchmark, symbol, or workload names appear on these paths
 * (INV-QUAL-006). Fairness, throwTo delivery/masking, bounded
 * quantum/fuel preemption, deadlock detection, traced/strict-mode
 * parity, and {@code -Xverify:all} hold exactly as before
 * (INV-RTS-001/002/004, INV-STACK-001..005); no new flags.
 *
 * <p>The slot engages only in the fused production regime (construction
 * with {@code ghcjvm.fastRuntime=true}, the same profile flag that
 * selects the fused batch chain), so slow-stepped and traced harnesses
 * keep the full run queue; the slot legs therefore build their
 * schedulers under {@code beginFastFlags} (mirroring {@code
 * Wave29AQSingleCapMVarFastPathCheck#blockingPingPong}). Every other
 * leg runs in the ambient mode, pinning traced/strict-mode parity.
 *
 * <p>Regression (fails before the slice, verified by stashing {@code
 * Scheduler.java} and rebuilding): {@code b3-slot-field-present} (no such
 * field), {@code b3-slot-stash} (woken fiber lands in {@code runq}, slot
 * stays empty), {@code b3-slot-consume} / {@code b3-slot-fifo} /
 * {@code b3-slot-faulted-fallback} (queue-only shapes), and the {@code
 * b3-budget-*} legs for the outlined entries ({@code stepCapability},
 * {@code stepCapabilitySlow}, {@code stepCapabilityServe}, {@code
 * finishFastDispatchSlow}). The value/fairness/STM legs fail on any
 * handoff loss, reorder, or starvation with or without the slice.
 *
 * <p>Positive (+): single-capability yield round-robin order, multi-cap
 * inbox wake, yield/block/unblock cycles, throwTo cancel on queued and
 * on MVar-blocked fibers.
 *
 * <p>Negative (-): null fiber/message invariants, target-mismatch and
 * bad-capability refusal, unbound/DONE/BLOCKED ready refusal, park
 * without a resume point, stale-token wake no-op (counted), shutdown
 * slot clear, and empty-step fail-closed.
 *
 * <p>Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero. Tally: {@code
 * perf-scheduler-handoff-b3-cases ok}.
 */
public final class PerfSchedulerHandoffB3Check {
  private PerfSchedulerHandoffB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  // ---------------------------------------------------------- scaffolding

  /** Read the stashed handoff fiber (null when the slot is empty). */
  private static Fiber handoffSlot(Scheduler s) {
    try {
      Field f = Scheduler.class.getDeclaredField("directHandoff");
      f.setAccessible(true);
      return (Fiber) f.get(s);
    } catch (NoSuchFieldException e) {
      return null;
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  private static boolean hasHandoffField() {
    try {
      Scheduler.class.getDeclaredField("directHandoff");
      return true;
    } catch (NoSuchFieldException e) {
      return false;
    }
  }

  /**
   * Enable the fused production regime for the calling leg: both flags
   * sampled at {@code Scheduler} construction ({@code fastRuntimeAtInit}
   * opens the direct-handoff slot and the fused batch chain), so the
   * slot legs exercise exactly the production shape. Restores the
   * previous settings with {@link #endFastFlags}. Mirrors the flag
   * juggling in {@code
   * Wave29AQSingleCapMVarFastPathCheck#blockingPingPong}.
   */
  private static String[] beginFastFlags() {
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    System.setProperty("ghcjvm.fastRuntime", "true");
    return new String[] {prevFfi, prevFast};
  }

  private static void endFastFlags(String[] prev) {
    if (prev[0] == null) {
      System.clearProperty("ghcjvm.allowUserFfi");
    } else {
      System.setProperty("ghcjvm.allowUserFfi", prev[0]);
    }
    if (prev[1] == null) {
      System.clearProperty("ghcjvm.fastRuntime");
    } else {
      System.setProperty("ghcjvm.fastRuntime", prev[1]);
    }
  }

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;

    Pump(int caps) {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(caps);
      sched.bindCarrier(0);
      cap = sched.caps.get(0);
    }

    @Override
    public void close() {
      try {
        cap.dispatchingFiber = null;
        try {
          sched.unbindCarrier(0);
        } catch (RuntimeException ignored) {
          // Already unbound.
        }
        sched.shutdown();
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  private static Fiber mounted(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    f.next = ContinueResume.frame();
    f.mountedCap = s.caps.get(cap);
    return f;
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      for (Fiber f : s.caps.get(cap).runq) {
        f.runQueueCap = -1;
      }
      s.caps.get(cap).runq.clear();
    }
  }

  // ---------------------------------------------------------- regression

  private static void slotFieldPresent() {
    check("slot-field-present", hasHandoffField(), "no directHandoff field");
    if (hasHandoffField()) {
      try {
        Field f = Scheduler.class.getDeclaredField("directHandoff");
        check("slot-field-type", f.getType() == Fiber.class,
            "type=" + f.getType());
      } catch (NoSuchFieldException e) {
        check("slot-field-type", false, "lost under race");
      }
    }
  }

  /**
   * Strict-alternation ping-pong driven by direct calls: the
   * carrier/dispatch record simulates in-dispatch execution so the
   * hand-off wake applies through the fused single-lock section.
   */
  private static int pingPong(Scheduler s, int rounds, int seed) {
    Capability cap = s.caps.get(0);
    MVar ma = new MVar();
    MVar mb = new MVar();
    Fiber a = mounted(s, 0);
    Fiber b = mounted(s, 0);
    Fiber seedF = mounted(s, 0);
    clearRunq(s, 0);
    Thread self = Thread.currentThread();
    Thread savedCarrier = cap.carrier;
    cap.carrier = self;
    try {
      enterRunning(a);
      if (ma.take(a) != Abi.BLOCK) {
        check("pingpong-park-a", false, "state=" + a.state);
        return -1;
      }
      enterRunning(b);
      if (mb.take(b) != Abi.BLOCK) {
        check("pingpong-park-b", false, "state=" + b.state);
        return -1;
      }
      enterRunning(seedF);
      seedF.r[1] = Integer.valueOf(seed);
      cap.dispatchingFiber = seedF;
      try {
        if (ma.put(seedF) != Abi.CONTINUE) {
          check("pingpong-seed", false, "put failed");
          return -1;
        }
      } finally {
        cap.dispatchingFiber = null;
      }
      cap.drainInbox();
      if (a.state != FiberState.READY) {
        check("pingpong-seed-handoff", false, "state=" + a.state);
        return -1;
      }
      int v = seed;
      for (int k = 0; k < rounds; k++) {
        enterRunning(a);
        a.r[1] = Integer.valueOf(v + 1);
        cap.dispatchingFiber = a;
        try {
          if (mb.put(a) != Abi.CONTINUE) {
            check("pingpong-a-put", false, "k=" + k);
            return -1;
          }
        } finally {
          cap.dispatchingFiber = null;
        }
        cap.drainInbox();
        enterRunning(a);
        if (ma.take(a) != Abi.BLOCK) {
          check("pingpong-a-retake", false, "k=" + k + " state=" + a.state);
          return -1;
        }
        enterRunning(b);
        b.r[1] = Integer.valueOf(v + 2);
        cap.dispatchingFiber = b;
        try {
          if (ma.put(b) != Abi.CONTINUE) {
            check("pingpong-b-put", false, "k=" + k);
            return -1;
          }
        } finally {
          cap.dispatchingFiber = null;
        }
        cap.drainInbox();
        if (k + 1 < rounds) {
          enterRunning(b);
          if (mb.take(b) != Abi.BLOCK) {
            check("pingpong-b-retake", false, "k=" + k + " state=" + b.state);
            return -1;
          }
        }
        v += 2;
      }
      if (ma.waiters() != 0 || mb.waiters() != 0) {
        check("pingpong-no-waiter-leak", false,
            "waiters=" + ma.waiters() + "/" + mb.waiters());
        return -1;
      }
      // Final handoffs rest with the peers: a holds v (b's last put into
      // ma woke a last, and a put nothing after), while b holds no r[0]
      // residue (every completed put runs consumePut, which clears the
      // putter's handoff lanes: a VOID put has no r[0] result). Exact
      // per-hop value conservation across the whole run.
      boolean aValue = Integer.valueOf(v).equals(a.r[0]);
      check("pingpong-a-value", aValue, "r0=" + a.r[0] + " v=" + v);
      if (!aValue) {
        return -1;
      }
      boolean bClean = b.r[0] == null;
      check("pingpong-b-no-residue", bClean, "r0=" + b.r[0]);
      if (!bClean) {
        return -1;
      }
      // Neither peer is stranded: a rests READY on its last wake, b rests
      // in a runnable state (RUNNING here is the harness's own
      // enterRunning marker from its final put — it never re-parked, so
      // nothing BLOCKED or DONE remains).
      boolean stranded = a.state != FiberState.READY
          || (b.state != FiberState.READY && b.state != FiberState.RUNNING);
      check("pingpong-final-ready", !stranded,
          "A=" + a.state + " B=" + b.state);
      if (stranded) {
        return -1;
      }
      return v;
    } finally {
      cap.dispatchingFiber = null;
      cap.carrier = savedCarrier;
    }
  }

  private static void pingPongValue() {
    String[] ff = beginFastFlags();
    try (Pump p = new Pump(1)) {
      int v = pingPong(p.sched, 5_000, 0);
      check("pingpong-value", v == 10_000, "v=" + v);
    } finally {
      endFastFlags(ff);
    }
  }

  private static void slotStashAndConsume() {
    String[] ff = beginFastFlags();
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      Capability cap = p.cap;
      MVar ma = new MVar();
      Fiber a = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(a);
      boolean parked = ma.take(a) == Abi.BLOCK;
      check("slot-park", parked, "state=" + a.state);
      if (!parked) {
        return;
      }
      Fiber waker = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(waker);
      waker.r[1] = Integer.valueOf(7);
      Thread self = Thread.currentThread();
      Thread savedCarrier = cap.carrier;
      cap.carrier = self;
      try {
        cap.dispatchingFiber = waker;
        try {
          if (ma.put(waker) != Abi.CONTINUE) {
            check("slot-wake-put", false, "put failed");
            return;
          }
        } finally {
          cap.dispatchingFiber = null;
        }
      } finally {
        cap.carrier = savedCarrier;
      }
      check("slot-wake-ready", a.state == FiberState.READY, "state=" + a.state);
      check("slot-stash", handoffSlot(s) == a, "slot=" + handoffSlot(s));
      synchronized (RtsLock.LOCK) {
        check("slot-runq-empty", cap.runq.isEmpty(), "runq=" + cap.runq.size());
      }
      check("slot-inbox-empty", cap.inbox.isEmpty() && !cap.inboxPending,
          "inboxPending=" + cap.inboxPending);
      Fiber got;
      synchronized (RtsLock.LOCK) {
        got = s.takeNext(cap);
      }
      check("slot-consume", got == a, "got=" + (got == null ? "null" : got.id));
      check("slot-cleared", handoffSlot(s) == null, "slot retained");
    } finally {
      endFastFlags(ff);
    }
  }

  private static void slotFifoBehind() {
    String[] ff = beginFastFlags();
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      Capability cap = p.cap;
      MVar ma = new MVar();
      Fiber a = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(a);
      if (ma.take(a) != Abi.BLOCK) {
        check("fifo-park", false, "state=" + a.state);
        return;
      }
      Fiber waker = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(waker);
      waker.r[1] = Integer.valueOf(1);
      Thread self = Thread.currentThread();
      Thread savedCarrier = cap.carrier;
      cap.carrier = self;
      try {
        cap.dispatchingFiber = waker;
        try {
          ma.put(waker);
        } finally {
          cap.dispatchingFiber = null;
        }
      } finally {
        cap.carrier = savedCarrier;
      }
      if (handoffSlot(s) != a) {
        check("fifo-stashed", false, "slot=" + handoffSlot(s));
        return;
      }
      // A later arrival queues behind the stashed fiber (strict FIFO).
      Fiber b = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(b);
      boolean queued;
      synchronized (RtsLock.LOCK) {
        queued = s.ready(b);
      }
      check("fifo-behind-queued", queued, "ready refused");
      Fiber first;
      Fiber second;
      synchronized (RtsLock.LOCK) {
        first = s.takeNext(cap);
        second = s.takeNext(cap);
      }
      check("fifo-order", first == a && second == b,
          "first=" + (first == null ? "null" : first.id)
              + " second=" + (second == null ? "null" : second.id));
      check("fifo-cleared", handoffSlot(s) == null, "slot retained");
    } finally {
      endFastFlags(ff);
    }
  }

  private static void slotFaultedFallback() {
    String[] ff = beginFastFlags();
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      Capability cap = p.cap;
      MVar ma = new MVar();
      Fiber a = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(a);
      if (ma.take(a) != Abi.BLOCK) {
        check("faulted-park", false, "state=" + a.state);
        return;
      }
      Fiber waker = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(waker);
      waker.r[1] = Integer.valueOf(3);
      Thread self = Thread.currentThread();
      Thread savedCarrier = cap.carrier;
      cap.carrier = self;
      try {
        cap.dispatchingFiber = waker;
        try {
          ma.put(waker);
        } finally {
          cap.dispatchingFiber = null;
        }
      } finally {
        cap.carrier = savedCarrier;
      }
      if (handoffSlot(s) != a) {
        check("faulted-stashed", false, "slot=" + handoffSlot(s));
        return;
      }
      a.fault("b3-faulted-fallback");
      Thread savedCarrier2 = cap.carrier;
      cap.carrier = self;
      Fiber fast;
      try {
        Method begin = Scheduler.class.getDeclaredMethod(
            "tryBeginFastDispatch", Capability.class);
        begin.setAccessible(true);
        fast = (Fiber) begin.invoke(s, cap);
      } catch (ReflectiveOperationException e) {
        throw new IllegalStateException(e);
      } finally {
        cap.carrier = savedCarrier2;
      }
      check("faulted-fast-refuses", fast == null, "dispatched faulted fiber");
      Fiber slow;
      synchronized (RtsLock.LOCK) {
        slow = s.takeNext(cap);
      }
      check("faulted-slow-serves", slow == a, "slow=" + (slow == null ? "null" : slow.id));
      check("faulted-slot-cleared", handoffSlot(s) == null, "slot retained");
    } finally {
      endFastFlags(ff);
    }
  }

  /** End-to-end two-fiber handoff through the real dispatch loop. */
  private static final class B3Pinger extends Code implements ResumePoint {
    final MVar in;
    final MVar out;
    int remaining;
    boolean takePhase = true;
    boolean inFlight;
    final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "b3-pinger", 0, 0, 0, 0);

    B3Pinger(MVar in, MVar out, int rounds) {
      this.in = in;
      this.out = out;
      this.remaining = rounds;
    }

    @Override
    public Info info() {
      return frame;
    }

    @Override
    public Info info(int label) {
      return frame;
    }

    @Override
    public int run(int label, Fiber f) {
      while (remaining > 0) {
        if (takePhase) {
          if (!(inFlight && f.blockedOn == null)) {
            // A parked take now resumes through MVarPutResume to consume
            // the handoff recovery record. Its RETURN needs the caller on
            // the explicit stack, just as for a generated takeMVar# call.
            if (!f.reserve(0, 1)) {
              return f.reserveFailed();
            }
            f.pushContinuation(frame);
            int st = in.take(f);
            if (st == Abi.BLOCK) {
              inFlight = true;
              return Abi.BLOCK;
            }
            if (st != Abi.CONTINUE) {
              f.popFrame(frame);
              return st;
            }
          }
          // RETURN selects the continuation. The callee pops its own frame
          // on both the immediate path and the resumed path.
          f.popFrame(frame);
          inFlight = false;
          takePhase = false;
        }
        f.r[1] = f.r[0];
        if (!(inFlight && f.blockedOn == null)) {
          int st = out.put(f);
          if (st == Abi.BLOCK) {
            inFlight = true;
            return Abi.BLOCK;
          }
          if (st != Abi.CONTINUE) {
            return st;
          }
        }
        inFlight = false;
        takePhase = true;
        f.r[0] = null;
        f.r[1] = null;
        remaining--;
      }
      return Abi.DONE;
    }
  }

  private static void pingPongEndToEnd() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      MVar mA = new MVar();
      MVar mB = new MVar();
      Object token = Integer.valueOf(4242);
      Fiber seed = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      seed.r[1] = token;
      if (mA.put(seed) != Abi.CONTINUE) {
        check("e2e-seed", false, "seed put failed");
        return;
      }
      int rounds = 2_000;
      Fiber fa = s.newFiber(0);
      B3Pinger pa = new B3Pinger(mA, mB, rounds);
      fa.next = pa.info();
      Fiber fb = s.newFiber(0);
      B3Pinger pb = new B3Pinger(mB, mA, rounds);
      fb.next = pb.info();
      if (!s.handshake()) {
        check("e2e-handshake", false, "handshake refused");
        return;
      }
      s.runUntilIdle();
      check("e2e-a-done", fa.state == FiberState.DONE, "A=" + fa.state);
      check("e2e-b-done", fb.state == FiberState.DONE, "B=" + fb.state);
      check("e2e-rounds", pa.remaining == 0 && pb.remaining == 0,
          "A=" + pa.remaining + " B=" + pb.remaining);
      Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      check("e2e-token-home",
          mA.tryTake(probe) == Abi.CONTINUE && probe.r[0] == token, "token lost");
      check("e2e-no-duplicate-token",
          mA.isEmpty() && mB.isEmpty(), "token remained after final take");
      check("e2e-no-stale-continuation",
          fa.rsp == 0 && fb.rsp == 0, "unconsumed continuation");
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static long pingPongTimed(int rounds, boolean occupyQueue) {
    String[] ff = beginFastFlags();
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      MVar mA = new MVar();
      MVar mB = new MVar();
      Object token = Integer.valueOf(99);
      Fiber seed = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      seed.r[1] = token;
      if (mA.put(seed) != Abi.CONTINUE) {
        return -1L;
      }
      Fiber fa = s.newFiber(0);
      B3Pinger pa = new B3Pinger(mA, mB, rounds);
      fa.next = pa.info();
      Fiber fb = s.newFiber(0);
      B3Pinger pb = new B3Pinger(mB, mA, rounds);
      fb.next = pb.info();
      Fiber parked = null;
      MVar mc = null;
      if (occupyQueue) {
        // An extra waiter that stays queued the whole run forces the
        // run-queue (non-slot) wake leg on every hop: paired shape.
        mc = new MVar();
        parked = s.newFiber(0);
        parked.next = ContinueResume.frame();
        synchronized (RtsLock.LOCK) {
          s.caps.get(0).runq.remove(parked);
          parked.runQueueCap = -1;
        }
        if (mc.take(parked) != Abi.BLOCK) {
          return -2L;
        }
      }
      if (!s.handshake()) {
        return -3L;
      }
      // Warmup: short idle so worker threads and C2 settle is unnecessary
      // here (single carrier); time the steady run directly.
      long start = System.nanoTime();
      s.runUntilIdle();
      long elapsed = System.nanoTime() - start;
      if (fa.state != FiberState.DONE || fb.state != FiberState.DONE
          || pa.remaining != 0 || pb.remaining != 0) {
        return -4L;
      }
      if (occupyQueue && (parked.state != FiberState.BLOCKED || mc.waiters() != 1)) {
        return -5L;
      }
      return elapsed;
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
      endFastFlags(ff);
    }
  }

  private static void pingPongThroughput() {
    int rounds = 3_000;
    long slotNs = pingPongTimed(rounds, false);
    check("throughput-slot-runs", slotNs > 0, "ns=" + slotNs);
    long queueNs = pingPongTimed(rounds, true);
    check("throughput-queue-runs", queueNs > 0, "ns=" + queueNs);
    if (slotNs > 0 && queueNs > 0) {
      long hops = (long) rounds * 2L;
      System.out.println("b3-ns-per-hop slot=" + (slotNs / hops)
          + " queue=" + (queueNs / hops));
      // Loose floor only (catches catastrophic handoff loss, never flakes):
      // 6000 timed hops must finish well within two minutes on any host.
      check("throughput-slot-floor", slotNs < 120_000_000_000L, "ns=" + slotNs);
      check("throughput-queue-floor", queueNs < 120_000_000_000L, "ns=" + queueNs);
    }
  }

  private static void stmRetryExact() {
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
      check("stm-retry-parked",
          parked == StmTxn.Outcome.RETRY && a.state == FiberState.BLOCKED,
          "out=" + parked + " state=" + a.state);
      Fiber b = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      StmTxn.Outcome wrote = Stm.atomically(b, StmTxn.NO_TRACE, txn -> {
        txn.read(tx);
        txn.write(tx, Long.valueOf(1L));
      });
      check("stm-retry-writer-committed", wrote == StmTxn.Outcome.COMMITTED,
          "out=" + wrote);
      s.caps.get(0).drainInbox();
      check("stm-retry-woken", a.state == FiberState.READY,
          "state=" + a.state);
      StmTxn.Outcome resumed = Stm.resumeIfPending(a);
      check("stm-retry-resumed", resumed == StmTxn.Outcome.COMMITTED,
          "out=" + resumed);
      check("stm-retry-value", ((Long) Stm.readTVarIO(tx)).longValue() == 1L,
          "x=" + Stm.readTVarIO(tx));
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(a);
        a.runQueueCap = -1;
      }
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void stmCommitThroughput() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      TVar counter = new TVar(Long.valueOf(0L), StmTxn.NO_TRACE);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      int commits = 20_000;
      long start = System.nanoTime();
      for (int i = 0; i < commits; i++) {
        StmTxn.Outcome out = Stm.atomically(f, StmTxn.NO_TRACE, txn -> {
          long v = (Long) txn.read(counter);
          txn.write(counter, Long.valueOf(v + 1L));
        });
        if (out != StmTxn.Outcome.COMMITTED) {
          check("stm-commit-outcome", false, "out=" + out);
          return;
        }
      }
      long elapsed = System.nanoTime() - start;
      check("stm-commit-sum",
          ((Long) Stm.readTVarIO(counter)).longValue() == commits,
          "x=" + Stm.readTVarIO(counter));
      System.out.println("b3-ns-per-commit " + (elapsed / commits));
      check("stm-commit-floor", elapsed < 120_000_000_000L, "ns=" + elapsed);
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Counting yield code for round-robin fairness. */
  private static final class B3Yielder extends Code implements ResumePoint {
    final int id;
    final List<Integer> order;
    final Info frame;
    int runs;

    B3Yielder(int id, List<Integer> order) {
      this.id = id;
      this.order = order;
      this.frame = Info.block(this, 0, Abi.RETURN_POINT, "b3-yielder", 0, 0, 0, 0);
    }

    @Override
    public Info info() {
      return frame;
    }

    @Override
    public Info info(int label) {
      return frame;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      order.add(id);
      return Abi.YIELD;
    }
  }

  private static List<Integer> yieldRoundRobin(int fibers, int stepsPerFiber) {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    List<Integer> order = new ArrayList<>();
    List<B3Yielder> codes = new ArrayList<>();
    try {
      s.bindCarrier(0);
      for (int i = 0; i < fibers; i++) {
        Fiber f = s.newFiber(0);
        B3Yielder y = new B3Yielder(i, order);
        codes.add(y);
        f.next = y.info();
      }
      for (int step = 0; step < fibers * stepsPerFiber; step++) {
        if (!s.stepCapability(0)) {
          throw new IllegalStateException("idle at step " + step);
        }
      }
      return order;
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void fairnessNoStarvation() {
    List<Integer> order = yieldRoundRobin(3, 100);
    int[] counts = new int[3];
    for (int id : order) {
      counts[id]++;
    }
    check("fairness-counts",
        counts[0] == 100 && counts[1] == 100 && counts[2] == 100,
        "counts=" + counts[0] + "/" + counts[1] + "/" + counts[2]);
    boolean roundRobin = order.size() == 300;
    for (int i = 0; i < order.size() && roundRobin; i++) {
      roundRobin = order.get(i) == i % 3;
    }
    check("fairness-order", roundRobin, "order broke at size=" + order.size());
  }

  // ---------------------------------------------------------- budgets

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (var m : ClassFile.of().parse(bytes).methods()) {
        var code = m.code();
        if (code.isPresent()) {
          CodeModel body = code.get();
          if (body instanceof CodeAttribute attr) {
            out.put(m.methodName().stringValue() + m.methodType().stringValue(),
                attr.codeLength());
          }
        }
      }
    }
    return out;
  }

  private static void budget(Map<String, Integer> codes, String key, String tag, int bound) {
    Integer v = codes.get(key);
    check("budget-present-" + tag, v != null, "no Code for " + key);
    if (v != null) {
      check("budget-" + tag, v <= bound, key + "=" + v + "B (bound " + bound + "B)");
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, Integer> sched = codeLengths(Scheduler.class);
    Map<String, Integer> fib = codeLengths(Fiber.class);
    // B3 handoff core: every hot wake/dequeue method fits FreqInlineSize.
    budget(sched, "postHandoffWakeLocked(Lghcjvm/rts/Fiber;Ljava/lang/Object;)V",
        "handoff-wake", 325);
    budget(sched, "takeHandoffLocked()Lghcjvm/rts/Fiber;", "handoff-take", 325);
    budget(sched, "takeNext(Lghcjvm/rts/Capability;)Lghcjvm/rts/Fiber;",
        "take-next", 325);
    budget(sched, "tryBeginFastDispatch(Lghcjvm/rts/Capability;)Lghcjvm/rts/Fiber;",
        "begin-fast", 325);
    budget(sched, "tryChainNextLocked(Lghcjvm/rts/Capability;Ljava/lang/Thread;Lghcjvm/rts/Fiber;ZII)Lghcjvm/rts/Fiber;",
        "chain-next", 325);
    budget(sched, "ready(Lghcjvm/rts/Fiber;)Z", "ready", 325);
    budget(sched, "readyLocked(Lghcjvm/rts/Fiber;)Z", "ready-locked", 325);
    budget(sched, "enqueueLocked(Lghcjvm/rts/Fiber;)Z", "enqueue", 325);
    budget(sched, "dequeueLocked(Lghcjvm/rts/Fiber;)Z", "dequeue", 325);
    budget(sched, "runOne(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;)V", "run-one", 325);
    budget(sched, "runFastDispatch(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;)Z",
        "run-fast", 325);
    budget(sched, "stepCapabilityBatch(ILghcjvm/rts/Fiber;ZI)I", "step-batch", 325);
    budget(sched, "stepCapability(I)Z", "step-cap", 325);
    budget(sched, "stepCapabilitySlow(ILghcjvm/rts/Capability;Ljava/lang/Thread;Z)Z",
        "step-cap-slow", 325);
    budget(sched, "stepCapabilityServe(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;)Z",
        "step-cap-serve", 325);
    budget(sched, "finishFastDispatchSlow(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;Lghcjvm/rts/OwnerActivity;I)Z",
        "finish-slow", 325);
    budget(sched, "finishPrepublishTerminal(Lghcjvm/rts/Fiber;IZ)V",
        "finish-prepublish", 325);
    budget(sched, "finishTerminalArms(Lghcjvm/rts/Capability;Lghcjvm/rts/Fiber;I)V",
        "finish-terminal", 325);
    // Fiber handoff core: mount/unmount/park/poll stay inlinable.
    budget(fib, "saveAndUnmount()V", "unmount", 325);
    budget(fib, "mount(Lghcjvm/rts/Capability;)V", "mount", 325);
    budget(fib, "parkImpl(Lghcjvm/rts/Fiber;Lghcjvm/rts/Blocker;Lghcjvm/rts/WaitEdge;Z)Ljava/lang/Object;",
        "park-impl", 325);
    budget(fib, "pollBits(Z)I", "poll-bits", 325);
    budget(fib, "refreshPollFlags()I", "refresh-poll", 325);
  }

  private static void chainBatchBudget() throws Exception {
    Map<String, Integer> sched = codeLengths(Scheduler.class);
    Integer batch = null;
    for (Map.Entry<String, Integer> e : sched.entrySet()) {
      if (e.getKey().startsWith("runFastDispatchBatch(")) {
        batch = e.getValue();
      }
    }
    check("budget-present-batch", batch != null, "no runFastDispatchBatch Code");
    if (batch != null) {
      check("budget-batch", batch <= 300, "runFastDispatchBatch=" + batch + "B");
    }
  }

  // ---------------------------------------------------------- positive

  private static void yieldBlockUnblockCycle() {
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      Capability cap = p.cap;
      MVar m = new MVar();
      Fiber f = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(f);
      check("cycle-park", m.take(f) == Abi.BLOCK && f.state == FiberState.BLOCKED,
          "state=" + f.state);
      Fiber w = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(w);
      w.r[1] = Integer.valueOf(11);
      Thread self = Thread.currentThread();
      Thread savedCarrier = cap.carrier;
      cap.carrier = self;
      try {
        cap.dispatchingFiber = w;
        try {
          check("cycle-put", m.put(w) == Abi.CONTINUE, "put failed");
        } finally {
          cap.dispatchingFiber = null;
        }
      } finally {
        cap.carrier = savedCarrier;
      }
      check("cycle-unblocked",
          f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state);
      Fiber got;
      synchronized (RtsLock.LOCK) {
        got = s.takeNext(cap);
      }
      check("cycle-dispatched", got == f, "got=" + (got == null ? "null" : got.id));
      // Yield back: a YIELD return requeues at the tail.
      if (got != null) {
        synchronized (RtsLock.LOCK) {
          if (!s.ready(got)) {
            check("cycle-yield-ready", false, "ready refused");
            return;
          }
        }
        Fiber again;
        synchronized (RtsLock.LOCK) {
          again = s.takeNext(cap);
        }
        check("cycle-yield-cycle", again == got, "lost after yield requeue");
      }
    }
  }

  private static void multiCapInboxWake() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(2);
    try {
      s.bindCarrier(0);
      MVar m = new MVar();
      Fiber f = s.newFiber(1);
      f.next = ContinueResume.frame();
      clearRunq(s, 1);
      enterRunning(f);
      if (m.take(f) != Abi.BLOCK) {
        check("multicap-park", false, "state=" + f.state);
        return;
      }
      check("multicap-parked", f.state == FiberState.BLOCKED, "state=" + f.state);
      // Wake from the cap-0 carrier with no live dispatch on cap 1: the
      // bypass gate declines (foreign carrier) and the inbox fallback runs.
      Fiber w = s.newFiber(0);
      clearRunq(s, 0);
      enterRunning(w);
      w.r[1] = Integer.valueOf(5);
      if (m.put(w) != Abi.CONTINUE) {
        check("multicap-put", false, "put failed");
        return;
      }
      check("multicap-inbox-used",
          !s.caps.get(1).inbox.isEmpty() || f.state == FiberState.READY,
          "neither inbox nor ready");
      check("multicap-slot-untouched", handoffSlot(s) == null, "slot used cross-cap");
      s.caps.get(1).drainInbox();
      check("multicap-ready", f.state == FiberState.READY && f.blockedOn == null,
          "state=" + f.state);
      synchronized (RtsLock.LOCK) {
        check("multicap-queued", s.caps.get(1).runq.contains(f), "not queued on cap 1");
      }
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void throwToQueuedFiber() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      s.bindCarrier(0);
      Fiber target = s.newFiber(0);
      target.next = ContinueResume.frame();
      // Target stays READY and queued.
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.addLast(target);
        target.runQueueCap = 0;
      }
      HsException ex = new HsException(HsException.USER, "b3-queued");
      String ack = s.throwTo(sender, target, ex);
      check("throwto-queued-ack",
          "delivered".equals(ack) || "blocked".equals(ack), "ack=" + ack);
      check("throwto-queued-no-crash", target.state != FiberState.DONE,
          "state=" + target.state);
      check("throwto-queued-runnable",
          target.state == FiberState.READY || target.state == FiberState.RUNNING,
          "state=" + target.state);
      check("throwto-queued-sender-released", sender.blockedOn == null,
          "blockedOn=" + sender.blockedOn);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void throwToBlockedUnlink() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      s.bindCarrier(0);
      MVar m = new MVar();
      Fiber target = s.newFiber(0);
      target.next = ContinueResume.frame();
      clearRunq(s, 0);
      if (m.take(target) != Abi.BLOCK) {
        check("throwto-park", false, "no park");
        return;
      }
      check("throwto-waiter-queued", m.waiters() == 1, "waiters=" + m.waiters());
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      HsException ex = new HsException(HsException.USER, "b3-blocked");
      String ack = s.throwTo(sender, target, ex);
      check("throwto-delivered", "delivered".equals(ack), "ack=" + ack);
      check("throwto-raise-committed", target.deliveringAsync && target.raised == ex,
          "raised=" + target.raised);
      check("throwto-waiter-unlinked", m.waiters() == 0, "waiters=" + m.waiters());
      check("throwto-target-ready", target.state == FiberState.READY
          && target.blockedOn == null && target.waitToken == null,
          "state=" + target.state);
      check("throwto-sender-released", sender.blockedOn == null,
          "blockedOn=" + sender.blockedOn);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  // ---------------------------------------------------------- negative

  private static void nullInvariants() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      boolean npe1 = false;
      try {
        s.postHandoffWake(null, new Object());
      } catch (NullPointerException expected) {
        npe1 = true;
      }
      check("null-handoff-fiber", npe1, "no NPE");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      boolean npe2 = false;
      try {
        s.postToOwner(null, new MessageWakeup(f, new Object()));
      } catch (NullPointerException expected) {
        npe2 = true;
      }
      check("null-post-fiber", npe2, "no NPE");
      boolean npe3 = false;
      try {
        s.postToOwner(f, null);
      } catch (NullPointerException expected) {
        npe3 = true;
      }
      check("null-post-message", npe3, "no NPE");
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void targetMismatchRefused() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      Fiber a = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      Fiber b = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      boolean iae = false;
      try {
        s.postToOwner(a, new MessageWakeup(b, new Object()));
      } catch (IllegalArgumentException expected) {
        iae = true;
      }
      check("target-mismatch-iae", iae, "no IAE");
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void badCapRefused() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      f.capId = 99;
      boolean iae = false;
      try {
        s.postHandoffWake(f, new Object());
      } catch (IllegalArgumentException expected) {
        iae = true;
      }
      check("bad-cap-iae", iae, "no IAE");
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void readyRefusals() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      // Unbound: no carrier owns the capability.
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      f.scheduler = s;
      f.capId = 0;
      check("ready-refuse-unbound", !s.ready(f), "readied unbound fiber");
      s.bindCarrier(0);
      try {
        // DONE fibers never requeue.
        Fiber done = s.newFiber(0);
        clearRunq(s, 0);
        done.state = FiberState.DONE;
        check("ready-refuse-done", !s.ready(done), "readied DONE fiber");
        // BLOCKED fibers never requeue through ready.
        Fiber blocked = s.newFiber(0);
        clearRunq(s, 0);
        blocked.state = FiberState.BLOCKED;
        blocked.waitToken = new Object();
        check("ready-refuse-blocked", !s.ready(blocked), "readied BLOCKED fiber");
      } finally {
        s.unbindCarrier(0);
      }
    } finally {
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void parkWithoutResumeRefused() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    MVar m = new MVar();
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, m, f, 0L);
    boolean ise = false;
    try {
      Fiber.park(f, m, edge);
    } catch (IllegalStateException expected) {
      ise = true;
    }
    check("park-no-resume-ise", ise, "parked without ResumePoint");
  }

  private static void staleWakeNoopCounted() {
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      Capability cap = p.cap;
      MVar m = new MVar();
      Fiber f = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(f);
      if (m.take(f) != Abi.BLOCK) {
        check("stale-park", false, "no park");
        return;
      }
      int before = s.staleWakeRefused;
      s.postToOwner(f, new MessageWakeup(f, new Object()));
      cap.drainInbox();
      check("stale-still-blocked", f.state == FiberState.BLOCKED,
          "state=" + f.state);
      check("stale-counted", s.staleWakeRefused == before + 1,
          "before=" + before + " after=" + s.staleWakeRefused);
      synchronized (RtsLock.LOCK) {
        check("stale-not-queued", !cap.runq.contains(f), "queued on stale wake");
      }
    }
  }

  private static void shutdownClearsSlot() {
    String[] ff = beginFastFlags();
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      s.bindCarrier(0);
      Capability cap = s.caps.get(0);
      MVar ma = new MVar();
      Fiber a = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(a);
      if (ma.take(a) != Abi.BLOCK) {
        check("shutdownslot-park", false, "no park");
        return;
      }
      Fiber waker = mounted(s, 0);
      clearRunq(s, 0);
      enterRunning(waker);
      waker.r[1] = Integer.valueOf(1);
      Thread self = Thread.currentThread();
      Thread savedCarrier = cap.carrier;
      cap.carrier = self;
      try {
        cap.dispatchingFiber = waker;
        try {
          ma.put(waker);
        } finally {
          cap.dispatchingFiber = null;
        }
      } finally {
        cap.carrier = savedCarrier;
      }
      if (handoffSlot(s) != a) {
        check("shutdownslot-stashed", false, "slot=" + handoffSlot(s));
        return;
      }
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      s.shutdown();
      check("shutdownslot-fiber-done", a.state == FiberState.DONE,
          "state=" + a.state);
      check("shutdownslot-cleared", handoffSlot(s) == null, "slot retained");
    } finally {
      RtsSwitchPoints.resetForTests();
      endFastFlags(ff);
    }
  }

  private static void emptyStepFailClosed() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      s.bindCarrier(0);
      long start = System.nanoTime();
      boolean worked = s.stepCapability(0);
      long elapsed = System.nanoTime() - start;
      check("empty-step-false", !worked, "reported work on empty scheduler");
      check("empty-step-prompt", elapsed < 30_000_000_000L, "ns=" + elapsed);
      boolean batchIdle = s.stepCapabilityBatch(0, null, false, 16) == 0;
      check("empty-batch-idle", batchIdle, "batch reported work");
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void mountRegisterPrefix() {
    Scheduler s = new Scheduler(1);
    try {
      Capability cap = s.caps.get(0);
      Fiber f = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 64, false);
      Object a = new Object();
      Object b = new Object();
      f.parkW0 = Long.MIN_VALUE;
      f.parkW1 = Long.MAX_VALUE;
      f.parkR0 = a;
      f.parkR1 = b;
      f.mount(cap);
      check("mount-parked-prefix", f.w[0] == Long.MIN_VALUE && f.w[1] == Long.MAX_VALUE
          && f.r[0] == a && f.r[1] == b, "parked prefix lost");
      f.w[0] = 0L;
      f.w[1] = -1L;
      f.r[0] = null;
      f.r[1] = a;
      f.mount(cap);
      check("mount-no-stale-restore", f.w[0] == 0 && f.w[1] == -1
          && f.r[0] == null && f.r[1] == a, "re-mount clobbered live registers");
      f.saveAndUnmount();
    } finally {
      s.shutdown();
    }
  }

  // ---------------------------------------------------------- driver

  public static void main(String[] args) throws Exception {
    // Regression.
    slotFieldPresent();
    pingPongValue();
    slotStashAndConsume();
    slotFifoBehind();
    slotFaultedFallback();
    pingPongEndToEnd();
    pingPongThroughput();
    stmRetryExact();
    stmCommitThroughput();
    fairnessNoStarvation();
    inlineBudgets();
    mountRegisterPrefix();
    chainBatchBudget();
    // Positive.
    yieldBlockUnblockCycle();
    multiCapInboxWake();
    throwToQueuedFiber();
    throwToBlockedUnlink();
    // Negative.
    nullInvariants();
    targetMismatchRefused();
    badCapRefused();
    readyRefusals();
    parkWithoutResumeRefused();
    staleWakeNoopCounted();
    shutdownClearsSlot();
    emptyStepFailClosed();
    // Fairness order is asserted inside the starvation run (same trace).
    if (FAILURES.isEmpty()) {
      System.out.println("perf-scheduler-handoff-b3-cases ok");
    } else {
      System.out.println("perf-scheduler-handoff-b3-cases FAILURES=" + FAILURES.size());
      System.exit(1);
    }
  }
}
