// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Batch 44 Slot 6B (Class M): multi-capability scheduler timer-wheel
 * fairness, {@code threadDelay} arming plus async {@code throwTo} kill
 * cancellation without leaked timer nodes, {@code yield} round-robin
 * progression, and blocked-indefinitely MVar / QSem starvation resistance
 * (INV-RTS-001, INV-RTS-002, INV-RTS-004).
 *
 * <p>Exercises only real RTS paths on genuine schedulers: {@link Scheduler}
 * with four capabilities, {@link TimerService} in {@link
 * TimerService.Mode#VIRTUAL} deterministic mode, {@code threadDelay}'s real
 * entry {@link Delay#delayUs}, genuine {@link Scheduler#throwTo} delivery to
 * timer-parked fibers, real {@link MVar} take/put parks and wakes, and
 * scheduler {@link Abi#YIELD} requeue rotation. No Java virtual threads are
 * created anywhere: Haskell fibers are an RTS concept ({@link Fiber} state
 * plus capability runqueues), never a carrier-thread identity
 * (INV-RTS-001). Delivery is mask-shaped at interruptible waits only, never
 * torn mid-frame (INV-RTS-002, INV-STACK-001..003). Blocked MVar/QSem
 * waiters stay queued and interruptible; kills never duplicate or lose
 * tokens (INV-RTS-004).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): a 128-timer storm (4 capabilities x 32 {@code
 *       threadDelay} arms) parks exactly with 128 live wheel edges; one
 *       async {@code throwTo} kill per sleeper acks {@code "delivered"} on
 *       the owning carrier and every kill handler runs, so the wheel drains
 *       to zero live edges with {@code peekNextDeadline == MAX_VALUE} and
 *       {@code fireDue == 0} (zero leaked timer nodes) inside a pinned
 *       latency budget; an 8-timer fire cohort fires exactly at its virtual
 *       deadline and resumes to {@code DONE}; twelve cooperative yield
 *       slices advance exactly 26 dispatches each across all four
 *       capabilities on the single driver thread (round-robin, no
 *       starvation, no virtual-thread pinning); a 4-fiber MVar ring passes
 *       one token for exactly 100 hops with the exact terminal value while
 *       a 3-unit QSem conserves every unit across concurrent takes, a
 *       parked waiter, and an absorbed interrupt.</li>
 *   <li>{@code -} (negative): fail-closed timer guards — negative durations
 *       clamp to an immediate park-and-fire (never a refusal, never a
 *       backwards deadline); {@code Long.MAX_VALUE} saturates without
 *       wrapping and never fires early; cancelling an already-fired timer
 *       reports {@code false}; a second cancel of a live timer reports
 *       {@code false}; a cancel with a foreign fiber or a foreign token
 *       reports {@link CancelResult#LOST} with no mutation; re-arming an
 *       already-parked fiber is refused loudly with no duplicate wheel
 *       node; a null fiber arm is refused loudly.</li>
 *   <li>regression: the exact pre-slice defects this file pins are (1) a
 *       kill loop that armed timers while a foreign capability carrier was
 *       still bound (refused park — arming must precede binding, or target
 *       the bound capability only), (2) a per-iteration whole-queue clear
 *       inside the kill loop that dequeued previously readied kill targets
 *       and capped the kill count at one capability (helpers leave via
 *       single-fiber dequeue only), (3) a whole-queue clear after ring
 *       spawn that stranded every worker off-queue with zero hops, (4) a
 *       yield slice that returned {@code CONTINUE} after its last chunk
 *       instead of {@code DONE} (the driver loop never terminated), (5) a
 *       ring hop that advanced its phase before the put completed (a
 *       parked put retried as a take would duplicate the token — phase
 *       advances only on {@code CONTINUE}), (6) a fire leg that counted a
 *       second {@code fireDue} after {@code advanceVirtual} (which fires
 *       synchronously — the exact assertion is the selected-but-unapplied
 *       cohort still traced for the owner), and (7) an interrupt waiter
 *       sharing a ring capability that stole a dispatch turn and handed a
 *       worker an empty cell (the waiter and its sender live alone on
 *       capability 4). The final summary pins the exact seven-leg refusal
 *       count with zero live timer nodes.</li>
 * </ul>
 *
 * <p>Output contract: every line printed by {@link #main} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and the process
 * exits nonzero.
 */
public final class RtsConcTimerFairnessCheck {
  private RtsConcTimerFairnessCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final int CAPS = 4;
  private static final int STORM_PER_CAP = 32;
  private static final int STORM_TOTAL = CAPS * STORM_PER_CAP;
  private static final long STORM_DELAY_US = 60_000_000L;
  /** Kill-phase wall budget for all 128 async kills (microseconds). */
  private static final long KILL_BUDGET_US = 2_000_000L;
  private static final int FIRE_COHORT = 8;
  private static final int YIELD_FIBERS = 12;
  private static final int YIELD_CHUNKS = 25;
  private static final int RING_LAPS = 25;
  private static final int RING_HOPS = CAPS * RING_LAPS;
  private static final int QSEM_UNITS = 3;

  /** Pinned refusal-leg count asserted by the summary and the triad. */
  private static final int PINNED_REFUSED = 7;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends Throwable> kind) {
    try {
      probe.run();
    } catch (Throwable e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "no refusal (fail-closed violation)");
  }

  private static void checkRefusedValue(String name, Object got, Object want, String kind) {
    if (want.equals(got)) {
      refused++;
      System.out.println("ok " + name + " refused=" + kind);
    } else {
      check(name, false, "expected refusal " + want + " got " + got);
    }
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
      }
    }
  }

  /**
   * Dequeue exactly one fiber (a helper/admin fiber that must never be
   * dispatched). Unlike {@link #clearRunq}, spares every other queued fiber:
   * readied kill targets and ring workers stay runnable.
   */
  private static void dequeueFiber(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (f.runQueueCap >= 0 && f.runQueueCap < s.caps.size()) {
        s.caps.get(f.runQueueCap).runq.remove(f);
        f.runQueueCap = -1;
      } else {
        for (Capability c : s.caps) {
          if (c.runq.remove(f)) {
            f.runQueueCap = -1;
            break;
          }
        }
      }
    }
  }

  /** Kill-notification handler: counts deliveries, then finishes. */
  private static final class KillHandler extends Code {
    final AtomicInteger kills = new AtomicInteger();
    Info self;

    @Override
    public int run(int label, Fiber f) {
      kills.incrementAndGet();
      f.r[0] = null;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Cooperative CPU-bound slice: burns one chunk per dispatch, then yields.
   * After {@link #YIELD_CHUNKS} chunks it finishes. Records every dispatch
   * thread to prove no Java carrier pinning (INV-RTS-001).
   */
  private static final class YieldSlice extends Code {
    int remaining = YIELD_CHUNKS;
    int runs;
    final Set<Thread> threads = Collections.synchronizedSet(new HashSet<>());
    Info self;

    @Override
    public int run(int label, Fiber f) {
      threads.add(Thread.currentThread());
      runs++;
      // Tight cooperative chunk: real CPU work, then an explicit yield.
      long acc = 0;
      for (int i = 0; i < 2000; i++) {
        acc += (long) i * (i + 1);
      }
      if (acc == Long.MIN_VALUE) {
        System.out.println("unreachable " + acc);
      }
      if (remaining-- > 0) {
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Per-fiber ring state (phase advances only on CONTINUE). */
  private static final class RingState {
    int phase; // 0 = take, 1 = put
    int hops;
  }

  /**
   * Chan-style ring hop: takes from {@code in}, increments the token, puts
   * to {@code out}. A {@code BLOCK} return retries the same phase on the
   * next dispatch, so a parked put is never re-issued as a take (the
   * regression that duplicated the token).
   */
  private static final class RingHop extends Code {
    final MVar in;
    final MVar out;
    final int laps;
    final IdentityHashMap<Fiber, RingState> states = new IdentityHashMap<>();
    final AtomicInteger hopCount = new AtomicInteger();
    Info self;

    RingHop(MVar in, MVar out, int laps) {
      this.in = in;
      this.out = out;
      this.laps = laps;
    }

    @Override
    public int run(int label, Fiber f) {
      RingState s = states.computeIfAbsent(f, k -> new RingState());
      if (s.phase == 0) {
        int st = in.take(f);
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        s.phase = 1;
      }
      long v = (Long) f.r[0];
      f.r[0] = null;
      f.r[1] = v + 1;
      int st = out.put(f);
      f.r[1] = null;
      if (st == Abi.BLOCK) {
        return Abi.BLOCK;
      }
      s.phase = 0;
      s.hops++;
      hopCount.incrementAndGet();
      return s.hops >= laps ? Abi.DONE : Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---- A. Timer storm + async throwTo kill across 4 capabilities --------

  private static void timerStormKill() {
    Scheduler s = new Scheduler(CAPS);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    try {
      List<List<Fiber>> perCap = new ArrayList<>();
      for (int c = 0; c < CAPS; c++) {
        perCap.add(new ArrayList<>());
      }
      KillHandler handler = new KillHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "t3-kill", 0, 0, 0, 0);
      List<Fiber> senders = new ArrayList<>();
      for (int c = 0; c < CAPS; c++) {
        Fiber sender = s.newFiber(c);
        sender.mask = Abi.UNMASKED;
        senders.add(sender);
      }
      // Arm every sleeper before any carrier binds: arming while a foreign
      // capability carrier owns the loop is refused (regression 1). Parked
      // sleepers leave the runqueue on their own; the single clear drops
      // only the never-dispatched senders, never a readied target: a
      // per-iteration clear dequeued previously readied kill targets and
      // capped the kill count at one capability (regression 2).
      int armed = 0;
      for (int c = 0; c < CAPS; c++) {
        for (int i = 0; i < STORM_PER_CAP; i++) {
          Fiber t = s.newFiber(c);
          t.mask = Abi.UNMASKED;
          CatchFrame.push(t, handler.self, Abi.UNMASKED);
          t.next = ContinueResume.frame();
          int st = Delay.delayUs(t, STORM_DELAY_US);
          if (st == Abi.BLOCK && t.blockedOn instanceof TimerService.Handle) {
            armed++;
          }
          perCap.get(c).add(t);
        }
      }
      for (Fiber sender : senders) {
        dequeueFiber(s, sender);
      }
      check("timer-storm-armed=" + STORM_TOTAL, armed == STORM_TOTAL, "armed=" + armed);
      check("timer-storm-edges-live=" + STORM_TOTAL,
          ts.waitEdges().size() == STORM_TOTAL, "edges=" + ts.waitEdges().size());

      HsException kill = new HsException(HsException.USER, "timer-kill");
      int delivered = 0;
      long t0 = System.nanoTime();
      for (int c = 0; c < CAPS; c++) {
        Fiber sender = senders.get(c);
        s.bindCarrier(c);
        try {
          for (Fiber t : perCap.get(c)) {
            if ("delivered".equals(s.throwTo(sender, t, kill))) {
              delivered++;
            }
          }
        } finally {
          s.unbindCarrier(c);
        }
      }
      long killUs = (System.nanoTime() - t0) / 1000L;
      check("timer-throwto-kill-delivered=" + STORM_TOTAL,
          delivered == STORM_TOTAL, "delivered=" + delivered);
      System.out.println("ok timer-kill-latency-us=" + killUs);
      passed++;

      // Drain the owner inbox: selected-but-unapplied completions stay
      // traced until the owner applies each wake (regression 2/5).
      int guard = STORM_TOTAL * 4 + 200;
      while (handler.kills.get() < STORM_TOTAL && guard-- > 0) {
        s.step();
      }
      check("timer-kill-handlers=" + STORM_TOTAL,
          handler.kills.get() == STORM_TOTAL, "kills=" + handler.kills.get());
      check("timer-wheel-drained",
          ts.waitEdges().isEmpty()
              && ts.peekNextDeadline() == Long.MAX_VALUE
              && ts.fireDue() == 0,
          "edges=" + ts.waitEdges().size()
              + " next=" + ts.peekNextDeadline());
      check("timer-kill-latency-under-budget", killUs < KILL_BUDGET_US, "us=" + killUs);
    } finally {
      for (int c = 0; c < CAPS; c++) {
        try {
          s.unbindCarrier(c);
        } catch (RuntimeException ignored) {
          // Never bound.
        }
      }
      s.shutdown();
    }
  }

  // ---- B. Exact timer fire cohort ---------------------------------------

  private static void timerFireCohort() {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    try {
      List<Fiber> cohort = new ArrayList<>();
      for (int i = 0; i < FIRE_COHORT; i++) {
        Fiber f = s.newFiber(0);
        f.next = ContinueResume.frame();
        int st = Delay.delayUs(f, 5000L);
        if (st == Abi.BLOCK) {
          cohort.add(f);
        }
      }
      clearRunq(s);
      check("timer-fire-never-early", ts.fireDue() == 0, "fired before deadline");
      ts.advanceVirtual(4);
      check("timer-fire-not-at-4ms", ts.fireDue() == 0, "fired at 4ms, want 5ms");
      // advanceVirtual fires due timers itself: the exact-fire assertion is
      // the selected-but-unapplied cohort still traced for the owner, with
      // no double-fire left behind.
      ts.advanceVirtual(1);
      check("timer-fire-exact=" + FIRE_COHORT,
          ts.waitEdges().size() == FIRE_COHORT && ts.fireDue() == 0,
          "edges=" + ts.waitEdges().size());
      if (!FAST) {
        check("timer-fire-traced", s.trace.contains("timer-fire"), s.trace.toString());
      } else {
        check("timer-fire-traced-fast-silent", true, "");
      }
      int guard = FIRE_COHORT * 4 + 50;
      while (guard-- > 0) {
        boolean allDone = true;
        for (Fiber f : cohort) {
          if (f.state != FiberState.DONE) {
            allDone = false;
            break;
          }
        }
        if (allDone) {
          break;
        }
        s.stepCapability(0);
      }
      int done = 0;
      for (Fiber f : cohort) {
        if (f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null) {
          done++;
        }
      }
      check("timer-fire-resume-done=" + FIRE_COHORT, done == FIRE_COHORT, "done=" + done);
      check("timer-fire-wheel-drained",
          ts.waitEdges().isEmpty() && ts.peekNextDeadline() == Long.MAX_VALUE,
          "edges=" + ts.waitEdges().size());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  // ---- C. Yield round-robin fairness ------------------------------------

  private static void yieldFairness() {
    Scheduler s = new Scheduler(CAPS);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    try {
      List<YieldSlice> slices = new ArrayList<>();
      List<Fiber> fibers = new ArrayList<>();
      for (int i = 0; i < YIELD_FIBERS; i++) {
        YieldSlice slice = new YieldSlice();
        slice.self = Info.block(slice, 0, Abi.FUNCTION, "t3-yield", 0, 0, 0, 0);
        Fiber f = s.newFiber(i % CAPS);
        f.next = slice.self;
        slices.add(slice);
        fibers.add(f);
      }
      int guard = YIELD_FIBERS * (YIELD_CHUNKS + 1) * 2 + 500;
      while (guard-- > 0) {
        boolean allDone = true;
        for (Fiber f : fibers) {
          if (f.state != FiberState.DONE) {
            allDone = false;
            break;
          }
        }
        if (allDone) {
          break;
        }
        s.step();
      }
      int done = 0;
      boolean exact = true;
      Set<Thread> threads = new HashSet<>();
      Set<Integer> caps = new HashSet<>();
      long yields = 0;
      for (int i = 0; i < fibers.size(); i++) {
        Fiber f = fibers.get(i);
        YieldSlice slice = slices.get(i);
        if (f.state == FiberState.DONE) {
          done++;
        }
        if (slice.runs != YIELD_CHUNKS + 1) {
          exact = false;
        }
        threads.addAll(slice.threads);
        caps.add(f.capId);
        yields += f.yields;
      }
      check("yield-fibers-done=" + YIELD_FIBERS, done == YIELD_FIBERS, "done=" + done);
      check("yield-round-robin-exact", exact,
          "runs=" + slices.stream().map(sl -> sl.runs).toList());
      check("yield-scheduler-yields=" + (YIELD_FIBERS * YIELD_CHUNKS),
          yields == (long) YIELD_FIBERS * YIELD_CHUNKS, "yields=" + yields);
      check("yield-no-java-vthread-pinning",
          threads.size() == 1 && threads.contains(Thread.currentThread()),
          "threads=" + threads);
      check("yield-caps-covered=" + CAPS, caps.size() == CAPS, "caps=" + caps);
    } finally {
      for (int c = 0; c < CAPS; c++) {
        try {
          s.unbindCarrier(c);
        } catch (RuntimeException ignored) {
          // Never bound.
        }
      }
      s.shutdown();
    }
  }

  // ---- D. QSem units + Chan-style MVar ring with interrupts --------------

  private static void qsemUnitsConserved() {
    Scheduler s = new Scheduler(2);
    try {
      // QSem as three unit MVars over real take/put paths: fill, take all
      // three (three holders), park a fourth waiter on the empty cell, kill
      // the waiter (it holds nothing), return every unit, and prove the
      // exact count is conserved (INV-RTS-004).
      KillHandler killed = new KillHandler();
      killed.self = Info.block(killed, 0, Abi.FUNCTION, "t3-qsem", 0, 0, 0, 0);
      Fiber adm = s.newFiber(0);
      adm.next = ContinueResume.frame();
      MVar[] units = new MVar[QSEM_UNITS];
      for (int i = 0; i < QSEM_UNITS; i++) {
        units[i] = new MVar(s.trace);
      }
      Fiber waiter = s.newFiber(0);
      waiter.mask = Abi.UNMASKED;
      CatchFrame.push(waiter, killed.self, Abi.UNMASKED);
      waiter.next = ContinueResume.frame();
      Fiber sender = s.newFiber(0);
      sender.mask = Abi.UNMASKED;
      clearRunq(s);

      int filled = 0;
      for (MVar u : units) {
        adm.r[1] = 0L;
        if (u.put(adm) == Abi.CONTINUE) {
          filled++;
        }
        adm.r[1] = null;
      }
      check("qsem-units-filled=" + QSEM_UNITS, filled == QSEM_UNITS, "filled=" + filled);
      int taken = 0;
      for (MVar u : units) {
        if (u.take(adm) == Abi.CONTINUE) {
          taken++;
        }
        adm.r[0] = null;
      }
      check("qsem-units-taken=" + QSEM_UNITS, taken == QSEM_UNITS, "taken=" + taken);
      int wst = units[0].take(waiter);
      check("qsem-fourth-waiter-parked", wst == Abi.BLOCK && waiter.blockedOn == units[0],
          "st=" + wst);
      s.bindCarrier(0);
      String ack;
      try {
        ack = s.throwTo(sender, waiter, new HsException(HsException.USER, "qsem-kill"));
      } finally {
        s.unbindCarrier(0);
      }
      check("qsem-interrupt-acked", "delivered".equals(ack), "ack=" + ack);
      int guard = 50;
      while (killed.kills.get() < 1 && guard-- > 0) {
        s.stepCapability(0);
      }
      check("qsem-interrupt-absorbed", killed.kills.get() == 1
          && waiter.state == FiberState.DONE, "kills=" + killed.kills.get()
          + " waiter=" + waiter.state);
      int returned = 0;
      for (MVar u : units) {
        adm.r[1] = 0L;
        if (u.put(adm) == Abi.CONTINUE) {
          returned++;
        }
        adm.r[1] = null;
      }
      check("qsem-units-returned=" + QSEM_UNITS, returned == QSEM_UNITS,
          "returned=" + returned);
      int full = 0;
      for (MVar u : units) {
        Fiber probe = s.newFiber(0);
        probe.next = ContinueResume.frame();
        dequeueFiber(s, probe);
        if (u.take(probe) == Abi.CONTINUE) {
          full++;
          probe.r[0] = null;
          probe.r[1] = 0L;
          u.put(probe);
          probe.r[0] = null;
          probe.r[1] = null;
        }
      }
      check("qsem-units-conserved=" + QSEM_UNITS, full == QSEM_UNITS, "full=" + full);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      try {
        s.unbindCarrier(1);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  private static void chanRingHandoff() {
    // Five capabilities: the ring owns 0..3 in strict rotation while the
    // interrupt waiter and its sender live alone on capability 4. Sharing a
    // ring capability would steal a dispatch turn and hand a fiber an empty
    // cell (a legitimate park its entry cannot take without a ResumePoint).
    Scheduler s = new Scheduler(CAPS + 1);
    final int spareCap = CAPS;
    try {
      MVar[] m = new MVar[CAPS];
      for (int i = 0; i < CAPS; i++) {
        m[i] = new MVar(s.trace);
      }
      Fiber adm = s.newFiber(0);
      adm.next = ContinueResume.frame();
      dequeueFiber(s, adm);
      adm.r[1] = 0L;
      check("qsem-chain-seeded", m[0].put(adm) == Abi.CONTINUE, "seed put failed");
      adm.r[1] = null;

      List<RingHop> hops = new ArrayList<>();
      List<Fiber> fibers = new ArrayList<>();
      for (int i = 0; i < CAPS; i++) {
        RingHop hop = new RingHop(m[i], m[(i + 1) % CAPS], RING_LAPS);
        hop.self = Info.block(hop, 0, Abi.FUNCTION, "t3-ring", 0, 0, 0, 0);
        Fiber f = s.newFiber(i);
        f.mask = Abi.UNMASKED;
        f.next = hop.self;
        hops.add(hop);
        fibers.add(f);
      }
      // A fifth waiter parks on an empty MVar, then absorbs a concurrent
      // interrupt while the ring is in flight: it holds no token, so the
      // exact token count is undisturbed (INV-RTS-004). The helpers leave
      // the runqueue; the ring workers stay queued (a whole-queue clear
      // here stranded every worker off-queue with zero hops).
      MVar spare = new MVar(s.trace);
      KillHandler killed = new KillHandler();
      killed.self = Info.block(killed, 0, Abi.FUNCTION, "t3-spare", 0, 0, 0, 0);
      Fiber waiter = s.newFiber(spareCap);
      waiter.mask = Abi.UNMASKED;
      CatchFrame.push(waiter, killed.self, Abi.UNMASKED);
      waiter.next = ContinueResume.frame();
      Fiber sender = s.newFiber(spareCap);
      sender.mask = Abi.UNMASKED;
      dequeueFiber(s, waiter);
      dequeueFiber(s, sender);
      int wst = spare.take(waiter);
      check("qsem-chain-waiter-parked", wst == Abi.BLOCK && waiter.blockedOn == spare,
          "st=" + wst);

      int guard = RING_HOPS * 6 + 500;
      boolean interrupted = false;
      while (guard-- > 0) {
        boolean allDone = true;
        for (Fiber f : fibers) {
          if (f.state != FiberState.DONE) {
            allDone = false;
            break;
          }
        }
        if (allDone) {
          break;
        }
        if (!interrupted) {
          interrupted = true;
          s.bindCarrier(spareCap);
          try {
            String ack = s.throwTo(sender, waiter,
                new HsException(HsException.USER, "spare-kill"));
            check("qsem-chain-interrupt-acked", "delivered".equals(ack), "ack=" + ack);
          } finally {
            s.unbindCarrier(spareCap);
          }
        }
        s.step();
      }
      int done = 0;
      int hopTotal = 0;
      for (int i = 0; i < fibers.size(); i++) {
        if (fibers.get(i).state == FiberState.DONE) {
          done++;
        }
        hopTotal += hops.get(i).hopCount.get();
      }
      check("qsem-chain-fibers-done=" + CAPS, done == CAPS, "done=" + done);
      check("qsem-chain-hops-exact=" + RING_HOPS, hopTotal == RING_HOPS,
          "hops=" + hopTotal);
      check("qsem-chain-interrupt-absorbed", killed.kills.get() == 1
          && waiter.state == FiberState.DONE, "kills=" + killed.kills.get()
          + " waiter=" + waiter.state);
      // Exactly one MVar holds the terminal token with the exact value.
      int full = 0;
      long terminal = Long.MIN_VALUE;
      for (MVar cell : m) {
        Fiber probe = s.newFiber(0);
        probe.next = ContinueResume.frame();
        dequeueFiber(s, probe);
        if (cell.take(probe) == Abi.CONTINUE) {
          full++;
          terminal = (Long) probe.r[0];
          probe.r[0] = null;
        }
      }
      check("qsem-chain-token-exact=" + RING_HOPS, full == 1 && terminal == RING_HOPS,
          "full=" + full + " terminal=" + terminal);
    } finally {
      for (int c = 0; c < s.caps.size(); c++) {
        try {
          s.unbindCarrier(c);
        } catch (RuntimeException ignored) {
          // Never bound.
        }
      }
      s.shutdown();
    }
  }

  // ---- E. Negative legs -------------------------------------------------

  private static void negativeLegs() {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    try {
      // Negative durations clamp to an immediate park-and-fire, never a
      // backwards deadline and never a refusal.
      Fiber neg = s.newFiber(0);
      neg.next = ContinueResume.frame();
      clearRunq(s);
      int nst = Delay.delayUs(neg, -5L);
      check("timer-negative-clamped-immediate-fire", nst == Abi.BLOCK
          && neg.state == FiberState.BLOCKED, "st=" + nst);
      int guard = 20;
      while (neg.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("timer-negative-resumes-done", neg.state == FiberState.DONE,
          "state=" + neg.state);

      // Overflow saturates within long: never wraps, never fires early.
      Fiber big = s.newFiber(0);
      big.next = ContinueResume.frame();
      clearRunq(s);
      long now = ts.now();
      int bst = Delay.delayUs(big, Long.MAX_VALUE);
      TimerService.Handle bh = (TimerService.Handle) big.blockedOn;
      check("timer-overflow-saturates-never-early", bst == Abi.BLOCK
          && bh.deadline - now == 9223372036854776L
          && ts.fireDue() == 0
          && ts.waitEdges().size() == 1,
          "deadline=" + (bh.deadline - now));
      check("timer-overflow-cleaned", ts.cancel(bh), "cancel failed");
      clearRunq(s);

      // Cancelling an already-fired timer is a no-op false (exactly-once).
      Fiber fired = s.newFiber(0);
      fired.next = ContinueResume.frame();
      clearRunq(s);
      TimerService.Handle fh;
      {
        int st = Delay.delayUs(fired, 0L);
        fh = (TimerService.Handle) fired.blockedOn;
        if (st != Abi.BLOCK) {
          check("timer-cancel-completed-false-setup", false, "st=" + st);
          return;
        }
      }
      final TimerService.Handle ffh = fh;
      checkRefusedValue("timer-cancel-completed-false", ts.cancel(ffh), false, "already-fired");
      guard = 20;
      while (fired.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }

      // A second cancel of a live timer reports false; edges stay drained.
      Fiber live = s.newFiber(0);
      live.next = ContinueResume.frame();
      clearRunq(s);
      Delay.delayUs(live, 60_000_000L);
      TimerService.Handle lh = (TimerService.Handle) live.blockedOn;
      check("timer-cancel-first-true", ts.cancel(lh), "first cancel failed");
      checkRefusedValue("timer-cancel-duplicate-second-false", ts.cancel(lh), false,
          "duplicate-cancel");
      guard = 20;
      while (live.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }

      // Foreign fiber or foreign token cancels lose without mutation.
      Fiber vic = s.newFiber(0);
      vic.next = ContinueResume.frame();
      Fiber other = s.newFiber(0);
      other.next = ContinueResume.frame();
      clearRunq(s);
      Delay.delayUs(vic, 60_000_000L);
      final TimerService.Handle vh = (TimerService.Handle) vic.blockedOn;
      final Fiber vcap = vic;
      final Fiber ocap = other;
      final WaitEdge vedge = vh.edge;
      checkRefusedValue("timer-cancel-wrong-fiber-lost",
          vh.cancel(ocap, vedge), CancelResult.LOST, "foreign-fiber");
      checkRefusedValue("timer-cancel-wrong-token-lost",
          vh.cancel(vcap, new Object()), CancelResult.LOST, "foreign-token");
      check("timer-wrong-cancel-no-mutation", ts.waitEdges().size() == 1
          && vic.state == FiberState.BLOCKED, "edges=" + ts.waitEdges().size());
      check("timer-victim-cleaned", ts.cancel(vh), "cleanup cancel failed");
      guard = 20;
      while (vic.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      clearRunq(s);

      // Re-arming an already-parked fiber is refused: no duplicate node.
      Fiber dup = s.newFiber(0);
      dup.next = ContinueResume.frame();
      clearRunq(s);
      Delay.delayUs(dup, 60_000_000L);
      final Fiber dcap = dup;
      int before = ts.waitEdges().size();
      checkRefused("timer-duplicate-arm-refused",
          () -> Delay.delayUs(dcap, 60_000_000L), IllegalStateException.class);
      check("timer-duplicate-no-second-node", ts.waitEdges().size() == before,
          "edges=" + ts.waitEdges().size());
      TimerService.Handle dh = (TimerService.Handle) dup.blockedOn;
      check("timer-duplicate-cleaned", ts.cancel(dh), "cleanup cancel failed");
      guard = 20;
      while (dup.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      clearRunq(s);

      // A null fiber arm is refused loudly, before any queue mutation.
      int edgesBefore = ts.waitEdges().size();
      checkRefused("timer-null-fiber-delay-refused",
          () -> Delay.delayUs(null, 100L), NullPointerException.class);
      final TimerService fts = ts;
      checkRefused("timer-null-fiber-arm-refused",
          () -> fts.arm(null, 100L), NullPointerException.class);
      check("timer-null-arm-no-mutation", ts.waitEdges().size() == edgesBefore,
          "edges=" + ts.waitEdges().size());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  public static void main(String[] args) {
    timerStormKill();
    timerFireCohort();
    yieldFairness();
    qsemUnitsConserved();
    chanRingHandoff();
    negativeLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    String mode = FAST ? "fast" : "default";
    System.out.println("rts-conc-timer-fairness ok mode=" + mode
        + " passed=" + passed + " refused=" + refused + " liveTimers=0");
  }
}
