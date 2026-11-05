// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Focused {@code delay#} BLOCK-resume proof (Goal 0024 D1).
 *
 * <p>Modes: {@code all} (default) proves the frozen numeric policy
 * (ceiling, {@code us <= 0 -> 0}, saturation) over VIRTUAL timers,
 * park/fire/resume through the owned {@link Scheduler#stepCapability}
 * loop (VIRTUAL + REAL with the StmCheck {@code timersReal} tolerance
 * precedent), the throwTo-vs-delay matrix ({@code UNMASKED}, {@code
 * MI}, {@code MU} x pre/post-fire, plus the MI non-interruptible
 * different-wait), shutdown {@code RESOURCE_CLOSED} settlement, the
 * fail-closed entry faults, and the RC-2 pair (arm without
 * a ResumePoint {@code f.next} refuses early naming RC-2 with no
 * mutation; next-before-arm blocks and resumes to DONE). {@code matrix}
 * prints the bare {@code
 * us -> ms} mapping lines for the native-differential runner.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.rts.DelayCheck [all|matrix]}.
 */
public final class DelayCheck {
  private DelayCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  /** Frozen ceiling literals: {@code us <= 0 -> 0}, else {@code (us-1)/1000+1}. */
  private static final long[][] NUMERIC = {
    {-1000000L, 0L},
    {-1000L, 0L},
    {-1L, 0L},
    {0L, 0L},
    {1L, 1L},
    {999L, 1L},
    {1000L, 1L},
    {1001L, 2L},
    {1500L, 2L},
    {1999L, 2L},
    {2000L, 2L},
    {2001L, 3L},
    {1000000L, 1000L},
    {1000001L, 1001L},
    {20000L, 20L},
    {60000000L, 60000L},
    // Saturation boundary: the naive (us+999)/1000 wraps negative at
    // Long.MAX_VALUE-998; the frozen division-first form stays positive.
    {9223372036854774807L, 9223372036854775L}, // MAX-1000
    {9223372036854774808L, 9223372036854775L}, // MAX-999
    {9223372036854774809L, 9223372036854775L}, // MAX-998
    {9223372036854775806L, 9223372036854776L}, // MAX-1
    {9223372036854775807L, 9223372036854776L}, // MAX
  };

  private static void numericPolicy() {
    for (long[] row : NUMERIC) {
      long us = row[0];
      long wantMs = row[1];
      Scheduler s = new Scheduler(1);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      long now = ts.now();
      int st = Delay.delayUs(f, us);
      Object blocked = f.blockedOn;
      long gotMs = blocked instanceof TimerService.Handle h ? h.deadline - now : Long.MIN_VALUE;
      check("numeric: delayUs returns BLOCK us=" + us, st == Abi.BLOCK, "st=" + st);
      check("numeric: deadline us=" + us + " ms=" + wantMs,
          gotMs == wantMs, "gotMs=" + gotMs);
      check("numeric: parked off runq us=" + us,
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      s.shutdown();
    }
  }

  private static void neverEarlyLegs() {
    long[][] legs = {{1L, 1L}, {1001L, 2L}, {2000L, 2L}};
    for (long[] leg : legs) {
      long us = leg[0];
      long ms = leg[1];
      Scheduler s = new Scheduler(1);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      Delay.delayUs(f, us);
      ts.advanceVirtual(ms - 1);
      check("legs: no fire before deadline us=" + us,
          !s.trace.contains("timer-fire"), s.trace.toString());
      ts.advanceVirtual(1);
      check("legs: fires at deadline us=" + us,
          s.trace.contains("timer-fire"), s.trace.toString());
      s.shutdown();
    }
  }

  private static void zeroParksAndFires() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 0L);
      check("zero: BLOCK", st == Abi.BLOCK, "st=" + st);
      check("zero: parked (yields at least once)",
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      ts.advanceVirtual(0);
      check("zero: fires at now", s.trace.contains("timer-fire"), s.trace.toString());
      s.caps.get(0).drainInbox();
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("zero: resumes to DONE", f.state == FiberState.DONE
          && f.blockedOn == null && f.waitToken == null, "state=" + f.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  private static void virtualParkFireResume() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 1500L);
      check("virtual: BLOCK", st == Abi.BLOCK, "st=" + st);
      check("virtual: parked off runq",
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      check("virtual: pre-fire step dispatches nothing",
          !s.stepCapability(0), "trace=" + s.trace);
      ts.advanceVirtual(1);
      check("virtual: no fire at 1ms", !s.trace.contains("timer-fire"), s.trace.toString());
      ts.advanceVirtual(1);
      check("virtual: fires at 2ms", s.trace.contains("timer-fire"), s.trace.toString());
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("virtual: wake applied and resumed to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null
              && s.trace.stream().anyMatch(t -> t.startsWith("wakeup ")),
          "state=" + f.state + " trace=" + s.trace);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  private static void realFireThroughStep() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.REAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      long start = System.nanoTime();
      int st = Delay.delayUs(f, 20000L);
      check("real: BLOCK", st == Abi.BLOCK, "st=" + st);
      long deadline = System.nanoTime() + 5_000_000_000L;
      while (f.state != FiberState.DONE && System.nanoTime() < deadline) {
        s.stepCapability(0);
        Thread.sleep(5);
      }
      long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
      check("real: fires through step ingress",
          s.trace.contains("timer-fire"), "trace=" + s.trace);
      check("real: resumes to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state);
      // StmCheck timersReal precedent: deadline + 50ms tolerance + slack; plus a
      // floor proving the fiber actually waited instead of firing instantly.
      check("real: elapsed within 20+50+30ms",
          elapsedMs <= 20 + 50 + 30, "elapsedMs=" + elapsedMs);
      check("real: elapsed floor 5ms", elapsedMs >= 5, "elapsedMs=" + elapsedMs);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static void steps(Scheduler s, int cap, int n) {
    for (int i = 0; i < n; i++) {
      s.stepCapability(cap);
    }
  }

  private static final class Cont extends Code {
    final Info self = Info.block(this, 0, Abi.RETURN_POINT, "delay-cont", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class TakesException extends Code {
    final AtomicBoolean saw;
    Info self;

    TakesException(AtomicBoolean saw) {
      this.saw = saw;
    }

    @Override
    public int run(int label, Fiber f) {
      // USER catch# delivers payload(), not the HsException wrapper.
      saw.set(!(f.r[0] instanceof HsException));
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static String maskName(int mask) {
    return switch (mask) {
      case Abi.UNMASKED -> "UNMASKED";
      case Abi.MASKED_INTERRUPTIBLE -> "MI";
      case Abi.MASKED_UNINTERRUPTIBLE -> "MU";
      default -> "mask" + mask;
    };
  }

  private static void throwToPreFire(int mask) {
    String tag = "pre-" + maskName(mask);
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "delay-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, mask);
      Cont cont = new Cont();
      t.pushInfo(cont.self);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = mask;
      t.next = ContinueResume.frame();
      int st = Delay.delayUs(t, 60000000L);
      check(tag + ": BLOCK", st == Abi.BLOCK, "st=" + st);
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "E-" + tag));
      if (mask == Abi.MASKED_UNINTERRUPTIBLE) {
        check(tag + ": ack blocked", "blocked".equals(ack), "ack=" + ack);
        check(tag + ": held (no raise)",
            !saw.get() && t.raised == null && t.pendingAsyncCount() == 1,
            "saw=" + saw.get() + " raised=" + t.raised + " pending=" + t.pendingAsyncCount());
        check(tag + ": still parked on the timer",
            t.state == FiberState.BLOCKED && t.blockedOn instanceof TimerService.Handle,
            "state=" + t.state + " blockedOn=" + t.blockedOn);
        steps(s, 0, 20);
        check(tag + ": steps do not raise a parked MU fiber",
            !saw.get() && t.raised == null && t.pendingAsyncCount() == 1,
            "saw=" + saw.get() + " raised=" + t.raised + " pending=" + t.pendingAsyncCount());
        ts.advanceVirtual(61000L);
        check(tag + ": timer not cancelled",
            s.trace.contains("timer-fire"), s.trace.toString());
        steps(s, 0, 20);
        s.unbindCarrier(0);
        check(tag + ": fires and runs to DONE without raising",
            t.state == FiberState.DONE && !saw.get(),
            "state=" + t.state + " saw=" + saw.get());
        // Death releases held requests (ackThrowers drains pending).
        check(tag + ": death drained the held request",
            t.pendingAsyncCount() == 0, "pending=" + t.pendingAsyncCount());
      } else {
        steps(s, 0, 20);
        s.unbindCarrier(0);
        check(tag + ": ack delivered", "delivered".equals(ack), "ack=" + ack);
        check(tag + ": handler ran", saw.get(), "saw=" + saw.get());
        check(tag + ": not stranded BLOCKED",
            t.state != FiberState.BLOCKED, "state=" + t.state + " blockedOn=" + t.blockedOn);
        ts.advanceVirtual(61000L);
        check(tag + ": cancelled timer never fires",
            !s.trace.contains("timer-fire"), s.trace.toString());
        check(tag + ": no stale wake", s.staleWakeRefused == 0,
            "staleWakeRefused=" + s.staleWakeRefused);
      }
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  private static void throwToPostFire(int mask) {
    String tag = "post-" + maskName(mask);
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "delay-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, mask);
      Cont cont = new Cont();
      t.pushInfo(cont.self);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = mask;
      t.next = ContinueResume.frame();
      Delay.delayUs(t, 5000L);
      ts.advanceVirtual(5L);
      s.caps.get(0).drainInbox();
      check(tag + ": woken before throwTo",
          t.state == FiberState.READY && t.blockedOn == null,
          "state=" + t.state + " blockedOn=" + t.blockedOn);
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "E-" + tag));
      if (mask == Abi.UNMASKED) {
        steps(s, 0, 20);
        s.unbindCarrier(0);
        check(tag + ": ack delivered", "delivered".equals(ack), "ack=" + ack);
        check(tag + ": handler ran", saw.get(), "saw=" + saw.get());
        check(tag + ": done", t.state == FiberState.DONE, "state=" + t.state);
      } else {
        check(tag + ": ack blocked", "blocked".equals(ack), "ack=" + ack);
        check(tag + ": held without a wait (no raise)",
            !saw.get() && t.raised == null && t.pendingAsyncCount() == 1,
            "saw=" + saw.get() + " raised=" + t.raised + " pending=" + t.pendingAsyncCount());
        steps(s, 0, 20);
        s.unbindCarrier(0);
        check(tag + ": runs to DONE without raising",
            t.state == FiberState.DONE && !saw.get(),
            "state=" + t.state + " saw=" + saw.get());
        // Death releases held requests (ackThrowers drains pending).
        check(tag + ": death drained the held request",
            t.pendingAsyncCount() == 0, "pending=" + t.pendingAsyncCount());
      }
      check(tag + ": no stale wake", s.staleWakeRefused == 0,
          "staleWakeRefused=" + s.staleWakeRefused);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  /** MI different-wait discrimination: a non-interruptible (thunk) wait holds. */
  private static void miDifferentWait() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "delay-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.MASKED_INTERRUPTIBLE);
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      Thunk th = new Thunk(Info.thunk(new Code() {
        @Override
        public int run(int l, Fiber f) {
          return Abi.RETURN;
        }

        @Override
        public Info info(int l) {
          return Info.thunk(this, 0, "bh");
        }
      }, 0, "bh"));
      th.tryClaimForTest();
      synchronized (RtsLock.LOCK) {
        t.blockedOn = th;
        t.state = FiberState.BLOCKED;
      }
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "BH"));
      check("mi-thunk: ack blocked", "blocked".equals(ack), "ack=" + ack);
      check("mi-thunk: held",
          !saw.get() && t.raised == null && t.pendingAsyncCount() == 1,
          "saw=" + saw.get() + " raised=" + t.raised + " pending=" + t.pendingAsyncCount());
      check("mi-thunk: still on the thunk",
          t.blockedOn == th && t.state == FiberState.BLOCKED,
          "blockedOn=" + t.blockedOn + " state=" + t.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  private static void shutdownClosed() {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    int st = Delay.delayUs(f, 3600000000L);
    check("shutdown: BLOCK", st == Abi.BLOCK, "st=" + st);
    ts.shutdown();
    s.caps.get(0).drainInbox();
    List<AsyncReq> pending = f.pendingAsyncSnapshot();
    check("shutdown: waiter unparked",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
    check("shutdown: RESOURCE_CLOSED request enqueued",
        pending.size() == 1
            && HsException.RESOURCE_CLOSED.equals(pending.get(0).exception.tag()),
        "pending=" + pending);
    check("shutdown: blocked-indef applied",
        s.trace.stream().anyMatch(t -> t.startsWith("blocked-indef ")),
        "trace=" + s.trace);
    s.shutdown();
    check("shutdown: scheduler shutdown settles DONE",
        f.state == FiberState.DONE, "state=" + f.state);
  }

  private static void failClosed() {
    int threw = 0;
    try {
      Delay.delayUs(null, 1L);
    } catch (NullPointerException e) {
      threw = e.getMessage() != null && e.getMessage().contains("delay") ? 1 : 0;
    }
    check("fault: null fiber refused loudly", threw == 1, "threw=" + threw);
    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int st = Delay.delayUs(bare, 1L);
    check("fault: schedulerless fiber FAULTs (never silent CONTINUE)",
        st == Abi.FAULT && bare.faultMessage() != null
            && bare.faultMessage().contains("timer"),
        "st=" + st + " fault=" + bare.faultMessage());
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    int st2 = Delay.delayUs(f, 1L);
    check("fault: missing timer service FAULTs",
        st2 == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("timer"),
        "st=" + st2 + " fault=" + f.faultMessage());
    s.shutdown();
  }

  private static Fiber checkingFiber(Scheduler s) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, true);
    f.capId = 0;
    f.yieldToScheduler = true;
    f.asyncHarness = s.caps.get(0).async;
    f.scheduler = s;
    f.pushInfo(Stop.frame(0, 0));
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(f);
      s.caps.get(0).runq.addLast(f);
      f.runQueueCap = 0;
    }
    return f;
  }

  /** Arms without installing a ResumePoint next: the RC-2 red probe. */
  private static final class DelayNoNext extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "delay-no-next", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Delay.delayUs(f, 5000L);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Next-before-arm: the production order, RC-2 green probe. */
  private static final class DelayNextFirst extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "delay-next-first", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.next = ContinueResume.frame();
      return Delay.delayUs(f, 5000L);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void rc2Red() {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    Fiber f = checkingFiber(s);
    DelayNoNext block = new DelayNoNext();
    f.next = block.self;
    // Adopted arm-validation contract: TimerService.arm routes through
    // Fiber.park, so the missing ResumePoint refuses EARLY with
    // IllegalStateException (RC-2) instead of parking-then-faulting.
    RuntimeException thrown = null;
    try {
      Dispatcher.run(f);
    } catch (RuntimeException t) {
      thrown = t;
    }
    check("rc2-red: BLOCK without ResumePoint next refuses early",
        thrown instanceof IllegalStateException, "thrown=" + thrown);
    check("rc2-red: refusal names RC-2",
        thrown != null && thrown.getMessage() != null && thrown.getMessage().contains("RC-2"),
        "thrown=" + thrown);
    check("rc2-red: refused park binds no wait",
        f.state == FiberState.RUNNING && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn + " waitToken=" + f.waitToken);
    synchronized (RtsLock.LOCK) {
      check("rc2-red: refused park leaves runq unchanged",
          s.caps.get(0).runq.contains(f), "fiber dequeued by a refused park");
    }
    check("rc2-red: refused park leaves no service edge",
        ts.waitEdges().isEmpty(), "edges=" + ts.waitEdges().size());
  }

  private static void rc2Green() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = checkingFiber(s);
      DelayNextFirst block = new DelayNextFirst();
      f.next = block.self;
      int st = Dispatcher.run(f);
      check("rc2-green: next-before-arm BLOCKs (no fault)",
          st == Abi.BLOCK, "st=" + st + " fault=" + f.faultMessage());
      ts.advanceVirtual(5L);
      check("rc2-green: fires", s.trace.contains("timer-fire"), s.trace.toString());
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("rc2-green: resumes to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  private static void matrix() {
    long[] inputs = {
      -1000000L, -1L, 0L, 1L, 999L, 1000L, 1001L, 2000L, 20000L, 100000L,
      9223372036854775807L,
    };
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    long now = ts.now();
    for (long us : inputs) {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, us);
      if (st != Abi.BLOCK || !(f.blockedOn instanceof TimerService.Handle h)) {
        System.out.println("MATRIX us=" + us + " ERROR st=" + st);
        continue;
      }
      System.out.println("MATRIX us=" + us + " ms=" + (h.deadline - now));
    }
    s.shutdown();
  }

  public static void main(String[] args) throws Exception {
    String mode = args.length == 0 ? "all" : args[0];
    if (mode.equals("matrix")) {
      matrix();
      return;
    }
    if (!mode.equals("all")) {
      throw new IllegalArgumentException("unknown mode " + mode);
    }
    numericPolicy();
    neverEarlyLegs();
    zeroParksAndFires();
    virtualParkFireResume();
    realFireThroughStep();
    throwToPreFire(Abi.UNMASKED);
    throwToPreFire(Abi.MASKED_INTERRUPTIBLE);
    throwToPreFire(Abi.MASKED_UNINTERRUPTIBLE);
    throwToPostFire(Abi.UNMASKED);
    throwToPostFire(Abi.MASKED_INTERRUPTIBLE);
    throwToPostFire(Abi.MASKED_UNINTERRUPTIBLE);
    miDifferentWait();
    shutdownClosed();
    failClosed();
    rc2Red();
    rc2Green();
    System.out.println("delay-checks " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
