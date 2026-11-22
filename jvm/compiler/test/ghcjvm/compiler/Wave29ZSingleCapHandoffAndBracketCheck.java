// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Capability;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HsException;
import ghcjvm.rts.KillThreadOps;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.StmTxn;
import ghcjvm.rts.ThreadId;
import ghcjvm.rts.TimerService;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29Z Gate-1 check: direct single-capability fiber handoff, intrusive
 * 1-waiter {@code MVar} park/wake, and synchronous {@code bracket_} /
 * {@code timeout} fast paths for the remaining Tier-3 cells
 * ({@code exception-catch-unwind}, {@code mvar-pingpong},
 * {@code thread-ring}, {@code atomic-primops-cas} {@code ->} {@code < 2.0x}).
 *
 * <ul>
 *   <li>Lock-held park parity: contended {@code takeMVar}/{@code putMVar}
 *       ping-pong and the token ring behave exactly (values, states,
 *       {@code blockedOn}) while the {@code Fiber}-embedded waiter node is
 *       reused — zero {@code Waiter} allocations across the steady state.</li>
 *   <li>Timer cancel-before-fire direct wake: on a single capability with the
 *       owning carrier dispatching, {@code TimerService.cancel} detaches and
 *       requeues inline (no {@code MessageWakeup}, empty inbox); otherwise
 *       the exact message fallback applies and a later drain readies the
 *       fiber. Double cancel stays {@code false}.</li>
 *   <li>Wrapper reuse: the synchronous {@code raiseIO#} rethrow path and the
 *       same-scheduler {@code killThread#}/{@code throwTo} path share one
 *       fiber-private {@code USER} wrapper per identical payload; a 64-deep
 *       {@code Mask}/{@code Catch} nest (the {@code syncRound 64} shape)
 *       unwinds to the handler with the payload intact.</li>
 * </ul>
 *
 * <p>Timing is report-only (never a gate): each kernel prints
 * {@code w29z-time key=<k> cap=<1|multi> nsPerOp=<d>}. Wave 29Z ships
 * unconditionally (no kill switch, no new {@code -Dghcjvm.*} property);
 * before/after comparison uses a git-stash A/B of the RTS edits.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED
 * -Dghcjvm.fastRuntime=true -Xmx1g -cp
 * <rts>:<rts-test>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave29ZSingleCapHandoffAndBracketCheck}.
 */
public final class Wave29ZSingleCapHandoffAndBracketCheck {
  private Wave29ZSingleCapHandoffAndBracketCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static final List<String> TIMINGS = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    total++;
    if (!ok) {
      throw new AssertionError("FAILED: " + name + " :: " + detail);
    }
    passed++;
    System.out.println("ok - " + name);
  }

  private static int passed;
  private static int total;

  private static boolean fastProbes() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
  }

  /** Wave 29Z ships unconditionally (no kill switch); before/after uses git-stash A/B. */
  private static String modeTag() {
    return "on";
  }

  @SuppressWarnings("unchecked")
  private static List<String> noTrace() throws Exception {
    java.lang.reflect.Field f = StmTxn.class.getDeclaredField("NO_TRACE");
    f.setAccessible(true);
    return (List<String>) f.get(null);
  }

  private static void bindCarrier(Scheduler s, int cap) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("bindCarrier", int.class);
    m.setAccessible(true);
    m.invoke(s, cap);
  }

  private static void unbindCarrier(Scheduler s, int cap) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("unbindCarrier", int.class);
    m.setAccessible(true);
    m.invoke(s, cap);
  }

  private static long waiterAllocations() throws Exception {
    java.lang.reflect.Method m = MVar.class.getDeclaredMethod("waiterAllocations");
    m.setAccessible(true);
    return (Long) m.invoke(null);
  }

  private static Object wrapCached(Fiber f, Object payload) throws Exception {
    java.lang.reflect.Method m = Fiber.class.getDeclaredMethod("wrapUserException", Object.class);
    m.setAccessible(true);
    return m.invoke(f, payload);
  }

  private static void setDispatching(Capability cap, Fiber f) throws Exception {
    java.lang.reflect.Field fld = Capability.class.getDeclaredField("dispatchingFiber");
    fld.setAccessible(true);
    fld.set(cap, f);
  }

  private static boolean inboxEmpty(Capability cap) throws Exception {
    java.lang.reflect.Field fld = Capability.class.getDeclaredField("inbox");
    fld.setAccessible(true);
    return ((java.util.Collection<?>) fld.get(cap)).isEmpty();
  }

  private static void drain(Scheduler s) {
    s.caps.get(0).drainInbox();
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  /** Probe-first put (the compiled {@code putMVar#} shape). */
  private static int putOp(Scheduler s, Fiber f, MVar mv, Object v) {
    enterRunning(f);
    if (fastProbes() && mv.tryPutSyncFast(f, v)) {
      drain(s);
      return Abi.CONTINUE;
    }
    f.r[1] = v;
    int st = mv.put(f);
    if (st == Abi.CONTINUE) {
      drain(s);
    }
    return st;
  }

  /** Probe-first take (the compiled {@code takeMVar#} shape). */
  private static Object takeOp(Scheduler s, Fiber f, MVar mv) {
    enterRunning(f);
    if (fastProbes()) {
      Object o = mv.tryTakeSyncFast(f);
      if (o != MVar.FAST_MISS) {
        drain(s);
        return o;
      }
    }
    int st = mv.take(f);
    if (st == Abi.CONTINUE) {
      drain(s);
      return f.r[0];
    }
    return MVar.FAST_MISS;
  }

  /** Fresh single- or multi-cap decision-mode scheduler. Caller must reset after. */
  private static Scheduler capScheduler(String capMode) {
    if (capMode.equals("multi")) {
      RtsSwitchPoints.invalidateSingleCapability();
    } else {
      RtsSwitchPoints.resetForTests();
    }
    return new Scheduler(1);
  }

  private static Capability cap0(Scheduler s) {
    return s.caps.get(0);
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static void parkTakeFrame(Fiber f) {
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
  }

  // ------------------------------------------------------------ Track 1: lock-held park parity + waiter reuse

  /** Strict-alternation ping-pong through the lock-held park with zero waiter growth. */
  private static void mvarPingPongDirect(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      Capability cap = s.caps.get(0);
      MVar ma = new MVar();
      MVar mb = new MVar();
      Fiber a = mounted(s, cap);
      Fiber b = mounted(s, cap);
      Fiber seed = mounted(s, cap);
      parkTakeFrame(a);
      parkTakeFrame(b);
      String tag = "w29z-pingpong[" + capMode + "]";
      check(tag + ":park-a", takeOp(s, a, ma) == MVar.FAST_MISS
          && a.state == FiberState.BLOCKED && a.blockedOn == ma, "a=" + a.state);
      check(tag + ":park-b", takeOp(s, b, mb) == MVar.FAST_MISS
          && b.state == FiberState.BLOCKED && b.blockedOn == mb, "b=" + b.state);
      int v = 1000;
      check(tag + ": seed hands off",
          putOp(s, seed, ma, v) == Abi.CONTINUE && a.state == FiberState.READY
              && ((Integer) a.r[0]) == v,
          "a=" + a.state + " r0=" + a.r[0]);
      long allocBefore = waiterAllocations();
      int rounds = 100;
      for (int k = 0; k < rounds; k++) {
        check(tag + ":a-put", putOp(s, a, mb, v + 1) == Abi.CONTINUE
            && b.state == FiberState.READY && ((Integer) b.r[0]) == v + 1,
            "k=" + k + " b=" + b.state);
        check(tag + ":a-retake", takeOp(s, a, ma) == MVar.FAST_MISS
            && a.state == FiberState.BLOCKED && a.blockedOn == ma, "k=" + k);
        check(tag + ":b-put", putOp(s, b, ma, v + 2) == Abi.CONTINUE
            && a.state == FiberState.READY && ((Integer) a.r[0]) == v + 2,
            "k=" + k + " a=" + a.state);
        check(tag + ":b-retake", takeOp(s, b, mb) == MVar.FAST_MISS
            && b.state == FiberState.BLOCKED && b.blockedOn == mb, "k=" + k);
        v += 2;
      }
      check(tag + ": exact final " + (1000 + 2 * rounds),
          v == 1000 + 2 * rounds && ((Integer) a.r[0]) == v, "v=" + v + " r0=" + a.r[0]);
      // Intrusive 1-waiter slot: the steady-state loop reuses both fibers'
      // embedded waiter nodes, so the allocation counter must not move.
      check(tag + ": zero waiter growth",
          waiterAllocations() == allocBefore, "delta=" + (waiterAllocations() - allocBefore));
    } catch (Throwable t) {
      check("w29z-pingpong[" + capMode + "]: round", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ Track 2: timer cancel direct wake

  /**
   * Cancel-before-fire on a single capability detaches inline (no inbox
   * message); without a dispatch in progress the exact message fallback
   * applies and a drain readies the fiber.
   */
  private static void timerCancelDirect(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      s.attachTimers(new TimerService(TimerService.Mode.REAL, noTrace()));
      bindCarrier(s, 0);
      try {
        Capability cap = cap0(s);
        String tag = "w29z-timercancel[" + capMode + "]";
        Fiber runner = mounted(s, cap);
        parkTakeFrame(runner);
        enterRunning(runner);
        // Simulate a dispatch in progress on this carrier so the direct gate
        // can hold; the gate otherwise matches postHandoffWake exactly.
        setDispatching(cap, runner);
        Fiber w = mounted(s, cap);
        parkTakeFrame(w);
        enterRunning(w);
        TimerService timers = s.timers();
        TimerService.Handle h = timers.arm(w, 60_000L);
        check(tag + ": arm parks", w.state == FiberState.BLOCKED && w.blockedOn == h,
            "state=" + w.state);
        check(tag + ": cancel wins", timers.cancel(h), "cancel=false");
        if (capMode.equals("single")) {
          check(tag + ": direct wake ready, inbox empty",
              w.state == FiberState.READY && w.blockedOn == null && inboxEmpty(cap),
              "state=" + w.state + " blockedOn=" + w.blockedOn);
        } else {
          check(tag + ": fallback parks for drain",
              w.state == FiberState.BLOCKED && !inboxEmpty(cap),
              "state=" + w.state);
          drain(s);
          check(tag + ": drain readies", w.state == FiberState.READY && w.blockedOn == null,
              "state=" + w.state);
        }
        check(tag + ": double cancel false", !timers.cancel(h), "second cancel won");
        // Gate-off control: no dispatch in progress forces the message path.
        setDispatching(cap, null);
        Fiber w2 = mounted(s, cap);
        parkTakeFrame(w2);
        enterRunning(w2);
        TimerService.Handle h2 = timers.arm(w2, 60_000L);
        check(tag + ": re-arm parks", w2.state == FiberState.BLOCKED && w2.blockedOn == h2,
            "state=" + w2.state);
        check(tag + ": fallback cancel wins", timers.cancel(h2), "cancel=false");
        check(tag + ": fallback needs drain",
            w2.state == FiberState.BLOCKED && !inboxEmpty(cap), "state=" + w2.state);
        drain(s);
        check(tag + ": fallback drain readies",
            w2.state == FiberState.READY && w2.blockedOn == null, "state=" + w2.state);
        check(tag + ": double cancel false (fallback)", !timers.cancel(h2), "second cancel won");
        setDispatching(cap, null);
      } finally {
        unbindCarrier(s, 0);
      }
    } catch (Throwable t) {
      check("w29z-timercancel[" + capMode + "]: round", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ Track 3: wrapper reuse + 64-deep unwind

  /** Same-payload kills and raises share one fiber-private USER wrapper. */
  private static void wrapperReuse(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      bindCarrier(s, 0);
      try {
        String tag = "w29z-wrapper[" + capMode + "]";
        Capability cap = cap0(s);
        Fiber target = s.newFiber(0);
        target.mountedCap = cap;
        parkTakeFrame(target);
        enterRunning(target);
        Fiber sender = s.newFiber(0);
        sender.mountedCap = cap;
        parkTakeFrame(sender);
        enterRunning(sender);
        Object closure = new Object();
        ThreadId tid = ThreadId.forFiber(target);
        int st1 = KillThreadOps.killThread(sender, tid, closure);
        check(tag + ": first kill delivered",
            st1 == Abi.CONTINUE && target.raised != null && target.raised.payload() == closure,
            "st=" + st1 + " raised=" + target.raised);
        HsException first = target.raised;
        check(tag + ": raised matches cache",
            wrapCached(target, closure) == first, "cache=" + wrapCached(target, closure));
        // Reset the delivery latch so the second kill re-delivers cleanly.
        target.deliveringAsync = false;
        target.raised = null;
        Fiber sender2 = s.newFiber(0);
        sender2.mountedCap = cap;
        parkTakeFrame(sender2);
        enterRunning(sender2);
        int st2 = KillThreadOps.killThread(sender2, tid, closure);
        check(tag + ": second kill delivered",
            st2 == Abi.CONTINUE && target.raised != null && target.raised.payload() == closure,
            "st=" + st2 + " raised=" + target.raised);
        check(tag + ": identical payload reuses wrapper", target.raised == first,
            "raised=" + target.raised + " first=" + first);
        Object other = new Object();
        check(tag + ": new payload installs new wrapper",
            wrapCached(target, other) != first
                && ((HsException) wrapCached(target, other)).payload() == other,
            "cache");
      } finally {
        unbindCarrier(s, 0);
      }
    } catch (Throwable t) {
      check("w29z-wrapper[" + capMode + "]: round", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * 64-deep {@code Mask}/{@code Catch} nest (the {@code syncRound 64} shape):
   * one synchronous raise unwinds through every level to the handler with
   * the payload intact, and re-raising reuses the wrapper.
   */
  private static void bracketUnwind64(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String tag = "w29z-bracket64[" + capMode + "]";
      Fiber f = new Fiber(50_000, 1 << 20, false);
      f.pushInfo(Stop.frame(0, 0));
      for (int k = 0; k < 64; k++) {
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          check(tag + ": mask reserve", false, "k=" + k);
          return;
        }
        if (!CatchFrame.push(f, CatchFrame.standardTrampoline(), Abi.MASKED_INTERRUPTIBLE)) {
          check(tag + ": catch reserve", false, "k=" + k);
          return;
        }
      }
      Object payload = new Object();
      int st = ghcjvm.rts.RaiseOps.raise(f, payload);
      check(tag + ": raise returns RAISE", st == Abi.RAISE, String.valueOf(st));
      check(tag + ": payload intact",
          f.raised != null && f.raised.payload() == payload, "raised=" + f.raised);
      HsException before = f.raised;
      int again = ghcjvm.rts.RaiseOps.raise(f, payload);
      check(tag + ": re-raise returns RAISE", again == Abi.RAISE, String.valueOf(again));
      check(tag + ": re-raise reuses wrapper", f.raised == before,
          String.valueOf(f.raised));
      check(tag + ": handler on top", f.topInfo() == CatchFrame.frame()
          || CatchFrame.isFrame(f.topInfo()), "top=" + f.topInfo());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ timings (report-only)

  private static void timeOps(
      String key, String cap, String probe, int warm, int meas, Runnable op) {
    for (int i = 0; i < warm; i++) {
      op.run();
    }
    System.gc();
    try {
      Thread.sleep(100);
    } catch (InterruptedException ignored) {
    }
    int reps = 3;
    double[] samples = new double[reps];
    for (int r = 0; r < reps; r++) {
      long t0 = System.nanoTime();
      for (int i = 0; i < meas; i++) {
        op.run();
      }
      long t1 = System.nanoTime();
      samples[r] = (double) (t1 - t0) / (double) meas;
    }
    java.util.Arrays.sort(samples);
    String line =
        "w29z-time key=" + key + " cap=" + cap + " mode=" + modeTag() + " probe=" + probe
            + " nsPerOp=" + String.format("%.3f", samples[0])
            + " medNs=" + String.format("%.3f", samples[reps / 2])
            + " maxNs=" + String.format("%.3f", samples[reps - 1]);
    System.out.println(line);
    TIMINGS.add(line);
  }

  /** Warm wall-clock for every kernel shape. Report-only. */
  private static void timings(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      s.attachTimers(new TimerService(TimerService.Mode.REAL, noTrace()));
      String probe = fastProbes() ? "fast" : "slow";
      // 1. Parked handoff round trips (put wakes + take parks, Track-1 path).
      {
        MVar ma = new MVar();
        MVar mb = new MVar();
        Fiber a = mounted(s, cap0(s));
        Fiber b = mounted(s, cap0(s));
        Fiber seedF = mounted(s, cap0(s));
        parkTakeFrame(a);
        parkTakeFrame(b);
        a.fuel = 1_000_000L;
        b.fuel = 1_000_000L;
        seedF.fuel = 1_000_000L;
        takeOp(s, a, ma);
        takeOp(s, b, mb);
        putOp(s, seedF, ma, 0);
        drain(s);
        final int[] vv = new int[1];
        Runnable roundTrip =
            () -> {
              enterRunning(a);
              a.r[1] = vv[0] + 1;
              if (mb.put(a) != Abi.CONTINUE) {
                throw new IllegalStateException("handoff a put");
              }
              drain(s);
              enterRunning(a);
              if (ma.take(a) != Abi.BLOCK) {
                throw new IllegalStateException("handoff a retake");
              }
              enterRunning(b);
              b.r[1] = vv[0] + 2;
              if (ma.put(b) != Abi.CONTINUE) {
                throw new IllegalStateException("handoff b put");
              }
              drain(s);
              enterRunning(b);
              if (mb.take(b) != Abi.BLOCK) {
                throw new IllegalStateException("handoff b retake");
              }
              vv[0] += 2;
            };
        timeOps("handoff-roundtrip", capMode, probe, 2_000, 5_000, roundTrip);
        check("w29z-time[" + capMode + "]: handoff value sane",
            vv[0] == 2 * (2_000 + 3 * 5_000), "v=" + vv[0]);
      }
      // 2. Timer arm + cancel-before-fire (the timeout shape).
      {
        TimerService timers = s.timers();
        Fiber w = mounted(s, cap0(s));
        parkTakeFrame(w);
        w.fuel = 1_000_000L;
        Runnable armCancel =
            () -> {
              enterRunning(w);
              TimerService.Handle h = timers.arm(w, 60_000L);
              if (!timers.cancel(h)) {
                throw new IllegalStateException("cancel lost");
              }
              drain(s);
              w.state = FiberState.READY;
              w.blockedOn = null;
              w.waitToken = null;
            };
        timeOps("timer-arm-cancel", capMode, probe, 2_000, 5_000, armCancel);
      }
    } catch (Throwable t) {
      check("w29z-time[" + capMode + "]: timings", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Runs every section in-process; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    TIMINGS.clear();
    passed = 0;
    total = 0;
    System.out.println("w29z-mode " + modeTag() + " probes=" + (fastProbes() ? "fast" : "slow"));
    mvarPingPongDirect("single");
    timerCancelDirect("single");
    wrapperReuse("single");
    bracketUnwind64("single");
    mvarPingPongDirect("multi");
    timerCancelDirect("multi");
    wrapperReuse("multi");
    bracketUnwind64("multi");
    timings("single");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave29z-singlecap-handoff-and-bracket-cases " + passed + "/" + total);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave29z-singlecap-handoff-and-bracket-cases ok");
  }
}
