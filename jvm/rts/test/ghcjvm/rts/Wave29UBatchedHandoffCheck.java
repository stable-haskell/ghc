// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 29U: chained single-lock fast dispatch batch
 * ({@link Scheduler#stepCapabilityBatch}).
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes. Default mode
 * asserts exact single-step fallback ({@code ran <= 1}) and preserved
 * {@link Scheduler#stepCapability} behavior; fast mode
 * ({@code -Dghcjvm.fastRuntime=true}) additionally proves multi-hop MVar
 * ping-pong chaining in one batch, exact {@code maxSteps} enforcement
 * (D-114), the exact 64-tick ingress cadence boundary, immediate stops on
 * root-DONE / exit-request / inbox / weak-pass / due-timer / pending
 * migration / refused candidates / terminal statuses, {@link Error} escape
 * cleanup (INV-HEAP-002), Goal 0024 D1 root-status recording, and the
 * bytecode budgets ({@code runFastDispatchBatch <= 300 B},
 * {@code runFastDispatch <= 260 B}).
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29UBatchedHandoffCheck}.
 */
public final class Wave29UBatchedHandoffCheck {
  private Wave29UBatchedHandoffCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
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

  private static void assertCapClean(String tag, Scheduler s) {
    Capability c = s.caps.get(0);
    check(tag + " marker-null", c.dispatchingFiber == null, "marker=" + c.dispatchingFiber);
    check(tag + " slot-null", c.fastDispatchAct == null, "slot=" + c.fastDispatchAct);
    check(tag + " depth-0", c.ownerActivityDepth == 0, "depth=" + c.ownerActivityDepth);
    check(tag + " thread-null", c.ownerActivityThread == null,
        "thread=" + c.ownerActivityThread);
  }

  // ---------------------------------------------------------- dispatch bodies

  private static final class YieldBody extends Code {
    final Info self;

    YieldBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class DoneBody extends Code {
    final Info self;

    DoneBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class FaultBody extends Code {
    final Info self;
    final String msg;

    FaultBody(String name, String msg) {
      this.msg = msg;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault(msg);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ExitBody extends Code {
    final Info self;

    ExitBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.EXIT_REQUEST;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ThrowErrorBody extends Code {
    final Info self;

    ThrowErrorBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("w29u-boom");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class PingPongBody extends Code {
    final Info self;
    final MVar m;
    final AtomicInteger hops;

    PingPongBody(String name, MVar m, AtomicInteger hops) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
      this.m = m;
      this.hops = hops;
    }

    @Override
    public int run(int label, Fiber f) {
      // Lockstep take/put pair: the cell is always full on entry, so this
      // turn never parks — every hop ends YIELD and stays chainable.
      int st = m.take(f);
      if (st != Abi.CONTINUE) {
        return st;
      }
      f.r[1] = f.r[0];
      st = m.put(f);
      if (st != Abi.CONTINUE) {
        return st;
      }
      hops.incrementAndGet();
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------------- entry guards

  private static void entryGuards() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber w = s.newFiber(0);
      w.next = new YieldBody("w29u-guard").self;
      check("w29u-guard-zero", s.stepCapabilityBatch(0, null, false, 0) == 0,
          "maxSteps=0 must run nothing");
      check("w29u-guard-negative", s.stepCapabilityBatch(0, null, false, -3) == 0,
          "negative maxSteps must run nothing");
      check("w29u-guard-one", s.stepCapabilityBatch(0, null, false, 1) <= 1,
          "maxSteps=1 is single-step everywhere");
      boolean threw = false;
      try {
        s.stepCapabilityBatch(7, null, false, 10);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("w29u-guard-capid", threw, "bad capId must throw like stepCapability");
      assertCapClean("w29u-guard", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    // A stopped scheduler runs nothing (own instance: shutdown is terminal).
    Scheduler t = new Scheduler(1);
    t.bindCarrier(0);
    try {
      Fiber w = t.newFiber(0);
      w.next = new YieldBody("w29u-guard-stopped").self;
      t.shutdown();
      check("w29u-guard-stopped", t.stepCapabilityBatch(0, null, false, 10) == 0,
          "stopped must run nothing");
    } finally {
      unbindQuietly(t);
    }
  }

  private static void defaultFallback() {
    // Non-fast runtimes (and maxSteps == 1) never chain: at most one hop.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      for (int i = 0; i < 6; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-fallback-" + i).self;
      }
      // Warmup hop: tick 0 always takes the slow path once (cadence).
      check("w29u-fallback-warmup", s.stepCapability(0), "warmup refused");
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      if (FAST_MODE) {
        check("w29u-fallback-fast-chains", ran > 1, "fast mode must chain, ran=" + ran);
      } else {
        check("w29u-fallback-single", ran <= 1, "default mode must not chain, ran=" + ran);
      }
      assertCapClean("w29u-fallback", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // ------------------------------------------------------- ping-pong chaining

  private static void pingPongBatch() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      MVar m = new MVar();
      AtomicInteger hops = new AtomicInteger();
      Fiber a = s.newFiber(0);
      Fiber b = s.newFiber(0);
      a.next = new PingPongBody("w29u-ping", m, hops).self;
      b.next = new PingPongBody("w29u-pong", m, hops).self;
      // Pre-fill the cell with the acting fiber's register (no dispatch).
      a.r[1] = Long.valueOf(41);
      check("w29u-ping-prefill", m.put(a) == Abi.CONTINUE, "prefill refused");
      if (!FAST_MODE) {
        for (int i = 0; i < 10; i++) {
          int ran = s.stepCapabilityBatch(0, null, false, 100);
          check("w29u-ping-single-" + i, ran <= 1, "default mode must not chain");
        }
        check("w29u-ping-hops-default", hops.get() == 10, "hops=" + hops.get());
        assertCapClean("w29u-ping-default", s);
        return;
      }
      // Warmup hop through the slow path: tick 0 -> 1 (cadence boundary).
      check("w29u-ping-warmup", s.stepCapability(0), "warmup step refused");
      check("w29u-ping-warmup-hops", hops.get() == 1, "hops=" + hops.get());
      int tickBefore = c.ingressTick;
      int ran = s.stepCapabilityBatch(0, null, false, 50);
      check("w29u-ping-chained", ran == 50, "ran=" + ran);
      check("w29u-ping-hops", hops.get() == 51, "hops=" + hops.get());
      check("w29u-ping-tick", c.ingressTick == tickBefore + ran,
          "tick=" + c.ingressTick + " want=" + (tickBefore + ran));
      check("w29u-ping-live",
          a.state != FiberState.DONE && b.state != FiberState.DONE
              && a.runQueueCap == 0 && b.runQueueCap == 0,
          "a=" + a.state + "/" + a.runQueueCap + " b=" + b.state + "/" + b.runQueueCap);
      assertCapClean("w29u-ping", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void maxStepsCap() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      for (int i = 0; i < 10; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-cap-" + i).self;
      }
      // Warmup hop: tick 0 always takes the slow path once (cadence).
      check("w29u-cap-warmup", s.stepCapability(0), "warmup refused");
      int ran = s.stepCapabilityBatch(0, null, false, 3);
      if (FAST_MODE) {
        check("w29u-cap-exact", ran == 3, "ran=" + ran);
      } else {
        check("w29u-cap-single", ran <= 1, "ran=" + ran);
      }
      // D-114: a Main-style drive never crosses its cap.
      int steps = 0;
      boolean more = false;
      int guard = 0;
      while (steps < 7 && guard++ < 100) {
        int n = s.stepCapabilityBatch(0, null, false, 7 - steps);
        more = n > 0;
        if (n == 0) {
          break;
        }
        steps += n;
      }
      check("w29u-cap-d114", steps <= 7, "steps=" + steps);
      check("w29u-cap-terminates", guard < 100, "drive did not terminate");
      assertCapClean("w29u-cap", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void tickBoundary() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      for (int i = 0; i < 8; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-tick-" + i).self;
      }
      if (!FAST_MODE) {
        int ran = s.stepCapabilityBatch(0, null, false, 100);
        check("w29u-tick-single", ran <= 1, "ran=" + ran);
        assertCapClean("w29u-tick-default", s);
        return;
      }
      // Park the tick right before the cadence boundary: hops at tick 62
      // and 63 run, then the batch stops exactly at tick 64 so the periodic
      // ingress runs on its tick.
      c.ingressTick = 62;
      int ran = s.stepCapabilityBatch(0, null, false, 1000);
      check("w29u-tick-stop", ran == 2, "ran=" + ran);
      check("w29u-tick-at-64", c.ingressTick == 64, "tick=" + c.ingressTick);
      assertCapClean("w29u-tick", s);
      // The next batch takes the slow path once (ingress + one hop).
      int ran2 = s.stepCapabilityBatch(0, null, false, 1000);
      check("w29u-tick-ingress", ran2 == 1, "ran2=" + ran2);
      check("w29u-tick-after", c.ingressTick == 65, "tick=" + c.ingressTick);
      assertCapClean("w29u-tick-2", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // ------------------------------------------------------- stop conditions

  private static void rootDoneStops() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber root = s.newRoot(0, 1000, 64, false, new DoneBody("w29u-root-done").self, false);
      check("w29u-root-step", s.stepCapability(0), "root step refused");
      check("w29u-root-done", root.state == FiberState.DONE, "state=" + root.state);
      for (int i = 0; i < 6; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-root-w-" + i).self;
      }
      // A DONE root with stopOnRootDone ends the batch after one hop.
      int ran = s.stepCapabilityBatch(0, root, true, 100);
      check("w29u-root-stop", ran == 1, "ran=" + ran);
      assertCapClean("w29u-root", s);
      // Without stopOnRootDone the same queue chains fully (fast mode).
      int ran2 = s.stepCapabilityBatch(0, root, false, 100);
      if (FAST_MODE) {
        check("w29u-root-nostop", ran2 > 1, "ran2=" + ran2);
      } else {
        check("w29u-root-nostop-single", ran2 <= 1, "ran2=" + ran2);
      }
      assertCapClean("w29u-root-2", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void exitRequestStops() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      for (int i = 0; i < 6; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-exitreq-" + i).self;
      }
      check("w29u-exitreq-warmup", s.stepCapability(0), "warmup refused");
      s.exitRequest = new RuntimeExitControl.Request(0, true, RuntimeExitControl.Kind.EXIT);
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      if (FAST_MODE) {
        // One hop runs, then the published request stops the chain.
        check("w29u-exitreq-stop", ran == 1, "ran=" + ran);
      } else {
        check("w29u-exitreq-single", ran <= 1, "ran=" + ran);
      }
      assertCapClean("w29u-exitreq", s);
    } finally {
      s.exitRequest = null;
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void inboxStops() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      for (int i = 0; i < 4; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-inbox-" + i).self;
      }
      Fiber target = s.newFiber(0);
      target.next = new YieldBody("w29u-inbox-target").self;
      check("w29u-inbox-warmup", s.stepCapability(0), "warmup refused");
      // A stale-token handoff raises the inbox without touching the target.
      s.postToOwner(target,
          new MessageHandOffComplete(target, new Object(), Integer.valueOf(0)));
      check("w29u-inbox-raised", c.inboxPending, "inbox not pending");
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      check("w29u-inbox-single", ran <= 1, "ran=" + ran);
      check("w29u-inbox-drained", c.inbox.isEmpty() && !c.inboxPending,
          "size=" + c.inbox.size() + " pending=" + c.inboxPending);
      check("w29u-inbox-target-live", target.state != FiberState.DONE,
          "state=" + target.state);
      assertCapClean("w29u-inbox", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void weakPassStops() {
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    try {
      s.attachProgram(new Linker(Map.of()));
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError("attachProgram refused", e);
    }
    s.bindCarrier(0);
    try {
      for (int i = 0; i < 4; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-weak-" + i).self;
      }
      check("w29u-weak-warmup", s.stepCapability(0), "warmup refused");
      Weak.requestPass();
      check("w29u-weak-owed", Weak.isPendingPass(), "no pass owed");
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      check("w29u-weak-single", ran <= 1, "ran=" + ran);
      assertCapClean("w29u-weak", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      Weak.resetForTest();
    }
  }

  private static void timerDueStops() throws Exception {
    Scheduler s = new Scheduler(1);
    // REAL clock: a short deadline outlives the sleep below, so the timer
    // is due but unfired at batch entry (a zero delay would settle on the
    // spot inside arm and never populate the deadline queue).
    TimerService ts = new TimerService(TimerService.Mode.REAL, StmTxn.NO_TRACE);
    s.attachTimers(ts);
    s.bindCarrier(0);
    try {
      for (int i = 0; i < 4; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-timer-" + i).self;
      }
      Fiber sleeper = s.newFiber(0);
      sleeper.next = ContinueResume.frame();
      // Warmup first: a slow step would fire an already-due timer.
      check("w29u-timer-warmup", s.stepCapability(0), "warmup refused");
      TimerService.Handle h = ts.arm(sleeper, 5L);
      Thread.sleep(250L);
      check("w29u-timer-due", s.timers().hasDueFast(), "timer not due");
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      check("w29u-timer-single", ran <= 1, "ran=" + ran);
      assertCapClean("w29u-timer", s);
      h.cancel(sleeper, h.edge);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void migrationStops() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      for (int i = 0; i < 4; i++) {
        Fiber w = s.newFiber(0);
        w.next = new YieldBody("w29u-mig-" + i).self;
      }
      Fiber m = s.newFiber(0);
      m.next = new YieldBody("w29u-mig-target").self;
      check("w29u-mig-warmup", s.stepCapability(0), "warmup refused");
      // Defer a same-cap migration behind an open outer activity.
      OwnerActivity outer = s.beginOwnerActivity(c);
      try {
        s.migrate(m, 0);
        int ran = s.stepCapabilityBatch(0, null, false, 100);
        check("w29u-mig-single", ran <= 1, "ran=" + ran);
        // The outer activity is still open here (depth 1); only the fused
        // marker and the pooled slot must be clean.
        check("w29u-mig-marker-null", c.dispatchingFiber == null,
            "marker=" + c.dispatchingFiber);
        check("w29u-mig-slot-null", c.fastDispatchAct == null,
            "slot=" + c.fastDispatchAct);
        outer.markNormal();
      } finally {
        outer.close();
      }
      // The deferred migration settles on the outer close (same cap).
      check("w29u-mig-settled", m.capId == 0, "cap=" + m.capId);
      assertCapClean("w29u-mig-settled", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void faultedCandidateStops() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      Fiber good = s.newFiber(0);
      good.next = new YieldBody("w29u-cand-good").self;
      Fiber bad = s.newFiber(0);
      bad.next = new YieldBody("w29u-cand-bad").self;
      bad.fault("w29u-foreign-boom");
      check("w29u-cand-warmup", s.stepCapability(0), "warmup refused");
      // Requeue order for the chain probe: good at head, faulted behind it.
      synchronized (RtsLock.LOCK) {
        c.runq.remove(good);
        good.runQueueCap = -1;
        c.runq.remove(bad);
        bad.runQueueCap = -1;
        c.runq.addLast(good);
        good.runQueueCap = 0;
        c.runq.addLast(bad);
        bad.runQueueCap = 0;
      }
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      check("w29u-cand-stop", ran == 1, "ran=" + ran);
      // The faulted candidate is restored to the head untouched, never DONE.
      check("w29u-cand-head", c.runq.peekFirst() == bad, "head=" + c.runq.peekFirst());
      check("w29u-cand-queued", bad.runQueueCap == 0 && bad.state != FiberState.DONE,
          "cap=" + bad.runQueueCap + " state=" + bad.state);
      check("w29u-cand-msg", "w29u-foreign-boom".equals(bad.faultMessage()),
          "fault=" + bad.faultMessage());
      assertCapClean("w29u-cand", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // --------------------------------------------- terminal statuses and Error

  private static void terminalStops() {
    // DONE / FAULT / EXIT_REQUEST heads end the batch through the exact
    // slow arms (D-101 / D-170 revert-before-release preserved).
    Code[] bodies = {
      new DoneBody("w29u-term-done"),
      new FaultBody("w29u-term-fault", "w29u-term-boom"),
      new ExitBody("w29u-term-exit"),
    };
    int[] want = {Abi.DONE, Abi.FAULT, Abi.EXIT_REQUEST};
    for (int k = 0; k < bodies.length; k++) {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability c = s.caps.get(0);
        // Sacrificial head first: the warmup consumes tick 0 (slow path)
        // and requeues it at the tail, so the terminal turn below runs
        // inside the real batch loop.
        Fiber pad = null;
        if (FAST_MODE) {
          pad = s.newFiber(0);
          pad.next = new YieldBody("w29u-term-pad-" + k).self;
        }
        Fiber term = s.newFiber(0);
        term.next = bodies[k].info(0);
        Fiber y = s.newFiber(0);
        y.next = new YieldBody("w29u-term-y-" + k).self;
        if (FAST_MODE) {
          check("w29u-term-warmup-" + k, s.stepCapability(0), "warmup refused");
        }
        int ran = s.stepCapabilityBatch(0, null, false, 100);
        if (k == 0 && FAST_MODE) {
          // Wave 29V: clean DONE in fast mode fuses and chains directly into
          // the next ready fiber until the tick-64 ingress boundary.
          check("w29u-term-stop-" + k, ran > 1 && ran <= 63, "ran=" + ran);
        } else {
          check("w29u-term-stop-" + k, ran == 1, "ran=" + ran);
        }
        check("w29u-term-done-" + k, term.state == FiberState.DONE,
            "state=" + term.state);
        check("w29u-term-next-queued-" + k, y.runQueueCap == 0,
            "cap=" + y.runQueueCap);
        if (k == 1) {
          check("w29u-term-fault-msg", "w29u-term-boom".equals(term.faultMessage()),
              "fault=" + term.faultMessage());
        }
        if (want[k] == Abi.DONE || want[k] == Abi.FAULT) {
          // Root-status recording is covered separately; terminal fibers
          // still publish through the exact slow arm.
          check("w29u-term-exit-clean-" + k, s.exitRequest == null,
              "req=" + s.exitRequest);
        }
        assertCapClean("w29u-term-" + k, s);
      } finally {
        unbindQuietly(s);
        s.shutdown();
      }
    }
  }

  private static void errorEscapeCleans() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      Fiber err = s.newFiber(0);
      err.next = new ThrowErrorBody("w29u-err").self;
      Fiber y = s.newFiber(0);
      y.next = new YieldBody("w29u-err-y").self;
      if (FAST_MODE) {
        // Warmup the benign fiber first (tick 0 is always slow), leaving
        // the throwing fiber at the head of the batch entry.
        synchronized (RtsLock.LOCK) {
          c.runq.remove(err);
          err.runQueueCap = -1;
          c.runq.remove(y);
          y.runQueueCap = -1;
          c.runq.addLast(y);
          y.runQueueCap = 0;
          c.runq.addLast(err);
          err.runQueueCap = 0;
        }
        check("w29u-err-warmup", s.stepCapability(0), "warmup refused");
      }
      boolean escaped = false;
      try {
        s.stepCapabilityBatch(0, null, false, 100);
      } catch (AssertionError expected) {
        escaped = true;
      }
      check("w29u-err-escapes", escaped, "Error did not propagate");
      // INV-HEAP-002: no marker, no pooled activity, no retained fiber.
      check("w29u-err-marker-null", c.dispatchingFiber == null,
          "marker=" + c.dispatchingFiber);
      check("w29u-err-slot-null", c.fastDispatchAct == null,
          "slot=" + c.fastDispatchAct);
      check("w29u-err-depth-0", c.ownerActivityDepth == 0,
          "depth=" + c.ownerActivityDepth);
      check("w29u-err-thread-null", c.ownerActivityThread == null,
          "thread=" + c.ownerActivityThread);
      check("w29u-err-remainder", y.runQueueCap == 0 && c.runq.contains(y),
          "cap=" + y.runQueueCap);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void rootStatusD1() {
    // Goal 0024 D1: the fused BLOCK/YIELD epilogue records the raw root
    // status before any drain — in both modes.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber root = s.newRoot(0, 1000, 64, false,
          new YieldBody("w29u-d1-root").self, false);
      check("w29u-d1-initial", s.rootDispatchStatus(root) == Abi.CONTINUE,
          "status=" + s.rootDispatchStatus(root));
      if (FAST_MODE) {
        // Warmup consumes tick 0 (slow path); the batch then chains the
        // lone root ten fused hops, recording YIELD on every turn.
        check("w29u-d1-warmup", s.stepCapability(0), "warmup refused");
        int ran = s.stepCapabilityBatch(0, root, false, 10);
        check("w29u-d1-ran", ran == 10, "ran=" + ran);
      } else {
        int ran = s.stepCapabilityBatch(0, root, false, 10);
        check("w29u-d1-ran", ran == 1, "ran=" + ran);
      }
      check("w29u-d1-status", s.rootDispatchStatus(root) == Abi.YIELD,
          "status=" + s.rootDispatchStatus(root));
      assertCapClean("w29u-d1", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // ---------------------------------------------------------- bytecode budget

  private static int methodBytes(String name) throws Exception {
    byte[] bytes;
    try (java.io.InputStream in =
        Scheduler.class.getResourceAsStream("Scheduler.class")) {
      if (in == null) {
        return -1;
      }
      bytes = in.readAllBytes();
    }
    java.lang.classfile.ClassFile cf = java.lang.classfile.ClassFile.of();
    java.lang.classfile.ClassModel model = cf.parse(bytes);
    for (java.lang.classfile.MethodModel m : model.methods()) {
      if (m.methodName().stringValue().equals(name)) {
        return m.code().map(code -> code.elementStream()
                .filter(e -> e instanceof java.lang.classfile.Instruction)
                .mapToInt(e -> ((java.lang.classfile.Instruction) e).sizeInBytes())
                .sum())
            .orElse(-1);
      }
    }
    return -1;
  }

  private static void bytecodeBudget() throws Exception {
    int batch = methodBytes("runFastDispatchBatch");
    int single = methodBytes("runFastDispatch");
    int probe = methodBytes("tryChainNextLocked");
    check("w29u-bytecode-batch-found", batch >= 0, "size=" + batch);
    check("w29u-bytecode-batch-budget", batch >= 0 && batch <= 300,
        "size=" + batch + "B");
    check("w29u-bytecode-single-budget", single >= 0 && single <= 260,
        "size=" + single + "B");
    System.out.println("w29u-runFastDispatchBatch-bytecode-bytes " + batch);
    System.out.println("w29u-runFastDispatch-bytecode-bytes " + single);
    System.out.println("w29u-tryChainNextLocked-bytecode-bytes " + probe);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    entryGuards();
    defaultFallback();
    pingPongBatch();
    maxStepsCap();
    tickBoundary();
    rootDoneStops();
    exitRequestStops();
    inboxStops();
    weakPassStops();
    timerDueStops();
    migrationStops();
    faultedCandidateStops();
    terminalStops();
    errorEscapeCleans();
    rootStatusD1();
    bytecodeBudget();
    System.out.println("wave29u-batched-handoff " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
