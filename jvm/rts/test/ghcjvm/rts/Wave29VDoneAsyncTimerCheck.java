// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayDeque;
import java.util.List;
import java.util.PriorityQueue;

/**
 * Wave 29V: fused single-lock DONE fast path, AsyncHarness zero-alloc /
 * zero-lock fast path, and TimerService zero-alloc prune plus division-free
 * due probe.
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes. Default mode asserts
 * exact event strings and exact retention; fast mode
 * ({@code -Dghcjvm.fastRuntime=true} or {@code -Dghcjvm.allowUserFfi=true})
 * asserts silence and zero retention. Delivery, revoke, deferred, waiter,
 * inbox, and timer semantics are asserted identically in both modes.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29VDoneAsyncTimerCheck}.
 */
public final class Wave29VDoneAsyncTimerCheck {
  private Wave29VDoneAsyncTimerCheck() {}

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

  /** DONE body that enqueues async onto itself mid-dispatch (post-probe arrival). */
  private static final class SelfAsyncDoneBody extends Code {
    final Info self;

    SelfAsyncDoneBody(String name) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, "w29v-self"), "w29v-self");
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** DONE body that raises the owner inbox mid-dispatch (stale-token handoff). */
  private static final class PostInboxDoneBody extends Code {
    final Info self;
    final Scheduler sched;
    final Fiber peer;

    PostInboxDoneBody(String name, Scheduler sched, Fiber peer) {
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
      this.sched = sched;
      this.peer = peer;
    }

    @Override
    public int run(int label, Fiber f) {
      sched.postToOwner(peer,
          new MessageHandOffComplete(peer, new Object(), Integer.valueOf(0)));
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------------- AsyncHarness

  private static int retainedSize(AsyncHarness h) throws Exception {
    Field f = AsyncHarness.class.getDeclaredField("all");
    f.setAccessible(true);
    ArrayDeque<?> q = (ArrayDeque<?>) f.get(h);
    synchronized (q) {
      return q.size();
    }
  }

  private static void asyncHarnessEvents() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AsyncHarness h = s.caps.get(0).async;
      check("w29v-async-flag", AsyncHarness.isFastRuntime() == FAST_MODE,
          "harness=" + AsyncHarness.isFastRuntime() + " fast=" + FAST_MODE);

      // Enqueue: exact event string + retention in default mode, silent and
      // zero-retain in fast mode.
      Fiber t = s.newFiber(0);
      AsyncReq req = h.throwTo(t, new HsException(HsException.USER, "w29v-a"), "w29v-src");
      String wantEnqueue =
          "enqueue #" + req.seq + " user from w29v-src PENDING";
      if (!FAST_MODE) {
        List<String> ev = h.events();
        check("w29v-async-enqueue-bit",
            ev.size() == 1 && wantEnqueue.equals(ev.get(0)),
            "events=" + ev + " want=" + wantEnqueue);
        check("w29v-async-retain", retainedSize(h) == 1, "retained=" + retainedSize(h));
      } else {
        check("w29v-async-enqueue-silent", h.events().isEmpty(), "events=" + h.events());
        check("w29v-async-zero-retain", retainedSize(h) == 0,
            "retained=" + retainedSize(h));
      }
      check("w29v-async-pending", t.pendingAsyncCount() == 1, "n=" + t.pendingAsyncCount());

      // Revoked: skipped (never queued), exact skip string in default mode.
      Fiber t2 = s.newFiber(0);
      AsyncReq rev = h.prepare(new HsException(HsException.USER, "w29v-r"), "w29v-rev", null);
      check("w29v-async-revoke-cas", rev.claimRevoked(), "state=" + rev.state());
      int eventsBefore = h.events().size();
      int retainedBefore = retainedSize(h);
      h.enqueuePrepared(t2, rev);
      check("w29v-async-revoked-absent", t2.pendingAsyncCount() == 0,
          "n=" + t2.pendingAsyncCount());
      if (!FAST_MODE) {
        List<String> ev = h.events();
        check("w29v-async-skip-bit",
            ev.size() == eventsBefore + 1 && ("skip-revoked " + rev).equals(ev.get(ev.size() - 1)),
            "events=" + ev);
        check("w29v-async-skip-no-retain", retainedSize(h) == retainedBefore,
            "retained=" + retainedSize(h));
      } else {
        check("w29v-async-skip-silent", h.events().size() == eventsBefore,
            "events=" + h.events());
        check("w29v-async-skip-zero-retain", retainedSize(h) == retainedBefore,
            "retained=" + retainedSize(h));
      }

      // Delivery: identical RAISE semantics in both modes; exact deliver
      // string in default mode only.
      Fiber d = s.newFiber(0);
      HsException live = new HsException(HsException.USER, "w29v-live");
      AsyncReq liveReq = h.throwTo(d, live, "w29v-live-src");
      d.mask = Abi.UNMASKED;
      int st = h.tryDeliver(d, "w29v-site");
      check("w29v-async-deliver-raise", st == Abi.RAISE, "st=" + st);
      check("w29v-async-deliver-raised", d.raised == live, "raised=" + d.raised);
      check("w29v-async-deliver-drained", d.pendingAsyncCount() == 0,
          "n=" + d.pendingAsyncCount());
      check("w29v-async-deliver-claimed", liveReq.state() == AsyncReq.State.RAISED,
          "state=" + liveReq.state());
      if (!FAST_MODE) {
        String wantDeliver =
            "deliver " + liveReq + " at w29v-site mask=" + d.mask + " cancel=REMOVED";
        List<String> ev = h.events();
        check("w29v-async-deliver-bit",
            !ev.isEmpty() && wantDeliver.equals(ev.get(ev.size() - 1)), "events=" + ev);
      } else {
        check("w29v-async-deliver-silent", h.events().isEmpty(), "events=" + h.events());
      }

      // Death: exact death string in default mode, silent in fast mode.
      Fiber m = s.newFiber(0);
      h.throwTo(m, new HsException(HsException.USER, "w29v-m"), "w29v-m-src");
      h.noteDeath(m);
      if (!FAST_MODE) {
        List<String> ev = h.events();
        check("w29v-async-death-bit",
            !ev.isEmpty() && "death pending=1".equals(ev.get(ev.size() - 1)), "events=" + ev);
      } else {
        check("w29v-async-death-silent", h.events().isEmpty(), "events=" + h.events());
      }
      assertCapClean("w29v-async", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // ------------------------------------------------------------ TimerService

  private static void setVirtualNow(TimerService ts, long now) throws Exception {
    Field f = TimerService.class.getDeclaredField("virtualNow");
    f.setAccessible(true);
    f.setLong(ts, now);
  }

  private static void refreshNextDeadline(TimerService ts) throws Exception {
    Method m = TimerService.class.getDeclaredMethod("refreshNextDeadlineLocked");
    m.setAccessible(true);
    synchronized (RtsLock.LOCK) {
      m.invoke(ts);
    }
  }

  @SuppressWarnings("unchecked")
  private static void injectHandle(TimerService ts, TimerService.Handle h) throws Exception {
    Field qf = TimerService.class.getDeclaredField("q");
    qf.setAccessible(true);
    Field ef = TimerService.class.getDeclaredField("edges");
    ef.setAccessible(true);
    PriorityQueue<TimerService.Handle> q = (PriorityQueue<TimerService.Handle>) qf.get(ts);
    List<WaitEdge> edges = (List<WaitEdge>) ef.get(ts);
    synchronized (RtsLock.LOCK) {
      q.add(h);
      edges.add(h.edge);
      refreshNextDeadline(ts);
    }
  }

  private static void timerPrune() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      Fiber b = s.newFiber(0);
      b.next = ContinueResume.frame();
      Fiber c = s.newFiber(0);
      c.next = ContinueResume.frame();
      TimerService.Handle ha = ts.arm(a, 10L);
      TimerService.Handle hb = ts.arm(b, 20L);
      TimerService.Handle hc = ts.arm(c, 30L);
      check("w29v-timer-armed", ts.waitEdges().size() == 3, "edges=" + ts.waitEdges().size());
      // Prune the middle edge by identity through the public cancel path.
      check("w29v-timer-cancel-mid", hb.cancel(b, hb.edge) == CancelResult.REMOVED,
          "cancel refused");
      check("w29v-timer-prune-mid", ts.waitEdges().size() == 2
          && !ts.waitEdges().contains(hb.edge), "edges=" + ts.waitEdges().size());
      // Prune the last element.
      check("w29v-timer-cancel-last", hc.cancel(c, hc.edge) == CancelResult.REMOVED,
          "cancel refused");
      check("w29v-timer-prune-last", ts.waitEdges().size() == 1
          && ts.waitEdges().contains(ha.edge), "edges=" + ts.waitEdges().size());
      // A missing edge is a LOST no-op: traced state is untouched.
      check("w29v-timer-cancel-missing", hb.cancel(b, hb.edge) == CancelResult.LOST,
          "double cancel must be LOST");
      check("w29v-timer-prune-missing", ts.waitEdges().size() == 1, "edges changed");
      // Duplicate identity matches are all removed in one pass.
      WaitEdge dup = ha.edge;
      Field ef = TimerService.class.getDeclaredField("edges");
      ef.setAccessible(true);
      Method prune = TimerService.class.getDeclaredMethod("pruneEdgeLocked", WaitEdge.class);
      prune.setAccessible(true);
      synchronized (RtsLock.LOCK) {
        @SuppressWarnings("unchecked")
        List<WaitEdge> edges = (List<WaitEdge>) ef.get(ts);
        edges.add(dup);
        edges.add(dup);
        prune.invoke(ts, dup);
        check("w29v-timer-prune-multi", edges.isEmpty(), "edges=" + edges.size());
      }
      ha.cancel(a, ha.edge);
      assertCapClean("w29v-timer-prune", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void timerHasDueFast() throws Exception {
    // VIRTUAL mode: formula agreement across empty / future / due / zero / fired.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      check("w29v-due-empty", !ts.hasDueFast()
          && ts.peekNextDeadline() == Long.MAX_VALUE, "due on empty");
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(a, 1000L);
      check("w29v-due-future", !ts.hasDueFast(), "due before deadline");
      check("w29v-due-agree-future",
          ts.hasDueFast() == (ts.now() >= ts.peekNextDeadline()), "disagree");
      setVirtualNow(ts, h.deadline);
      check("w29v-due-now", ts.hasDueFast(), "not due at deadline");
      check("w29v-due-agree-now",
          ts.hasDueFast() == (ts.now() >= ts.peekNextDeadline()), "disagree");
      check("w29v-due-fire", ts.fireDue() == 1, "fire missed");
      check("w29v-due-drained", !ts.hasDueFast()
          && ts.peekNextDeadline() == Long.MAX_VALUE, "still due");
      assertCapClean("w29v-timer-virtual", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }

    // REAL mode: future is not due; a slept deadline is due; zero-delay arms
    // settle on the spot; huge deadlines stay not-due through the nanos path.
    Scheduler r = new Scheduler(1);
    r.bindCarrier(0);
    try {
      TimerService ts = new TimerService(TimerService.Mode.REAL, r.trace);
      r.attachTimers(ts);
      check("w29v-due-real-empty", !ts.hasDueFast(), "due on empty");
      Fiber f = r.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 60_000L);
      check("w29v-due-real-future", !ts.hasDueFast(), "due before deadline");
      check("w29v-due-real-agree-future",
          ts.hasDueFast() == (ts.now() >= ts.peekNextDeadline()), "disagree");
      Fiber g = r.newFiber(0);
      g.next = ContinueResume.frame();
      TimerService.Handle hg = ts.arm(g, 5L);
      Thread.sleep(250L);
      check("w29v-due-real-now", ts.hasDueFast(), "not due after sleep");
      check("w29v-due-real-agree-now",
          ts.hasDueFast() == (ts.now() >= ts.peekNextDeadline()), "disagree");
      check("w29v-due-real-fire", ts.fireDue() == 1, "fire missed");
      hg.cancel(g, hg.edge);
      Fiber z = r.newFiber(0);
      z.next = ContinueResume.frame();
      ts.arm(z, 0L);
      // A zero-delay arm settles on the spot: the queue minimum is untouched.
      check("w29v-due-real-zero", !ts.hasDueFast(), "due after zero-delay settle");
      check("w29v-due-real-zero-min", ts.peekNextDeadline() == h.deadline,
          "min=" + ts.peekNextDeadline());
      Fiber big = r.newFiber(0);
      big.next = ContinueResume.frame();
      ts.arm(big, 1_000_000_000L);
      check("w29v-due-real-huge", !ts.hasDueFast(), "due on huge delay");
      check("w29v-due-real-agree-huge",
          ts.hasDueFast() == (ts.now() >= ts.peekNextDeadline()), "disagree");
      h.cancel(f, h.edge);
      // Negative and overflowing minima fall back to now() >= min exactly.
      // Isolated services (no scheduler): only the formula paths are probed.
      TimerService negTs = new TimerService(TimerService.Mode.REAL, null);
      Fiber n1 = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      WaitEdge neg = new WaitEdge(WaitEdge.Kind.TIMER,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, negTs, n1, -4243L);
      TimerService.Handle negH = new TimerService.Handle(negTs, -4243L, -5L, n1, neg);
      injectHandle(negTs, negH);
      check("w29v-due-real-neg", negTs.hasDueFast(), "negative min must be due");
      check("w29v-due-real-agree-neg",
          negTs.hasDueFast() == (negTs.now() >= negTs.peekNextDeadline()), "disagree");
      TimerService bigTs = new TimerService(TimerService.Mode.REAL, null);
      Fiber n2 = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      long hugeMin = Long.MAX_VALUE / 1_000_000L;
      WaitEdge bigE = new WaitEdge(WaitEdge.Kind.TIMER,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, bigTs, n2, -4244L);
      TimerService.Handle bigH = new TimerService.Handle(bigTs, -4244L, hugeMin, n2, bigE);
      injectHandle(bigTs, bigH);
      check("w29v-due-real-hugemin", !bigTs.hasDueFast(), "huge min must not be due");
      check("w29v-due-real-agree-hugemin",
          bigTs.hasDueFast() == (bigTs.now() >= bigTs.peekNextDeadline()), "disagree");
      assertCapClean("w29v-timer-real", r);
    } finally {
      unbindQuietly(r);
      r.shutdown();
    }
  }

  // ------------------------------------------------------- Scheduler batches

  private static void doneChain() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      int total = 6;
      Fiber[] all = new Fiber[total];
      for (int i = 0; i < total; i++) {
        all[i] = s.newFiber(0);
        all[i].next = new DoneBody("w29v-chain-" + i).self;
      }
      // Warmup hop: tick 0 always takes the slow path once (cadence).
      check("w29v-chain-warmup", s.stepCapability(0), "warmup refused");
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      if (FAST_MODE) {
        // Every remaining terminating fiber chains in one batch: the fused
        // single-lock DONE handoff never returns to the driver.
        check("w29v-chain-fused", ran == total - 1, "ran=" + ran);
      } else {
        check("w29v-chain-single", ran <= 1, "ran=" + ran);
        int steps = ran;
        int guard = 0;
        while (steps < total && guard++ < 100) {
          int n = s.stepCapabilityBatch(0, null, false, total - steps);
          if (n == 0) {
            break;
          }
          steps += n;
        }
        // The warmup already consumed one fiber; the batches drain the rest.
        check("w29v-chain-drained", steps == total - 1, "steps=" + steps);
      }
      for (int i = 0; i < total; i++) {
        check("w29v-chain-done-" + i, all[i].state == FiberState.DONE,
            "state=" + all[i].state);
      }
      assertCapClean("w29v-chain", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void rootDoneStopsBatch() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber root = s.newRoot(0, 1000, 64, false, new DoneBody("w29v-root").self, false);
      check("w29v-root-step", s.stepCapability(0), "root step refused");
      check("w29v-root-done", root.state == FiberState.DONE, "state=" + root.state);
      for (int i = 0; i < 4; i++) {
        Fiber w = s.newFiber(0);
        w.next = new DoneBody("w29v-root-w-" + i).self;
      }
      // A DONE root with stopOnRootDone ends the batch after one hop.
      int ran = s.stepCapabilityBatch(0, root, true, 100);
      check("w29v-root-stop", ran == 1, "ran=" + ran);
      assertCapClean("w29v-root-stop", s);
      // Without stopOnRootDone the same queue chains fully (fast mode).
      int ran2 = s.stepCapabilityBatch(0, root, false, 100);
      if (FAST_MODE) {
        check("w29v-root-nostop", ran2 == 3, "ran2=" + ran2);
      } else {
        check("w29v-root-nostop-single", ran2 <= 1, "ran2=" + ran2);
        while (ran2 > 0) {
          int n = s.stepCapabilityBatch(0, root, false, 100);
          if (n == 0) {
            break;
          }
          ran2 = n;
        }
      }
      assertCapClean("w29v-root-nostop", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void faultExitNotChained() {
    // FAULT / EXIT_REQUEST heads keep the exact slow arms (D-101 / D-170
    // revert-before-release, ADR-0019 boundary): the batch ends after one hop.
    Code[] bodies = {
      new FaultBody("w29v-nc-fault", "w29v-nc-boom"),
    };
    for (int k = 0; k < bodies.length; k++) {
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Fiber pad = null;
        if (FAST_MODE) {
          pad = s.newFiber(0);
          pad.next = new YieldBody("w29v-nc-pad-" + k).self;
        }
        Fiber term = s.newFiber(0);
        term.next = bodies[k].info(0);
        Fiber y = s.newFiber(0);
        y.next = new YieldBody("w29v-nc-y-" + k).self;
        if (FAST_MODE) {
          check("w29v-nc-warmup-" + k, s.stepCapability(0), "warmup refused");
        }
        int ran = s.stepCapabilityBatch(0, null, false, 100);
        check("w29v-nc-stop-" + k, ran == 1, "ran=" + ran);
        check("w29v-nc-done-" + k, term.state == FiberState.DONE, "state=" + term.state);
        check("w29v-nc-next-queued-" + k, y.runQueueCap == 0, "cap=" + y.runQueueCap);
        check("w29v-nc-fault-msg", "w29v-nc-boom".equals(term.faultMessage()),
            "fault=" + term.faultMessage());
        assertCapClean("w29v-nc-" + k, s);
      } finally {
        unbindQuietly(s);
        s.shutdown();
      }
    }
  }

  private static void parkedSenderWakesOnDeath() {
    // A throwTo sender parked on a dying fiber still wakes cleanly through
    // the exact slow waiter/pending drain (ackThrowers fallback).
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      // Warmup on a sacrificial yield head consumes tick 0 (slow path), so
      // the batch below takes the real batch entry in fast mode.
      Fiber pad = s.newFiber(0);
      pad.next = new YieldBody("w29v-death-pad").self;
      check("w29v-death-warmup", s.stepCapability(0), "warmup refused");
      Fiber target = s.newFiber(0);
      target.next = new DoneBody("w29v-death-target").self;
      Fiber sender = s.newFiber(0);
      sender.next = ContinueResume.frame();
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      HsException ex = new HsException(HsException.USER, "w29v-wait");
      String ack = s.throwTo(sender, target, ex);
      check("w29v-death-parked", "blocked".equals(ack)
          && sender.blockedOn instanceof ThrowToBlocker, "ack=" + ack);
      check("w29v-death-pending", target.pendingAsyncCount() == 1,
          "n=" + target.pendingAsyncCount());
      // Only the dying fiber stays queued: the parked sender must not be
      // dispatched mid-batch.
      synchronized (RtsLock.LOCK) {
        c.runq.clear();
        c.runq.addLast(target);
        target.runQueueCap = 0;
      }
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      check("w29v-death-ran", ran == 1, "ran=" + ran);
      check("w29v-death-target-done", target.state == FiberState.DONE,
          "state=" + target.state);
      check("w29v-death-pending-cleared", target.pendingAsyncCount() == 0
          && target.deferredAsync == null, "pending=" + target.pendingAsyncCount());
      check("w29v-death-sender-released", sender.blockedOn == null,
          "blockedOn=" + sender.blockedOn);
      check("w29v-death-no-raise", target.raised == null, "raised=" + target.raised);
      assertCapClean("w29v-death", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void deferredDrainsOnDeath() {
    // A fiber dying with LOST-deferred async still drains it cleanly.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      // Warmup on a sacrificial yield head consumes tick 0 (slow path), so
      // the batch below takes the real batch entry in fast mode.
      Fiber pad = s.newFiber(0);
      pad.next = new YieldBody("w29v-def-pad").self;
      check("w29v-def-warmup", s.stepCapability(0), "warmup refused");
      Fiber target = s.newFiber(0);
      target.next = new DoneBody("w29v-def-target").self;
      HsException ex = new HsException(HsException.USER, "w29v-def-ex");
      target.deferredAsync = new AsyncReq(424242L, ex, "w29v-def-src");
      // The warmup requeued its head; run the target alone.
      synchronized (RtsLock.LOCK) {
        c.runq.clear();
        c.runq.addLast(target);
        target.runQueueCap = 0;
      }
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      check("w29v-def-ran", ran == 1, "ran=" + ran);
      check("w29v-def-target-done", target.state == FiberState.DONE,
          "state=" + target.state);
      check("w29v-def-drained", target.deferredAsync == null
          && target.deferredLostToken == null, "deferred leaks");
      assertCapClean("w29v-def", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void selfAsyncMidDispatchDrains() {
    // Async enqueued by the dying fiber itself mid-dispatch: the pre-dispatch
    // probe passes, the fused section observes it and falls back to the
    // exact slow drain (fast mode); default mode drains through runOne.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      // Warmup on a sacrificial yield head consumes tick 0 (slow path), so
      // the batch below takes the real batch entry in fast mode.
      Fiber pad = s.newFiber(0);
      pad.next = new YieldBody("w29v-self-pad").self;
      check("w29v-self-warmup", s.stepCapability(0), "warmup refused");
      Fiber target = s.newFiber(0);
      target.next = new SelfAsyncDoneBody("w29v-self-target").self;
      // The warmup requeued its head; run the target alone.
      synchronized (RtsLock.LOCK) {
        c.runq.clear();
        c.runq.addLast(target);
        target.runQueueCap = 0;
      }
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      check("w29v-self-ran", ran == 1, "ran=" + ran);
      check("w29v-self-target-done", target.state == FiberState.DONE,
          "state=" + target.state);
      check("w29v-self-drained", target.pendingAsyncCount() == 0
          && !target.hasPendingAsync(), "pending=" + target.pendingAsyncCount());
      assertCapClean("w29v-self", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void inboxDuringDoneDrains() {
    // A message raised mid-DONE-dispatch is applied by the dispatcher
    // epilogue (drainAtSafePoint) before the batch loop regains control, so
    // the fused helper observes an already-drained inbox and chains on; the
    // helper's own inboxPending re-check covers only genuinely concurrent
    // foreign posts. Either way the message is applied exactly once and the
    // batch stays D-014-clean.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      // Warmup on a sacrificial yield head consumes tick 0 (slow path), so
      // the batch below takes the real batch entry in fast mode.
      Fiber warm = s.newFiber(0);
      warm.next = new YieldBody("w29v-inbox-warm").self;
      check("w29v-inbox-warmup", s.stepCapability(0), "warmup refused");
      Fiber peer = s.newFiber(0);
      peer.next = new YieldBody("w29v-inbox-peer").self;
      Fiber target = s.newFiber(0);
      target.next = new PostInboxDoneBody("w29v-inbox-target", s, peer).self;
      // The warmup requeued its head; run the target first, then the peer.
      synchronized (RtsLock.LOCK) {
        c.runq.clear();
        c.runq.addLast(target);
        target.runQueueCap = 0;
        c.runq.addLast(peer);
        peer.runQueueCap = 0;
      }
      int ran = s.stepCapabilityBatch(0, null, false, 100);
      if (FAST_MODE) {
        // Target DONE (tick 2) plus the peer YIELD-chained to the tick-64
        // cadence boundary: 1 + 62 hops. The mid-dispatch post was already
        // applied by the dispatcher epilogue, so the helper chained cleanly.
        check("w29v-inbox-ran", ran == 63, "ran=" + ran);
      } else {
        check("w29v-inbox-ran", ran == 1, "ran=" + ran);
      }
      check("w29v-inbox-target-done", target.state == FiberState.DONE,
          "state=" + target.state);
      int guard = 0;
      while ((!c.inbox.isEmpty() || c.inboxPending) && guard++ < 100) {
        s.stepCapability(0);
      }
      check("w29v-inbox-drained", c.inbox.isEmpty() && !c.inboxPending,
          "size=" + c.inbox.size() + " pending=" + c.inboxPending);
      check("w29v-inbox-peer-live", peer.state != FiberState.DONE,
          "state=" + peer.state);
      assertCapClean("w29v-inbox", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void doneBatchRespectsStepCap() {
    // D-114: a Main-style drive over terminating fibers never crosses its cap.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      for (int i = 0; i < 10; i++) {
        Fiber w = s.newFiber(0);
        w.next = new DoneBody("w29v-cap-" + i).self;
      }
      check("w29v-cap-warmup", s.stepCapability(0), "warmup refused");
      int steps = 0;
      int guard = 0;
      while (steps < 9 && guard++ < 100) {
        int n = s.stepCapabilityBatch(0, null, false, 9 - steps);
        if (n == 0) {
          break;
        }
        steps += n;
      }
      check("w29v-cap-d114", steps <= 9, "steps=" + steps);
      check("w29v-cap-terminates", guard < 100, "drive did not terminate");
      assertCapClean("w29v-cap", s);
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
    check("w29v-bytecode-batch-found", batch >= 0, "size=" + batch);
    check("w29v-bytecode-batch-budget", batch >= 0 && batch <= 300,
        "size=" + batch + "B");
    check("w29v-bytecode-single-budget", single >= 0 && single <= 260,
        "size=" + single + "B");
    System.out.println("w29v-runFastDispatchBatch-bytecode-bytes " + batch);
    System.out.println("w29v-runFastDispatch-bytecode-bytes " + single);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    asyncHarnessEvents();
    timerPrune();
    timerHasDueFast();
    doneChain();
    rootDoneStopsBatch();
    faultExitNotChained();
    parkedSenderWakesOnDeath();
    deferredDrainsOnDeath();
    selfAsyncMidDispatchDrains();
    inboxDuringDoneDrains();
    doneBatchRespectsStepCap();
    bytecodeBudget();
    System.out.println("wave29v-done-async-timer " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
