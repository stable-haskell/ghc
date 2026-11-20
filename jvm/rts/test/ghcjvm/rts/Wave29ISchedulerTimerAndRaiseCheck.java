// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 29I: scheduler fused fast-path dispatch ({@link Scheduler#stepCapability}),
 * {@link TimerService} deadline bookkeeping ({@code nextDeadline}), {@link OwnerActivity}
 * token pooling, and {@link Fiber#raise} poll-word preservation.
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes: every assertion reads
 * fiber state, shared counters, edge states, or a dedicated live trace list —
 * never {@link Scheduler#trace} (which discards in fast mode). Run in default
 * (plain) mode and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}: both runs must print identical check counts
 * with zero failures.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29ISchedulerTimerAndRaiseCheck}.
 */
public final class Wave29ISchedulerTimerAndRaiseCheck {
  private Wave29ISchedulerTimerAndRaiseCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void expectIse(String name, Runnable body) {
    try {
      body.run();
      check(name, false, "no throw");
    } catch (IllegalStateException expected) {
      check(name, true, "");
    } catch (Throwable t) {
      check(name, false, "wrong throwable " + t);
    }
  }

  private static void dequeue(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.remove(f);
      f.runQueueCap = -1;
    }
  }

  private static void assertCapClean(String tag, Scheduler s, int cap) {
    Capability c = s.caps.get(cap);
    check(tag + " runq empty",
        c.runq.isEmpty(), "runq=" + c.runq.size());
    check(tag + " dispatchingFiber null",
        c.dispatchingFiber == null, "dispatchingFiber=" + c.dispatchingFiber);
    check(tag + " ownerActivityDepth 0",
        c.ownerActivityDepth == 0, "depth=" + c.ownerActivityDepth);
    check(tag + " ownerActivityThread null",
        c.ownerActivityThread == null, "thread=" + c.ownerActivityThread);
  }

  // ---------------------------------------------------------- TimerService

  private static void timerEmptyFireDue() {
    for (TimerService.Mode mode : TimerService.Mode.values()) {
      List<String> trace = new ArrayList<>();
      TimerService ts = new TimerService(mode, trace);
      check("timer: empty fireDue 0 in " + mode,
          ts.fireDue() == 0, "fired in " + mode);
      check("timer: empty trace silent in " + mode,
          trace.isEmpty(), "trace=" + trace);
      check("timer: empty nextDeadline MAX in " + mode,
          ts.peekNextDeadline() == Long.MAX_VALUE,
          "next=" + ts.peekNextDeadline());
    }
  }

  private static void timerFutureCancel() {
    Scheduler s = new Scheduler(1);
    try {
      List<String> trace = new ArrayList<>();
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 5_000L);
      check("timer: future arm deadline 5000",
          ts.peekNextDeadline() == 5_000L, "next=" + ts.peekNextDeadline());
      check("timer: live trace records timer-arm",
          trace.contains("timer-arm"), "trace=" + trace);
      CancelResult r = h.cancel(f, h.edge);
      check("timer: exact Handle.cancel REMOVED", r == CancelResult.REMOVED, "got=" + r);
      check("timer: cancel resets nextDeadline to MAX",
          ts.peekNextDeadline() == Long.MAX_VALUE,
          "next=" + ts.peekNextDeadline());
      check("timer: live trace records timer-cancel",
          trace.contains("timer-cancel"), "trace=" + trace);
      check("timer: no fire after cancel",
          ts.fireDue() == 0 && !trace.contains("timer-fire"), "trace=" + trace);
      s.caps.get(0).drainInbox();
      check("timer: waiter detached after cancel",
          !s.caps.get(0).runq.contains(f), "runq holds a stale fiber");
    } finally {
      s.shutdown();
    }
  }

  private static void timerNoTraceSilent() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, StmTxn.NO_TRACE);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 5_000L);
      check("timer: NO_TRACE arm deadline 5000",
          ts.peekNextDeadline() == 5_000L, "next=" + ts.peekNextDeadline());
      check("timer: NO_TRACE records 0 entries on arm",
          StmTxn.NO_TRACE.isEmpty(), "size=" + StmTxn.NO_TRACE.size());
      CancelResult r = h.cancel(f, h.edge);
      check("timer: NO_TRACE exact cancel REMOVED", r == CancelResult.REMOVED, "got=" + r);
      check("timer: NO_TRACE cancel resets nextDeadline",
          ts.peekNextDeadline() == Long.MAX_VALUE,
          "next=" + ts.peekNextDeadline());
      check("timer: NO_TRACE records 0 entries on cancel",
          StmTxn.NO_TRACE.isEmpty(), "size=" + StmTxn.NO_TRACE.size());
      s.caps.get(0).drainInbox();
    } finally {
      s.shutdown();
    }
  }

  private static void timerOutOfOrderDeadlines() {
    Scheduler s = new Scheduler(1);
    try {
      // Dedicated live list: Scheduler.trace discards in fast mode.
      List<String> trace = new ArrayList<>();
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      WaitEdge edgeA = ts.arm(a, 30L).edge;
      Fiber b = s.newFiber(0);
      b.next = ContinueResume.frame();
      WaitEdge edgeB = ts.arm(b, 10L).edge;
      Fiber c = s.newFiber(0);
      c.next = ContinueResume.frame();
      WaitEdge edgeC = ts.arm(c, 20L).edge;
      // Armed 30,10,20: earliest deadline (10) wins, not insertion order.
      check("timer: out-of-order peek 10",
          ts.peekNextDeadline() == 10L, "next=" + ts.peekNextDeadline());
      ts.advanceVirtual(9L);
      check("timer: t=9 nothing due",
          edgeA.state() == WaitEdge.State.BLOCKED
              && edgeB.state() == WaitEdge.State.BLOCKED
              && edgeC.state() == WaitEdge.State.BLOCKED,
          "a=" + edgeA.state() + " b=" + edgeB.state() + " c=" + edgeC.state());
      ts.advanceVirtual(1L);
      check("timer: t=10 earliest fires first",
          edgeB.state() == WaitEdge.State.AWAKE
              && edgeA.state() == WaitEdge.State.BLOCKED
              && edgeC.state() == WaitEdge.State.BLOCKED,
          "a=" + edgeA.state() + " b=" + edgeB.state() + " c=" + edgeC.state());
      check("timer: peek advances to 20",
          ts.peekNextDeadline() == 20L, "next=" + ts.peekNextDeadline());
      ts.advanceVirtual(10L);
      check("timer: t=20 middle fires second",
          edgeC.state() == WaitEdge.State.AWAKE
              && edgeA.state() == WaitEdge.State.BLOCKED,
          "a=" + edgeA.state() + " c=" + edgeC.state());
      check("timer: peek advances to 30",
          ts.peekNextDeadline() == 30L, "next=" + ts.peekNextDeadline());
      ts.advanceVirtual(10L);
      check("timer: t=30 latest fires last",
          edgeA.state() == WaitEdge.State.AWAKE,
          "a=" + edgeA.state());
      check("timer: peek MAX when drained",
          ts.peekNextDeadline() == Long.MAX_VALUE,
          "next=" + ts.peekNextDeadline());
      long fires = 0;
      for (String line : trace) {
        if ("timer-fire".equals(line)) {
          fires++;
        }
      }
      check("timer: exactly 3 timer-fire events", fires == 3, "fires=" + fires);
      s.caps.get(0).drainInbox();
      check("timer: all three READY after owner apply",
          a.state == FiberState.READY && b.state == FiberState.READY
              && c.state == FiberState.READY,
          "a=" + a.state + " b=" + b.state + " c=" + c.state);
      check("timer: all three detached after owner apply",
          a.blockedOn == null && a.waitToken == null
              && b.blockedOn == null && b.waitToken == null
              && c.blockedOn == null && c.waitToken == null,
          "a=" + a.blockedOn + " b=" + b.blockedOn + " c=" + c.blockedOn);
      Capability tc = s.caps.get(0);
      check("timer: woken fibers requeued",
          tc.runq.contains(a) && tc.runq.contains(b) && tc.runq.contains(c),
          "runq=" + tc.runq.size());
      check("timer: dispatchingFiber null",
          tc.dispatchingFiber == null, "dispatchingFiber=" + tc.dispatchingFiber);
      check("timer: ownerActivityDepth 0",
          tc.ownerActivityDepth == 0, "depth=" + tc.ownerActivityDepth);
      check("timer: ownerActivityThread null",
          tc.ownerActivityThread == null, "thread=" + tc.ownerActivityThread);
    } finally {
      s.shutdown();
    }
  }

  // -------------------------------------------------------- OwnerActivity

  private static void ownerActivityPooling() {
    Scheduler s = new Scheduler(1);
    Capability c = s.caps.get(0);
    // 1,000 sequential begin/markNormal/close cycles reuse the depth-0 slot.
    OwnerActivity first = null;
    boolean same = true;
    for (int i = 0; i < 1_000; i++) {
      OwnerActivity t = OwnerActivity.begin(s, c);
      if (i == 0) {
        first = t;
      } else if (t != first) {
        same = false;
      }
      if (c.ownerActivityDepth != 1) {
        check("pool: depth 1 while held", false, "depth=" + c.ownerActivityDepth);
        return;
      }
      t.markNormal();
      t.close();
      if (c.ownerActivityDepth != 0 || c.ownerActivityThread != null) {
        check("pool: depth 0 after close", false,
            "depth=" + c.ownerActivityDepth + " thread=" + c.ownerActivityThread);
        return;
      }
    }
    check("pool: 1000 sequential cycles reuse slot 0",
        same && c.activityPool[0] == first, "same=" + same);
    // Nested depth 0..5: slots 0..3 pooled, entries 4+ allocate fresh.
    OwnerActivity[] toks = new OwnerActivity[6];
    for (int i = 0; i < toks.length; i++) {
      toks[i] = OwnerActivity.begin(s, c);
      if (c.ownerActivityDepth != i + 1) {
        check("pool: nested depth " + (i + 1), false,
            "depth=" + c.ownerActivityDepth);
        return;
      }
    }
    check("pool: nested depth reaches 6", c.ownerActivityDepth == 6,
        "depth=" + c.ownerActivityDepth);
    boolean distinct = true;
    for (int i = 0; i < 4; i++) {
      for (int j = i + 1; j < 4; j++) {
        if (c.activityPool[i] == c.activityPool[j]) {
          distinct = false;
        }
      }
    }
    check("pool: slots 0..3 distinct", distinct, "");
    for (int i = toks.length - 1; i >= 0; i--) {
      toks[i].markNormal();
      toks[i].close();
      if (c.ownerActivityDepth != i) {
        check("pool: LIFO unwind to " + i, false, "depth=" + c.ownerActivityDepth);
        return;
      }
    }
    check("pool: nested unwind to 0", c.ownerActivityDepth == 0
        && c.ownerActivityThread == null, "depth=" + c.ownerActivityDepth);
  }

  private static void ownerActivityNegative() {
    Scheduler s = new Scheduler(1);
    Capability c = s.caps.get(0);
    // Double close.
    OwnerActivity d = OwnerActivity.begin(s, c);
    d.markNormal();
    d.close();
    expectIse("pool: double close refuses", d::close);
    check("pool: depth intact after double close",
        c.ownerActivityDepth == 0 && c.ownerActivityThread == null,
        "depth=" + c.ownerActivityDepth);
    // Foreign-thread close.
    OwnerActivity f = OwnerActivity.begin(s, c);
    AtomicReference<Throwable> foreign = new AtomicReference<>();
    Thread th = new Thread(() -> {
      try {
        f.close();
      } catch (Throwable t) {
        foreign.set(t);
      }
    }, "w29i-foreign-close");
    th.start();
    try {
      th.join(30_000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("pool: foreign close join", false, "interrupted");
      return;
    }
    check("pool: foreign-thread close refuses",
        foreign.get() instanceof IllegalStateException, "got=" + foreign.get());
    check("pool: depth intact after foreign close",
        c.ownerActivityDepth == 1, "depth=" + c.ownerActivityDepth);
    f.markNormal();
    f.close();
    check("pool: owner closes after foreign refusal",
        c.ownerActivityDepth == 0, "depth=" + c.ownerActivityDepth);
    // Out-of-order close.
    OwnerActivity o1 = OwnerActivity.begin(s, c);
    OwnerActivity o2 = OwnerActivity.begin(s, c);
    expectIse("pool: out-of-order close refuses", o1::close);
    check("pool: depth intact after out-of-order close",
        c.ownerActivityDepth == 2, "depth=" + c.ownerActivityDepth);
    o2.markNormal();
    o2.close();
    check("pool: top closes after refusal", c.ownerActivityDepth == 1,
        "depth=" + c.ownerActivityDepth);
    o1.markNormal();
    o1.close();
    check("pool: bottom closes last", c.ownerActivityDepth == 0
        && c.ownerActivityThread == null, "depth=" + c.ownerActivityDepth);
    // Unclosed leaked token: closing it early is out-of-order and refuses.
    OwnerActivity l1 = OwnerActivity.begin(s, c);
    OwnerActivity l2 = OwnerActivity.begin(s, c);
    expectIse("pool: leaked token close refuses", l1::close);
    check("pool: depth intact after leaked close attempt",
        c.ownerActivityDepth == 2, "depth=" + c.ownerActivityDepth);
    l2.markNormal();
    l2.close();
    l1.markNormal();
    l1.close();
    check("pool: leaked token unwinds LIFO clean",
        c.ownerActivityDepth == 0 && c.ownerActivityThread == null,
        "depth=" + c.ownerActivityDepth);
  }

  // ------------------------------------------------------------ Fiber.raise

  private static final class W29IRaiseHandler extends Code {
    final AtomicReference<Object> seen = new AtomicReference<>();
    Info self;

    @Override
    public int run(int label, Fiber f) {
      seen.set(f.r[0]);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber raiseSetup() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    W29IRaiseHandler handler = new W29IRaiseHandler();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "w29i-raise", 0, 1, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    f.next = ContinueResume.frame();
    return f;
  }

  private static void raiseSyncPreservesPollFlags() {
    Fiber f = raiseSetup();
    f.deliveringAsync = false;
    f.refreshPollFlags();
    check("raise: sync precondition pollFlags 0",
        f.pollFlags == 0, "pollFlags=" + f.pollFlags);
    Object payload = "w29i-sync";
    int st = f.raiseUser(payload);
    check("raise: sync raiseUser status RAISE", st == Abi.RAISE, "st=" + st);
    check("raise: sync raiseUser preserves pollFlags",
        f.pollFlags == 0, "pollFlags=" + f.pollFlags);
    check("raise: sync raised USER payload identical",
        f.raised != null && HsException.USER.equals(f.raised.tag())
            && f.raised.payload() == payload,
        "raised=" + f.raised);
  }

  private static void raiseAsyncClearsDelivering() {
    Fiber f = raiseSetup();
    f.deliveringAsync = true;
    f.refreshPollFlags();
    check("raise: async precondition DELIVERING bit set",
        f.pollFlags == Fiber.POLL_DELIVERING_BIT, "pollFlags=" + f.pollFlags);
    HsException ex = new HsException(HsException.USER, "w29i-async");
    int st = f.raise(ex);
    check("raise: async raise status RAISE", st == Abi.RAISE, "st=" + st);
    check("raise: async raise clears POLL_DELIVERING_BIT",
        (f.pollFlags & Fiber.POLL_DELIVERING_BIT) == 0,
        "pollFlags=" + f.pollFlags);
    check("raise: async raised identical", f.raised == ex, "raised=" + f.raised);
  }

  // --------------------------------------------- Scheduler fused fast path

  private static final class W29IPut extends Code {
    final MVar m;
    final int total;
    int done;
    Info self;

    W29IPut(MVar m, int total) {
      this.m = m;
      this.total = total;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        done++;
      }
      while (done < total) {
        f.r[1] = "v" + done;
        f.next = Info.block(this, 1, Abi.RETURN_POINT, "w29i-put-resume", 0, 1, 0, 0);
        int st = m.put(f);
        if (st == Abi.CONTINUE) {
          done++;
          continue;
        }
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        return f.fault("put st=" + st);
      }
      f.next = Stop.frame(0, 0);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class W29ITake extends Code {
    final MVar m;
    final int total;
    final List<String> taken;
    int done;
    Info self;

    W29ITake(MVar m, int total, List<String> taken) {
      this.m = m;
      this.total = total;
      this.taken = taken;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        taken.add(String.valueOf(f.r[0]));
        done++;
      }
      while (done < total) {
        f.next = Info.block(this, 1, Abi.RETURN_POINT, "w29i-take-resume", 0, 1, 0, 0);
        int st = m.take(f);
        if (st == Abi.CONTINUE) {
          if (f.r[0] == null) {
            return f.fault("take null value");
          }
          taken.add(String.valueOf(f.r[0]));
          done++;
          continue;
        }
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        return f.fault("take st=" + st);
      }
      f.next = Stop.frame(0, 0);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void schedPingPong1Cap() {
    Scheduler s = new Scheduler(1);
    try {
      MVar m = new MVar(s.trace);
      List<String> taken = new ArrayList<>();
      W29IPut put = new W29IPut(m, 8);
      put.self = Info.block(put, 0, Abi.FUNCTION, "w29i-put", 0, 0, 0, 0);
      W29ITake take = new W29ITake(m, 8, taken);
      take.self = Info.block(take, 0, Abi.FUNCTION, "w29i-take", 0, 0, 0, 0);
      Fiber pf = s.newFiber(0);
      pf.next = put.self;
      Fiber tf = s.newFiber(0);
      tf.next = take.self;
      int guard = 0;
      while ((pf.state != FiberState.DONE || tf.state != FiberState.DONE)
          && guard++ < 100_000) {
        s.stepCapability(0);
      }
      List<String> want = new ArrayList<>();
      for (int i = 0; i < 8; i++) {
        want.add("v" + i);
      }
      check("sched: 1-cap ping-pong completes",
          pf.state == FiberState.DONE && tf.state == FiberState.DONE,
          "put=" + pf.state + " take=" + tf.state + " guard=" + guard);
      check("sched: 1-cap exact ping-pong order",
          taken.equals(want), "taken=" + taken);
      check("sched: 1-cap MVar empty at end", m.isEmpty(),
          "full=" + m.isFull());
      check("sched: 1-cap zero faults",
          pf.faultMessage() == null && tf.faultMessage() == null,
          "put=" + pf.faultMessage() + " take=" + tf.faultMessage());
      assertCapClean("sched: 1-cap", s, 0);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  private static final class W29IYield extends Code {
    final List<String> log;
    final String tag;
    int runs;
    Info self;

    W29IYield(List<String> log, String tag) {
      this.log = log;
      this.tag = tag;
    }

    @Override
    public int run(int label, Fiber f) {
      log.add(tag);
      runs++;
      if (runs < 3) {
        return Abi.YIELD;
      }
      f.next = Stop.frame(0, 0);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void schedRoundRobin4Cap() {
    Scheduler s = new Scheduler(4);
    try {
      List<String> log = new ArrayList<>();
      Fiber[] fibers = new Fiber[4];
      for (int cap = 0; cap < 4; cap++) {
        W29IYield body = new W29IYield(log, "f" + cap);
        body.self = Info.block(body, 0, Abi.FUNCTION, "w29i-yield" + cap, 0, 0, 0, 0);
        // Keep the body reachable from the fiber without a shared table.
        Fiber f = s.newFiber(cap);
        f.next = body.self;
        f.r[0] = body;
        fibers[cap] = f;
      }
      int guard = 0;
      for (;;) {
        boolean allDone = true;
        for (Fiber f : fibers) {
          if (f.state != FiberState.DONE) {
            allDone = false;
          }
        }
        if (allDone || guard++ >= 200) {
          break;
        }
        for (int cap = 0; cap < 4; cap++) {
          s.stepCapability(cap);
        }
      }
      List<String> want = new ArrayList<>();
      for (int r = 0; r < 3; r++) {
        for (int cap = 0; cap < 4; cap++) {
          want.add("f" + cap);
        }
      }
      boolean allDone = true;
      boolean noFault = true;
      for (Fiber f : fibers) {
        allDone &= f.state == FiberState.DONE;
        noFault &= f.faultMessage() == null;
      }
      check("sched: 4-cap workers complete", allDone, "guard=" + guard);
      check("sched: 4-cap exact round-robin order", log.equals(want), "log=" + log);
      check("sched: 4-cap zero faults", noFault, "");
      for (int cap = 0; cap < 4; cap++) {
        assertCapClean("sched: 4-cap cap" + cap, s, cap);
      }
    } finally {
      for (int cap = 0; cap < 4; cap++) {
        try {
          s.unbindCarrier(cap);
        } catch (RuntimeException ignored) {
          // Already unbound.
        }
      }
    }
  }

  private static final class W29ITagged extends Code {
    final AtomicReference<String> seen;
    Info self;

    W29ITagged(AtomicReference<String> seen) {
      this.seen = seen;
    }

    @Override
    public int run(int label, Fiber f) {
      // USER catch# delivers payload(), not the HsException wrapper.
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

  private static void schedThrowToDeliver() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar(s.trace);
      AtomicReference<String> seen = new AtomicReference<>();
      W29ITagged handler = new W29ITagged(seen);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "w29i-tt", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      CatchFrame.push(t, handler.self, Abi.UNMASKED);
      t.mask = Abi.UNMASKED;
      t.next = ContinueResume.frame();
      dequeue(s, t);
      check("sched: throwTo target parks on take",
          m.take(t) == Abi.BLOCK && t.state == FiberState.BLOCKED,
          "state=" + t.state);
      Fiber snd = MVarCheck.newUnqueued(s, 0);
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "w29i-kill"));
      check("sched: throwTo async cancel delivered", "delivered".equals(ack), "ack=" + ack);
      for (int i = 0; i < 20 && t.state != FiberState.DONE; i++) {
        s.stepCapability(0);
      }
      check("sched: handler ran with exact payload",
          "w29i-kill".equals(seen.get()), "seen=" + seen.get());
      check("sched: throwTo target DONE fault-free",
          t.state == FiberState.DONE && t.faultMessage() == null,
          "state=" + t.state + " fault=" + t.faultMessage());
      check("sched: MVar empty after delivery", m.isEmpty(),
          "full=" + m.isFull());
      assertCapClean("sched: throwTo", s, 0);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  private static void schedAsyncCancel() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber w = MVarCheck.newUnqueued(s, 0);
    w.next = ContinueResume.frame();
    check("sched: cancel target parks on take",
        m.take(w) == Abi.BLOCK && w.state == FiberState.BLOCKED,
        "state=" + w.state);
    CancelResult r;
    synchronized (RtsLock.LOCK) {
      r = w.clearBlockForAsync();
    }
    check("sched: async cancel REMOVED", r == CancelResult.REMOVED, "got=" + r);
    check("sched: cancelled waiter detached",
        w.state == FiberState.READY && w.blockedOn == null && w.waitToken == null,
        "state=" + w.state);
    check("sched: cancelled waiter never requeued",
        !s.caps.get(0).runq.contains(w), "runq holds a stale fiber");
    Fiber p = MVarCheck.newUnqueued(s, 0);
    p.r[1] = "K";
    p.next = ContinueResume.frame();
    check("sched: put after cancel CONTINUE", m.put(p) == Abi.CONTINUE, "");
    Fiber q = MVarCheck.newUnqueued(s, 0);
    q.next = ContinueResume.frame();
    check("sched: take after cancel gets K",
        m.take(q) == Abi.CONTINUE && "K".equals(q.r[0]), "r0=" + q.r[0]);
    check("sched: MVar empty at end", m.isEmpty(), "full=" + m.isFull());
    assertCapClean("sched: cancel", s, 0);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    timerEmptyFireDue();
    timerFutureCancel();
    timerNoTraceSilent();
    timerOutOfOrderDeadlines();
    ownerActivityPooling();
    ownerActivityNegative();
    raiseSyncPreservesPollFlags();
    raiseAsyncClearsDelivering();
    schedPingPong1Cap();
    schedRoundRobin4Cap();
    schedThrowToDeliver();
    schedAsyncCancel();
    System.out.println("wave29i-sched-timer-raise " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
