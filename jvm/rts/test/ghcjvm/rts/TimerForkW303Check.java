// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W303 {@code System.Timeout} / {@code threadDelay} / fork triad check.
 *
 * <p>Regression legs (fail before the W303 fixes): {@code forkOn} must
 * reduce the capability unsigned (native {@code scheduleThreadOn}:
 * {@code StgWord cpu %= enabled_capabilities}), the REAL timer queue must
 * order by the nano deadline (the ceiled-ms projection strands an
 * early-nanos handle behind a later one across a truncated-ms boundary),
 * and a settled-but-listed timeout entry must never bound
 * {@code nextDeadlineNanos} (a dead past deadline makes the ingress probe
 * spin on a fire that can never happen).
 *
 * <p>Positive legs: the T8343 nested shape (outer long timeout over an
 * inner short timeout blocked on an interruptible wait resolves
 * {@code Just Nothing} and leaves no armed entry to fire late), REAL
 * {@code delay#} never-early at sub-ms scale, VIRTUAL ceiling pinning.
 * Negative legs: null/foreign/schedulerless refusals fail closed.
 */
public final class TimerForkW303Check {
  private TimerForkW303Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "PASS " : "FAIL ") + name + " " + detail);
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static final Object TEST_NOTHING = new Object();
  private static final Info TEST_JUST_INFO = Info.constructor("<w303-Just>", 2, new byte[] {1});
  private static final Info TEST_IHASH_INFO = Info.constructor("<w303-I#>", 1, new byte[] {1});
  private static final Object TEST_ACTION = new Object();

  private static Con.W1 boxed(long micros) {
    return new Con.W1(TEST_IHASH_INFO, micros);
  }

  private static final class RootCode extends Code {
    @Override public int run(int label, Fiber fiber) { return Abi.DONE; }
    @Override public Info info(int label) { return ROOT; }
  }

  private static final RootCode ROOT_CODE = new RootCode();
  private static final Info ROOT =
      Info.blockWithFormal(ROOT_CODE, 0, Abi.FUNCTION, "w303-root", 0, 0, 0, 0, 0);

  private static final class ActionCode extends Code {
    @Override public int run(int label, Fiber fiber) { return Abi.RETURN; }
    @Override public Info info(int label) {
      return Info.blockWithFormal(this, 0, Abi.FUNCTION, "w303-act", 0, 0, 1, 0, 0);
    }
  }

  private static Pap action() {
    return Pap.ofFunction(
        Info.blockWithFormal(new ActionCode(), 0, Abi.FUNCTION, "w303-act", 0, 0, 1, 0, 0));
  }

  private static Fiber parent(Scheduler scheduler) {
    Fiber root = scheduler.newRoot(0, 1000, 64, true, ROOT, false);
    scheduler.takeNext(scheduler.caps.get(0));
    return root;
  }

  /** One-shot {@code takeMVar} action (Wave29AZ harness shape). */
  private static final class TakeAction extends Code implements ResumePoint {
    final MVar mv;
    final Info fun;
    final Info resume;
    boolean inFlight;

    TakeAction(MVar mv) {
      this.mv = mv;
      this.fun = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<w303-take>", 0, 0, 1, 0, 0);
      this.resume = Info.block(this, 1, Abi.RETURN_POINT, "<w303-take-resume>", 0, 1, 0, 1);
    }

    @Override public Info info() { return resume; }

    @Override public int run(int label, Fiber f) {
      f.next = resume;
      if (!(inFlight && f.blockedOn == null)) {
        int st = mv.take(f);
        if (st == Abi.BLOCK) {
          inFlight = true;
          return Abi.BLOCK;
        }
        if (st != Abi.CONTINUE) {
          return st;
        }
      }
      inFlight = false;
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return label == 0 ? fun : resume; }
  }

  /** Runs an inner {@code enterTimeout} under the outer one. */
  private static final class NestAction extends Code implements ResumePoint {
    final Object innerBoxed;
    final Object innerAction;
    final Info fun;
    final Info resume;

    NestAction(Object innerBoxed, Object innerAction) {
      this.innerBoxed = innerBoxed;
      this.innerAction = innerAction;
      this.fun = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<w303-nest>", 0, 0, 1, 0, 0);
      this.resume = Info.block(this, 1, Abi.RETURN_POINT, "<w303-nest-resume>", 0, 1, 0, 1);
    }

    @Override public Info info() { return resume; }

    @Override public int run(int label, Fiber f) {
      f.next = resume;
      return TimeoutOps.enterTimeout(
          f, innerBoxed, innerAction, TEST_IHASH_INFO, TEST_JUST_INFO, TEST_NOTHING);
    }

    @Override public Info info(int label) { return label == 0 ? fun : resume; }
  }

  private static final class DoneRecorder extends Code {
    final int[] outcome;
    final Object[] result;

    DoneRecorder(int[] outcome, Object[] result) {
      this.outcome = outcome;
      this.result = result;
    }

    static Info infoFor(DoneRecorder rec) {
      return Info.block(rec, 0, Abi.RETURN_POINT, "<w303-done>", 0, 1, 0, 1);
    }

    @Override public int run(int label, Fiber f) {
      result[0] = f.r[0];
      f.r[0] = null;
      outcome[0] = Abi.DONE;
      return Abi.DONE;
    }

    @Override public Info info(int label) { return infoFor(this); }
  }

  /** Fiber body driving one {@code enterTimeout} under a done recorder. */
  private static final class Driver extends Code {
    final Object nBoxed;
    final Object action;
    final int[] outcome = new int[] {-424242};
    final Object[] result = new Object[1];
    final Info entry;

    Driver(Object nBoxed, Object action) {
      this.nBoxed = nBoxed;
      this.action = action;
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, "<w303-driver>", 0, 2, 0, 2);
    }

    @Override public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushContinuation(DoneRecorder.infoFor(new DoneRecorder(outcome, result)));
      return TimeoutOps.enterTimeout(
          f, nBoxed, action, TEST_IHASH_INFO, TEST_JUST_INFO, TEST_NOTHING);
    }

    @Override public Info info(int label) { return entry; }
  }

  private static void pumpUntil(Scheduler s, Fiber f, long nanosBound) {
    long end = System.nanoTime() + nanosBound;
    while (f.state != FiberState.DONE && System.nanoTime() < end) {
      if (!s.step()) {
        try {
          Thread.sleep(1);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
          return;
        }
      }
    }
  }

  // ------------------------------------------------------------ fork legs

  private static void forkOnUnsignedTable() {
    Scheduler s = new Scheduler(3);
    try {
      Fiber parent = parent(s);
      long[] cpus = {-1L, Long.MIN_VALUE, Long.MAX_VALUE,
          Long.MIN_VALUE + 1, Long.MIN_VALUE + 2, Long.MAX_VALUE - 1};
      int[] expected = {0, 2, 1, 0, 1, 0};
      boolean ok = true;
      StringBuilder detail = new StringBuilder();
      for (int i = 0; i < cpus.length; i++) {
        Fiber child = ForkOps.forkOn(parent, cpus[i], action()).fiber;
        if (child.capId != expected[i] || !child.capabilityLocked || child.osBound) {
          ok = false;
          detail.append("cpu=").append(cpus[i]).append(" got=").append(child.capId)
              .append(" want=").append(expected[i]).append("; ");
        }
      }
      check("forkon-unsigned-table", ok, detail.toString());
      // Positive: plain fork inherits cap + mask, clears affinity.
      Fiber capOne = null;
      for (Fiber f : s.fibersSnapshot()) {
        if (f.capId == 1 && f != parent) {
          capOne = f;
        }
      }
      capOne.mask = Abi.MASKED_INTERRUPTIBLE;
      Fiber plain = ForkOps.fork(capOne, action()).fiber;
      check("forkon-plain-inherits",
          plain.capId == 1 && plain.mask == Abi.MASKED_INTERRUPTIBLE
              && !plain.capabilityLocked && !plain.osBound,
          "cap=" + plain.capId + " mask=" + plain.mask);
    } finally {
      s.shutdown();
    }
  }

  private static void forkRefusals() {
    Scheduler s = new Scheduler(1);
    Scheduler foreign = new Scheduler(1);
    try {
      Fiber parent = parent(s);
      Fiber foreignParent = parent(foreign);
      boolean nullOk = false;
      try {
        ForkOps.fork(null, action());
      } catch (IllegalArgumentException expected) {
        nullOk = true;
      }
      check("fork-null-parent-refused", nullOk, "no throw");
      boolean foreignOk = false;
      try {
        ForkOps.spawn(s, foreignParent, action(), 0, false);
      } catch (IllegalArgumentException expected) {
        foreignOk = true;
      }
      check("fork-foreign-refused", foreignOk, "no throw");
      Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      boolean noSched = false;
      try {
        ForkOps.fork(bare, action());
      } catch (IllegalArgumentException expected) {
        noSched = true;
      }
      check("fork-schedulerless-refused", noSched && parent.faultMessage() == null, "no throw");
    } finally {
      foreign.shutdown();
      s.shutdown();
    }
  }

  // ---------------------------------------------------------- timer legs

  private static void realQueueNanosFirst() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.REAL, s.trace);
      s.attachTimers(ts);
      Fiber fa = s.newFiber(0);
      Fiber fb = s.newFiber(0);
      WaitEdge edgeA = new WaitEdge(WaitEdge.Kind.TIMER,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, ts, fa, 1L);
      WaitEdge edgeB = new WaitEdge(WaitEdge.Kind.TIMER,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, ts, fb, 2L);
      long now = System.nanoTime();
      // A: earlier ceiled-ms deadline (2) but later nano deadline (+5ms).
      // B: later ceiled-ms deadline (3) but already due in nanos.
      TimerService.Handle ha =
          new TimerService.Handle(ts, 1L, 2L, now + 5_000_000L, fa, edgeA);
      TimerService.Handle hb =
          new TimerService.Handle(ts, 2L, 3L, now - 1_000_000L, fb, edgeB);
      synchronized (RtsLock.LOCK) {
        ha.link(fa, edgeA);
        hb.link(fb, edgeB);
      }
      int fired = ts.fireDue();
      check("real-queue-nanos-first",
          fired == 1 && edgeB.state() == WaitEdge.State.AWAKE
              && edgeA.state() == WaitEdge.State.BLOCKED,
          "fired=" + fired + " a=" + edgeA.state() + " b=" + edgeB.state());
    } finally {
      s.shutdown();
    }
  }

  private static void deadEntryMinReset() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      TimeoutOps.Queue q = s.timeoutQueue();
      TimeoutOps.TimeoutEntry e1 = TimeoutOps.arm(q, f, 1_000_000L, TEST_JUST_INFO, TEST_NOTHING);
      TimeoutOps.TimeoutEntry e2 = TimeoutOps.arm(q, f, 2_000_000L, TEST_JUST_INFO, TEST_NOTHING);
      // Simulate the flag-won race: settled in place, still listed.
      e1.cancelled = true;
      TimeoutOps.cancelAndPrune(e2);
      check("dead-entry-min-reset", q.nextDeadlineNanos == Long.MAX_VALUE,
          "min=" + q.nextDeadlineNanos);
      TimeoutOps.TimeoutEntry e3 = TimeoutOps.arm(q, f, 1L, TEST_JUST_INFO, TEST_NOTHING);
      e3.consumed = true;
      Thread.sleep(5);
      int fired = TimeoutOps.fireDue(q);
      check("dead-entry-pruned-on-fire",
          fired == 0 && !q.entries.contains(e3) && q.nextDeadlineNanos == Long.MAX_VALUE,
          "fired=" + fired + " entries=" + q.entries.size() + " min=" + q.nextDeadlineNanos);
    } finally {
      s.shutdown();
    }
  }

  private static void delayLegs() throws Exception {
    // REAL never-early: a 20ms delay# must not fire at once, must fire after.
    Scheduler s = new Scheduler(1);
    TimerService.Handle firedHandle;
    try {
      TimerService ts = new TimerService(TimerService.Mode.REAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 20_000L);
      boolean parked = st == Abi.BLOCK && f.state == FiberState.BLOCKED
          && f.blockedOn instanceof TimerService.Handle;
      int early = ts.fireDue();
      check("delay-real-never-early", parked && early == 0, "st=" + st + " early=" + early);
      firedHandle = (TimerService.Handle) f.blockedOn;
      Thread.sleep(40);
      int due = ts.fireDue();
      check("delay-real-fires-after-deadline", due == 1, "due=" + due);
      boolean cancelAfterFire = ts.cancel(firedHandle);
      check("timer-cancel-after-fire-false", !cancelAfterFire, "cancel=" + cancelAfterFire);
    } finally {
      s.shutdown();
    }
    // VIRTUAL policy pin: 500us ceilings to a 1ms deadline (never early).
    Scheduler sv = new Scheduler(1);
    try {
      // Own trace list: the scheduler trace is disabled under fastRuntime.
      List<String> ttrace = new ArrayList<>();
      TimerService tv = new TimerService(TimerService.Mode.VIRTUAL, ttrace);
      sv.attachTimers(tv);
      Fiber fv = sv.newFiber(0);
      fv.next = ContinueResume.frame();
      long now = tv.now();
      Delay.delayUs(fv, 500L);
      TimerService.Handle hv = (TimerService.Handle) fv.blockedOn;
      tv.advanceVirtual(0);
      boolean noFireYet = !ttrace.contains("timer-fire");
      tv.advanceVirtual(1);
      check("delay-virtual-ceiling-500us",
          hv.deadline - now == 1L && noFireYet && ttrace.contains("timer-fire"),
          "delta=" + (hv.deadline - now) + " noFireYet=" + noFireYet + " trace=" + ttrace);
    } finally {
      sv.shutdown();
    }
  }

  private static void delayRefusals() {
    boolean npe = false;
    try {
      Delay.delayUs(null, 1L);
    } catch (NullPointerException expected) {
      npe = expected.getMessage() != null && expected.getMessage().contains("delay");
    }
    check("delay-null-fiber-refused", npe, "no throw");
    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int st = Delay.delayUs(bare, 1L);
    check("delay-schedulerless-faults",
        st == Abi.FAULT && bare.faultMessage() != null
            && bare.faultMessage().contains("timer"),
        "st=" + st);
  }

  private static void timeoutFallnegative() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      int st = TimeoutOps.enterTimeout(
          f, boxed(-1L), TEST_ACTION, TEST_IHASH_INFO, TEST_JUST_INFO, TEST_NOTHING);
      check("timeout-negative-fallback",
          st == TimeoutOps.FALLBACK && s.timeoutQueue().entries.isEmpty(),
          "st=" + st);
    } finally {
      s.shutdown();
    }
  }

  /** T8343 shape: outer timeout over inner timeout blocked on takeMVar={}. */
  private static void nestedT8343Shape() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar mv = new MVar();
      TakeAction take = new TakeAction(mv);
      NestAction outer = new NestAction(boxed(1L), Pap.ofFunction(take.fun));
      Driver d = new Driver(boxed(300_000L), Pap.ofFunction(outer.fun));
      Fiber f = s.newFiber(0);
      f.mountedCap = s.caps.get(0);
      f.next = d.entry;
      pumpUntil(s, f, 5_000_000_000L);
      Object r = d.result[0];
      boolean justNothing = r instanceof Con.R1 c && c.info == TEST_JUST_INFO
          && c.r0 == TEST_NOTHING;
      check("nested-inner-just-nothing",
          f.state == FiberState.DONE && justNothing, "state=" + f.state + " r=" + r);
      // Outlive the outer 300ms deadline: no late spurious fire may arrive.
      pumpUntil(s, f, 100_000_000L);
      try {
        Thread.sleep(350);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
      }
      s.runUntilIdle();
      check("nested-outer-queue-clean",
          s.timeoutQueue().entries.isEmpty() && f.state == FiberState.DONE
              && d.result[0] == r,
          "entries=" + s.timeoutQueue().entries.size() + " r=" + d.result[0]);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  public static void main(String[] args) throws Exception {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    System.setProperty("ghcjvm.fastRuntime", "true");
    try {
      RtsSwitchPoints.resetForTests();
      forkOnUnsignedTable();
      forkRefusals();
      realQueueNanosFirst();
      deadEntryMinReset();
      delayLegs();
      delayRefusals();
      timeoutFallnegative();
      nestedT8343Shape();
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("W303-FAILURES=" + FAILURES);
      System.exit(1);
    }
    System.out.println("W303-OK passed=" + passed);
  }
}
