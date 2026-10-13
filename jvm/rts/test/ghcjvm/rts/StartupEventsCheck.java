// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused proof for the production event-manager slice (Goal 0024 post-R4):
 * {@link StartupEvents#attach} wires real timers + NIO into the existing
 * {@link Scheduler#pollIngress} path, wakes parked fibers through the owned
 * {@link Scheduler#stepCapability} loop, settles under {@link
 * Scheduler#shutdown}, and leaves frozen root dispatch undisturbed.
 */
public final class StartupEventsCheck {
  private StartupEventsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    attachWiresServices();
    timerWakeThroughStep();
    nioWakeThroughStep();
    shutdownSettles();
    dispatchUndisturbed();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void attachWiresServices() throws Exception {
    Scheduler s = new Scheduler(1);
    StartupEvents.Handle h = StartupEvents.attach(s);
    check("events: attach returns a handle", h != null, "null handle");
    check("events: real timer service attached",
        h != null && h.timers() != null, "timers null");
    check("events: nio device attached", h != null && h.nio() != null, "nio null");
    int threw = 0;
    try {
      StartupEvents.attach(null);
    } catch (NullPointerException e) {
      threw++;
    }
    check("events: attach(null) refused", threw == 1, "threw=" + threw);
    s.shutdown();
  }

  private static void timerWakeThroughStep() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      StartupEvents.Handle h = StartupEvents.attach(s);
      Fiber f = s.newFiber(0);
      h.timers().arm(f, 15);
      check("events: timer parks the fiber off the run queue",
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      // Production ingress: stepCapability polls fireDue, drains the wake on
      // the owning carrier, and redispatches. Generous 5s cap for loaded hosts.
      long deadline = System.nanoTime() + 5_000_000_000L;
      while (f.state != FiberState.DONE && System.nanoTime() < deadline) {
        s.stepCapability(0);
        Thread.sleep(5);
      }
      check("events: real timer fires through step ingress",
          s.trace.contains("timer-fire"), "trace=" + s.trace);
      check("events: timer wake unparks and runs the fiber to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state + " blockedOn=" + f.blockedOn);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void nioWakeThroughStep() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      StartupEvents.Handle h = StartupEvents.attach(s);
      Fiber f = s.newFiber(0);
      h.nio().waitReadable(f);
      check("events: nio parks the fiber off the run queue",
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      h.nio().signal();
      // One owned step: pollIngress observes readiness, the drain applies the
      // wake, and the same step redispatches the fiber to DONE.
      s.stepCapability(0);
      check("events: nio readiness fires through step ingress",
          s.trace.contains("nio-ready"), "trace=" + s.trace);
      check("events: nio wake unparks and runs the fiber to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state + " blockedOn=" + f.blockedOn);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void shutdownSettles() throws Exception {
    Scheduler s = new Scheduler(1);
    StartupEvents.Handle h = StartupEvents.attach(s);
    Fiber f = s.newFiber(0);
    h.timers().arm(f, 3_600_000L);
    s.shutdown();
    check("events: shutdown settles the parked fiber",
        f.state == FiberState.DONE, "state=" + f.state);
    check("events: shutdown closes nio and records shutdown",
        s.trace.contains("nio-close") && s.trace.contains("shutdown"),
        "trace=" + s.trace);
  }

  /** Host entry: YIELD once, then DONE (mirrors StartupCheck.statusSeries). */
  static final class YieldOnce extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return calls == 1 ? Abi.YIELD : Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
    }
  }

  private static void dispatchUndisturbed() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      StartupEvents.attach(s);
      Info entry = Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
      Fiber root = s.newRoot(0, 100, 100, false, entry);
      boolean step1 = s.stepCapability(0);
      boolean step2 = s.stepCapability(0);
      boolean idleEnd = !s.stepCapability(0);
      boolean done = s.rootDispatchStatus(root) == Abi.DONE;
      check("events: attached scheduler still dispatches YIELD then DONE",
          step1 && step2 && idleEnd && done,
          "step1=" + step1 + " step2=" + step2 + " idle=" + idleEnd + " done=" + done);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
    check("events: cap0 carrier released after owned loop",
        s.caps.get(0).carrier == null, "carrier=" + s.caps.get(0).carrier);
  }
}
