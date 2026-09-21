// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * A′ owner-step session: sequences production package-private phases
 * ({@code pollIngress} → {@code drainOwnerInbox} → {@code takeNext} →
 * {@code resumeStm} → {@code runOne}) under a {@link Schedule}. Does not
 * re-implement {@link Scheduler#step()} responsibilities.
 *
 * <p><b>OU-8:</b> {@link Scheduler#stepCapability(int)} releases other caps
 * held by the same thread before binding. Scenarios that bind more than one
 * capability must observe that fact — do not assume single-cap bind for all
 * shapes.
 */
public final class OwnerStepSession {
  public final Scheduler scheduler;
  public final Schedule schedule;
  public final OrderedTrace trace = new OrderedTrace();

  /** Measured: production Scheduler implements {@link Waker}. */
  public final boolean productionWaker;

  /** Caps this thread has bound via {@link #bindCap(int)} (OU-8 observation). */
  private final List<Integer> boundCaps = new ArrayList<>();

  /** Last observed OU-8 release count from {@link #stepCap(int)}. */
  public int ou8OtherCapsReleased;

  public OwnerStepSession(int nCaps, Schedule schedule) {
    this.scheduler = new Scheduler(nCaps);
    this.schedule = schedule;
    this.productionWaker = ((Object) scheduler) instanceof Waker;
  }

  public void bindCap(int capId) {
    scheduler.bindCarrier(capId);
    if (!boundCaps.contains(capId)) {
      boundCaps.add(capId);
    }
  }

  public void unbindCap(int capId) {
    scheduler.unbindCarrier(capId);
    boundCaps.remove(Integer.valueOf(capId));
  }

  public void unbindAll() {
    for (Integer id : List.copyOf(boundCaps)) {
      try {
        scheduler.unbindCarrier(id);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
    boundCaps.clear();
  }

  public List<Integer> boundCapsSnapshot() {
    return List.copyOf(boundCaps);
  }

  /**
   * One owner step on {@code capId} via production phases (not {@code step()}).
   * Caller must hold the carrier bind for the capability loop (O2T-D2).
   *
   * @return true if a fiber was dispatched or STM retry handled
   */
  public boolean ownerStep(int capId) {
    Capability c = scheduler.caps.get(capId);
    scheduler.pollIngress();
    // WHEN_DRAIN: whether to drain before takeNext (re-enter drain lever).
    if (schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 0) {
      drain(capId);
    }
    Fiber f = scheduler.takeNext(c);
    if (f == null) {
      return false;
    }
    // WHICH_FIBER recorded by taking head; multi-fiber schedules may rotate.
    schedule.choose(Schedule.Point.WHICH_FIBER, 1);
    synchronized (RtsLock.LOCK) {
      scheduler.trace.add("run " + f.id + " cap=" + c.id);
    }
    StmTxn.Outcome resumed = scheduler.resumeStm(f);
    if (resumed == StmTxn.Outcome.RETRY) {
      synchronized (RtsLock.LOCK) {
        scheduler.trace.add("block " + f.id);
      }
      return true;
    }
    if (resumed == StmTxn.Outcome.COMMITTED || resumed == StmTxn.Outcome.ABORTED) {
      scheduler.ready(f);
      return true;
    }
    scheduler.runOne(c, f);
    // Map production wake accounting into ordered-trace vocabulary (R3/R16).
    harvestWakeAccounting();
    return true;
  }

  /**
   * Drive via production {@link Scheduler#stepCapability(int)} and record OU-8:
   * binding another cap releases other caps this thread still holds.
   */
  public boolean stepCap(int capId) {
    int before = countBoundCarriers();
    // If we already hold another cap, stepCapability must release it (OU-8).
    boolean heldOther = false;
    for (Capability c : scheduler.caps) {
      if (c.id != capId && c.carrier == Thread.currentThread()) {
        heldOther = true;
        break;
      }
    }
    boolean ran = scheduler.stepCapability(capId);
    int after = countBoundCarriers();
    if (heldOther) {
      ou8OtherCapsReleased++;
      trace.emit(
          "ou8_unbind_other",
          null,
          OrderedTrace.fields(
              "cap", Integer.valueOf(capId),
              "boundBefore", Integer.valueOf(before),
              "boundAfter", Integer.valueOf(after)));
    }
    // Refresh harness bind bookkeeping: stepCapability leaves target bound.
    boundCaps.clear();
    for (Capability c : scheduler.caps) {
      if (c.carrier == Thread.currentThread()) {
        boundCaps.add(c.id);
      }
    }
    harvestWakeAccounting();
    return ran;
  }

  private int countBoundCarriers() {
    int n = 0;
    for (Capability c : scheduler.caps) {
      if (c.carrier != null) {
        n++;
      }
    }
    return n;
  }

  public void drain(int capId) {
    scheduler.drainOwnerInbox(scheduler.caps.get(capId));
    trace.emit("drain", null, OrderedTrace.fields("cap", Integer.valueOf(capId)));
    harvestWakeAccounting();
  }

  public void post(Fiber fiber, Message message) {
    schedule.choose(Schedule.Point.WHEN_POST, 1);
    scheduler.postToOwner(fiber, message);
    trace.emit(
        "post",
        fiber.id,
        OrderedTrace.fields("kind", message.getClass().getSimpleName()));
  }

  public void notePark(Fiber fiber, String blocker) {
    trace.emit(
        "park",
        fiber.id,
        OrderedTrace.fields(
            "blocker", blocker,
            "state", fiber.state.name(),
            "tokenMatch", Boolean.valueOf(fiber.waitToken != null)));
  }

  /**
   * Fair-arm quiescence (design-r2 §7): drain + takeNext/runOne until fixpoint
   * or bound (≤64 re-entries). Checker must not drain inside itself.
   */
  public void drainToFixpoint(int capId, int bound) {
    bindCap(capId);
    try {
      for (int i = 0; i < bound; i++) {
        drain(capId);
        if (!ownerStep(capId)) {
          drain(capId);
          if (scheduler.caps.get(capId).inbox.isEmpty()
              && scheduler.caps.get(capId).runq.isEmpty()) {
            return;
          }
        }
      }
    } finally {
      // leave bind to caller policy; unbindAll at scenario end
    }
  }

  /**
   * Map production {@code wakeup-noop}/{@code wakeup-stale} / {@link
   * Scheduler#staleWakeRefused} into non-optional ordered events
   * {@code wake_noop_running} and {@code wake_mismatch} (design R3).
   */
  public void harvestWakeAccounting() {
    synchronized (RtsLock.LOCK) {
      for (String line : scheduler.trace) {
        if (line.contains("-noop ") && line.contains("state=RUNNING")) {
          // Dedup by emitting once per matching line via suffix marker.
          if (!line.endsWith(" #harness")) {
            // Cannot mutate Concurrent list element easily; count below.
          }
        }
      }
    }
    int noopRunning = 0;
    int mismatch = scheduler.staleWakeRefused;
    synchronized (RtsLock.LOCK) {
      for (String line : scheduler.trace) {
        if (line.contains("-noop ") && line.contains("state=RUNNING")) {
          noopRunning++;
        }
      }
    }
    // Emit cumulative deltas against prior emissions.
    int alreadyNoop = trace.count("wake_noop_running");
    int alreadyMismatch = trace.count("wake_mismatch");
    for (int i = alreadyNoop; i < noopRunning; i++) {
      trace.emit("wake_noop_running");
    }
    for (int i = alreadyMismatch; i < mismatch; i++) {
      trace.emit("wake_mismatch");
    }
  }

  /** Applied wake count from production scheduler.trace ({@code wakeup N}). */
  public int countAppliedWakes() {
    int n = 0;
    synchronized (RtsLock.LOCK) {
      for (String line : scheduler.trace) {
        if (line.startsWith("wakeup ") && !line.contains("-")) {
          n++;
        }
      }
    }
    return n;
  }

  public int countPostedWakeups() {
    int n = 0;
    synchronized (RtsLock.LOCK) {
      for (String line : scheduler.trace) {
        if (line.startsWith("post MessageWakeup")) {
          n++;
        }
      }
    }
    return n;
  }

  public int countNoopRunning() {
    int n = 0;
    synchronized (RtsLock.LOCK) {
      for (String line : scheduler.trace) {
        if (line.contains("-noop ") && line.contains("state=RUNNING")) {
          n++;
        }
      }
    }
    return n;
  }

  public boolean onRunq(Fiber f) {
    synchronized (RtsLock.LOCK) {
      return scheduler.caps.get(f.capId).runq.contains(f);
    }
  }

  public boolean inboxEmpty(int capId) {
    synchronized (RtsLock.LOCK) {
      return scheduler.caps.get(capId).inbox.isEmpty();
    }
  }

  public int runqCount(Fiber f) {
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (Fiber x : scheduler.caps.get(f.capId).runq) {
        if (x == f) {
          n++;
        }
      }
      return n;
    }
  }
}
