// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Runtime entry points for {@code fork#} and {@code forkOn#}. */
public final class ForkOps {
  private static final Code CHILD_BOOT = new ChildBoot();
  private static final Info CHILD_ENTRY = Info.blockWithFormal(
      CHILD_BOOT, 0, Abi.FUNCTION, "<fork-child>", 0, 1, 1, 0, 0);

  private ForkOps() {}

  /** Spawn an unbound child on the parent's capability and return its canonical handle. */
  public static ThreadId fork(Fiber parent, Object action) {
    Scheduler scheduler = ownedScheduler(parent);
    return spawn(scheduler, parent, action, parent.capId, false);
  }

  /** Spawn an unbound, capability-locked child on the unsigned CPU residue. */
  public static ThreadId forkOn(Fiber parent, long cpu, Object action) {
    Scheduler scheduler = ownedScheduler(parent);
    int cap = (int) Long.remainderUnsigned(cpu, scheduler.caps.size());
    return spawn(scheduler, parent, action, cap, true);
  }

  /** Shared package path keeps the scheduler-owner check explicit and testable. */
  static ThreadId spawn(Scheduler scheduler, Fiber parent, Object action,
      int cap, boolean capabilityLocked) {
    if (parent == null) {
      throw new IllegalArgumentException("fork: null parent");
    }
    if (scheduler == null || parent.scheduler != scheduler) {
      throw new IllegalArgumentException("fork: parent not owned by scheduler");
    }
    return scheduler.forkConfigured(parent, CHILD_ENTRY, action, cap, capabilityLocked).threadId;
  }

  private static Scheduler ownedScheduler(Fiber parent) {
    if (parent == null) {
      throw new IllegalArgumentException("fork: null parent");
    }
    Scheduler scheduler = parent.scheduler;
    if (scheduler == null) {
      throw new IllegalArgumentException("fork: parent has no scheduler");
    }
    return scheduler;
  }

  /** Cold fault builder; see the kill-seam cold-outlining Note in KillThreadOps. */
  private static int faultBootLabel(Fiber fiber, int label) {
    return fiber.fault("fork child boot label " + label);
  }

  private static final class ChildBoot extends Code {
    @Override
    public int run(int label, Fiber fiber) {
      if (label != 0) {
        // Cold fault builder (see the kill-seam cold-outlining Note in
        // KillThreadOps): keeps the child boot entry concat-free like
        // every other hot entry in this lane.
        return faultBootLabel(fiber, label);
      }
      return Apply.applyVoid(fiber, fiber.r[0]);
    }

    @Override
    public Info info(int label) {
      if (label != 0) {
        throw new IllegalArgumentException("fork child boot label " + label);
      }
      return CHILD_ENTRY;
    }
  }
}
