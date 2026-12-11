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

  /**
   * Spawn an unbound, capability-locked child on the CPU residue. The base
   * contract interprets the capability modulo the capability count with
   * Haskell {@code mod} (floor) semantics, so negative and oversized
   * indices land on the same capability native GHC selects;
   * {@code remainderUnsigned} would send negative indices elsewhere.
   */
  public static ThreadId forkOn(Fiber parent, long cpu, Object action) {
    Scheduler scheduler = ownedScheduler(parent);
    int cap = Math.floorMod(cpu, scheduler.caps.size());
    return spawn(scheduler, parent, action, cap, true);
  }

  /*
   * Note [B3 RTS Concurrency Sched Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `fork`/`forkOn`/`spawn` are the hottest entries in this lane (every
   * `forkIO`/`forkOn` round funnels through them) and must stay compact
   * for C2 (`Code` length `<= 325`B, `FreqInlineSize`): the hot bodies
   * keep only the null guards, the scheduler-identity split, and the
   * `forkConfigured` tail call. Every refusal builder (all `new` + throw
   * bytes live here, never on the hot path) moves to cold out-of-line
   * helpers with byte-identical exception types and messages
   * (INV-RTS-001..004, INV-STACK-001..005). The same outlining covers
   * `ThreadOps.status` (null holder), `SparkPool.reclassifyFizzled`
   * (non-converted spark), and the already-outlined `Delay.delayUs`,
   * `BoundTaskPark.classify`, `KillThreadOps.killThread`,
   * `ThreadObserveOps` entries, and `UnboxedRet.fromBanks` arms, which
   * this slice pins without touching.
   */

  /** Shared package path keeps the scheduler-owner check explicit and testable. */
  static ThreadId spawn(Scheduler scheduler, Fiber parent, Object action,
      int cap, boolean capabilityLocked) {
    if (parent == null) {
      throw refuseNullParent();
    }
    if (scheduler == null || parent.scheduler != scheduler) {
      throw refuseNotOwned();
    }
    return scheduler.forkConfigured(parent, CHILD_ENTRY, action, cap, capabilityLocked).threadId;
  }

  private static Scheduler ownedScheduler(Fiber parent) {
    if (parent == null) {
      throw refuseNullParent();
    }
    Scheduler scheduler = parent.scheduler;
    if (scheduler == null) {
      throw refuseNoScheduler();
    }
    return scheduler;
  }

  /** Cold refusal builder (see Note [B3 RTS Concurrency Sched Inline Budget]). */
  private static IllegalArgumentException refuseNullParent() {
    return new IllegalArgumentException("fork: null parent");
  }

  /** Cold refusal builder (see Note [B3 RTS Concurrency Sched Inline Budget]). */
  private static IllegalArgumentException refuseNotOwned() {
    return new IllegalArgumentException("fork: parent not owned by scheduler");
  }

  /** Cold refusal builder (see Note [B3 RTS Concurrency Sched Inline Budget]). */
  private static IllegalArgumentException refuseNoScheduler() {
    return new IllegalArgumentException("fork: parent has no scheduler");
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
