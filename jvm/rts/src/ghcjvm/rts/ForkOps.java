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
   * Spawn an unbound, capability-locked child on the CPU residue. Native
   * {@code scheduleThreadOn} takes the capability as a {@code StgWord} and
   * reduces it with unsigned {@code cpu %= enabled_capabilities}
   * (rts/Schedule.c), so the {@code Int#} bit pattern is reinterpreted
   * unsigned: negative indices land by their two's-complement value
   * ({@code -1} maps to cap 0 when there are 3 caps), exactly as native
   * GHC selects. Signed {@code floorMod} would send negative indices to
   * a different capability than native.
   */
  public static ThreadId forkOn(Fiber parent, long cpu, Object action) {
    Scheduler scheduler = ownedScheduler(parent);
    int caps = scheduler.caps.size();
    if (caps == 0) {
      throw refuseNoCaps();
    }
    int cap = (int) Long.remainderUnsigned(cpu, caps);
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
    // Capture the minted holder inside the publication lock (See Note
    // [ThreadId Lifetime Retirement] in ThreadId): forkConfigured commits
    // checkout+publication under RtsLock, and retirement takes the same
    // lock, so holding it across the memo read means the returned holder
    // is always this spawn's generation — never a replacement installed
    // by a racing recycle between forkConfigured returning and a bare
    // .threadId read outside the lock.
    synchronized (RtsLock.LOCK) {
      return scheduler.forkConfigured(parent, CHILD_ENTRY, action, cap, capabilityLocked).threadId;
    }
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
  private static IllegalArgumentException refuseNoCaps() {
    return new IllegalArgumentException("forkOn: scheduler has no capabilities");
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
