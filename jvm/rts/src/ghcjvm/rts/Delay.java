// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code delay#} RTS entry (Goal 0024 D1, delay# BLOCK-resume slice).
 *
 * <p>Single frozen entry {@link #delayUs(Fiber, long)}: converts the
 * {@code Int#} microsecond argument (pinned
 * {@code primops/vendor/primops.txt.pp:3245-3250}, {@code DelayOp}) to the
 * millisecond delay the frozen {@link TimerService#arm(Fiber, long)}
 * producer takes, parks the fiber, and returns {@link Abi#BLOCK}. There is
 * no CONTINUE result: the call either parks (BLOCK) or fails closed
 * (FAULT). Mode-agnostic: VIRTUAL vs REAL is chosen at {@link
 * TimerService} construction, never here.
 *
 * <p>Numeric policy (governor answers (2)+(3), pending differentials per
 * INV-TEST-003): ceiling {@code ms = (us-1)/1000+1}, {@code us <= 0 -> 0},
 * saturating within {@code long}. The division-first form never overflows:
 * the naive {@code (us+999)/1000} wraps negative at {@code us >=
 * Long.MAX_VALUE-998} (which would fire immediately, violating
 * never-early); the frozen form's maximum is {@code
 * (Long.MAX_VALUE-1)/1000+1 = 9223372036854776}. {@code delay# 0}
 * parks-and-fires (deadline {@code == now}, yields at least once).
 *
 * <p>RC-2 / INV-STACK-003: the caller (the {@code DelayFamily} handler)
 * must install {@code ContinueResume.frame()} into {@code f.next} BEFORE
 * this call; otherwise checking-mode dispatch faults ({@link
 * Dispatcher} BLOCK arm). This method never touches {@code f.next}.
 *
 * <p>Recorded limitation (governor answer (1)): production lone-delay
 * resume needs the {@code Main.runIo} idle pump (OUT of slice); until it
 * lands, a lone delayed fiber faults {@code root idle nonterminal}.
 *
 * <p>B3 inline-budget shape (See Note [B3 Bound-ThrowTo Inline Budget] in
 * {@link ThrowToWaitIndex}).
 */
public final class Delay {
  private Delay() {}

  /**
   * Park {@code f} for {@code us} microseconds on its scheduler's timer
   * service. Returns {@link Abi#BLOCK} always; a fiber without a scheduler
   * or timer service fails closed via {@link Fiber#fault} (never silent
   * CONTINUE). A null fiber throws {@link NullPointerException} (loud).
   */
  public static int delayUs(Fiber f, long us) {
    if (f == null) {
      return rejectNullFiber();
    }
    Scheduler s = f.scheduler;
    TimerService timers = s == null ? null : s.timers();
    if (timers == null) {
      return faultNoTimers(f);
    }
    long ms = us <= 0 ? 0 : (us - 1) / 1000 + 1;
    timers.arm(f, ms);
    return Abi.BLOCK;
  }

  /**
   * Cold null-fiber refusal, outlined so the hot {@link #delayUs} entry stays
   * well under the HotSpot C2 inline budget. Never returns.
   */
  private static int rejectNullFiber() {
    throw new NullPointerException("delay#: null fiber");
  }

  /**
   * Cold no-timer fault (schedulerless fiber or missing timer service),
   * outlined so the hot entry carries no string-concat or fault-call bytes.
   * Fails closed via {@link Fiber#fault}: never silent CONTINUE.
   */
  private static int faultNoTimers(Fiber f) {
    return f.fault("delay#: fiber " + f.id + " has no timer service");
  }
}
