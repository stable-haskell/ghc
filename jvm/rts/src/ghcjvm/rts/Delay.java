// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code delay#} RTS entry (Goal 0024 D1, delay# BLOCK-resume slice).
 *
 * <p>Single frozen entry {@link #delayUs(Fiber, long)}: converts the
 * {@code Int#} microsecond argument (pinned
 * {@code primops/vendor/primops.txt.pp:3245-3250}, {@code DelayOp}) to the
 * nanosecond delay the frozen {@link TimerService#armNanos(Fiber, long)}
 * producer takes, parks the fiber, and returns {@link Abi#BLOCK}. There is
 * no CONTINUE result: the call either parks (BLOCK) or fails closed
 * (FAULT). Mode-agnostic: VIRTUAL vs REAL is chosen at {@link
 * TimerService} construction, never here.
 *
 * <p>Numeric policy (governor answers (2)+(3), pending differentials per
 * INV-TEST-003; w277-s3a precision): {@code us <= 0 -> 0}, else exact
 * {@code us * 1000} nanoseconds saturating at {@link Long#MAX_VALUE}
 * ({@code multiplyExact}, never wrapping negative into an immediate fire),
 * armed via {@link TimerService#armNanos}. Pre-w277 converted to whole ms
 * (ceiling {@code (us-1)/1000+1}, itself overflow-free) and fired against
 * truncated ms clocks, which can wake up to 1ms early — ThreadDelay001
 * asserts the sleep lasts at least the requested microseconds, so REAL
 * deadlines are now compared in nanoseconds. {@code delay# 0}
 * parks-and-fires (deadline {@code == now}, yields at least once).
 * Saturation boundary (w281-s1d audit): {@code us == Long.MAX_VALUE/1000}
 * converts exactly ({@code ...775000} ns); one microsecond more saturates
 * to {@code Long.MAX_VALUE} ns and parks (never wraps to an immediate
 * fire), and {@link TimerService#armNanos} saturates the absolute
 * deadlines from there in both REAL and VIRTUAL modes.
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
    long nanos = us <= 0 ? 0 : saturateUsToNanos(us);
    // w276-s3c (INV-RTS-002): a throwTo that landed while this fiber was
    // RUNNING has already committed {@code raised} (or queued a deliverable
    // pending request) before the park. Parking anyway would strand the
    // fiber until the deadline despite the committed raise, because no
    // safe point polls async while it sleeps. Deliver here instead, under
    // the same RtsLock section as the arm, so a concurrent throwTo either
    // lands before this check (seen, RAISE) or after the park (its cancel
    // path wakes the timer wait) — never in between.
    synchronized (RtsLock.LOCK) {
      if (preparkRaise(f) == Abi.RAISE) {
        return Abi.RAISE;
      }
      timers.armNanos(f, nanos);
      return Abi.BLOCK;
    }
  }

  /** Exact us-to-ns conversion, saturating (only called with {@code us > 0}). */
  private static long saturateUsToNanos(long us) {
    try {
      return Math.multiplyExact(us, 1_000L);
    } catch (ArithmeticException overflow) {
      return Long.MAX_VALUE;
    }
  }

  /**
   * Pre-park async delivery for {@link #delayUs}: {@link Abi#RAISE} when a
   * committed raise or a mask-deliverable pending request was delivered,
   * else -1 (park normally). UNMASKED goes through the harness (deferred
   * preferential arm included); MASKED_INTERRUPTIBLE with a plain pending
   * request delivers here because the forthcoming timer wait is
   * interruptible, which {@code maskAllows} cannot yet see pre-park (no
   * wait exists). Masked-uninterruptible and LOST-deferred requests stay
   * pending for the wake-time poll, exactly as before.
   */
  private static int preparkRaise(Fiber f) {
    if (f.raised != null) {
      return Abi.RAISE;
    }
    if (f.deferredAsync == null && !f.hasPendingAsync()) {
      return -1;
    }
    AsyncHarness h = f.asyncHarness;
    if (h == null && f.scheduler != null && f.capId >= 0 && f.capId < f.scheduler.caps.size()) {
      h = f.scheduler.caps.get(f.capId).async;
    }
    if (h == null) {
      return -1;
    }
    if (AsyncHarness.deliverable(f)) {
      return h.tryDeliver(f, "delay-prepark");
    }
    if (f.mask == Abi.MASKED_INTERRUPTIBLE && f.deferredAsync == null && f.hasPendingAsync()) {
      AsyncReq req = f.pollAsync();
      if (req == null || req.state() == AsyncReq.State.REVOKED) {
        return -1;
      }
      return Dispatcher.applyCancelResult(f, req, f.clearBlockForAsync(), "delay-prepark");
    }
    return -1;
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
