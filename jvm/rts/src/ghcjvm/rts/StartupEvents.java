// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;

/**
 * Production event-manager attach for the single-capability {@code --io}
 * bootstrap (Goal 0024, post-R4 milestone).
 *
 * <p>Creates the real {@link TimerService} ({@link TimerService.Mode#REAL},
 * driven by {@link Scheduler#pollIngress} — no private driver thread) and the
 * sandboxed {@link NioWait} device on the scheduler's shared {@link
 * Scheduler#trace}, and attaches both through the existing {@link
 * Scheduler#attachTimers} / {@link Scheduler#attachNio} ingress contracts.
 * Wake/close semantics are exactly the attached services' own: {@link
 * Waker#postToOwner} ingress, owner-only apply, Decision-2 foreign close
 * ({@code RESOURCE_CLOSED} via {@link MessageBlockedIndefinitely}).
 *
 * <p>Teardown is owned by {@link Scheduler#shutdown} (timers shutdown, then
 * best-effort {@code nio.close}, then final drain and settle). The returned
 * handle is a read-only accessor for later primop wiring; it has no close
 * method so a second close path cannot be introduced.
 */
public final class StartupEvents {
  private StartupEvents() {}

  /** Read-only view of the event services attached to a scheduler. */
  public static final class Handle {
    private final TimerService timers;
    private final NioWait nio;

    private Handle(TimerService timers, NioWait nio) {
      this.timers = timers;
      this.nio = nio;
    }

    /** The attached real-mode timer service. */
    public TimerService timers() {
      return timers;
    }

    /** The attached NIO wait device. */
    public NioWait nio() {
      return nio;
    }
  }

  /**
   * Attach real event services to {@code scheduler}.
   *
   * @param scheduler production scheduler, non-null
   * @return handle exposing the attached services
   * @throws NullPointerException if {@code scheduler} is null
   * @throws IOException if the NIO selector/pipe cannot be opened; the timer
   *     service is still attached (it cannot fail), so the caller must treat
   *     the scheduler as timer-only or fault the startup (R4 D4: internal
   *     startup faults map to {@link Abi#EXIT_FAULT})
   */
  public static Handle attach(Scheduler scheduler) throws IOException {
    if (scheduler == null) {
      throw new NullPointerException("scheduler");
    }
    TimerService timers = attachTimers(scheduler);
    NioWait nio = attachNio(scheduler);
    return new Handle(timers, nio);
  }

  /**
   * SLICE F phased attach, timers half: attach the real-mode {@link
   * TimerService} only (pure allocation, no OS channels). Cannot fail with
   * {@code IOException}; startup calls this first so the scan/link window
   * never pays for event resources. The scheduler runs no fiber between
   * this call and {@link #attachNio}, so no blocking point can observe
   * the timer-only interim.
   *
   * @param scheduler production scheduler, non-null
   * @return the attached timer service
   * @throws NullPointerException if {@code scheduler} is null
   */
  public static TimerService attachTimers(Scheduler scheduler) {
    if (scheduler == null) {
      throw new NullPointerException("scheduler");
    }
    TimerService timers =
        new TimerService(
            TimerService.Mode.REAL,
            scheduler.recordsTrace() ? scheduler.trace : StmTxn.NO_TRACE);
    scheduler.attachTimers(timers);
    return timers;
  }

  /**
   * SLICE F phased attach, NIO half: create and attach the sandboxed
   * {@code NioWait} device (the {@code Selector}/{@code Pipe} pair) at the
   * last responsible moment before the run. Same failure contract as {@link
   * #attach}: a failed {@code NioWait} constructor publishes nothing (its
   * own constructor repair), timers stay attached, and the caller must
   * treat the scheduler as timer-only or fault the startup.
   *
   * @param scheduler production scheduler, non-null
   * @return the attached NIO wait device
   * @throws NullPointerException if {@code scheduler} is null
   * @throws IOException if the NIO selector/pipe cannot be opened
   */
  public static NioWait attachNio(Scheduler scheduler) throws IOException {
    if (scheduler == null) {
      throw new NullPointerException("scheduler");
    }
    NioWait nio = new NioWait(scheduler.trace);
    scheduler.attachNio(nio);
    return nio;
  }
}
