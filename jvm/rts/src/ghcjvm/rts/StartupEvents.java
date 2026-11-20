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
    TimerService timers =
        new TimerService(
            TimerService.Mode.REAL,
            scheduler.recordsTrace() ? scheduler.trace : StmTxn.NO_TRACE);
    scheduler.attachTimers(timers);
    NioWait nio = new NioWait(scheduler.trace);
    scheduler.attachNio(nio);
    return new Handle(timers, nio);
  }
}
