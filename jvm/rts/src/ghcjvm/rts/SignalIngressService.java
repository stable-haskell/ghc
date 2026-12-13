// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Scheduler-scoped production owner for the installed native signal
 * ingress: the single caller that turns self-pipe bytes installed by
 * {@link PosixSignalOps} trampolines into deliveries through the
 * existing carrier-verified {@link SignalIngressDrain}.
 *
 * <p>Note [SignalIngressService is a drain caller, never a reader]
 * This class owns no fd, performs no {@code poll(2)}/{@code read(2)},
 * installs no Java signal handler, and starts no thread. Its only
 * native-ingress contact is {@link SignalIngressDrain#drain(int)},
 * which already contains the whole delivery bridge: signo range gate,
 * {@code RtsSwitchPoints} invalidation, and exactly-once dispatch of
 * the drained bytes to {@link SignalWaitOps#onDeliveredBytes}.
 * Re-feeding the returned payload to {@code SignalWaitOps} here would
 * double-settle (settled edges refuse the echo as stale), and reading
 * the pipe here would steal bytes from that bridge; both are refused
 * by construction — this class never touches the payload beyond
 * counting it, and the payload array stays owned by the drain.
 *
 * <p>Scoping (no global unscoped thread, no byte stealing): one
 * service instance is bound to one {@link Scheduler} at construction.
 * {@link #pollIngress()} drains only when all of the following hold,
 * and otherwise returns {@code 0} without claiming or reading:
 * (1) this service is not {@link #close() closed}; (2) the signal
 * native profile is selected ({@link NativeBootstrap#isSignalSelected()},
 * so pure-profile programs never pay a claim or a syscall and never
 * see a refusal from this seam); (3) the calling thread is the
 * scheduler's capability-0 carrier ({@code caps.get(0).carrier}), the
 * stable bound thread production drives from {@code Main} — foreign
 * carrier threads and unbound stepper threads skip, leaving the bytes
 * in the pipe for the cap-0 carrier's next safe point. The first
 * eligible call claims the thread via
 * {@link SignalIngressDrain#claimOwner()} (the drain's JVM-lifetime
 * one-way owner). A later call from any other thread skips while the
 * claimed owner lives, and refuses loudly once it has died: ownership
 * cannot transfer, so silently skipping a dead owner would strand
 * deliveries forever. Exactly one live service per JVM is therefore
 * the supported production shape (one production scheduler); a second
 * service on a different carrier fails closed at claim time.
 *
 * <p>Cadence: {@link #pollIngress()} is called from
 * {@code Scheduler.pollIngress} (before timers/NIO, so switch-point
 * invalidation lands before dispatch) and from the {@code Main}
 * foreign-wait idle beat on the bound carrier (so a lone
 * {@code sigsuspend} waiter wakes in the same beat that applies its
 * inbox). Each call performs at most {@link #MAX_POLLS_PER_CALL}
 * bounded drains, stopping at the first {@code EMPTY}; every drain is
 * itself one zero-timeout poll plus one bounded read and never
 * blocks, spins, or touches {@link DeviceErrno}. A drain
 * {@code ERROR} outcome (poll/read errno or the EOF marker) refuses
 * loudly with the native errno named; bytes already delivered in
 * earlier iterations of the same call stay delivered.
 *
 * <p>Lifecycle: {@link #close()} is scheduler-scoped and idempotent:
 * after it, {@link #pollIngress()} is a permanent no-op. It does not
 * unclaim the drain owner (one-way by design), does not call
 * {@link PosixSignalOps#close()} (the terminal pipe detach stays
 * process-exit/integrator owned), and does not settle waiters
 * ({@link SignalWaitOps#detach(Scheduler)} at scheduler shutdown
 * owns that).
 *
 * <p>Honest limits (unchanged by this class): delivery reaches only
 * the existing {@link SignalWaitOps} sigsuspend dispatch. There is
 * still no Haskell {@code runHandlers} bridge (no signo-to-handler
 * closure table exists in the RTS), so a delivered signo with no
 * accepting waiter is consumed by the drain and dropped by the lane,
 * exactly as {@code SignalIngressDrain} documents; masked-signo
 * pending retention across a park is likewise unchanged. Closing
 * either gap needs integrator-owned table/bridge work, not a new
 * reader here.
 *
 * <p>Ordering (INV-RTS-004): one private lock serializes claim, close,
 * and drain attempts of this instance. It is always the outermost
 * lock on this path: callers hold no lock at the poll seams, and the
 * drain's own locks are taken and released inside the call. No
 * {@code VarHandle} state is added; {@code ownerCarrier} and
 * {@code closed} are guarded by the lock.
 *
 * <p>Visibility confinement mirrors {@link NativeBootstrap}: this
 * class and its members are package-private, so guest code (loaded
 * under a different runtime package) cannot reach the drain owner.
 * It is not a guest-callable row and needs no lowering-table entry.
 */
final class SignalIngressService {

  /** Max bounded drains per {@link #pollIngress()} call (each stops at EMPTY). */
  static final int MAX_POLLS_PER_CALL = 64;

  /** Bytes requested per drain (the drain clamps to its own cap). */
  private static final int DRAIN_BYTES = SignalIngressDrain.MAX_DRAIN_BYTES;

  private final Scheduler scheduler;
  private final Object lock = new Object();

  /** Claimed drain-owner carrier; null until the first eligible poll. Guarded by lock. */
  private Thread ownerCarrier;

  /** Terminal scheduler-scoped close. Guarded by lock. */
  private boolean closed;

  /**
   * Bind this service to {@code scheduler}. Construction touches no
   * native state and claims nothing; the claim happens lazily on the
   * first eligible {@link #pollIngress()}.
   */
  SignalIngressService(Scheduler scheduler) {
    if (scheduler == null) {
      throw new NullPointerException("SignalIngressService scheduler");
    }
    this.scheduler = scheduler;
  }

  /**
   * Drain currently-ready installed ingress on the cap-0 carrier, if
   * this call is eligible (see class doc); otherwise a no-op.
   *
   * @return signo bytes delivered by this call (0 when skipped or EMPTY)
   */
  int pollIngress() {
    synchronized (lock) {
      if (closed) {
        return 0;
      }
      // Do not claim the process pipe for a scheduler with no consumer.
      if (!NativeBootstrap.isSignalSelected() || !SignalWaitOps.hasPendingFor(scheduler)) {
        return 0;
      }
      Thread self = Thread.currentThread();
      if (ownerCarrier != null && ownerCarrier != self) {
        if (ownerCarrier.isAlive()) {
          return 0;
        }
        throw refuseDeadOwner(ownerCarrier);
      }
      if (ownerCarrier == null) {
        if (scheduler.caps.isEmpty() || scheduler.caps.get(0).carrier != self) {
          return 0;
        }
        SignalIngressDrain.claimOwner();
        ownerCarrier = self;
      }
      return drainBounded();
    }
  }

  /** Idempotent scheduler-scoped close: later polls are permanent no-ops. */
  void close() {
    synchronized (lock) {
      closed = true;
    }
  }

  /** Cold dead-owner refusal (kept out of the poll fast path). */
  private static IllegalStateException refuseDeadOwner(Thread owner) {
    return new IllegalStateException(
        "REFUSED: SignalIngressService drain owner " + owner.getName()
            + " has died and SignalIngressDrain ownership is JVM-lifetime"
            + " one-way; refusing to drain from a successor carrier");
  }

  /** Cold drain-ERROR refusal (kept out of the poll fast path). */
  private static IllegalStateException refuseDrainError(SignalIngressDrain.Outcome outcome) {
    return new IllegalStateException(
        "REFUSED: SignalIngressService drain failed errno=" + outcome.errno
            + " eof=" + outcome.eof + " (no delivery fabricated)");
  }

  /**
   * At most {@link #MAX_POLLS_PER_CALL} drains, stopping at the first
   * EMPTY. The payload is counted, never inspected or re-dispatched:
   * {@code SignalIngressDrain} already delivered it at the read site.
   */
  private int drainBounded() {
    int delivered = 0;
    for (int i = 0; i < MAX_POLLS_PER_CALL; i++) {
      SignalIngressDrain.Outcome outcome = SignalIngressDrain.drain(DRAIN_BYTES);
      if (outcome.kind == SignalIngressDrain.EMPTY) {
        return delivered;
      }
      if (outcome.kind != SignalIngressDrain.DELIVERED) {
        throw refuseDrainError(outcome);
      }
      delivered += outcome.payload.length;
    }
    return delivered;
  }
}
