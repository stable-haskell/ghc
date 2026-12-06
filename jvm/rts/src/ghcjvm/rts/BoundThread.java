// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Bound Haskell thread on a dedicated platform carrier (Goal 0010 / ADR 0004).
 * Loom is not used.
 *
 * <p>Identity helper exposes the <em>JVM carrier thread id</em>
 * ({@link Thread#threadId()}), not an OS {@code gettid}. Freeze/AC7 wording
 * for "native OS-thread identity" is revised to this honest scope until an
 * FFM {@code gettid} route is accepted (adversarial H6).
 *
 * <p>B3 inline-budget shape (See Note [B3 Bound-ThrowTo Inline Budget] in
 * {@link ThrowToWaitIndex}; See Note [B3 BCO Bound Hot-Path Budget] in
 * {@link Bco}).
 */
public final class BoundThread {
  private final List<String> trace;
  private final AtomicLong carrierJvmTid = new AtomicLong(-1);
  private final AtomicReference<Thread> carrier = new AtomicReference<>();
  private volatile boolean entered;

  public BoundThread(List<String> trace) {
    this.trace = trace;
  }

  /**
   * Run {@code action} on a dedicated non-daemon platform thread. Returns the
   * action result. The JVM carrier thread id observed inside the action is
   * stored and must match {@link #carrierJvmThreadId()} for the bound scope.
   */
  public <T> T runBound(Callable<T> action) throws Exception {
    // W13-0: a dedicated foreign OS thread entering the runtime is always
    // off-carrier, so it ends single-capability speculation (idempotent).
    RtsSwitchPoints.invalidateSingleCapability();
    // Wave 19 Track 4: a bound-thread callback is a foreign fiber-creation
    // path; end unbounded speculation before the callback runs.
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    CountDownLatch started = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(1);
    AtomicReference<T> result = new AtomicReference<>();
    AtomicReference<Throwable> error = new AtomicReference<>();
    Thread t =
        new Thread(
            () -> {
              carrier.set(Thread.currentThread());
              carrierJvmTid.set(carrierIdOfCurrent());
              entered = true;
              WaitEdge park =
                  new WaitEdge(
                      WaitEdge.Kind.BOUND_PARK,
                      WaitEdge.EdgeClass.ADMIN_ONLY,
                      this,
                      null,
                      carrierJvmTid.get());
              trace.add("bound-enter");
              trace.add(boundTid(carrierJvmTid.get()));
              started.countDown();
              try {
                result.set(action.call());
              } catch (Throwable e) {
                error.set(e);
              } finally {
                park.tryCancel();
                trace.add("bound-exit");
                done.countDown();
              }
            },
            "ghcjvm-bound");
    t.setDaemon(false);
    t.start();
    if (!started.await(5, TimeUnit.SECONDS)) {
      return boundStartTimeout();
    }
    if (!done.await(30, TimeUnit.SECONDS)) {
      // Do not use Java thread interruption (Goal 0008). Detach as daemon so
      // tests can end without treating host interruption as Haskell delivery.
      t.setDaemon(true);
      return boundJoinTimeout();
    }
    t.join(5_000);
    if (t.isAlive()) {
      return carrierStillAlive();
    }
    Throwable failure = error.get();
    if (failure != null) {
      return rethrowCarrier(failure, result.get());
    }
    return result.get();
  }

  /**
   * Cold carrier-tid trace rendering, outlined off the hot entry (See Note
   * [B3 BCO Bound Hot-Path Budget] in {@link Bco}): the {@code "bound-tid "
   * + id} diagnostic lives out of line so the hot {@link #runBound} entry
   * pays zero invokedynamic string concatenation. Rendering verbatim; the
   * volatile/AtomicLong publication and latch ordering are unchanged
   * (INV-RTS-004), as are the bound-thread FFI semantics (INV-FFI-002).
   */
  private static String boundTid(long tid) {
    return "bound-tid ".concat(Long.toString(tid));
  }

  /**
   * Cold start-timeout refusal, outlined off the hot entry. Never returns.
   */
  private static <T> T boundStartTimeout() {
    throw new IllegalStateException("bound thread failed to start");
  }

  /**
   * Cold join-timeout refusal, outlined off the hot entry. Never returns.
   * The caller detaches the carrier as a daemon before this throw.
   */
  private static <T> T boundJoinTimeout() {
    throw new IllegalStateException("bound thread timed out");
  }

  /**
   * Cold liveness refusal, outlined so the hot {@link #runBound} entry stays
   * well under the HotSpot C2 inline budget. Never returns.
   */
  private static <T> T carrierStillAlive() {
    throw new IllegalStateException("bound carrier still alive");
  }

  /**
   * Cold carrier-failure rethrow, outlined off the hot entry: the carrier's
   * {@link Throwable} is rethrown by identity ({@link Exception} and {@link
   * Error} as-is, anything else wrapped), preserving the pre-existing
   * contract exactly. Never returns normally when a failure is present.
   */
  private static <T> T rethrowCarrier(Throwable failure, T ignored) throws Exception {
    if (failure instanceof Exception ex) {
      throw ex;
    }
    if (failure instanceof Error err) {
      throw err;
    }
    throw new RuntimeException(failure);
  }

  /** JVM carrier thread id for the bound scope (not an OS gettid). */
  public long carrierJvmThreadId() {
    return carrierJvmTid.get();
  }

  /** @deprecated Use {@link #carrierJvmThreadId()}; kept for StmCheck rename. */
  @Deprecated
  public long nativeThreadId() {
    return carrierJvmThreadId();
  }

  public boolean wasEntered() {
    return entered;
  }

  public static long carrierIdOfCurrent() {
    return Thread.currentThread().threadId();
  }

  /** @deprecated Use {@link #carrierIdOfCurrent()}. */
  @Deprecated
  public static long nativeIdOfCurrent() {
    return carrierIdOfCurrent();
  }
}
