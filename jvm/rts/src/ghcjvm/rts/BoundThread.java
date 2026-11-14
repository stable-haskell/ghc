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
              trace.add("bound-tid " + carrierJvmTid.get());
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
      throw new IllegalStateException("bound thread failed to start");
    }
    if (!done.await(30, TimeUnit.SECONDS)) {
      // Do not use Java thread interruption (Goal 0008). Detach as daemon so
      // tests can end without treating host interruption as Haskell delivery.
      t.setDaemon(true);
      throw new IllegalStateException("bound thread timed out");
    }
    t.join(5_000);
    if (t.isAlive()) {
      throw new IllegalStateException("bound carrier still alive");
    }
    if (error.get() != null) {
      Throwable e = error.get();
      if (e instanceof Exception ex) {
        throw ex;
      }
      if (e instanceof Error err) {
        throw err;
      }
      throw new RuntimeException(e);
    }
    return result.get();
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
