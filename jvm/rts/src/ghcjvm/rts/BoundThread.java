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
 *
 * <p>Ownership (isCurrentThreadBound#): the fiber {@code osBound} flag (read
 * by {@link ThreadLabelOps#isCurrentThreadBound}) is the static binding
 * attribute; this class owns the dynamic carrier proof. {@link
 * #isCurrentThreadBound} holds exactly while this scope is entered on the
 * calling carrier thread; the carrier record is dropped at scope exit, so a
 * flagged fiber evaluated off its carrier — and any foreign thread — answers
 * false.
 *
 * <p>Carrier-side association (forkOS, INV-FFI-002/INV-RTS-001): {@link
 * #enter} binds this scope to one live fiber on the calling platform thread
 * (virtual carriers refuse; a second enter refuses without mutation) and
 * sets {@code osBound}; {@link #exit} is carrier-only and clears the fiber
 * binding plus the carrier record (the tid diagnostic and the entered latch
 * remain for post-hoc checks). Scope cleanup is identity-checked: a
 * timed-out or exited scope can never clear a successor scope's carrier
 * record, and {@link #runBound} refuses while a scope is active instead of
 * orphaning it.
 */
public final class BoundThread {
  private final List<String> trace;
  private final AtomicLong carrierJvmTid = new AtomicLong(-1);
  private final AtomicReference<Thread> carrier = new AtomicReference<>();
  private volatile boolean entered;
  private volatile Fiber boundFiber;
  private final Object scopeLock = new Object();

  public BoundThread(List<String> trace) {
    if (trace == null) {
      throw rejectNullTrace();
    }
    this.trace = trace;
  }

  /** Cold null-trace refusal (the carrier records into this list). */
  private static NullPointerException rejectNullTrace() {
    return new NullPointerException("BoundThread trace");
  }

  /** Cold null-action refusal, before any carrier is spawned. */
  private static <T> T rejectNullAction() {
    throw new NullPointerException("BoundThread action");
  }

  /**
   * Run {@code action} on a dedicated non-daemon platform thread. Returns the
   * action result. The JVM carrier thread id observed inside the action is
   * stored and must match {@link #carrierJvmThreadId()} for the bound scope.
   */
  public <T> T runBound(Callable<T> action) throws Exception {
    if (action == null) {
      return rejectNullAction();
    }
    // W13-0: a dedicated foreign OS thread entering the runtime is always
    // off-carrier, so it ends single-capability speculation (idempotent).
    RtsSwitchPoints.invalidateSingleCapability();
    // Wave 19 Track 4: a bound-thread callback is a foreign fiber-creation
    // path; end unbounded speculation before the callback runs.
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    if (carrier.get() != null) {
      throw boundScopeActive();
    }
    CountDownLatch started = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(1);
    AtomicReference<T> result = new AtomicReference<>();
    AtomicReference<Throwable> error = new AtomicReference<>();
    Thread t =
        new Thread(
            () -> {
              Thread self = Thread.currentThread();
              carrier.set(self);
              carrierJvmTid.set(carrierIdOfCurrent());
              entered = true;
              WaitEdge park =
                  new WaitEdge(
                      WaitEdge.Kind.BOUND_PARK,
                      WaitEdge.EdgeClass.ADMIN_ONLY,
                      this,
                      null,
                      carrierJvmTid.get());
              try {
                trace.add("bound-enter");
                trace.add(boundTid(carrierJvmTid.get()));
                started.countDown();
                result.set(action.call());
              } catch (Throwable e) {
                error.set(e);
              } finally {
                // Latch release and scope cleanup run on EVERY carrier exit,
                // including a carrier-side failure before the action (e.g.
                // a refusing trace list): the waiter then observes the
                // recorded failure promptly instead of a start timeout, and
                // no scope record is left orphaned.
                started.countDown();
                try {
                  trace.add("bound-exit");
                } catch (Throwable traceFailure) {
                  // The carrier failure is already recorded in `error`; a
                  // refusing trace must not block cleanup or latch release.
                }
                park.tryCancel();
                // Ownership ends at scope exit: drop the carrier record so the
                // ownership queries stop answering true for the dead scope.
                // The tid diagnostic and the entered latch stay for post-hoc
                // identity checks. Identity-checked under scopeLock: never
                // clear a successor scope's record (INV-FFI-002).
                clearScopeIfCurrent(self);
                done.countDown();
              }
            },
            "ghcjvm-bound");
    t.setDaemon(false);
    t.start();
    if (!started.await(5, TimeUnit.SECONDS)) {
      clearScopeIfCurrent(t);
      return boundStartTimeout();
    }
    if (!done.await(30, TimeUnit.SECONDS)) {
      clearScopeIfCurrent(t);
      // Do not use Java thread interruption (Goal 0008). A live carrier's
      // daemon status is fixed at start (Thread.setDaemon throws
      // IllegalThreadStateException on alive threads), so a hung carrier
      // cannot be detached: report the documented ownership-timeout refusal
      // and leave it running.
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
   * The hung carrier keeps running (undetachable: daemon status is fixed at
   * start); the caller observes exactly this refusal, never a JVM thread-state
   * exception.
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

  /**
   * Ownership ground truth for {@code isCurrentThreadBound#}: true exactly
   * while this scope is entered on the calling thread. Hot entry: one
   * volatile read plus identity compares, zero allocation (See Note [B3 BCO
   * Bound Hot-Path Budget] in {@link Bco}).
   */
  public boolean isCurrentThreadBound() {
    return entered && Thread.currentThread() == carrier.get();
  }

  /**
   * True exactly while {@code thread} is this scope's recorded carrier
   * (ownership ends at scope exit; the tid diagnostic does not). A null
   * thread refuses loudly: callers always name a thread.
   */
  public boolean isBoundCarrier(Thread thread) {
    if (thread == null) {
      throw rejectNullCarrier();
    }
    return thread == carrier.get();
  }

  /** Cold null-carrier refusal, outlined off the hot ownership entries. */
  private static NullPointerException rejectNullCarrier() {
    return new NullPointerException("BoundThread carrier");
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

  /**
   * Enter this bound scope on the calling thread, associated with {@code
   * fiber} (the forkOS carrier-side entry, INV-RTS-001): the calling thread
   * must be a platform thread (virtual carriers refuse -- a virtual thread
   * is not an OS-bound carrier), {@code fiber} must be live, and no scope
   * may already be entered. On success this thread is the recorded carrier
   * and {@code fiber.osBound} is set. Every refusal is without mutation.
   */
  public void enter(Fiber fiber) {
    if (fiber == null) {
      throw refuseNullFiber();
    }
    if (fiber.state == FiberState.DONE) {
      throw refuseDoneFiber();
    }
    Thread self = Thread.currentThread();
    if (self.isVirtual()) {
      throw refuseVirtualCarrier();
    }
    if (!carrier.compareAndSet(null, self)) {
      throw boundScopeActive();
    }
    carrierJvmTid.set(self.threadId());
    entered = true;
    boundFiber = fiber;
    fiber.osBound = true;
  }

  /**
   * Exit this scope (carrier-only): clears the associated fiber's {@code
   * osBound} binding and the carrier record. A foreign caller refuses
   * without mutation, so scope state is never dropped by another thread.
   */
  public void exit() {
    Thread self = Thread.currentThread();
    if (carrier.get() != self) {
      throw refuseForeignExit();
    }
    clearScopeIfCurrent(self);
  }

  /** The fiber this scope is entered for, or null outside {@link #enter}. */
  public Fiber boundFiber() {
    return boundFiber;
  }

  /**
   * Identity-checked scope cleanup under {@code scopeLock}: clears the
   * carrier record only while it still names {@code self}, together with
   * the fiber association. Entry CASes null-&gt;carrier and every clear
   * takes {@code scopeLock}, so a stale scope can never clobber a
   * successor's record.
   */
  private void clearScopeIfCurrent(Thread self) {
    synchronized (scopeLock) {
      if (carrier.get() == self) {
        Fiber f = boundFiber;
        if (f != null) {
          f.osBound = false;
          boundFiber = null;
        }
        carrier.set(null);
      }
    }
  }

  /** Cold refusal builders (hot entries above stay concat-free). */
  private static IllegalStateException boundScopeActive() {
    return new IllegalStateException("BoundThread: bound scope already active");
  }

  private static IllegalStateException refuseForeignExit() {
    return new IllegalStateException("BoundThread.exit: not the bound carrier");
  }

  private static IllegalStateException refuseVirtualCarrier() {
    return new IllegalStateException("BoundThread.enter: carrier must be a platform thread");
  }

  private static IllegalStateException refuseDoneFiber() {
    return new IllegalStateException("BoundThread.enter: fiber is DONE");
  }

  private static NullPointerException refuseNullFiber() {
    return new NullPointerException("BoundThread.enter fiber");
  }
}
