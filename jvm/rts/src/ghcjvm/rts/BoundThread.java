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
 * Loom is not used. The native OS thread id is exposed for identity tests.
 */
public final class BoundThread {
  private final List<String> trace;
  private final AtomicLong nativeTid = new AtomicLong(-1);
  private final AtomicReference<Thread> carrier = new AtomicReference<>();
  private volatile boolean entered;

  public BoundThread(List<String> trace) {
    this.trace = trace;
  }

  /**
   * Run {@code action} on a dedicated non-daemon platform thread. Returns the
   * action result. The native tid observed inside the action is stored and
   * must match {@link #nativeThreadId()} for the bound scope.
   */
  public <T> T runBound(Callable<T> action) throws Exception {
    CountDownLatch started = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(1);
    AtomicReference<T> result = new AtomicReference<>();
    AtomicReference<Exception> error = new AtomicReference<>();
    Thread t =
        new Thread(
            () -> {
              carrier.set(Thread.currentThread());
              nativeTid.set(nativeIdOfCurrent());
              entered = true;
              trace.add("bound-enter");
              trace.add("bound-tid " + nativeTid.get());
              started.countDown();
              try {
                result.set(action.call());
              } catch (Exception e) {
                error.set(e);
              } finally {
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
      throw error.get();
    }
    return result.get();
  }

  public long nativeThreadId() {
    return nativeTid.get();
  }

  public boolean wasEntered() {
    return entered;
  }

  /** Best-effort native tid: {@link Thread#threadId()} on JDK 19+. */
  public static long nativeIdOfCurrent() {
    return Thread.currentThread().threadId();
  }
}
