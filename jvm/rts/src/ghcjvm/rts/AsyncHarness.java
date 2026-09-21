// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * Deterministic pre-scheduler async harness (Goal 0008).
 *
 * <p>Records enqueue / deliver / mask / death events. Does not use Java
 * interruption. Full concurrent sender scheduling is Goal 0009.
 *
 * <p>W0.7: delivery respects {@link CancelResult} three-way (F7-4): REMOVED
 * raises now; LOST defers to the next safe point; NOT_INTERRUPTIBLE leaves the
 * request pending.
 */
public final class AsyncHarness {
  public static final int UNMASKED = 0;
  public static final int MASKED_INTERRUPTIBLE = 1;
  public static final int MASKED_UNINTERRUPTIBLE = 2;

  private long nextSeq = 1;
  private final List<String> events = new ArrayList<>();
  private final ArrayDeque<AsyncReq> all = new ArrayDeque<>();

  public List<String> events() {
    return List.copyOf(events);
  }

  public void record(String event) {
    events.add(event);
  }

  /** Enqueue an async request on {@code target}. */
  public AsyncReq throwTo(Fiber target, HsException ex, String source) {
    AsyncReq req = new AsyncReq(nextSeq++, ex, source);
    target.enqueueAsync(req);
    all.addLast(req);
    record("enqueue " + req);
    return req;
  }

  /** True when the fiber's mask permits delivery now. */
  public static boolean deliverable(Fiber f) {
    if (f.deferredAsync != null) {
      return true;
    }
    if (!f.hasPendingAsync()) {
      return false;
    }
    int m = f.mask;
    if (m == UNMASKED) {
      return true;
    }
    if (m == MASKED_INTERRUPTIBLE) {
      return f.blockedOn != null;
    }
    return false;
  }

  /**
   * Attempt delivery at a semantic safe point. Returns {@link Abi#RAISE} when
   * a request was installed into {@link Fiber#raised}, else -1.
   */
  public int tryDeliver(Fiber f, String site) {
    if (f.deferredAsync != null) {
      AsyncReq req = f.deferredAsync;
      f.deferredAsync = null;
      if (!req.markDelivered()) {
        return f.fault("double delivery of deferred " + req);
      }
      f.deliveringAsync = true;
      f.raised = req.exception;
      record("deliver-deferred " + req + " at " + site + " mask=" + f.mask);
      return Abi.RAISE;
    }
    if (!deliverable(f)) {
      return -1;
    }
    AsyncReq req = f.pollAsync();
    if (req == null) {
      return -1;
    }
    CancelResult result = f.clearBlockForAsync();
    int status = Dispatcher.applyCancelResult(f, req, result, site);
    if (status == Abi.RAISE) {
      record("deliver " + req + " at " + site + " mask=" + f.mask + " cancel=" + result);
    } else if (result == CancelResult.LOST) {
      record("defer-lost " + req + " at " + site);
    } else if (result == CancelResult.NOT_INTERRUPTIBLE) {
      record("keep-pending " + req + " at " + site);
    }
    return status;
  }

  public void noteDeath(Fiber f) {
    record("death pending=" + f.pendingAsyncCount());
  }
}
