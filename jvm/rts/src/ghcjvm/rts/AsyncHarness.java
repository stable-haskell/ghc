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
    if (!deliverable(f)) {
      return -1;
    }
    AsyncReq req = f.pollAsync();
    if (req == null) {
      return -1;
    }
    if (!req.markDelivered()) {
      return f.fault("double delivery of " + req);
    }
    f.clearBlockForAsync();
    f.deliveringAsync = true;
    f.raised = req.exception;
    record("deliver " + req + " at " + site + " mask=" + f.mask);
    return Abi.RAISE;
  }

  public void noteDeath(Fiber f) {
    record("death pending=" + f.pendingAsyncCount());
  }
}
