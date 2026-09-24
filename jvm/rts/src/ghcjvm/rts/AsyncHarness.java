// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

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
  /** Mirror {@link Abi} masking constants (GHC Exception.cmm encoding). */
  public static final int UNMASKED = Abi.UNMASKED;
  public static final int MASKED_UNINTERRUPTIBLE = Abi.MASKED_UNINTERRUPTIBLE;
  public static final int MASKED_INTERRUPTIBLE = Abi.MASKED_INTERRUPTIBLE;

  private final AtomicLong nextSeq = new AtomicLong(1);
  private final List<String> events = new ArrayList<>();
  private final ArrayDeque<AsyncReq> all = new ArrayDeque<>();
  /** Request most recently raised by {@link #tryDeliver}; for sender ack (F7R-2). */
  private AsyncReq lastRaised;

  public List<String> events() {
    return List.copyOf(events);
  }

  public void record(String event) {
    events.add(event);
  }

  /** Last request installed into {@link Fiber#raised} by {@link #tryDeliver}, or null. */
  public AsyncReq lastRaised() {
    return lastRaised;
  }

  /** Enqueue an async request on {@code target}. */
  public AsyncReq throwTo(Fiber target, HsException ex, String source) {
    return throwTo(target, ex, source, null);
  }

  /**
   * Enqueue an async request on {@code target}, recording the throwing fiber
   * so {@link Scheduler#throwTo} can ack the delivered sender (F7R-2).
   */
  public AsyncReq throwTo(Fiber target, HsException ex, String source, Fiber sender) {
    AsyncReq req = prepare(ex, source, sender);
    enqueuePrepared(target, req);
    return req;
  }

  /**
   * Allocate a PENDING {@link AsyncReq} without enqueue (Slice B: foreign path
   * builds the request before park; revoke may win before owner apply).
   */
  public AsyncReq prepare(HsException ex, String source, Fiber sender) {
    return new AsyncReq(nextSeq.getAndIncrement(), ex, source, sender);
  }

  /**
   * Owner enqueue of a prepared request. REVOKED requests are treated as absent
   * (design §4) and are not placed on the target's pending list. Does not mutate
   * {@link #events} from a foreign caller — only the owner invokes this.
   */
  public void enqueuePrepared(Fiber target, AsyncReq req) {
    if (req == null) {
      throw new NullPointerException("enqueuePrepared");
    }
    if (req.state() == AsyncReq.State.REVOKED) {
      record("skip-revoked " + req);
      return;
    }
    target.enqueueAsync(req);
    synchronized (all) {
      all.addLast(req);
    }
    record("enqueue " + req);
  }

  /** True when a deferred or pending request exists and the mask permits delivery. */
  public static boolean deliverable(Fiber f) {
    if (f.deferredAsync == null && !f.hasPendingAsync()) {
      return false;
    }
    return maskAllows(f);
  }

  /** Mask predicate shared by pending and deferred (LOST) delivery (F7R-2). */
  public static boolean maskAllows(Fiber f) {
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
   *
   * <p>W1.6 DO-2: refuse new delivery while {@link Fiber#deliveringAsync} is
   * set (raise gate lives in {@link Dispatcher}; this is the harness twin).
   */
  public int tryDeliver(Fiber f, String site) {
    if (f.deliveringAsync) {
      return Abi.RAISE;
    }
    // Deferred LOST preferential (MR-3 / freeze throwto-ack A-first). Ordinary
    // pending is LIFO (DO-3) when no deferred marker.
    if (f.deferredAsync != null) {
      if (!maskAllows(f)) {
        return -1;
      }
      AsyncReq req = f.deferredAsync;
      f.deferredAsync = null;
      if (req.state() == AsyncReq.State.REVOKED) {
        return tryDeliver(f, site);
      }
      if (!req.claimRaised()) {
        return f.fault("double delivery of deferred " + req);
      }
      // Never overwrite a committed raise (design §1).
      if (f.raised != null && f.raised != req.exception) {
        return f.fault("overwrite committed raise with deferred " + req);
      }
      f.deliveringAsync = true;
      f.raised = req.exception;
      lastRaised = req;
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
    if (req.state() == AsyncReq.State.REVOKED) {
      return tryDeliver(f, site);
    }
    CancelResult result = f.clearBlockForAsync();
    int status = Dispatcher.applyCancelResult(f, req, result, site);
    if (status == Abi.RAISE) {
      lastRaised = req;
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
