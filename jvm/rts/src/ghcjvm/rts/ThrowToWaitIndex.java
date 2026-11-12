// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * O(1) active-{@code throwTo}-wait index (Perf Wave 8, WT 8-1).
 *
 * <p>Maps each <em>live wait target</em> {@link Fiber} to the set of sender
 * fibers currently parked on it — either via a {@link ThrowToBlocker}
 * ({@code sender.blockedOn} is the blocker whose {@link ThrowToBlocker#target}
 * is the key) or via the legacy direct pin ({@code sender.blockedOn} is the
 * target {@link Fiber} itself). {@link Scheduler#ackThrowers} drains the
 * entry for the dying target instead of scanning the entire
 * {@link Scheduler} registry, turning target death from O(registry) into
 * O(waiters).
 *
 * <p><b>Locking:</b> every method requires {@link RtsLock#LOCK} held by the
 * caller. Link and unlink sites run in the same critical section that
 * publishes or clears the corresponding {@code blockedOn} edge, so the index
 * and the park state change atomically; the death drain ({@code removeAll}
 * under the same lock) is therefore race-free against a concurrent park.
 * The {@link #waiterCount} field is additionally volatile so tests and
 * census legs can read emptiness without taking the lock.
 *
 * <p><b>Reachability (INV-HEAP-002):</b> this index is <em>administrative
 * reachability matching {@code blockedOn}</em> — every entry mirrors a live
 * park edge and is removed exactly when that edge ends (sender woken or
 * released, revoke winning while the sender is blocked in {@code throwTo},
 * target death drain, shutdown-message or scheduler-shutdown detach, and
 * the owning scheduler's direct-clear legs). Entries for settled waits are
 * never retained, so the index neither extends Haskell lifetime nor leaks
 * references to dead fibers. It is explicitly <em>not</em> a semantic root:
 * the {@link Scheduler} registry keeps its membership semantics untouched
 * (DONE fibers stay registered).
 *
 * <p><b>Link/unlink contract:</b> any site that parks a sender on a target
 * must link, and any site that ends that wait must unlink. The production
 * link site is {@link ThrowToBlocker#arrangePark}; the production unlink
 * sites are {@link ThrowToBlocker#cancel} (revoke wins while blocked),
 * {@link Scheduler} wake/release/clear legs, and the death drain itself.
 * A direct {@code blockedOn == target} pin with no index link is invisible
 * to the death drain — direct pins must link through {@link #link}.
 */
final class ThrowToWaitIndex {
  /** Per-target live sender sets; identity-keyed on both levels. */
  private final IdentityHashMap<Fiber, IdentityHashMap<Fiber, Boolean>> waiters =
      new IdentityHashMap<>();

  /** Total live (target, sender) edges. Guarded by {@link RtsLock#LOCK}. */
  private volatile int waiterCount;

  /** Park {@code sender} on {@code target}. Caller holds {@link RtsLock#LOCK}. */
  void link(Fiber target, Fiber sender) {
    if (target == null || sender == null) {
      throw new NullPointerException("ThrowToWaitIndex.link");
    }
    IdentityHashMap<Fiber, Boolean> senders = waiters.get(target);
    if (senders == null) {
      senders = new IdentityHashMap<>();
      waiters.put(target, senders);
    }
    if (senders.put(sender, Boolean.TRUE) == null) {
      waiterCount++;
    }
  }

  /** End the ({@code target}, {@code sender}) wait, if present. Idempotent. */
  void unlink(Fiber target, Fiber sender) {
    if (target == null || sender == null) {
      return;
    }
    IdentityHashMap<Fiber, Boolean> senders = waiters.get(target);
    if (senders == null) {
      return;
    }
    if (senders.remove(sender) != null) {
      waiterCount--;
      if (senders.isEmpty()) {
        waiters.remove(target);
      }
    }
  }

  /** True when at least one sender is parked on {@code target}. */
  boolean hasWaiters(Fiber target) {
    if (target == null) {
      return false;
    }
    IdentityHashMap<Fiber, Boolean> senders = waiters.get(target);
    return senders != null && !senders.isEmpty();
  }

  /**
   * Remove and return every sender parked on {@code target}, or null when
   * none (so the death fast path allocates nothing). The caller filters
   * settled (DONE/self) entries without waking them, mirroring the legacy
   * registry scan's skips.
   */
  List<Fiber> removeAll(Fiber target) {
    if (target == null) {
      return null;
    }
    IdentityHashMap<Fiber, Boolean> senders = waiters.remove(target);
    if (senders == null || senders.isEmpty()) {
      return null;
    }
    waiterCount -= senders.size();
    return new ArrayList<>(senders.keySet());
  }

  /** Total live (target, sender) edges. */
  int size() {
    return waiterCount;
  }

  /** True when no (target, sender) edge is live. */
  boolean isEmpty() {
    return waiterCount == 0;
  }

  /** Drop every edge (scheduler shutdown settles all waits at once). */
  void clear() {
    waiters.clear();
    waiterCount = 0;
  }
}
