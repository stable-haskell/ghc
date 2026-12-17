// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.Set;

/**
 * Pending Haskell-finalizer fiber registry for one {@link Scheduler}
 * (w275-s3b deterministic {@code performGC} draining).
 *
 * <p>Every finalizer fiber spawned for a claimed weak {@link WeakTrace.Death}
 * is registered here in spawn order until it terminates. The owning
 * capability owner drains the registry synchronously at GC safe points
 * (YIELD/BLOCK boundary service and {@link Scheduler#shutdown}), so a
 * {@code performGC} whose pass claimed deaths returns to its caller only
 * after those Haskell actions ran to completion — or BLOCKED on real work
 * (an MVar take, an IO wait), in which case the fiber stays registered and
 * queued for the ordinary scheduler loop; a blocked finalizer is never
 * spun on and never promised completion (INV-HEAP-003 honesty: no
 * weak-reference guarantee beyond explicit RTS root tracking).
 *
 * <p>Administrative only (INV-HEAP-002): this registry is never a semantic
 * root. Membership keeps a spawned finalizer fiber object reachable from
 * Java, but Haskell reachability is decided by the pass snapshot alone;
 * a registered finalizer whose action became Haskell-unreachable still
 * runs exactly once (it was claimed dead by the pass).
 *
 * <p>Lock discipline: methods synchronize on this instance (a leaf lock).
 * Callers may hold {@link RtsLock#LOCK} when registering (spawn path);
 * the drain poll never holds this monitor while stepping a fiber. Lock
 * order is always {@code RtsLock.LOCK -> WeakFamily} monitor, never the
 * reverse.
 */
public final class WeakFamily {
  /** Hard bound on synchronous drain steps per drain invocation. */
  static final int MAX_DRAIN_STEPS = 4096;

  /** Registered finalizer fibers in spawn order (identity semantics). */
  private final ArrayList<Fiber> pending = new ArrayList<>();
  private final Set<Fiber> pendingIds =
      Collections.newSetFromMap(new IdentityHashMap<Fiber, Boolean>());
  /** True while the owning carrier is inside a synchronous drain. */
  private boolean draining;
  /**
   * Fibers that parked (off-queue, not DONE) during the live drain.
   * Their BLOCK is their park: the drain must not re-step them until an
   * ordinary wake makes them runnable again. Cleared per drain.
   */
  private final Set<Fiber> parkedThisDrain =
      Collections.newSetFromMap(new IdentityHashMap<Fiber, Boolean>());

  /** Register one freshly spawned finalizer fiber. Idempotent per fiber. */
  synchronized void register(Fiber fin) {
    if (fin != null && pendingIds.add(fin)) {
      pending.add(fin);
    }
  }

  /** Drop one fiber (terminated, or forgotten at shutdown). */
  synchronized void forget(Fiber fin) {
    if (fin != null && pendingIds.remove(fin)) {
      pending.remove(fin);
    }
  }

  /**
   * Drop every registration (shutdown sweep) and reset the drain state:
   * after a clear, {@link #beginDrain} must succeed again for fibers
   * registered afterwards (W308: a clear issued mid-drain otherwise left
   * {@code draining} set forever, so the live drain's {@code endDrain}
   * was the only recovery and a clear-then-reuse family could never
   * drain again).
   */
  synchronized void clear() {
    pending.clear();
    pendingIds.clear();
    parkedThisDrain.clear();
    draining = false;
  }

  /** Mark one fiber parked for the rest of the live drain (see field). */
  synchronized void skipThisDrain(Fiber fin) {
    parkedThisDrain.add(fin);
  }

  /** Number of registered finalizer fibers (test observable). */
  synchronized int pendingCount() {
    return pending.size();
  }

  /**
   * First registered fiber that can step now: not DONE (DONE fibers are
   * forgotten lazily here) and not BLOCKED (a blocked finalizer waits for
   * its ordinary wake; skipping it never loses it). Null when none can.
   */
  synchronized Fiber pollRunnable() {
    for (int i = 0; i < pending.size(); i++) {
      Fiber fin = pending.get(i);
      if (fin.state == FiberState.DONE) {
        pendingIds.remove(fin);
        pending.remove(i);
        i--;
        continue;
      }
      if (fin.state != FiberState.BLOCKED && !parkedThisDrain.contains(fin)) {
        return fin;
      }
    }
    return null;
  }

  /** Enter the synchronous drain; false when one is already running. */
  synchronized boolean beginDrain() {
    if (draining) {
      return false;
    }
    draining = true;
    parkedThisDrain.clear();
    return true;
  }

  /** Leave the synchronous drain (every path, via the caller's finally). */
  synchronized void endDrain() {
    draining = false;
  }
}
