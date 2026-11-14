// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.Arrays;

/**
 * W20-3: bounded per-{@link Capability} pool of default-sized {@link Fiber}
 * overflow banks for short-lived {@code forkIO} fibers
 * ({@code exception-catch-unwind:async} / {@code cancel-O0}).
 *
 * <p>Each retained entry is one ({@code long[] ws}, {@code Object[] rs})
 * pair of exactly {@link Fiber#INITIAL_BANK_SLOTS} slots. Only default-sized
 * primary banks are pooled: grown banks (doubled by {@code reserve}) and
 * spill segments keep their existing GC path, and the per-fiber register
 * lanes ({@code w}/{@code r}: shared unmounted empties on scheduled fibers)
 * are never pooled. Pooling is purely opportunistic — a missed acquire
 * allocates fresh and a rejected release drops for GC, so missing a path
 * only loses the optimization, never correctness.
 *
 * <p>INV-HEAP-002: the ref bank is null-scrubbed before retention, so a
 * pooled pair carries zero stale Haskell references and never becomes a
 * semantic root under {@link WeakCheck}. All methods are synchronized on the
 * pool (a leaf lock: pool code never takes {@link RtsLock#LOCK} or any
 * scheduler lock), so acquire outside the global lock and release under it
 * are both safe.
 */
final class StackBankPool {
  /** Maximum retained pairs per capability (W20-3 tuning: 8). */
  static final int MAX_PAIRS = 8;

  /** One pooled bank pair. Arrays are caller-owned while checked out. */
  record BankPair(long[] ws, Object[] rs) {}

  private final ArrayDeque<BankPair> pairs = new ArrayDeque<>();
  private long hits;
  private long misses;

  /** Take a scrubbed pair, or null when the pool is empty. */
  synchronized BankPair acquire() {
    BankPair p = pairs.pollFirst();
    if (p != null) {
      hits++;
    } else {
      misses++;
    }
    return p;
  }

  /**
   * Offer banks back. Only default-sized pairs are retained; anything else
   * (grown banks, spill segments, wrong lanes) is declined for GC. The ref
   * bank is null-filled before retention so no stale reference leaks.
   */
  synchronized boolean release(long[] ws, Object[] rs) {
    if (ws == null
        || rs == null
        || ws.length != Fiber.INITIAL_BANK_SLOTS
        || rs.length != Fiber.INITIAL_BANK_SLOTS) {
      return false;
    }
    if (pairs.size() >= MAX_PAIRS) {
      return false;
    }
    Arrays.fill(rs, null);
    pairs.addLast(new BankPair(ws, rs));
    return true;
  }

  /** Retained pairs (test introspection). */
  synchronized int pooledPairs() {
    return pairs.size();
  }

  /** Successful acquires since construction (test introspection). */
  synchronized long acquireHits() {
    return hits;
  }

  /** Empty-pool acquires since construction (test introspection). */
  synchronized long acquireMisses() {
    return misses;
  }
}
