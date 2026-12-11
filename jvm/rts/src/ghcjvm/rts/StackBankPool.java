// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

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
 *
 * <p>W284: each pool carries a one-pair thread-local stash. The common
 * forkIO shape (a capability thread checks banks out and the same thread
 * sees the fiber die) hits the stash with no monitor and no lock contention;
 * the synchronized shared stack remains the overflow path. The stash holder
 * is allocated once per (thread, pool) and reused, so stash release allocates
 * nothing. A stashed pair is scrubbed exactly like a shared one and is
 * visible only to its owning thread, so no cross-thread publication occurs;
 * {@link #pooledPairs()} counts shared pairs only.
 */
final class StackBankPool {
  /** Maximum retained pairs per capability (W20-3 tuning: 8). */
  static final int MAX_PAIRS = 8;

  /** One pooled bank pair. Arrays are caller-owned while checked out. */
  record BankPair(long[] ws, Object[] rs) {}

  // Wave 29X: fixed-size parallel array stack instead of an ArrayDeque, so
  // release allocates nothing (no deque node, no BankPair wrapper) on the
  // forkIO-termination path. Pairs are stored split (word lane and ref lane
  // separately); acquire re-wraps one tiny BankPair record per checkout.
  private final long[][] wsPool = new long[MAX_PAIRS][];
  private final Object[][] rsPool = new Object[MAX_PAIRS][];
  private int size;
  // Atomic: the thread-local fast path increments without the monitor.
  private final java.util.concurrent.atomic.AtomicLong hits =
      new java.util.concurrent.atomic.AtomicLong();
  private final java.util.concurrent.atomic.AtomicLong misses =
      new java.util.concurrent.atomic.AtomicLong();

  /** Mutable once-per-(thread,pool) stash cell; fields null when empty. */
  private static final class Stash {
    long[] ws;
    Object[] rs;
  }

  private final ThreadLocal<Stash> stash = ThreadLocal.withInitial(Stash::new);

  /** Take a scrubbed pair (thread-local stash first), or null when empty. */
  BankPair acquire() {
    Stash s = stash.get();
    if (s.ws != null) {
      long[] ws = s.ws;
      Object[] rs = s.rs;
      s.ws = null;
      s.rs = null;
      hits.incrementAndGet();
      return new BankPair(ws, rs);
    }
    synchronized (this) {
      if (size == 0) {
        misses.incrementAndGet();
        return null;
      }
      size--;
      long[] ws = wsPool[size];
      Object[] rs = rsPool[size];
      wsPool[size] = null;
      rsPool[size] = null;
      hits.incrementAndGet();
      return new BankPair(ws, rs);
    }
  }

  /**
   * Offer banks back. Only default-sized pairs are retained; anything else
   * (grown banks, spill segments, wrong lanes) is declined for GC. The ref
   * bank is null-filled before retention so no stale reference leaks.
   */
  boolean release(long[] ws, Object[] rs) {
    return release(ws, rs, rs == null ? 0 : rs.length);
  }

  /**
   * Wave 29X: offer banks back with the exact live ref-bank extent ({@code
   * liveRhw} is the fiber's {@code rhw} at detach: every slot at or above
   * it is null by the live-extent invariant). Only slots {@code [0,
   * liveRhw)} can be stale, so the guarded scrub touches exactly those and
   * skips the remaining (usually ~60 of 64) slots entirely. Post-state is
   * identical to the full scrub: pooled pairs carry zero stale references.
   */
  boolean release(long[] ws, Object[] rs, int liveRhw) {
    if (ws == null
        || rs == null
        || ws.length != Fiber.INITIAL_BANK_SLOTS
        || rs.length != Fiber.INITIAL_BANK_SLOTS) {
      return false;
    }
    Stash s = stash.get();
    if (s.ws == null) {
      scrub(rs, liveRhw);
      s.ws = ws;
      s.rs = rs;
      return true;
    }
    synchronized (this) {
      if (size >= MAX_PAIRS) {
        return false;
      }
      scrub(rs, liveRhw);
      wsPool[size] = ws;
      rsPool[size] = rs;
      size++;
      return true;
    }
  }

  /** Null exactly the live extent; slots at/above it are null by invariant. */
  private static void scrub(Object[] rs, int liveRhw) {
    int bound = Math.min(Math.max(0, liveRhw), rs.length);
    for (int i = 0; i < bound; i++) {
      if (rs[i] != null) {
        rs[i] = null;
      }
    }
  }

  /** Retained shared pairs (test introspection; stash excluded). */
  synchronized int pooledPairs() {
    return size;
  }

  /** Successful acquires since construction (test introspection). */
  long acquireHits() {
    return hits.get();
  }

  /** Empty-pool acquires since construction (test introspection). */
  long acquireMisses() {
    return misses.get();
  }
}
