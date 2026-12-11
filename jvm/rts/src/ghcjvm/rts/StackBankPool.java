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
 *
 * <p>Note [W289 Spawn Bookkeeping Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Frequent forkIO spawn/park churn pays this pool on both transitions, so
 * the hot legs shed every per-transition fence and allocation the contract
 * allows: (1) hit/miss counters are plain {@code long}s — the shared-stack
 * legs increment them under the monitor (exact), while a stash hit
 * increments its owning thread's plain field with no AtomicLong RMW, no
 * fence, and no cache-line ping-pong (concurrent stash hits on one pool may
 * lose counter updates; the counters are test introspection only, never a
 * semantic root or program-observable value, and single-threaded counts
 * stay exact); (2) {@link #acquireInto} installs a popped pair directly on
 * the {@link Fiber} with no {@link BankPair} record allocation — the
 * record-returning {@link #acquire} remains for the recycled-carrier caller
 * in {@code Scheduler}. Scrub extent, retention bound, and decline behavior
 * are unchanged — in particular a full-pool decline leaves the caller's
 * arrays untouched (pinned by the w284-s6c triad, INV-HEAP-002).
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
  // W289 (See Note [W289 Spawn Bookkeeping Budget]): plain counters, no
  // AtomicLong. Shared-stack legs increment under the monitor (exact);
  // the thread-local stash leg increments without the monitor and without
  // an atomic RMW fence on every spawn. Introspection only: concurrent
  // stash hits may lose updates, single-threaded counts stay exact.
  private long hits;
  private long misses;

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
      hits++;
      return new BankPair(ws, rs);
    }
    synchronized (this) {
      if (size == 0) {
        misses++;
        return null;
      }
      size--;
      long[] ws = wsPool[size];
      Object[] rs = rsPool[size];
      wsPool[size] = null;
      rsPool[size] = null;
      hits++;
      return new BankPair(ws, rs);
    }
  }

  /**
   * W289 allocation-free checkout (See Note [W289 Spawn Bookkeeping
   * Budget]): pop a scrubbed pair (thread-local stash first, shared stack
   * second) and install it directly on {@code f}, allocating no {@link
   * BankPair} record. Returns {@code false} on a miss and leaves {@code f}
   * untouched, so the caller allocates fresh banks exactly as the
   * {@link #acquire} miss path did. Only called by {@link
   * Fiber#newPooledScheduledFiber} on a bankless scheduled fiber.
   *
   * @param f the bankless fiber to install pooled banks on; non-null
   * @return true when a pooled pair was installed
   */
  boolean acquireInto(Fiber f) {
    Stash s = stash.get();
    if (s.ws != null) {
      long[] ws = s.ws;
      Object[] rs = s.rs;
      s.ws = null;
      s.rs = null;
      hits++;
      f.installPooledBanks(ws, rs);
      return true;
    }
    long[] ws;
    Object[] rs;
    synchronized (this) {
      if (size == 0) {
        misses++;
        return false;
      }
      size--;
      ws = wsPool[size];
      rs = rsPool[size];
      wsPool[size] = null;
      rsPool[size] = null;
      hits++;
    }
    // Install outside the monitor: field writes only, never re-enters here.
    f.installPooledBanks(ws, rs);
    return true;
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

  /**
   * Successful acquires since construction (test introspection). Exact
   * single-threaded and on shared-stack legs; concurrent stash hits may
   * lose updates (See Note [W289 Spawn Bookkeeping Budget]).
   */
  long acquireHits() {
    return hits;
  }

  /**
   * Empty-pool acquires since construction (test introspection; same
   * exactness as {@link #acquireHits}).
   */
  long acquireMisses() {
    return misses;
  }
}
