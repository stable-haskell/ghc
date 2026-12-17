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
 * <p>Note [W290 Monitor-Free Declines]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The two decline verdicts dominate pool traffic at the edges: an
 * empty-pool acquire (every cold-start spawn) and a full-pool release
 * (every surplus death) previously entered the monitor only to learn
 * nothing could move. {@link #size} is therefore {@code volatile} and
 * both hot entries read it unsynchronized first: a volatile-empty
 * acquire declines, and a volatile-full release declines, with no
 * monitor enter/exit. The synchronized bodies stay authoritative — a
 * stale non-empty read rechecks under the monitor and still pops, and
 * the release scrub runs only after the synchronized capacity recheck
 * passes, so a declined pair's caller arrays stay untouched. Stale
 * reads can only lose the optimization (a fresh allocation instead of
 * a pop, a GC drop instead of a retention), never correctness: pooling
 * is opportunistic by contract. The fast-decline legs increment the
 * plain miss counter without the monitor, joining the W289 stash-hit
 * legs in the documented may-lose-updates introspection class
 * (single-threaded counts stay exact).
 *
 * <p>Note [W291 Stash Thread Cache]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The stash is a {@link ThreadLocal}, so every checkout/release paid a
 * ThreadLocalMap probe (hash, table walk) before touching the pair.
 * Capability carrier threads are long-lived and sticky: forkIO spawn and
 * death churn revisit the same (thread, pool) stash over and over. A
 * one-entry volatile cache (a single immutable ownership pairing)
 * therefore fronts the ThreadLocal: a caller whose thread identity
 * matches the cache reads the stash cell directly with no map probe, and
 * any mismatch falls back to {@code stash.get()} and re-seeds the cache.
 * The cache is a single volatile reference to an immutable ownership
 * pairing (owner and cell in one record, published by one store; See
 * Note [W308 Stash Cache Publication]), so no interleaving can expose a
 * mismatched pair. The cell itself is only ever mutated by its owning
 * thread (fast path is identity-gated on that immutable pairing,
 * fallback path is the thread's own ThreadLocal entry), so no foreign
 * cell is ever touched. The cache retains one Thread reference per pool
 * (the most recent stash user), mirroring the ThreadLocalMap retention
 * the thread already carries.
 * Checkout additionally installs via {@code Fiber.installTrustedBanks}:
 * this pool only retains {@code INITIAL_BANK_SLOTS} pairs ({@code
 * release} refuses all other shapes), so revalidating the shape on the
 * way out proved nothing the pool had not already proved; the
 * validating {@code Fiber.installPooledBanks} entry stays for non-pool
 * callers and every stack-limit bound is recomputed identically.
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
  // W290 (See Note [W290 Monitor-Free Declines]): volatile so the
  // unsynchronized fast-decline reads in acquire/acquireInto/release see
  // a coherent value; every mutation stays under the monitor, which
  // remains the authoritative path behind a stale read.
  private volatile int size;
  // W289 (See Note [W289 Spawn Bookkeeping Budget]) + W290: plain
  // counters, no AtomicLong. Monitor-held legs increment exactly; the
  // thread-local stash leg and the W290 monitor-free decline legs
  // increment without the monitor and without an atomic RMW fence.
  // Introspection only: concurrent unsynchronized increments may lose
  // updates, single-threaded counts stay exact.
  private long hits;
  private long misses;

  /** Mutable once-per-(thread,pool) stash cell; fields null when empty. */
  private static final class Stash {
    long[] ws;
    Object[] rs;
  }

  private final ThreadLocal<Stash> stash = ThreadLocal.withInitial(Stash::new);

  // W291 (See Note [W291 Stash Thread Cache]) + W308 (See Note [W308
  // Stash Cache Publication]): one-entry stash thread cache as a single
  // volatile reference to an immutable (owner, cell) pairing. One store
  // publishes both halves together, so a mismatched pair (one thread's
  // identity with another's cell) is unrepresentable in the cache.
  private record StashEntry(Thread owner, Stash cell) {}

  private volatile StashEntry stashEntry;

  /**
   * This thread's stash cell (W291 fast cache, ThreadLocal fallback).
   *
   * <p>Note [W308 Stash Cache Publication]: publishing owner and cell as
   * separate volatile stores races even null-first (three stores: owner
   * cleared, then cell, then owner). If A pauses before publishing its
   * owner, B publishes its whole pair, and A then publishes its owner,
   * the cache permanently pairs A's identity with B's cell; a reader
   * re-checking the owner afterwards sees a consistent-looking match and
   * mutates a foreign thread's stash (lane isolation violated). The
   * cache is therefore one volatile reference to an immutable pairing
   * record holding owner and cell together: a single store publishes the
   * whole pairing, the record's final fields are safely published by the
   * volatile write/read pair, and a reader checks the one entry it read.
   * A racing re-seed can only replace the whole entry (the displaced
   * thread re-seeds through its own ThreadLocal cell on its next access),
   * never splice half of one pairing onto another. Hits allocate nothing
   * and take no lock: one volatile read plus an identity check. The only
   * allocation is the pairing record on a re-seed (owner switch), never
   * on a hit.
   */
  private Stash stashForThread() {
    Thread t = Thread.currentThread();
    StashEntry entry = stashEntry;
    if (entry != null && entry.owner() == t) {
      return entry.cell();
    }
    Stash s = stash.get();
    stashEntry = new StashEntry(t, s);
    return s;
  }

  /** Take a scrubbed pair (thread-local stash first), or null when empty. */
  BankPair acquire() {
    Stash s = stashForThread();
    if (s.ws != null) {
      long[] ws = s.ws;
      Object[] rs = s.rs;
      s.ws = null;
      s.rs = null;
      hits++;
      return new BankPair(ws, rs);
    }
    // W290 fast decline (See Note [W290 Monitor-Free Declines]): a
    // volatile-empty read declines without entering the monitor; a
    // stale non-empty read falls through to the authoritative lock.
    if (size == 0) {
      misses++;
      return null;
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
    Stash s = stashForThread();
    if (s.ws != null) {
      long[] ws = s.ws;
      Object[] rs = s.rs;
      s.ws = null;
      s.rs = null;
      hits++;
      // W291 trusted install (See Note [W291 Stash Thread Cache]): the
      // pool only retains INITIAL_BANK_SLOTS pairs, so no revalidation.
      f.installTrustedBanks(ws, rs);
      return true;
    }
    // W290 fast decline (See Note [W290 Monitor-Free Declines]): the
    // cold-start spawn path declines on a volatile-empty read with no
    // monitor enter/exit; a stale non-empty read takes the lock below.
    if (size == 0) {
      misses++;
      return false;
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
    f.installTrustedBanks(ws, rs);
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
    Stash s = stashForThread();
    // W308: a double-release must never alias one pair into two checkouts
    // (two fibers sharing banks); decline before any scrub, exactly like
    // the full-pool decline leaves caller arrays untouched.
    if ((s.ws == ws && s.rs == rs) || alreadyRetainedShared(ws, rs)) {
      return false;
    }
    if (s.ws == null) {
      scrub(rs, liveRhw);
      s.ws = ws;
      s.rs = rs;
      return true;
    }
    // W290 fast decline (See Note [W290 Monitor-Free Declines]): the
    // stash is occupied, so only the shared stack could take this pair;
    // a volatile-full read declines before any scrub, so a rejected
    // pair's caller arrays stay untouched exactly as the locked decline
    // left them (w284 pin). A stale not-full read falls through to the
    // authoritative capacity recheck under the lock.
    if (size >= MAX_PAIRS) {
      return false;
    }
    synchronized (this) {
      if (size >= MAX_PAIRS || alreadyRetainedShared(ws, rs)) {
        return false;
      }
      scrub(rs, liveRhw);
      wsPool[size] = ws;
      rsPool[size] = rs;
      size++;
      return true;
    }
  }

  /**
   * Cold W308 identity scan: true when this exact pair is already retained
   * in the shared stack (double-release guard). Reads the volatile size
   * first; under the monitor the scan is authoritative, and a same-thread
   * re-offer of a just-retained pair is always seen.
   */
  private boolean alreadyRetainedShared(long[] ws, Object[] rs) {
    int n = size;
    for (int i = 0; i < n; i++) {
      if (wsPool[i] == ws && rsPool[i] == rs) {
        return true;
      }
    }
    return false;
  }

  /**
   * Null exactly the live extent; slots at/above it are null by invariant.
   * W308: a negative extent is malformed input, not a zero extent — fail
   * closed with a full scrub instead of retaining every stale reference
   * (INV-HEAP-002: pooled pairs carry zero stale refs).
   */
  private static void scrub(Object[] rs, int liveRhw) {
    int bound = liveRhw < 0 ? rs.length : Math.min(liveRhw, rs.length);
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
   * lose updates (See Note [W289 Spawn Bookkeeping Budget]; the W290
   * monitor-free decline legs join that class for {@link #acquireMisses}).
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
