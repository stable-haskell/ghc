// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;

/**
 * O1 direct {@code ThreadId#} holder (ADR 0023 decision 1; Root ThreadId
 * contract review H4).
 *
 * <p>Pinned source: {@code ThreadId#} IS the TSO pointer; Eq is pointer
 * equality and Ord is pointer-eq then numeric id ({@code rts/Threads.c:153-177}
 * at {@code 2c2ebfa8}). This holder mirrors that: Eq is canonical-holder
 * object identity (See Note [ThreadId Lifetime Retirement]) and Ord is
 * the numeric scheduler id. The id widens the scheduler's int domain
 * (from 1, no wrap) to {@code long} (ADR 0023 decision 2).
 *
 * <p>The holder travels as a ref-lane {@code Object} (carrier precedents:
 * {@link Addr}, {@link StableTable.StablePtr}). Lifecycle owner is the
 * holder: the strong fiber reference keeps the fiber's HRP state alive while
 * the holder is reached — through the pass's typed holder edge ({@link
 * WeakTrace}), never through the registry or the fiber's memo.
 *
 * <p>Canonical factory (H4): {@link #forFiber} is the SOLE creation site (the
 * constructor is private, so no second holder can be forged). The memo lives
 * on {@link Fiber#threadId}: a {@code volatile} field load is the fast path
 * (codegen's inlined {@code myThreadId#}; acquire against the volatile
 * publication write), and a miss allocates under {@link RtsLock#LOCK} with a
 * second check, so exactly one holder per fiber ever escapes even under
 * concurrent first readers. A memo naming a different fiber is corruption
 * and fails closed.
 *
 * <p>Ownership (H4): the factory requires an allocator-owned fiber
 * (non-null scheduler, assigned id). Ord is scoped to one scheduler:
 * scheduler id domains each start at 1, so a cross-scheduler numeric result
 * is meaningless (target-defined); production holds a single scheduler.
 *
 * <p>Runtime-private (INV-HEAP-005 direction): the fiber reference is
 * package-visible for same-package RTS entries and the pass only. Generated
 * code passes the holder opaquely and never touches {@link Fiber} through it.
 *
 * <p>B3 inline budget: See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}. The contended miss (lock, re-check, validate, allocate) lives in
 * the cold {@link #forFiberCold} builder; the hot entry keeps only the
 * volatile memo load and the identity fast-hit. Messages verbatim.
 */
public final class ThreadId implements Comparable<ThreadId> {
  /** The thread. Never null. Same-package RTS only. */
  final Fiber fiber;
  /** Scheduler id (from {@code Scheduler.nextId}, domain from 1, no wrap). */
  final long id;

  /*
   * Note [ThreadId Lifetime Retirement]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A Slice-G carrier shell is recycled under a fresh scheduler id, so one
   * {@link Fiber} object serves many logical threads over time. Exactly one
   * authentic canonical holder object exists per generation (the factory
   * memoizes it on the fiber), so Eq is holder object identity — generations
   * of one shell are distinct objects and never alias. Ord stays the pinned
   * numeric-id order, so a later generation orders after every earlier one
   * of the same shell.
   *
   * <p>At quiescent DONE, before the shell becomes pool-available, the
   * scheduler retires the authentic holder under {@link RtsLock#LOCK}
   * ({@link #retire}): the terminal snapshot (status/cap/locked/label/
   * allocation counter/stack bytes) is frozen into this holder, the private
   * self-reference witness {@link #retiredWitness} is set to {@code this}
   * (only authentic retirement, under the lock, ever writes it), and
   * {@link #retired} flips last (volatile release). No global sequence or
   * per-fiber watermark is consulted: a holder is authentic-retired iff
   * the witness names itself. From then on this holder denotes its dead
   * thread only: {@code killThread} on it is the pinned dead-target no-op,
   * status/label readers see the frozen snapshot, and mutating consumers
   * refuse — never the replacement generation's state. Constructor-forged
   * duplicates (a different object, witness never set, never canonical) and
   * malformed holders (null fiber) still refuse loudly. A reflective forge
   * that copies every field of a retired holder, witness included, is
   * indistinguishable by any field proof and is outside the generated-code
   * threat model (the constructor is private; generated code holds holders
   * opaquely).
   */
  /**
   * Authentic-retirement self-witness: null until {@link #retire} sets it to
   * {@code this} under {@link RtsLock#LOCK}. Written before the volatile
   * {@link #retired} release and read (under the same lock at kill
   * resolution) only after observing {@code retired}, so readers see the
   * witness store whenever they see retirement.
   */
  private ThreadId retiredWitness;

  /** Terminal: set once at authentic retirement, after the snapshot below. */
  volatile boolean retired;

  /** Frozen terminal snapshots, written just before {@link #retired} flips. */
  int terminalStatus;
  int terminalCap;
  boolean terminalLocked;
  ByteArray terminalLabel;
  long terminalAllocCounter;
  long terminalStackBytes;

  private ThreadId(Fiber fiber) {
    this.fiber = Objects.requireNonNull(fiber, "ThreadId fiber");
    if (fiber.id < 1) {
      throw new IllegalArgumentException("ThreadId id " + fiber.id + " (unassigned fiber?)");
    }
    this.id = fiber.id;
  }

  /**
   * Retire this authentic holder at quiescent DONE. Caller holds
   * {@link RtsLock#LOCK} and has verified {@code fiber.threadId == this}
   * and quiescence (no in-flight dispatch pins; posted throwTos are
   * generation-stamped at apply, see {@code AsyncReq}). Freezes the
   * terminal snapshot and the self-witness before the volatile
   * {@link #retired} release. Idempotent: a second retirement keeps the
   * first snapshot.
   */
  void retire(int status, int cap, boolean locked, ByteArray label,
      long allocCounter, long stackBytes) {
    if (retired) {
      return;
    }
    terminalStatus = status;
    terminalCap = cap;
    terminalLocked = locked;
    terminalLabel = label;
    terminalAllocCounter = allocCounter;
    terminalStackBytes = stackBytes;
    retiredWitness = this;
    retired = true;
  }

  /**
   * True when this holder is an authentic earlier generation of {@code f}:
   * retired by the scheduler, proven by the private self-witness naming
   * {@code this}. Constructor-forged duplicates are different objects whose
   * witness was never set; malformed holders (null {@code fiber}) fail the
   * fiber identity clause.
   */
  boolean isAuthenticRetiredFor(Fiber f) {
    return retired && f != null && fiber == f && retiredWitness == this;
  }

  /**
   * Canonical holder for {@code f}, allocating under {@link RtsLock#LOCK} on
   * first call. All producers ({@code fork#} return, {@code myThreadId#}
   * miss, {@code listThreads#} foreign memoization) share this rule, so
   * holder {@code ==} and fiber {@code ==} coincide.
   *
   * @throws NullPointerException when {@code f} is null
   * @throws IllegalArgumentException when {@code f} is allocator-unowned
   *     (null scheduler) or id-unassigned
   * @throws IllegalStateException when the installed memo names another fiber
   */
  public static ThreadId forFiber(Fiber f) {
    if (f == null) {
      throw rejectNullFiber();
    }
    ThreadId have = f.threadId;
    if (have != null) {
      if (have.fiber != f) {
        throw foreignMemo(f);
      }
      return have;
    }
    return forFiberCold(f);
  }

  /**
   * Cold miss builder (See Note [B3 ThrowTo-Stm Inline Budget] in {@link
   * Stm}): the locked re-check, allocator-ownership validation, and holder
   * allocation live out of line so the hot entry stays inline-small. Same
   * lock, same checks, same order, same messages; exactly one holder per
   * fiber still escapes.
   */
  private static ThreadId forFiberCold(Fiber f) {
    synchronized (RtsLock.LOCK) {
      ThreadId raced = f.threadId;
      if (raced != null) {
        if (raced.fiber != f) {
          throw foreignMemo(f);
        }
        return raced;
      }
      if (f.scheduler == null) {
        throw rejectNoScheduler(f);
      }
      if (f.id < 1) {
        throw rejectUnassigned(f);
      }
      ThreadId fresh = new ThreadId(f);
      f.threadId = fresh;
      return fresh;
    }
  }

  /** Cold refusal builder: see {@link #forFiberCold}. Message verbatim. */
  private static NullPointerException rejectNullFiber() {
    return new NullPointerException("ThreadId.forFiber fiber");
  }

  /** Cold refusal builder: see {@link #forFiberCold}. Message verbatim. */
  private static IllegalStateException foreignMemo(Fiber f) {
    return new IllegalStateException("ThreadId.forFiber: foreign memo on fiber " + f.id);
  }

  /** Cold refusal builder: see {@link #forFiberCold}. Message verbatim. */
  private static IllegalArgumentException rejectNoScheduler(Fiber f) {
    return new IllegalArgumentException("ThreadId.forFiber: fiber " + f.id + " has no scheduler");
  }

  /** Cold refusal builder: see {@link #forFiberCold}. Message verbatim. */
  private static IllegalArgumentException rejectUnassigned(Fiber f) {
    return new IllegalArgumentException("ThreadId.forFiber: fiber id " + f.id + " unassigned");
  }

  /**
   * Pinned Eq: pointer identity of the logical thread (See Note [ThreadId
   * Lifetime Retirement]). Exactly one canonical holder object exists per
   * generation, so holder object identity is the Eq: generations of one
   * recycled shell never compare equal, and a constructor-forged duplicate
   * (a different object) never equals the authentic holder.
   */
  @Override
  public boolean equals(Object o) {
    return this == o;
  }

  @Override
  public int hashCode() {
    return System.identityHashCode(this);
  }

  /**
   * Pinned Ord: numeric id comparison, scoped to one scheduler (see the class
   * note on cross-scheduler results).
   */
  @Override
  public int compareTo(ThreadId other) {
    Objects.requireNonNull(other, "compareTo");
    return Long.compare(id, other.id);
  }

  /** Pinned Show shape ({@code rts/Threads.c:183-187}): {@code ThreadId <id>}. */
  @Override
  public String toString() {
    return "ThreadId " + id;
  }
}
