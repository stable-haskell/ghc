// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * {@code listThreads#} home: scheduler-census enumeration as canonical {@code
 * ThreadId#} holders in a fresh frozen {@code Array#}.
 *
 * <p>Snapshot semantics (explicit): each call copies the scheduler's M1
 * census atomically ({@link Scheduler#censusEligibleSnapshot}, under {@link
 * RtsLock#LOCK}), so the fiber list is a coherent spawn-ordered prefix of the
 * eligible set; every element then resolves through the H4 sole creation site
 * ({@link ThreadId#forFiber}), so holder {@code ==} coincides with fiber
 * {@code ==}. The result is a fresh {@link HsArray} per call built over the
 * {@code newArray#} path ({@link HsArray#newFilled} plus {@link HsArray#write});
 * later spawns never affect a returned array, and concurrent spawns may or
 * may not appear depending on lock interleaving (racy like pinned status
 * reads, never torn: every listed fiber has an assigned id and an owning
 * scheduler by registry publication). An empty census yields an empty (length
 * 0, frozen) array.
 *
 * <p>Finished fibers are listed while census-eligible: every registered fiber
 * starts eligible and all non-DONE fibers stay eligible, but a DONE fiber
 * that a published semantic collection left unretained is excluded (pinned
 * {@code primops.txt.pp} {@code ListThreadsOp} explicitly permits finished
 * threads to be present or absent depending on collection). Eligibility is
 * scheduler-owned and NON-SEMANTIC ({@link ThreadCensus}): census membership
 * is never a pass root. Retention of a listed holder flows only through
 * ordinary element trace edges: when a returned array is itself rooted in
 * live state, the pass's {@code HsArray} element edges retain its holders,
 * including DONE ones.
 *
 * <p>The fresh array is {@link HsArray#unsafeFreeze}d before return: the
 * object is unaliased (no mutable name escapes first), so the MM-8 alias
 * rule is vacuous and the frozen flag matches {@code Array#} immutability.
 *
 * <p>No Java-thread identity leaks (INV-RTS-001): enumeration reads only the
 * RTS scheduler census and fiber ids. It never touches {@code
 * Capability#carrier}, {@code Thread.currentThread}, or any carrier binding;
 * binding or unbinding carriers cannot change the result.
 */
public final class ThreadObserveOps {
  private ThreadObserveOps() {}

  /**
   * Snapshot every census-eligible fiber of {@code sched} as canonical holders
   * in a fresh frozen {@link HsArray}, in spawn order.
   *
   * @throws NullPointerException when {@code sched} is null
   */
  public static HsArray listThreads(Scheduler sched) {
    if (sched == null) {
      throw new NullPointerException("ThreadObserveOps.listThreads scheduler");
    }
    List<Fiber> fibers = sched.censusEligibleSnapshot();
    HsArray out = HsArray.newFilled(fibers.size(), null);
    for (int i = 0; i < fibers.size(); i++) {
      out.write(i, ThreadId.forFiber(fibers.get(i)));
    }
    return out.unsafeFreeze();
  }

  /**
   * Codegen entry: enumerate the running fiber's scheduler census.
   *
   * @throws NullPointerException when {@code current} is null
   * @throws IllegalStateException when {@code current} names no scheduler (a
   *     dispatched fiber always has one; fail closed, never guess)
   */
  public static HsArray listThreads(Fiber current) {
    if (current == null) {
      throw new NullPointerException("ThreadObserveOps.listThreads fiber");
    }
    Scheduler sched = current.scheduler;
    if (sched == null) {
      throw new IllegalStateException(
          "ThreadObserveOps.listThreads: fiber " + current.id + " has no scheduler");
    }
    return listThreads(sched);
  }
}
