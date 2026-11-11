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

  /**
   * Unwrap an evaluated {@code ThreadId} constructor without forcing anything
   * (PERF-WAVE W6-3 {@code GHC.Internal.Conc.Sync} fast path).
   *
   * <p>Follows {@link Thunk} chains ONLY while {@code t.stateAcquire() ==
   * Thunk.INDIRECTION} (bounded: at most 64 hops), then accepts exactly a
   * {@link Con.R1} whose descriptor tag is 1 and whose payload is a {@link
   * ThreadId}. Anything else — an {@code UNEVALUATED} or {@code BLACKHOLE}
   * thunk, a non-{@code R1} value, a wrong tag, a non-{@code ThreadId}
   * payload, or an over-long chain — returns null so the caller falls back
   * into STG. Never enters unevaluated closures ({@code INV-STACK-001}).
   *
   * @return the holder, or null when {@code obj} is not an evaluated {@code
   *     ThreadId} constructor
   */
  public static ThreadId unwrapEvaluatedThreadId(Object obj) {
    Object cur = obj;
    for (int hops = 0; hops < 64; hops++) {
      if (cur instanceof Thunk t) {
        if (t.stateAcquire() != Thunk.INDIRECTION) {
          return null;
        }
        cur = t.payload();
        continue;
      }
      if (cur instanceof Con.R1 c) {
        Info i = c.info;
        if (i != null && i.tag == 1 && c.r0 instanceof ThreadId tid) {
          return tid;
        }
        return null;
      }
      return null;
    }
    return null;
  }

  /**
   * Boxed {@code [ThreadId]} fast path for {@code listThreads1} (PERF-WAVE
   * W6-3): snapshot the running fiber's scheduler census and build the
   * spawn-ordered list right-to-left over the canonical constructor {@link
   * Info}s, reusing {@code nilCon} as the tail. Measures the guest charge
   * unconditionally before construction via {@link
   * HeapClosureOps#constructorSizeWords} (semantic reps, never {@code
   * heapInfo()}), then charges the running fiber for every allocated {@link
   * Con.R1}/{@link Con.R2} cell exactly once, after success.
   *
   * @return true with the list in {@code f.r[0]}; false (STG fallback, {@code
   *     f.r[0]} untouched and no charge) when any input is null or the guest
   *     charge cannot be measured
   */
  public static boolean listThreadsBoxed(Fiber f, Info infoCons, Info infoThreadId, Object nilCon) {
    if (f == null || f.scheduler == null || infoCons == null || infoThreadId == null
        || nilCon == null) {
      return false;
    }
    final long wordsPerElem;
    try {
      wordsPerElem = (long) HeapClosureOps.constructorSizeWords(infoCons)
          + (long) HeapClosureOps.constructorSizeWords(infoThreadId);
    } catch (IllegalStateException refused) {
      return false;
    }
    List<Fiber> fibers = f.scheduler.censusEligibleSnapshot();
    Object acc = nilCon;
    for (int i = fibers.size() - 1; i >= 0; i--) {
      ThreadId tid = ThreadId.forFiber(fibers.get(i));
      Con.R1 boxedTid = new Con.R1(infoThreadId, tid);
      acc = new Con.R2(infoCons, boxedTid, acc);
    }
    if (!fibers.isEmpty()) {
      AllocationCharge.chargeAfterSuccess(f, 8L * wordsPerElem * fibers.size());
    }
    f.r[0] = acc;
    return true;
  }

  /**
   * {@code $fEqThreadId_$c==} fast path: pointer-then-numeric identity over
   * the scheduler id ({@code Long.compare}, matching {@code cmp_thread} /
   * {@code rts_getThreadId}). Writes the canonical nullary into {@code
   * f.r[0]}; returns false (STG fallback) unless both sides are evaluated
   * {@code ThreadId} constructors.
   */
  public static boolean threadIdEq(Fiber f, Object a, Object b, Object falseCon, Object trueCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    f.r[0] = ta.id == tb.id ? trueCon : falseCon;
    return true;
  }

  /** {@code $fEqThreadId_$c/=} fast path: negation of {@link #threadIdEq}. */
  public static boolean threadIdNe(Fiber f, Object a, Object b, Object falseCon, Object trueCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    f.r[0] = ta.id != tb.id ? trueCon : falseCon;
    return true;
  }

  /** {@code $fOrdThreadId_$ccompare} fast path over {@code Long.compare}. */
  public static boolean threadIdCompare(
      Fiber f, Object a, Object b, Object ltCon, Object eqCon, Object gtCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    int c = Long.compare(ta.id, tb.id);
    f.r[0] = c < 0 ? ltCon : (c == 0 ? eqCon : gtCon);
    return true;
  }

  /** {@code $fOrdThreadId_$c<} fast path over {@code Long.compare}. */
  public static boolean threadIdLt(Fiber f, Object a, Object b, Object falseCon, Object trueCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    f.r[0] = Long.compare(ta.id, tb.id) < 0 ? trueCon : falseCon;
    return true;
  }

  /** {@code $fOrdThreadId_$c<=} fast path over {@code Long.compare}. */
  public static boolean threadIdLe(Fiber f, Object a, Object b, Object falseCon, Object trueCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    f.r[0] = Long.compare(ta.id, tb.id) <= 0 ? trueCon : falseCon;
    return true;
  }

  /** {@code $fOrdThreadId_$c>} fast path over {@code Long.compare}. */
  public static boolean threadIdGt(Fiber f, Object a, Object b, Object falseCon, Object trueCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    f.r[0] = Long.compare(ta.id, tb.id) > 0 ? trueCon : falseCon;
    return true;
  }

  /** {@code $fOrdThreadId_$c>=} fast path over {@code Long.compare}. */
  public static boolean threadIdGe(Fiber f, Object a, Object b, Object falseCon, Object trueCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    f.r[0] = Long.compare(ta.id, tb.id) >= 0 ? trueCon : falseCon;
    return true;
  }
}
