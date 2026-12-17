// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * {@code listThreads#} home: scheduler-census enumeration as canonical {@code
 * ThreadId#} holders in a fresh frozen {@code Array#}.
 *
 * <p>Snapshot semantics (explicit): the scheduler resolves the M1 census
 * atomically once per membership epoch ({@link Scheduler#threadIdSnapshot},
 * under {@link RtsLock#LOCK}), so the holder array is a coherent
 * spawn-ordered prefix of the eligible set; every element resolves through
 * the H4 sole creation site ({@link ThreadId#forFiber}), so holder {@code
 * ==} coincides with fiber {@code ==}. Each call clones the cached array
 * (one intrinsic arraycopy) into a fresh frozen {@link HsArray}; later
 * spawns never affect a returned array, and concurrent spawns may or may
 * not appear depending on lock interleaving (racy like pinned status
 * reads, never torn: every listed fiber has an assigned id and an owning
 * scheduler by registry publication). An empty census yields an empty
 * (length 0, frozen) array.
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
  /** Processor availability is independent of the configured capability count. */
  public static long availableProcessors() {
    return Runtime.getRuntime().availableProcessors();
  }

  /**
   * {@code setNumCapabilities} leg for the fixed-count JVM profile
   * ({@code foreign ccall safe static}, {@code (word32, void#) -> []}):
   * validates the request against the running fiber's scheduler and
   * preserves its capability count; it never resizes.
   *
   * <p>Pinned semantics ({@code rts/Schedule.c}, non-threaded RTS):
   * {@code if (new_n_capabilities != 1) errorBelch("setNumCapabilities:
   * not supported in the non-threaded RTS"); return;}. There the
   * enabled count is invariably 1; here the count is fixed at
   * scheduler construction ({@link Scheduler#enabledCapabilitiesOf},
   * never added or removed afterwards) and the target advertises
   * {@code rtsSupportsBoundThreads == 0}, so the same branch is taken
   * against the actual enabled count: a request equal to it returns
   * silently (the previously valid fixed-profile behaviour), any
   * other in-lane request emits the pinned diagnostic verbatim via
   * {@link RtsErrorAndMonadOps#debugBelch2(String, String)} (program
   * prefix plus message plus LF on stderr, exactly as native
   * {@code errorBelch}) and returns with the count unchanged. The
   * pinned branch has no separate positivity check (the Haskell
   * wrapper rejects {@code <= 0} before the C call), so {@code 0}
   * takes the not-supported diagnostic here too.
   *
   * @param current the running fiber; supplies its scheduler
   * @param requested the {@code word32} capability request, on the long lane
   * @throws NullPointerException when {@code current} is null
   * @throws IllegalArgumentException when {@code requested} is outside
   *     the unsigned word32 lane
   * @throws IllegalStateException when {@code current} has no scheduler,
   *     or the enabled-capabilities cell disagrees with the scheduler's
   *     structural capability count (fail closed, never guess)
   */
  public static void setNumCapabilities(Fiber current, long requested) {
    if (current == null) {
      throw new NullPointerException("ThreadObserveOps.setNumCapabilities fiber");
    }
    if (requested < 0L || requested > 0xFFFFFFFFL) {
      throw new IllegalArgumentException(
          "ThreadObserveOps.setNumCapabilities requested " + requested
              + " outside the word32 lane");
    }
    Scheduler sched = current.scheduler;
    if (sched == null) {
      throw new IllegalStateException(
          "ThreadObserveOps.setNumCapabilities: fiber " + current.id
              + " has no scheduler");
    }
    long enabled = Scheduler.enabledCapabilitiesOf(current).readInt32OffAt(0) & 0xFFFFFFFFL;
    if (enabled != sched.caps.size()) {
      throw new IllegalStateException(
          "ThreadObserveOps.setNumCapabilities: enabled_capabilities " + enabled
              + " disagrees with scheduler capability count " + sched.caps.size());
    }
    if (requested == enabled) {
      return;
    }
    String prog = sched.programName;
    String prefix = (prog == null || prog.isEmpty()) ? "" : prog + ": ";
    RtsErrorAndMonadOps.debugBelch2(prefix,
        "setNumCapabilities: not supported in the non-threaded RTS");
  }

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
    // W29B epoch-cached holder snapshot: the scheduler resolves the
    // census-eligible holders once per membership epoch (bumped on
    // spawn/termination/publication); each call clones the cached
    // ThreadId[] (1 intrinsic arraycopy) into a fresh frozen HsArray with
    // no fill and no per-element bounds/frozen checks. The clone keeps the
    // per-call freshness contract (later spawns never affect a returned
    // array) and canonical H4 ThreadId.forFiber holder identity.
    return HsArray.wrapFrozen(sched.threadIdSnapshot().clone());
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
      throw noScheduler(current.id);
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
    if (obj instanceof Con.R1 c) {
      Info i = c.info;
      return (i != null && i.tag == 1 && c.r0 instanceof ThreadId tid) ? tid : null;
    }
    if (!(obj instanceof Thunk)) {
      return null;
    }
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
   * Direct C-ABI {@code rts_getThreadId} without the {@link
   * MallocOps#invokeForeignPlan} roundtrip (PERF-WAVE W7-1): the scheduler id
   * of an evaluated {@code ThreadId#} holder. Fail-closed on anything else,
   * exactly where foreign marshaling would refuse a non-{@code ThreadId#}
   * argument, so callers never observe the lenient {@code 0L} foreign-stub
   * answer for garbage.
   *
   * @return {@code tid.id}
   * @throws IllegalArgumentException when {@code threadIdPrim} is null or not
   *     a {@link ThreadId}
   */
  public static long rtsGetThreadId(Object threadIdPrim) {
    if (!(threadIdPrim instanceof ThreadId tid)) {
      throw notThreadId("rtsGetThreadId: not a ThreadId# holder", threadIdPrim);
    }
    return tid.id;
  }

  /**
   * Direct C-ABI {@code cmp_thread} without the {@link
   * MallocOps#invokeForeignPlan} roundtrip (PERF-WAVE W7-1): signed {@link
   * Long#compare} over the scheduler ids, normalized to {@code -1}/{@code
   * 0}/{@code 1} exactly like {@code MallocOps} {@code cmp_thread} (which
   * uses signed {@code Long.compare}, matching {@link ThreadId#compareTo};
   * scheduler ids start at 1 and never wrap, so signed and unsigned order
   * coincide on the reachable domain).
   *
   * @return {@code (long) Integer.compare(Long.compare(ta.id, tb.id), 0)}
   * @throws IllegalArgumentException when either side is null or not a {@link
   *     ThreadId}
   */
  public static long cmpThread(Object a, Object b) {
    if (!(a instanceof ThreadId ta)) {
      throw notThreadId("cmpThread: first argument is not a ThreadId# holder", a);
    }
    if (!(b instanceof ThreadId tb)) {
      throw notThreadId("cmpThread: second argument is not a ThreadId# holder", b);
    }
    return (long) Integer.compare(Long.compare(ta.id, tb.id), 0);
  }

  /**
   * B3 cold refusal builders: the shape diagnostics (including the class-name
   * lookup) live here so the hot entries carry zero invokedynamic concats.
   */
  private static IllegalStateException noScheduler(long fiberId) {
    return new IllegalStateException(
        "ThreadObserveOps.listThreads: fiber " + fiberId + " has no scheduler");
  }

  private static IllegalArgumentException notThreadId(String detail, Object value) {
    return new IllegalArgumentException(
        "ThreadObserveOps." + detail + ": "
            + (value == null ? "null" : value.getClass().getName()));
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
      Fiber fib = fibers.get(i);
      ThreadId tid = fib.threadId;
      if (tid == null || tid.fiber != fib) {
        tid = ThreadId.forFiber(fib);
      }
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
   * Eager boxed-{@code [ThreadId]} fast path for {@code
   * GHC.Internal.Conc.Sync.mapListArrayUnlifted} when the mapper is the
   * {@code ThreadId} constructor wrapper (PERF-WAVE W7-1): GHC {@code -O1}
   * inlines {@code listThreads1} into callers such as {@code Main}, so the
   * {@code listThreads1} preamble never fires and the program reaches this
   * worker directly as {@code mapListArrayUnlifted listThreads2 arr}. Mapping
   * the wrapper over the census array element-by-element through updatable
   * thunks is pure overhead (the elements are already evaluated holders),
   * so build the spine eagerly right-to-left exactly like {@link
   * #listThreadsBoxed}.
   *
   * <p>Fail-closed admission, checked in order: any null input refuses; the
   * mapper must be the bare, fully-unsaturated {@code listThreads2} function
   * value (a {@link Pap} over the {@code FUNCTION} {@link Info} named {@code
   * GHC.Internal.Conc.Sync.listThreads2} with no captured arguments —
   * recognized by pure field reads, never entered, so {@code INV-STACK-001}
   * holds); the array must be an {@link HsArray} (frozen or not, matching
   * {@code sizeofArray#}/{@code indexArray#} semantics); every element is
   * read exactly once into a snapshot and must be a {@link ThreadId} holder
   * (an evaluated-thunk element refuses into STG, which forces it on the
   * explicit Haskell stack with correct sharing, instead of bypassing the
   * thunk here). The guest charge is measured from semantic reps before
   * construction and charged exactly once, after success; an empty array
   * publishes {@code nilCon} with no charge.
   *
   * <p>Strictness note: the reference implementation builds a lazy spine, so
   * a consumer that takes only a prefix allocates less. This lane fires only
   * for the {@code listThreads} pipeline (wrapper mapper over holder
   * elements), where {@code listThreads1} already accepted the identical
   * eager-spine tradeoff in W6-3.
   *
   * @return true with the list in {@code f.r[0]}; false (STG fallback, {@code
   *     f.r[0]} untouched and no charge) on any refusal
   */
  public static boolean mapListThreadIds(Fiber f, Info infoCons, Info infoThreadId,
      Object nilCon, Object mapper, Object arr) {
    if (f == null || infoCons == null || infoThreadId == null || nilCon == null
        || mapper == null || arr == null) {
      return false;
    }
    if (!isBareThreadIdWrapper(mapper)) {
      return false;
    }
    if (!(arr instanceof HsArray ha)) {
      return false;
    }
    int n = ha.length();
    // B3: two passes over the census array instead of a ThreadId[] snapshot:
    // pass 1 validates every element (fail-closed), pass 2 re-reads each
    // element into the spine (a concurrent mutation still declines instead
    // of throwing). Zero lookup allocation on the hot path.
    for (int i = 0; i < n; i++) {
      if (!(ha.read(i) instanceof ThreadId)) {
        return false;
      }
    }
    final long wordsPerElem;
    try {
      wordsPerElem = (long) HeapClosureOps.constructorSizeWords(infoCons)
          + (long) HeapClosureOps.constructorSizeWords(infoThreadId);
    } catch (IllegalStateException refused) {
      return false;
    }
    Object acc = nilCon;
    for (int i = n - 1; i >= 0; i--) {
      if (!(ha.read(i) instanceof ThreadId tid)) {
        return false;
      }
      Con.R1 boxedTid = new Con.R1(infoThreadId, tid);
      acc = new Con.R2(infoCons, boxedTid, acc);
    }
    if (n > 0) {
      AllocationCharge.chargeAfterSuccess(f, 8L * wordsPerElem * n);
    }
    f.r[0] = acc;
    return true;
  }

  /**
   * True exactly for the bare {@code GHC.Internal.Conc.Sync.listThreads2}
   * function value: a {@link Pap} with no captured arguments (fully
   * unsaturated, {@code arityLeft} equal to the wrapper's single formal)
   * over the {@code FUNCTION} {@link Info} carrying the wrapper's block
   * name. Pure field reads only; never enters or forces anything
   * ({@code INV-STACK-001}).
   */
  private static boolean isBareThreadIdWrapper(Object mapper) {
    if (!(mapper instanceof Pap pap)) {
      return false;
    }
    if (pap.arityLeft != 1 || pap.wordCount() != 0 || pap.refCount() != 0) {
      return false;
    }
    Info fun = pap.fun;
    return fun != null
        && fun.kind == Abi.FUNCTION
        && "GHC.Internal.Conc.Sync.listThreads2".equals(fun.name);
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
    // Pinned Eq is TSO-pointer identity (ThreadId.equals), not the
    // numeric id: scheduler-local id domains restart at 1, so two
    // distinct fibers on different schedulers share an id without
    // being equal; and generations of one recycled shell never alias
    // (See Note [ThreadId Lifetime Retirement] in ThreadId). Ord
    // (compare/lt/...) stays numeric-id based, so generations order
    // strictly by id.
    f.r[0] = ta.equals(tb) ? trueCon : falseCon;
    return true;
  }

  /** {@code $fEqThreadId_$c/=} fast path: negation of {@link #threadIdEq}. */
  public static boolean threadIdNe(Fiber f, Object a, Object b, Object falseCon, Object trueCon) {
    ThreadId ta = unwrapEvaluatedThreadId(a);
    ThreadId tb = unwrapEvaluatedThreadId(b);
    if (ta == null || tb == null) {
      return false;
    }
    f.r[0] = !ta.equals(tb) ? trueCon : falseCon;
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

  /**
   * Guarded {@code GHC.Internal.List.elem} fast path for the canonical {@code
   * $fEqThreadId} dictionary (PERF-WAVE W9-2): walks the evaluated {@code (:)}
   * spine comparing holder ids, short-circuiting on the first match without
   * touching the tail.
   *
   * <p>Generated code calls this from the {@code elem} preamble ({@link
   * ghcjvm.compiler.ListIntrinsic}): the only allowlisted RTS entry for this
   * loop is here; the loop itself lives in the package-private {@link ListOps}.
   * Returns {@link ListOps#DONE} with the canonical boolean in {@code f.r[0]} on
   * completion, {@link ListOps#ADVANCED} with the remaining suffix in {@code
   * f.r[0]} (the preamble stores it back into the list argument and falls
   * through to STG), or {@link ListOps#NO_PROGRESS} with registers untouched.
   * See {@link ListOps} for the exact laziness, fuel, and safe-point contract.
   */
  public static int elemThreadId(Fiber f, Object dict, Object needle, Object list,
      Info infoCons, Info infoNil, Object nilCon, Object falseCon, Object trueCon) {
    return ListOps.elemThreadId(
        f, dict, needle, list, infoCons, infoNil, nilCon, falseCon, trueCon);
  }

  /**
   * Guarded {@code GHC.Internal.List.$wlenAcc} fast path (PERF-WAVE W9-2):
   * counts an evaluated {@code (:)} spine into the {@code Int#} accumulator.
   *
   * <p>Same calling convention as {@link #elemThreadId}: generated code calls
   * this from the {@code $wlenAcc} preamble, the loop lives in {@link ListOps}.
   * Returns {@link ListOps#DONE} with the count in {@code f.w[0]} on {@code []},
   * {@link ListOps#ADVANCED} with the remaining suffix in {@code f.r[0]} and the
   * partial count in {@code f.w[0]}, or {@link ListOps#NO_PROGRESS} with
   * registers untouched.
   */
  public static int wlenAcc(Fiber f, Object list, long acc,
      Info infoCons, Info infoNil, Object nilCon) {
    return ListOps.wlenAcc(f, list, acc, infoCons, infoNil, nilCon);
  }

  /**
   * Guarded evaluated-spine {@code GHC.Internal.Base.++} fast path (Wave 28E Stage-3A):
   * copies at most 64 already-evaluated {@code (:)} cells of {@code xs} in front of
   * {@code ys} (which is reused by reference, never evaluated), with identity reuse
   * and zero allocation when {@code ys} is {@code []} over a clean spine.
   *
   * <p>Same calling convention as {@link #wlenAcc}: generated code calls this from the
   * {@code ++} preamble, the loop lives in {@link ListOps}. Returns {@link
   * ListOps#DONE} with the appended list in {@code f.r[0]}, or {@link
   * ListOps#NO_PROGRESS} with registers untouched. See {@link ListOps} for the exact
   * laziness, fuel, and safe-point contract.
   */
  public static int appendEvaluated(Fiber f, Object xs, Object ys,
      Info infoCons, Info infoNil, Object nilCon) {
    return ListOps.appendEvaluated(f, xs, ys, infoCons, infoNil, nilCon);
  }

  /**
   * Guarded evaluated-spine {@code GHC.Internal.List.$wspan} fast path for the canonical
   * {@code isDigit} predicate (Wave 28E Stage-3A): splits at most 64 already-evaluated
   * digit cells, publishing the unboxed pair in {@code f.r[0]} (prefix) and {@code
   * f.r[1]} (suffix, the original miss cell itself — its tail is never touched).
   *
   * <p>The polymorphic {@code $wspan} worker never scrutinizes {@code Char}, so a
   * module doc may carry no {@code C#} entry and generated code passes null for {@code
   * infoChar}. That null is resolved here against the link-published canonical
   * descriptor ({@link ListOps#canonicalCharInfo}) before delegating: identity-equal to
   * every genuine {@code C#} box of the same link, fail-closed to {@link
   * ListOps#NO_PROGRESS} when {@code C#} was never linked. An explicitly passed
   * descriptor is authoritative and used as-is. See {@link ListOps} for the exact
   * laziness, fuel, and safe-point contract.
   */
  public static int wspanEvaluated(Fiber f, Object pred, Object xs,
      Info infoCons, Info infoNil, Object nilCon, Info infoChar) {
    return ListOps.wspanEvaluated(f, pred, xs, infoCons, infoNil, nilCon,
        resolveCharInfoCached(infoChar));
  }

  /**
   * Guarded evaluated-spine {@code GHC.Internal.Base.eqString} fast path (Wave 34G
   * {@code json-parse-render}): lockstep {@code [Char]} comparison over {@code C#}
   * word payloads, zero allocation.
   *
   * <p>Like {@link #wspanEvaluated}, generated code passes null for {@code infoChar}
   * when the owning doc carries no {@code C#} entry; the null resolves here
   * against the link-published canonical descriptor ({@link
   * ListOps#canonicalCharInfo}), fail-closed to {@link ListOps#NO_PROGRESS} when
   * {@code C#} was never linked. An explicitly passed descriptor is authoritative
   * and used as-is.
   *
   * <p>Same calling convention as {@link #wspanEvaluated}: generated code calls
   * this from the {@code eqString} preamble, the loop lives in {@link ListOps}.
   * Returns {@link ListOps#DONE} with the canonical boolean in {@code f.r[0]}, {@link
   * ListOps#ADVANCED} with the remaining suffix pair in {@code f.r[0]} (xs) and
   * {@code f.r[1]} (ys), or {@link ListOps#NO_PROGRESS} with registers untouched.
   */
  public static int eqStringEvaluated(Fiber f, Object xs, Object ys,
      Info infoCons, Info infoNil, Object nilCon,
      Object trueCon, Object falseCon, Info infoChar) {
    return ListOps.eqStringEvaluated(f, xs, ys, infoCons, infoNil, nilCon,
        trueCon, falseCon, resolveCharInfoCached(infoChar));
  }

  /**
   * Guarded evaluated-spine {@code GHC.Internal.List.reverse} fast path (Wave 34G
   * {@code json-parse-render}): reverse at most 256 already-evaluated {@code (:)}
   * cells, heads shared by reference.
   *
   * <p>Same calling convention as {@link #appendEvaluated}: generated code calls
   * this from the {@code reverse} preamble, the loop lives in {@link ListOps}.
   * Returns {@link ListOps#DONE} with the reversed spine in {@code f.r[0]}, or
   * {@link ListOps#NO_PROGRESS} with registers untouched.
   */
  public static int reverseEvaluated(Fiber f, Object xs,
      Info infoCons, Info infoNil, Object nilCon) {
    return ListOps.reverseEvaluated(f, xs, infoCons, infoNil, nilCon);
  }

  /**
   * Guarded evaluated-spine {@code GHC.Internal.List.reverse1} worker fast path
   * (Wave 34G): {@code reverse1 xs acc} with the accumulator shared as the tail.
   *
   * <p>Same calling convention as {@link #reverseEvaluated}: generated code calls
   * this from the {@code reverse1} preamble, the loop lives in {@link ListOps}.
   * Returns {@link ListOps#DONE} with the reversed spine in {@code f.r[0]}, or
   * {@link ListOps#NO_PROGRESS} with registers untouched.
   */
  public static int reverse1Evaluated(Fiber f, Object xs, Object acc,
      Info infoCons, Info infoNil, Object nilCon) {
    return ListOps.reverse1Evaluated(f, xs, acc, infoCons, infoNil, nilCon);
  }

  /**
   * Streaming full-spine reversal for the Wave 34Q TMC finish helper
   * ({@code tmc_finish_rev_<N>}): reverse up to {@link
   * ListOps#MAX_FULL_REVERSE_SPINE} already-evaluated {@code (:)} cells with
   * zero scratch arrays, heads shared by reference.
   *
   * <p>Same calling convention as {@link #reverseEvaluated}: generated code
   * calls this from the finish-helper preamble, the loop lives in {@link
   * ListOps}. Declines (fail-closed, registers untouched) on thunks,
   * descriptor mismatches, over-long spines, safepoint polls, and empty fuel;
   * clamps (rather than refuses) fuel on success. Returns {@link
   * ListOps#DONE} with the reversed spine in {@code f.r[0]}.
   */
  public static int reverseFullEvaluated(Fiber f, Object xs,
      Info infoCons, Info infoNil, Object nilCon) {
    if (w34qDisabled()) {
      return ListOps.NO_PROGRESS;
    }
    return ListOps.reverseFullEvaluated(f, xs, infoCons, infoNil, nilCon);
  }

  /**
   * Wave 34Q-TmcR2 single-cell prepend for the result-wrapped-TMC worker
   * (the pass-minted {@code tmc_cons_<N>} helper): allocates one private
   * {@link Con.TmcR2} cell with {@code head} in {@code r0} and the
   * worker-private spine in {@code r1}.
   *
   * <p>Same calling convention as {@link #reverseEvaluated}: generated code
   * calls this from the cons-helper preamble, the cell lives in {@link
   * ListOps}. Refuses (fail-closed, registers untouched) on nulls and under
   * {@code allocLimitEnabled}, so the helper's STG {@code h : t} body runs
   * the reference allocation; charges the cell post-hoc on success. Returns
   * {@link ListOps#DONE} with the new cell in {@code f.r[0]}.
   */
  public static int tmcConsPrepend(Fiber f, Object h, Object t, Info infoCons) {
    if (w34qDisabled()) {
      return ListOps.NO_PROGRESS;
    }
    return ListOps.tmcConsPrepend(f, h, t, infoCons);
  }

  /**
   * Wave 34Q-TmcR2 in-place flip for the result-wrapped-TMC finish helper
   * (the pass-minted {@code tmc_flip_rev_<N>} helper): flips a private
   * newest-first {@link Con.TmcR2} spine oldest-first in place with zero
   * allocation and a single publication fence.
   *
   * <p>Same calling convention as {@link #reverseEvaluated}: generated code
   * calls this from the flip-helper preamble, the loop lives in {@link
   * ListOps}. Declines (fail-closed, registers untouched) on thunks,
   * non-{@code TmcR2} cells, descriptor mismatches, over-long spines,
   * safepoint polls, and empty fuel, in which case the helper's STG {@code
   * reverse} body runs the reference reversal; clamps (rather than refuses)
   * fuel on success. Returns {@link ListOps#DONE} with the flipped spine in
   * {@code f.r[0]}.
   */
  public static int reverseTmcSpineInPlace(Fiber f, Object xs,
      Info infoCons, Info infoNil, Object nilCon) {
    if (w34qDisabled()) {
      return ListOps.NO_PROGRESS;
    }
    return ListOps.reverseTmcSpineInPlace(f, xs, infoCons, infoNil, nilCon);
  }

  /**
   * Wave 34T-TmcSlab finish for the result-wrapped-TMC worker: materializes a
   * worker-private {@link Con.TmcSlab} accumulator into a genuine {@link
   * Con.R2} spine.
   *
   * <p>Same calling convention as {@link #reverseTmcSpineInPlace}: generated
   * code calls this from the finish-helper preamble, the loop lives in the
   * package-private {@link ListOps}, which generated bytecode must never name
   * (route via {@link Con} or this class only). Unlike the Wave 34Q lanes,
   * this entry is intentionally not gated by {@code w34qDisabled()}: the
   * slab lane is total by construction (any length, no throttle), and a live
   * slab accumulator has no STG-readable fallback, so declining would strand
   * it. Returns {@link ListOps#DONE} with the materialized spine in {@code
   * f.r[0]}, or {@link ListOps#NO_PROGRESS} with registers untouched only
   * when the accumulator is not a slab. See {@link
   * ListOps#materializeTmcSlab} for the exact totality, charging, fuel, and
   * publication contract.
   */
  public static int materializeTmcSlab(Fiber f, Object acc,
      Info infoCons, Info infoNil, Object nilCon) {
    return ListOps.materializeTmcSlab(f, acc, infoCons, infoNil, nilCon);
  }

  /**
   * Guarded evaluated-spine {@code GHC.Internal.List.$wunsafeTake} fast path (Wave
   * 34G {@code json-parse-render}): copy the {@code Int#} prefix of at most 64
   * already-evaluated {@code (:)} cells ({@code n <= 0} publishes {@code []} without
   * inspecting the spine).
   *
   * <p>Same calling convention as {@link #appendEvaluated}: generated code calls
   * this from the {@code $wunsafeTake} preamble, the loop lives in {@link ListOps}.
   * Returns {@link ListOps#DONE} with the taken prefix in {@code f.r[0]}, or {@link
   * ListOps#NO_PROGRESS} with registers untouched.
   */
  public static int unsafeTakeEvaluated(Fiber f, long n, Object xs,
      Info infoCons, Info infoNil, Object nilCon) {
    return ListOps.unsafeTakeEvaluated(f, n, xs, infoCons, infoNil, nilCon);
  }

  /**
   * Guarded evaluated-spine separator join (Wave 34Q {@code json-parse-render}):
   * the denotation of {@code intercalate sep (acc : xs)} for right-nested
   * {@code acc ++ (sep ++ join xs)} closures, computed without entering anything.
   *
   * <p>The only allowlisted RTS entry for this loop (the loop itself lives in
   * the package-private {@link ListOps}, which generated bytecode must never
   * name). Like {@link #wspanEvaluated}, a null {@code infoChar} resolves
   * against the link-canonical {@code C#} descriptor, fail-closed when {@code
   * C#} was never linked. Returns {@link ListOps#DONE} with the joined list in
   * {@code f.r[0]}, or {@link ListOps#NO_PROGRESS} with registers untouched.
   * See {@link ListOps#joinSepEvaluated} for the exact laziness, fuel, and
   * safe-point contract.
   */
  public static int joinSepEvaluated(Fiber f, Object acc, Object xs, String sep,
      Info infoCons, Info infoNil, Object nilCon, Info infoChar) {
    if (w34qDisabled()) {
      return ListOps.NO_PROGRESS;
    }
    // Wave 34AO: resolve the canonical C# descriptor once here (cached) so the
    // hot commas/intercalate lane skips ListOps' per-call link lookup too.
    // Passing the canonical descriptor explicitly is exactly what the
    // ListOps fallback would resolve to; a null miss still delegates so the
    // lane refuses fail-closed inside ListOps with registers untouched.
    Info resolved = resolveCharInfoCached(infoChar);
    if (resolved == null) {
      return ListOps.NO_PROGRESS;
    }
    return ListOps.joinSepEvaluated(f, acc, xs, sep, infoCons, infoNil, nilCon, resolved);
  }

  /**
   * Guarded evaluated-operand {@code Data.ByteString.index} read (Wave 34Q
   * {@code bytestring-builder-binary}): with both operands already evaluated,
   * reads one byte through {@link ByteStringOps#tryIndexByte} and returns the
   * {@code W8#} box. Anything else (thunks, descriptor mismatches, negative or
   * out-of-range indexes) declines with {@code NO_PROGRESS} so the ordinary
   * STG body evaluates thunks and raises the exact reference bounds error.
   *
   * <p>The only allowlisted RTS entry for this loop (the loop itself lives in
   * the package-private {@link ByteStringOps}, which generated bytecode must
   * never name). Returns {@code DONE} (2) with the boxed byte in {@code f.r[0]},
   * or {@code NO_PROGRESS} (0) with registers untouched.
   */
  public static int byteStringIndexEvaluated(Fiber f, Object bs, Object idxBox,
      Info bsInfo, Info fptrInfo, Info w8Info, boolean unpackedBs) {
    if (w34qDisabled()) {
      return ByteStringOps.NO_PROGRESS;
    }
    return ByteStringOps.tryIndexByte(f, bs, idxBox, bsInfo, fptrInfo, w8Info, unpackedBs);
  }

  /**
   * Wave 34Q fast-path kill switch: {@code -Dghcjvm.w34q.disable=true}
   * declines every Wave 34Q {@link ThreadObserveOps} entry with {@code
   * NO_PROGRESS} so the ordinary STG body runs, making the disabled
   * pipeline exactly the pre-W34Q behavior for A/B comparison.
   *
   * <p>Wave 34AO: cached at class init (the flag is a launch-time
   * {@code -D} for A/B runs) instead of a synchronized {@code
   * System.getProperty} table lookup plus case-insensitive compare on
   * every {@code joinSep}/{@code reverseFull}/TMC/index call; the hot path
   * keeps a single cached-field read. Checks toggle the in-process flag
   * via {@link #refreshW34qDisabledForTests} (mirroring {@code
   * Fiber.refreshReleaseBoundedTailFlag}) with zero hot-path cost.
   */
  private static volatile boolean w34qDisabledFlag =
      "true".equalsIgnoreCase(System.getProperty("ghcjvm.w34q.disable", "false"));

  /** Re-syncs the Wave 34Q kill switch from system properties (test hook). */
  public static void refreshW34qDisabledForTests() {
    w34qDisabledFlag =
        "true".equalsIgnoreCase(System.getProperty("ghcjvm.w34q.disable", "false"));
  }

  private static boolean w34qDisabled() {
    return w34qDisabledFlag;
  }

  /**
   * Wave 34AO: link-canonical {@code C#} descriptor lookup via {@link
   * ListOps#canonicalCharInfo()}, backed by a single volatile field updated
   * by {@link LinkerCondyBootstrap#publishInfo} (so sequential links and
   * {@code resetForTest()} stay automatically consistent without any
   * {@code ConcurrentHashMap} lookup on the hot path).
   */
  private static Info resolveCharInfoCached(Info explicit) {
    return explicit != null ? explicit : ListOps.canonicalCharInfo();
  }

  /**
   * Guarded evaluated-spine {@code GHC.Internal.List.$w!!} fast path
   * (Wave 34A): index an already-evaluated {@code (:)} spine by a
   * non-negative {@code Int#} offset, answering the element in WHNF.
   * The only allowlisted RTS entry for this loop; the loop itself lives
   * in the package-private {@link ListOps}. Returns the WHNF element,
   * or null on any refusal (abort flag set: transient thunk-peek, eager
   * STG raises exactly, or cooperative yield). See {@link
   * ListOps#indexEvaluatedDirect} for the exact laziness, fuel, and
   * safe-point contract.
   */
  public static Object listIndexDirect(Fiber f, Object xs, long idx) {
    return ListOps.indexEvaluatedDirect(f, xs, idx);
  }

  /**
   * Guarded evaluated-spine character-escape sink fast path (Wave 34P {@code
   * json-parse-render}): map an already-evaluated {@code [Char]} spine
   * through the {@code EscapeSpec} rule table, sharing {@code tail} by
   * reference.
   *
   * <p>The only allowlisted RTS entry for this loop (the loop itself lives
   * in the package-private {@link ListOps}, which generated bytecode must
   * never name). Like {@link #wspanEvaluated}, a null {@code infoChar}
   * resolves against the link-canonical {@code C#} descriptor, fail-closed
   * when {@code C#} was never linked. Returns {@link ListOps#DONE} with the
   * escaped list in {@code f.r[0]}, or {@link ListOps#NO_PROGRESS} with
   * registers untouched. See {@link ListOps#charEscapeSinkEvaluated} for
   * the exact laziness, fuel, and safe-point contract.
   */
  public static int charEscapeSinkEvaluated(Fiber f, Object xs, Object tail, String spec,
      Info infoCons, Info infoNil, Object nilCon, Info infoChar) {
    return ListOps.charEscapeSinkEvaluated(f, xs, tail, spec, infoCons, infoNil, nilCon,
        resolveCharInfoCached(infoChar));
  }

  /**
   * Guarded evaluated-spine substring prefix-replace fast path (Wave 34P
   * {@code json-parse-render}): greedy non-overlapping replacement over an
   * already-evaluated {@code [Char]} spine with immutable suffix sharing.
   *
   * <p>The only allowlisted RTS entry for this loop (the loop itself lives
   * in the package-private {@link ListOps}, which generated bytecode must
   * never name). Null-{@code infoChar} handling mirrors {@link
   * #charEscapeSinkEvaluated}. Returns {@link ListOps#DONE} with the
   * replaced list in {@code f.r[0]}, or {@link ListOps#NO_PROGRESS} with
   * registers untouched. See {@link ListOps#replacePrefixEvaluated} for the
   * exact laziness, fuel, and safe-point contract.
   */
  public static int replacePrefixEvaluated(Fiber f, long len, Object needle,
      Object replacement, Object ds,
      Info infoCons, Info infoNil, Object nilCon, Info infoChar) {
    return ListOps.replacePrefixEvaluated(f, len, needle, replacement, ds,
        infoCons, infoNil, nilCon, resolveCharInfoCached(infoChar));
  }
}
