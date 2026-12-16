// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;

/** Mutable cell (Goal 0011). Published by {@link VarHandle}, not a monitor. */
public final class MutVar {
  private static final VarHandle VALUE;

  static {
    try {
      VALUE = MethodHandles.lookup().findVarHandle(MutVar.class, "value", Object.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private Object value;

  public MutVar(Object initial) {
    this.value = initial;
  }

  public Object read() {
    return VALUE.getAcquire(this);
  }

  public void write(Object v) {
    VALUE.setRelease(this, v);
  }

  public boolean cas(Object expect, Object update) {
    return VALUE.compareAndSet(this, expect, update);
  }

  /*
   * Note [Raw-Identity CAS Fast Path]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link Thunk#derefLinkHolder} is a pure function of its input, so a raw
   * {@code cur == exp} hit already proves the holder-transparent match with
   * zero static calls: identical references dereference identically (the
   * same reasoning the {@code casMutVar#} emitter's Wave 29AE raw-identity
   * fast path applies one level up). Only a raw miss pays the resolve, and
   * only a resolved mismatch returns; the volatile compare-and-exchange
   * still commits every match, so the acquire-read/volatile-commit
   * linearization of INV-RTS-004 is unchanged. No verdict changes, no new
   * allocations, no new flags: the uncontended CAS drops from two link
   * resolves to the single mandatory one of the expectation.
   */

  /**
   * Atomic compare-and-exchange (casMutVar#). Returns the previous cell value.
   * Caller maps {@code prev == expect} to GHC success flag {@code 0#}, else {@code 1#}.
   *
   * <p>XS-OD-4: the comparison sees through link holders via {@link Thunk#derefLinkHolder}, so a cell holding
   * {@code tail xs} matches an expected {@code xs}, like native. Stored and returned values stay raw (never
   * rewritten): only the match is transparent. Ordering: an acquire read decides the match, then a volatile
   * compare-and-exchange against the read value commits the swap; a lost race retries. Linearizes at the winning
   * exchange (or at the read that observes a mismatch); lock-free. See Note
   * [Raw-Identity CAS Fast Path] for the per-spin resolve shape.
   */
  public Object compareAndExchange(Object expect, Object update) {
    Object exp = Thunk.derefLinkHolder(expect);
    for (;;) {
      Object cur = VALUE.getAcquire(this);
      // See Note [Raw-Identity CAS Fast Path].
      if (cur != exp && Thunk.derefLinkHolder(cur) != exp) {
        return cur;
      }
      Object witness = VALUE.compareAndExchange(this, cur, update);
      if (witness == cur) {
        return witness;
      }
    }
  }

  /**
   * Wave 29AE unboxed-status CAS: holder-transparent compare-and-exchange
   * (same XS-OD-4 match as {@link #compareAndExchange}) reporting only the
   * GHC success flag — {@code 0} swapped, {@code 1} no swap — as an unboxed
   * {@code int}. The previous cell value never escapes, so status-only
   * callers keep no witness reference alive and pay no return-value
   * allocation; the exchange itself is the same single inline
   * {@link VarHandle#compareAndExchange} with the same acquire-match /
   * volatile-commit linearization. Lock-free. See Note [Raw-Identity CAS
   * Fast Path] for the per-spin resolve shape.
   */
  public int casStatus(Object expect, Object update) {
    Object exp = Thunk.derefLinkHolder(expect);
    for (;;) {
      Object cur = VALUE.getAcquire(this);
      // See Note [Raw-Identity CAS Fast Path].
      if (cur != exp && Thunk.derefLinkHolder(cur) != exp) {
        return 1;
      }
      Object witness = VALUE.compareAndExchange(this, cur, update);
      if (witness == cur) {
        return 0;
      }
    }
  }

  /** Atomic swap (atomicSwapMutVar#). Returns the previous cell value. */
  public Object getAndSet(Object v) {
    return VALUE.getAndSet(this, v);
  }

  /**
   * Lazy atomic modify, raw {@code atomicModifyMutVar2#} shape: install a selector thunk for
   * {@code function old} and return the raw old value plus the shared application thunk.
   *
   * <p>Allocate/install only: never enters a closure, never evaluates {@code function}, and
   * touches no {@link Fiber}. Every attempt builds fresh, never-reused captures; only the CAS
   * winner is published, and published captures are never mutated. Uses raw {@link #cas}, never
   * {@link #compareAndExchange}, whose holder-transparent match could commit against a different
   * raw cell than the captured {@code old}.
   *
   * <p>W19-2 allocation audit: the result pair is allocated exactly once, on the
   * winning CAS only (a contended retry allocates just its two losing capture
   * thunks, which are semantically required to be fresh per attempt). The sole
   * in-tree caller ({@code MutVarFamily}'s {@code atomicModifyMutVar2#}
   * emitter) unpacks slots {@code [0]} and {@code [1]} immediately with no
   * intervening safe point, so no caller-side copy or scratch slot is needed.
   *
   * @return {@code {old, z}}: the raw previous cell contents and the shared application thunk
   *     ({@code z} is also the installed selector's argument).
   */
  public static Object[] modify2(MutVar mv, Object function) {
    for (;;) {
      Object old = mv.read();
      // Wave 29Y: flat R2/R1 captures — no long[]/Object[] allocation.
      Thunk z = Thunk.ofRef2(AtomicApply.APP_INFO, function, old);
      Thunk y = Thunk.ofRef1(AtomicSelectEnter.SEL_INFO, z);
      if (mv.cas(old, y)) {
        return new Object[] {old, z};
      }
    }
  }

  /**
   * Lazy atomic modify, raw {@code atomicModifyMutVar_#} shape: install the application thunk
   * itself and return the raw old value plus the shared new value.
   *
   * <p>Same allocate/install-only discipline as {@link #modify2}: fresh captures per attempt, no
   * post-publication mutation, no evaluation of {@code function}, raw {@link #cas} only.
   *
   * @return {@code {old, z}}: the raw previous cell contents and the installed application thunk.
   */
  public static Object[] modify(MutVar mv, Object function) {
    for (;;) {
      Object old = mv.read();
      // Wave 29Y: flat R2 capture — no long[]/Object[] allocation.
      Thunk z = Thunk.ofRef2(AtomicApply.APP_INFO, function, old);
      if (mv.cas(old, z)) {
        return new Object[] {old, z};
      }
    }
  }

  /**
   * Strict-atomic-modify install (Wave 34AX): the {@code atomicModifyIORef'} shape without the
   * lazy selector. Installs only the application thunk {@code z} itself (no {@code y} selector,
   * no result pair) with a single raw {@link #cas} and returns the raw old value plus the
   * shared new value for the caller to enter, force, and write back.
   *
   * <p>Single attempt: {@code null} on a lost CAS race means the caller must take the slow
   * path (which retries with fresh captures). Never enters a closure, never evaluates {@code
   * function}, never touches a {@link Fiber}: allocate/install only, exactly like {@link
   * #modify}. The strictness contract (the caller enters {@code z} immediately and forces
   * both pair fields) belongs to the {@code atomicModifyIORef'} worker the MutVarIntrinsic
   * gates; this helper only guarantees the install itself is atomic and allocation-minimal.
   *
   * <p>Uses raw {@link #cas}, never {@link #compareAndExchange}: the installed capture must
   * commit against the exact raw cell observed, never a holder-transparent match.
   *
   * @return {@code {old, z}}, or {@code null} when the CAS lost (caller falls back).
   */
  public static Object[] modifyStrictAttempt(MutVar mv, Object function) {
    Object old = mv.read();
    // Flat R2 capture — no long[]/Object[] allocation (Wave 29Y shape).
    Thunk z = Thunk.ofRef2(AtomicApply.APP_INFO, function, old);
    if (mv.cas(old, z)) {
      return new Object[] {old, z};
    }
    return null;
  }

  /**
   * Wave 34AX strict-modify entry for the gated {@code atomicModifyIORef'} worker shape:
   * {@code (STRef-con, function)} in the worker's registers. Unwraps the single-field {@code
   * STRef} to its {@link MutVar}, installs the application thunk with one {@link
   * #modifyStrictAttempt}, and enters it under the shared strict resume chain (which forces
   * both pair fields and CAS-writebacks the forced new value, preserving the exact post-state
   * of the lazy selector protocol). Any shape doubt — non-{@code Con} or wrong-info
   * reference, missing cell, lost CAS race, short reserves — answers {@link #STRICT_FALLBACK}
   * with registers untouched so the caller falls through to the unmodified worker body, which
   * reproduces every observable behavior exactly.
   *
   * <p>Never enters user code synchronously: entering the installed thunk suspends through the
   * dispatcher with all live Haskell state ({@code mv}, {@code z}, pair info) on the explicit
   * fiber stack, never in Java locals (INV-STACK-001..005).
   *
   * @return {@link Abi#ENTER} with {@code r[0]} holding the installed thunk and the resume
   *     chain pushed, or {@link #STRICT_FALLBACK} (caller falls through).
   */
  public static final int STRICT_FALLBACK = -1;

  public static int modifyStrictEnter(
      Fiber f, Object refCon, Object function, Info stRefInfo, Info pairInfo) {
    if (f == null || refCon == null || function == null || stRefInfo == null || pairInfo == null) {
      return STRICT_FALLBACK;
    }
    if (!(refCon instanceof Con rc) || rc.info != stRefInfo) {
      return STRICT_FALLBACK;
    }
    Object cell;
    if (rc instanceof Con.R1 r1) {
      cell = r1.r0;
    } else if (rc instanceof Con.ConN cn && cn.refCount() == 1) {
      cell = cn.r(0);
    } else {
      return STRICT_FALLBACK;
    }
    if (!(cell instanceof MutVar mv)) {
      return STRICT_FALLBACK;
    }
    // Reserve before the install CAS: a short reserve must answer
    // STRICT_FALLBACK with the cell and registers untouched (see the
    // contract above), never an installed thunk plus a stack-overflow raise.
    HsException priorRaised = f.raised;
    if (!f.reserve(0, 4)) {
      f.clearStackOverflowFault();
      f.raised = priorRaised;
      return STRICT_FALLBACK;
    }
    Object old = mv.read();
    Thunk z = Thunk.ofRef2(AtomicApply.APP_INFO, function, old);
    if (!mv.cas(old, z)) {
      return STRICT_FALLBACK;
    }
    // State for the resume chain rides the explicit fiber stack (below the pushed
    // continuations, so enters cannot clobber it): [mv, z, pairInfo] plus the frame.
    f.pushR(mv);
    f.pushR(z);
    f.pushR(pairInfo);
    f.pushContinuation(StrictResume.RESUME_Z);
    f.r[0] = z;
    return Abi.ENTER;
  }

  /**
   * Shared strict-modify resume chain (Wave 34AX). One {@link Code} with three {@link
   * Abi#RETURN_POINT} labels (zero-payload continuations like {@link AtomicSelectCont}):
   * <ol>
   *   <li>{@code Z} (label 0): the installed application thunk evaluated; {@code r[0]} holds
   *   the pair. Selects both fields (faulting closed on a malformed pair, exactly like the
   *   compiled case), CAS-writebacks the new value when already WHNF, otherwise enters it.
   *   <li>{@code NEW} (label 1): the new value forced; CAS-writebacks it over the installed
   *   thunk (skipped on a lost race — the winner's value stands, exactly like the contended
   *   lazy protocol), then enters the result value.
   *   <li>{@code RES} (label 2): the result value forced (self-resumes while it is still a
   *   thunk); stages it in {@code r[0]} and returns, completing the worker.
   * </ol>
   *
   * <p>The CAS-conditional writeback preserves the exact post-state of the lazy selector
   * protocol (the cell ends holding the forced new value, which is what any later reader
   * would evaluate the selector to) while skipping the selector thunk, the result pair
   * allocation, and the selector entry. Linearizes at the install CAS (or at the writeback
   * CAS when it wins); lock-free. A concurrent reader may observe the installed application
   * thunk instead of the lazy selector for the install-to-writeback window — both denote the
   * same value, the same accepted delta the {@code atomicModifyMutVar_#} install already
   * carries (INV-RTS-002 timing parity is covered by the Wave34AX contention checks).
   */
  public static final class StrictResume extends Code {
    private static final StrictResume CODE = new StrictResume();

    static final Info RESUME_Z =
        Info.block(CODE, 0, Abi.RETURN_POINT, "<mutvar-strict-z>", 0, 1, 0, 0);
    static final Info RESUME_NEW =
        Info.block(CODE, 1, Abi.RETURN_POINT, "<mutvar-strict-new>", 0, 1, 0, 0);
    static final Info RESUME_RES =
        Info.block(CODE, 2, Abi.RETURN_POINT, "<mutvar-strict-res>", 0, 1, 0, 0);

    private StrictResume() {}

    @Override
    public int run(int label, Fiber f) {
      // See Note [B3 Sched MVar Inline Budget] in {@link SparkPrimopOps}:
      // the unknown-label refusal concatenates its message out of line, so
      // this hot resume dispatch keeps zero `invokedynamic` concatenation.
      return switch (label) {
        case 0 -> runZ(f);
        case 1 -> runNew(f);
        case 2 -> runRes(f);
        default -> refuseLabelSlow(f, label);
      };
    }

    /**
     * Cold unknown-label refusal of {@link #run} (see Note above). Same
     * fault text as the inline shape.
     */
    private static int refuseLabelSlow(Fiber f, int label) {
      return f.fault("mutvar-strict: bad resume label " + label);
    }

    private static int runZ(Fiber f) {
      f.popR(); // RESUME_Z (continuations pop their own frame first)
      Object pair = f.takeR(0);
      Object pairInfo = f.popR();
      Object z = f.popR();
      Object mvObj = f.popR();
      if (!(pairInfo instanceof Info info)) {
        return f.fault("mutvar-strict: lost pair descriptor");
      }
      if (!(mvObj instanceof MutVar mv)) {
        return f.fault("mutvar-strict: lost cell");
      }
      if (!(pair instanceof Con pc) || pc.info != info) {
        return f.fault("mutvar-strict: application did not evaluate to a pair");
      }
      Object newV;
      Object resV;
      if (pc instanceof Con.R2 r2) {
        newV = r2.r0;
        resV = r2.r1;
      } else if (pc instanceof Con.ConN cn && cn.refCount() == 2) {
        newV = cn.r(0);
        resV = cn.r(1);
      } else {
        return f.fault("mutvar-strict: pair has no two reference fields");
      }
      Object forced = whnfOrNull(newV);
      if (forced != null) {
        // New value already WHNF: writeback over the installed thunk when uncontended,
        // then force the result value under the shared result resume.
        mv.cas(z, forced);
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushContinuation(RESUME_RES);
        f.r[0] = resV;
        return Abi.ENTER;
      }
      if (!f.reserve(0, 5)) {
        return f.reserveFailed();
      }
      f.pushR(mv);
      f.pushR(z);
      f.pushR(resV);
      f.pushR(pairInfo);
      f.pushContinuation(RESUME_NEW);
      f.r[0] = newV;
      return Abi.ENTER;
    }

    private static int runNew(Fiber f) {
      f.popR(); // RESUME_NEW (continuations pop their own frame first)
      Object forcedNew = f.takeR(0);
      f.popR(); // pair descriptor (no longer needed; the pair was already selected)
      Object resV = f.popR();
      Object z = f.popR();
      Object mvObj = f.popR();
      if (!(mvObj instanceof MutVar mv)) {
        return f.fault("mutvar-strict: lost cell");
      }
      // Conditional writeback: only when this attempt still owns the cell. A lost race
      // leaves the winner's value standing, exactly like the contended lazy protocol.
      mv.cas(z, forcedNew);
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushContinuation(RESUME_RES);
      f.r[0] = resV;
      return Abi.ENTER;
    }

    private static int runRes(Fiber f) {
      f.popR(); // RESUME_RES (continuations pop their own frame first; self-resumes re-push)
      Object res = f.takeR(0);
      Object forced = whnfOrNull(res);
      if (forced != null) {
        // Already WHNF (constructors, functions, and evaluated thunks all ride through):
        // stage the value and complete the worker.
        f.r[0] = forced;
        return Abi.RETURN;
      }
      if (!(res instanceof Thunk)) {
        return f.fault("mutvar-strict: result is not a heap object");
      }
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushContinuation(RESUME_RES);
      f.r[0] = res;
      return Abi.ENTER;
    }

    /**
     * Single-acquire WHNF peek: evaluated thunks resolve to their payload ({@code null} while
     * unevaluated), every other value rides through unchanged (functions and constructors are
     * already values). Mirrors the force-direct fast lane in generated code.
     */
    private static Object whnfOrNull(Object v) {
      if (v instanceof Thunk t) {
        return t.unwrapWhnfOrNull();
      }
      return v;
    }

    @Override
    public Info info(int label) {
      return switch (label) {
        case 0 -> RESUME_Z;
        case 1 -> RESUME_NEW;
        case 2 -> RESUME_RES;
        default -> null;
      };
    }
  }

  /**
   * Application body for the {@code z} thunk ({@code function} in {@code r[0]}, {@code old} in
   * {@code r[1]}). Applies through {@link Apply#applyRef} and returns the dispatcher status;
   * never invokes user code directly, never recurses on the Java stack, takes no monitor.
   */
  public static final class AtomicApply extends Code {
    private static final AtomicApply CODE = new AtomicApply();

    public static final Info APP_INFO = Info.block(CODE, 0, Abi.THUNK, "<atomic-apply>", 0, 2, 0, 0);

    private AtomicApply() {}

    @Override
    public int run(int label, Fiber f) {
      Object function = f.takeR(0);
      Object old = f.takeR(1);
      return Apply.applyRef(f, function, old);
    }

    @Override
    public Info info(int label) {
      return APP_INFO;
    }
  }

  /**
   * Selector entry for the {@code y} thunk ({@code z} in {@code r[0]}). Pushes the zero-payload
   * {@link AtomicSelectCont#SEL_CONT} frame and enters {@code z}; the outer UPDATE frame stays
   * below.
   */
  public static final class AtomicSelectEnter extends Code {
    private static final AtomicSelectEnter CODE = new AtomicSelectEnter();

    public static final Info SEL_INFO =
        Info.block(CODE, 0, Abi.THUNK, "<atomic-select>", 0, 1, 0, 0);

    private AtomicSelectEnter() {}

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      // Wave 29Y: SEL_CONT is unwind-normal, so the continuation fast path
      // skips the special-frame side-stack probe (no-op for normal frames).
      f.pushContinuation(AtomicSelectCont.SEL_CONT);
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return SEL_INFO;
    }
  }

  /**
   * Selector continuation: {@code r[0]} holds the evaluated record. Selects reference field 0
   * and tail-enters it (never returns the field to UPDATE directly: a lazy field must be entered
   * under the update, per native {@code stg_sel_0_upd}).
   */
  public static final class AtomicSelectCont extends Code {
    private static final AtomicSelectCont CODE = new AtomicSelectCont();

    public static final Info SEL_CONT =
        Info.block(CODE, 0, Abi.RETURN_POINT, "<atomic-select-cont>", 0, 1, 0, 0);

    private AtomicSelectCont() {}

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // SEL_CONT
      Object rec = f.r[0];
      Object field = selectRef0(rec);
      if (field == NO_FIELD) {
        return f.fault(
            "atomic selector expects a record with a lifted first field, got "
                + (rec == null ? "null" : rec.getClass().getName()));
      }
      clearRefsFrom1(f.r);
      f.r[0] = field;
      return Abi.ENTER;
    }

    /**
     * Sentinel for "not a selectable record". A private fresh object: no
     * record can ever carry it as field 0, so the comparison is exact.
     */
    private static final Object NO_FIELD = new Object();

    /**
     * Wave 29Y: cold outline of the field-0 megamorphic switch. The switch
     * stays semantically identical (same shapes, same {@code r(0)} read on
     * {@link Con.ConN}, {@link #NO_FIELD} for anything else) but lives
     * out-of-line so the hot {@link #run} stays well under C2's {@code
     * FreqInlineSize} and inlines at every selector site.
     */
    private static Object selectRef0(Object rec) {
      switch (rec) {
        case Con.R1 c -> {
          return c.r0;
        }
        case Con.R2 c -> {
          return c.r0;
        }
        case Con.W1R1 c -> {
          return c.r0;
        }
        case Con.R3 c -> {
          return c.r0;
        }
        case Con.R4 c -> {
          return c.r0;
        }
        case Con.W1R2 c -> {
          return c.r0;
        }
        case Con.W1R3 c -> {
          return c.r0;
        }
        case Con.W1R4 c -> {
          return c.r0;
        }
        case Con.W2R1 c -> {
          return c.r0;
        }
        case Con.W2R2 c -> {
          return c.r0;
        }
        case Con.W2R3 c -> {
          return c.r0;
        }
        case Con.W3R1 c -> {
          return c.r0;
        }
        case Con.R5 c -> {
          return c.r0;
        }
        case Con.R6 c -> {
          return c.r0;
        }
        case Con.R7 c -> {
          return c.r0;
        }
        case Con.R8 c -> {
          return c.r0;
        }
        case Con.ConN c -> {
          return c.r(0);
        }
        default -> {
          return NO_FIELD;
        }
      }
    }

    /**
     * Wave 29Y: guarded scrub of {@code refs[1..]}. The selector bank is
     * almost always already null above slot 0, so an 8-wide
     * non-short-circuiting presence scan skips fully-null chunks without
     * issuing reference writes (G1GC card-dirtying/SATB barriers fire only
     * on actual stores). Every non-null slot still becomes null — the exact
     * INV-HEAP-002 post-state — with zero writes on already-null slots.
     */
    static void clearRefsFrom1(Object[] refs) {
      int len = refs.length;
      int i = 1;
      for (; i < len - 7; i += 8) {
        if ((refs[i] != null)
            | (refs[i + 1] != null)
            | (refs[i + 2] != null)
            | (refs[i + 3] != null)
            | (refs[i + 4] != null)
            | (refs[i + 5] != null)
            | (refs[i + 6] != null)
            | (refs[i + 7] != null)) {
          clearChunk8(refs, i);
        }
      }
      for (; i < len; i++) {
        if (refs[i] != null) {
          refs[i] = null;
        }
      }
    }

    /** Cold scrub of one 8-slot chunk known to hold a non-null entry. */
    private static void clearChunk8(Object[] refs, int i) {
      refs[i] = null;
      refs[i + 1] = null;
      refs[i + 2] = null;
      refs[i + 3] = null;
      refs[i + 4] = null;
      refs[i + 5] = null;
      refs[i + 6] = null;
      refs[i + 7] = null;
    }

    @Override
    public Info info(int label) {
      return SEL_CONT;
    }
  }
}
