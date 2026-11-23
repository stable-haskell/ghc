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

  /**
   * Atomic compare-and-exchange (casMutVar#). Returns the previous cell value.
   * Caller maps {@code prev == expect} to GHC success flag {@code 0#}, else {@code 1#}.
   *
   * <p>XS-OD-4: the comparison sees through link holders via {@link Thunk#derefLinkHolder}, so a cell holding
   * {@code tail xs} matches an expected {@code xs}, like native. Stored and returned values stay raw (never
   * rewritten): only the match is transparent. Ordering: an acquire read decides the match, then a volatile
   * compare-and-exchange against the read value commits the swap; a lost race retries. Linearizes at the winning
   * exchange (or at the read that observes a mismatch); lock-free.
   */
  public Object compareAndExchange(Object expect, Object update) {
    Object exp = Thunk.derefLinkHolder(expect);
    for (;;) {
      Object cur = VALUE.getAcquire(this);
      if (Thunk.derefLinkHolder(cur) != exp) {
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
   * volatile-commit linearization. Lock-free.
   */
  public int casStatus(Object expect, Object update) {
    Object exp = Thunk.derefLinkHolder(expect);
    for (;;) {
      Object cur = VALUE.getAcquire(this);
      if (Thunk.derefLinkHolder(cur) != exp) {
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
