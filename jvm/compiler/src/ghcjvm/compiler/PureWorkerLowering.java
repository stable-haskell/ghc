// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Con;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.HashSet;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Predicate;

/**
 * W14-3: shadow-slot lazy frames + {@code $pure} unboxed workers.
 *
 * <p>Two analyses over same-module top-level {@code FUNCTION} closures:
 *
 * <ul>
 *   <li>{@code pureStack}: the body can never park ({@code Abi.BLOCK}),
 *   capture the stack ({@code control0#}, prompt, {@code StackClone}), or
 *   trigger a heap trace ({@code performGC}/{@code Weak}). Only synchronous,
 *   non-suspending operations: word arithmetic/comparison, {@code case} on
 *   words or provably-evaluated constructors, constructor allocation, local
 *   lets, and calls to pure-stack peers. A call to anything else (imports,
 *   thunks, unknown functions, PAP construction, denylisted primops, division
 *   that could raise {@code divZero}, forcing a possibly-unevaluated lifted
 *   scrutinee) clears the bit. Computed as a monotone fixpoint so mutual
 *   recursion is handled (a cycle is pure exactly when every member's
 *   non-call operations are pure).</li>
 *   <li>{@code leaf}: {@code pureStack} plus zero {@code App} calls
 *   (variable references do not count). A leaf pushes no explicit frame on
 *   any path: it makes no calls, so it never reserves, never yields through
 *   a nested frame, and never raises through one either. Therefore a caller
 *   may keep its frame lazy (shadow slots) across a leaf call: at most one
 *   frame — the caller's own — can materialize per
 *   dispatcher-to-dispatcher cascade, so the bottom-to-top {@code
 *   INV-STACK-001..005} layout is order-correct by construction. Recursive
 *   callees keep the eager {@code $direct} path (a multi-level lazy unwind
 *   would invert frame order without pointer-advance access to {@code
 *   Fiber.wsp}/{@code Fiber.rsp}, which live in W14-2-owned {@code Fiber};
 *   see the shadow-call-site emission notes in {@code Codegen}).</li>
 * </ul>
 *
 * <p>{@code $pure} unboxed workers are emitted for leaves whose signature
 * fits the raw convention: at most 8 single-rep formals of kind {@code INT,
 * WORD, INT64, WORD64, CHAR, DOUBLE, FLOAT, LIFTED, UNLIFTED, ADDR}
 * (w283-s4a: ADDR on the Object ref lane; w278: plus
 * the narrow {@code INT8/16/32}, {@code WORD8/16/32} lanes, canonical on
 * the long lane with sized-primop re-narrowing) and exactly
 * one single-rep result of a word kind (returned as {@code long}), a
 * {@code DOUBLE}/{@code FLOAT} kind (returned native as {@code double} /
 * {@code float}; the call-site shim converts back to raw {@code long} bits
 * once), or {@code LIFTED}/{@code UNLIFTED} (returned as {@code Object}).
 * The worker takes unboxed JVM arguments, performs no {@code f.w}/{@code
 * f.r} traffic, touches no explicit stack, and consumes no fuel itself
 * (bounded straight-line code needs no safe point; the caller's {@code
 * tryEnterDirect} grant accounts the call).
 *
 * <p>W16-5a adds depth-bounded {@code $pureRec} workers for self/mutually
 * recursive pure scalar SCCs ({@code tak}, {@code fib}, {@code ack},
 * {@code even}/{@code odd}). A raw {@code long}/{@code Object} return has
 * no status channel, so the worker takes two extra parameters — an explicit
 * {@code int depth} countdown and a shared {@code int[2]} cell
 * ({@code [abort, totalSteps]}) — and every bailout (depth exhaustion, fuel
 * quantum with a pending async/yield/multi-capability gate, or the total
 * step cap) sets the abort flag and returns a dummy value. The root
 * callsite checks the flag and runs the normal explicit-stack path, so the
 * Java call stack never grows beyond {@code MAX_PURE_DEPTH} frames and
 * {@code StackOverflowError} never implements Haskell stack overflow
 * (INV-STACK-001/004/005). Self-tail calls loop in constant Java stack;
 * mutual-tail calls pass {@code depth - 1}; non-tail calls pass
 * {@code depth - 1} plus the shared abort cell. Only SCCs with a caller
 * outside the SCC get workers (an SCC called only from itself keeps the
 * eager {@code $direct} path, which keeps uncalled leaves and
 * self-contained recursion modules byte-identical).
 */
final class PureWorkerLowering {
  private PureWorkerLowering() {}

  /**
   * B3: cold refusal builders, out of the hot emit paths. Every helper
   * returns the byte-identical {@link Codegen.Failure} message the inline
   * shape built, so only hot-method size changes (C2 inline budget), never
   * refusal text or fail-closed behavior.
   */
  private static Codegen.Failure refuseNotInScope(String kind, Object id) {
    return new Codegen.Failure("pure worker: " + kind + " " + id + " is not in scope");
  }

  /** B3: cold literal-detail refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseLit(String mid, Object v) {
    return new Codegen.Failure("pure worker: " + mid + " " + v);
  }

  /** B3: cold missing-worker refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseNoWorker(String flavor, Object fun) {
    return new Codegen.Failure("pure worker: callee has no " + flavor + " worker: " + fun);
  }

  /** B3: cold detail refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseDetail(String mid, Object v) {
    return new Codegen.Failure("pure worker: " + mid + " " + v);
  }

  /** B3: cold bad-primop refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseBadPrimop(String name) {
    return new Codegen.Failure("pure worker: bad primop " + name);
  }

  /** B3: cold bad-division refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseBadDivision(String name) {
    return new Codegen.Failure("pure worker: bad division primop " + name);
  }

  /** B3: cold bad-word-bit refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseBadWordBit(String name) {
    return new Codegen.Failure("pure worker: bad word-bit operator " + name);
  }

  /**
   * W16-5a bound: maximum Java-frame nesting of one {@code $pureRec}
   * speculation. Non-tail and mutual-tail calls pass {@code depth - 1} and
   * bail out at zero, so the worker's own frames stay bounded while the
   * explicit-stack fallback handles deeper recursion exactly.
   */
  static final int MAX_PURE_DEPTH = 64;

  /**
   * W16-5a bound: steps between fuel/async/capability polls inside a {@code
   * $pureRec} worker. Every recursive call and self-tail loop-back
   * decrements {@code f.fuel}; at zero the worker polls the abort gates and
   * either replenishes a fresh quantum or bails out to the explicit stack.
   */
  static final int PURE_QUANTUM = 4096;

  /**
   * W16-5a bound: total replenished {@code $pureRec} steps per root call
   * (tracked in the shared abort cell). A divergent worker still diverges,
   * but only after bounded speculation; async delivery stays prompt because
   * every quantum boundary polls the gates.
   */
  static final int PURE_MAX_STEPS = 1 << 26;

  /**
   * W16-5a bound: minimum {@code f.fuel} for entering a {@code $pureRec}
   * worker at a root callsite. A nearly-drained fiber is due a dispatcher
   * turn, so the callsite takes the eager path instead of speculating.
   */
  static final int PURE_MIN_FUEL = 64;

  /**
   * W16-5a figure: explicit-stack headroom (word and reference slots each)
   * a {@code $pureRec} abort unwind may need. No probe is emitted for it
   * (see the {@code pureRecCall} notes): {@code Fiber.reserve} pollutes
   * {@code raised}/{@code fault} on failure with no Loader-clean clear, so
   * the callsite enters freely and the eager fallback's own reserves raise
   * the exact Haskell overflow on a genuinely small {@code -K} limit
   * (INV-STACK-005).
   */
  static final int PURE_HEADROOM = 512;

  /**
   * w279-s2b bound: maximum acyclic nested-helper chain length admitted as
   * {@code $pureRec} without a cycle (wrapper -> wrapper -> ... -> leaf).
   * Fellow acyclic calls pass {@code depth - 1} exactly like mutual-tail
   * calls, so Java frames stay bounded by {@link #MAX_PURE_DEPTH} regardless
   * (INV-STACK-004); the cap only bounds emitted worker count per chain.
   * Cyclic SCC admission is unchanged and does not consume this budget.
   */
  static final int MAX_ACYCLIC_PURE_CHAIN = 8;

  /*
   * W21-5 binary-call guard amortization (graduate, committed on): one
   * dominance-proven depth check is shared across sibling recursive calls
   * on the same straight-line spine (see {@code Emitter#depthCheck}).
   */

  /**
   * W31: strip-mine inner-tile trip count. A tile runs exactly {@code
   * SIMD_TILE} loop iterations with fuel charged once at tile entry, so the
   * inner loop is a textbook C2 {@code CountedLoopNode} ({@code int} IV from
   * 0 to 1024 with {@code iinc}) that C2 {@code SuperWord} and Graal lower
   * to 128-bit ARM64 NEON / 256-512-bit AVX vector instructions.
   */
  static final int SIMD_TILE = 1024;

  /*
   * W31: leaf self-tail activation-local fuel countdown (committed default).
   * Every self-tail backedge caches one quantum in an int JVM local:
   * the hot backedge pays iinc/iload/ifgt with zero heap traffic, and the
   * four abort gates are polled only at quantum exhaustion.
   */

  /** W31: number of workers strip-mined into {@code 1024}-iteration tiles. */
  private static final java.util.concurrent.atomic.AtomicLong TILED_LOOPS =
      new java.util.concurrent.atomic.AtomicLong();

  /** W31: tiled {@code $pureRec} worker count (additive codegen stat). */
  static long tiledLoopCount() {
    return TILED_LOOPS.get();
  }

  /** W31: reset the tiled-worker counter (test harnesses only). */
  static void resetTiledLoopCount() {
    TILED_LOOPS.set(0);
  }

  /*
   * W21-5 loop-invariant shuffle elision in {@code $pureRec} self-tail
   * loop-backs (graduate, committed on): the copy through a temporary is
   * skipped for loop-invariant parameters (actual and formal already name
   * the same JVM local, e.g. a dictionary/function reference threaded
   * unchanged as {@code go dict ... -> go dict ...}).
   */

  /**
   * W21-5: loop-invariant reference formals of a self-recursive closure
   * body: ref-lane formals passed unchanged (the same variable) at every
   * self-call site. Word-only state may change arbitrarily; a ref formal
   * that is ever passed a different value, dropped, or arity-mismatched is
   * not invariant. Mutual recursion is deliberately unclaimed (fail-closed:
   * cross-function formal identity needs value-flow the JSTG subset here
   * does not carry). Used by tests to pin the admission contract
   * (invariant dictionaries stay live in the caller's JVM frame and on the
   * explicit stack across slow-path bounces, INV-STACK-003); the emitter
   * itself elides per-site identity moves in {@code Emitter#callTail}.
   *
   * @param cl the worker candidate body
   * @param selfKey the closure's own identity key (only self-call sites count)
   * @return formal keys of ref lane that are invariant at every self-call site
   */
  static Set<String> loopInvariantRefParams(Closure cl, String selfKey) {
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    Set<String> out = new HashSet<>(cl.args().size());
    for (Binder b : cl.args()) {
      if (b.reps() != null && b.reps().size() == 1 && !b.reps().get(0).isVoid()
          && b.reps().get(0).isRef()) {
        out.add(b.id().key());
      }
    }
    collectInvariantCalls(cl.body(), cl, selfKey, out);
    return out;
  }

  private static void collectInvariantCalls(
      Expr e, Closure cl, String selfKey, Set<String> invariant) {
    if (invariant.isEmpty()) {
      return;
    }
    if (e instanceof App app) {
      if (app.fun().key().equals(selfKey)) {
        List<Binder> formals = cl.args();
        if (app.args().size() != formals.size()) {
          invariant.clear();
          return;
        }
        for (int i = 0; i < formals.size(); i++) {
          Binder f = formals.get(i);
          if (!invariant.contains(f.id().key())) {
            continue;
          }
          Arg a = app.args().get(i);
          if (!(a instanceof VarArg va) || !va.id().key().equals(f.id().key())) {
            invariant.remove(f.id().key());
          }
        }
      }
      return;
    }
    if (e instanceof LetE l) {
      for (var b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          collectInvariantCalls(c.body(), cl, selfKey, invariant);
        }
      }
      collectInvariantCalls(l.body(), cl, selfKey, invariant);
      return;
    }
    if (e instanceof CaseE c) {
      collectInvariantCalls(c.scrut(), cl, selfKey, invariant);
      for (Alt a : c.alts()) {
        collectInvariantCalls(a.rhs(), cl, selfKey, invariant);
      }
      return;
    }
    if (e instanceof TickE t) {
      collectInvariantCalls(t.body(), cl, selfKey, invariant);
    }
  }

  /**
   * Verdict for one same-module top-level {@code FUNCTION} closure.
   * {@code pureGuarded} (W20-4) marks a leaf whose body holds a guarded
   * division or other abort-capable primop: its {@code $pure} worker takes
   * a trailing {@code int[1]} abort cell and its root callsite runs the
   * eager path when the flag is set (the same bailout contract as {@code
   * $pureRec}, which carries its own cell).
   */
  record Verdict(boolean pureStack, boolean leaf, boolean pureSig, boolean wordResult,
      boolean pureRec, boolean pureGuarded, List<Rep> multi) {
    static final Verdict NONE = new Verdict(false, false, false, false, false, false, null);

    /**
     * W23: true for an acyclic multi-result leaf (dedicated {@code $unboxed}
     * sibling). A multi verdict never sets {@code pureSig} (that describes
     * the single-lane raw convention); recursive multi members reuse {@code
     * pureRec} (a {@code $pureRec} worker with a carrier return).
     */
    boolean unboxed() {
      return multi != null && !pureRec;
    }
  }

  /**
   * Machine-word kinds admitted as {@code $pure} lanes and {@code OpE}
   * operands. Only these two carry inline arithmetic/comparison; the opaque
   * 64-bit kinds below pass through (identity, case dispatch, constructor
   * fields) but never appear in a primop.
   */
  private static boolean isWordKind(Rep.Kind k) {
    return k == Rep.Kind.INT || k == Rep.Kind.WORD;
  }

  /** Opaque word kinds admitted as {@code $pure} formals/results (no operations). */
  private static boolean isOpaqueWordKind(Rep.Kind k) {
    return k == Rep.Kind.INT64 || k == Rep.Kind.WORD64;
  }

  /**
   * w278: narrow word kinds admitted on the canonical long lane (Int8/16/32
   * sign-extended, Word8/16/32 zero-extended, exactly as {@code Primops}
   * canonical forms). Sized primop sites re-narrow their result, so a
   * narrow formal/result value on a worker lane is always canonical.
   */
  private static boolean isNarrowWordKind(Rep.Kind k) {
    return switch (k) {
      case INT8, INT16, INT32, WORD8, WORD16, WORD32 -> true;
      default -> false;
    };
  }

  /** w278: significant bits of a narrow word kind (64 for wide kinds). */
  private static int narrowBits(Rep.Kind k) {
    return switch (k) {
      case INT8, WORD8 -> 8;
      case INT16, WORD16 -> 16;
      case INT32, WORD32 -> 32;
      default -> 64;
    };
  }

  /** w278: true for a signed narrow quotient/remainder primop name. */
  private static boolean isNarrowSignedDiv(String name) {
    for (String pre : List.of("quotInt", "remInt")) {
      if (name.startsWith(pre) && name.endsWith("#")) {
        String s = name.substring(pre.length(), name.length() - 1);
        return s.equals("8") || s.equals("16") || s.equals("32");
      }
    }
    return false;
  }

  private static boolean isRefKind(Rep.Kind k) {
    // w283-s4a: ADDR rides the one-slot Object ref lane exactly like
    // UNLIFTED (laneDesc/slotSize already classify it ref), so Addr#
    // scalar helpers (identity/threading leaves over pointer formals)
    // fit $pure. Admission stays signature-only: addrToWord#/wordToAddr#
    // operands stay refused below, and carrierLane keeps ADDR out of
    // every multi-result carrier shape.
    return k == Rep.Kind.LIFTED || k == Rep.Kind.UNLIFTED || k == Rep.Kind.ADDR;
  }

  /**
   * W19-1: native FP lanes admitted as {@code $pure} formals/results and
   * {@code OpE} operands. Inside workers they ride native {@code double} /
   * {@code float} locals and stack slots (zero bit-lane round-trips); the
   * call-site shim converts once at the boundary (see {@code Codegen}).
   */
  private static boolean isFloatKind(Rep.Kind k) {
    return k == Rep.Kind.DOUBLE || k == Rep.Kind.FLOAT;
  }

  /** W16-5a: shape categories of the total scalar primops admitted in {@code $pure}. */
  private enum PrimCat {
    /** Lane-preserving binary ALU/bitop (two same-lane args, one same-lane result). */
    BINARY,
    /** Two same-lane args, one {@code INT} (1/0) result. */
    CMP,
    /** One value-lane arg plus one {@code INT} shift count, one value-lane result. */
    SHIFT,
    /** One arg, identity-bitwise conversion between word lanes. */
    CONV,
    /** One arg, arithmetic negation or bitwise complement. */
    NEGNOT,
    /** One arg, population/zero-count, byte-swap, or bit-reversal. */
    BITOP,
    /** W19-1: three same-lane FP args, one same-lane result (fused multiply-add). */
    FMA,
    /**
     * W19-1: two word-lane args with a compile-time nonzero constant divisor
     * (second arg must be a nonzero {@code LitArg}; powers of two for
     * {@code WORD}, any nonzero constant for {@code INT}), one same-lane
     * result. A zero divisor would raise, so only constants are total.
     */
    DIVCONST,
    /**
     * W20-4: guarded division (two same-lane args, one same-lane result).
     * The divisor is checked nonzero before the divide and bails out to the
     * shared abort block (which the root callsite turns into the normal
     * explicit-stack path, so the standard RTS division-by-zero path runs
     * with exact Haskell frames); a nonzero divisor executes the native
     * divide inline. Signed lanes use {@code ldiv}/{@code lrem} (Java wraps
     * {@code MIN_VALUE / -1} exactly like GHC, so no {@code -1} guard) and
     * unsigned lanes use {@code Long.divideUnsigned}/{@code
     * Long.remainderUnsigned}.
     */
    DIV,
    /**
     * W20-4: narrowing (one word-lane arg, one same-lane result of
     * {@code bits} significant bits). {@code INT} lanes sign-extend
     * ({@code (x << (64 - bits)) >> (64 - bits)}, matching {@code
     * EmitterSupport.narrow} bit-for-bit) and {@code WORD} lanes
     * zero-extend ({@code x & ((1L << bits) - 1)}).
     */
    NARROW
  }

  /** W16-5a: admission shape of one {@code $pure} primop. */
  private record PrimDef(PrimCat cat, Rep.Kind in0, Rep.Kind in1, Rep.Kind out, int bits) {}

  private static PrimDef def(PrimCat cat, Rep.Kind in0, Rep.Kind in1, Rep.Kind out) {
    return new PrimDef(cat, in0, in1, out, 0);
  }

  private static PrimDef bitop(Rep.Kind in, Rep.Kind out, int bits) {
    return new PrimDef(PrimCat.BITOP, in, Rep.Kind.INT, out, bits);
  }

  private static PrimDef narrow(Rep.Kind lane, int bits) {
    return new PrimDef(PrimCat.NARROW, lane, lane, lane, bits);
  }

  /**
   * W20-4: an admitted two-result carry/overflow primop: two same-lane args
   * and two word-lane results, bound by a {@code multi} unboxed-tuple
   * {@code case} (never in value position). Lanes mirror the authoritative
   * {@code Spec} shapes in {@code Primops} exactly (note {@code subWordC#}'s
   * borrow-out is {@code INT}, and {@code plusWord2#}'s high carry comes
   * first, matching {@code WordArithmeticFamily}).
   *
   * <p>w291-e08: the simultaneous division pairs {@code quotRemInt#} /
   * {@code quotRemWord#} join the table ({@code Primops} {@code Spec}
   * 2&nbsp;args&nbsp;&rarr;&nbsp;2 results, matching {@code IntFamily} /
   * {@code WordFamily}). Both results are evaluated words bound to long
   * locals, so a divmod arithmetic loop (quotient and remainder consumed
   * in one recursive worker) admits into {@code $pureRec} with one
   * division and no boxed pair carrier. The pair is abort-capable (zero
   * divisor; signed {@code MIN_VALUE / -1} overflow), so admission marks
   * the worker guarded exactly like a single {@code DIV} leg.
   */
  private record MultiDef(Rep.Kind in0, Rep.Kind in1, Rep.Kind out0, Rep.Kind out1) {}

  /** W20-4/w291-e08/w293-e05: every two-result primop admitted in {@code $pure} multi cases. */
  private static final Map<String, MultiDef> MULTI_OPS = Map.ofEntries(
      Map.entry("addIntC#", new MultiDef(Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("subIntC#", new MultiDef(Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      // w286-e02: unsigned add with carry out (# low, carry #), the twin
      // of subWordC# below (WordArithmeticFamily.carryOp(false,..)).
      Map.entry("addWordC#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("plusWord2#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("subWordC#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("timesWord2#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      // w291-e08: simultaneous truncated quotient/remainder (# quot, rem #).
      Map.entry("quotRemInt#", new MultiDef(Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("quotRemWord#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      // w293-e05: narrow simultaneous quotRem (Primops.sizedSpecs bits<64,
      // SizedFamily single-division discipline). Tight Word8/Int32 divmod
      // loops previously lost the worker entirely (single quot/rem legs
      // were admitted, the pair was not); results re-narrow at emission.
      Map.entry("quotRemInt8#", new MultiDef(Rep.Kind.INT8, Rep.Kind.INT8, Rep.Kind.INT8, Rep.Kind.INT8)),
      Map.entry("quotRemInt16#", new MultiDef(Rep.Kind.INT16, Rep.Kind.INT16, Rep.Kind.INT16, Rep.Kind.INT16)),
      Map.entry("quotRemInt32#", new MultiDef(Rep.Kind.INT32, Rep.Kind.INT32, Rep.Kind.INT32, Rep.Kind.INT32)),
      Map.entry("quotRemWord8#", new MultiDef(Rep.Kind.WORD8, Rep.Kind.WORD8, Rep.Kind.WORD8, Rep.Kind.WORD8)),
      Map.entry("quotRemWord16#", new MultiDef(Rep.Kind.WORD16, Rep.Kind.WORD16, Rep.Kind.WORD16, Rep.Kind.WORD16)),
      Map.entry("quotRemWord32#", new MultiDef(Rep.Kind.WORD32, Rep.Kind.WORD32, Rep.Kind.WORD32, Rep.Kind.WORD32)));

  /**
   * W20-4: unsigned guarded-division primops (the signed ones use {@code
   * ldiv}/{@code lrem}). Every name here must have a {@code DIV} entry in
   * {@code PURE_PRIMOPS}.
   */
  private static final Set<String> DIV_UNSIGNED =
      Set.of("quotWord#", "remWord#", "quotWord64#", "remWord64#",
          "quotWord8#", "remWord8#", "quotWord16#", "remWord16#",
          "quotWord32#", "remWord32#");

  /**
   * W16-5a: every total scalar primop admitted in {@code $pure} workers.
   * Names and lane shapes mirror {@code Primops} (which owns the authoritative
   * {@code Spec} table) exactly:
   * <ul>
   *   <li>64-bit lanes use the {@code sizedSpecs} 64-bit names:
   *   {@code plusInt64#}, {@code and64#}, {@code uncheckedIShiftL64#},
   *   {@code eqInt64#}, {@code plusWord64#}, {@code uncheckedShiftL64#},
   *   {@code eqWord64#}, the six 64-bit conversions, and the five
   *   {@code Word64} bitops. The {@code andWord64#}/{@code orWord64#}/
   *   {@code xorWord64#}/{@code notWord64#} and
   *   {@code uncheckedShiftLWord64#}/{@code uncheckedShiftRLWord64#}
   *   spellings are <em>not</em> in {@code Primops} (64-bit word bitops are
   *   {@code and64#} etc., shifts are {@code uncheckedShiftL64#} etc.), so
   *   they stay rejected here.</li>
   *   <li>Narrow bitops ({@code popCnt8#}, {@code clz16#}, {@code ctz32#},
   *   {@code byteSwap16#}, {@code bitReverse32#}, ...) use the
   *   {@code WordFamily} mask-then-operate semantics, reproduced bit-for-bit
   *   in the emitter below.</li>
   *   <li>W20-4: guarded division ({@code DIV}) checks the divisor nonzero
   *   and bails out to the shared abort block (the root callsite runs the
   *   normal explicit-stack path, so the standard RTS division-by-zero path
   *   executes with exact Haskell frames); only {@code MULTI_OPS} primops
   *   (carry/overflow pairs and, since w291-e08, the simultaneous
   *   {@code quotRemInt#}/{@code quotRemWord#} pairs) stay out of value
   *   position (multi-result primops bind only through {@code multi}
   *   unboxed-tuple cases).</li>
   * </ul>
   */
  private static final Map<String, PrimDef> PURE_PRIMOPS_BASE = Map.ofEntries(
      Map.entry("+#", def(PrimCat.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("-#", def(PrimCat.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("*#", def(PrimCat.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("==#", def(PrimCat.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("/=#", def(PrimCat.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("<#", def(PrimCat.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("<=#", def(PrimCat.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry(">#", def(PrimCat.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry(">=#", def(PrimCat.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("uncheckedIShiftL#",
          def(PrimCat.SHIFT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("uncheckedIShiftRA#",
          def(PrimCat.SHIFT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("uncheckedIShiftRL#",
          def(PrimCat.SHIFT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("andI#",
          def(PrimCat.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("orI#",
          def(PrimCat.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("xorI#",
          def(PrimCat.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("notI#",
          def(PrimCat.NEGNOT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      // w286-e02: wide Int# negation (the emitter's NEGNOT arm already
      // routes every negateInt* name to lneg; only admission was missing)
      // and the total overflow probe (0 iff the signed product provably
      // fits, mirroring IntFamily's multiplyHigh sign-extension test).
      Map.entry("negateInt#",
          def(PrimCat.NEGNOT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("mulIntMayOflo#",
          def(PrimCat.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("and#",
          def(PrimCat.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("or#",
          def(PrimCat.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("xor#",
          def(PrimCat.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("not#",
          def(PrimCat.NEGNOT, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("uncheckedShiftL#",
          def(PrimCat.SHIFT, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("uncheckedShiftRL#",
          def(PrimCat.SHIFT, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("quotInt#",
          def(PrimCat.DIV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("remInt#",
          def(PrimCat.DIV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("quotWord#",
          def(PrimCat.DIV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("remWord#",
          def(PrimCat.DIV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("quotInt64#",
          def(PrimCat.DIV, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("remInt64#",
          def(PrimCat.DIV, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("quotWord64#",
          def(PrimCat.DIV, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("remWord64#",
          def(PrimCat.DIV, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("int2Word#", def(PrimCat.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("word2Int#", def(PrimCat.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("chr#", def(PrimCat.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("ord#", def(PrimCat.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      // W28E: Char#/Word# scalar lanes (mirrors Primops/CharFamily/WordFamily
      // exactly). Equality is sign-insensitive; ordering on these WORD lanes
      // takes the unsigned CMP path (MIN_VALUE-bias + lcmp, bit-for-bit
      // equal to Long.compareUnsigned). Total modular arithmetic.
      Map.entry("plusWord#",
          def(PrimCat.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("minusWord#",
          def(PrimCat.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("timesWord#",
          def(PrimCat.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("eqChar#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("neChar#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("ltChar#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("leChar#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("gtChar#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("geChar#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("eqWord#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("neWord#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("ltWord#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("leWord#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("gtWord#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("geWord#", def(PrimCat.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("narrow8Int#", narrow(Rep.Kind.INT, 8)),
      Map.entry("narrow16Int#", narrow(Rep.Kind.INT, 16)),
      Map.entry("narrow32Int#", narrow(Rep.Kind.INT, 32)),
      Map.entry("narrow8Word#", narrow(Rep.Kind.WORD, 8)),
      Map.entry("narrow16Word#", narrow(Rep.Kind.WORD, 16)),
      Map.entry("narrow32Word#", narrow(Rep.Kind.WORD, 32)),
      Map.entry("plusInt64#",
          def(PrimCat.BINARY, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("subInt64#",
          def(PrimCat.BINARY, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("timesInt64#",
          def(PrimCat.BINARY, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("negateInt64#", def(PrimCat.NEGNOT, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("and64#",
          def(PrimCat.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("or64#",
          def(PrimCat.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("xor64#",
          def(PrimCat.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("not64#", def(PrimCat.NEGNOT, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("uncheckedIShiftL64#",
          def(PrimCat.SHIFT, Rep.Kind.INT64, Rep.Kind.INT, Rep.Kind.INT64)),
      Map.entry("uncheckedIShiftRA64#",
          def(PrimCat.SHIFT, Rep.Kind.INT64, Rep.Kind.INT, Rep.Kind.INT64)),
      Map.entry("uncheckedIShiftRL64#",
          def(PrimCat.SHIFT, Rep.Kind.INT64, Rep.Kind.INT, Rep.Kind.INT64)),
      Map.entry("eqInt64#", def(PrimCat.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("neInt64#", def(PrimCat.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("ltInt64#", def(PrimCat.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("leInt64#", def(PrimCat.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("gtInt64#", def(PrimCat.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("geInt64#", def(PrimCat.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("plusWord64#",
          def(PrimCat.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("subWord64#",
          def(PrimCat.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("timesWord64#",
          def(PrimCat.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("uncheckedShiftL64#",
          def(PrimCat.SHIFT, Rep.Kind.WORD64, Rep.Kind.INT, Rep.Kind.WORD64)),
      Map.entry("uncheckedShiftRL64#",
          def(PrimCat.SHIFT, Rep.Kind.WORD64, Rep.Kind.INT, Rep.Kind.WORD64)),
      Map.entry("eqWord64#", def(PrimCat.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("neWord64#", def(PrimCat.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("ltWord64#", def(PrimCat.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("leWord64#", def(PrimCat.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("gtWord64#", def(PrimCat.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("geWord64#", def(PrimCat.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("intToInt64#", def(PrimCat.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT64)),
      Map.entry("int64ToInt#", def(PrimCat.CONV, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("int64ToWord64#",
          def(PrimCat.CONV, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.WORD64)),
      Map.entry("wordToWord64#", def(PrimCat.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD64)),
      Map.entry("word64ToWord#", def(PrimCat.CONV, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD)),
      Map.entry("word64ToInt64#",
          def(PrimCat.CONV, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT64)),
      Map.entry("popCnt#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 64)),
      Map.entry("popCnt8#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 8)),
      Map.entry("popCnt16#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 16)),
      Map.entry("popCnt32#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 32)),
      Map.entry("popCnt64#", bitop(Rep.Kind.WORD64, Rep.Kind.WORD, 64)),
      Map.entry("clz#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 64)),
      Map.entry("clz8#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 8)),
      Map.entry("clz16#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 16)),
      Map.entry("clz32#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 32)),
      Map.entry("clz64#", bitop(Rep.Kind.WORD64, Rep.Kind.WORD, 64)),
      Map.entry("ctz#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 64)),
      Map.entry("ctz8#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 8)),
      Map.entry("ctz16#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 16)),
      Map.entry("ctz32#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 32)),
      Map.entry("ctz64#", bitop(Rep.Kind.WORD64, Rep.Kind.WORD, 64)),
      Map.entry("byteSwap#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 64)),
      Map.entry("byteSwap16#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 16)),
      Map.entry("byteSwap32#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 32)),
      Map.entry("byteSwap64#", bitop(Rep.Kind.WORD64, Rep.Kind.WORD64, 64)),
      Map.entry("bitReverse#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 64)),
      Map.entry("bitReverse8#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 8)),
      Map.entry("bitReverse16#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 16)),
      Map.entry("bitReverse32#", bitop(Rep.Kind.WORD, Rep.Kind.WORD, 32)),
      Map.entry("bitReverse64#", bitop(Rep.Kind.WORD64, Rep.Kind.WORD64, 64)),
      // W19-1: native-lane FP primops (see FloatLaneLowering for the IEEE
      // analysis). Arithmetic, comparisons, int/float/double conversions,
      // fabs/sqrt/negate and the explicit fma rows. Bit-cast primops
      // (castDoubleToWord64#, decodeDouble_*, ...) stay refused: they inspect
      // raw payloads, which the bit-lane path already serves.
      Map.entry("+##",
          def(PrimCat.BINARY, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE)),
      Map.entry("-##",
          def(PrimCat.BINARY, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE)),
      Map.entry("*##",
          def(PrimCat.BINARY, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE)),
      Map.entry("/##",
          def(PrimCat.BINARY, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE)),
      Map.entry("==##", def(PrimCat.CMP, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.INT)),
      Map.entry("/=##", def(PrimCat.CMP, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.INT)),
      Map.entry("<##", def(PrimCat.CMP, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.INT)),
      Map.entry("<=##", def(PrimCat.CMP, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.INT)),
      Map.entry(">##", def(PrimCat.CMP, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.INT)),
      Map.entry(">=##", def(PrimCat.CMP, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.INT)),
      Map.entry("negateDouble#",
          def(PrimCat.NEGNOT, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE)),
      Map.entry("fabsDouble#",
          def(PrimCat.NEGNOT, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE)),
      Map.entry("sqrtDouble#",
          def(PrimCat.NEGNOT, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE)),
      Map.entry("plusFloat#",
          def(PrimCat.BINARY, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT)),
      Map.entry("minusFloat#",
          def(PrimCat.BINARY, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT)),
      Map.entry("timesFloat#",
          def(PrimCat.BINARY, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT)),
      Map.entry("divideFloat#",
          def(PrimCat.BINARY, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT)),
      Map.entry("eqFloat#", def(PrimCat.CMP, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.INT)),
      Map.entry("neFloat#", def(PrimCat.CMP, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.INT)),
      Map.entry("ltFloat#", def(PrimCat.CMP, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.INT)),
      Map.entry("leFloat#", def(PrimCat.CMP, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.INT)),
      Map.entry("gtFloat#", def(PrimCat.CMP, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.INT)),
      Map.entry("geFloat#", def(PrimCat.CMP, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.INT)),
      Map.entry("negateFloat#",
          def(PrimCat.NEGNOT, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT)),
      Map.entry("fabsFloat#",
          def(PrimCat.NEGNOT, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT)),
      Map.entry("sqrtFloat#",
          def(PrimCat.NEGNOT, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT)),
      Map.entry("int2Double#", def(PrimCat.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.DOUBLE)),
      Map.entry("word2Double#", def(PrimCat.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.DOUBLE)),
      Map.entry("int2Float#", def(PrimCat.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.FLOAT)),
      Map.entry("word2Float#", def(PrimCat.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.FLOAT)),
      Map.entry("double2Int#", def(PrimCat.CONV, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.INT)),
      Map.entry("float2Int#", def(PrimCat.CONV, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.INT)),
      Map.entry("float2Double#",
          def(PrimCat.CONV, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.DOUBLE)),
      Map.entry("double2Float#",
          def(PrimCat.CONV, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.FLOAT)),
      // w286-e02: raw-bit FP casts (total; the eager families transport
      // bits on the long lane, here the native FP lane converts once via
      // the java.lang.Double/Float raw-bit statics in fpConv).
      Map.entry("castDoubleToWord64#",
          def(PrimCat.CONV, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.WORD64)),
      Map.entry("castWord64ToDouble#",
          def(PrimCat.CONV, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.DOUBLE)),
      Map.entry("castFloatToWord32#",
          def(PrimCat.CONV, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.WORD32)),
      Map.entry("castWord32ToFloat#",
          def(PrimCat.CONV, Rep.Kind.WORD32, Rep.Kind.WORD32, Rep.Kind.FLOAT)),
      Map.entry("fmaddDouble#",
          new PrimDef(PrimCat.FMA, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, 0)),
      Map.entry("fmsubDouble#",
          new PrimDef(PrimCat.FMA, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, 0)),
      Map.entry("fnmaddDouble#",
          new PrimDef(PrimCat.FMA, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, 0)),
      Map.entry("fnmsubDouble#",
          new PrimDef(PrimCat.FMA, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, Rep.Kind.DOUBLE, 0)),
      Map.entry("fmaddFloat#",
          new PrimDef(PrimCat.FMA, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT, 0)),
      Map.entry("fmsubFloat#",
          new PrimDef(PrimCat.FMA, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT, 0)),
      Map.entry("fnmaddFloat#",
          new PrimDef(PrimCat.FMA, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT, 0)),
      Map.entry("fnmsubFloat#",
          new PrimDef(PrimCat.FMA, Rep.Kind.FLOAT, Rep.Kind.FLOAT, Rep.Kind.FLOAT, 0))
      // Note: quotRemInt#/quotRemWord# are two-result primops admitted only
      // through MULTI_OPS multi cases (w291-e08); the value evaluator here
      // lowers exactly one stack value, so they never appear in this table.
      //
      // W19-1/W20-4 union: the INT/WORD quot/rem keys stay single DIV
      // entries (general guarded division). A site whose divisor is a pure
      // constant takes the W19-1 DIVCONST magic path instead (total, no
      // abort cell): Scan.primOp skips the abort-cell flag and
      // Emitter.primOp routes to constDiv. The old per-key DIVCONST entries
      // were removed: duplicate keys crash Map.ofEntries at class init.
      );

  /** w278: wide table above plus the sized narrow primops below. */
  private static final Map<String, PrimDef> PURE_PRIMOPS = sizedUnion(PURE_PRIMOPS_BASE);

  /**
   * w278: sized (8/16/32-bit) primops admitted in {@code $pure} workers,
   * mirroring {@code Primops.sizedSpecs} names and lanes exactly for bits
   * below 64: ALU, negation/bitwise (unsigned lanes only, as registered),
   * shifts, comparisons, guarded division, and narrow/widen conversions.
   * Results are re-narrowed at emission, matching the canonical forms.
   */
  private static Map<String, PrimDef> sizedUnion(Map<String, PrimDef> base) {
    Map<String, PrimDef> m = new LinkedHashMap<>(base);
    Rep.Kind[] ints = {Rep.Kind.INT8, Rep.Kind.INT16, Rep.Kind.INT32};
    Rep.Kind[] words = {Rep.Kind.WORD8, Rep.Kind.WORD16, Rep.Kind.WORD32};
    int[] bits = {8, 16, 32};
    for (int i = 0; i < bits.length; i++) {
      int b = bits[i];
      Rep.Kind ik = ints[i];
      Rep.Kind wk = words[i];
      String it = "Int" + b;
      String wt = "Word" + b;
      for (String p : List.of("plus", "sub", "times")) {
        m.put(p + it + "#", def(PrimCat.BINARY, ik, ik, ik));
        m.put(p + wt + "#", def(PrimCat.BINARY, wk, wk, wk));
      }
      m.put("negate" + it + "#", def(PrimCat.NEGNOT, ik, ik, ik));
      for (String p : List.of("and", "or", "xor")) {
        m.put(p + wt + "#", def(PrimCat.BINARY, wk, wk, wk));
      }
      m.put("not" + wt + "#", def(PrimCat.NEGNOT, wk, wk, wk));
      for (String p : List.of("uncheckedShiftL", "uncheckedShiftRA", "uncheckedShiftRL")) {
        m.put(p + it + "#", def(PrimCat.SHIFT, ik, Rep.Kind.INT, ik));
      }
      for (String p : List.of("uncheckedShiftL", "uncheckedShiftRL")) {
        m.put(p + wt + "#", def(PrimCat.SHIFT, wk, Rep.Kind.INT, wk));
      }
      for (String p : List.of("eq", "ne", "lt", "le", "gt", "ge")) {
        m.put(p + it + "#", def(PrimCat.CMP, ik, ik, Rep.Kind.INT));
        m.put(p + wt + "#", def(PrimCat.CMP, wk, wk, Rep.Kind.INT));
      }
      m.put("quot" + it + "#", def(PrimCat.DIV, ik, ik, ik));
      m.put("rem" + it + "#", def(PrimCat.DIV, ik, ik, ik));
      m.put("quot" + wt + "#", def(PrimCat.DIV, wk, wk, wk));
      m.put("rem" + wt + "#", def(PrimCat.DIV, wk, wk, wk));
      m.put("intTo" + it + "#", def(PrimCat.CONV, Rep.Kind.INT, Rep.Kind.INT, ik));
      m.put("int" + b + "ToInt#", def(PrimCat.CONV, ik, ik, Rep.Kind.INT));
      m.put("int" + b + "ToWord" + b + "#", def(PrimCat.CONV, ik, ik, wk));
      m.put("wordTo" + wt + "#", def(PrimCat.CONV, Rep.Kind.WORD, Rep.Kind.WORD, wk));
      m.put("word" + b + "ToWord#", def(PrimCat.CONV, wk, wk, Rep.Kind.WORD));
      m.put("word" + b + "ToInt" + b + "#", def(PrimCat.CONV, wk, wk, ik));
    }
    return Map.copyOf(m);
  }

  /** w278: true for a sized narrow primop name (8/16/32-bit Int/Word). */
  private static boolean isSizedName(String name) {
    return name.endsWith("#") && (name.contains("Int8#") || name.contains("Int16#")
        || name.contains("Int32#") || name.contains("Word8#") || name.contains("Word16#")
        || name.contains("Word32#"));
  }

  /** w278: JVM ALU op for a sized binary primop, or null (fail-closed). */
  private static Consumer<CodeBuilder> sizedBinaryEmit(String name) {
    if (!isSizedName(name)) {
      return null;
    }
    if (name.startsWith("plus")) {
      return CodeBuilder::ladd;
    }
    if (name.startsWith("sub")) {
      return CodeBuilder::lsub;
    }
    if (name.startsWith("times")) {
      return CodeBuilder::lmul;
    }
    if (name.startsWith("and")) {
      return CodeBuilder::land;
    }
    if (name.startsWith("or")) {
      return CodeBuilder::lor;
    }
    if (name.startsWith("xor")) {
      return CodeBuilder::lxor;
    }
    return null;
  }

  /** w278: JVM shift op for a sized shift primop, or null (fail-closed). */
  private static Consumer<CodeBuilder> sizedShiftEmit(String name) {
    if (!isSizedName(name)) {
      return null;
    }
    if (name.contains("ShiftRL")) {
      return CodeBuilder::lushr;
    }
    if (name.contains("ShiftRA")) {
      return CodeBuilder::lshr;
    }
    if (name.contains("ShiftL")) {
      return CodeBuilder::lshl;
    }
    return null;
  }

  /**
   * W257-01: pure Pixel foreign legs wired into {@code $pure} workers.
   *
   * <p>The POSIX open-flag family ({@code __hscore_o_*} nullary consts),
   * the descriptor-flag const ({@code __hscore_f_getfd}), and the two
   * stat-mode predicates ({@code __hscore_s_isreg}, {@code
   * __hscore_s_isdir}) are total, synchronous, and effect-free: they read
   * no heap object, park no fiber, touch no errno cell, and allocate
   * nothing. The emitter routes them to the matching {@link
   * ghcjvm.rts.PosixOpenFlags} legs (static fields for the consts,
   * {@code s_isreg}/{@code s_isdir} helpers for the predicates), so a
   * {@code $pure} worker observes the exact host ABI integers the eager
   * path links.
   *
   * <p>Every other W257-01 label stays refused here: the fcntl downcall
   * ({@code c_fcntl}) performs a syscall, the diagnostics ({@code
   * debugBelch}/{@code debugBelch2}) write stderr, the GC hooks ({@code
   * performGC}/{@code performMajorGC}) sequence through a void state
   * edge {@code $pure} cannot express, the MVar leg ({@code
   * hsTryPutMVar002C}) needs a fiber plus a mutable cell, the directory
   * legs ({@code __hscore_mkdir}, {@code readdir}, {@code opendir},
   * {@code closedir}, {@code realpath}, {@code getcwd}) thread strings
   * and handles through state, and {@code absentSumFieldError} raises.
   * See {@link #PIXEL_REFUSED_FOREIGN} and the {@code $jvmDirect}
   * companion in {@code JvmDirectWorkerLowering}.
   */
  private static final Map<String, String> PIXEL_CONST_FIELDS = Map.ofEntries(
      Map.entry("__hscore_o_nonblock", "O_NONBLOCK"),
      Map.entry("__hscore_o_noctty", "O_NOCTTY"),
      Map.entry("__hscore_o_wronly", "O_WRONLY"),
      Map.entry("__hscore_o_append", "O_APPEND"),
      Map.entry("__hscore_o_rdwr", "O_RDWR"),
      Map.entry("__hscore_o_rdonly", "O_RDONLY"),
      Map.entry("__hscore_o_creat", "O_CREAT"),
      Map.entry("__hscore_o_excl", "O_EXCL"),
      Map.entry("__hscore_o_trunc", "O_TRUNC"),
      Map.entry("__hscore_o_binary", "O_BINARY"),
      Map.entry("__hscore_f_getfd", "F_GETFD"));

  /** W257-01: stat-mode predicate labels to {@code PosixOpenFlags} methods. */
  private static final Map<String, String> PIXEL_PRED_METHODS = Map.of(
      "__hscore_s_isreg", "s_isreg",
      "__hscore_s_isdir", "s_isdir");

  /**
   * W257-01: Pixel labels explicitly refused in {@code $pure} workers
   * (effectful, throwing, fiber-coupled, or void-sequenced; the eager
   * path and the {@code $jvmDirect} worker own them instead).
   *
   * <p>W258-05: the W258 syscall/errno family joins the refused set. A
   * {@code $pure} worker is effect-free by construction (no fiber, no
   * abort edge, no async gates): the {@code dup}/{@code dup2} handle
   * legs, the {@code isatty} probe, the {@code lseek64} seek leg, and
   * the {@code __hscore_set_errno}/{@code __hscore_get_errno} errno
   * legs all touch the errno cell or perform syscalls, so they stay
   * refused in value position here even though the {@code $jvmDirect}
   * worker evaluates them inline. The {@code __hscore_get_errno} read
   * twin is refused too: it observes mutable global state, which no
   * {@code $pure} value leg may do (see the admission bar above).
   *
   * <p>W259-02: {@code __hscore_set_errno} keeps its value-position
   * refusal above but now sequences through a void {@code multi} case
   * (see {@link #isVoidForeignMulti}), exactly like the {@code
   * $jvmDirect} void sequencing: the write itself is the errno effect,
   * and the setter leg ({@code RtsErrorAndMonadOps}) needs no fiber.
   */
  private static final Set<String> PIXEL_REFUSED_FOREIGN = Set.of(
      "c_fcntl",
      "absentSumFieldError",
      "debugBelch", "debugBelch2",
      "performGC", "performMajorGC",
      "hsTryPutMVar002C",
      "__hscore_mkdir", "readdir", "opendir", "closedir", "realpath", "getcwd",
      "dup", "dup2", "isatty", "lseek64",
      "__hscore_set_errno", "__hscore_get_errno",
      // w264: poll/kqueue/kevent are blocking syscalls threading Addr
      // buffers; $pure is effect-free with no Addr lane, so they stay
      // refused here (eager Codegen and $jvmDirect own them).
      "poll", "kqueue", "kevent");

  /**
   * W257-01: whether {@code a} carries the erased state token a nullary
   * Pixel const takes: the wired global {@code void#} (either Prim
   * unit) or a void rubbish literal. Scope-bound void formals never
   * appear here (nullary consts only take the global token), so no
   * scope lookup is needed.
   */
  private static boolean isPixelVoidToken(Arg a) {
    if (a instanceof VarArg va) {
      return va.id() != null && "void#".equals(va.id().name())
          && ("GHC.Internal.Prim".equals(va.id().module())
              || "GHC.Prim".equals(va.id().module()));
    }
    if (a instanceof LitArg la) {
      return la.lit() != null && "rubbish".equals(la.lit().kind());
    }
    return false;
  }

  /**
   * W257-01: whether {@code op} is an admitted nullary Pixel const
   * ({@code foreign ccall unsafe static} function of {@code (void#)}
   * to {@code [INT32]} under a {@link #PIXEL_CONST_FIELDS} label).
   * Every other conv, safety, target, function flag, arity, or result
   * rep stays refused.
   */
  private static boolean isPixelConstOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!PIXEL_CONST_FIELDS.containsKey(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 1
        || !isPixelVoidToken(op.args().get(0))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W262-01: whether {@code op} is the admitted pinned {@code getpid}
   * shape ({@code foreign ccall unsafe static} function of {@code
   * (void#)} to {@code [INT32]} under {@link Admission#GETPID_LABEL}).
   * The leg ({@code PosixPidOps.getpid}) is pure-JDK, synchronous, and
   * effect-free: it reads no heap object, parks no fiber, touches no
   * errno cell, and allocates nothing, so it is replay-safe in a
   * {@code $pure} value leg. Every other conv, safety, target,
   * function flag, arity, or result rep stays refused.
   */
  private static boolean isPixelGetpidOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.GETPID_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 1
        || !isPixelVoidToken(op.args().get(0))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W257-01: whether {@code op} is an admitted Pixel stat-mode
   * predicate ({@code foreign ccall unsafe static} function of a
   * scalar word mode plus the erased token to {@code [INT32]} under a
   * {@link #PIXEL_PRED_METHODS} label). The mode rides the long lane
   * and narrows to {@code int} at the call, exactly like the eager
   * mode-test legs.
   */
  private static boolean isPixelPredOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!PIXEL_PRED_METHODS.containsKey(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2) {
      return false;
    }
    Rep mode = argRepStatic(op.args().get(0), scope);
    if (mode == null || mode.isVoid() || mode.isRef()) {
      return false;
    }
    if (!isPixelVoidToken(op.args().get(1))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W257-01: scope-free lane of an argument for the Pixel predicate
   * gate: a scope-bound word rep, or a word-lane literal. Mirrors
   * {@link #argRep} without needing a Scan instance.
   */
  private static Rep argRepStatic(Arg a, Map<String, Rep> scope) {
    if (a instanceof VarArg va) {
      return scope == null ? null : scope.get(va.id().key());
    }
    if (a instanceof LitArg la) {
      Long w = litWordOrNull(la.lit());
      if (w == null) {
        return null;
      }
      return Rep.INT;
    }
    return null;
  }

  /**
   * W259-02: exact foreign lane of a value argument for the pinned
   * alloc/FD legs. Scope-bound formals ride their declared rep;
   * numeric literals ride their DECLARED type exactly (mirroring {@code
   * Admission#argReps}: an {@code int32} literal is INT32, never the
   * collapsed INT {@link #argRepStatic} reports), {@code char} rides
   * WORD, and {@code string}/{@code null-addr}/{@code label} ride
   * ADDR. Anything else (including the void token, which the callers
   * check positionally) is null.
   */
  static Rep exactForeignArgRep(Arg a, Map<String, Rep> scope) {
    if (a instanceof VarArg va) {
      return scope == null ? null : scope.get(va.id().key());
    }
    if (a instanceof LitArg la && la.lit() != null) {
      Lit l = la.lit();
      if ("number".equals(l.kind())) {
        try {
          return Rep.scalarNamed(l.type());
        } catch (IllegalArgumentException unknown) {
          return null;
        }
      }
      if ("char".equals(l.kind())) {
        return Rep.WORD;
      }
      if ("string".equals(l.kind()) || "null-addr".equals(l.kind())
          || "label".equals(l.kind())) {
        return Rep.ADDR;
      }
    }
    return null;
  }

  /** W259-02: one of the pinned 64-bit size lanes (mirrors Admission). */
  static boolean isSize64Lane(Rep r) {
    return Rep.WORD64.equals(r) || Rep.INT64.equals(r);
  }

  /**
   * W259-02: whether {@code op} is the admitted {@code calloc} shape
   * ({@code foreign ccall unsafe static} function of {@code
   * (word64|int64, word64|int64, void#)} to {@code [ADDR]}). Lanes
   * mirror {@code Admission#callocForeign} exactly (referenced, not
   * copied, so an Admission rename fails the build).
   */
  static boolean isAllocCallocOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.CALLOC_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 3
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.ADDR))) {
      return false;
    }
    if (!isSize64Lane(exactForeignArgRep(op.args().get(0), scope))
        || !isSize64Lane(exactForeignArgRep(op.args().get(1), scope))) {
      return false;
    }
    return isPixelVoidToken(op.args().get(2));
  }

  /**
   * W259-02: whether {@code op} is the admitted {@code realloc} shape
   * ({@code foreign ccall unsafe static} function of {@code (addr,
   * word64|int64, void#)} to {@code [ADDR]}). Mirrors {@code
   * Admission#reallocForeign} exactly.
   */
  static boolean isAllocReallocOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.REALLOC_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 3
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.ADDR))) {
      return false;
    }
    if (!Rep.ADDR.equals(exactForeignArgRep(op.args().get(0), scope))
        || !isSize64Lane(exactForeignArgRep(op.args().get(1), scope))) {
      return false;
    }
    return isPixelVoidToken(op.args().get(2));
  }

  /**
   * W259-02: whether {@code op} is the admitted {@code lockFile} shape
   * ({@code foreign ccall unsafe static} function of {@code (word64,
   * word64, word64, int32, void#)} to {@code [INT32]}). Mirrors {@code
   * Admission#fdLock} exactly.
   */
  static boolean isFdLockOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.FD_LOCK_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 5
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (!Rep.WORD64.equals(exactForeignArgRep(op.args().get(0), scope))
        || !Rep.WORD64.equals(exactForeignArgRep(op.args().get(1), scope))
        || !Rep.WORD64.equals(exactForeignArgRep(op.args().get(2), scope))
        || !Rep.INT32.equals(exactForeignArgRep(op.args().get(3), scope))) {
      return false;
    }
    return isPixelVoidToken(op.args().get(4));
  }

  /**
   * W259-02: whether {@code op} is the admitted {@code unlockFile} shape
   * ({@code foreign ccall unsafe static} function of {@code (word64,
   * void#)} to {@code [INT32]}). Mirrors {@code Admission#fdUnlock}
   * exactly.
   */
  static boolean isFdUnlockOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.FD_UNLOCK_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (!Rep.WORD64.equals(exactForeignArgRep(op.args().get(0), scope))) {
      return false;
    }
    return isPixelVoidToken(op.args().get(1));
  }

  /**
   * W259-02: whether {@code l} is the admitted {@code &free} function
   * label literal ({@code finalizerFree}). Mirrors the {@code
   * Admission} label row (which admits the same {@code
   * FINALIZER_FREE_LABEL} function label as ADDR-valued): any other
   * kind, target, or name stays refused.
   */
  static boolean isFinalizerFreeLabel(Lit l) {
    return l != null && "label".equals(l.kind())
        && "function".equals(l.labelWhat())
        && Admission.FINALIZER_FREE_LABEL.equals(l.labelName());
  }

  /**
   * W259-02: the admitted void-sequenced foreign legs: {@code
   * freeHaskellFunctionPtr} (the C label behind {@code
   * GHC.Internal.Foreign.Ptr.freeHaskellFunPtr}: {@code foreign ccall
   * unsafe static} function of {@code (addr, void#)} with no results,
   * mirroring {@code Admission#freeHaskellFunPtrForeign}) and {@code
   * __hscore_set_errno} ({@code foreign ccall unsafe static} function
   * of {@code (int32, void#)} with no results, mirroring {@code
   * Admission#fdSetErrno}) and, since W261, {@code
   * setIOManagerControlFd} ({@code foreign ccall unsafe static} function
   * of {@code (int32, void#)} with no results, mirroring {@code
   * Admission#ioManagerControlFd}) and, since W263, {@code
   * setTimerManagerControlFd} / {@code setIOManagerWakeupFd} ({@code
   * foreign ccall unsafe static} functions of {@code (int32, void#)}
   * with no results, mirroring {@code Admission#timerManagerControlFd}
   * / {@code Admission#ioManagerWakeupFd}; the live {@code T12852}
   * {@code TimerManager.cleanup1} / {@code $wloop} and
   * {@code Event.Thread.ensureIOManagerIsRunning2} shapes). All sequence
   * through a void {@code multi} case (never value position); anything
   * else is null.
   *
   * @return the admitted label ({@code Admission#FREE_HASKELL_FUN_PTR_LABEL},
   *     {@code Admission#FD_SET_ERRNO_LABEL},
   *     {@code Admission#IO_MANAGER_CONTROL_FD_LABEL},
   *     {@code Admission#TIMER_MANAGER_CONTROL_FD_LABEL} or {@code
   *     Admission#IO_MANAGER_WAKEUP_FD_LABEL}), or null
   */
  static String voidForeignKind(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return null;
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return null;
    }
    if (op.resultReps() == null || !op.resultReps().isEmpty()) {
      return null;
    }
    if (Admission.FREE_HASKELL_FUN_PTR_LABEL.equals(op.op().name())) {
      if (op.args() == null || op.args().size() != 2) {
        return null;
      }
      if (!Rep.ADDR.equals(exactForeignArgRep(op.args().get(0), scope))) {
        return null;
      }
      return isPixelVoidToken(op.args().get(1))
          ? Admission.FREE_HASKELL_FUN_PTR_LABEL : null;
    }
    if (Admission.FD_SET_ERRNO_LABEL.equals(op.op().name())) {
      if (op.args() == null || op.args().size() != 2) {
        return null;
      }
      if (!Rep.INT32.equals(exactForeignArgRep(op.args().get(0), scope))) {
        return null;
      }
      return isPixelVoidToken(op.args().get(1))
          ? Admission.FD_SET_ERRNO_LABEL : null;
    }
    if (Admission.IO_MANAGER_CONTROL_FD_LABEL.equals(op.op().name())) {
      if (op.args() == null || op.args().size() != 2) {
        return null;
      }
      if (!Rep.INT32.equals(exactForeignArgRep(op.args().get(0), scope))) {
        return null;
      }
      return isPixelVoidToken(op.args().get(1))
          ? Admission.IO_MANAGER_CONTROL_FD_LABEL : null;
    }
    if (Admission.TIMER_MANAGER_CONTROL_FD_LABEL.equals(op.op().name())) {
      if (op.args() == null || op.args().size() != 2) {
        return null;
      }
      if (!Rep.INT32.equals(exactForeignArgRep(op.args().get(0), scope))) {
        return null;
      }
      return isPixelVoidToken(op.args().get(1))
          ? Admission.TIMER_MANAGER_CONTROL_FD_LABEL : null;
    }
    if (Admission.IO_MANAGER_WAKEUP_FD_LABEL.equals(op.op().name())) {
      if (op.args() == null || op.args().size() != 2) {
        return null;
      }
      if (!Rep.INT32.equals(exactForeignArgRep(op.args().get(0), scope))) {
        return null;
      }
      return isPixelVoidToken(op.args().get(1))
          ? Admission.IO_MANAGER_WAKEUP_FD_LABEL : null;
    }
    return null;
  }

  /**
   * W261: the {@code createAdjustor} C label (the RTS upcall-stub factory
   * behind {@code foreign ccall unsafe static} {@code createAdjustor} in
   * {@code GHC.Internal.Foreign.Ptr} / the FFI upcall fixture). Admission
   * has no pinned row for it (it admits through the generic user-FFI row
   * into {@code MallocOps.invokeForeign}, whose pre-plan switch routes
   * the label to the private {@code MallocOps.createAdjustorStub} leg);
   * the strict workers pin the label here and route through the same
   * public {@code invokeForeign} entry, so a label rename in the RTS
   * switch fails the parity triad instead of silently changing routing.
   */
  static final String CREATE_ADJUSTOR_LABEL = "createAdjustor";

  /**
   * W261: whether {@code op} is the admitted {@code setenv} shape
   * ({@code foreign ccall unsafe static} function of {@code (addr, addr,
   * int32, void#)} to {@code [INT32]}, mirroring {@code
   * Admission#setenvForeign} exactly: the overwrite lane is INT32 (CInt),
   * never WORD64). Lowers inline to {@code EnvOps.setenv} (guest overlay;
   * 0 on success, -1 on an empty or {@code '='}-bearing name).
   */
  static boolean isEnvSetenvOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.SETENV_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (!Rep.ADDR.equals(exactForeignArgRep(op.args().get(0), scope))
        || !Rep.ADDR.equals(exactForeignArgRep(op.args().get(1), scope))
        || !Rep.INT32.equals(exactForeignArgRep(op.args().get(2), scope))) {
      return false;
    }
    return isPixelVoidToken(op.args().get(3));
  }

  /**
   * W261: whether {@code op} is the admitted {@code __hsbase_unsetenv}
   * shape ({@code foreign ccall unsafe static} function of {@code (addr,
   * void#)} to {@code [INT32]}, mirroring {@code
   * Admission#unsetenvForeign} exactly; the plain {@code unsetenv} label
   * stays refused). Lowers inline to {@code EnvOps.unsetenv} (guest
   * overlay tombstone; 0 whenever the name is well-formed).
   */
  static boolean isEnvUnsetenvOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.UNSETENV_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (!Rep.ADDR.equals(exactForeignArgRep(op.args().get(0), scope))) {
      return false;
    }
    return isPixelVoidToken(op.args().get(1));
  }

  /**
   * W261: whether {@code op} is the admitted {@code createAdjustor}
   * shape ({@code foreign ccall unsafe static} function of {@code (addr,
   * addr, addr, void#)} to {@code [ADDR]}: stable-pointer handle, function
   * label, C type-string, token; the exact pinned fixture shape). Lowers
   * inline through {@code MallocOps.invokeForeign} into the private
   * {@code MallocOps.createAdjustorStub} leg (shared-arena upcall stub;
   * the middle label lane is carried for signature parity and ignored by
   * the stub, exactly as on the generic eager path).
   */
  static boolean isCreateAdjustorOp(OpE op, Map<String, Rep> scope) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!CREATE_ADJUSTOR_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.ADDR))) {
      return false;
    }
    if (!Rep.ADDR.equals(exactForeignArgRep(op.args().get(0), scope))
        || !Rep.ADDR.equals(exactForeignArgRep(op.args().get(1), scope))
        || !Rep.ADDR.equals(exactForeignArgRep(op.args().get(2), scope))) {
      return false;
    }
    return isPixelVoidToken(op.args().get(3));
  }

  /**
   * W259-02: whether {@code c} sequences an admitted void foreign leg
   * through its {@code (##)} arm: a {@code multi} case with exactly
   * one {@code data} alternative naming {@code (##)} with no binders
   * over an admitted {@link #voidForeignKind} scrutinee. The
   * alternative body carries the case value; the foreign effect runs
   * once, synchronously, with no park and no capture (the same
   * replay caveat class as the inlined {@code $jvmDirect} legs: an
   * abort after the site with an eager re-execution repeats it; the
   * legs themselves stay fail-closed).
   */
  static boolean isVoidForeignMulti(CaseE c, Map<String, Rep> scope) {
    if (c == null || c.altType() == null || !"multi".equals(c.altType().t())) {
      return false;
    }
    if (c.alts() == null || c.alts().size() != 1) {
      return false;
    }
    Alt a = c.alts().get(0);
    if (!"data".equals(a.c()) || a.con() == null || !"(##)".equals(a.con().name())) {
      return false;
    }
    if (a.binders() != null && !a.binders().isEmpty()) {
      return false;
    }
    return c.scrut() instanceof OpE op && voidForeignKind(op, scope) != null;
  }

  /** W16-5a: binary lane-preserving primop to JVM arithmetic/bitop. */
  private static final Map<String, Consumer<CodeBuilder>> BINARY_EMIT = Map.ofEntries(
      Map.entry("+#", (Consumer<CodeBuilder>) CodeBuilder::ladd),
      Map.entry("-#", (Consumer<CodeBuilder>) CodeBuilder::lsub),
      Map.entry("*#", (Consumer<CodeBuilder>) CodeBuilder::lmul),
      Map.entry("andI#", (Consumer<CodeBuilder>) CodeBuilder::land),
      Map.entry("orI#", (Consumer<CodeBuilder>) CodeBuilder::lor),
      Map.entry("xorI#", (Consumer<CodeBuilder>) CodeBuilder::lxor),
      Map.entry("and#", (Consumer<CodeBuilder>) CodeBuilder::land),
      Map.entry("or#", (Consumer<CodeBuilder>) CodeBuilder::lor),
      Map.entry("xor#", (Consumer<CodeBuilder>) CodeBuilder::lxor),
      Map.entry("plusWord#", (Consumer<CodeBuilder>) CodeBuilder::ladd),
      Map.entry("minusWord#", (Consumer<CodeBuilder>) CodeBuilder::lsub),
      Map.entry("timesWord#", (Consumer<CodeBuilder>) CodeBuilder::lmul),
      Map.entry("plusInt64#", (Consumer<CodeBuilder>) CodeBuilder::ladd),
      Map.entry("subInt64#", (Consumer<CodeBuilder>) CodeBuilder::lsub),
      Map.entry("timesInt64#", (Consumer<CodeBuilder>) CodeBuilder::lmul),
      Map.entry("plusWord64#", (Consumer<CodeBuilder>) CodeBuilder::ladd),
      Map.entry("subWord64#", (Consumer<CodeBuilder>) CodeBuilder::lsub),
      Map.entry("timesWord64#", (Consumer<CodeBuilder>) CodeBuilder::lmul),
      Map.entry("and64#", (Consumer<CodeBuilder>) CodeBuilder::land),
      Map.entry("or64#", (Consumer<CodeBuilder>) CodeBuilder::lor),
      Map.entry("xor64#", (Consumer<CodeBuilder>) CodeBuilder::lxor));

  /**
   * W16-5a: shift primop to JVM shift (the count is narrowed to int first).
   * W20-4: raw {@code lshl}/{@code lshr}/{@code lushr} exactly like {@code
   * EmitterSupport.shift}, so counts {@code >= 64} or negative mask by
   * {@code & 63} bit-for-bit identically in both paths.
   */
  private static final Map<String, Consumer<CodeBuilder>> SHIFT_EMIT = Map.of(
      "uncheckedIShiftL#", CodeBuilder::lshl,
      "uncheckedIShiftRA#", CodeBuilder::lshr,
      "uncheckedIShiftRL#", CodeBuilder::lushr,
      "uncheckedShiftL#", CodeBuilder::lshl,
      "uncheckedShiftRL#", CodeBuilder::lushr,
      "uncheckedIShiftL64#", CodeBuilder::lshl,
      "uncheckedIShiftRA64#", CodeBuilder::lshr,
      "uncheckedIShiftRL64#", CodeBuilder::lushr,
      "uncheckedShiftL64#", CodeBuilder::lshl,
      "uncheckedShiftRL64#", CodeBuilder::lushr);

  /**
   * Analyze every closure. {@code conFields} maps a constructor identity key
   * to its admitted physical field reps (null when unknown). {@code callers}
   * maps every admitted top-level closure key (FUNCTION and THUNK/CAF alike)
   * to its body; it feeds the external-caller gate for {@code $pureRec} (a
   * recursive SCC called only from itself keeps the eager path, so
   * self-contained recursion modules stay byte-identical). {@code blocked}
   * names closures replaced by a substitution lane (worker/plan/frame/
   * collection sidecars own their bodies, so no {@code $pureRec} worker may
   * be emitted for or into them).
   */
  static Map<String, Verdict> analyze(
      Map<String, Closure> fns,
      Map<String, Closure> callers,
      Function<String, List<Rep>> conFields,
      Predicate<String> blocked) {
    return analyze(fns, callers, conFields, blocked, Set.of());
  }

  /**
   * W23: full admission with the exported-binder set. Exported top-level
   * functions are callable cross-module (via {@code ImportBootstrap}), so
   * they count as externally called for the recursive-multi external-caller
   * gate even when no same-module caller references them.
   */
  static Map<String, Verdict> analyze(
      Map<String, Closure> fns,
      Map<String, Closure> callers,
      Function<String, List<Rep>> conFields,
      Predicate<String> blocked,
      Set<String> exported) {
    return analyze(fns, callers, conFields, blocked, exported, "unknown");
  }

  /**
   * WO-NOFIB-JVMDIRECT-UNLOCK: module-attributed admission. {@code module}
   * names the compiled module for the refusal histogram only; verdicts are
   * identical to the module-blind entry.
   */
  static Map<String, Verdict> analyze(
      Map<String, Closure> fns,
      Map<String, Closure> callers,
      Function<String, List<Rep>> conFields,
      Predicate<String> blocked,
      Set<String> exported,
      String module) {
    Map<String, String> scanRefusal = LinkedHashMap.newLinkedHashMap(fns.size());
    // WO-NOFIB-JVMDIRECT-UNLOCK: per-closure refusal layers for the
    // histogram (first-failing gate in general structural terms).
    Map<String, String> layers = LinkedHashMap.newLinkedHashMap(fns.size());
    Map<String, Boolean> pure = LinkedHashMap.newLinkedHashMap(fns.size());
    Map<String, Boolean> leaf = LinkedHashMap.newLinkedHashMap(fns.size());
    Map<String, Boolean> sig = LinkedHashMap.newLinkedHashMap(fns.size());
    Map<String, Boolean> wordRes = LinkedHashMap.newLinkedHashMap(fns.size());
    // B3: the scope seed depends only on closure formals (see Note [B3 Core
    // Codegen Perf] in Codegen.java), so seed once per closure and reuse the
    // seed across every fixpoint pass below instead of rebuilding it per
    // visit. Scan.expr never mutates the seed, and laneOf restores its
    // save-restore bindings before returning, so sharing is exact.
    Map<String, Map<String, Rep>> scopes = LinkedHashMap.newLinkedHashMap(fns.size());
    Scan seeds = new Scan(fns, pure, conFields);
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      scopes.put(e.getKey(), seeds.scopeFor(e.getValue()));
    }
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      pure.put(e.getKey(), true);
      leaf.put(e.getKey(), true);
      boolean s = pureSig(e.getValue());
      sig.put(e.getKey(), s);
      // wordResult means "non-reference result": a raw long for word and
      // opaque 64-bit kinds, native double/float for DOUBLE/FLOAT (see the
      // lane-aware pureMt/Emitter). Gating on isWordKind here would type
      // the INT64/WORD64 worker as returning Object while the emitter
      // leaves a long on the stack.
      Rep single = singleResult(e.getValue());
      wordRes.put(e.getKey(), s && single != null && !single.isRef());
    }
    boolean changed = true;
    while (changed) {
      changed = false;
      for (Map.Entry<String, Closure> e : fns.entrySet()) {
        Scan scan = new Scan(fns, pure, conFields);
        boolean ok = scan.expr(e.getValue().body(), scopes.get(e.getKey()), new HashSet<>());
        scanRefusal.put(e.getKey(), scan.refusal);
        boolean noCalls = ok && !scan.calls;
        if (pure.get(e.getKey()) && !ok) {
          pure.put(e.getKey(), false);
          changed = true;
        }
        if (leaf.get(e.getKey()) && !noCalls) {
          leaf.put(e.getKey(), false);
          changed = true;
        }
      }
    }
    // The $pure emitter lowers the body to a single stack value of the
    // declared result lane. A body whose value lane disagrees with the
    // declared result (degenerate by design, e.g. negative signature
    // tests) must not reach the emitter: drop the leaf bit so the call
    // sites keep the register-based paths. The $pureRec emitter shares the
    // value evaluator, so candidates get the same gate.
    Map<String, Rep> bodyLane = LinkedHashMap.newLinkedHashMap(fns.size());
    // W20-4: whether the body holds a guarded division (or any future
    // abort-capable primop). Admitted DIVs always set the flag during the
    // same probe, so no second walk is needed; the flag is only consulted
    // for leaves (a $pureRec worker carries its own abort cell anyway).
    Map<String, Boolean> guarded = LinkedHashMap.newLinkedHashMap(fns.size());
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      Scan probe = new Scan(fns, pure, conFields);
      Map<String, Rep> seed = scopes.get(e.getKey());
      bodyLane.put(e.getKey(), probe.laneOf(e.getValue().body(), seed));
      Scan admit = new Scan(fns, pure, conFields);
      admit.expr(e.getValue().body(), seed, new HashSet<>());
      guarded.put(e.getKey(), admit.sawGuarded);
    }
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      if (!leaf.get(e.getKey())) {
        continue;
      }
      Rep declared = singleResult(e.getValue());
      Rep lane = bodyLane.get(e.getKey());
      if (lane == null || declared == null || lane.isRef() != declared.isRef()) {
        leaf.put(e.getKey(), false);
      }
    }
    Map<String, Boolean> rec = pureRecScc(fns, callers, pure, leaf, sig, bodyLane, blocked,
        conFields, layers);
    // W23: multi-result admission (layered greatest fixpoints; see the
    // method bodies for the layering argument). Single-result verdicts
    // above are untouched; multi closures never set pureSig (their
    // singleResult is null by construction), so no existing gate can fire
    // on them.
    Map<String, List<Rep>> multiDecl = LinkedHashMap.newLinkedHashMap(fns.size());
    Map<String, Boolean> multi = LinkedHashMap.newLinkedHashMap(fns.size());
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      List<Rep> decl = multiResult(e.getValue());
      multiDecl.put(e.getKey(), decl);
      multi.put(e.getKey(),
          decl != null && !blocked.test(e.getKey()));
      if (decl != null && blocked.test(e.getKey())) {
        layers.put(e.getKey(), "MULTI_BLOCKED");
      }
    }
    Set<String> called = calledKeys(callers, fns);
    boolean mchanged = true;
    while (mchanged) {
      mchanged = false;
      for (Map.Entry<String, Closure> e : fns.entrySet()) {
        String k = e.getKey();
        if (!Boolean.TRUE.equals(multi.get(k))) {
          continue;
        }
        String[] candRefusal = new String[1];
        if (!multiCandidateOk(fns, pure, leaf, rec, called, conFields, multi, e.getValue(), true,
            candRefusal)) {
          multi.put(k, false);
          String cr = candRefusal[0];
          layers.put(k, cr == null ? "MULTI_CANDIDATE" : "MULTI_CANDIDATE:" + cr);
          mchanged = true;
        }
      }
    }
    // W23: call cycles restrict the leaf/rec split. Candidates on a cycle
    // (self-loop or multi-node SCC) can only be recursive members; the
    // leaf fixpoint below runs over the acyclic subgraph with an
    // acyclic-only callee map, so self-calls and unemitted mutual pairs
    // refuse without any order dependence.
    Map<String, Set<String>> msucc = LinkedHashMap.newLinkedHashMap(fns.size());
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), fns, edges);
      msucc.put(e.getKey(), edges);
    }
    Set<String> multiNodes = new HashSet<>(multi.size());
    for (Map.Entry<String, Boolean> e : multi.entrySet()) {
      if (Boolean.TRUE.equals(e.getValue())) {
        multiNodes.add(e.getKey());
      }
    }
    Map<String, Integer> mcomp = strongComponents(multiNodes, msucc);
    Map<Integer, Integer> mcompSize = new HashMap<>(multiNodes.size());
    for (int c : mcomp.values()) {
      mcompSize.put(c, mcompSize.getOrDefault(c, 0) + 1);
    }
    Map<String, Boolean> cyclic = LinkedHashMap.newLinkedHashMap(multiNodes.size());
    for (String k : multiNodes) {
      boolean selfLoop = msucc.getOrDefault(k, Set.of()).contains(k);
      cyclic.put(k, selfLoop || mcompSize.getOrDefault(mcomp.get(k), 0) > 1);
    }
    // W23: acyclic leaf fixpoint (allowRec=false refuses $pureRec-single
    // nests and every recursive call shape, so leaves compose only
    // $pure leaves, carry primops, and fellow admitted leaves).
    Map<String, Boolean> leafMulti = LinkedHashMap.newLinkedHashMap(fns.size());
    for (String k : fns.keySet()) {
      leafMulti.put(k, Boolean.TRUE.equals(multi.get(k)) && !Boolean.TRUE.equals(cyclic.get(k)));
    }
    Map<String, Boolean> multiGuarded = new LinkedHashMap<>();
    boolean lchanged = true;
    while (lchanged) {
      lchanged = false;
      for (Map.Entry<String, Closure> e : fns.entrySet()) {
        String k = e.getKey();
        if (!Boolean.TRUE.equals(leafMulti.get(k))) {
          continue;
        }
        Scan scan = new Scan(fns, pure, conFields);
        scan.multiNow = leafMulti;
        scan.calledKeys = called;
        scan.leafNow = leaf;
        scan.recNow = rec;
        boolean bodyOk = scan.unboxedPure(e.getValue().body(), scopes.get(e.getKey()),
            new HashSet<>(), false);
        String bodyRefusal = scan.refusal;
        boolean ok = bodyOk && shapeAgrees(scan, e.getValue(), multiDecl.get(k));
        if (!ok) {
          leafMulti.put(k, false);
          if (!bodyOk) {
            layers.put(k,
                bodyRefusal == null ? "MULTI_BODY" : "MULTI_BODY:" + bodyRefusal);
          } else {
            layers.put(k, "MULTI_SHAPE");
          }
          lchanged = true;
        } else {
          multiGuarded.put(k, scan.sawGuarded);
        }
      }
    }
    // W23: recursive multi members (the $pureRec-with-carrier flavor).
    Map<String, Boolean> multiRec =
        pureRecMultiScc(fns, callers, multi, cyclic, leafMulti, msucc, mcomp, called, blocked,
            conFields, pure, leaf, rec, multiGuarded, exported, layers);
    Map<String, Verdict> out = LinkedHashMap.newLinkedHashMap(fns.size());
    for (String k : fns.keySet()) {
      // W20-4: a guarded leaf needs the abort cell exactly when it is
      // emitted as a $pure worker (a $pureRec member carries its own cell).
      boolean g = Boolean.TRUE.equals(leaf.get(k)) && Boolean.TRUE.equals(guarded.get(k));
      List<Rep> lanes = null;
      boolean r = Boolean.TRUE.equals(rec.get(k));
      if (Boolean.TRUE.equals(leafMulti.get(k))) {
        lanes = multiDecl.get(k);
        g = Boolean.TRUE.equals(multiGuarded.get(k));
        r = false;
      } else if (Boolean.TRUE.equals(multiRec.get(k))) {
        lanes = multiDecl.get(k);
        r = true;
      }
      out.put(k,
          new Verdict(pure.get(k), leaf.get(k), sig.get(k), wordRes.get(k), r, g, lanes));
    }
    // WO-NOFIB-JVMDIRECT-UNLOCK: opt-in refusal histogram (one line per
    // top-level closure). Disabled by default; when disabled no file is
    // touched and verdicts are unchanged. Outcomes mirror the verdict bits
    // exactly: admitted workers name their family, refusals name the first
    // failing structural gate (single track first, multi track for
    // multi-result closures).
    if (RefusalHistogram.enabled()) {
      for (String k : fns.keySet()) {
        RefusalHistogram.record("pure", module, k,
            pureOutcome(k, out.get(k), multiDecl, layers, scanRefusal));
      }
    }
    return out;
  }

  /**
   * WO-NOFIB-JVMDIRECT-UNLOCK: histogram outcome for one closure, derived
   * from its verdict plus the first-failing gate recorded during analysis.
   * Multi-result closures are judged on the multi track only (their
   * single-result bits are degenerate by construction); all others on the
   * single track.
   */
  private static String pureOutcome(
      String k, Verdict v, Map<String, List<Rep>> multiDecl,
      Map<String, String> layers, Map<String, String> scanRefusal) {
    if (v == null) {
      return "REFUSED:UNKNOWN";
    }
    if (multiDecl.get(k) != null) {
      if (v.unboxed()) {
        return "ADMITTED:$unboxed";
      }
      if (v.pureRec()) {
        return "ADMITTED:$pureRec(multi)";
      }
      return "REFUSED:" + layers.getOrDefault(k, "MULTI");
    }
    if (v.pureRec()) {
      return "ADMITTED:$pureRec";
    }
    if (v.leaf() && v.pureSig()) {
      return "ADMITTED:$pure";
    }
    if (!v.pureStack()) {
      String r = scanRefusal.get(k);
      return r == null ? "REFUSED:IMPURE" : "REFUSED:IMPURE:" + r;
    }
    if (!v.leaf()) {
      String layer = layers.get(k);
      if (layer != null && layer.startsWith("PURE_REC")) {
        return "REFUSED:" + layer;
      }
      return "REFUSED:HAS_CALLS";
    }
    return "REFUSED:BAD_SIG";
  }

  /**
   * W23: one purity + lane-agreement probe for a multi candidate against
   * the current admission map (shared by the fixpoints above). Runs the
   * body with {@code allowRec} linkage and requires the structural lanes
   * to land on the declared carrier shape.
   */
  private static boolean multiCandidateOk(
      Map<String, Closure> fns,
      Map<String, Boolean> pure,
      Map<String, Boolean> leaf,
      Map<String, Boolean> rec,
      Set<String> called,
      Function<String, List<Rep>> conFields,
      Map<String, Boolean> multiNow,
      Closure cl,
      boolean allowRec,
      String[] refusalOut) {
    Scan scan = new Scan(fns, pure, conFields);
    scan.multiNow = multiNow;
    scan.calledKeys = called;
    scan.leafNow = leaf;
    scan.recNow = rec;
    if (!scan.unboxedPure(cl.body(), scan.scopeFor(cl), new HashSet<>(), allowRec)) {
      if (refusalOut != null && refusalOut.length > 0) {
        refusalOut[0] = scan.refusal;
      }
      return false;
    }
    List<Rep> lanes = scan.unboxedLanes(cl.body(), scan.scopeFor(cl));
    List<Rep> decl = multiResult(cl);
    if (lanes == null || decl == null) {
      return false;
    }
    CarrierShape have = carrierShapeFor(lanes);
    CarrierShape want = carrierShapeFor(decl);
    return have != null && have.equals(want);
  }

  /** W23: lane agreement of a structural probe against the declared lanes. */
  private static boolean shapeAgrees(Scan scan, Closure cl, List<Rep> decl) {
    List<Rep> lanes = scan.unboxedLanes(cl.body(), scan.scopeFor(cl));
    if (lanes == null || decl == null) {
      return false;
    }
    CarrierShape have = carrierShapeFor(lanes);
    CarrierShape want = carrierShapeFor(decl);
    return have != null && have.equals(want);
  }

  /**
   * W23: admit depth-bounded {@code $pureRec} workers with a carrier
   * return for recursive multi-result SCCs. Mirrors {@link #pureRecScc}:
   * a member is a purity-admitted multi candidate on a call cycle whose
   * declared lanes are word/double-only (no reference lanes ride
   * speculative Java locals, the {@code $pureRec} single rule), every
   * nested call re-validates against the current admission (fellow member,
   * pure {@code $pure} leaf, emitted acyclic multi leaf, or {@code
   * $pureRec} single), and the SCC has a caller outside itself (otherwise
   * it keeps the eager path and no worker is emitted).
   */
  private static Map<String, Boolean> pureRecMultiScc(
      Map<String, Closure> fns,
      Map<String, Closure> callers,
      Map<String, Boolean> multi,
      Map<String, Boolean> cyclic,
      Map<String, Boolean> leafMulti,
      Map<String, Set<String>> succ,
      Map<String, Integer> comp,
      Set<String> called,
      Predicate<String> blocked,
      Function<String, List<Rep>> conFields,
      Map<String, Boolean> pure,
      Map<String, Boolean> leaf,
      Map<String, Boolean> rec,
      Map<String, Boolean> multiGuarded,
      Set<String> exported,
      Map<String, String> layers) {
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    Map<String, Boolean> out = LinkedHashMap.newLinkedHashMap(fns.size());
    for (String k : fns.keySet()) {
      out.put(k, false);
    }
    Map<String, Boolean> admit = LinkedHashMap.newLinkedHashMap(fns.size());
    for (String k : fns.keySet()) {
      boolean cand = Boolean.TRUE.equals(multi.get(k)) && Boolean.TRUE.equals(cyclic.get(k))
          && !blocked.test(k);
      String gate = null;
      if (cand) {
        List<Rep> decl = multiResult(fns.get(k));
        if (decl == null) {
          cand = false;
          gate = "MULTI_REC_NO_DECL";
        } else {
          for (Rep r : decl) {
            if (r.isRef()) {
              cand = false;
              gate = "MULTI_REC_REF_DECL";
              break;
            }
          }
        }
      } else if (Boolean.TRUE.equals(multi.get(k))) {
        gate = !Boolean.TRUE.equals(cyclic.get(k)) ? "MULTI_REC_ACYCLIC" : "MULTI_REC_BLOCKED";
      }
      if (gate != null) {
        layers.put(k, gate);
      }
      admit.put(k, cand);
    }
    boolean changed = true;
    while (changed) {
      changed = false;
      for (String k : fns.keySet()) {
        if (!Boolean.TRUE.equals(admit.get(k))) {
          continue;
        }
        Map<String, Boolean> now = new LinkedHashMap<>(leafMulti);
        for (Map.Entry<String, Boolean> e : admit.entrySet()) {
          if (Boolean.TRUE.equals(e.getValue())) {
            now.put(e.getKey(), true);
          }
        }
        Scan scan = new Scan(fns, pure, conFields);
        scan.multiNow = now;
        scan.calledKeys = called;
        scan.leafNow = leaf;
        scan.recNow = rec;
        Closure cl = fns.get(k);
        boolean bodyOk = scan.unboxedPure(cl.body(), scan.scopeFor(cl), new HashSet<>(), true);
        String bodyRefusal = scan.refusal;
        boolean ok = bodyOk && shapeAgrees(scan, cl, multiResult(cl));
        if (!ok) {
          admit.put(k, false);
          if (!bodyOk) {
            layers.put(k,
                bodyRefusal == null ? "MULTI_REC_BODY" : "MULTI_REC_BODY:" + bodyRefusal);
          } else {
            layers.put(k, "MULTI_REC_SHAPE");
          }
          changed = true;
        } else {
          multiGuarded.put(k, scan.sawGuarded);
        }
      }
    }
    if (!admit.containsValue(true)) {
      return out;
    }
    // External-caller gate at SCC granularity (mirrors pureRecScc): an SCC
    // is emitted when any member has a caller outside itself.
    Map<String, Set<String>> callerSucc = LinkedHashMap.newLinkedHashMap(callers.size());
    for (Map.Entry<String, Closure> e : callers.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), fns, edges);
      callerSucc.put(e.getKey(), edges);
    }
    Map<Integer, Boolean> compExternal = new HashMap<>(fns.size());
    for (Map.Entry<String, Set<String>> e : callerSucc.entrySet()) {
      for (String t : e.getValue()) {
        if (!Boolean.TRUE.equals(admit.get(t))) {
          continue;
        }
        Integer tc = comp.get(t);
        Integer cc = comp.get(e.getKey());
        if (tc == null || cc == null || !tc.equals(cc)) {
          compExternal.put(tc, true);
        }
      }
    }
    // W23: exported members are callable cross-module (ImportBootstrap),
    // so their SCC counts as externally called even with no same-module
    // caller outside it.
    if (exported != null) {
      for (String k : fns.keySet()) {
        if (Boolean.TRUE.equals(admit.get(k)) && exported.contains(k)) {
          compExternal.put(comp.get(k), true);
        }
      }
    }
    for (String k : fns.keySet()) {
      if (Boolean.TRUE.equals(admit.get(k))
          && Boolean.TRUE.equals(compExternal.get(comp.get(k)))) {
        out.put(k, true);
      } else if (Boolean.TRUE.equals(admit.get(k))) {
        layers.put(k, "MULTI_REC_INTERNAL");
      }
    }
    return out;
  }

  /**
   * W16-5a: admit depth-bounded {@code $pureRec} workers for self/mutually
   * recursive pure scalar SCCs. A member is admitted when its body is pure,
   * its signature fits the raw convention with a word (non-reference)
   * result lane, its value lane agrees with the declared result, it is not
   * blocked by a substitution lane, it sits on a call cycle, every call
   * target is either a pure leaf (same-module raw {@code $pure} worker) or
   * a fellow admitted SCC member, and the SCC has at least one caller
   * outside itself (otherwise the SCC keeps the eager {@code $direct} path
   * and no worker is emitted).
   */
  private static Map<String, Boolean> pureRecScc(
      Map<String, Closure> fns,
      Map<String, Closure> callers,
      Map<String, Boolean> pure,
      Map<String, Boolean> leaf,
      Map<String, Boolean> sig,
      Map<String, Rep> bodyLane,
      Predicate<String> blocked,
      Function<String, List<Rep>> conFields,
      Map<String, String> layers) {
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    Map<String, Boolean> rec = LinkedHashMap.newLinkedHashMap(fns.size());
    for (String k : fns.keySet()) {
      rec.put(k, false);
    }
    // Forward call edges restricted to same-module FUNCTION targets.
    Map<String, Set<String>> succ = LinkedHashMap.newLinkedHashMap(fns.size());
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), fns, edges);
      succ.put(e.getKey(), edges);
    }
    // Candidate nodes for the SCC pass: pure, raw signature, lane-agreed,
    // unblocked. Everything else can never host a worker.
    Set<String> nodes = new HashSet<>(fns.size());
    for (String k : fns.keySet()) {
      if (!Boolean.TRUE.equals(pure.get(k))) {
        layers.put(k, "PURE_REC_IMPURE");
        continue;
      }
      if (!Boolean.TRUE.equals(sig.get(k))) {
        layers.put(k, "PURE_REC_BAD_SIG");
        continue;
      }
      if (blocked.test(k)) {
        layers.put(k, "PURE_REC_BLOCKED");
        continue;
      }
      Rep declared = singleResult(fns.get(k));
      Rep lane = bodyLane.get(k);
      if (lane == null || declared == null || lane.isRef() != declared.isRef()) {
        layers.put(k, "PURE_REC_LANE_MISMATCH");
        continue;
      }
      // W16-5a: $pureRec admits word lanes only (raw long registers). A
      // reference result would thread live lifted closures through
      // speculative Java locals that the abort path discards, and absorbing
      // explicit-stack frames would break protected oracles that count them
      // (Wave14 ping/pong materializes every frame); lifted recursion keeps
      // the eager $direct path, for which $pure leaves already cover refs.
      if (lane.isRef()) {
        layers.put(k, "PURE_REC_REF_RESULT");
        continue;
      }
      nodes.add(k);
    }
    Map<String, Integer> comp = strongComponents(nodes, succ);
    Map<Integer, Integer> compSize = new HashMap<>(nodes.size());
    for (int c : comp.values()) {
      compSize.put(c, compSize.getOrDefault(c, 0) + 1);
    }
    // A member is cyclic when its component is non-trivial or it calls itself.
    Map<String, Boolean> cyclic = LinkedHashMap.newLinkedHashMap(nodes.size());
    for (String k : nodes) {
      boolean selfLoop = succ.getOrDefault(k, Set.of()).contains(k);
      cyclic.put(k, selfLoop || compSize.getOrDefault(comp.get(k), 0) > 1);
    }
    // Greatest fixpoint: a cyclic candidate stays admitted exactly when every
    // call target is a pure raw-signature leaf or a fellow admitted member.
    Map<String, Boolean> admit = LinkedHashMap.newLinkedHashMap(fns.size());
    for (String k : fns.keySet()) {
      admit.put(k, nodes.contains(k) && Boolean.TRUE.equals(cyclic.get(k)));
    }
    changedFixpoint(fns, succ, leaf, sig, blocked, comp, admit, layers);
    // w279-s2b: no early return when no cyclic member admits: acyclic
    // nested-helper chains below still need callerSucc/compExternal.
    // External-caller gate at SCC granularity: an SCC is emitted when any
    // member has a caller outside the SCC (a THUNK/CAF caller, a driver, or
    // a member of another SCC). A self-contained SCC keeps eager $direct.
    Map<String, Set<String>> callerSucc = LinkedHashMap.newLinkedHashMap(callers.size());
    for (Map.Entry<String, Closure> e : callers.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), fns, edges);
      callerSucc.put(e.getKey(), edges);
    }
    Map<Integer, Boolean> compExternal = new HashMap<>(fns.size());
    for (Map.Entry<String, Set<String>> e : callerSucc.entrySet()) {
      for (String t : e.getValue()) {
        if (!Boolean.TRUE.equals(admit.get(t))) {
          continue;
        }
        Integer tc = comp.get(t);
        Integer cc = comp.get(e.getKey());
        if (tc == null || cc == null || !tc.equals(cc)) {
          compExternal.put(tc, true);
        }
      }
    }
    for (String k : fns.keySet()) {
      if (Boolean.TRUE.equals(admit.get(k))
          && Boolean.TRUE.equals(compExternal.get(comp.get(k)))) {
        rec.put(k, true);
      } else if (Boolean.TRUE.equals(admit.get(k))) {
        layers.put(k, "PURE_REC_INTERNAL");
      }
    }
    // w279-s2b: acyclic nested pure numeric helpers (spectral-norm
    // at/au/av-style wrappers, fannkuch-style perm helpers) previously got
    // no worker at all: not leaves (they call), not cyclic (no $pureRec).
    // Admit them under the same $pureRec contract when every target is a
    // $pure leaf, an admitted cyclic member, or a fellow admitted acyclic
    // wrapper, the chain stays within MAX_ACYCLIC_PURE_CHAIN, and an
    // outside caller exists. Fellow calls pass depth-1 (INV-STACK-004).
    admitAcyclicPureChains(fns, succ, callerSucc, comp, cyclic, nodes, leaf, sig, blocked,
        rec, layers);
    return rec;
  }

  /** w279-s2b: least-fixpoint acyclic-chain admission (see {@link #pureRecScc}). */
  private static void admitAcyclicPureChains(
      Map<String, Closure> fns,
      Map<String, Set<String>> succ,
      Map<String, Set<String>> callerSucc,
      Map<String, Integer> comp,
      Map<String, Boolean> cyclic,
      Set<String> nodes,
      Map<String, Boolean> leaf,
      Map<String, Boolean> sig,
      Predicate<String> blocked,
      Map<String, Boolean> rec,
      Map<String, String> layers) {
    Map<String, Integer> depth = new HashMap<>();
    boolean changed = true;
    while (changed) {
      changed = false;
      for (String m : fns.keySet()) {
        if (Boolean.TRUE.equals(rec.get(m)) || !nodes.contains(m)
            || Boolean.TRUE.equals(cyclic.get(m)) || Boolean.TRUE.equals(leaf.get(m))) {
          continue;
        }
        Set<String> targets = succ.getOrDefault(m, Set.of());
        if (targets.isEmpty()) {
          continue;
        }
        int d = 0;
        boolean ok = true;
        for (String t : targets) {
          if (Boolean.TRUE.equals(rec.get(t))) {
            d = Math.max(d, depth.getOrDefault(t, 0));
          } else if (Boolean.TRUE.equals(leaf.get(t)) && Boolean.TRUE.equals(sig.get(t))
              && !blocked.test(t)) {
            // Terminal $pure leaf: depth 0, no depth charge at the call.
          } else {
            ok = false;
            break;
          }
        }
        if (!ok || depth.containsKey(m)) {
          continue;
        }
        if (d + 1 > MAX_ACYCLIC_PURE_CHAIN) {
          layers.put(m, "PURE_REC_ACYCLIC_DEPTH");
          continue;
        }
        if (!acyclicHasExternalCaller(m, comp, succ, callerSucc)) {
          layers.put(m, "PURE_REC_ACYCLIC_INTERNAL");
          continue;
        }
        depth.put(m, d + 1);
        rec.put(m, true);
        changed = true;
      }
    }
  }

  /** w279-s2b: outside-component caller test for an acyclic singleton. */
  private static boolean acyclicHasExternalCaller(
      String m,
      Map<String, Integer> comp,
      Map<String, Set<String>> succ,
      Map<String, Set<String>> callerSucc) {
    Integer cm = comp.get(m);
    for (Map.Entry<String, Set<String>> e : callerSucc.entrySet()) {
      if (e.getValue().contains(m) && !equalsComp(comp.get(e.getKey()), cm)) {
        return true;
      }
    }
    for (Map.Entry<String, Set<String>> e : succ.entrySet()) {
      if (e.getValue().contains(m) && !equalsComp(comp.get(e.getKey()), cm)) {
        return true;
      }
    }
    return false;
  }

  private static boolean equalsComp(Integer a, Integer b) {
    return a != null && a.equals(b);
  }

  /** Greatest-fixpoint pruning for {@code $pureRec} admission (see above). */
  private static void changedFixpoint(
      Map<String, Closure> fns,
      Map<String, Set<String>> succ,
      Map<String, Boolean> leaf,
      Map<String, Boolean> sig,
      Predicate<String> blocked,
      Map<String, Integer> comp,
      Map<String, Boolean> admit,
      Map<String, String> layers) {
    boolean changed = true;
    while (changed) {
      changed = false;
      for (String m : fns.keySet()) {
        if (!Boolean.TRUE.equals(admit.get(m))) {
          continue;
        }
        for (String t : succ.getOrDefault(m, Set.of())) {
          boolean ok;
          Integer cm = comp.get(m);
          Integer ct = comp.get(t);
          boolean fellow;
          if (cm != null && cm.equals(ct)) {
            fellow = true;
            ok = Boolean.TRUE.equals(admit.get(t));
          } else {
            fellow = false;
            ok = Boolean.TRUE.equals(leaf.get(t))
                && Boolean.TRUE.equals(sig.get(t))
                && !blocked.test(t);
          }
          if (!ok) {
            admit.put(m, false);
            layers.put(m, (fellow ? "PURE_REC_FELLOW_UNADMITTED:" : "PURE_REC_NONLEAF_TARGET:") + t);
            changed = true;
            break;
          }
        }
      }
    }
  }

  /**
   * Iterative Tarjan SCC over {@code nodes} following {@code succ} edges
   * (targets outside {@code nodes} are ignored). Returns the component id
   * per node. Iterative so large modules cannot overflow the analyzer's own
   * Java stack.
   */
  private static Map<String, Integer> strongComponents(
      Set<String> nodes, Map<String, Set<String>> succ) {
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    Map<String, Integer> index = new HashMap<>(nodes.size());
    Map<String, Integer> low = new HashMap<>(nodes.size());
    Map<String, Integer> comp = new HashMap<>(nodes.size());
    Deque<String> stack = new ArrayDeque<>(nodes.size());
    Set<String> onStack = new HashSet<>(nodes.size());
    int[] next = {0};
    int[] ncomp = {0};
    record Frame(String v, java.util.Iterator<String> it) {}
    for (String root : nodes) {
      if (index.containsKey(root)) {
        continue;
      }
      index.put(root, next[0]);
      low.put(root, next[0]);
      next[0]++;
      stack.push(root);
      onStack.add(root);
      Deque<Frame> work = new ArrayDeque<>();
      work.push(new Frame(root, succ.getOrDefault(root, Set.of()).iterator()));
      while (!work.isEmpty()) {
        Frame f = work.peek();
        if (f.it().hasNext()) {
          String w = f.it().next();
          if (!nodes.contains(w)) {
            continue;
          }
          if (!index.containsKey(w)) {
            index.put(w, next[0]);
            low.put(w, next[0]);
            next[0]++;
            stack.push(w);
            onStack.add(w);
            work.push(new Frame(w, succ.getOrDefault(w, Set.of()).iterator()));
          } else if (onStack.contains(w)) {
            low.put(f.v(), Math.min(low.get(f.v()), index.get(w)));
          }
        } else {
          work.pop();
          if (!work.isEmpty()) {
            String parent = work.peek().v();
            low.put(parent, Math.min(low.get(parent), low.get(f.v())));
          }
          if (low.get(f.v()).equals(index.get(f.v()))) {
            int c = ncomp[0]++;
            String w;
            do {
              w = stack.pop();
              onStack.remove(w);
              comp.put(w, c);
            } while (!w.equals(f.v()));
          }
        }
      }
    }
    return comp;
  }

  /** Single non-void result rep of a closure, or null. */
  private static Rep singleResult(Closure cl) {
    if (cl.typeReps() == null) {
      return null;
    }
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    List<Rep> rs = new ArrayList<>(cl.typeReps().size());
    for (Rep r : cl.typeReps()) {
      if (!r.isVoid()) {
        rs.add(r);
      }
    }
    return rs.size() == 1 ? rs.get(0) : null;
  }

  /**
   * W23: true for a zero-width formal: {@code null}, empty, or all-{@code
   * VOID} reps (e.g. a {@code State#} token after unarisation). Such
   * parameters carry no JVM lane: they are elided from worker descriptors
   * while staying bound in scope.
   */
  static boolean isVoidBinder(Binder b) {
    if (b == null || b.reps() == null || b.reps().isEmpty()) {
      return true;
    }
    for (Rep r : b.reps()) {
      if (!r.isVoid()) {
        return false;
      }
    }
    return true;
  }

  /** W23: non-void formal reps of a closure, in order (voids elided). */
  static List<Rep> nonVoidFormals(Closure cl) {
    if (cl.args() == null) {
      return List.of();
    }
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    List<Rep> out = new ArrayList<>(cl.args().size());
    for (Binder a : cl.args()) {
      if (isVoidBinder(a)) {
        continue;
      }
      if (a.reps() != null && a.reps().size() == 1) {
        out.add(a.reps().get(0));
      }
    }
    return List.copyOf(out);
  }

  /** Whether the closure's formals fit the raw worker convention (shared by single and multi). */
  private static boolean pureFormals(Closure cl) {
    int nonVoid = 0;
    for (Binder a : cl.args()) {
      if (isVoidBinder(a)) {
        continue;
      }
      if (a.reps() == null || a.reps().size() != 1 || a.reps().get(0).isVoid()) {
        return false;
      }
      Rep.Kind k = a.reps().get(0).kind();
      if (!isWordKind(k) && !isOpaqueWordKind(k) && !isNarrowWordKind(k) && !isRefKind(k)
          && !isFloatKind(k)) {
        return false;
      }
      nonVoid++;
      if (nonVoid > 8) {
        return false;
      }
    }
    return true;
  }

  /** Whether the closure's signature fits the raw {@code $pure} convention. */
  private static boolean pureSig(Closure cl) {
    if (!pureFormals(cl)) {
      return false;
    }
    Rep r = singleResult(cl);
    if (r == null) {
      return false;
    }
    Rep.Kind k = r.kind();
    return isWordKind(k) || isOpaqueWordKind(k) || isNarrowWordKind(k) || isRefKind(k)
        || isFloatKind(k);
  }

  /**
   * W23: one lane of a multi-result carrier. {@code WORD} covers every
   * 64-bit word lane ({@code INT}, {@code WORD}, {@code INT64}, {@code
   * WORD64}; all ride a JVM {@code long}), {@code DOUBLE} the native float
   * lane, {@code REF} the lifted reference lane.
   */
  enum UnboxedLane {
    WORD, DOUBLE, REF
  }

  /**
   * W23: an admitted multi-result carrier shape: simple carrier name plus
   * lane list in order. The shapes mirror {@code ghcjvm.rts.UnboxedRet}
   * exactly (Track E: every word/double scalar combination at arities 2-4
   * plus the double+reference 2-lane pairs; reference lanes only in the
   * Wave 23 positions).
   */
  record CarrierShape(String name, List<UnboxedLane> lanes) {}

  /** W23: every multi-result carrier shape, in a fixed emission order. */
  static final List<CarrierShape> CARRIER_SHAPES = List.of(
      new CarrierShape("RetWW", List.of(UnboxedLane.WORD, UnboxedLane.WORD)),
      new CarrierShape("RetWWW",
          List.of(UnboxedLane.WORD, UnboxedLane.WORD, UnboxedLane.WORD)),
      new CarrierShape("RetWWWW", List.of(UnboxedLane.WORD, UnboxedLane.WORD, UnboxedLane.WORD,
          UnboxedLane.WORD)),
      new CarrierShape("RetWD", List.of(UnboxedLane.WORD, UnboxedLane.DOUBLE)),
      new CarrierShape("RetDW", List.of(UnboxedLane.DOUBLE, UnboxedLane.WORD)),
      new CarrierShape("RetDD", List.of(UnboxedLane.DOUBLE, UnboxedLane.DOUBLE)),
      new CarrierShape("RetWR", List.of(UnboxedLane.WORD, UnboxedLane.REF)),
      new CarrierShape("RetRW", List.of(UnboxedLane.REF, UnboxedLane.WORD)),
      new CarrierShape("RetW2R1",
          List.of(UnboxedLane.WORD, UnboxedLane.WORD, UnboxedLane.REF)),
      new CarrierShape("RetRWW",
          List.of(UnboxedLane.REF, UnboxedLane.WORD, UnboxedLane.WORD)),
      new CarrierShape("RetWRR",
          List.of(UnboxedLane.WORD, UnboxedLane.REF, UnboxedLane.REF)),
      new CarrierShape("RetRRW",
          List.of(UnboxedLane.REF, UnboxedLane.REF, UnboxedLane.WORD)),
      new CarrierShape("RetRR", List.of(UnboxedLane.REF, UnboxedLane.REF)),
      new CarrierShape("RetRRR", List.of(UnboxedLane.REF, UnboxedLane.REF, UnboxedLane.REF)),
      new CarrierShape("RetRRRR", List.of(UnboxedLane.REF, UnboxedLane.REF, UnboxedLane.REF,
          UnboxedLane.REF)),
      // Track E: double+reference 2-lane pairs (completing the 2-lane square).
      new CarrierShape("RetDR", List.of(UnboxedLane.DOUBLE, UnboxedLane.REF)),
      new CarrierShape("RetRD", List.of(UnboxedLane.REF, UnboxedLane.DOUBLE)),
      // Track E: full word/double scalar cube at arity 3.
      new CarrierShape("RetDDD",
          List.of(UnboxedLane.DOUBLE, UnboxedLane.DOUBLE, UnboxedLane.DOUBLE)),
      new CarrierShape("RetWWD",
          List.of(UnboxedLane.WORD, UnboxedLane.WORD, UnboxedLane.DOUBLE)),
      new CarrierShape("RetWDW",
          List.of(UnboxedLane.WORD, UnboxedLane.DOUBLE, UnboxedLane.WORD)),
      new CarrierShape("RetDWW",
          List.of(UnboxedLane.DOUBLE, UnboxedLane.WORD, UnboxedLane.WORD)),
      new CarrierShape("RetWDD",
          List.of(UnboxedLane.WORD, UnboxedLane.DOUBLE, UnboxedLane.DOUBLE)),
      new CarrierShape("RetDWD",
          List.of(UnboxedLane.DOUBLE, UnboxedLane.WORD, UnboxedLane.DOUBLE)),
      new CarrierShape("RetDDW",
          List.of(UnboxedLane.DOUBLE, UnboxedLane.DOUBLE, UnboxedLane.WORD)),
      // Track E: full word/double scalar cube at arity 4.
      new CarrierShape("RetDDDD", List.of(UnboxedLane.DOUBLE, UnboxedLane.DOUBLE,
          UnboxedLane.DOUBLE, UnboxedLane.DOUBLE)),
      new CarrierShape("RetDWWW", List.of(UnboxedLane.DOUBLE, UnboxedLane.WORD,
          UnboxedLane.WORD, UnboxedLane.WORD)),
      new CarrierShape("RetWDWW", List.of(UnboxedLane.WORD, UnboxedLane.DOUBLE,
          UnboxedLane.WORD, UnboxedLane.WORD)),
      new CarrierShape("RetWWDW", List.of(UnboxedLane.WORD, UnboxedLane.WORD,
          UnboxedLane.DOUBLE, UnboxedLane.WORD)),
      new CarrierShape("RetWWWD", List.of(UnboxedLane.WORD, UnboxedLane.WORD,
          UnboxedLane.WORD, UnboxedLane.DOUBLE)),
      new CarrierShape("RetDDWW", List.of(UnboxedLane.DOUBLE, UnboxedLane.DOUBLE,
          UnboxedLane.WORD, UnboxedLane.WORD)),
      new CarrierShape("RetDWDW", List.of(UnboxedLane.DOUBLE, UnboxedLane.WORD,
          UnboxedLane.DOUBLE, UnboxedLane.WORD)),
      new CarrierShape("RetDWWD", List.of(UnboxedLane.DOUBLE, UnboxedLane.WORD,
          UnboxedLane.WORD, UnboxedLane.DOUBLE)),
      new CarrierShape("RetWDDW", List.of(UnboxedLane.WORD, UnboxedLane.DOUBLE,
          UnboxedLane.DOUBLE, UnboxedLane.WORD)),
      new CarrierShape("RetWDWD", List.of(UnboxedLane.WORD, UnboxedLane.DOUBLE,
          UnboxedLane.WORD, UnboxedLane.DOUBLE)),
      new CarrierShape("RetWWDD", List.of(UnboxedLane.WORD, UnboxedLane.WORD,
          UnboxedLane.DOUBLE, UnboxedLane.DOUBLE)),
      new CarrierShape("RetDDDW", List.of(UnboxedLane.DOUBLE, UnboxedLane.DOUBLE,
          UnboxedLane.DOUBLE, UnboxedLane.WORD)),
      new CarrierShape("RetDDWD", List.of(UnboxedLane.DOUBLE, UnboxedLane.DOUBLE,
          UnboxedLane.WORD, UnboxedLane.DOUBLE)),
      new CarrierShape("RetDWDD", List.of(UnboxedLane.DOUBLE, UnboxedLane.WORD,
          UnboxedLane.DOUBLE, UnboxedLane.DOUBLE)),
      new CarrierShape("RetWDDD", List.of(UnboxedLane.WORD, UnboxedLane.DOUBLE,
          UnboxedLane.DOUBLE, UnboxedLane.DOUBLE)));

  /**
   * B3: precomputed carrier tables. Every admitted shape builds its runtime
   * {@link ClassDesc} (one string concat plus one constant-API parse) and its
   * {@code <init>} descriptor once at class init; per-call lowering pays one
   * memo probe instead of a concat, a parse, a scan, and a fresh descriptor.
   * The tables hold exactly the descriptors the old per-call shape built, so
   * emitted constant-pool entries and linkage are unchanged.
   */
  private static final class CarrierTables {
    /** Carrier class per admitted shape. */
    static final Map<CarrierShape, ClassDesc> CLASS_BY_SHAPE = buildClassByShape();

    /** Carrier {@code <init>} descriptor per shape ({@code (lanes..) -> void}). */
    static final Map<CarrierShape, MethodTypeDesc> INIT_MT_BY_SHAPE = buildInitMtByShape();

    /**
     * Lane-list to shape memo. Keys are immutable snapshots (free when the
     * caller already passes an immutable list); the distinct lane lists are
     * bounded by the admitted shapes, so the memo stays tiny even in a
     * long-lived compiler daemon.
     */
    static final ConcurrentHashMap<List<Rep>, CarrierShape> SHAPE_BY_LANES =
        new ConcurrentHashMap<>();

    private static Map<CarrierShape, ClassDesc> buildClassByShape() {
      Map<CarrierShape, ClassDesc> m = new LinkedHashMap<>();
      for (CarrierShape shape : CARRIER_SHAPES) {
        m.put(shape, ClassDesc.of("ghcjvm.rts.UnboxedRet$" + shape.name()));
      }
      return Map.copyOf(m);
    }

    private static ClassDesc laneDesc(UnboxedLane lane) {
      return switch (lane) {
        case WORD -> CD_long;
        case DOUBLE -> CD_double;
        case REF -> CD_Object;
      };
    }

    private static Map<CarrierShape, MethodTypeDesc> buildInitMtByShape() {
      Map<CarrierShape, MethodTypeDesc> m = new LinkedHashMap<>();
      for (CarrierShape shape : CARRIER_SHAPES) {
        List<UnboxedLane> lanes = shape.lanes();
        ClassDesc[] params = new ClassDesc[lanes.size()];
        for (int i = 0; i < lanes.size(); i++) {
          params[i] = laneDesc(lanes.get(i));
        }
        m.put(shape, MethodTypeDesc.of(CD_void, params));
      }
      return Map.copyOf(m);
    }
  }

  /**
   * W23: the carrier lane of one result rep, or null when the kind cannot
   * ride a carrier. Only 64-bit word lanes, the native {@code DOUBLE} lane,
   * and lifted reference lanes are admitted ({@code FLOAT}, narrow, boxed,
   * address, and vector lanes keep the eager path, fail-closed).
   */
  static UnboxedLane carrierLane(Rep r) {
    if (r == null || r.isVoid()) {
      return null;
    }
    return switch (r.kind()) {
      case INT, WORD, INT64, WORD64, INT8, INT16, INT32, WORD8, WORD16, WORD32 ->
          UnboxedLane.WORD;
      case DOUBLE -> UnboxedLane.DOUBLE;
      case LIFTED, UNLIFTED -> UnboxedLane.REF;
      default -> null;
    };
  }

  /**
   * W23: the carrier shape of a non-void lane list (order-sensitive), or
   * null. Both declared result reps and structural body lanes canonicalize
   * through this one function, so the admission comparison is exact.
   */
  static CarrierShape carrierShapeFor(List<Rep> reps) {
    if (reps == null || reps.size() < 2 || reps.size() > 4) {
      return null;
    }
    // B3: memoize the scan; the snapshot is free for immutable lane lists.
    List<Rep> key = List.copyOf(reps);
    CarrierShape hit = CarrierTables.SHAPE_BY_LANES.get(key);
    if (hit != null) {
      return hit;
    }
    CarrierShape shape = carrierShapeForUncached(key);
    if (shape != null) {
      CarrierTables.SHAPE_BY_LANES.put(key, shape);
    }
    return shape;
  }

  /** B3: the unmemoized scan behind {@link #carrierShapeFor}. */
  private static CarrierShape carrierShapeForUncached(List<Rep> reps) {
    List<UnboxedLane> lanes = new ArrayList<>(reps.size());
    for (Rep r : reps) {
      UnboxedLane lane = carrierLane(r);
      if (lane == null) {
        return null;
      }
      lanes.add(lane);
    }
    for (CarrierShape shape : CARRIER_SHAPES) {
      if (shape.lanes().equals(lanes)) {
        return shape;
      }
    }
    return null;
  }

  /**
   * W23: the runtime carrier class for a lane list, or null when no
   * admitted shape matches. Callers on both the emission side (worker
   * descriptors, constructor calls, field reads) and the call-site side
   * canonicalize through this one function.
   */
  static ClassDesc carrierClassFor(List<Rep> lanes) {
    CarrierShape shape = carrierShapeFor(lanes);
    if (shape == null) {
      return null;
    }
    // B3: the precomputed table holds exactly the descriptor the old
    // per-call shape built.
    return CarrierTables.CLASS_BY_SHAPE.get(shape);
  }

  /**
   * W23: the declared non-void result lanes of a multi-result closure, or
   * null when the closure is not multi-result. Zero-width {@code State#}
   * lanes ({@code VOID}) are filtered: after unarisation a {@code (# s, a,
   * b #)} tuple carries only the non-void payload lanes.
   */
  static List<Rep> multiResult(Closure cl) {
    if (cl.typeReps() == null) {
      return null;
    }
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    List<Rep> rs = new ArrayList<>(cl.typeReps().size());
    for (Rep r : cl.typeReps()) {
      if (!r.isVoid()) {
        rs.add(r);
      }
    }
    if (rs.size() < 2 || rs.size() > 4 || carrierShapeFor(rs) == null) {
      return null;
    }
    return List.copyOf(rs);
  }

  /**
   * W23: whether the closure's signature fits the multi-result worker
   * convention: raw worker formals plus a declared carrier shape. The body
   * and recursion gates are checked by the multi fixpoint in {@link
   * #analyze}.
   */
  static boolean unboxedSig(Closure cl) {
    return pureFormals(cl) && multiResult(cl) != null;
  }

  /**
   * W23: whether one formal rep can cross a module boundary on an {@code
   * $unboxed} import site. The invokedynamic descriptor carries {@code
   * long} / {@code Object} lanes only (the {@code ImportBootstrap} lane
   * gate), so float-lane formals keep the eager path even when the local
   * worker exists.
   */
  static boolean importFormalOk(Rep r) {
    if (r == null || r.isVoid()) {
      return false;
    }
    return switch (r.kind()) {
      case INT, WORD, INT64, WORD64, LIFTED, UNLIFTED -> true;
      default -> false;
    };
  }

  /**
   * W23: true when a {@code ConE} builds a wired-in unboxed tuple ({@code
   * (#,#)}, {@code (#,,#)}, ...). Only the constructor name decides: GHC
   * wires tuples in at every arity with no runtime constructor object, so
   * the name is the whole contract (mirrors {@code
   * Admission.isWiredInUnboxedTupleName}).
   */
  static boolean isTupleConE(ConE c) {
    String name = c.con().name();
    if (name == null || name.length() < 4 || !name.startsWith("(#") || !name.endsWith("#)")) {
      return false;
    }
    for (int i = 2; i < name.length() - 2; i++) {
      if (name.charAt(i) != ',') {
        return false;
      }
    }
    return true;
  }

  /**
   * W23: true when tuple field {@code i} is zero-width (a {@code State#}
   * token after unarisation). Consults the parallel {@code arg_reps} when
   * the frontend filed them (null, empty, or all-{@code VOID} means void);
   * without filed reps the answer is conservatively false so admission
   * stays fail-closed.
   */
  static boolean isVoidTupleArg(ConE c, int i) {
    if (c.argReps() != null && i < c.argReps().size()) {
      List<Rep> r = c.argReps().get(i);
      if (r == null || r.isEmpty()) {
        return true;
      }
      for (Rep rep : r) {
        if (!rep.isVoid()) {
          return false;
        }
      }
      return true;
    }
    return false;
  }

  /**
   * Whether an expression is constructor-rooted (evaluates to a value, so
   * casing on it forces nothing). Only used for reference results.
   */
  private static boolean rootConE(Expr e) {
    if (e instanceof ConE) {
      return true;
    }
    if (e instanceof TickE t) {
      return rootConE(t.body());
    }
    if (e instanceof LetE l) {
      return !l.rec() && rootConE(l.body());
    }
    return false;
  }

  /**
   * W34AE: whether a closure body is exactly a saturated word-bit call
   * site (modulo ticks), mirroring {@link Codegen}'s wrapper index. A
   * same-module closure shaped this way is a word-bit wrapper: its result
   * is always a freshly allocated box (or the worker guard-bails, which
   * the caller reruns eagerly), so callers may treat it as evaluated.
   * Admission still decides purity (a refused site, e.g. int-returning
   * without an {@code I#} descriptor, keeps its callers unevaluated).
   */
  static boolean isWordBitWrapperBody(Expr body) {
    while (body instanceof TickE t) {
      body = t.body();
    }
    if (!(body instanceof App app)) {
      return false;
    }
    return WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args());
  }

  /**
   * Same-module call targets: every {@code App} fun whose identity key names
   * a collected {@code FUNCTION} closure. Top-level and local identity keys
   * occupy different key spaces, so no scope tracking is needed; the set
   * over-approximates (an eager call site counts too), which is safe: it
   * only admits {@code $pure} emission, never call-site selection. Gating
   * emission on this set keeps uncalled leaves (e.g. charge-counted fixtures)
   * byte-identical: no dead {@code $pure} method is ever added for them.
   */
  static Set<String> calledKeys(Map<String, Closure> fns) {
    return calledKeys(fns, fns);
  }

  /**
   * Same-module call targets over an explicit caller set: every {@code App}
   * fun whose identity key names a collected {@code FUNCTION} closure. The
   * caller set covers every admitted top-level {@code Closure} RHS (FUNCTION
   * and THUNK/CAF bodies alike), so a leaf referenced only from a CAF still
   * counts as called; the target set stays FUNCTION-only.
   */
  static Set<String> calledKeys(Map<String, Closure> callers, Map<String, Closure> fns) {
    // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    Set<String> out = new HashSet<>(fns.size());
    for (Closure cl : callers.values()) {
      collectCalls(cl.body(), fns, out);
    }
    return out;
  }

  private static void collectCalls(Expr e, Map<String, Closure> fns, Set<String> out) {
    if (e instanceof App app) {
      if (fns.containsKey(app.fun().key())) {
        out.add(app.fun().key());
      }
    } else if (e instanceof LetE l) {
      for (var b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          collectCalls(c.body(), fns, out);
        }
      }
      collectCalls(l.body(), fns, out);
    } else if (e instanceof CaseE c) {
      collectCalls(c.scrut(), fns, out);
      for (Alt a : c.alts()) {
        collectCalls(a.rhs(), fns, out);
      }
    } else if (e instanceof OpE op) {
      return;
    } else if (e instanceof ConE c) {
      return;
    } else if (e instanceof TickE t) {
      collectCalls(t.body(), fns, out);
    }
  }

  /**
   * W19-1/W20-4 union: word value of a numeric literal, or null. Single
   * shared implementation for Scan admission and Emitter routing so a DIV
   * site is classified identically on both sides (const divisor takes the
   * total DIVCONST magic path with no abort cell; anything else takes the
   * guarded DIV path). FP literals carry raw bits; only the {@code number}
   * kind feeds divisors.
   */
  static Long litWordOrNull(Lit l) {
    if ("double".equals(l.kind())) {
      if (l.bits() == null) {
        return null;
      }
      try {
        return Long.parseUnsignedLong(l.bits(), 16);
      } catch (NumberFormatException e) {
        return null;
      }
    }
    if ("float".equals(l.kind())) {
      if (l.bits() == null) {
        return null;
      }
      try {
        return Long.parseLong(l.bits(), 16);
      } catch (NumberFormatException e) {
        return null;
      }
    }
    if ("char".equals(l.kind())) {
      try {
        return Long.parseLong(l.value());
      } catch (NumberFormatException e) {
        return null;
      }
    }
    if (!"number".equals(l.kind())) {
      return null;
    }
    try {
      if ("int".equals(l.type()) || "int64".equals(l.type())) {
        return Long.parseLong(l.value());
      }
      if ("word".equals(l.type()) || "word64".equals(l.type())) {
        return Long.parseUnsignedLong(l.value());
      }
      // w278: narrow literals parse in their own lane and canonicalize
      // (sign-extended for Int8/16/32, zero-extended for Word8/16/32).
      if ("int8".equals(l.type()) || "int16".equals(l.type()) || "int32".equals(l.type())) {
        long v = Long.parseLong(l.value());
        int bits = "int8".equals(l.type()) ? 8 : "int16".equals(l.type()) ? 16 : 32;
        int shift = 64 - bits;
        return (v << shift) >> shift;
      }
      if ("word8".equals(l.type()) || "word16".equals(l.type()) || "word32".equals(l.type())) {
        long v = Long.parseUnsignedLong(l.value());
        int bits = "word8".equals(l.type()) ? 8 : "word16".equals(l.type()) ? 16 : 32;
        return v & ((1L << bits) - 1);
      }
    } catch (NumberFormatException e) {
      return null;
    }
    return null;
  }

  /**
   * W19-1/W20-4 union: whether a DIV site takes the total DIVCONST path: an
   * INT/WORD lane with a nonzero literal divisor (powers of two only on
   * WORD lanes, where the emitter uses the shift/mask chain).
   */
  static boolean isConstDivisorSite(OpE op, PrimDef def) {
    if (def.in0() != Rep.Kind.INT && def.in0() != Rep.Kind.WORD) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2) {
      return false;
    }
    Arg a = op.args().get(1);
    if (!(a instanceof LitArg la) || la.lit() == null) {
      return false;
    }
    Long w = litWordOrNull(la.lit());
    if (w == null || w == 0L) {
      return false;
    }
    if (def.in0() == Rep.Kind.WORD) {
      return Long.bitCount(w) == 1;
    }
    return true;
  }

  /**
   * Wave 43 slice 26: word value of a scalar-identity literal operand, or
   * null. Only the {@code number} kind (signed {@code int}/{@code int64},
   * unsigned {@code word}/{@code word64}) and the {@code char} kind are
   * probed; {@code float}/{@code double} bit patterns (including
   * {@code +0.0}, whose raw bits equal {@code 0L}) never participate, so
   * a floating-point zero can never fold a long-lane identity. FP lanes
   * route to {@code FloatLaneLowering} before the BINARY/SHIFT sites
   * anyway; this probe is the second, structural half of that guard.
   * Unparseable values answer null and keep the reference emission path
   * (fail closed, never a bogus fold).
   */
  static Long identityWordOrNull(Arg a) {
    if (!(a instanceof LitArg la) || la.lit() == null) {
      return null;
    }
    Lit l = la.lit();
    if ("char".equals(l.kind())) {
      try {
        return Long.parseLong(l.value());
      } catch (NumberFormatException e) {
        return null;
      }
    }
    if (!"number".equals(l.kind())) {
      return null;
    }
    try {
      if ("int".equals(l.type()) || "int64".equals(l.type())) {
        return Long.parseLong(l.value());
      }
      if ("word".equals(l.type()) || "word64".equals(l.type())) {
        return Long.parseUnsignedLong(l.value());
      }
    } catch (NumberFormatException e) {
      return null;
    }
    return null;
  }

  /**
   * Wave 43 slice 26: the surviving operand of a scalar-identity BINARY
   * site, or null when the site keeps the reference two-operand
   * emission. The name sets mirror {@link #BINARY_EMIT} exactly (every
   * listed primop emits the stated {@code lsub}/{@code lmul}/{@code
   * land}/{@code lor}/{@code lxor}); an unlisted name, a malformed
   * arity, or a non-identity literal answers null so admission refusals
   * and the reference path are unchanged. The identities hold mod 2^64
   * on the shared JVM-long carrier of all four lanes ({@code x - 0 ==
   * x}, {@code 1 * x == x * 1 == x}, {@code x & -1 == -1 & x == x},
   * {@code x | 0 == 0 | x == x}, {@code x ^ 0 == 0 ^ x == x}), where
   * {@code -1} is the all-ones word. Deliberately no {@code +#} fold:
   * {@code acc + 0} shapes are load-bearing pins of earlier slices.
   * Deliberately no zero fold ({@code x * 0}, {@code x & 0}): dropping
   * the surviving operand is a different, unrequested canonicalization.
   * {@code 0 - x} is negation and is never folded.
   */
  static Arg binaryIdentitySurvivor(String name, java.util.List<Arg> args) {
    if (args == null || args.size() != 2) {
      return null;
    }
    Long lhs = identityWordOrNull(args.get(0));
    Long rhs = identityWordOrNull(args.get(1));
    switch (name) {
      case "-#", "minusWord#", "subInt64#", "subWord64#" -> {
        if (rhs != null && rhs == 0L) {
          return args.get(0);
        }
        return null;
      }
      case "*#", "timesWord#", "timesInt64#", "timesWord64#" -> {
        if (lhs != null && lhs == 1L) {
          return args.get(1);
        }
        if (rhs != null && rhs == 1L) {
          return args.get(0);
        }
        return null;
      }
      case "andI#", "and#", "and64#" -> {
        if (lhs != null && lhs == -1L) {
          return args.get(1);
        }
        if (rhs != null && rhs == -1L) {
          return args.get(0);
        }
        return null;
      }
      case "orI#", "or#", "or64#" -> {
        if (lhs != null && lhs == 0L) {
          return args.get(1);
        }
        if (rhs != null && rhs == 0L) {
          return args.get(0);
        }
        return null;
      }
      case "xorI#", "xor#", "xor64#" -> {
        if (lhs != null && lhs == 0L) {
          return args.get(1);
        }
        if (rhs != null && rhs == 0L) {
          return args.get(0);
        }
        return null;
      }
      default -> {
        return null;
      }
    }
  }

  /**
   * Wave 43 slice 26: whether a SHIFT site shifts by the literal count
   * {@code 0}, the identity on every lane (the JVM masks the distance
   * and {@code 0 & 63 == 0}). Only the number/char literal {@code 0}
   * folds (see {@link #identityWordOrNull}); anything else, including a
   * malformed arity, answers false and keeps the reference
   * load/load/{@code l2i}/shift path.
   */
  static boolean isShiftByZero(java.util.List<Arg> args) {
    if (args == null || args.size() != 2) {
      return false;
    }
    Long count = identityWordOrNull(args.get(1));
    return count != null && count == 0L;
  }

  /** One body scan: purity plus whether any call was seen. */
  private static final class Scan {
    final Map<String, Closure> fns;
    final Map<String, Boolean> pureNow;
    final Function<String, List<Rep>> conFields;
    boolean calls;
    /**
     * WO-NOFIB-JVMDIRECT-UNLOCK: first-failure refusal label for the current
     * top-level scan (diagnostic only; read by the refusal histogram). {@link
     * #deny} records the first label and returns false, so the innermost
     * specific reason wins and every fail-closed exit maps to exactly one
     * general structural label. Never influences the verdict.
     */
    String refusal;

    /** Record the first refusal label for this scan and return false. */
    boolean deny(String reason) {
      if (refusal == null) {
        refusal = reason;
      }
      return false;
    }
    /** W20-4: whether an admitted guarded-division primop was seen. */
    boolean sawGuarded;
    /**
     * W23: current multi-admission for the in-progress fixpoint (null
     * outside the multi pass). Read only by the new multi checkers ({@code
     * unboxedPure}, {@code unboxedLanes}, {@code multiAppOk}); the existing
     * single-result paths never consult it, so their verdicts are
     * byte-identical with or without Wave 23.
     */
    Map<String, Boolean> multiNow;
    /**
     * W23: same-module call targets that count as called (drives the nested
     * single-call gate for multi bodies). Set by {@link #analyze} before the
     * multi fixpoint; null outside it.
     */
    Set<String> calledKeys;
    /**
     * W23: the single fixpoint's {@code leaf} bits (whether a callee owns
     * an emitted {@code $pure} worker together with {@code pureSig} and
     * {@code calledKeys}). Set before the multi fixpoint; null outside it.
     */
    Map<String, Boolean> leafNow;
    /**
     * W23: the single fixpoint's {@code $pureRec} members (whether a callee
     * owns an emitted {@code $pureRec} worker). Set before the multi
     * fixpoint; null outside it.
     */
    Map<String, Boolean> recNow;

    Scan(Map<String, Closure> fns, Map<String, Boolean> pureNow,
        Function<String, List<Rep>> conFields) {
      this.fns = fns;
      this.pureNow = pureNow;
      this.conFields = conFields;
    }

    /** Scope seed: formals with their single reps. */
    Map<String, Rep> scopeFor(Closure cl) {
      // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
    Map<String, Rep> scope = LinkedHashMap.newLinkedHashMap(cl.args().size());
      for (Binder a : cl.args()) {
        if (a.reps() != null && a.reps().size() == 1 && !a.reps().get(0).isVoid()) {
          scope.put(a.id().key(), a.reps().get(0));
        }
      }
      return scope;
    }

    /**
     * Word value of a numeric literal, or null. W19-1: FP literals carry raw
     * bits (kind {@code double}/{@code float}, hex in {@code bits}), which
     * are the word-lane payload the emitter/analysis threads through.
     */
    Long litWord(Lit l) {
      if ("double".equals(l.kind())) {
        if (l.bits() == null) {
          return null;
        }
        try {
          return Long.parseUnsignedLong(l.bits(), 16);
        } catch (NumberFormatException e) {
          return null;
        }
      }
      if ("float".equals(l.kind())) {
        if (l.bits() == null) {
          return null;
        }
        try {
          return Long.parseLong(l.bits(), 16);
        } catch (NumberFormatException e) {
          return null;
        }
      }
      if ("char".equals(l.kind())) {
        try {
          return Long.parseLong(l.value());
        } catch (NumberFormatException e) {
          return null;
        }
      }
      if (!"number".equals(l.kind())) {
        return null;
      }
      try {
        if ("int".equals(l.type()) || "int64".equals(l.type())) {
          return Long.parseLong(l.value());
        }
        if ("word".equals(l.type()) || "word64".equals(l.type())) {
          return Long.parseUnsignedLong(l.value());
        }
        // w278: narrow literals canonicalize in their own lane.
        if ("int8".equals(l.type()) || "int16".equals(l.type()) || "int32".equals(l.type())) {
          long v = Long.parseLong(l.value());
          int bits = "int8".equals(l.type()) ? 8 : "int16".equals(l.type()) ? 16 : 32;
          int shift = 64 - bits;
          return (v << shift) >> shift;
        }
        if ("word8".equals(l.type()) || "word16".equals(l.type()) || "word32".equals(l.type())) {
          long v = Long.parseUnsignedLong(l.value());
          int bits = "word8".equals(l.type()) ? 8 : "word16".equals(l.type()) ? 16 : 32;
          return v & ((1L << bits) - 1);
        }
      } catch (NumberFormatException e) {
        return null;
      }
      return null;
    }

    /** Lane of an argument, or null when not a plain value. */
    Rep argRep(Arg a, Map<String, Rep> scope) {
      if (a instanceof VarArg va) {
        return scope.get(va.id().key());
      }
      if (a instanceof LitArg la) {
        // W259-02: the admitted &free function label rides the ADDR lane
        // (every other label stays refused).
        if (isFinalizerFreeLabel(la.lit())) {
          return Rep.ADDR;
        }
        // W19-1: FP literals name their lane by kind (their type is null).
        if ("double".equals(la.lit().kind())) {
          return litWord(la.lit()) == null ? null : Rep.DOUBLE;
        }
        if ("float".equals(la.lit().kind())) {
          return litWord(la.lit()) == null ? null : Rep.FLOAT;
        }
        if ("char".equals(la.lit().kind())) {
          return litWord(la.lit()) == null ? null : Rep.WORD;
        }
        Long w = litWord(la.lit());
        if (w == null) {
          return null;
        }
        // Opaque 64-bit literals keep their exact lane so constructor and
        // call-shape checks compare INT64 against INT64 (both still words).
        return switch (la.lit().type()) {
          case "word" -> Rep.WORD;
          case "int64" -> Rep.INT64;
          case "word64" -> Rep.WORD64;
          // w278: narrow literals keep their exact lane (mirroring
          // exactForeignArgRep), so sized primops compare INT32 vs INT32.
          case "int8" -> Rep.INT8;
          case "int16" -> Rep.INT16;
          case "int32" -> Rep.INT32;
          case "word8" -> Rep.WORD8;
          case "word16" -> Rep.WORD16;
          case "word32" -> Rep.WORD32;
          default -> Rep.INT;
        };
      }
      return null;
    }

    /** Whether an expression is definitely evaluated (forcing it runs no code). */
    boolean evalOf(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (e instanceof LitE || e instanceof OpE || e instanceof ConE) {
        return true;
      }
      if (e instanceof TickE t) {
        return evalOf(t.body(), scope, eval);
      }
      if (e instanceof LetE l) {
        return !l.rec() && evalOf(l.body(), scope, eval);
      }
      if (e instanceof App app && app.args().isEmpty()) {
        String k = app.fun().key();
        if (!scope.containsKey(k)) {
          return false;
        }
        Rep r = scope.get(k);
        return r == null || !r.isRef() || eval.contains(k);
      }
      if (e instanceof App app && fns.containsKey(app.fun().key())) {
        Rep r = singleResult(fns.get(app.fun().key()));
        if (r == null) {
          return false;
        }
        if (!r.isRef()) {
          return true;
        }
        Closure tc = fns.get(app.fun().key());
        // W34AE: a call to an admitted word-bit wrapper is evaluated: the
        // wrapper's $pure worker always allocates its box (or bails out to
        // the eager path, which the caller re-runs), so casing on it forces
        // no thunk. Exactly the same evaluated claim as a rootConE body.
        return Boolean.TRUE.equals(pureNow.get(app.fun().key()))
            && (rootConE(tc.body()) || isWordBitWrapperBody(tc.body()));
      }
      if (e instanceof App app && wordBitSite(app, scope) >= 0) {
        // W34AE: a direct saturated word-bit call allocates its result box
        // (or guard-bails to the eager path), so it is evaluated by the
        // same argument as above.
        return true;
      }
      return false;
    }

    /**
     * Note [B3 laneOf save-restore]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * {@code laneOf} used to copy the whole binder-lane map once per {@code
     * LetE} and once per {@code CaseE} alternative; scopes grow with the
     * closure while binder lists stay tiny, so the copies dominate
     * analysis. The new shape binds into the shared map and restores it:
     * every {@code put} records its key plus the overwritten value (null
     * when absent) and {@link #laneRestore} undoes the puts in reverse, so
     * shadowing and same-group duplicate keys restore exactly. The two
     * small record lists replace one full-scope copy per node; every lane
     * verdict is unchanged.
     */
    static void laneBind(Map<String, Rep> scope, String key, Rep rep,
        List<String> added, List<Rep> old) {
      old.add(scope.get(key));
      added.add(key);
      scope.put(key, rep);
    }

    /** B3: undo save-restore lane bindings (see Note [B3 laneOf save-restore]). */
    static void laneRestore(Map<String, Rep> scope, List<String> added, List<Rep> old) {
      for (int i = added.size() - 1; i >= 0; i--) {
        Rep prev = old.get(i);
        if (prev == null) {
          scope.remove(added.get(i));
        } else {
          scope.put(added.get(i), prev);
        }
      }
      added.clear();
      old.clear();
    }

    /**
     * B3: record one evaluated-set mutation for save-restore undo (see Note
     * [B3 laneOf save-restore]). Every {@code add} and {@code remove} pushes
     * the key plus its pre-mutation presence, so {@link #evalRestore}
     * replays the exact prior membership in reverse even when one arm binds
     * the same key twice with different lanes.
     */
    static void evalMut(Set<String> eval, String key, boolean add,
        List<String> keys, List<Boolean> wasPresent) {
      boolean present;
      if (add) {
        present = !eval.add(key);
        if (present) {
          return;
        }
      } else {
        present = eval.remove(key);
        if (!present) {
          return;
        }
      }
      keys.add(key);
      wasPresent.add(present);
    }

    /** B3: undo save-restore evaluated-set mutations (see above). */
    static void evalRestore(Set<String> eval, List<String> keys, List<Boolean> wasPresent) {
      for (int i = keys.size() - 1; i >= 0; i--) {
        if (wasPresent.get(i)) {
          eval.add(keys.get(i));
        } else {
          eval.remove(keys.get(i));
        }
      }
      keys.clear();
      wasPresent.clear();
    }

    /** Lane produced by an expression, or null when not a plain value. */
    Rep laneOf(Expr e, Map<String, Rep> scope) {
      if (e instanceof LitE le) {
        // W259-02: the admitted &free function label rides the ADDR lane.
        if (isFinalizerFreeLabel(le.lit())) {
          return Rep.ADDR;
        }
        // W19-1: FP literals keep their lane (emission is native per lane).
        if ("double".equals(le.lit().kind())) {
          return Rep.DOUBLE;
        }
        if ("float".equals(le.lit().kind())) {
          return Rep.FLOAT;
        }
        if ("char".equals(le.lit().kind())) {
          return Rep.WORD;
        }
        // Opaque 64-bit literals keep their exact lane; the final
        // body/declared gate compares ref-ness, and emission is lane-agnostic
        // (every word lane is a JVM long), so this only sharpens alt agreement.
        if ("int64".equals(le.lit().type())) {
          return Rep.INT64;
        }
        if ("word64".equals(le.lit().type())) {
          return Rep.WORD64;
        }
        return Rep.INT;
      }
      if (e instanceof OpE op) {
        if (op.resultReps() == null || op.resultReps().size() != 1) {
          return null;
        }
        return op.resultReps().get(0);
      }
      if (e instanceof ConE) {
        return Rep.LIFTED;
      }
      if (e instanceof TickE t) {
        return laneOf(t.body(), scope);
      }
      if (e instanceof LetE l) {
        // W34AE (slot3 slice C): thread let binders so a let-tailed arm
        // (e.g. {@code let b = I# s in b}) keeps its lane instead of
        // refusing with a null arm lane. Binders scope by declared rep
        // exactly like the admission gates; shadowing overwrites, which is
        // exact for lane agreement (evaluation proof stays in the eval
        // sets, never in this lane map). A recursive let has no lane.
        if (l.rec()) {
          return null;
        }
        // B3: bind into the shared scope with save-restore instead of one
        // full map copy per let (see Note [B3 laneOf save-restore]).
        int bindCount = l.binds() == null ? 0 : l.binds().size();
        // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
        List<String> added = new ArrayList<>(bindCount);
        List<Rep> old = new ArrayList<>(bindCount);
        if (l.binds() != null) {
          for (var b : l.binds()) {
            if (b.binder() != null && b.binder().reps() != null
                && b.binder().reps().size() == 1
                && !b.binder().reps().get(0).isVoid()) {
              laneBind(scope, b.binder().id().key(), b.binder().reps().get(0), added, old);
            }
          }
        }
        try {
          return laneOf(l.body(), scope);
        } finally {
          laneRestore(scope, added, old);
        }
      }
      if (e instanceof App app && app.args().isEmpty() && scope.containsKey(app.fun().key())) {
        return scope.get(app.fun().key());
      }
      if (e instanceof App app && fns.containsKey(app.fun().key())) {
        return singleResult(fns.get(app.fun().key()));
      }
      if (e instanceof App app && wordBitSite(app, scope) >= 0) {
        // W34AE: both word-bit families return a lifted box (a reused-info
        // W1 for same-box, an I# W1 for int-returning), so the value lane
        // is LIFTED exactly like a ConE.
        return Rep.LIFTED;
      }
      if (e instanceof CaseE c) {
        // W20-4: a multi case binds both carry results before taking the
        // alternative body lane (the scrutinee itself has no value lane).
        if (multiAlt(c) != null) {
          return multiLane(c, scope);
        }
        // W259-02: a void foreign multi takes the alternative body lane
        // (the scrutinee itself sequences an effect with no value).
        if (isVoidForeignMulti(c, scope)) {
          return laneOf(c.alts().get(0).rhs(), scope);
        }
        // Bind the case binder and alt binders before taking each
        // alternative body lane, mirroring the admission gate. W19-1: thread
        // the case binder and alt binders like kase does — without this, any
        // arm referencing a case-bound temporary (the normal shape of a
        // multi-op FP chain) yields a null lane and the leaf gate drops an
        // otherwise verdict-pure closure. W20-4: prefer the scrutinee lane
        // for the case binder when known (a pass-through body such as
        // {@code case f x of r -> r} otherwise loses its lane and needlessly
        // poisons the enclosing worker), falling back to the declared rep.
        Rep scrutLane = laneOf(c.scrut(), scope);
        // B3: bind into the shared scope with save-restore instead of one
        // full map copy per alternative (see Note [B3 laneOf save-restore]).
        Rep lane = null;
        // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
        List<String> caseAdded = new ArrayList<>(1);
        List<Rep> caseOld = new ArrayList<>(1);
        if (c.binder() != null && c.binder().reps() != null
            && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid()) {
          laneBind(scope, c.binder().id().key(),
              scrutLane != null ? scrutLane : c.binder().reps().get(0), caseAdded, caseOld);
        }
        try {
          for (Alt a : c.alts()) {
            int altBinders = a.binders() == null ? 0 : a.binders().size();
            // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
            List<String> added = new ArrayList<>(altBinders);
            List<Rep> old = new ArrayList<>(altBinders);
            if (a.binders() != null) {
              boolean boundByCon = false;
              if ("data".equals(a.c()) && a.con() != null) {
                List<Rep> fields = conFields.apply(a.con().key());
                if (fields != null && fields.size() == a.binders().size()) {
                  boundByCon = true;
                  for (int i = 0; i < fields.size(); i++) {
                    Rep f = fields.get(i);
                    List<Rep> breps = a.binders().get(i).reps();
                    if (f != null && !f.isVoid() && breps != null && breps.size() == 1
                        && !breps.get(0).isVoid() && breps.get(0).isRef() == f.isRef()) {
                      laneBind(scope, a.binders().get(i).id().key(), breps.get(0), added, old);
                    }
                  }
                }
              }
              if (!boundByCon) {
                // W19-1: thread alt binders by declared rep (covers default /
                // literal alts and data alts with unknown constructors, so
                // multi-op FP chains keep their lanes).
                for (Binder b : a.binders()) {
                  if (b.reps() != null && b.reps().size() == 1
                      && !b.reps().get(0).isVoid()) {
                    laneBind(scope, b.id().key(), b.reps().get(0), added, old);
                  }
                }
              }
            }
            Rep r;
            try {
              r = laneOf(a.rhs(), scope);
            } finally {
              laneRestore(scope, added, old);
            }
            if (r == null) {
              return null;
            }
            if (lane == null) {
              lane = r;
            } else if (!lane.equals(r)) {
              return null;
            }
          }
        } finally {
          laneRestore(scope, caseAdded, caseOld);
        }
        return lane;
      }
      return null;
    }

    boolean expr(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (e instanceof LitE l) {
        // W259-02: the admitted &free function label is a pure ADDR
        // value (every other label still refuses below).
        if (isFinalizerFreeLabel(l.lit())) {
          return true;
        }
        if (litWord(l.lit()) == null) {
          return deny("LIT");
        }
        return true;
      }
      if (e instanceof TickE t) {
        return expr(t.body(), scope, eval);
      }
      if (e instanceof ConE c) {
        if (!conApp(c.con().key(), c.args(), scope)) {
          return deny("CON");
        }
        return true;
      }
      if (e instanceof OpE op) {
        if (!primOp(op, scope)) {
          return deny("PRIMOP:" + op.op().name());
        }
        return true;
      }
      if (e instanceof App app) {
        if (!appRef(app, scope, eval)) {
          return deny("APP:" + app.fun().key());
        }
        return true;
      }
      if (e instanceof LetE l) {
        if (!let(l, scope, eval)) {
          return deny("LET");
        }
        return true;
      }
      if (e instanceof CaseE c) {
        if (!kase(c, scope, eval)) {
          return deny("CASE");
        }
        return true;
      }
      return deny("EXPR_KIND");
    }

    /** Constructor application shape check (both {@code ConE} and {@code ConRhs}). */
    boolean conApp(String key, List<Arg> args, Map<String, Rep> scope) {
      List<Rep> fields = conFields.apply(key);
      if (fields == null || args.size() != fields.size()) {
        return false;
      }
      int words = 0;
      int refs = 0;
      for (int i = 0; i < fields.size(); i++) {
        Rep f = fields.get(i);
        if (f == null || f.isVoid()) {
          return false;
        }
        Rep a = argRep(args.get(i), scope);
        if (a == null || a.isRef() != f.isRef()) {
          return false;
        }
        // W19-1: FP constructor fields convert at the heap boundary, so the
        // value lane must match exactly (an INT in a DOUBLE field would
        // otherwise silently reinterpret bits).
        if (isFloatKind(f.kind()) && !f.equals(a)) {
          return false;
        }
        if (f.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
      return fixedShape(words, refs);
    }

    /** Fixed (non-{@code N}) {@code Con} shapes the {@code $pure} emitter builds. */
    static boolean fixedShape(int words, int refs) {
      if (words == 0 && refs == 0) {
        return true;
      }
      if (words == 1 && refs == 0) {
        return true;
      }
      if (words == 2 && refs == 0) {
        return true;
      }
      if (words == 0 && refs >= 1 && refs <= 4) {
        return true;
      }
      if (words == 1 && refs >= 1 && refs <= 2) {
        return true;
      }
      // W21-1 cliff shapes: the $pure emitter builds them positionally
      // through the generic shapeClass/<init> path (see Emitter#con), so
      // admitting them here only widens the worker, never the risks.
      if (words == 1 && refs >= 3 && refs <= 4) {
        return true;
      }
      if (words == 2 && refs >= 1 && refs <= 3) {
        return true;
      }
      if ((words == 3 || words == 4) && refs == 0) {
        return true;
      }
      // Track E: 3-word + 1-ref nodes (W3R1) and wide pure-reference nodes
      // (R5-R8) build inline through the generic Con.shape/shapeClass path
      // (see Emitter#con), so the bound — not the emitter — was the only
      // refusal. R5+ nodes arise generally from wide tuples/records.
      if (words == 3 && refs == 1) {
        return true;
      }
      if (words == 0 && refs >= 5 && refs <= 8) {
        return true;
      }
      return false;
    }

    /** Lane of an argument's kind, or null when not a plain value. */
    private Rep.Kind argKind(Arg a, Map<String, Rep> scope) {
      Rep r = argRep(a, scope);
      return r == null || r.isVoid() ? null : r.kind();
    }

    /**
     * W19-1: whether an argument is a total constant divisor for
     * {@code DIVCONST}: a nonzero literal (powers of two only on
     * {@code WORD} lanes, where the emitter uses the shift/mask chain).
     */
    private boolean isPureConstDivisor(Arg a, Rep.Kind lane) {
      if (!(a instanceof LitArg la)) {
        return false;
      }
      Long w = litWord(la.lit());
      if (w == null || w == 0L) {
        return false;
      }
      if (lane == Rep.Kind.WORD) {
        return Long.bitCount(w) == 1;
      }
      return true;
    }

    /**
     * W254-05: admit {@code reallyUnsafePtrEquality#} in {@code $pure}
     * workers: two reference arguments ({@code LIFTED} or {@code UNLIFTED}
     * lanes, mixed or matched; raw closure identity, so thunks compare by
     * reference and are never entered or unwrapped) with a single {@code
     * INT} result ({@code 1} for identical references, {@code 0}
     * otherwise). Pure reference comparison (zero mutation, deterministic,
     * total on every carrier including Java {@code null}), so it meets the
     * {@code $pure} bar exactly like the word-lane comparisons; the eager
     * path already admits the same shape via {@code Primops} plus the
     * {@code $jvmDirect} {@code ptrEqOp} leg.
     */
    boolean ptrEqOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 2) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != Rep.Kind.INT) {
        return false;
      }
      for (Arg a : op.args()) {
        Rep r = argRep(a, scope);
        if (r == null || !r.isRef()
            || (r.kind() != Rep.Kind.LIFTED && r.kind() != Rep.Kind.UNLIFTED)) {
          return false;
        }
      }
      return true;
    }

    /**
     * W258-05: admit {@code aToWord#} in {@code $pure} workers: one
     * reference argument ({@code LIFTED} or {@code UNLIFTED}, never
     * entered or unwrapped: the identity word is a property of the
     * closure reference, so thunks compare by reference and never run)
     * with a single {@code WORD} result (the process-stable identity
     * word; never {@code 0}). Synchronous, non-suspending, errno-free:
     * the handle-table traffic is administrative (weak keys, bounded
     * by the live set, INV-HEAP-005), exactly like the constructor
     * allocation {@code $pure} already permits. Carriers outside the
     * closure family refuse loudly at run time via the RTS leg
     * (fail-closed, mirroring the eager link refusal).
     */
    boolean ptrWordOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 1) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != Rep.Kind.WORD) {
        return false;
      }
      Rep r = argRep(op.args().get(0), scope);
      if (r == null || !r.isRef()
          || (r.kind() != Rep.Kind.LIFTED && r.kind() != Rep.Kind.UNLIFTED)) {
        return false;
      }
      return true;
    }

    boolean primOp(OpE op, Map<String, Rep> scope) {
      if (!"primop".equals(op.op().k())) {
        // W257-01: pure Pixel foreign legs (open-flag consts, stat-mode
        // predicates) admit here. The explicitly effectful set stays
        // refused even if a label ever appears in both tables (the
        // refusal wins fail-closed); every other foreign label refuses.
        // W259-02: the pinned alloc (calloc/realloc) and FD-lock
        // (lockFile/unlockFile) value legs join the admitted set (exact
        // Admission shapes; synchronous, non-parking, errno-free). The
        // void legs (freeHaskellFunPtr, __hscore_set_errno) never admit
        // in value position: they sequence through a void multi case
        // (see isVoidForeignMulti), so the value-position refusal above
        // still guards them here.
        if (op.op() != null && PIXEL_REFUSED_FOREIGN.contains(op.op().name())) {
          return false;
        }
        return isPixelConstOp(op)
            || isPixelGetpidOp(op)
            || isPixelPredOp(op, scope)
            || isAllocCallocOp(op, scope)
            || isAllocReallocOp(op, scope)
            || isFdLockOp(op, scope)
            || isFdUnlockOp(op, scope)
            || isEnvSetenvOp(op, scope)
            || isEnvUnsetenvOp(op, scope)
            || isCreateAdjustorOp(op, scope);
      }
      if ("reallyUnsafePtrEquality#".equals(op.op().name())
          || "reallyUnsafePtrEqualityUpToTag#".equals(op.op().name())) {
        // W258-05: the tag-ignoring twin shares the ptrEq gate exactly
        // (the JVM has no GC tag bits, so masking is the identity; the
        // emitter routes it through ClosurePtrOps).
        return ptrEqOp(op, scope);
      }
      if ("aToWord#".equals(op.op().name())) {
        return ptrWordOp(op, scope);
      }
      // W258-05: the ADDR-lane pointer words stay refused in $pure.
      // addrToWord#/wordToAddr# need an Addr# carrier; w283-s4a admits
      // ADDR only as a signature ref lane (identity/threading leaves),
      // never as a primop operand here — these legs stay on $jvmDirect.
      if ("addrToWord#".equals(op.op().name())
          || "wordToAddr#".equals(op.op().name())) {
        return false;
      }
      PrimDef def = PURE_PRIMOPS.get(op.op().name());
      if (def == null) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != def.out()) {
        return false;
      }
      if (op.args() == null) {
        return false;
      }
      boolean ok = switch (def.cat()) {
        case BINARY, CMP, DIV -> op.args().size() == 2
            && argKind(op.args().get(0), scope) == def.in0()
            && argKind(op.args().get(1), scope) == def.in1();
        case SHIFT -> op.args().size() == 2
            && argKind(op.args().get(0), scope) == def.in0()
            && argKind(op.args().get(1), scope) == Rep.Kind.INT;
        case CONV, NEGNOT, BITOP, NARROW -> op.args().size() == 1
            && argKind(op.args().get(0), scope) == def.in0();
        case FMA -> op.args().size() == 3
            && argKind(op.args().get(0), scope) == def.in0()
            && argKind(op.args().get(1), scope) == def.in1()
            && argKind(op.args().get(2), scope) == def.in0();
        case DIVCONST -> op.args().size() == 2
            && argKind(op.args().get(0), scope) == def.in0()
            && isPureConstDivisor(op.args().get(1), def.in0());
      };
      // W20-4: a guarded division needs the worker abort channel; record it
      // so the verdict can select the abort-carrying $pure shape (a $pureRec
      // worker carries its own cell, so the flag is harmless there).
      // W19-1/W20-4 union: a DIV site with a pure-const divisor takes the
      // total DIVCONST path (no abort cell needed) — skip the flag exactly
      // when Emitter.primOp will route to constDiv (same shared predicate).
      if (ok && def.cat() == PrimCat.DIV && !isConstDivisorSite(op, def)) {
        sawGuarded = true;
      }
      return ok;
    }

    /**
     * W20-4: the operative alternative of a {@code multi} unboxed-tuple
     * case over an admitted two-result carry primop, or null when the shape
     * is anything else. Mirrors the eager {@code bindAndDispatch} multi arm
     * (which dispatches to the last alternative): real GHC output carries
     * exactly one {@code data} alternative for the {@code (##)} tuple.
     */
    Alt multiAlt(CaseE c) {
      if (c.altType() == null || !"multi".equals(c.altType().t())) {
        return null;
      }
      if (!(c.scrut() instanceof OpE op)
          || !"primop".equals(op.op().k())
          || !MULTI_OPS.containsKey(op.op().name())) {
        return null;
      }
      if (c.alts() == null || c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c())) {
        return null;
      }
      return a;
    }

    /** W20-4: validate an admitted multi primop scrutinee and its binders. */
    MultiDef multiScrut(OpE op, Alt a, Map<String, Rep> scope) {
      MultiDef md = MULTI_OPS.get(op.op().name());
      if (md == null) {
        return null;
      }
      if (op.args() == null || op.args().size() != 2) {
        return null;
      }
      if (argKind(op.args().get(0), scope) != md.in0()
          || argKind(op.args().get(1), scope) != md.in1()) {
        return null;
      }
      if (op.resultReps() == null || op.resultReps().size() != 2) {
        return null;
      }
      Rep r0 = op.resultReps().get(0);
      Rep r1 = op.resultReps().get(1);
      if (r0 == null || r1 == null || r0.isVoid() || r1.isVoid()
          || r0.kind() != md.out0() || r1.kind() != md.out1()) {
        return null;
      }
      if (a.binders() == null || a.binders().size() != 2) {
        return null;
      }
      for (int i = 0; i < 2; i++) {
        List<Rep> breps = a.binders().get(i).reps();
        Rep.Kind want = i == 0 ? md.out0() : md.out1();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
            || breps.get(0).kind() != want) {
          return null;
        }
      }
      // w291-e08: a quotRem pair can bail (zero divisor, signed MIN/-1
      // overflow), so it needs the abort channel exactly like a single
      // guarded DIV leg (see primOp above). Every admission scan routes
      // through here, so the flag reaches both the $pureGuarded leaf
      // shape and the $unboxed/$pureRec(multi) guarded verdicts.
      if (op.op().name().startsWith("quotRem")) {
        sawGuarded = true;
      }
      return md;
    }

    /** W20-4: lane of an admitted multi scrutinee result by position. */
    Rep multiRep(Rep.Kind kind) {
      // w293-e05: narrow quotRem lanes (INT8..WORD32) join INT/WORD here;
      // anything else fails closed at the callers below.
      return switch (kind) {
        case INT -> Rep.INT;
        case WORD -> Rep.WORD;
        case INT64 -> Rep.INT64;
        case WORD64 -> Rep.WORD64;
        case INT8 -> Rep.INT8;
        case INT16 -> Rep.INT16;
        case INT32 -> Rep.INT32;
        case WORD8 -> Rep.WORD8;
        case WORD16 -> Rep.WORD16;
        case WORD32 -> Rep.WORD32;
        default -> null;
      };
    }

    /**
     * W20-4: admit a {@code multi} case over an admitted two-result carry
     * primop: both results are evaluated words, so both binders join the
     * evaluated scope and only the alternative body must be pure.
     */
    boolean multiCaseOk(CaseE c, Map<String, Rep> scope, Set<String> eval) {
      Alt a = multiAlt(c);
      if (a == null || !(c.scrut() instanceof OpE op)) {
        return false;
      }
      MultiDef md = multiScrut(op, a, scope);
      if (md == null) {
        return false;
      }
      Rep b0 = multiRep(md.out0());
      Rep b1 = multiRep(md.out1());
      if (b0 == null || b1 == null) {
        return false;
      }
      // B3: save-restore instead of full scope/eval copies (see Note [B3
      // laneOf save-restore]).
      List<String> added = new ArrayList<>();
      List<Rep> old = new ArrayList<>();
      List<String> eKeys = new ArrayList<>();
      List<Boolean> eWas = new ArrayList<>();
      laneBind(scope, a.binders().get(0).id().key(), b0, added, old);
      evalMut(eval, a.binders().get(0).id().key(), true, eKeys, eWas);
      laneBind(scope, a.binders().get(1).id().key(), b1, added, old);
      evalMut(eval, a.binders().get(1).id().key(), true, eKeys, eWas);
      try {
        return expr(a.rhs(), scope, eval);
      } finally {
        evalRestore(eval, eKeys, eWas);
        laneRestore(scope, added, old);
      }
    }

    /** W20-4: value lane of a {@code multi} case (its alternative body lane). */
    Rep multiLane(CaseE c, Map<String, Rep> scope) {
      Alt a = multiAlt(c);
      if (a == null || !(c.scrut() instanceof OpE op)) {
        return null;
      }
      MultiDef md = multiScrut(op, a, scope);
      if (md == null) {
        return null;
      }
      Rep b0 = multiRep(md.out0());
      Rep b1 = multiRep(md.out1());
      if (b0 == null || b1 == null) {
        return null;
      }
      // B3: save-restore instead of a full scope copy (see Note [B3 laneOf
      // save-restore]).
      List<String> added = new ArrayList<>();
      List<Rep> old = new ArrayList<>();
      laneBind(scope, a.binders().get(0).id().key(), b0, added, old);
      laneBind(scope, a.binders().get(1).id().key(), b1, added, old);
      try {
        return laneOf(a.rhs(), scope);
      } finally {
        laneRestore(scope, added, old);
      }
    }

    /**
     * W23: whether a saturated same-module call targets a currently
     * multi-admitted callee with matching atom lanes. Only consulted by the
     * multi checkers; single-result paths keep refusing multi callees
     * (their value lane is undefined), so existing verdicts are unchanged.
     */
    boolean multiAppOk(App app, Map<String, Rep> scope) {
      if (multiNow == null || app.args() == null) {
        return false;
      }
      String key = app.fun().key();
      if (!Boolean.TRUE.equals(multiNow.get(key))) {
        return false;
      }
      Closure tc = fns.get(key);
      if (tc == null || tc.args() == null) {
        return false;
      }
      List<Binder> formals = tc.args();
      if (app.args().size() != formals.size()) {
        return false;
      }
      for (int i = 0; i < formals.size(); i++) {
        if (isVoidBinder(formals.get(i))) {
          continue;
        }
        if (formals.get(i).reps() == null || formals.get(i).reps().size() != 1
            || formals.get(i).reps().get(0).isVoid()) {
          return false;
        }
        Rep want = formals.get(i).reps().get(0);
        Rep got = argRep(app.args().get(i), scope);
        if (got == null || !got.equals(want)) {
          return false;
        }
      }
      return true;
    }

    /**
     * W23: the callee's declared carrier lanes for a {@link #multiAppOk}
     * call, or null. The tail-passthrough and multi-scrutinee positions
     * bind exactly these lanes.
     */
    List<Rep> multiAppLanes(App app) {
      Closure tc = fns.get(app.fun().key());
      if (tc == null) {
        return null;
      }
      return multiResult(tc);
    }

    /**
     * W23: whether a bare single-lane call may nest inside a multi body:
     * the callee is an admitted pure leaf (plain {@code $pure} worker;
     * recursive members additionally admit {@code $pureRec} singles, which
     * need the worker's own depth/abort linkage) and some caller references
     * it (so the worker is actually emitted). Guards the Emitter's {@code
     * callLeafValue} / {@code callValue} paths: admission and emission
     * agree by construction.
     */
    boolean nestedSingleOk(App app, Map<String, Rep> scope, boolean allowRec) {
      String key = app.fun().key();
      Closure tc = fns.get(key);
      if (tc == null || app.args() == null || tc.args() == null) {
        return false;
      }
      List<Binder> formals = tc.args();
      if (app.args().size() != formals.size()) {
        return false;
      }
      for (int i = 0; i < formals.size(); i++) {
        if (isVoidBinder(formals.get(i))) {
          continue;
        }
        if (formals.get(i).reps() == null || formals.get(i).reps().size() != 1
            || formals.get(i).reps().get(0).isVoid()) {
          return false;
        }
        Rep want = formals.get(i).reps().get(0);
        Rep got = argRep(app.args().get(i), scope);
        if (got == null || !got.equals(want)) {
          return false;
        }
      }
      if (!Boolean.TRUE.equals(pureNow.get(key))) {
        return false;
      }
      if (calledKeys == null || !calledKeys.contains(key)) {
        return false;
      }
      if (singleResult(tc) == null) {
        // A $pureRec single member: admitted only for recursive workers
        // (allowRec), and only when the member owns an emitted worker (the
        // single fixpoint's rec bit, which already encodes the word-only,
        // cycle, and external-caller gates). The emitter lowers it through
        // the worker's own depth/abort linkage.
        return allowRec && recNow != null && Boolean.TRUE.equals(recNow.get(key));
      }
      // A $pure leaf: the emitter lowers it through ctx.recTarget, which
      // requires exactly the Codegen pre-population gate (leaf && pureSig
      // && called, unblocked). The fixpoint's leaf bit is authoritative.
      if (leafNow != null && !Boolean.TRUE.equals(leafNow.get(key))) {
        return false;
      }
      return pureSig(tc);
    }

    /**
     * W23: structural lanes of a multi-result body: the carrier payload the
     * body constructs, in order, or null. {@code ConE} tuple construction
     * pins atom lanes; {@code CaseE} requires every alternative to agree
     * (binding the case binder and alt binders by declared rep exactly like
     * {@link #laneOf}); a multi-case over an admitted carry primop or a
     * multi-admitted call binds the scrutinee lanes and takes the body
     * lanes; a tail call passes the callee's declared lanes through. Only
     * consulted by the multi fixpoint.
     */
    List<Rep> unboxedLanes(Expr e, Map<String, Rep> scope) {
      if (e instanceof TickE t) {
        return unboxedLanes(t.body(), scope);
      }
      if (e instanceof ConE c && isTupleConE(c)) {
        if (c.args() == null) {
          return null;
        }
        List<Rep> lanes = new ArrayList<>();
        for (int i = 0; i < c.args().size(); i++) {
          if (isVoidTupleArg(c, i)) {
            continue;
          }
          Rep lane = argRep(c.args().get(i), scope);
          if (lane == null || lane.isVoid() || carrierLane(lane) == null) {
            return null;
          }
          lanes.add(lane);
        }
        return lanes;
      }
      if (e instanceof LetE l) {
        if (l.rec()) {
          return null;
        }
        // B3: save-restore instead of a full scope copy (see Note [B3 laneOf
        // save-restore]); sequential puts keep each bind visible to later
        // binds exactly like the copy did.
        List<String> added = new ArrayList<>();
        List<Rep> old = new ArrayList<>();
        try {
          for (var b : l.binds()) {
            if (!(b.rhs() instanceof ConRhs cr)) {
              return null;
            }
            List<Rep> fields = conFields.apply(cr.con().key());
            if (fields == null || cr.args() == null || cr.args().size() != fields.size()) {
              return null;
            }
            if (b.binder().reps() == null || b.binder().reps().size() != 1
                || b.binder().reps().get(0).isVoid()
                || !b.binder().reps().get(0).isRef()) {
              return null;
            }
            laneBind(scope, b.binder().id().key(), b.binder().reps().get(0), added, old);
          }
          return unboxedLanes(l.body(), scope);
        } finally {
          laneRestore(scope, added, old);
        }
      }
      if (e instanceof App app && multiAppOk(app, scope)) {
        return multiAppLanes(app);
      }
      if (e instanceof CaseE c) {
        Alt ma = multiAlt(c);
        if (ma != null && c.scrut() instanceof OpE op) {
          MultiDef md = multiScrut(op, ma, scope);
          if (md == null) {
            return null;
          }
          Rep b0 = multiRep(md.out0());
          Rep b1 = multiRep(md.out1());
          if (b0 == null || b1 == null) {
            return null;
          }
          // B3: save-restore instead of a full scope copy (see Note [B3 laneOf
          // save-restore]).
          List<String> added = new ArrayList<>();
          List<Rep> old = new ArrayList<>();
          laneBind(scope, ma.binders().get(0).id().key(), b0, added, old);
          laneBind(scope, ma.binders().get(1).id().key(), b1, added, old);
          try {
            return unboxedLanes(ma.rhs(), scope);
          } finally {
            laneRestore(scope, added, old);
          }
        }
        // W259-02: a void foreign multi takes the alternative body lanes.
        if (isVoidForeignMulti(c, scope)) {
          return unboxedLanes(c.alts().get(0).rhs(), scope);
        }
        if (c.scrut() instanceof App sapp && multiAppOk(sapp, scope)) {
          List<Rep> callee = multiAppLanes(sapp);
          if (callee == null || c.alts() == null || c.alts().size() != 1) {
            return null;
          }
          Alt a = c.alts().get(0);
          if (!"data".equals(a.c()) || a.binders() == null) {
            return null;
          }
          List<Binder> payload = new ArrayList<>();
          for (Binder b : a.binders()) {
            if (isVoidBinder(b)) {
              continue;
            }
            payload.add(b);
          }
          if (payload.size() != callee.size()) {
            return null;
          }
          // B3: save-restore instead of a full scope copy (see Note [B3 laneOf
          // save-restore]).
          List<String> added = new ArrayList<>();
          List<Rep> old = new ArrayList<>();
          try {
            for (int i = 0; i < callee.size(); i++) {
              List<Rep> breps = payload.get(i).reps();
              if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
                  || !breps.get(0).equals(callee.get(i))) {
                return null;
              }
              laneBind(scope, payload.get(i).id().key(), breps.get(0), added, old);
            }
            return unboxedLanes(a.rhs(), scope);
          } finally {
            laneRestore(scope, added, old);
          }
        }
        // B3: save-restore instead of one full scope copy per alternative
        // (see Note [B3 laneOf save-restore]).
        List<Rep> lane = null;
        // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
        List<String> caseAdded = new ArrayList<>(1);
        List<Rep> caseOld = new ArrayList<>(1);
        if (c.binder() != null && c.binder().reps() != null
            && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid()) {
          laneBind(scope, c.binder().id().key(), c.binder().reps().get(0), caseAdded, caseOld);
        }
        try {
          for (Alt a : c.alts()) {
            int altBinders = a.binders() == null ? 0 : a.binders().size();
            // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
            List<String> added = new ArrayList<>(altBinders);
            List<Rep> old = new ArrayList<>(altBinders);
            if (a.binders() != null) {
              for (Binder b : a.binders()) {
                if (b.reps() != null && b.reps().size() == 1
                    && !b.reps().get(0).isVoid()) {
                  laneBind(scope, b.id().key(), b.reps().get(0), added, old);
                }
              }
            }
            List<Rep> arm;
            try {
              arm = unboxedLanes(a.rhs(), scope);
            } finally {
              laneRestore(scope, added, old);
            }
            if (arm == null) {
              return null;
            }
            if (lane == null) {
              lane = arm;
            } else if (!lane.equals(arm)) {
              return null;
            }
          }
        } finally {
          laneRestore(scope, caseAdded, caseOld);
        }
        return lane;
      }
      return null;
    }

    /**
     * W23: purity of a multi-result body. Tuple arguments are atoms (pure by
     * position); case scrutinees are either single-lane pure expressions
     * (the existing {@link #expr} gate, which also accumulates the guarded
     * flag and the call bit exactly like the single pass) or admitted
     * multi scrutinees (carry primops, multi-admitted calls); alternative
     * bodies recurse; tail calls target multi-admitted callees. Nested
     * single-lane calls are admitted exactly when the emitter can lower
     * them ({@link #nestedSingleOk}; leaf workers admit {@code $pure}
     * leaves, recursive workers additionally admit {@code $pureRec}
     * singles).
     *
     * @param allowRec true inside a recursive multi worker (the emitter
     *     owns depth/abort linkage there); false for leaves
     */
    boolean unboxedPure(Expr e, Map<String, Rep> scope, Set<String> eval, boolean allowRec) {
      if (e instanceof TickE t) {
        return unboxedPure(t.body(), scope, eval, allowRec);
      }
      if (e instanceof ConE c && isTupleConE(c)) {
        if (c.args() == null) {
          return false;
        }
        for (int i = 0; i < c.args().size(); i++) {
          if (isVoidTupleArg(c, i)) {
            continue;
          }
          if (argRep(c.args().get(i), scope) == null) {
            return false;
          }
        }
        return true;
      }
      if (e instanceof LetE l) {
        if (l.rec()) {
          return false;
        }
        // B3: save-restore instead of full scope/eval copies (see Note [B3
        // laneOf save-restore]); sequential puts keep each bind visible to
        // later binds exactly like the copies did.
        List<String> added = new ArrayList<>();
        List<Rep> old = new ArrayList<>();
        List<String> eKeys = new ArrayList<>();
        List<Boolean> eWas = new ArrayList<>();
        try {
          for (var b : l.binds()) {
            if (!(b.rhs() instanceof ConRhs cr)) {
              return false;
            }
            if (!conApp(cr.con().key(), cr.args(), scope)) {
              return false;
            }
            if (b.binder().reps() == null || b.binder().reps().size() != 1
                || b.binder().reps().get(0).isVoid() || !b.binder().reps().get(0).isRef()) {
              return false;
            }
            laneBind(scope, b.binder().id().key(), b.binder().reps().get(0), added, old);
            evalMut(eval, b.binder().id().key(), true, eKeys, eWas);
          }
          return unboxedPure(l.body(), scope, eval, allowRec);
        } finally {
          evalRestore(eval, eKeys, eWas);
          laneRestore(scope, added, old);
        }
      }
      if (e instanceof App app) {
        if (!multiAppOk(app, scope)) {
          return false;
        }
        calls = true;
        return true;
      }
      if (e instanceof CaseE c) {
        if (c.alts() == null || c.alts().isEmpty()) {
          return false;
        }
        if (multiAlt(c) != null && c.scrut() instanceof OpE op && multiScrut(op, c.alts().get(0),
            scope) != null) {
          return multiCaseUnboxedOk(c, scope, eval, allowRec);
        }
        // W259-02: a void foreign multi sequences its effect, then the
        // alternative body carries the multi result.
        if (isVoidForeignMulti(c, scope)) {
          return unboxedPure(c.alts().get(0).rhs(), scope, eval, allowRec);
        }
        if (c.scrut() instanceof App sapp && multiAppOk(sapp, scope)) {
          return multiAppCaseOk(c, sapp, scope, eval, allowRec);
        }
        if (!scrutPure(c.scrut(), scope, eval, allowRec)) {
          return false;
        }
        // B3: save-restore instead of one full scope/eval copy per
        // alternative (see Note [B3 laneOf save-restore]).
        // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
        List<String> caseAdded = new ArrayList<>(1);
        List<Rep> caseOld = new ArrayList<>(1);
        List<String> caseEKeys = new ArrayList<>();
        List<Boolean> caseEWas = new ArrayList<>();
        if (c.binder() != null && c.binder().reps() != null
            && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid()) {
          laneBind(scope, c.binder().id().key(), c.binder().reps().get(0), caseAdded, caseOld);
          evalMut(eval, c.binder().id().key(), true, caseEKeys, caseEWas);
        }
        try {
          for (Alt a : c.alts()) {
            List<String> added = new ArrayList<>();
            List<Rep> old = new ArrayList<>();
            List<String> eKeys = new ArrayList<>();
            List<Boolean> eWas = new ArrayList<>();
            try {
              if (!altBindersOk(a, scope, eval, added, old, eKeys, eWas)) {
                return false;
              }
              if (!unboxedPure(a.rhs(), scope, eval, allowRec)) {
                return false;
              }
            } finally {
              evalRestore(eval, eKeys, eWas);
              laneRestore(scope, added, old);
            }
          }
        } finally {
          evalRestore(eval, caseEKeys, caseEWas);
          laneRestore(scope, caseAdded, caseOld);
        }
        return true;
      }
      return false;
    }

    /**
     * W23: bind one alternative's declared binders into the scope/eval
     * sets (mirrors the {@link #laneOf} threading: data binders by
     * constructor fields when known, otherwise by declared rep).
     *
     * <p>B3: record-restore binder threading (see Note [B3 laneOf save-restore]).
     * Every lane {@code put} and evaluated-set mutation records into the
     * caller-owned lists; the caller restores both after the arm body, so one
     * shared map/set replaces the old per-arm copies (including the
     * shadowing proof-drop above, which replays exactly in reverse).
     */
    private boolean altBindersOk(Alt a, Map<String, Rep> scope, Set<String> eval,
        List<String> added, List<Rep> old, List<String> eKeys, List<Boolean> eWas) {
      if (a.binders() == null) {
        return true;
      }
      boolean boundByCon = false;
      if ("data".equals(a.c()) && a.con() != null) {
        List<Rep> fields = conFields.apply(a.con().key());
        if (fields != null && fields.size() == a.binders().size()) {
          boundByCon = true;
          for (int i = 0; i < fields.size(); i++) {
            Rep f = fields.get(i);
            List<Rep> breps = a.binders().get(i).reps();
            if (f == null || f.isVoid() || breps == null || breps.size() != 1
                || breps.get(0).isVoid() || breps.get(0).isRef() != f.isRef()) {
              return false;
            }
            // W34AE (slot3 slice C): word-typed fields are always evaluated
            // (unboxed values run no code); reference-typed fields may name
            // lazy thunks, so they stay out of the evaluated set, and when
            // they shadow an already-evaluated key the old proof drops (the
            // fresh binding is lazy until re-proved). Mirrors the leaf
            // {@code kase} threading exactly; without the removal a shadowed
            // lazy field inherits the outer box's proof and the guarded
            // word-bit site below loses its guard edge (fail-open).
            laneBind(scope, a.binders().get(i).id().key(), breps.get(0), added, old);
            evalMut(eval, a.binders().get(i).id().key(), !f.isRef(), eKeys, eWas);
          }
        }
      }
      if (!boundByCon) {
        for (Binder b : a.binders()) {
          if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
            return false;
          }
          laneBind(scope, b.id().key(), b.reps().get(0), added, old);
          evalMut(eval, b.id().key(), true, eKeys, eWas);
        }
      }
      return true;
    }

    /**
     * W23: purity of a multi-case over an admitted carry primop: both
     * results are evaluated words, so both binders join scope and eval and
     * only the body must be pure (mirrors {@link #multiCaseOk}, generalized
     * to a multi-result body).
     */
    private boolean multiCaseUnboxedOk(CaseE c, Map<String, Rep> scope, Set<String> eval,
        boolean allowRec) {
      Alt a = multiAlt(c);
      OpE op = (OpE) c.scrut();
      MultiDef md = multiScrut(op, a, scope);
      if (md == null) {
        return false;
      }
      Rep b0 = multiRep(md.out0());
      Rep b1 = multiRep(md.out1());
      if (b0 == null || b1 == null) {
        return false;
      }
      // B3: save-restore instead of full scope/eval copies (see Note [B3
      // laneOf save-restore]).
      List<String> added = new ArrayList<>();
      List<Rep> old = new ArrayList<>();
      List<String> eKeys = new ArrayList<>();
      List<Boolean> eWas = new ArrayList<>();
      laneBind(scope, a.binders().get(0).id().key(), b0, added, old);
      evalMut(eval, a.binders().get(0).id().key(), true, eKeys, eWas);
      laneBind(scope, a.binders().get(1).id().key(), b1, added, old);
      evalMut(eval, a.binders().get(1).id().key(), true, eKeys, eWas);
      try {
        return unboxedPure(a.rhs(), scope, eval, allowRec);
      } finally {
        evalRestore(eval, eKeys, eWas);
        laneRestore(scope, added, old);
      }
    }

    /**
     * W23: purity of a case over a multi-admitted call: the call itself is
     * pure when its lane arguments are atoms in scope (checked by {@link
     * #multiAppOk}), both its declared lanes are evaluated, and only the
     * body must be pure. Requires exactly one {@code data} alternative
     * whose binders match the callee lanes in order.
     */
    private boolean multiAppCaseOk(CaseE c, App sapp, Map<String, Rep> scope, Set<String> eval,
        boolean allowRec) {
      List<Rep> callee = multiAppLanes(sapp);
      if (callee == null || c.alts() == null || c.alts().size() != 1) {
        return false;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.binders() == null) {
        return false;
      }
      List<Binder> payload = new ArrayList<>();
      for (Binder b : a.binders()) {
        if (isVoidBinder(b)) {
          continue;
        }
        payload.add(b);
      }
      if (payload.size() != callee.size()) {
        return false;
      }
      // B3: save-restore instead of full scope/eval copies (see Note [B3
      // laneOf save-restore]).
      List<String> added = new ArrayList<>();
      List<Rep> old = new ArrayList<>();
      List<String> eKeys = new ArrayList<>();
      List<Boolean> eWas = new ArrayList<>();
      try {
        for (int i = 0; i < callee.size(); i++) {
          List<Rep> breps = payload.get(i).reps();
          if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
              || !breps.get(0).equals(callee.get(i))) {
            return false;
          }
          laneBind(scope, payload.get(i).id().key(), breps.get(0), added, old);
          evalMut(eval, payload.get(i).id().key(), true, eKeys, eWas);
        }
        calls = true;
        return unboxedPure(a.rhs(), scope, eval, allowRec);
      } finally {
        evalRestore(eval, eKeys, eWas);
        laneRestore(scope, added, old);
      }
    }

    /**
     * W23: purity of a single-lane scrutinee inside a multi body. Mirrors
     * {@link #expr} exactly, except bare calls go through {@link
     * #nestedSingleOk} instead of {@code appRef}: the emitter can only
     * lower calls it owns a raw worker for, so admission must not accept
     * anything else. Multi-admitted calls are refused here (they are only
     * valid at the multi-scrutinee and tail positions handled above).
     */
    boolean scrutPure(Expr e, Map<String, Rep> scope, Set<String> eval, boolean allowRec) {
      if (e instanceof LitE l) {
        // W259-02: the admitted &free function label scrutinizes as a
        // pure ADDR value (every other label still refuses).
        return isFinalizerFreeLabel(l.lit()) || litWord(l.lit()) != null;
      }
      if (e instanceof TickE t) {
        return scrutPure(t.body(), scope, eval, allowRec);
      }
      if (e instanceof ConE c) {
        return conApp(c.con().key(), c.args(), scope);
      }
      if (e instanceof OpE op) {
        return primOp(op, scope);
      }
      if (e instanceof App app && app.args().isEmpty()) {
        String k = app.fun().key();
        if (!scope.containsKey(k)) {
          return false;
        }
        Rep r = scope.get(k);
        return r == null || !r.isRef() || eval.contains(k);
      }
      if (e instanceof App app) {
        if (!nestedSingleOk(app, scope, allowRec)) {
          return false;
        }
        calls = true;
        return true;
      }
      if (e instanceof LetE l) {
        return scrutLet(l, scope, eval, allowRec);
      }
      if (e instanceof CaseE c) {
        return scrutKase(c, scope, eval, allowRec);
      }
      return false;
    }

    /** W23: {@link #let} with the body checked by {@link #scrutPure}. */
    private boolean scrutLet(LetE l, Map<String, Rep> scope, Set<String> eval, boolean allowRec) {
      if (l.rec()) {
        return false;
      }
      // B3: save-restore instead of full scope/eval copies (see Note [B3
      // laneOf save-restore]); sequential puts keep each bind visible to
      // later binds exactly like the copies did.
      List<String> added = new ArrayList<>();
      List<Rep> old = new ArrayList<>();
      List<String> eKeys = new ArrayList<>();
      List<Boolean> eWas = new ArrayList<>();
      try {
        for (var b : l.binds()) {
          if (!(b.rhs() instanceof ConRhs cr)) {
            return false;
          }
          if (!conApp(cr.con().key(), cr.args(), scope)) {
            return false;
          }
          if (b.binder().reps() == null || b.binder().reps().size() != 1
              || b.binder().reps().get(0).isVoid() || !b.binder().reps().get(0).isRef()) {
            return false;
          }
          laneBind(scope, b.binder().id().key(), b.binder().reps().get(0), added, old);
          evalMut(eval, b.binder().id().key(), true, eKeys, eWas);
        }
        return scrutPure(l.body(), scope, eval, allowRec);
      } finally {
        evalRestore(eval, eKeys, eWas);
        laneRestore(scope, added, old);
      }
    }

    /**
     * W23: {@link #kase} with every position checked by {@link #scrutPure}.
     * The shape gates (declared lane agreement, ref-ness, evaluated
     * binders) are identical: only the expression gate differs.
     */
    private boolean scrutKase(CaseE c, Map<String, Rep> scope, Set<String> eval, boolean allowRec) {
      if (c.alts() == null || c.alts().isEmpty()) {
        return false;
      }
      if (multiAlt(c) != null) {
        return false;
      }
      // W259-02: a void foreign multi in scrutinee position sequences its
      // effect, then the alternative body carries the scrutinee value.
      if (isVoidForeignMulti(c, scope)) {
        return scrutPure(c.alts().get(0).rhs(), scope, eval, allowRec);
      }
      if (!scrutPure(c.scrut(), scope, eval, allowRec)) {
        return false;
      }
      Rep scrutRep = c.altType() == null ? null : c.altType().rep();
      if (scrutRep == null || scrutRep.isVoid()) {
        return false;
      }
      Rep scrutLane = laneOf(c.scrut(), scope);
      if (scrutLane == null || scrutLane.isRef() != scrutRep.isRef()) {
        return false;
      }
      if ((isFloatKind(scrutLane.kind()) || isFloatKind(scrutRep.kind()))
          && !scrutLane.equals(scrutRep)) {
        return false;
      }
      // B3: the case binder is shared across arms (save-restore) instead of
      // copied per arm, and each arm extends it save-restore (see Note [B3
      // laneOf save-restore]).
      // B3: presized (see Note [B3 Core Codegen Perf] in Codegen.java).
      List<String> caseAdded = new ArrayList<>(1);
      List<Rep> caseOld = new ArrayList<>(1);
      List<String> caseEKeys = new ArrayList<>();
      List<Boolean> caseEWas = new ArrayList<>();
      if (c.binder() != null && c.binder().reps() != null
          && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        Rep bl = c.binder().reps().get(0);
        if (bl.isRef() != scrutRep.isRef()) {
          return false;
        }
        laneBind(scope, c.binder().id().key(), scrutLane != null ? scrutLane : bl,
            caseAdded, caseOld);
        evalMut(eval, c.binder().id().key(), true, caseEKeys, caseEWas);
      }
      try {
        for (Alt a : c.alts()) {
          List<String> armAdded = new ArrayList<>();
          List<Rep> armOld = new ArrayList<>();
          List<String> armEKeys = new ArrayList<>();
          List<Boolean> armEWas = new ArrayList<>();
          try {
            if (!altBindersOk(a, scope, eval, armAdded, armOld, armEKeys, armEWas)) {
              return false;
            }
            if (!scrutPure(a.rhs(), scope, eval, allowRec)) {
              return false;
            }
          } finally {
            evalRestore(eval, armEKeys, armEWas);
            laneRestore(scope, armAdded, armOld);
          }
        }
      } finally {
        evalRestore(eval, caseEKeys, caseEWas);
        laneRestore(scope, caseAdded, caseOld);
      }
      return true;
    }

    /**
     * W34AE: classify a saturated word-bit call site, or -1 when refused.
     * Returns the family opcode ({@code >= 0}) once admitted: the
     * int-returning family additionally needs the {@code I#} descriptor
     * proven present with exactly {@code [INT]} fields (the same shape
     * gate {@link Codegen} applies before boxing), while the same-box
     * family reuses the input box's own info and needs no descriptor.
     * Anything else (not a site, a non-lifted actual, or an unlinkable
     * int-returning box) is -1. Callers use the non-negative contract
     * only ({@code >= 0} means emittable); the family itself is re-derived
     * from the name at emission.
     */
    int wordBitSite(App app, Map<String, Rep> scope) {
      if (!WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args())) {
        return -1;
      }
      Rep got = argRep(app.args().get(0), scope);
      if (got == null || !got.isRef()) {
        return -1;
      }
      String name = app.fun().name();
      int intOp = WordBitCallSiteIntrinsic.intOp(name);
      if (intOp >= 0) {
        List<Rep> box = conFields.apply(WordBitCallSiteIntrinsic.INT_BOX_KEY);
        if (box == null || !box.equals(List.of(Rep.INT))) {
          return -1;
        }
        return intOp;
      }
      int sameBox = WordBitCallSiteIntrinsic.sameBoxOp(name);
      if (sameBox < 0) {
        return -1;
      }
      return sameBox;
    }

    /**
     * W34AE: admit a saturated word-bit call site. The single lifted
     * actual must be a plain atom; a variable that is not statically
     * evaluated marks the worker guarded (the emitter then threads the
     * existing guard channel, exactly like guarded division, so callers
     * inherit the abort cell through the established {@code needsAbort}
     * linkage with no new protocol).
     */
    boolean wordBitAdmit(App app, Map<String, Rep> scope, Set<String> eval) {
      if (wordBitSite(app, scope) < 0) {
        return false;
      }
      Arg a = app.args().get(0);
      if (!(a instanceof VarArg va) || !eval.contains(va.id().key())) {
        sawGuarded = true;
      }
      return true;
    }

    boolean appRef(App app, Map<String, Rep> scope, Set<String> eval) {
      String key = app.fun().key();
      // W257-01: raising has no channel in a $pure worker (the raw
      // convention carries no status), so the absent-sum-field panic
      // always stays on the eager path, which raises exactly. Refusing
      // here keeps the caller eager instead of miscompiling the raise.
      if (app.fun() != null && "absentSumFieldError".equals(app.fun().name())) {
        return deny("APP_ABSENT_SUM");
      }
      if (scope.containsKey(key)) {
        return app.args().isEmpty();
      }
      // W34AE: a saturated word-bit call-site intrinsic (the same formula
      // Codegen inlines on $direct registers) emits fully inline in $pure
      // workers: no Fiber frame, no import call, no heap traffic on the
      // fast path. It therefore admits without setting the call bit (the
      // worker still makes zero calls, so the leaf claim stays exact) and
      // marks the worker guarded exactly when the lifted argument is not
      // statically evaluated (an unevaluated Thunk, including an
      // exception-raising one, guard-bails to the eager $direct path, which
      // forces it with exact Haskell frames). The int-returning family
      // additionally needs the I# descriptor in this document (the same
      // gate as Codegen's wordBitIBox): without an [INT]-fielded I# key the
      // result box cannot link, so the site declines fail-closed.
      if (WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args())) {
        return wordBitAdmit(app, scope, eval);
      }
      Closure tc = fns.get(key);
      if (tc == null || tc.args() == null || app.args() == null) {
        return deny("APP_UNKNOWN_TARGET");
      }
      calls = true;
      List<Binder> formals = tc.args();
      if (app.args().size() != formals.size()) {
        return deny("APP_ARITY");
      }
      for (int i = 0; i < formals.size(); i++) {
        if (isVoidBinder(formals.get(i))) {
          continue;
        }
        if (formals.get(i).reps() == null || formals.get(i).reps().size() != 1
            || formals.get(i).reps().get(0).isVoid()) {
          return deny("APP_FORMAL_LANE");
        }
        Rep want = formals.get(i).reps().get(0);
        Rep got = argRep(app.args().get(i), scope);
        if (got == null || !got.equals(want)) {
          return deny("APP_ARG_LANE");
        }
      }
      if (!Boolean.TRUE.equals(pureNow.get(key))) {
        return deny("APP_CALLEE_IMPURE");
      }
      return true;
    }

    /**
     * B3: save-restore instead of leaking every bind into the caller's maps
     * (see Note [B3 laneOf save-restore]). The old shape put each binder
     * straight into the caller's scope/eval sets, so one {@code expr} walk
     * left the whole spine's bindings behind and every arm paid a full copy
     * to stay isolated. The new shape records its own binds and undoes them,
     * so an {@code expr} call leaves its input maps exactly as found; arm
     * isolation then needs only the tiny record lists.
     */
    boolean let(LetE l, Map<String, Rep> scope, Set<String> eval) {
      if (l.rec()) {
        return deny("LET_REC");
      }
      List<String> added = new ArrayList<>();
      List<Rep> old = new ArrayList<>();
      List<String> eKeys = new ArrayList<>();
      List<Boolean> eWas = new ArrayList<>();
      try {
        for (var b : l.binds()) {
          if (!(b.rhs() instanceof ConRhs cr)) {
            return deny("LET_NONCON");
          }
          if (!conApp(cr.con().key(), cr.args(), scope)) {
            return deny("LET_CON");
          }
          if (b.binder().reps() == null || b.binder().reps().size() != 1
              || b.binder().reps().get(0).isVoid() || !b.binder().reps().get(0).isRef()) {
            return deny("LET_BINDER");
          }
          laneBind(scope, b.binder().id().key(), b.binder().reps().get(0), added, old);
          evalMut(eval, b.binder().id().key(), true, eKeys, eWas);
        }
        return expr(l.body(), scope, eval);
      } finally {
        evalRestore(eval, eKeys, eWas);
        laneRestore(scope, added, old);
      }
    }

    boolean kase(CaseE c, Map<String, Rep> scope, Set<String> eval) {
      if (c.alts() == null || c.alts().isEmpty()) {
        return deny("CASE_EMPTY");
      }
      // W20-4: a multi unboxed-tuple case over an admitted two-result carry
      // primop binds both evaluated word results and checks only the body.
      if (multiAlt(c) != null) {
        if (!multiCaseOk(c, scope, eval)) {
          return deny("CASE_MULTI");
        }
        return true;
      }
      // W259-02: a void multi case over an admitted void foreign leg
      // (freeHaskellFunPtr, __hscore_set_errno) runs the effect once and
      // checks only the alternative body (the arm binds nothing).
      if (isVoidForeignMulti(c, scope)) {
        if (!expr(c.alts().get(0).rhs(), scope, eval)) {
          return deny("CASE_VOID_FOREIGN");
        }
        return true;
      }
      if (!expr(c.scrut(), scope, eval)) {
        return deny("CASE_SCRUT");
      }
      Rep scrutLane = laneOf(c.scrut(), scope);
      Rep scrutRep = c.altType() == null ? null : c.altType().rep();
      if (scrutRep == null) {
        // W34AE (slot3 slice C): alg/poly cases carry no declared rep (the
        // frontend files one only for prim/multi), which refused every data
        // case here and kept the data-alternative threading below (and the
        // scalar word-bit fast paths in the emitter) unreachable on
        // frontend-shaped documents. The scrutinee's value lane is the case
        // lane (exactly what the eager Codegen path cases on through
        // alt_type.t(), never on a declared rep). An unknown lane still
        // refuses below, and every downstream agreement gate stays exact, so
        // only structurally proven shapes admit.
        scrutRep = scrutLane;
      }
      if (scrutRep == null || scrutRep.isVoid()) {
        return deny("CASE_SCRUT_REP");
      }
      if (scrutLane == null || scrutLane.isRef() != scrutRep.isRef()) {
        return deny("CASE_SCRUT_LANE");
      }
      // W19-1: native FP lanes cannot reinterpret bits, so the value lane
      // and the declared case lane must match exactly when either side is
      // FP. Word lanes keep the legacy bits-compatible behavior.
      if ((isFloatKind(scrutLane.kind()) || isFloatKind(scrutRep.kind()))
          && !scrutLane.equals(scrutRep)) {
        return deny("CASE_SCRUT_FP");
      }
      boolean scrutEval = evalOf(c.scrut(), scope, eval);
      if (scrutRep.isRef() && !scrutEval) {
        return deny("CASE_UNEVAL");
      }
      boolean hasDefault = false;
      int dataAlts = 0;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          hasDefault = true;
        } else if ("data".equals(a.c())) {
          dataAlts++;
        } else if ("lit".equals(a.c())) {
          if (scrutRep.isRef()) {
            return deny("CASE_LIT_ON_REF");
          }
          if (a.lit() == null || litWord(a.lit()) == null) {
            return deny("CASE_LIT_NONWORD");
          }
          // W19-1: an FP scrutinee compares by value, so literal arms must
          // carry the same FP kind (a stray INT literal would compare
          // against reinterpreted bits instead of refusing).
          if (isFloatKind(scrutRep.kind())) {
            String wantKind =
                scrutRep.kind() == Rep.Kind.DOUBLE ? "double" : "float";
            if (!wantKind.equals(a.lit().kind())) {
              return deny("CASE_LIT_FP");
            }
          }
        } else {
          return deny("CASE_ALT_KIND");
        }
      }
      if (!scrutRep.isRef() && !hasDefault) {
        return deny("CASE_WORD_NO_DEFAULT");
      }
      if (scrutRep.isRef()) {
        for (Alt a : c.alts()) {
          if ("default".equals(a.c())) {
            continue;
          }
          if (!"data".equals(a.c())) {
            return deny("CASE_DATA_ALT");
          }
          // A data alternative without constructor identity cannot prove
          // its field shape; declining fail-closed here keeps malformed
          // documents out of the emitter (which dereferences the identity).
          if (a.con() == null) {
            return deny("CASE_DATA_CON");
          }
          List<Rep> fields = conFields.apply(a.con().key());
          if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
            return deny("CASE_DATA_ARITY");
          }
          for (int i = 0; i < fields.size(); i++) {
            Rep f = fields.get(i);
            List<Rep> breps = a.binders().get(i).reps();
            if (f == null || f.isVoid() || breps == null || breps.size() != 1
                || breps.get(0).isVoid() || breps.get(0).isRef() != f.isRef()) {
              return deny("CASE_DATA_BINDER");
            }
            // W19-1: FP fields/extracted lanes must match exactly (see conApp).
            if ((isFloatKind(f.kind()) || isFloatKind(breps.get(0).kind()))
                && !breps.get(0).equals(f)) {
              return deny("CASE_DATA_FP");
            }
          }
        }
        if (dataAlts >= 2 && !hasDefault) {
          return deny("CASE_DATA_NO_DEFAULT");
        }
      }
      // W19-1: a case binder carrying (or aliasing) an FP lane must match
      // it exactly: native locals cannot reinterpret bits, and a ref/word
      // copy into an FP local (or vice versa) would fail verification.
      // Non-FP lanes keep the legacy bits-copy behavior.
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()
          && (isFloatKind(scrutLane.kind())
              || isFloatKind(c.binder().reps().get(0).kind()))
          && !c.binder().reps().get(0).equals(scrutLane)) {
        return deny("CASE_BINDER_FP");
      }
      Rep lane = null;
      for (Alt a : c.alts()) {
        // B3: save-restore instead of one full scope/eval copy per arm (see
        // Note [B3 laneOf save-restore]); every put/add/remove below records
        // into these lists and replays in reverse, including the shadowing
        // proof-drop.
        List<String> added = new ArrayList<>();
        List<Rep> old = new ArrayList<>();
        List<String> eKeys = new ArrayList<>();
        List<Boolean> eWas = new ArrayList<>();
        if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid() && scrutEval) {
          laneBind(scope, c.binder().id().key(), c.binder().reps().get(0), added, old);
          evalMut(eval, c.binder().id().key(), true, eKeys, eWas);
        }
        // W34AE: thread data-alternative binders into the arm scope, exactly
        // like laneOf and the multi checker already do (a missing entry
        // here refused every consumer that unboxes a cased call result,
        // such as a word-bit wrapper call). The constructor gate above
        // proved each binder's rep matches its field, so scoping by
        // declared rep is exact. Word-typed fields are always evaluated
        // (unboxed values run no code), so they join the evaluated set;
        // reference-typed fields may name lazy thunks, so they stay out
        // (a later use either needs no evaluation proof or takes the
        // guarded channel, both sound).
        if ("data".equals(a.c()) && a.con() != null && a.binders() != null) {
          List<Rep> armFields = conFields.apply(a.con().key());
          if (armFields != null && armFields.size() == a.binders().size()) {
            for (int i = 0; i < armFields.size(); i++) {
              Rep armField = armFields.get(i);
              List<Rep> armBreps = a.binders().get(i).reps();
              if (armField == null || armField.isVoid() || armBreps == null
                  || armBreps.size() != 1 || armBreps.get(0).isVoid()
                  || armBreps.get(0).isRef() != armField.isRef()) {
                continue;
              }
              laneBind(scope, a.binders().get(i).id().key(), armBreps.get(0), added, old);
              if (!armField.isRef()) {
                evalMut(eval, a.binders().get(i).id().key(), true, eKeys, eWas);
              } else {
                // A ref-typed field may name a lazy thunk, so the fresh
                // binding is not evaluated. When it shadows an
                // already-evaluated key (an outer box reused as a field
                // name), drop that proof: the new binding is lazy until
                // the ConE-forwarding below (or a later evaluation)
                // re-proves it. Word-typed fields run no code, so their
                // evaluated proof above stays exact.
                evalMut(eval, a.binders().get(i).id().key(), false, eKeys, eWas);
              }
            }
          }
        }
        if ("data".equals(a.c()) && c.scrut() instanceof ConE sc
            && a.con() != null && a.con().key().equals(sc.con().key())) {
          for (int i = 0; i < a.binders().size() && i < sc.args().size(); i++) {
            Arg carg = sc.args().get(i);
            Rep cargRep = argRep(carg, scope);
            if (cargRep == null) {
              continue;
            }
            boolean cargEval = !cargRep.isRef();
            if (carg instanceof VarArg va) {
              cargEval = cargEval || eval.contains(va.id().key());
            } else {
              cargEval = true;
            }
            if (cargEval) {
              laneBind(scope, a.binders().get(i).id().key(), cargRep, added, old);
              evalMut(eval, a.binders().get(i).id().key(), true, eKeys, eWas);
            }
          }
        }
        Rep r;
        try {
          if (!expr(a.rhs(), scope, eval)) {
            return deny("CASE_ARM");
          }
          r = laneOf(a.rhs(), scope);
        } finally {
          evalRestore(eval, eKeys, eWas);
          laneRestore(scope, added, old);
        }
        if (r == null) {
          return deny("CASE_ARM_LANE");
        }
        if (lane == null) {
          lane = r;
        } else if (!lane.equals(r)) {
          return false;
        }
      }
      return true;
    }
  }

  // ---------------------------------------------------------- $pure emission

  /**
   * W16-5a: how a {@code $pureRec} worker reaches one same-module callee.
   *
   * @param label the callee's block label
   * @param params the callee's raw formal reps in order
   * @param wordResult true when the callee returns a raw word ({@code long})
   * @param recursive true for a fellow SCC member ({@code $pureRec} with
   *     depth/flag), false for a pure leaf (plain {@code $pure})
   * @param needsAbort W20-4: true when the leaf callee is guarded (its
   *     {@code $pure} worker takes a trailing abort cell, which the caller
   *     threads through from its own cell); always false for recursive
   *     targets (which carry depth plus the shared cell by shape)
   */
  record RecTarget(int label, List<Rep> params, boolean wordResult, Rep resultRep, boolean recursive,
      boolean needsAbort) {}

  /**
   * W23: linkage of one multi-result worker: its own block label, formal
   * reps, declared carrier lanes, and flavor. A leaf target runs as {@code
   * $unboxed} (no depth/abort linkage; a guarded leaf takes a trailing
   * {@code int[1]} cell like {@code $pure}); a recursive target runs as
   * {@code $pureRec} with a carrier return (depth countdown plus the shared
   * abort cell, like single {@code $pureRec}).
   */
  record UnboxedTarget(int label, List<Rep> params, List<Rep> lanes, boolean recursive,
      boolean needsAbort) {}

  /**
   * W16-5a: linkage of one {@code $pureRec} worker: its own identity key,
   * formals (mutable locals for self-tail loop-back), the depth countdown
   * and shared abort-cell locals, one scratch int local for the quantum
   * path, and whether the result is a word.
   */
  record RecInfo(String selfKey, List<Rep> formalReps, List<Codegen.Local> formals,
      Codegen.Local depth, Codegen.Local flag, Codegen.Local tmp, boolean wordResult,
      // W19-1: declared result lane; DOUBLE/FLOAT return native (dreturn/freturn).
      Rep resultRep) {}

  /**
   * Codegen-provided construction context: constructor metadata plus index
   * allocation in the module's {@code cons} table, plus {@code $pureRec}
   * call-target resolution.
   */
  interface Ctx {
    ClassDesc thisClass();

    int consIndex(String key);

    int conTag(String key) throws Codegen.Failure;

    List<Rep> conFields(String key) throws Codegen.Failure;

    /**
     * W16-5a: resolve a same-module call target inside a {@code $pureRec}
     * worker: the fellow SCC member's (or pure leaf's) block label, raw
     * formal lanes, and result lane. Null when the target has no raw worker
     * (the analysis guarantees every admitted worker's targets resolve, so
     * the emitter fails loudly on null instead of emitting an unsound call).
     */
    default RecTarget recTarget(String key) {
      return null;
    }

    /**
     * W23: resolve a same-module multi-result call target inside any worker:
     * the callee's block label, formal reps, declared carrier lanes, and
     * flavor. Null when the target owns no multi worker (admission
     * guarantees resolution, so the emitter fails loudly on null).
     */
    default UnboxedTarget unboxedTarget(String key) {
      return null;
    }
  }

  /**
   * Emit the body of a {@code b<N>$pure} worker: the formals are already
   * bound in the method locals; evaluate the closure body to one stack
   * value and return it. Only verdict-pure leaves reach here; anything else
   * fails loudly instead of emitting an unsound worker.
   *
   * <p>W20-4: a guarded leaf passes its trailing {@code int[1]} abort cell
   * as {@code guardFlag} (null for total leaves). A guarded division that
   * sees a zero divisor jumps to the shared abort block, which sets the
   * flag and returns a dummy value so the root callsite can run the normal
   * explicit-stack path (the same bailout contract as {@code $pureRec}).
   */
  static void emitPure(Codegen.Method m, Closure cl, Ctx ctx, boolean wordResult,
      Codegen.Local guardFlag)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    // W19-1: record FP formal lanes so load/store use dload/fload.
    registerFormals(emitter, cl, m);
    Label abortLab = null;
    if (guardFlag != null) {
      abortLab = m.cb.newLabel();
      emitter.guardFlag = guardFlag;
      emitter.guardAbort = abortLab;
      emitter.guardWordResult = wordResult;
    }
    emitter.value(cl.body());
    Rep result = singleResult(cl);
    if (result != null && result.kind() == Rep.Kind.DOUBLE) {
      m.cb.dreturn();
    } else if (result != null && result.kind() == Rep.Kind.FLOAT) {
      m.cb.freturn();
    } else if (wordResult) {
      m.cb.lreturn();
    } else {
      m.cb.areturn();
    }
    if (abortLab != null) {
      // The value path above always returns, so this block is unreachable
      // on the fall-through; bind it anyway to keep the label table
      // well-formed (same discipline as the word-case join).
      m.cb.labelBinding(abortLab);
      emitter.emitGuardAbort();
    }
  }

  /**
   * W19-1: record the native lane of every formal so {@code loadLocal} /
   * {@code storeLocal} emit {@code dload}/{@code fload} for FP formals.
   * Formals were bound into {@code m.locals} by the caller before this runs.
   * W23: zero-width formals carry no lane; their keys land in {@code
   * voidKeys} so call paths can elide void actuals positionally while the
   * worker descriptor stays payload-only.
   */
  private static void registerFormals(Emitter emitter, Closure cl, Codegen.Method m) {
    for (Binder a : cl.args()) {
      if (isVoidBinder(a)) {
        if (a.id() != null) {
          emitter.voidKeys.add(a.id().key());
        }
        continue;
      }
      if (a.reps() == null || a.reps().size() != 1 || a.reps().get(0).isVoid()) {
        continue;
      }
      Codegen.Local l = m.locals.get(a.id().key());
      if (l != null) {
        emitter.lanes.put(l, a.reps().get(0));
      }
    }
  }

  /**
   * W31: strip-mine plan for one canonical counted self-tail loop. {@code
   * cond} is the continue-condition ({@code LT}/{@code LE}/{@code GT}/
   * {@code GE}/{@code NE} between the {@code long} index formal and a
   * loop-invariant bound), {@code stepSign}/{@code stepMag} describe the
   * index advance ({@code idx += stepSign * stepMag}, {@code 1 <= stepMag <=
   * 64}), and {@code loopOnTrue} selects which arm of {@code topCase}
   * carries the self-tail call. {@code loopOnNonzero} is the arm holding
   * the self-tail call expressed as a tile-scrutinee outcome ({@code true}
   * when the self call sits in the {@code 1#} arm): for {@code ==#} loops
   * the continue-condition is the negated primop, so the loop arm is the
   * zero arm even though the guard condition reads "true". A tile of {@link
   * #SIMD_TILE} iterations is entered only when the overflow guard proves
   * all {@code 1024 * stepMag} advances stay in range and the
   * continue-condition holds throughout.
   */
  record TilePlan(CaseE topCase, Alt loopAlt, Cond cond, String idxKey, int idxRaw, int idxPay,
      boolean limitIsLit, long limitLit, String limitKey, int limitRaw, int limitPay,
      int stepSign, long stepMag, boolean loopOnTrue, boolean loopOnNonzero) {}

  // ---------------- Note [Tight scalar worker materialization] ----------------
  // P0 B3 tightens the three redundant materializations left in scalar
  // worker emission so small pure loops (multi-argument unboxed
  // self-recursion, unsigned-guarded Word/Word64 loops, variable-headed
  // case dispatch) stay well under the C2/Graal inline budgets. Every
  // change below is shape-keyed only (syntactic operand positions,
  // primop table names, lane agreement) with zero benchmark, symbol,
  // arity, or constant special-casing, and every miss keeps the
  // previous equally correct shape:
  //   (a) staged parallel copies in self-tail loop-backs: only a source
  //       whose local a write-back overwrites rides a staging temporary
  //       (see Emitter#needsStagingTmp); disjoint locals and literals
  //       move directly. Staged sources are immune (temporaries) and
  //       direct sources are disjoint from every store, so the
  //       parallel-copy semantics are unchanged while each disjoint
  //       actual saves one local plus one load/store pair per backedge.
  //   (b) inline unsigned-compare bias: WORD/WORD64 comparisons bias by
  //       MIN_VALUE on the operand stack instead of spilling both
  //       operands to staging locals first (argument pushes have no side
  //       effects, so the order and the biased lcmp are bit-identical),
  //       saving two locals plus two store/load pairs per site.
  //   (c) scrutinee-local reuse in word cases: a case over a bare
  //       variable already resident in an agreeing-lane local dispatches
  //       from that local (see Emitter#scrutineeLocal) instead of
  //       spilling a fresh copy, saving one store plus one local per
  //       such case. The dispatch reads the local exactly as the spill
  //       would; arms address the value through the case binder; binder
  //       slots are write-once and loop-back write-backs target entry
  //       formals only (distinct monotone-allocated slots), so no later
  //       store clobbers the reused local.
  // Fuel, depth, async/yield, and abort-gate emission is untouched on
  // every path (INV-STACK-001..005, INV-RTS-001..004), and every helper
  // fails closed to the legacy shape on any lane or shape surprise.
  /** W31: continue-conditions supported by strip-mining (signed, exact). */
  enum Cond { LT, LE, GT, GE, NE }

  /**
   * W16-5a: emit the body of a {@code b<N>$pureRec} worker. The method
   * signature is {@code (Fiber, formals.., int depth, int[] abort) ->
   * long/Object}. The body runs in tail position from a loop header: tail
   * calls within the SCC either loop back (self) or invoke the sibling
   * worker with {@code depth - 1} (mutual); non-tail calls pass
   * {@code depth - 1} and propagate the abort flag. Every abort path jumps
   * to the shared block at the end, which sets the flag and returns a
   * dummy value, so the root callsite can run the explicit-stack fallback.
   *
   * <p>W31: leaf self-tail workers run on activation-local fuel (an {@code
   * int} countdown), and canonical counted loops additionally gain a {@code
   * 1024}-iteration strip-mined inner tile.
   */
  static void emitPureRec(Codegen.Method m, Closure cl, Ctx ctx, RecInfo info)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    registerFormals(emitter, cl, m);
    emitter.rec = info;
    emitter.loopHead = m.cb.newLabel();
    emitter.abortLab = m.cb.newLabel();
    // W20-4: guarded divisions in a $pureRec worker reuse the worker's own
    // abort cell and block through the same guard channel as $pure leaves.
    emitter.guardFlag = info.flag();
    emitter.guardAbort = emitter.abortLab;
    emitter.guardWordResult = info.wordResult();
    // W31: activation-local fuel for leaf self-tail workers (zero nested
    // $pureRec calls and every self call in tail position; $pure leaf
    // calls are fuel-exact either way). P1-5: a value-position self call
    // would mint PURE_QUANTUM fiber fuel per looping inner activation, so
    // it disables local fuel (legacy heap quantum preserved bit-for-bit).
    emitter.useLocalFuel = callsSelfTail(cl.body(), info.selfKey())
        && !hasValueSelfCall(cl.body(), info.selfKey(), true)
        && !hasNestedPureRecCall(ctx, cl.body(), info.selfKey());
    if (emitter.useLocalFuel) {
      emitter.localFuel = new Codegen.Local(m.next, false);
      m.next += 1;
      emitLocalFuelPrologue(m, emitter);
    }
    // W31: strip-mined inner tile for canonical counted loops (needs local
    // fuel: the tile charges 1024 iterations once against the local pool).
    emitter.tilePlan = emitter.useLocalFuel
        ? matchTilePlan(ctx, cl, info) : null;
    if (emitter.tilePlan != null) {
      emitter.tileRemain = new Codegen.Local(m.next, false);
      m.next += 1;
      emitter.tileHead = m.cb.newLabel();
      emitter.tileCont = m.cb.newLabel();
      emitter.scalarHead = m.cb.newLabel();
      emitter.tileAbort = m.cb.newLabel();
      TILED_LOOPS.incrementAndGet();
    }
    m.cb.labelBinding(emitter.loopHead);
    if (emitter.tilePlan != null) {
      emitter.emitTilePrecheck();
      m.cb.labelBinding(emitter.tileHead);
      // P1-3: while the tile copy emits, every abort edge (fiber-gate
      // polls, depth checks, guard aborts, nested-call flag propagation
      // via returnDummy) funnels through the tile trampoline, which
      // refunds the unspent tile charge before reaching the shared block.
      Label savedAbort = emitter.abortLab;
      Label savedGuard = emitter.guardAbort;
      emitter.abortLab = emitter.tileAbort;
      emitter.guardAbort = emitter.tileAbort;
      emitter.inTile = true;
      boolean savedProven = emitter.depthProven;
      emitter.tail(cl.body());
      emitter.depthProven = savedProven;
      emitter.inTile = false;
      emitter.abortLab = savedAbort;
      emitter.guardAbort = savedGuard;
      m.cb.labelBinding(emitter.tileCont);
      emitter.emitTileContinue();
      m.cb.labelBinding(emitter.scalarHead);
    }
    emitter.tail(cl.body());
    if (emitter.tilePlan != null && emitter.tileAbortTaken) {
      m.cb.labelBinding(emitter.tileAbort);
      emitter.emitTileRefund();
      m.cb.goto_(emitter.abortLab);
    }
    m.cb.labelBinding(emitter.abortLab);
    emitter.emitAbort();
  }

  /**
   * W23: emit the body of a {@code b<N>$unboxed} worker: the formals are
   * already bound in the method locals; the multi-result body lowers to
   * one carrier construction per control-flow arm (every arm ends in {@code
   * areturn}, so no join block is needed). The method signature is {@code
   * (Fiber, formals..[, int[1]]) -> UnboxedRet}: no depth or abort linkage
   * (only acyclic leaves are emitted here), and no {@code f.w}/{@code f.r}
   * traffic. A guarded leaf threads a trailing {@code int[1]} cell exactly
   * like {@code $pure}; any bailout (guarded division, nested null
   * bounce) jumps to the shared epilogue, which sets the cell when
   * present and returns null (the bounce), so the root callsite runs the
   * normal explicit-stack path.
   */
  static void emitUnboxed(Codegen.Method m, Closure cl, Ctx ctx, List<Rep> lanes,
      Codegen.Local guardFlag)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    registerFormals(emitter, cl, m);
    emitter.multiOut = List.copyOf(lanes);
    emitter.bounceLab = m.cb.newLabel();
    if (guardFlag != null) {
      emitter.guardFlag = guardFlag;
      emitter.guardAbort = emitter.bounceLab;
    }
    emitter.multiTail(cl.body(), lanes);
    if (emitter.bounceUsed) {
      m.cb.labelBinding(emitter.bounceLab);
      if (guardFlag != null) {
        emitter.loadLocal(guardFlag);
        EmitterSupport.pushInt(m.cb, 0);
        EmitterSupport.pushInt(m.cb, 1);
        m.cb.iastore();
      }
      m.cb.aconst_null();
      m.cb.areturn();
    }
  }

  /**
   * W23: emit the body of a recursive multi-result worker (a {@code
   * $pureRec} method with a carrier return). The signature is {@code
   * (Fiber, formals.., int depth, int[] abort) -> UnboxedRet}. Self-tail
   * calls loop back to the method header in constant Java stack; mutual
   * tails and multi-scrutinee nests invoke the sibling with {@code depth -
   * 1}; every abort path jumps to the shared block, which sets the flag
   * and returns null (the bounce), so the root callsite runs the
   * explicit-stack fallback exactly like single {@code $pureRec}.
   */
  static void emitPureRecMulti(Codegen.Method m, Closure cl, Ctx ctx, RecInfo info,
      List<Rep> lanes)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    registerFormals(emitter, cl, m);
    emitter.rec = info;
    emitter.multiOut = List.copyOf(lanes);
    emitter.loopHead = m.cb.newLabel();
    emitter.abortLab = m.cb.newLabel();
    emitter.bounceLab = emitter.abortLab;
    emitter.guardFlag = info.flag();
    emitter.guardAbort = emitter.abortLab;
    m.cb.labelBinding(emitter.loopHead);
    emitter.multiTail(cl.body(), lanes);
    m.cb.labelBinding(emitter.abortLab);
    emitter.emitAbort();
  }

  /**
   * W31: emit the activation-local fuel prologue (before the loop header):
   * {@code take = f.fuel > Q ? Q : (f.fuel > 0 ? (int) f.fuel : 1);
   * f.fuel -= take; ticks = take}. Every comparison runs in {@code long}
   * space (a drained fiber with {@code f.fuel < Integer.MIN_VALUE} must
   * take the {@code take = 1} path; truncating with {@code l2i} first
   * could wrap to a positive take of up to {@code 2^31 - 1}). The {@code
   * take = 1} clamp preserves the exact first-tick poll semantics even
   * for a drained fiber (mirroring the legacy decrement-then-poll).
   */
  static void emitLocalFuelPrologue(Codegen.Method m, Emitter emitter) {
    Label notBig = m.cb.newLabel();
    Label takeDone = m.cb.newLabel();
    // f.fuel > Q -> take = Q.
    m.cb.aload(1);
    m.cb.getfield(CD_FIBER, "fuel", CD_long);
    m.cb.ldc((long) PURE_QUANTUM);
    m.cb.lcmp();
    m.cb.ifle(notBig);
    m.cb.ldc(PURE_QUANTUM);
    m.cb.istore(emitter.localFuel.slot());
    m.cb.goto_(takeDone);
    m.cb.labelBinding(notBig);
    // f.fuel <= Q: positive fuel is taken exactly, drained fuel takes 1.
    Label takeRest = m.cb.newLabel();
    m.cb.aload(1);
    m.cb.getfield(CD_FIBER, "fuel", CD_long);
    m.cb.lconst_0();
    m.cb.lcmp();
    m.cb.ifgt(takeRest);
    EmitterSupport.pushInt(m.cb, 1);
    m.cb.istore(emitter.localFuel.slot());
    m.cb.goto_(takeDone);
    m.cb.labelBinding(takeRest);
    // 0 < f.fuel <= Q: (int) f.fuel is exact, no truncation hazard.
    m.cb.aload(1);
    m.cb.getfield(CD_FIBER, "fuel", CD_long);
    m.cb.l2i();
    m.cb.istore(emitter.localFuel.slot());
    m.cb.labelBinding(takeDone);
    m.cb.aload(1);
    m.cb.dup();
    m.cb.getfield(CD_FIBER, "fuel", CD_long);
    m.cb.iload(emitter.localFuel.slot());
    m.cb.i2l();
    m.cb.lsub();
    m.cb.putfield(CD_FIBER, "fuel", CD_long);
  }

  /** W31: true when the body applies the closure to itself anywhere. */
  static boolean callsSelfTail(Expr body, String selfKey) {
    if (body instanceof App app) {
      if (app.fun().key().equals(selfKey)) {
        return true;
      }
    } else if (body instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && callsSelfTail(c.body(), selfKey)) {
          return true;
        }
      }
      return callsSelfTail(l.body(), selfKey);
    } else if (body instanceof CaseE c) {
      if (callsSelfTail(c.scrut(), selfKey)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (callsSelfTail(a.rhs(), selfKey)) {
          return true;
        }
      }
      return false;
    } else if (body instanceof TickE t) {
      return callsSelfTail(t.body(), selfKey);
    }
    return false;
  }

  /**
   * W31: true when the body calls the closure itself in value (non-tail)
   * position. Local fuel stays exact only when every self call is a tail
   * backedge: a value-position self call would run a nested activation
   * that takes {@code min(f.fuel, Q)} and restores {@code Q - k} on exit,
   * minting fuel per looping inner activation.
   */
  static boolean hasValueSelfCall(Expr body, String selfKey, boolean inTail) {
    if (body instanceof App app) {
      return app.fun().key().equals(selfKey) && !inTail;
    }
    if (body instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && hasValueSelfCall(c.body(), selfKey, false)) {
          return true;
        }
      }
      return hasValueSelfCall(l.body(), selfKey, inTail);
    }
    if (body instanceof CaseE c) {
      if (hasValueSelfCall(c.scrut(), selfKey, false)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasValueSelfCall(a.rhs(), selfKey, inTail)) {
          return true;
        }
      }
      return false;
    }
    if (body instanceof TickE t) {
      return hasValueSelfCall(t.body(), selfKey, inTail);
    }
    return false;
  }

  /**
   * W31: true when the body calls a fellow {@code $pureRec} worker (single
   * or carrier) other than the closure itself. Local fuel stays exact only
   * for leaf self-tail workers, so any nested recursive call disables it
   * (legacy heap quantum preserved bit-for-bit).
   */
  static boolean hasNestedPureRecCall(Ctx ctx, Expr body, String selfKey) {
    if (body instanceof App app) {
      if (!app.fun().key().equals(selfKey)) {
        RecTarget t = ctx.recTarget(app.fun().key());
        if (t != null && t.recursive()) {
          return true;
        }
        UnboxedTarget u = ctx.unboxedTarget(app.fun().key());
        if (u != null && u.recursive()) {
          return true;
        }
      }
      return false;
    }
    if (body instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && hasNestedPureRecCall(ctx, c.body(), selfKey)) {
          return true;
        }
      }
      return hasNestedPureRecCall(ctx, l.body(), selfKey);
    }
    if (body instanceof CaseE c) {
      if (hasNestedPureRecCall(ctx, c.scrut(), selfKey)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasNestedPureRecCall(ctx, a.rhs(), selfKey)) {
          return true;
        }
      }
      return false;
    }
    if (body instanceof TickE t) {
      return hasNestedPureRecCall(ctx, t.body(), selfKey);
    }
    return false;
  }

  /**
   * W31: signed relational primops eligible as tile continue-conditions.
   * Unsigned word compares are deliberately absent: the index formal must
   * be an {@code INT}/{@code INT64} lane (see {@link #longFormalPositions}),
   * so they are unreachable, and listing them would mislabel unsigned
   * semantics as signed.
   */
  private static Cond condOf(String primop) {
    return switch (primop) {
      case "<#", "ltInt64#" -> Cond.LT;
      case "<=#", "leInt64#" -> Cond.LE;
      case ">#", "gtInt64#" -> Cond.GT;
      case ">=#", "geInt64#" -> Cond.GE;
      // `==#`-true is `NE`-false; the caller flips the loop-on-true sense.
      case "==#", "eqInt64#" -> Cond.NE;
      case "/=#", "neInt64#" -> Cond.NE;
      default -> null;
    };
  }

  /** W31: negate a continue-condition (loop arm taken on false). */
  private static Cond negateCond(Cond c) {
    return switch (c) {
      case LT -> Cond.GE;
      case LE -> Cond.GT;
      case GT -> Cond.LE;
      case GE -> Cond.LT;
      case NE -> null;
    };
  }

  /** W31: raw and payload positions of one long-lane formal. */
  private record FormalSlots(int raw, int pay) {}

  /**
   * W31: raw/pay positions of the closure's long-lane parameters. Raw
   * positions index the JSTG actuals (voids included); payload positions
   * index the worker JVM locals (voids elided, matching {@code
   * RecInfo.formals}).
   */
  private static Map<String, FormalSlots> longFormalPositions(Closure cl) {
    Map<String, FormalSlots> out = new LinkedHashMap<>();
    List<Binder> args = cl.args();
    int pay = 0;
    for (int raw = 0; raw < args.size(); raw++) {
      Binder b = args.get(raw);
      if (isVoidBinder(b)) {
        continue;
      }
      if (b.reps() != null && b.reps().size() == 1) {
        Rep r = b.reps().get(0);
        if ((r.equals(Rep.INT) || r.equals(Rep.INT64)) && b.id() != null) {
          out.put(b.id().key(), new FormalSlots(raw, pay));
        }
      }
      pay++;
    }
    return out;
  }

  /**
   * W31: maximum counted-loop body AST nodes eligible for strip-mining.
   * Tiling emits the loop body twice; capping the body keeps the worker
   * clear of HotSpot's {@code HugeMethodLimit} (8000 bytes, never JIT
   * compiled) and the 64 KiB method limit. Canonical counted loops are a
   * handful of nodes, so this only refuses pathological bodies.
   * w280: tightened 128 -&gt; 64 so a duplicated tile copy cannot push a
   * counted worker over Graal's Tier-2 inlining budget; larger bodies
   * keep the lean single-copy scalar loop.
   */
  static final int TILE_MAX_AST_NODES = 64;

  /**
   * W28F: maximum CaseE/OpE nodes for a tileable loop body.
   * w280: tightened 10 -&gt; 8 for the same Tier-2 budget reason.
   */
  static final int TILE_MAX_CASE_OP_NODES = 8;

  /** W28F: maximum arithmetic primops for a tileable loop body. */
  static final int TILE_MAX_ARITH_PRIMOPS = 5;

  /**
   * W28F: true when the loop body holds any {@code *Array#}/{@code *Addr#}
   * primop (SWAR loops from CountedArrayLoopPass already process 64-bit
   * words; tiling them doubles bytecode and breaks C2 SWAR unrolling).
   */
  static boolean containsArrayAddrPrimop(Expr e) {
    if (e instanceof OpE op && op.op() != null && "primop".equals(op.op().k())
        && op.op().name() != null
        && (op.op().name().contains("Array#") || op.op().name().contains("Addr#"))) {
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && containsArrayAddrPrimop(c.body())) {
          return true;
        }
      }
      return containsArrayAddrPrimop(l.body());
    }
    if (e instanceof CaseE c) {
      if (containsArrayAddrPrimop(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsArrayAddrPrimop(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof TickE t) {
      return containsArrayAddrPrimop(t.body());
    }
    return false;
  }

  /** W28F: CaseE/OpE node and arithmetic-primop counts over a body. */
  private record TileCounts(int caseOp, int arith) {}

  private static TileCounts countTileNodes(Expr e) {
    if (e instanceof TickE t) {
      return countTileNodes(t.body());
    }
    if (e instanceof LetE l) {
      int c = 0;
      int a = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          TileCounts k = countTileNodes(cl.body());
          c += k.caseOp();
          a += k.arith();
        }
      }
      TileCounts k = countTileNodes(l.body());
      return new TileCounts(c + k.caseOp(), a + k.arith());
    }
    if (e instanceof CaseE c) {
      int cN = 1;
      int aN = 0;
      TileCounts s = countTileNodes(c.scrut());
      cN += s.caseOp();
      aN += s.arith();
      for (Alt al : c.alts()) {
        TileCounts k = countTileNodes(al.rhs());
        cN += k.caseOp();
        aN += k.arith();
      }
      return new TileCounts(cN, aN);
    }
    if (e instanceof OpE op) {
      int aN = (op.op() != null && "primop".equals(op.op().k())) ? 1 : 0;
      int cN = 1;
      if (op.args() != null) {
        for (Arg arg : op.args()) {
          if (arg instanceof VarArg) {
            continue;
          }
        }
      }
      return new TileCounts(cN, aN);
    }
    return new TileCounts(0, 0);
  }

  /**
   * W28F: true when the loop body exceeds the small vectorizable counted-loop
   * budget (genuinely small scalar loops tile; multi-multiply fusionKernel
   * bodies stay on the lean single-copy {@code $pureRec} loop).
   */
  static boolean tileBodyTooComplex(Expr e) {
    TileCounts k = countTileNodes(e);
    return k.caseOp() > TILE_MAX_CASE_OP_NODES || k.arith() > TILE_MAX_ARITH_PRIMOPS;
  }

  /** W31: count expression nodes (apps, ops, cases, lets, leaves). */
  static int astSize(Expr e) {
    if (e instanceof TickE t) {
      return 1 + astSize(t.body());
    }
    if (e instanceof LetE l) {
      int n = 1;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          n += astSize(c.body());
        } else {
          n += 1;
        }
      }
      return n + astSize(l.body());
    }
    if (e instanceof CaseE c) {
      int n = 1 + astSize(c.scrut());
      for (Alt a : c.alts()) {
        n += 1 + astSize(a.rhs());
      }
      return n;
    }
    return 1;
  }

  /**
   * W31: match a canonical counted self-tail loop for strip-mining. The
   * body (modulo {@code TickE} and closure-only {@code LetE} prefixes) must
   * be a {@code CaseE} over a signed relational primop between a {@code
   * long} index formal and a loop-invariant bound (formal or literal), with
   * exactly one arm reaching the self-tail call on every path and no other
   * exits, no nested recursive calls, and a constant non-zero step with
   * {@code |step| <= 64} resolved through case-bound primop temps. Anything
   * else returns {@code null} (fail-closed: scalar local-fuel loop).
   */
  static TilePlan matchTilePlan(Ctx ctx, Closure cl, RecInfo info) {
    // Tiling needs a full local quantum per tile; without it the precheck
    // could never enter and the tile copy would be dead code.
    if (PURE_QUANTUM < SIMD_TILE) {
      return null;
    }
    // Tiling duplicates the body; refuse oversized workers before any
    // matching work so emission can never push a method past
    // HugeMethodLimit or the 64 KiB limit.
    if (astSize(cl.body()) > TILE_MAX_AST_NODES) {
      return null;
    }
    // W28F: refuse strip-mining on SWAR/array loops (CountedArrayLoopPass
    // already unrolled 8-byte word loops at 0.46x native; tiling doubles
    // method bytecode and breaks C2 SWAR unrolling) and on complex
    // multi-multiply loop bodies (fusionKernel (x+a)*33+b with 9+ ops;
    // keep tail-sum at 0.13x while leaving the lean $pureRec loop).
    if (containsArrayAddrPrimop(cl.body())) {
      return null;
    }
    if (tileBodyTooComplex(cl.body())) {
      return null;
    }
    Expr body = cl.body();
    while (body instanceof TickE t) {
      body = t.body();
    }
    Set<String> prefixBound = new HashSet<>();
    while (body instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (!(b.rhs() instanceof Closure)) {
          return null;
        }
        prefixBound.add(b.binder().id().key());
      }
      body = l.body();
      while (body instanceof TickE t) {
        body = t.body();
      }
    }
    if (!(body instanceof CaseE c)) {
      return null;
    }
    if (!(c.scrut() instanceof OpE op)) {
      return null;
    }
    if (!"primop".equals(op.op().k()) || op.args() == null || op.args().size() != 2) {
      return null;
    }
    Cond rel = condOf(op.op().name());
    if (rel == null) {
      return null;
    }
    // `==#`-true is `NE`-false: the loop-on-true sense flips, so a
    // `case ==# of 1# -> exit; _ -> loop` (loop while not equal) tiles and a
    // loop-while-equal refuses below.
    boolean eqPrimop = "==#".equals(op.op().name()) || "eqInt64#".equals(op.op().name());
    if (!(op.args().get(0) instanceof VarArg idxVa)) {
      return null;
    }
    Map<String, FormalSlots> longFormals = longFormalPositions(cl);
    FormalSlots idxSlots = longFormals.get(idxVa.id().key());
    if (idxSlots == null) {
      return null;
    }
    String idxKey = idxVa.id().key();
    boolean limitIsLit = false;
    long limitLit = 0;
    String limitKey = null;
    FormalSlots limitSlots = null;
    Arg boundArg = op.args().get(1);
    if (boundArg instanceof VarArg limVa) {
      limitSlots = longFormals.get(limVa.id().key());
      if (limitSlots == null || limVa.id().key().equals(idxKey)) {
        return null;
      }
      limitKey = limVa.id().key();
    } else if (boundArg instanceof LitArg la && la.lit() != null
        && "number".equals(la.lit().kind()) && "int".equals(la.lit().type())) {
      try {
        limitLit = Long.parseLong(la.lit().value());
      } catch (NumberFormatException e) {
        return null;
      }
      limitIsLit = true;
    } else {
      return null;
    }
    if (c.alts() == null || c.alts().size() != 2) {
      return null;
    }
    Alt litAlt = null;
    Alt defaultAlt = null;
    for (Alt a : c.alts()) {
      if ("lit".equals(a.c()) && a.lit() != null && "1".equals(a.lit().value())) {
        if (litAlt != null) {
          return null;
        }
        litAlt = a;
      } else if ("default".equals(a.c())) {
        if (defaultAlt != null) {
          return null;
        }
        defaultAlt = a;
      } else {
        return null;
      }
    }
    if (litAlt == null || defaultAlt == null) {
      return null;
    }
    boolean selfInLit = containsSelfCall(litAlt.rhs(), info.selfKey());
    boolean selfInDefault = containsSelfCall(defaultAlt.rhs(), info.selfKey());
    if (selfInLit == selfInDefault) {
      return null;
    }
    boolean loopOnTrue = selfInLit ^ eqPrimop;
    Alt loopAlt = selfInLit ? litAlt : defaultAlt;
    Cond cond = loopOnTrue ? rel : negateCond(rel);
    if (cond == null) {
      return null;
    }
    // Reject value-shape surprises before the tail walk.
    if (!mustReachSelfTail(ctx, loopAlt.rhs(), info.selfKey(), true, prefixBound)) {
      return null;
    }
    if (!containsSelfCall(loopAlt.rhs(), info.selfKey())) {
      return null;
    }
    // Bound/index keys must not be shadowed anywhere in the loop arm.
    Set<String> rebound = new HashSet<>();
    collectBoundKeys(loopAlt.rhs(), rebound);
    if (rebound.contains(idxKey) || (limitKey != null && rebound.contains(limitKey))) {
      return null;
    }
    // Resolve the step: self-call index actual through case-bound primop temps.
    Map<String, Long> stepDefs = new HashMap<>();
    collectStepDefs(loopAlt.rhs(), idxKey, stepDefs);
    StepUse use = findSelfStep(loopAlt.rhs(), info.selfKey(), idxKey, cl.args().size(),
        idxSlots.raw(), stepDefs);
    if (use == null || use == REFUSE_STEP) {
      return null;
    }
    if (use.delta() == 0 || use.delta() == Long.MIN_VALUE || Math.abs(use.delta()) > 64) {
      return null;
    }
    int stepSign = use.delta() > 0 ? 1 : -1;
    // Direction must agree with the continue-condition.
    boolean okDir = switch (cond) {
      case LT, LE -> stepSign > 0;
      case GT, GE -> stepSign < 0;
      case NE -> true;
    };
    if (!okDir) {
      return null;
    }
    // NE loops pin the direction at tile entry through the signed-side
    // guard; a wrong-direction entry falls to scalar and exits on the first
    // check exactly.
    // Limit invariance: the self call must pass the bound through unchanged.
    if (!limitPassedThrough(loopAlt.rhs(), info.selfKey(), limitIsLit, limitKey,
        limitIsLit ? -1 : limitSlots.raw(), cl.args().size())) {
      return null;
    }
    // P1-1: the tile branches on the scrutinee outcome, not on the guard
    // sense: the loop arm is the nonzero arm exactly when the self call
    // sits in the `1#` arm (`selfInLit`), independent of `loopOnTrue`.
    boolean loopOnNonzero = selfInLit;
    return new TilePlan(c, loopAlt, cond, idxKey, idxSlots.raw(), idxSlots.pay(), limitIsLit,
        limitLit, limitKey, limitIsLit ? -1 : limitSlots.raw(),
        limitIsLit ? -1 : limitSlots.pay(), stepSign, Math.abs(use.delta()), loopOnTrue,
        loopOnNonzero);
  }

  /** W31: whether the subtree applies the closure to itself. */
  private static boolean containsSelfCall(Expr e, String selfKey) {
    if (e instanceof App app) {
      if (app.fun().key().equals(selfKey)) {
        return true;
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && containsSelfCall(c.body(), selfKey)) {
          return true;
        }
      }
      return containsSelfCall(l.body(), selfKey);
    }
    if (e instanceof CaseE c) {
      if (containsSelfCall(c.scrut(), selfKey)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsSelfCall(a.rhs(), selfKey)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof TickE t) {
      return containsSelfCall(t.body(), selfKey);
    }
    return false;
  }

  /**
   * W31: prove every tail path of the loop arm reaches a self-tail call.
   * Value-position nested calls must be non-recursive (pure leaves commit
   * or unwind exactly); any terminal value, mutual/leaf tail transfer, or
   * nested (non-tail or recursive) self call refuses the tile.
   */
  private static boolean mustReachSelfTail(Ctx ctx, Expr e, String selfKey, boolean inTail,
      Set<String> prefixBound) {
    if (e instanceof App app) {
      if (app.fun().key().equals(selfKey)) {
        return inTail && app.args() != null && !app.args().isEmpty();
      }
      if (inTail) {
        return false;
      }
      RecTarget t = ctx.recTarget(app.fun().key());
      if (t != null && t.recursive()) {
        return false;
      }
      UnboxedTarget u = ctx.unboxedTarget(app.fun().key());
      if (u != null && u.recursive()) {
        return false;
      }
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          if (!mustReachSelfTail(ctx, c.body(), selfKey, false, prefixBound)) {
            return false;
          }
        }
      }
      return mustReachSelfTail(ctx, l.body(), selfKey, inTail, prefixBound);
    }
    if (e instanceof CaseE c) {
      if (!mustReachSelfTail(ctx, c.scrut(), selfKey, false, prefixBound)) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!mustReachSelfTail(ctx, a.rhs(), selfKey, inTail, prefixBound)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof TickE t) {
      return mustReachSelfTail(ctx, t.body(), selfKey, inTail, prefixBound);
    }
    // OpE/ConE/LitE/ConRhs values: terminal in tail position.
    return !inTail;
  }

  /** W31: collect binder keys introduced in a subtree (shadow check). */
  private static void collectBoundKeys(Expr e, Set<String> out) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          collectBoundKeys(c.body(), out);
        }
      }
      collectBoundKeys(l.body(), out);
    } else if (e instanceof CaseE c) {
      if (c.binder() != null && c.binder().id() != null) {
        out.add(c.binder().id().key());
      }
      for (Alt a : c.alts()) {
        if (a.binders() != null) {
          for (Binder b : a.binders()) {
            out.add(b.id().key());
          }
        }
        collectBoundKeys(a.rhs(), out);
      }
      collectBoundKeys(c.scrut(), out);
    } else if (e instanceof TickE t) {
      collectBoundKeys(t.body(), out);
    }
  }

  /**
   * W31: collect case-bound index-step temps: {@code case +# idx k of s ->
   * ...} (and {@code -#}/{@code plusInt64#}/{@code subInt64#}) mapping {@code
   * s -> delta}. Only single-default-alternative cases over the exact index
   * variable with an integer literal step qualify.
   */
  private static void collectStepDefs(Expr e, String idxKey, Map<String, Long> out) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof OpE op && "primop".equals(op.op().k())
          && op.args() != null && op.args().size() == 2
          && op.args().get(0) instanceof VarArg va && va.id().key().equals(idxKey)
          && op.args().get(1) instanceof LitArg la && la.lit() != null
          && "number".equals(la.lit().kind())
          && c.alts() != null && c.alts().size() == 1
          && "default".equals(c.alts().get(0).c())
          && c.binder() != null && c.binder().id() != null) {
        long k;
        try {
          k = Long.parseLong(la.lit().value());
        } catch (NumberFormatException ex) {
          k = Long.MIN_VALUE;
        }
        Long delta = switch (op.op().name()) {
          case "+#", "plusInt64#" -> k == Long.MIN_VALUE ? null : k;
          case "-#", "subInt64#" -> k == Long.MIN_VALUE ? null : -k;
          default -> null;
        };
        if (delta != null) {
          out.put(c.binder().id().key(), delta);
        }
      }
      collectStepDefs(c.scrut(), idxKey, out);
      for (Alt a : c.alts()) {
        collectStepDefs(a.rhs(), idxKey, out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c2) {
          collectStepDefs(c2.body(), idxKey, out);
        }
      }
      collectStepDefs(l.body(), idxKey, out);
    } else if (e instanceof TickE t) {
      collectStepDefs(t.body(), idxKey, out);
    }
  }

  /** W31: one self-tail call's resolved index advance. */
  private record StepUse(long delta) {}

  /**
   * W31: find a self-tail call and resolve its index-actual advance. The
   * actual must name a case-bound step temp or the index formal itself
   * (delta 0, refused by the caller); every self call in the arm must
   * agree. P1-4: returns {@code null} only when the subtree holds no self
   * call; a present but unresolvable or mismatching self call returns
   * {@link #REFUSE_STEP} so the tile refuses instead of guarding the
   * wrong step.
   */
  private static StepUse findSelfStep(Expr e, String selfKey, String idxKey, int arity,
      int idxPos, Map<String, Long> stepDefs) {
    if (e instanceof App app) {
      if (app.fun().key().equals(selfKey)) {
        if (app.args() == null || app.args().size() != arity || idxPos >= arity) {
          return REFUSE_STEP;
        }
        Arg actual = payloadArg(app.args(), idxPos);
        if (!(actual instanceof VarArg va) || va.id() == null) {
          // Literal, constructor, or missing index actual: the call resets
          // or scales the index (e.g. `go 0# n`, `go (i *# 2#) n`).
          return REFUSE_STEP;
        }
        Long d = stepDefs.get(va.id().key());
        if (d != null) {
          return new StepUse(d);
        }
        if (va.id().key().equals(idxKey)) {
          // Unadvanced index: delta 0, refused by the caller.
          return new StepUse(0);
        }
        // Unknown index variable: resets or rescales the index.
        return REFUSE_STEP;
      }
      // Value-position nested calls carry no step information.
      return null;
    }
    if (e instanceof LetE l) {
      StepUse out = null;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          StepUse u = findSelfStep(c.body(), selfKey, idxKey, arity, idxPos, stepDefs);
          if (u == null) {
            continue;
          }
          if (u == REFUSE_STEP) {
            return REFUSE_STEP;
          }
          if (out == null) {
            out = u;
          } else if (out.delta() != u.delta()) {
            return REFUSE_STEP;
          }
        }
      }
      StepUse u = findSelfStep(l.body(), selfKey, idxKey, arity, idxPos, stepDefs);
      return mergeStep(out, u);
    }
    if (e instanceof CaseE c) {
      StepUse out = findSelfStep(c.scrut(), selfKey, idxKey, arity, idxPos, stepDefs);
      if (out == REFUSE_STEP) {
        return REFUSE_STEP;
      }
      for (Alt a : c.alts()) {
        StepUse u = findSelfStep(a.rhs(), selfKey, idxKey, arity, idxPos, stepDefs);
        if (u == REFUSE_STEP) {
          return REFUSE_STEP;
        }
        out = mergeStep(out, u);
        if (out == REFUSE_STEP) {
          return REFUSE_STEP;
        }
      }
      return out;
    }
    if (e instanceof TickE t) {
      return findSelfStep(t.body(), selfKey, idxKey, arity, idxPos, stepDefs);
    }
    return null;
  }

  /**
   * W31: raw positional actual ({@code app.args()} keeps zero-width actuals,
   * so callers pass raw positions such as {@code FormalSlots.raw()}; the
   * elision happens later in {@link Emitter#payloadArgs}).
   */
  private static Arg payloadArg(List<Arg> args, int pos) {
    if (pos < 0 || pos >= args.size()) {
      return null;
    }
    return args.get(pos);
  }

  /** W31: fail-closed step refusal (see {@link #findSelfStep}). */
  private static final StepUse REFUSE_STEP = new StepUse(Long.MIN_VALUE);

  private static StepUse mergeStep(StepUse a, StepUse b) {
    if (a == null) {
      return b;
    }
    if (b == null) {
      return a;
    }
    if (a == REFUSE_STEP || b == REFUSE_STEP) {
      return REFUSE_STEP;
    }
    if (a.delta() != b.delta()) {
      return REFUSE_STEP;
    }
    return a;
  }

  /**
   * W31: the self call must pass the loop-invariant bound through
   * unchanged (same variable, or the literal when the bound is one). Every
   * self call in the arm must agree.
   */
  private static boolean limitPassedThrough(Expr e, String selfKey, boolean limitIsLit,
      String limitKey, int limitPos, int arity) {
    if (e instanceof App app) {
      if (app.fun().key().equals(selfKey)) {
        if (limitIsLit) {
          return true;
        }
        if (app.args() == null || limitPos < 0 || limitPos >= app.args().size()) {
          return false;
        }
        Arg actual = app.args().get(limitPos);
        return actual instanceof VarArg va && va.id().key().equals(limitKey);
      }
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c
            && !limitPassedThrough(c.body(), selfKey, limitIsLit, limitKey, limitPos, arity)) {
          return false;
        }
      }
      return limitPassedThrough(l.body(), selfKey, limitIsLit, limitKey, limitPos, arity);
    }
    if (e instanceof CaseE c) {
      if (!limitPassedThrough(c.scrut(), selfKey, limitIsLit, limitKey, limitPos, arity)) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!limitPassedThrough(a.rhs(), selfKey, limitIsLit, limitKey, limitPos, arity)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof TickE t) {
      return limitPassedThrough(t.body(), selfKey, limitIsLit, limitKey, limitPos, arity);
    }
    return true;
  }

  /** W16-5a: runtime linkage reachable from generated {@code $pureRec} bodies. */
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  /**
   * W257-01: Pixel open-flag/mode legs reachable from generated {@code
   * $pure} bodies. {@code PosixOpenFlags} is a pure-Java constants
   * class, so its static fields and predicate helpers link exactly
   * like the {@code java.lang.Long} helpers above.
   */
  private static final ClassDesc CD_PIXEL_POSIX = ClassDesc.of("ghcjvm.rts.PosixOpenFlags");
  /** W262-01: {@code PosixPidOps} for the pinned getpid leg in {@code $pure} bodies. */
  private static final ClassDesc CD_PIXEL_PID = ClassDesc.of("ghcjvm.rts.PosixPidOps");
  /** W262-01: {@code int getpid()} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_GETPID =
      MethodTypeDesc.of(CD_int);
  /** W257-01: {@code s_isreg(int)}/{@code s_isdir(int)} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_PRED =
      MethodTypeDesc.of(CD_boolean, CD_int);
  /**
   * W258-05: pointer-identity legs reachable from generated {@code
   * $pure} bodies. {@code ClosurePtrOps} is a pure-Java RTS class (no
   * fiber, no park); its identity legs link exactly like the {@code
   * java.lang.Long} helpers above.
   */
  private static final ClassDesc CD_CLOSUREPTR = ClassDesc.of("ghcjvm.rts.ClosurePtrOps");
  /** W258-05: {@code aToWord(Object)} descriptor. */
  private static final MethodTypeDesc MT_PTR_WORD =
      MethodTypeDesc.of(CD_long, CD_Object);
  /** W258-05: {@code reallyUnsafePtrEqualityUpToTag(Object, Object)} descriptor. */
  private static final MethodTypeDesc MT_PTR_EQ_UPTOTAG =
      MethodTypeDesc.of(CD_int, CD_Object, CD_Object);
  /**
   * W259-02: pinned alloc/FD/errno legs reachable from generated {@code
   * $pure} bodies. All are synchronous, non-parking, fiber-free RTS
   * legs over the exact eager method types (referenced {@code
   * MethodTypeDesc}s mirror {@code Codegen}'s pinned emitters, so a
   * signature drift fails the build instead of mislinking).
   */
  private static final ClassDesc CD_PURE_MALLOC = ClassDesc.of("ghcjvm.rts.MallocOps");
  /** W259-02: {@code calloc(long, long)} descriptor. */
  private static final MethodTypeDesc MT_PURE_CALLOC =
      MethodTypeDesc.of(Codegen.CD_ADDR, CD_long, CD_long);
  /** W259-02: {@code realloc(Addr, long)} descriptor. */
  private static final MethodTypeDesc MT_PURE_REALLOC =
      MethodTypeDesc.of(Codegen.CD_ADDR, Codegen.CD_ADDR, CD_long);
  /** W259-02: {@code freeHaskellFunPtr(Addr)} descriptor. */
  private static final MethodTypeDesc MT_PURE_FREE_HASKELL_FUN_PTR =
      MethodTypeDesc.of(CD_void, Codegen.CD_ADDR);
  /** W259-02: {@code finalizerFreeAddress()} descriptor. */
  private static final MethodTypeDesc MT_PURE_FINALIZER_FREE =
      MethodTypeDesc.of(Codegen.CD_ADDR);
  /** W259-02: {@code PosixFdTable} for the file-lock legs. */
  private static final ClassDesc CD_PURE_FDTABLE = ClassDesc.of("ghcjvm.rts.PosixFdTable");
  /** W259-02: {@code lockFile(int, long, long, int)} descriptor. */
  private static final MethodTypeDesc MT_PURE_FD_LOCK =
      MethodTypeDesc.of(CD_int, CD_int, CD_long, CD_long, CD_int);
  /** W259-02: {@code unlockFile(long)} descriptor. */
  private static final MethodTypeDesc MT_PURE_FD_UNLOCK =
      MethodTypeDesc.of(CD_int, CD_long);
  /** W259-02: {@code RtsErrorAndMonadOps} for the errno setter leg. */
  private static final ClassDesc CD_PURE_RTSERR = ClassDesc.of("ghcjvm.rts.RtsErrorAndMonadOps");
  /** W259-02: {@code __hscore_set_errno(long)} descriptor. */
  private static final MethodTypeDesc MT_PURE_SET_ERRNO =
      MethodTypeDesc.of(CD_void, CD_long);
  /**
   * W261: {@code EnvOps} / {@code EventManagerStore} legs reachable from
   * generated {@code $pure} bodies (mirrors {@code Codegen}'s W260 pinned
   * emitters; referenced descriptors so a signature drift fails the build).
   */
  private static final ClassDesc CD_PURE_ENVOPS = ClassDesc.of("ghcjvm.rts.EnvOps");
  /** W261: {@code EnvOps.setenv(Addr, Addr, long)} descriptor. */
  private static final MethodTypeDesc MT_PURE_ENVOPS_SETENV =
      MethodTypeDesc.of(CD_int, Codegen.CD_ADDR, Codegen.CD_ADDR, CD_long);
  /** W261: {@code EnvOps.unsetenv(Addr)} descriptor. */
  private static final MethodTypeDesc MT_PURE_ENVOPS_UNSETENV =
      MethodTypeDesc.of(CD_int, Codegen.CD_ADDR);
  /** W261: {@code EventManagerStore} class for the IO-control fd leg. */
  private static final ClassDesc CD_PURE_EVTSTORE =
      ClassDesc.of("ghcjvm.rts.EventManagerStore");
  /** W261: {@code setIOManagerControlFd(int)} descriptor. */
  private static final MethodTypeDesc MT_PURE_SET_IO_CONTROL_FD =
      MethodTypeDesc.of(CD_void, CD_int);
  /** W263: {@code PosixFdOps} class for the timer/wakeup fd legs. */
  private static final ClassDesc CD_PURE_FDOPS =
      ClassDesc.of("ghcjvm.rts.PosixFdOps");
  /** W263: {@code setTimerManagerControlFd(long)} descriptor. */
  private static final MethodTypeDesc MT_PURE_SET_TIMER_CONTROL_FD =
      MethodTypeDesc.of(CD_void, CD_long);
  /** W263: {@code setIOManagerWakeupFd(long)} descriptor. */
  private static final MethodTypeDesc MT_PURE_SET_IO_WAKEUP_FD =
      MethodTypeDesc.of(CD_void, CD_long);
  /** W261: {@code MallocOps.invokeForeign(String, String, Object[])} descriptor. */
  private static final MethodTypeDesc MT_PURE_INVOKE_FOREIGN = MethodTypeDesc.of(CD_Object,
      ClassDesc.of("java.lang.String"), ClassDesc.of("java.lang.String"),
      ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
  /** W261: {@code MallocOps.resolveLabel(String)} descriptor. */
  private static final MethodTypeDesc MT_PURE_RESOLVE_LABEL =
      MethodTypeDesc.of(Codegen.CD_ADDR, ClassDesc.of("java.lang.String"));
  /**
   * W34I: {@code $pureRec} cold-step refill and elision gate. {@code
   * JvmDirectSupport} is on the {@code Loader} runtime allowlist, so
   * generated workers may call these static probes directly.
   */
  private static final ClassDesc CD_JVM_DIRECT_SUPPORT =
      ClassDesc.of("ghcjvm.rts.JvmDirectSupport");
  private static final ClassDesc CD_INT_ARRAY = ClassDesc.ofDescriptor("[I");
  private static final MethodTypeDesc MT_REFILL_PURE_REC_FUEL =
      MethodTypeDesc.of(CD_boolean, CD_FIBER, CD_INT_ARRAY, CD_int, CD_int);
  private static final MethodTypeDesc MT_SKIP_PURE_REC_FUEL =
      MethodTypeDesc.of(CD_boolean, CD_FIBER);
  /** W23: pure-{@code <init>} multi-result carriers (see {@code UnboxedRet}). */
  static final ClassDesc CD_UNBOXED_RET = ClassDesc.of("ghcjvm.rts.UnboxedRet");
  private static final ClassDesc CD_JLONG = ClassDesc.of("java.lang.Long");
  /** w286-e02: raw-bit FP cast statics (see {@link Emitter#fpConv}). */
  private static final ClassDesc CD_JDOUBLE = ClassDesc.of("java.lang.Double");
  private static final ClassDesc CD_JFLOAT = ClassDesc.of("java.lang.Float");
  private static final MethodTypeDesc MT_D_LONG = MethodTypeDesc.of(CD_long, CD_double);
  private static final MethodTypeDesc MT_LONG_D = MethodTypeDesc.of(CD_double, CD_long);
  private static final MethodTypeDesc MT_F_INT = MethodTypeDesc.of(CD_int, CD_float);
  private static final MethodTypeDesc MT_INT_F = MethodTypeDesc.of(CD_float, CD_int);
  /** W20-4: {@code Math.unsignedMultiplyHigh} for {@code timesWord2#}. */
  private static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");
  private static final MethodTypeDesc MT_J_LONG_INT = MethodTypeDesc.of(CD_int, CD_long);
  private static final MethodTypeDesc MT_J_LONG_LONG = MethodTypeDesc.of(CD_long, CD_long);
  /**
   * B3: the single-field box fixup {@code <init>} descriptor, built once
   * (the old per-emit shape allocated a fresh descriptor per box).
   */
  private static final MethodTypeDesc MT_CON_W1_FIXUP =
      MethodTypeDesc.of(CD_void, Codegen.CD_INFO, CD_long);
  /**
   * W34AE: word-bit inline linkage. {@code Thunk} and the {@code Con.W1}
   * shape go through the same paths the eager {@code $direct} intrinsic
   * ({@code Codegen#tryEmitWordBitCallSite}) and the existing worker box
   * builder ({@link #con}) already link, so no new Loader surface is
   * needed: {@code unwrapIfCon} peeks evaluated thunks without forcing,
   * and the Java reference formulas below are the exact {@code
   * java.lang.Long} calls Codegen emits.
   */
  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  private static final MethodTypeDesc MT_THUNK_UNWRAP =
      MethodTypeDesc.of(CD_Object, CD_Object);

  /**
   * W34AE (slot3 slice C): a let-bound single-field box whose payload is
   * kept in a raw-long local instead of a heap box. The payload local holds
   * exactly the long the box would have carried (box-then-unbox is the
   * identity on it), so every forwarded consumer observes bit-identical
   * values with no allocation, no charge, no {@code unwrapIfCon}, no
   * {@code checkcast}, and no {@code getfield}. Forwarding is sound only
   * while the environment still binds the box key to this exact local (an
   * inner scope that rebinds the key shadows it, and the forwarder
   * deactivates by identity check).
   */
  record FwdBox(String conKey, Codegen.Local payload, Rep lane) {}

  /**
   * W34AE (slot3 slice C): true when {@code key} occurs free in {@code e}.
   * A binder for the same key hides outer mentions (they name the inner
   * binding, not {@code key}), so shadowing scopes are tracked exactly.
   * Conservative on unknown shapes (reports a mention): every caller treats
   * a reported mention as liveness, which can only decline a fast path.
   */
  static boolean mentionsKey(Expr e, String key) {
    return mentionsKeyIn(e, key, false);
  }

  private static boolean mentionsArg(List<Arg> args, String key) {
    if (args == null) {
      return false;
    }
    for (Arg a : args) {
      if (a instanceof VarArg va && va.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  static boolean mentionsKeyIn(Expr e, String key, boolean shadowed) {
    if (e instanceof LitE) {
      return false;
    }
    if (e instanceof TickE t) {
      return mentionsKeyIn(t.body(), key, shadowed);
    }
    if (e instanceof App app) {
      if (shadowed) {
        return false;
      }
      return app.fun().key().equals(key) || mentionsArg(app.args(), key);
    }
    if (e instanceof ConE c) {
      return !shadowed && mentionsArg(c.args(), key);
    }
    if (e instanceof OpE op) {
      return !shadowed && mentionsArg(op.args(), key);
    }
    if (e instanceof LetE l) {
      boolean sh = shadowed;
      for (Bind b : l.binds()) {
        if (!sh && rhsMentions(b.rhs(), key, false)) {
          return true;
        }
        if (b.binder().id().key().equals(key)) {
          sh = true;
        }
      }
      return mentionsKeyIn(l.body(), key, sh);
    }
    if (e instanceof CaseE c) {
      if (mentionsKeyIn(c.scrut(), key, shadowed)) {
        return true;
      }
      boolean arm = shadowed;
      if (c.binder() != null && c.binder().id() != null
          && c.binder().id().key().equals(key)) {
        arm = true;
      }
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          boolean ash = arm;
          if (a.binders() != null) {
            for (Binder b : a.binders()) {
              if (b.id().key().equals(key)) {
                ash = true;
                break;
              }
            }
          }
          if (mentionsKeyIn(a.rhs(), key, ash)) {
            return true;
          }
        }
      }
      return false;
    }
    return true;
  }

  private static boolean rhsMentions(Rhs rhs, String key, boolean shadowed) {
    if (rhs instanceof ConRhs cr) {
      return !shadowed && mentionsArg(cr.args(), key);
    }
    if (rhs instanceof Closure cl) {
      if (!shadowed && cl.free() != null) {
        for (Ident v : cl.free()) {
          if (v.key().equals(key)) {
            return true;
          }
        }
      }
      boolean sh = shadowed;
      if (cl.args() != null) {
        for (Binder b : cl.args()) {
          if (b.id().key().equals(key)) {
            sh = true;
            break;
          }
        }
      }
      return mentionsKeyIn(cl.body(), key, sh);
    }
    return true;
  }

  /**
   * W34AE (slot3 slice C): true when {@code key} is used in {@code e} in any
   * position other than the directly-forwarded one (the single lifted actual
   * of a saturated word-bit call site, whose emitter loads the payload local
   * instead of the box). Shadowing binders hide outer mentions. Conservative
   * on unknown shapes (reports an escape): every caller treats a reported
   * escape as "materialize the box", which can only decline forwarding.
   */
  static boolean boxUseEscapes(Expr e, String key) {
    return boxUseEscapesIn(e, key, false);
  }

  static boolean boxUseEscapesIn(Expr e, String key, boolean shadowed) {
    if (e instanceof LitE) {
      return false;
    }
    if (e instanceof TickE t) {
      return boxUseEscapesIn(t.body(), key, shadowed);
    }
    if (e instanceof App app) {
      if (!shadowed && app.fun().key().equals(key)) {
        return true;
      }
      if (!shadowed && app.args() != null) {
        boolean site =
            WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args());
        for (int i = 0; i < app.args().size(); i++) {
          Arg a = app.args().get(i);
          if (a instanceof VarArg va && va.id().key().equals(key)) {
            // The single lifted actual of a saturated word-bit site is the
            // forwarded position (the emitter loads the payload local); any
            // other argument or function position escapes.
            if (site && i == 0) {
              continue;
            }
            return true;
          }
        }
      }
      return false;
    }
    if (e instanceof ConE c) {
      return !shadowed && mentionsArg(c.args(), key);
    }
    if (e instanceof OpE op) {
      return !shadowed && mentionsArg(op.args(), key);
    }
    if (e instanceof LetE l) {
      boolean sh = shadowed;
      for (Bind b : l.binds()) {
        if (!sh && rhsEscapes(b.rhs(), key)) {
          return true;
        }
        if (b.binder().id().key().equals(key)) {
          sh = true;
        }
      }
      return boxUseEscapesIn(l.body(), key, sh);
    }
    if (e instanceof CaseE c) {
      if (boxUseEscapesIn(c.scrut(), key, shadowed)) {
        return true;
      }
      boolean arm = shadowed;
      if (c.binder() != null && c.binder().id() != null
          && c.binder().id().key().equals(key)) {
        arm = true;
      }
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          boolean ash = arm;
          if (a.binders() != null) {
            for (Binder b : a.binders()) {
              if (b.id().key().equals(key)) {
                ash = true;
                break;
              }
            }
          }
          if (boxUseEscapesIn(a.rhs(), key, ash)) {
            return true;
          }
        }
      }
      return false;
    }
    return true;
  }

  private static boolean rhsEscapes(Rhs rhs, String key) {
    if (rhs instanceof ConRhs cr) {
      // Constructor fields are never forwarded positions: any mention here
      // needs the heap box.
      return mentionsArg(cr.args(), key);
    }
    // A closure right-hand side captures its whole environment through the
    // same paths the emitter cannot forward (or refuses, for recursion), so
    // any mention escapes. Unreachable in admitted $pure bodies (the Scan
    // and the emitter both demand ConRhs), but fail-closed regardless.
    return rhsMentions(rhs, key, false);
  }

  /** Value evaluator: leaves exactly one word/ref value on the stack. */
  private static final class Emitter {
    final Codegen.Method m;
    final Ctx ctx;
    final Map<String, Codegen.Local> env;
    /**
     * W19-1: native lane per allocated local. Only FP lanes change code
     * generation ({@code dload}/{@code fload}); absent entries keep the
     * legacy ref/word behavior, so unconverted call sites stay correct.
     */
    final Map<Codegen.Local, Rep> lanes = new java.util.IdentityHashMap<>();
    /**
     * W34AE (slot3 slice C): payload locals for let-bound single-field
     * boxes that never escape (see {@link #let}). A present entry means the
     * box was never materialized; consumers in forwarded positions (word-bit
     * site actuals) load {@link FwdBox#payload} instead of a heap box. An
     * inner scope that rebinds the same key shadows the entry (detected by
     * environment identity in {@link #fwdPayload}), and {@link #let}
     * restores the previous entry on scope exit exactly like {@link #env}.
     */
    final Map<String, FwdBox> fwdBoxes = new HashMap<>();
    /**
     * w289-e01: self-tail staging temporaries pooled by formal index.
     * Within one backedge every index needs a distinct slot (parallel
     * copy), but distinct backedge sites are mutually exclusive paths,
     * so site N reuses the slots site 1 allocated instead of extending
     * {@code maxLocals} by the SUM over sites. Pure workers never rewind
     * slots, so a pooled slot stays reserved for the whole method.
     */
    final Map<Integer, Codegen.Local> stagingPool = new HashMap<>();
    /** W16-5a: non-null while emitting a {@code $pureRec} worker body. */
    RecInfo rec;
    /** W16-5a: loop header for self-tail backedges. */
    Label loopHead;
    /** W16-5a: shared abort block (sets the flag, returns a dummy value). */
    Label abortLab;
    /**
     * W20-4: guard channel for abort-capable primops (guarded division).
     * Points at the worker's own abort cell/block: the {@code $pureRec}
     * cell for recursive workers, a trailing {@code int[1]} formal for
     * guarded {@code $pure} leaves, null for total leaves (any guarded
     * primop there fails loudly instead of emitting an unguarded divide).
     */
    Codegen.Local guardFlag;
    /** W20-4: shared abort block for the guard channel (null when unguarded). */
    Label guardAbort;
    /** W20-4: whether the guard abort dummy is a word ({@code long}). */
    boolean guardWordResult;
    /**
     * W21-5: whether {@code depth > 0} is proven on the current straight-line
     * spine. The depth local is never written after method entry (recursive
     * invokes pass {@code depth - 1} by value; the self-tail loop-back
     * rebinds only the worker formals), and every abort path leaves the
     * spine at once (the flag check after a call returns a dummy value), so
     * a check that dominates the current point makes every later check on
     * the same spine redundant. Forks ({@code kase} alternatives) save and
     * restore this bit so a check inside one arm never satisfies another.
     */
    boolean depthProven;
    /**
     * W34E: remaining covered sibling calls on the current straight-line
     * spine. The head case handler charges {@code fuelQuantum(k)} once and
     * sets this to {@code k}; each of the {@code k} dominated sibling sites
     * below (head included) consumes one unit and skips its own quantum.
     * Scoped exactly like {@link
     * #depthProven}: multi-arm forks reset it to zero in every arm and at the
     * join, and self-tail loop-backs reset it (every iteration pays its own
     * tick). Only set for non-{@link #useLocalFuel} workers (amortization is
     * committed on); multi-result workers never set it (their
     * recursive sites always charge singly and clear it).
     */
    int fuelDebt;
    /**
     * W23: declared multi lanes when emitting a carrier-returning worker
     * ({@code $unboxed} or carrier {@code $pureRec}); null for single-lane
     * workers. Switches the abort dummies to null (the bounce) and selects
     * the multi-tail lowering.
     */
    List<Rep> multiOut;
    /**
     * W23: bounce target for null-bounce returns: the guard epilogue for
     * guarded leaves, the shared abort block for recursive workers (always
     * identical to {@code abortLab} there). Every nested null bounce
     * unwinds here at once, so no flag check is needed on the way out.
     */
    Label bounceLab;
    /**
     * W23: whether any jump to {@code bounceLab} was emitted. An
     * unguarded leaf with no nested calls emits none, and binding the
     * label with its epilogue after the body's final return would leave
     * unreachable code that the class builder rewrites (athrow plus a
     * {@code Throwable} handler the loader refuses). The epilogue is
     * therefore emitted only when used.
     */
    boolean bounceUsed;
    /**
     * W23: keys of the enclosing worker's zero-width formals. Call actuals
     * naming these (plus void rubbish literals) carry no JVM lane and are
     * elided from worker invokes while the descriptor stays payload-only.
     */
    final Set<String> voidKeys = new HashSet<>();

    /**
     * W31: activation-local fuel countdown (an {@code int} JVM local,
     * non-null only when {@link #useLocalFuel}). Initialized from {@code
     * min(max(f.fuel, 1), PURE_QUANTUM)} with the take deducted up-front
     * from {@code f.fuel}; every exit ({@link #returnResult}, {@link
     * #returnDummy}, hence the shared abort block) adds the remainder back,
     * so {@code f.fuel} is conserved to the exact tick while the hot
     * backedge pays zero heap traffic.
     */
    Codegen.Local localFuel;
    /** W31: whether this worker runs on {@link #localFuel}. */
    boolean useLocalFuel;
    /** W31: strip-mine plan for the canonical counted loop (null if none). */
    TilePlan tilePlan;
    /** W31: whether the tile copy (rather than the scalar body) is emitting. */
    boolean inTile;
    /**
     * W31: inner-tile remaining-iteration countdown ({@code int} local).
     * w280: counts down from {@link #SIMD_TILE} (was: counts up and reloads
     * the bound on every backedge/refund).
     */
    Codegen.Local tileRemain;
    /** W31: inner-tile loop header. */
    Label tileHead;
    /** W31: inner-tile backedge join (decrements the countdown). */
    Label tileCont;
    /** W31: scalar body head (tile precheck failures and exits land here). */
    Label scalarHead;
    /**
     * W31: tile-local abort trampoline (bound only when {@link #tilePlan}
     * is non-null). Every abort edge emitted inside the tile copy ({@code
     * abortLab}/{@code guardAbort} are retargeted here while {@link
     * #inTile} is set) refunds the unspent tile charge and jumps to the
     * shared abort block, so a mid-tile abort never loses the {@code
     * tileRemain} pre-charged ticks.
     */
    Label tileAbort;
    /**
     * W31: whether any jump to {@link #tileAbort} was emitted. A canonical
     * counted tile copy holds no abort edges (self backedges skip the
     * quantum, the tile top case only exits or loops), so binding the
     * trampoline unconditionally would leave unreachable code that the
     * class builder rewrites (nop/athrow plus a {@code Throwable}
     * StackMapTable frame the loader refuses). The trampoline is therefore
     * emitted only when taken (same discipline as {@link #bounceUsed}).
     */
    boolean tileAbortTaken;

    Emitter(Codegen.Method m, Ctx ctx, Map<String, Codegen.Local> env) {
      this.m = m;
      this.ctx = ctx;
      this.env = env;
    }

    /** Allocate a temp of an explicit lane and record it for lane-aware access. */
    Codegen.Local tmp(Rep rep) {
      Codegen.Local t = m.allocLane(rep);
      lanes.put(t, rep);
      return t;
    }

    /** w289-e01: pooled staging temp for formal {@code idx} (see {@link #stagingPool}). */
    Codegen.Local stagingTmp(int idx, Rep rep) {
      Codegen.Local t = stagingPool.get(idx);
      if (t == null) {
        t = tmp(rep);
        stagingPool.put(idx, t);
      }
      return t;
    }

    void loadLocal(Codegen.Local l) {
      Rep r = lanes.get(l);
      if (r != null && r.kind() == Rep.Kind.DOUBLE) {
        m.cb.dload(l.slot());
      } else if (r != null && r.kind() == Rep.Kind.FLOAT) {
        m.cb.fload(l.slot());
      } else if (l.ref()) {
        m.cb.aload(l.slot());
      } else {
        m.cb.lload(l.slot());
      }
    }

    void storeLocal(Codegen.Local l) {
      Rep r = lanes.get(l);
      if (r != null && r.kind() == Rep.Kind.DOUBLE) {
        m.cb.dstore(l.slot());
      } else if (r != null && r.kind() == Rep.Kind.FLOAT) {
        m.cb.fstore(l.slot());
      } else if (l.ref()) {
        m.cb.astore(l.slot());
      } else {
        m.cb.lstore(l.slot());
      }
    }

    /**
     * W23: true when a call actual carries no JVM lane (a {@code State#}
     * token after unarisation): a variable naming one of the enclosing
     * worker's zero-width formals, the wired global void token, or a void
     * rubbish literal. GHC's STG unariser passes {@code
     * GHC.Internal.Prim.void#} rather than the closure's local void formal
     * (same rule as {@code JvmDirectWorkerLowering.isStateToken} and the
     * {@code Codegen} void-formal gate), so the token names no enclosing
     * formal yet carries no lane either. Admission skips exactly the
     * callee's void formal positions, so eliding these here keeps admission
     * and emission in lockstep.
     */
    boolean isVoidActual(Arg a) {
      if (a instanceof VarArg va) {
        if (va.id() != null) {
          if (voidKeys.contains(va.id().key())) {
            return true;
          }
          if ("void#".equals(va.id().name())
              && ("GHC.Internal.Prim".equals(va.id().module())
                  || "GHC.Prim".equals(va.id().module()))) {
            return true;
          }
        }
        return false;
      }
      if (a instanceof LitArg la && la.lit() != null && "rubbish".equals(la.lit().kind())) {
        List<Rep> rs = la.lit().rubbishReps();
        if (rs == null || rs.isEmpty()) {
          return true;
        }
        for (Rep r : rs) {
          if (r != null && !r.isVoid()) {
            return false;
          }
        }
        return true;
      }
      return false;
    }

    /** W23: call actuals with zero-width positions elided (see {@link #isVoidActual}). */
    List<Arg> payloadArgs(App app) {
      if (app.args() == null) {
        return new ArrayList<>();
      }
      // B3: size for the common no-void case; elision only shrinks.
      List<Arg> out = new ArrayList<>(app.args().size());
      for (Arg a : app.args()) {
        if (isVoidActual(a)) {
          continue;
        }
        out.add(a);
      }
      return out;
    }

    void loadArg(Arg a) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        Codegen.Local l = env.get(va.id().key());
        if (l == null) {
          throw refuseNotInScope("local", va.id());
        }
        loadLocal(l);
      } else if (a instanceof LitArg la) {
        Lit lit = la.lit();
        // W259-02: the admitted &free function label loads the pinned
        // finalizer address (every other label still refuses below).
        if (isFinalizerFreeLabel(lit)) {
          emitFinalizerFree();
        } else if ("double".equals(lit.kind())) {
          EmitterSupport.pushDoubleBits(m.cb, litWord(lit));
        } else if ("float".equals(lit.kind())) {
          EmitterSupport.pushFloatBits(m.cb, (int) litWord(lit));
        } else {
          EmitterSupport.pushLong(m.cb, litWord(lit));
        }
      } else {
        throw new Codegen.Failure("pure worker: bad argument");
      }
    }

    /**
     * W259-02: load the pinned {@code finalizerFreeAddress} (the libc
     * {@code free} address for the {@code &free} literal). The existing
     * C-finalizer leg routes it to {@code ghcjvm.rts.MallocOps#free},
     * so {@code mallocForeignPtr} finalization frees host and libc
     * owners alike.
     */
    void emitFinalizerFree() {
      m.cb.invokestatic(CD_PURE_MALLOC, "finalizerFreeAddress", MT_PURE_FINALIZER_FREE);
    }

    static long litWord(Lit l) throws Codegen.Failure {
      if ("double".equals(l.kind())) {
        if (l.bits() == null) {
          throw new Codegen.Failure("pure worker: double literal without bits");
        }
        try {
          return Long.parseUnsignedLong(l.bits(), 16);
        } catch (NumberFormatException e) {
          throw refuseLit("bad double literal", l.bits());
        }
      }
      if ("float".equals(l.kind())) {
        if (l.bits() == null) {
          throw new Codegen.Failure("pure worker: float literal without bits");
        }
        try {
          return Long.parseLong(l.bits(), 16);
        } catch (NumberFormatException e) {
          throw refuseLit("bad float literal", l.bits());
        }
      }
      if ("char".equals(l.kind())) {
        try {
          return Long.parseLong(l.value());
        } catch (NumberFormatException e) {
          throw refuseLit("bad char literal", l.value());
        }
      }
      if (!"number".equals(l.kind())) {
        throw refuseLit("literal kind", l.kind());
      }
      try {
        if ("int".equals(l.type()) || "int64".equals(l.type())) {
          return Long.parseLong(l.value());
        }
        if ("word".equals(l.type()) || "word64".equals(l.type())) {
          return Long.parseUnsignedLong(l.value());
        }
        // w278: narrow literals canonicalize in their own lane.
        if ("int8".equals(l.type()) || "int16".equals(l.type()) || "int32".equals(l.type())) {
          long v = Long.parseLong(l.value());
          int bits = "int8".equals(l.type()) ? 8 : "int16".equals(l.type()) ? 16 : 32;
          int shift = 64 - bits;
          return (v << shift) >> shift;
        }
        if ("word8".equals(l.type()) || "word16".equals(l.type()) || "word32".equals(l.type())) {
          long v = Long.parseUnsignedLong(l.value());
          int bits = "word8".equals(l.type()) ? 8 : "word16".equals(l.type()) ? 16 : 32;
          return v & ((1L << bits) - 1);
        }
      } catch (NumberFormatException e) {
        throw refuseLit("bad literal", l.value());
      }
      throw refuseLit("literal type", l.type());
    }

    /** Evaluate {@code e} to one stack value of the lane the gate proved. */
    void value(Expr e) throws Codegen.Failure {
      if (e instanceof LitE l) {
        Lit lit = l.lit();
        // W259-02: the admitted &free function label evaluates to the
        // pinned finalizer address (Scan proved the ADDR lane).
        if (isFinalizerFreeLabel(lit)) {
          emitFinalizerFree();
          return;
        }
        if ("double".equals(lit.kind())) {
          EmitterSupport.pushDoubleBits(m.cb, litWord(lit));
          return;
        }
        if ("float".equals(lit.kind())) {
          EmitterSupport.pushFloatBits(m.cb, (int) litWord(lit));
          return;
        }
        EmitterSupport.pushLong(m.cb, litWord(lit));
        return;
      }
      if (e instanceof TickE t) {
        value(t.body());
        return;
      }
      if (e instanceof App app && app.args().isEmpty()) {
        Codegen.Local l = env.get(app.fun().key());
        if (l != null) {
          loadLocal(l);
          return;
        }
        if (rec == null) {
          throw refuseNotInScope("local", app.fun());
        }
        callValue(app);
        return;
      }
      if (e instanceof ConE c) {
        con(c.con().key(), c.args());
        return;
      }
      if (e instanceof OpE op) {
        primOp(op);
        return;
      }
      if (e instanceof App app) {
        // W34AE: a saturated word-bit call site inlines fully (no call, no
        // frame, no fuel charge); admission proves the shape, and the
        // emitter re-validates it fail-closed below.
        if (WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args())) {
          wordBitValue(app);
          return;
        }
        if (rec == null) {
          // W23: a bare single-lane call inside a multi-result leaf (a
          // scrutinee helper): the admission gate (nestedSingleOk) allows
          // exactly the $pure leaves the Codegen linkage can resolve, so
          // anything else fails loudly here instead of miscompiling.
          callLeafValue(app);
          return;
        }
        callValue(app);
        return;
      }
      if (e instanceof LetE l) {
        let(l, false);
        return;
      }
      if (e instanceof CaseE c) {
        kase(c, false);
        return;
      }
      throw new Codegen.Failure("pure worker: unsupported expression");
    }

    /**
     * W16-5a: evaluate {@code e} in tail position of a {@code $pureRec}
     * worker: the value produced becomes the method result. Tail calls to
     * the worker itself loop back to the method header in constant Java
     * stack; every other shape evaluates and returns.
     */
    void tail(Expr e) throws Codegen.Failure {
      if (rec == null) {
        throw new Codegen.Failure("pure worker: tail needs $pureRec linkage");
      }
      if (e instanceof App app && app.args().isEmpty()) {
        Codegen.Local l = env.get(app.fun().key());
        if (l != null) {
          loadLocal(l);
          returnResult();
          return;
        }
        callTail(app);
        return;
      }
      if (e instanceof App app) {
        callTail(app);
        return;
      }
      if (e instanceof TickE t) {
        tail(t.body());
        return;
      }
      if (e instanceof LetE l) {
        let(l, true);
        return;
      }
      if (e instanceof CaseE c) {
        kase(c, true);
        return;
      }
      value(e);
      returnResult();
    }

    /**
     * Note [Stack-neutral fuel restore] (w290-e01): {@link #emitFuelRestore}
     * consumes exactly the {@code Fiber} reference it loads and leaves the
     * operand stack height unchanged, so the live result riding below it
     * needs no spill: the restore runs directly under the result and the
     * return consumes it in place. W31 spilled the result to a fresh temp
     * (one local slot plus a store/load pair on every exit); eliminating
     * that spill changes no fuel accounting (remainder still restored
     * exactly once per exit) and shrinks {@code maxLocals} of every
     * local-fuel worker. W16-5a: return the stack top as the result.
     */
    void returnResult() {
      // W31 (w290-e01): charge the local-fuel remainder back to f.fuel
      // under the live result (see Note [Stack-neutral fuel restore]):
      // consumed fuel stays visible exactly once on every exit path.
      if (useLocalFuel) {
        emitFuelRestore();
      }
      // W19-1: FP results return native; wordResult stays long, refs Object.
      if (rec.resultRep() != null && rec.resultRep().kind() == Rep.Kind.DOUBLE) {
        m.cb.dreturn();
      } else if (rec.resultRep() != null && rec.resultRep().kind() == Rep.Kind.FLOAT) {
        m.cb.freturn();
      } else if (rec.wordResult()) {
        m.cb.lreturn();
      } else {
        m.cb.areturn();
      }
    }

    /**
     * W21-5: true when the actual already names the formal's own JVM local
     * (same slot and lane), so the self-tail write-back is redundant.
     * Shadowing is safe by construction: the environment lookup resolves
     * the in-scope binding, which differs from the formal slot exactly when
     * a case binder shadows the formal name.
     */
    boolean isSelfLocal(Arg a, Codegen.Local formal) {
      if (!(a instanceof VarArg va)) {
        return false;
      }
      Codegen.Local bound = env.get(va.id().key());
      return bound != null && bound.slot() == formal.slot() && bound.ref() == formal.ref();
    }

    /**
     * Note [Prefix-ordered parallel copy] (w290-e01, refining P0 B3 See
     * Note [Tight scalar worker materialization]): write-backs emit in
     * index order, so a direct source is dead only once an EARLIER
     * write-back has stored over its slot. Staging is therefore needed
     * exactly for sources whose slot lies in {@code storedEarlierSlots}
     * (targets of earlier non-invariant moves), a strict subset of the
     * old full-target-set rule: a swap suffix stages one temp instead of
     * two, a chain through a binder stages none, and a 3-cycle stages
     * two instead of three. Staged sources are snapshotted before any
     * store and direct sources are read before their slot is stored, so
     * parallel-copy semantics are unchanged. Literals and env-misses
     * never stage (an env-miss still throws at the direct
     * {@link #loadArg}, aborting the compile with no class emitted).
     */
    boolean needsStagingTmp(Arg a, java.util.Set<Integer> storedEarlierSlots) {
      if (!(a instanceof VarArg va)) {
        return false;
      }
      Codegen.Local src = env.get(va.id().key());
      return src != null && storedEarlierSlots.contains(src.slot());
    }


    /**
     * W31: charge the local-fuel remainder back to the fiber. The abort
     * block and every mid-body unwind funnel through {@link #returnDummy},
     * so restoring here covers all non-value exits exactly once (the value
     * path restores in {@link #returnResult} instead).
     */
    void emitFuelRestore() {
      m.cb.aload(1);
      m.cb.dup();
      m.cb.getfield(CD_FIBER, "fuel", CD_long);
      m.cb.iload(localFuel.slot());
      m.cb.i2l();
      m.cb.ladd();
      m.cb.putfield(CD_FIBER, "fuel", CD_long);
    }

    /** W16-5a: return a dummy value on an abort unwind (flag already set). */
    void returnDummy() {
      // W31: local-fuel remainder is still owed on unwinds (mid-iteration
      // aborts never consumed the current tick; quantum-exhaustion polls
      // arrive with a zero remainder, restoring nothing).
      if (useLocalFuel) {
        // P1-3: an inline unwind inside the tile copy (nested-call flag
        // propagation) must also refund the unspent tile charge. Jump
        // edges are covered by the tileAbort trampoline instead; the
        // shared abort block emits with inTile cleared, so exactly one
        // refund runs on every path.
        if (inTile) {
          emitTileRefund();
        }
        emitFuelRestore();
      }
      if (multiOut != null) {
        // W23: a carrier worker's dummy is null (the root callsite runs
        // the eager path on reference equality with the sentinel).
        m.cb.aconst_null();
        m.cb.areturn();
        return;
      }
      if (rec.resultRep() != null && rec.resultRep().kind() == Rep.Kind.DOUBLE) {
        EmitterSupport.pushDouble(m.cb, 0.0);
        m.cb.dreturn();
      } else if (rec.resultRep() != null && rec.resultRep().kind() == Rep.Kind.FLOAT) {
        EmitterSupport.pushFloat(m.cb, 0.0f);
        m.cb.freturn();
      } else if (rec.wordResult()) {
        m.cb.lconst_0();
        m.cb.lreturn();
      } else {
        m.cb.aconst_null();
        m.cb.areturn();
      }
    }

    /** W16-5a: shared abort block: set the flag, return a dummy value. */
    void emitAbort() {
      loadLocal(rec.flag());
      m.cb.iconst_0();
      m.cb.iconst_1();
      m.cb.iastore();
      returnDummy();
    }

    /**
     * W16-5a: non-tail call to a same-module raw worker. Fellow SCC members
     * run as {@code $pureRec} with {@code depth - 1} and the shared abort
     * cell (Java nesting stays bounded); pure leaves run as plain {@code
     * $pure}. On return the abort flag decides: set means a nested call
     * bailed out, so unwind with a dummy value at once instead of
     * re-executing exponentially on the way out.
     */
    void callValue(App app) throws Codegen.Failure {
      // W34AE: an inline word-bit site needs no fuel charge (bounded
      // straight-line, like a primop) and no flag propagation (a guarded
      // site jumps to the shared abort block directly, like divOp).
      if (WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args())) {
        wordBitValue(app);
        return;
      }
      RecTarget t = ctx.recTarget(app.fun().key());
      if (t == null) {
        throw refuseDetail("callee has no $pure worker:", app.fun());
      }
      List<Arg> payload = payloadArgs(app);
      if (payload.size() != t.params().size()) {
        throw new Codegen.Failure("pure worker: call arity mismatch");
      }
      if (t.recursive()) {
        // W34E: straight-line sibling amortization: a covered call consumes
        // one prepaid tick instead of emitting its own quantum (the depth
        // guard below is untouched).
        fuelSpineSite();
        depthCheck();
        m.cb.aload(0);
        m.cb.aload(1);
        for (Arg a : payload) {
          loadArg(a);
        }
        m.cb.iload(rec.depth().slot());
        m.cb.iconst_1();
        m.cb.isub();
        loadLocal(rec.flag());
        m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pureRec",
            Codegen.pureRecMt(t.params(), t.resultRep()));
        flagPropagate(t.resultRep());
        return;
      }
      fuelQuantum();
      m.cb.aload(0);
      m.cb.aload(1);
      for (Arg a : payload) {
        loadArg(a);
      }
      if (t.needsAbort()) {
        // W20-4: thread the worker's own abort cell through the guarded
        // leaf; a zero-divisor bail inside unwinds via the shared flag
        // exactly like a nested $pureRec bailout.
        loadLocal(rec.flag());
        m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pure",
            Codegen.pureMt(t.params(), t.resultRep(), true));
        flagPropagate(t.resultRep());
        return;
      }
      m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pure",
          Codegen.pureMt(t.params(), t.resultRep(), false));
    }

    /**
     * w289-e01: second phase of the self-tail parallel copy, shared by
     * the tile and scalar backedges (identical emission; only the jump
     * target and the preceding fuel charge differ).
     */
    private void emitTailWriteback(
        List<Arg> payload, List<Codegen.Local> tmps, List<Boolean> invariant)
        throws Codegen.Failure {
      for (int i = 0; i < tmps.size(); i++) {
        if (invariant.get(i)) {
          continue;
        }
        if (tmps.get(i) != null) {
          loadLocal(tmps.get(i));
        } else {
          // P0 B3: disjoint source (see the staged-copy note in callTail).
          loadArg(payload.get(i));
        }
        storeLocal(rec.formals().get(i));
      }
    }

    /**
     * W16-5a: tail call to a same-module raw worker. A self-tail call copies
     * the actuals into the formals in parallel and jumps back to the loop
     * header (constant Java stack); a mutual-tail call invokes the sibling
     * with {@code depth - 1} and returns its value; a leaf call evaluates
     * and returns. A sibling abort propagates through the already-set flag.
     *
     * <p>W21-5: loop-invariant actuals (the actual already names the
     * formal's own JVM local, e.g. a dictionary/function reference threaded
     * unchanged) skip the temporary copy and the write-back entirely. The
     * elision is parallel-assignment-safe: every non-invariant source is
     * still snapshotted before any write, and an invariant slot is never
     * written, so no later source can observe a clobbered value.
     * INV-STACK-003 holds: the invariant reference already lives
     * in the caller's JVM frame, so skipping its shuffle changes no live
     * state on any path, including the slow-path bounce. Elision is
     * committed on (W21-5 graduate; no kill switch).
     */
    void callTail(App app) throws Codegen.Failure {
      // W34AE: a word-bit site in tail position evaluates inline and
      // returns (a guarded failure unwinds through the shared abort
      // block, which the root callsite reruns eagerly).
      if (WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args())) {
        wordBitValue(app);
        returnResult();
        return;
      }
      RecTarget t = ctx.recTarget(app.fun().key());
      if (t == null) {
        throw refuseDetail("callee has no $pure worker:", app.fun());
      }
      List<Arg> payload = payloadArgs(app);
      if (payload.size() != t.params().size()) {
        throw new Codegen.Failure("pure worker: tail call arity mismatch");
      }
      if (!t.recursive()) {
        m.cb.aload(0);
        m.cb.aload(1);
        for (Arg a : payload) {
          loadArg(a);
        }
        if (t.needsAbort()) {
          // W20-4: guarded leaf in tail position threads the worker's own
          // cell; the flag check below unwinds a bailout before returning.
          loadLocal(rec.flag());
          m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pure",
              Codegen.pureMt(t.params(), t.resultRep(), true));
          flagPropagate(t.resultRep());
          returnResult();
          return;
        }
        m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pure",
            Codegen.pureMt(t.params(), t.resultRep(), false));
        returnResult();
        return;
      }
      if (app.fun().key().equals(rec.selfKey())) {
        if (payload.size() != rec.formals().size()) {
          throw new Codegen.Failure("pure worker: self-tail arity mismatch");
        }
        // W21-5: snapshot non-invariant sources first (parallel-assignment
        // order), then write back. Invariant actuals need no temporary and
        // no write-back.
        // P0 B3 (See Note [Tight scalar worker materialization]):
        // w290-e01 prefix rule (See Note [Prefix-ordered parallel
        // copy]): only sources clobbered by an EARLIER write-back ride
        // staging temporaries; a source whose slot no earlier store
        // overwrites moves directly in the second phase (literals never
        // clobber, and not-yet-stored locals are still live when read).
        // Staged sources are immune (they ride temporaries) and direct
        // sources are read before their slot is stored, so the
        // parallel-copy semantics are unchanged while tight loops save
        // one local plus one load/store pair per prefix-safe actual.
        java.util.Set<Integer> storedEarlier = new java.util.HashSet<>();
        List<Codegen.Local> tmps = new ArrayList<>();
        List<Boolean> invariant = new ArrayList<>();
        for (int i = 0; i < payload.size(); i++) {
          if (isSelfLocal(payload.get(i), rec.formals().get(i))) {
            tmps.add(null);
            invariant.add(true);
            continue;
          }
          invariant.add(false);
          boolean staged = needsStagingTmp(payload.get(i), storedEarlier);
          storedEarlier.add(rec.formals().get(i).slot());
          if (!staged) {
            tmps.add(null);
            continue;
          }
          // Lane-aware temp (W19-1 FP lanes): a double/float loop-back
          // actual needs a 2-slot local plus a lanes entry so the
          // write-back below emits dstore/fstore, not a word store.
          // w289-e01: pooled per formal index (see stagingPool).
          Codegen.Local tmp = stagingTmp(i, rec.formalReps().get(i));
          loadArg(payload.get(i));
          storeLocal(tmp);
          tmps.add(tmp);
        }
        // W31: inside the strip-mined tile the 1024-iteration fuel charge
        // was taken once at tile entry, so the backedge skips the quantum
        // and joins the tile continuation (counter increment) instead of
        // the outer loop header.
        if (inTile) {
          emitTailWriteback(payload, tmps, invariant);
          m.cb.goto_(tileCont);
          return;
        }
        // W34E: the loop-back consumes one prepaid spine tick when covered
        // by the head quantum (the next iteration re-enters loopHead with
        // fuelDebt == 0 and re-emits the whole body); otherwise it charges
        // singly. Either way it ends any open spine.
        fuelSpineSite();
        fuelDebt = 0;
        emitTailWriteback(payload, tmps, invariant);
        m.cb.goto_(loopHead);
        return;
      }
      // W34E: mutual-tail end of a possible spine (never a loop-back).
      fuelSpineSite();
      depthCheck();
      m.cb.aload(0);
      m.cb.aload(1);
      for (Arg a : payload) {
        loadArg(a);
      }
      m.cb.iload(rec.depth().slot());
      m.cb.iconst_1();
      m.cb.isub();
      loadLocal(rec.flag());
      m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pureRec",
          Codegen.pureRecMt(t.params(), t.resultRep()));
      returnResult();
    }

    /**
     * W16-5a: consume one unit of fiber fuel for a recursive step and poll
     * the abort gates when the quantum runs out. The gates bail out to the
     * explicit-stack path on any condition that needs the RTS: checking
     * mode, committed async delivery, allocation limits, or a scheduler
     * yield request. Otherwise the fiber is replenished and the shared
     * total cap is charged; breaching it bails out too.
     *
     * <p>Only {@code Fiber} fields are polled here. The global {@code
     * RtsSwitchPoints} predicates ({@code isNoAsyncThrow}, {@code
     * isSingleCapability}) are deliberately NOT consulted: generated code
     * may not reference that class (the Loader allowlist rejects it, ADR
     * 0012 sandboxing), and the worker needs neither. It touches no
     * capability state (no banks, no scheduler, no allocation), so a
     * capability transition mid-flight cannot corrupt it; a cross-fiber
     * {@code throwTo} enqueued mid-flight is delivered at the next
     * Dispatcher safe point once speculation ends, exactly like the
     * existing bounded {@code $direct} accelerator (which likewise polls
     * only at entry). Entry still takes {@code tryEnterDirect} (inbox, fuel
     * and depth) plus the prompt era, and every quantum still polls the
     * per-fiber flags below.
     */
    void fuelQuantum() {
      fuelQuantum(1);
    }

    /**
     * W34E: heap-quantum charge of {@code ticks} fiber-fuel ticks with a
     * single-load fast path. The decrement keeps the loaded value on the
     * stack across the store ({@code dup2_x1}), so the quantum poll needs no
     * second {@code getfield f.fuel} reload; the cold refill adds (rather
     * than overwrites) a fresh quantum, which keeps multi-tick spine charges
     * exact to the single tick. The activation-local path is unchanged (it
     * always charges one backedge tick).
     */
    void fuelQuantum(int ticks) {
      // W31: activation-local countdown for leaf self-tail workers: two
      // local JVM instructions per backedge, zero heap traffic. P1-6: at
      // local exhaustion the worker first draws min(f.fuel, PURE_QUANTUM)
      // from the fiber (comparisons in long space, exact takes only) and
      // runs the gates plus the legacy refill only when the fiber counter
      // is drained (f.fuel <= 0), so an entry fuel above PURE_QUANTUM
      // drains from the scheduler exactly like the legacy heap quantum
      // instead of minting free ticks.
      if (useLocalFuel) {
        m.cb.iinc(localFuel.slot(), -1);
        m.cb.iload(localFuel.slot());
        Label cont = m.cb.newLabel();
        m.cb.ifgt(cont);
        // Local pool exhausted: refill path only when the fiber is drained.
        // w280: one heap load feeds both compares (dup2 keeps the fuel on
        // the stack: [f, fuel]); the refill edge drops it with pop2/pop.
        Label refill = m.cb.newLabel();
        m.cb.aload(1);
        m.cb.dup();
        m.cb.getfield(CD_FIBER, "fuel", CD_long);
        m.cb.dup2();
        m.cb.lconst_0();
        m.cb.lcmp();
        m.cb.ifle(refill);
        // f.fuel > 0: take = min(f.fuel, PURE_QUANTUM), exact. Stack: [f].
        Label takeRest = m.cb.newLabel();
        m.cb.ldc((long) PURE_QUANTUM);
        m.cb.lcmp();
        m.cb.ifle(takeRest);
        // f.fuel > PURE_QUANTUM: f on stack; f.fuel -= Q; localFuel = Q.
        m.cb.dup();
        m.cb.getfield(CD_FIBER, "fuel", CD_long);
        m.cb.ldc((long) PURE_QUANTUM);
        m.cb.lsub();
        m.cb.putfield(CD_FIBER, "fuel", CD_long);
        m.cb.ldc(PURE_QUANTUM);
        m.cb.istore(localFuel.slot());
        m.cb.goto_(cont);
        m.cb.labelBinding(takeRest);
        // 0 < f.fuel <= PURE_QUANTUM: f on stack; take = (int) f.fuel; f.fuel = 0.
        m.cb.dup();
        m.cb.getfield(CD_FIBER, "fuel", CD_long);
        m.cb.l2i();
        m.cb.istore(localFuel.slot());
        m.cb.lconst_0();
        m.cb.putfield(CD_FIBER, "fuel", CD_long);
        m.cb.goto_(cont);
        m.cb.labelBinding(refill);
        m.cb.pop2();
        m.cb.pop();
        abortIfAnySet("checking", "deliveringAsync", "allocLimitEnabled",
            "yieldToScheduler");
        // W34I: outlined step-budget refill. The four gate polls stay
        // inline (Wave 31 / Wave 34E pin them in the worker); the helper
        // accumulates flag[1] and enforces PURE_MAX_STEPS with identical
        // int arithmetic, returning true on exhaustion.
        m.cb.aload(1);
        loadLocal(rec.flag());
        m.cb.ldc(PURE_QUANTUM);
        m.cb.ldc(PURE_MAX_STEPS);
        m.cb.invokestatic(
            CD_JVM_DIRECT_SUPPORT, "refillPureRecFuel", MT_REFILL_PURE_REC_FUEL);
        m.cb.ifne(abortLab);
        if (inTile) {
          tileAbortTaken = true;
        }
        m.cb.aload(1);
        m.cb.ldc((long) PURE_QUANTUM);
        m.cb.putfield(CD_FIBER, "fuel", CD_long);
        m.cb.ldc(PURE_QUANTUM);
        m.cb.istore(localFuel.slot());
        m.cb.labelBinding(cont);
        return;
      }
      // W34E: single-load decrement: keep the new fuel value on the stack
      // across the store (dup2_x1), so the quantum poll below needs no
      // second getfield reload. Multi-tick spine heads pass ticks > 1.
      // W34I: scheduled single-fiber-unbounded runs skip the whole quantum
      // (zero f.fuel heap traffic, no abort on the permanent birth
      // yieldToScheduler flag); standalone and fallen-scheduler fibers fall
      // through to the bit-identical legacy quantum below.
      Label cont = m.cb.newLabel();
      m.cb.aload(1);
      m.cb.invokestatic(
          CD_JVM_DIRECT_SUPPORT, "skipPureRecFuel", MT_SKIP_PURE_REC_FUEL);
      m.cb.ifne(cont);
      m.cb.aload(1);
      m.cb.dup();
      m.cb.getfield(CD_FIBER, "fuel", CD_long);
      if (ticks == 1) {
        m.cb.lconst_1();
      } else {
        EmitterSupport.pushLong(m.cb, (long) ticks);
      }
      m.cb.lsub();
      m.cb.dup2_x1();
      m.cb.putfield(CD_FIBER, "fuel", CD_long);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.ifgt(cont);
      abortIfAnySet("checking", "deliveringAsync", "allocLimitEnabled",
          "yieldToScheduler");
      // W34E: additive refill: f.fuel += PURE_QUANTUM. A head charge that
      // crossed the boundary (f.fuel in (k - PURE_QUANTUM, 0] after a k-tick
      // charge) lands exactly where k single charges would, so amortized
      // spines keep fuel accounting exact to the single tick.
      m.cb.aload(1);
      m.cb.dup();
      m.cb.getfield(CD_FIBER, "fuel", CD_long);
      m.cb.ldc((long) PURE_QUANTUM);
      m.cb.ladd();
      m.cb.putfield(CD_FIBER, "fuel", CD_long);
      // W34I: outlined step-budget refill (same helper as the local-fuel
      // refill above; the additive f.fuel refill stays inline per Wave 34E).
      m.cb.aload(1);
      loadLocal(rec.flag());
      m.cb.ldc(PURE_QUANTUM);
      m.cb.ldc(PURE_MAX_STEPS);
      m.cb.invokestatic(
          CD_JVM_DIRECT_SUPPORT, "refillPureRecFuel", MT_REFILL_PURE_REC_FUEL);
      m.cb.ifne(abortLab);
      if (inTile) {
        tileAbortTaken = true;
      }
      m.cb.labelBinding(cont);
    }

    /** W16-5a: bail out to the shared abort block when a fiber flag is set. */
    void abortIfSet(String field) {
      abortIfAnySet(field);
    }

    /**
     * Note [Merged bailout poll] (w290-e01): the four quantum gate polls
     * are plain side-effect-free field reads with one identical target,
     * so OR-ing them into a single conditional branch preserves the
     * bailout condition exactly (bail iff any flag is set; the flags are
     * re-read per quantum, never cached) while emitting one branch edge
     * instead of four at each refill site. The tile trampoline still
     * takes every in-tile edge ({@code tileAbortTaken} set at emit time,
     * as before).
     */
    void abortIfAnySet(String... fields) {
      for (int i = 0; i < fields.length; i++) {
        m.cb.aload(1);
        m.cb.getfield(CD_FIBER, fields[i], CD_boolean);
        if (i > 0) {
          m.cb.ior();
        }
      }
      m.cb.ifne(abortLab);
      if (inTile) {
        tileAbortTaken = true;
      }
    }

    /**
     * W31: tile-entry precheck at the outer loop header. Enters the {@code
     * 1024}-iteration inner tile only when the local pool holds a full
     * tile ({@code ticks >= 1024}, otherwise the scalar body runs one
     * iteration and its backedge refills) and the overflow guard proves the
     * next {@code 1024 * stepMag} advances cannot wrap and must all take
     * the loop arm. Charges the tile up-front ({@code ticks -= 1024}) and
     * arms the remaining-iteration countdown at 1024 (w280: countdown, so
     * the backedge and refund need no bound reload).
     */
    void emitTilePrecheck() {
      TilePlan plan = tilePlan;
      Label fuelBail = m.cb.newLabel();
      Label fuelDone = m.cb.newLabel();
      // w281: the local fuel rides the operand stack (dup) across the
      // compare and the guard, so the tile charge needs no second load.
      // The bail edge pops it before joining the scalar head, keeping
      // every scalar-head arrival at an empty stack (the fuelQuantum
      // refill-edge discipline).
      m.cb.iload(localFuel.slot());
      m.cb.dup();
      m.cb.ldc(SIMD_TILE);
      m.cb.if_icmplt(fuelBail);
      emitTileGuard(plan);
      m.cb.ldc(SIMD_TILE);
      m.cb.isub();
      m.cb.istore(localFuel.slot());
      EmitterSupport.pushInt(m.cb, SIMD_TILE);
      m.cb.istore(tileRemain.slot());
      m.cb.goto_(fuelDone);
      m.cb.labelBinding(fuelBail);
      m.cb.pop();
      m.cb.goto_(scalarHead);
      m.cb.labelBinding(fuelDone);
    }

    /**
     * W31: overflow guard for one tile entry. All comparisons are signed
     * {@code long} ({@code lcmp}); every subtraction/addition in the guard itself
     * is proven overflow-free by program order (the range bound is checked
     * before it is adjusted). Falls through on success (the precheck fuel
     * value still rides the stack below the guard temporaries), otherwise the
     * matching bail trampoline pops any remaining bound word ({@code pop2})
     * and the precheck fuel ({@code pop}) before joining {@link #scalarHead}.
     *
     * <p>w287: duplicate the category-2 {@code long} bound with {@code dup2()}
     * and split the first-check bail ({@code [fuel, long]}) from the
     * second-check bail ({@code [fuel]}) so JVM stack frames match at every
     * verifier merge point.
     */
    void emitTileGuard(TilePlan plan) {
      long steps = (long) SIMD_TILE * plan.stepMag();
      Codegen.Local idxLocal = rec.formals().get(plan.idxPay());
      Label guardBail = m.cb.newLabel();
      Label guardPopBoundBail = m.cb.newLabel();
      Label guardDone = m.cb.newLabel();
      final boolean upward;
      final long adjust;
      final long rangeLimit;
      switch (plan.cond()) {
        case LT -> {
          upward = true;
          adjust = steps;
          rangeLimit = Long.MIN_VALUE + steps;
        }
        case LE -> {
          upward = true;
          adjust = steps - 1L;
          rangeLimit = Long.MIN_VALUE + steps - 1L;
        }
        case GT -> {
          upward = false;
          adjust = steps;
          rangeLimit = Long.MAX_VALUE - steps;
        }
        case GE -> {
          upward = false;
          adjust = steps - 1L;
          rangeLimit = Long.MAX_VALUE - steps + 1L;
        }
        case NE -> {
          upward = plan.stepSign() > 0;
          adjust = steps;
          rangeLimit = upward ? Long.MIN_VALUE + steps : Long.MAX_VALUE - steps;
        }
        default -> throw new IllegalStateException("unexpected tile cond: " + plan.cond());
      }
      loadTileBound(plan);
      m.cb.dup2();
      EmitterSupport.pushLong(m.cb, rangeLimit);
      m.cb.lcmp();
      if (upward) {
        m.cb.iflt(guardPopBoundBail);
      } else {
        m.cb.ifgt(guardPopBoundBail);
      }
      EmitterSupport.pushLong(m.cb, adjust);
      if (upward) {
        m.cb.lsub();
      } else {
        m.cb.ladd();
      }
      loadLocal(idxLocal);
      m.cb.lcmp();
      if (upward) {
        m.cb.iflt(guardBail);
      } else {
        m.cb.ifgt(guardBail);
      }
      m.cb.goto_(guardDone);
      m.cb.labelBinding(guardPopBoundBail);
      m.cb.pop2();
      m.cb.labelBinding(guardBail);
      m.cb.pop();
      m.cb.goto_(scalarHead);
      m.cb.labelBinding(guardDone);
    }

    /** W31: push the tile bound (invariant formal or literal) as a long. */
    void loadTileBound(TilePlan plan) {
      if (plan.limitIsLit()) {
        EmitterSupport.pushLong(m.cb, plan.limitLit());
        return;
      }
      loadLocal(rec.formals().get(plan.limitPay()));
    }

    /**
     * W31: tile-continuation join. w280: decrements the remaining-
     * iteration countdown ({@code iinc -1}: the textbook C2 counted-loop
     * IV) and loops to {@link #tileHead} while any remain, then falls
     * through to the scalar head for the outer re-check. No bound reload.
     */
    void emitTileContinue() {
      m.cb.iinc(tileRemain.slot(), -1);
      m.cb.iload(tileRemain.slot());
      m.cb.ifgt(tileHead);
    }

    /**
     * W31: tile copy of the recognized counted loop. The scrutinee is the
     * same pure relational primop; the arm holding the self-tail call
     * lowers in tail position with backedges joining {@link #tileCont},
     * while the exit arm refunds the unused tile charge ({@code ticks +=
     * tileRemain}) and transfers to {@link #scalarHead}, which re-evaluates
     * the (pure) condition and runs the exit exactly.
     */
    void emitTileTopCase(CaseE c, TilePlan plan) throws Codegen.Failure {
      value(c.scrut());
      Codegen.Local t = tmp(Rep.INT);
      storeLocal(t);
      Label isZero = m.cb.newLabel();
      loadLocal(t);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.ifeq(isZero);
      // Condition true (1#). The loop arm always transfers (the tile plan
      // proves every tail path reaches the self-tail backedge to tileCont),
      // and the exit arm always transfers (emitTileExit jumps to scalarHead),
      // so no join label exists here: binding one would be dead, and the
      // class builder rewrites dead bound labels with athrow plus Throwable
      // StackMapTable frames, which the Loader allowlist refuses.
      if (plan.loopOnNonzero()) {
        altBody(c, plan.loopAlt(), t, true);
      } else {
        emitTileExit();
      }
      m.cb.labelBinding(isZero);
      // Condition false (default).
      if (plan.loopOnNonzero()) {
        emitTileExit();
      } else {
        altBody(c, plan.loopAlt(), t, true);
      }
    }

    /**
     * W31: refund unused tile iterations and transfer to the scalar head.
     * w280: the countdown itself is the refund (no bound reload/subtract).
     */
    void emitTileExit() {
      emitTileRefund();
      m.cb.goto_(scalarHead);
    }

    /**
     * W31: refund the unspent part of the tile charge ({@code tileRemain})
     * into the local pool. Used by the tile exit and by the tile-local
     * abort path (every in-tile abort funnels through {@link #tileAbort},
     * which refunds before jumping to the shared abort block).
     */
    void emitTileRefund() {
      m.cb.iload(localFuel.slot());
      m.cb.iload(tileRemain.slot());
      m.cb.iadd();
      m.cb.istore(localFuel.slot());
    }

    /**
     * W16-5a: bail out when the depth countdown is exhausted.
     *
     * <p>W21-5: on a straight-line spine the first check proves {@code
     * depth > 0} for every dominated later call (the depth local is
     * loop-invariant within one worker activation and every abort unwinds
     * at once), so later checks are elided: one {@code depth >= 1} guard
     * covers binary siblings such as {@code fib(n-1)} and {@code fib(n-2)}
     * with the mandatory per-call abort-flag propagation ({@code
     * flagPropagate}) kept exactly. The per-call fuel quantum is untouched:
     * fiber fuel is mutated by nested calls, so only the activation-local
     * depth guard amortizes (committed on: W21-5 graduate, no kill switch).
     */
    void depthCheck() {
      if (depthProven) {
        return;
      }
      m.cb.iload(rec.depth().slot());
      m.cb.ifle(abortLab);
      if (inTile) {
        tileAbortTaken = true;
      }
      depthProven = true;
    }

    /**
     * W16-5a: after a non-tail recursive call, unwind at once if it bailed out.
     *
     * <p>w289-e01: propagate a nested bailout through the shared abort
     * block instead of inlining {@link #returnDummy} at every non-tail
     * site. The pending result (width from {@code resultRep}: ref/float
     * one slot, word/double two) is popped so the jump reaches {@code
     * abortLab} on an empty stack, exactly like every other abort edge;
     * inside the tile copy {@code abortLab} is the tile trampoline, so
     * the refund still runs exactly once. The flag is already set at
     * every caller, so re-setting it in {@code emitAbort} is idempotent.
     * A trivial dummy (single-lane word/ref result, no local-fuel
     * restore, outside the tile copy) is only {@code <const>; <x>return},
     * smaller than pop+goto, so it stays inline exactly as before.
     */
    void flagPropagate(Rep resultRep) {
      Label ok = m.cb.newLabel();
      loadLocal(rec.flag());
      m.cb.iconst_0();
      m.cb.iaload();
      m.cb.ifeq(ok);
      boolean trivialDummy = !useLocalFuel && !inTile && multiOut == null
          && resultRep != null && resultRep.kind() != Rep.Kind.DOUBLE
          && resultRep.kind() != Rep.Kind.FLOAT;
      if (trivialDummy) {
        returnDummy();
      } else {
        if (resultRep != null
            && (resultRep.isRef() || resultRep.kind() == Rep.Kind.FLOAT)) {
          m.cb.pop();
        } else {
          m.cb.pop2();
        }
        m.cb.goto_(abortLab);
      }
      m.cb.labelBinding(ok);
    }

    /**
     * W34E: whether {@code e} is a direct recursive SCC call in the current
     * worker (mirrors the dispatch in {@link #value}: a zero-arg call naming
     * a bound local is a load, not a call; anything without a recursive
     * worker target is not a sibling). Tick wrappers are transparent, exactly
     * as in {@link #value}/{@link #tail}.
     */
    boolean isSibCall(Expr e) {
      while (e instanceof TickE t) {
        e = t.body();
      }
      if (!(e instanceof App app) || rec == null) {
        return false;
      }
      if (app.args().isEmpty() && env.get(app.fun().key()) != null) {
        return false;
      }
      RecTarget t = ctx.recTarget(app.fun().key());
      return t != null && t.recursive();
    }

    /**
     * W34E: whether {@code c} is a single-arm case (one default arm, or one
     * data arm with no default), mirroring the single-arm fast paths in
     * {@link #wordCase} and {@link #dataCase}. A single arm keeps the
     * straight-line spine; anything else forks it.
     */
    boolean singleArmCase(CaseE c) {
      int lits = 0;
      int datas = 0;
      boolean dflt = false;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          dflt = true;
        } else if ("lit".equals(a.c())) {
          lits++;
        } else if ("data".equals(a.c())) {
          datas++;
        } else {
          return false;
        }
      }
      if (datas > 0) {
        return datas == 1 && !dflt;
      }
      return dflt && lits == 0;
    }

    /** W34E: the single arm body of a {@link #singleArmCase}. */
    Expr singleArmBody(CaseE c) {
      for (Alt a : c.alts()) {
        if (!"default".equals(a.c()) && !"data".equals(a.c())) {
          continue;
        }
        if ("data".equals(a.c())) {
          int datas = 0;
          for (Alt b : c.alts()) {
            if ("data".equals(b.c())) {
              datas++;
            }
          }
          if (datas != 1) {
            continue;
          }
        }
        return a.rhs();
      }
      throw new IllegalStateException("pure worker: single-arm case has no arm");
    }

    /**
     * W34E: whether {@code e} is a pure straight-line spine step that never
     * emits its own fuel charge: a constructor allocation, a zero-arg local
     * load (not a call), or a total word primop. Division and remainder
     * primops are excluded: they emit an abort guard. Tick wrappers are
     * transparent, exactly as in {@link #value}/{@link #tail}.
     */
    boolean isPureSpineStep(Expr e) {
      while (e instanceof TickE t) {
        e = t.body();
      }
      if (e instanceof ConE) {
        return true;
      }
      if (e instanceof App app) {
        return app.args().isEmpty() && env.get(app.fun().key()) != null;
      }
      if (e instanceof OpE op) {
        String name = op.op() == null ? null : op.op().name();
        if (name == null) {
          return false;
        }
        return !name.contains("quot") && !name.contains("rem") && !name.contains("div")
            && !name.contains("mod");
      }
      return false;
    }

    /**
     * W34E: number of consecutive recursive sibling calls starting with the
     * scrutinee of {@code c}, along the unconditional straight-line spine:
     * the scrutinee call (when direct) plus, through single-arm chains only,
     * the suffix. A single-arm case over a pure spine step (an interleaved
     * decrement between sibling calls, as in real GHC {@code $wtak}) passes
     * the spine through instead of breaking it. Returns 0 when the scrutinee
     * is neither a direct call nor a pure step through a single arm, so only
     * genuine spine heads preset a multi-tick charge. Multi-arm cases,
     * and non-call tails stop the count (conservative: those sites charge
     * singly). A self-tail loop-back in tail position is counted: it consumes
     * one prepaid spine tick at the backedge (see {@link #callTail}).
     */
    int spineCalls(CaseE c, boolean tail) {
      if (rec == null) {
        return 0;
      }
      if (isSibCall(c.scrut())) {
        return singleArmCase(c) ? 1 + spineBody(singleArmBody(c), tail) : 1;
      }
      if (singleArmCase(c) && isPureSpineStep(c.scrut())) {
        return spineBody(singleArmBody(c), tail);
      }
      return 0;
    }

    /**
     * W34E: suffix of a straight-line spine inside an arm body. A nested case
     * contributes its own spine when its scrutinee is a direct call or a pure
     * spine step through a single arm (a nested-case scrutinee is handled by
     * that case's own handler at emission time, so it is not double-counted
     * here).
     */
    int spineBody(Expr e, boolean tailPos) {
      while (e instanceof TickE t) {
        e = t.body();
      }
      if (rec == null) {
        return 0;
      }
      if (e instanceof CaseE c) {
        return spineCalls(c, tailPos);
      }
      if (e instanceof LetE l) {
        // w296-e01: continue the spine through the let body (rfib-shaped
        // worker bodies bind sibling results in lets). Sound by the
        // fuelSpineHead contract: let-RHS sites emitted before the body
        // may consume prepaid ticks first and the remaining body sites
        // then charge singly, so the dynamic total is the prepaid k
        // plus any singly-charged remainder -- never below the
        // per-site baseline, at most a harmless over-charge on abort.
        // The loop head binds before the body, so a counted loop-back
        // still re-enters through the head charge each iteration.
        return spineBody(l.body(), tailPos);
      }
      if (e instanceof App app) {
        if (!isSibCall(app)) {
          return 0;
        }
        // W34E: a self-tail loop-back in tail position consumes one prepaid
        // spine tick at the backedge (the next iteration re-enters loopHead
        // with fuelDebt == 0), so it counts like any other spine call.
        return 1;
      }
      return 0;
    }

    /**
     * W34E: charge the head of a straight-line sibling spine once, covering
     * the whole spine. Called by the single-lane case handlers before the
     * scrutinee emits: when the spine holds {@code k >= 2} calls, {@code
     * fuelQuantum(k)} replaces {@code k} single-tick blocks and the
     * {@code k} dominated sites below (spine head included) skip theirs (see
     * {@link #fuelSpineSite}). At most a {@code k - 1} over-charge on an early abort
     * (monotonic and harmless: the fallback simply sees less fuel), and the
     * additive refill keeps the completed-spine total exact to the tick.
     */
    void fuelSpineHead(CaseE c, boolean tail) {
      if (rec == null || useLocalFuel || fuelDebt != 0) {
        return;
      }
      int k = spineCalls(c, tail);
      if (k >= 2) {
        fuelQuantum(k);
        fuelDebt = k;
      }
    }

    /**
     * W34E: emit (or skip) the fuel charge at one recursive call site on a
     * possible spine. A covered sibling consumes one unit of {@link #fuelDebt}
     * and skips its quantum; every other recursive call charges one tick.
     * The depth guard is untouched (it has its own amortization).
     */
    void fuelSpineSite() {
      if (!useLocalFuel && fuelDebt > 0) {
        fuelDebt--;
        return;
      }
      fuelQuantum(1);
    }

    void con(String key, List<Arg> args) throws Codegen.Failure {
      List<Rep> fields = ctx.conFields(key);
      if (fields == null || args.size() != fields.size()) {
        throw new Codegen.Failure("pure worker: bad constructor application");
      }
      List<Codegen.Local> words = new ArrayList<>();
      List<Codegen.Local> refs = new ArrayList<>();
      for (int i = 0; i < args.size(); i++) {
        if (fields.get(i).isRef()) {
          Codegen.Local t = tmp(fields.get(i));
          loadArg(args.get(i));
          storeLocal(t);
          refs.add(t);
        } else if (isFloatKind(fields.get(i).kind())) {
          // W19-1: heap constructor fields are raw-bit longs, so a native
          // FP value converts once at this boundary (the Scan gate proved
          // the exact lane, so no silent truncation can happen here).
          Codegen.Local t = tmp(Rep.INT);
          loadArg(args.get(i));
          if (fields.get(i).kind() == Rep.Kind.DOUBLE) {
            FloatLaneLowering.emitDoubleToLongBits(m.cb);
          } else {
            FloatLaneLowering.emitFloatToLongBits(m.cb);
          }
          storeLocal(t);
          words.add(t);
        } else {
          Codegen.Local t = tmp(Rep.INT);
          loadArg(args.get(i));
          storeLocal(t);
          words.add(t);
        }
      }
      int ci = ctx.consIndex(key);
      int nw = words.size();
      int nr = refs.size();
      Con.Shape shape = Con.shape(nw, nr);
      ClassDesc cls = Codegen.shapeClass(shape);
      m.cb.new_(cls);
      m.cb.dup();
      m.cb.aload(0);
      m.cb.getfield(ctx.thisClass(), "cons", Codegen.CD_INFO_ARR);
      EmitterSupport.pushInt(m.cb, ci);
      m.cb.aaload();
      // B3: size the descriptor array directly; the descriptor is identical
      // to the old ArrayList shape with no growth rounds or copy.
      ClassDesc[] params = new ClassDesc[1 + words.size() + refs.size()];
      params[0] = Codegen.CD_INFO;
      int pi = 1;
      for (Codegen.Local w : words) {
        loadLocal(w);
        params[pi++] = CD_long;
      }
      for (Codegen.Local r : refs) {
        loadLocal(r);
        params[pi++] = CD_Object;
      }
      m.cb.invokespecial(cls, "<init>", java.lang.constant.MethodTypeDesc.of(CD_void, params));
      charge(fields);
    }

    void charge(List<Rep> fields) throws Codegen.Failure {
      long bytes = Codegen.constructorChargeBytes(fields);
      m.cb.aload(1);
      EmitterSupport.pushLong(m.cb, bytes);
      m.cb.invokestatic(Codegen.CD_CHARGE, "chargeAfterSuccess", Codegen.MT_CHARGE_AFTER_SUCCESS);
    }

    void primOp(OpE op) throws Codegen.Failure {
      // W257-01: pure Pixel foreign legs evaluate through the dedicated
      // PosixOpenFlags emitter below (Scan admitted exactly these
      // shapes, re-validated fail-closed at the site).
      // W259-02: the pinned alloc (calloc/realloc) and FD-lock
      // (lockFile/unlockFile) value legs evaluate through their own
      // dedicated emitters below (same Scan-then-backstop discipline).
      if (op.op() != null && "foreign".equals(op.op().k())) {
        String foreignLabel = op.op().name();
        if (Admission.CALLOC_LABEL.equals(foreignLabel)
            || Admission.REALLOC_LABEL.equals(foreignLabel)) {
          allocForeign(op);
          return;
        }
        if (Admission.FD_LOCK_LABEL.equals(foreignLabel)
            || Admission.FD_UNLOCK_LABEL.equals(foreignLabel)) {
          fdForeign(op);
          return;
        }
        if (Admission.SETENV_LABEL.equals(foreignLabel)
            || Admission.UNSETENV_LABEL.equals(foreignLabel)
            || CREATE_ADJUSTOR_LABEL.equals(foreignLabel)) {
          envAdjustorForeign(op);
          return;
        }
        pixelForeign(op);
        return;
      }
      // W19-1: the exact-pow2 div peephole fires inside workers too: the
      // rewritten multiply is bit-identical and stays total.
      java.util.Optional<OpE> fused = FloatLaneLowering.tryDivPow2(op);
      if (fused.isPresent()) {
        primOp(fused.get());
        return;
      }
      String name = op.op().name();
      if ("reallyUnsafePtrEquality#".equals(name)) {
        ptrEq(op);
        return;
      }
      // W258-05: pointer-identity legs evaluate through the dedicated
      // ClosurePtrOps emitter below (Scan admitted exactly these
      // shapes, re-validated fail-closed at the site).
      if ("reallyUnsafePtrEqualityUpToTag#".equals(name)) {
        ptrEqUpToTag(op);
        return;
      }
      if ("aToWord#".equals(name)) {
        ptrWord(op);
        return;
      }
      PrimDef def = PURE_PRIMOPS.get(name);
      if (def == null) {
        throw refuseBadPrimop(name);
      }
      switch (def.cat()) {
        case BINARY -> {
          // W19-1: FP lanes stay native end to end (no bit-lane round-trip).
          if (isFloatKind(def.in0())) {
            loadArg(op.args().get(0));
            loadArg(op.args().get(1));
            FloatLaneLowering.emitFpBinary(name, m.cb);
            break;
          }
          // w286-e02: mulIntMayOflo# is not a plain product; it yields the
          // 0/1 overflow probe (see emitMulIntMayOflo).
          if (name.equals("mulIntMayOflo#")) {
            emitMulIntMayOflo(op);
            break;
          }
          Consumer<CodeBuilder> emit = BINARY_EMIT.get(name);
          if (emit == null) {
            emit = sizedBinaryEmit(name);
          }
          if (emit == null) {
            throw refuseBadPrimop(name);
          }
          // Wave 43 slice 26: scalar identity peephole. A BINARY site
          // whose literal operand is the operation's identity forwards
          // the surviving operand alone (no push of the identity, no
          // lsub/lmul/land/lor/lxor). The helper names exactly the
          // primops this table emits and probes only number/char
          // literals, so FP lanes (routed above), DIV sites, refused
          // names, and malformed arities all keep their existing path.
          Arg survivor = binaryIdentitySurvivor(name, op.args());
          if (survivor != null) {
            // w286-e02: no re-narrow on this path: the surviving operand is
            // already in canonical lane form (binder locals and litWord
            // results alike), so the w278 re-narrow was redundant masking
            // at this pure primop boundary.
            loadArg(survivor);
          } else {
            loadArg(op.args().get(0));
            loadArg(op.args().get(1));
            emit.accept(m.cb);
            // w278: sized results re-narrow to their canonical lane form.
            narrowResult(def.out());
          }
        }
        case SHIFT -> {
          Consumer<CodeBuilder> emit = SHIFT_EMIT.get(name);
          if (emit == null) {
            emit = sizedShiftEmit(name);
          }
          if (emit == null) {
            throw refuseBadPrimop(name);
          }
          // Wave 43 slice 26: a shift by the literal count 0 is the
          // identity on every lane (the JVM masks the distance, and
          // 0 & 63 == 0), so the value loads alone with no count
          // push, no l2i, and no shift. Only admitted shift names
          // reach this point (see the table lookup above), and only
          // the number/char literal 0 folds; anything else keeps the
          // reference path instruction for instruction.
          if (isShiftByZero(op.args())) {
            loadArg(op.args().get(0));
          } else {
            // The shift count is an Int# lane; the JVM takes an int.
            loadArg(op.args().get(0));
            // w278: a logical shift on a signed narrow lane sees the N-bit
            // pattern (mask first), exactly as Primops.sizedSpecs notes.
            if (name.startsWith("uncheckedShiftRLInt") && isNarrowWordKind(def.in0())) {
              narrow(narrowBits(def.in0()));
            }
            loadArg(op.args().get(1));
            m.cb.l2i();
            emit.accept(m.cb);
            narrowResult(def.out());
          }
        }
        case CONV -> {
          // W19-1: int/float/double conversions are single JVM instructions
          // on the native lane; word2Double#/word2Float# reuse the exact
          // sticky-bit unsigned widening the bit-lane families use.
          if (isFloatKind(def.in0()) || isFloatKind(def.out())) {
            fpConv(name, op);
            break;
          }
          // Conversions between word lanes are bitwise identities, then
          // w278: re-narrow to the target lane's canonical form.
          loadArg(op.args().get(0));
          narrowResult(def.out());
        }
        case NARROW -> {
          // W20-4: re-establish the canonical form of a narrow value,
          // bit-for-bit like EmitterSupport.narrow: INT lanes sign-extend
          // ((x << (64 - bits)) >> (64 - bits)), WORD lanes zero-extend
          // (x & ((1L << bits) - 1)).
          loadArg(op.args().get(0));
          if (def.in0() == Rep.Kind.INT) {
            m.cb.bipush(64 - def.bits());
            m.cb.lshl();
            m.cb.bipush(64 - def.bits());
            m.cb.lshr();
          } else {
            narrow(def.bits());
          }
        }
        case NEGNOT -> {
          // W19-1: FP negate/fabs/sqrt are single native ops (Math.abs/sqrt
          // match C fabs/sqrt bit-for-bit; see FloatLaneLowering).
          if (isFloatKind(def.in0())) {
            loadArg(op.args().get(0));
            FloatLaneLowering.emitFpUnary(name, m.cb);
            break;
          }
          loadArg(op.args().get(0));
          if (name.equals("negateInt64#") || name.startsWith("negateInt")) {
            m.cb.lneg();
          } else if (name.equals("not64#") || name.equals("notI#") || name.equals("not#")
              || name.startsWith("notWord")) {
            m.cb.ldc(-1L);
            m.cb.lxor();
          } else {
            throw refuseBadPrimop(name);
          }
          narrowResult(def.in0());
        }
        case DIV -> {
          // W19-1/W20-4 union: a DIV site with a pure-const divisor takes
          // the total magic path (constDiv proves the literal itself, so no
          // abort cell is needed); anything else takes the guarded path
          // (divOp throws without an abort channel, which Scan guarantees
          // by setting sawGuarded on exactly the non-const sites).
          if (isConstDivisorSite(op, def)) {
            constDiv(op, def);
          } else {
            divOp(op);
          }
        }
        case CMP -> {
          // W19-1: FP comparisons use dcmpl/dcmpg/fcmpl/fcmpg with the same
          // NaN polarity as the bit-lane families (see FloatLaneLowering).
          if (isFloatKind(def.in0())) {
            // w287-e02: branchless select (dcmp/fcmp folded to the 0/1 int
            // with ALU only, then widened to the long INT lane): no branch
            // labels, no 0L/1L materialization tail in hot arithmetic loops.
            // NaN polarity is exactly emitFpCmpBranch's (see FloatLaneLowering).
            loadArg(op.args().get(0));
            loadArg(op.args().get(1));
            FloatLaneLowering.emitFpCmpSelect(name, m.cb);
            m.cb.i2l();
            break;
          }
          // Unsigned lanes (WORD, WORD64) bias by MIN_VALUE so a signed
          // lcmp orders them; signed lanes (INT, INT64) compare directly.
          // P0 B3 (See Note [Tight scalar worker materialization]): the
          // bias folds inline on the operand stack (no staging locals):
          // argument pushes have no side effects, so biasing each operand
          // between its push and the comparison is bit-identical to the
          // previous spill-then-bias shape while saving two locals plus
          // two store/load pairs per unsigned comparison.
          // w278: narrow WORD lanes are canonical zero-extended values
          // (< 2^32), so the signed lcmp below already orders them.
          boolean unsigned =
              def.in0() == Rep.Kind.WORD || def.in0() == Rep.Kind.WORD64;
          if (unsigned) {
            loadArg(op.args().get(0));
            m.cb.ldc(Long.MIN_VALUE);
            m.cb.lxor();
            loadArg(op.args().get(1));
            m.cb.ldc(Long.MIN_VALUE);
            m.cb.lxor();
            m.cb.lcmp();
          } else {
            loadArg(op.args().get(0));
            loadArg(op.args().get(1));
            m.cb.lcmp();
          }
          cmpBranch(name);
        }
        case BITOP -> bitOp(op, def);
        case FMA -> {
          loadArg(op.args().get(0));
          loadArg(op.args().get(1));
          loadArg(op.args().get(2));
          FloatLaneLowering.emitFpFma(name, m.cb);
        }
        case DIVCONST -> constDiv(op, def);
      }
    }

    /**
     * W257-01: evaluate an admitted pure Pixel foreign leg in value
     * position, leaving the canonical answer on the stack. Nullary
     * consts read the matching {@code PosixOpenFlags} static field;
     * stat-mode predicates narrow the long-lane mode to {@code int}
     * and call the matching helper. INT32 results ride the long lane
     * ({@code i2l} convention, as in the families). Scan admitted
     * exactly these shapes; every guard below stays as a backstop, so
     * anything else fails loudly instead of mislinking.
     */
    void pixelForeign(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (label == null) {
        throw refuseBadPrimop("<null>");
      }
      String field = PIXEL_CONST_FIELDS.get(label);
      if (field != null) {
        if (!isPixelConstOp(op)) {
          throw refuseDetail("bad pixel const", label);
        }
        m.cb.getstatic(CD_PIXEL_POSIX, field, CD_int);
        m.cb.i2l();
        return;
      }
      if (Admission.GETPID_LABEL.equals(label)) {
        if (!isPixelGetpidOp(op)) {
          throw refuseDetail("bad pixel getpid", label);
        }
        m.cb.invokestatic(CD_PIXEL_PID, "getpid", MT_PIXEL_GETPID);
        m.cb.i2l();
        return;
      }
      String pred = PIXEL_PRED_METHODS.get(label);
      if (pred != null) {
        if (op.args() == null || op.args().size() != 2
            || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
          throw refuseDetail("bad pixel predicate", label);
        }
        loadArg(op.args().get(0));
        m.cb.l2i();
        m.cb.invokestatic(CD_PIXEL_POSIX, pred, MT_PIXEL_PRED);
        // The boolean answer is already 0/1 on the stack; widen to the
        // long lane like every other INT32 result.
        m.cb.i2l();
        return;
      }
      throw refuseDetail("bad pixel foreign", label);
    }

    /**
     * W259-02: backstop for one {@code ccall unsafe static} function
     * head: the pinned label, calling convention, and arity. Scan
     * admitted the exact shape (lanes included); the guards below stay
     * so a malformed site fails loudly instead of mislinking.
     */
    void checkPureForeignHead(OpE op, String wantLabel, int argc) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (!wantLabel.equals(label)
          || op.op() == null
          || !"ccall".equals(op.op().conv())
          || !"unsafe".equals(op.op().safety())
          || !"static".equals(op.op().target())
          || !Boolean.TRUE.equals(op.op().isFunction())
          || op.args() == null || op.args().size() != argc) {
        throw refuseDetail("bad pure foreign", label);
      }
    }

    /**
     * W259-02: load one word-lane foreign argument: a scope-bound long
     * local, or a numeric/char literal. Scan proved the exact lane
     * (WORD64/INT64/INT32); the erased check here is ref-ness plus
     * literal kind, so anything else fails loudly.
     */
    void loadPureWordArg(Arg a, String label) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        Codegen.Local l = env.get(va.id().key());
        if (l == null || l.ref()) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        loadLocal(l);
        return;
      }
      if (a instanceof LitArg la
          && la.lit() != null
          && ("number".equals(la.lit().kind()) || "char".equals(la.lit().kind()))) {
        EmitterSupport.pushLong(m.cb, litWord(la.lit()));
        return;
      }
      throw new Codegen.Failure(label + " argument lanes");
    }

    /**
     * W259-02: load one ADDR-lane foreign argument: a scope-bound
     * reference local cast to {@code Addr}, or the {@code null-addr}
     * literal (the realloc-NULL and free-NULL edges, which the RTS
     * legs answer as fresh-alloc and silent no-op). Exotic ADDR
     * literals (string/label carriers) stay refused at the site: Scan
     * admitted the shape, but only the eager path owns exotic
     * carriers, so the worker falls back instead of mislinking.
     */
    void loadPureAddrArg(Arg a, String label) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        Codegen.Local l = env.get(va.id().key());
        if (l == null || !l.ref()) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        loadLocal(l);
        m.cb.checkcast(Codegen.CD_ADDR);
        return;
      }
      if (a instanceof LitArg la && la.lit() != null && "null-addr".equals(la.lit().kind())) {
        m.cb.aconst_null();
        return;
      }
      throw new Codegen.Failure(label + " argument lanes");
    }

    /**
     * W259-02: evaluate an admitted {@code calloc}/{@code realloc}
     * value leg, leaving the {@code Addr} answer on the stack
     * (reference lane). Routes to the synchronous {@code MallocOps}
     * legs (host-managed owner-rooted segments, no park, no errno;
     * negative/overflow sizes and interior realloc pointers refuse at
     * runtime). Scan admitted the exact Admission shapes; every guard
     * below stays as a backstop.
     */
    void allocForeign(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (label == null) {
        throw refuseBadPrimop("<null>");
      }
      boolean isCalloc = Admission.CALLOC_LABEL.equals(label);
      boolean isRealloc = Admission.REALLOC_LABEL.equals(label);
      if (!isCalloc && !isRealloc) {
        throw refuseDetail("bad pixel foreign", label);
      }
      checkPureForeignHead(op, label, 3);
      if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.ADDR))) {
        throw refuseDetail("bad pixel foreign result", label);
      }
      if (isCalloc) {
        loadPureWordArg(op.args().get(0), label);
        loadPureWordArg(op.args().get(1), label);
      } else {
        loadPureAddrArg(op.args().get(0), label);
        loadPureWordArg(op.args().get(1), label);
      }
      if (!isVoidActual(op.args().get(2))) {
        throw new Codegen.Failure(label + " argument lanes");
      }
      if (isCalloc) {
        m.cb.invokestatic(CD_PURE_MALLOC, "calloc", MT_PURE_CALLOC);
      } else {
        m.cb.invokestatic(CD_PURE_MALLOC, "realloc", MT_PURE_REALLOC);
      }
    }

    /**
     * W259-02: evaluate an admitted {@code lockFile}/{@code unlockFile}
     * value leg, leaving the C int answer on the long lane ({@code i2l}
     * convention, as in the families). The word64 lanes ride long
     * lanes; the fd and forWriting lanes narrow with {@code l2i} (their
     * C values are 32-bit, matching the eager wraparound). Routes to
     * the synchronous {@code PosixFdTable} legs (in-process
     * reader/writer tracking, errno untouched). Scan admitted the
     * exact Admission shapes; every guard below stays as a backstop.
     */
    void fdForeign(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (Admission.FD_LOCK_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 5);
        if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
          throw refuseDetail("bad pixel foreign result", label);
        }
        loadPureWordArg(op.args().get(0), label);
        m.cb.l2i();
        loadPureWordArg(op.args().get(1), label);
        loadPureWordArg(op.args().get(2), label);
        loadPureWordArg(op.args().get(3), label);
        m.cb.l2i();
        if (!isVoidActual(op.args().get(4))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_FDTABLE, "lockFile", MT_PURE_FD_LOCK);
        m.cb.i2l();
        return;
      }
      if (Admission.FD_UNLOCK_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 2);
        if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
          throw refuseDetail("bad pixel foreign result", label);
        }
        loadPureWordArg(op.args().get(0), label);
        if (!isVoidActual(op.args().get(1))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_FDTABLE, "unlockFile", MT_PURE_FD_UNLOCK);
        m.cb.i2l();
        return;
      }
      throw refuseDetail("bad pixel foreign", label);
    }

    /**
     * W261: load the middle {@code createAdjustor} lane (the function-label
     * argument the stub ignores): a scope-bound ADDR local exactly like
     * {@link #loadPureAddrArg}, or a function/data label literal resolved
     * through {@code MallocOps.resolveLabel} (the generic eager loading).
     * Anything else fails loudly.
     */
    void loadPureAdjustorMiddle(Arg a, String label) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        Codegen.Local l = env.get(va.id().key());
        if (l == null || !l.ref()) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        loadLocal(l);
        return;
      }
      if (a instanceof LitArg la && la.lit() != null
          && "label".equals(la.lit().kind())
          && la.lit().labelName() != null && !la.lit().labelName().isEmpty()
          && ("function".equals(la.lit().labelWhat())
              || "data".equals(la.lit().labelWhat()))) {
        m.cb.ldc(la.lit().labelName());
        m.cb.invokestatic(CD_PURE_MALLOC, "resolveLabel", MT_PURE_RESOLVE_LABEL);
        return;
      }
      throw new Codegen.Failure(label + " argument lanes");
    }

    /**
     * W261: evaluate an admitted {@code setenv} / {@code
     * __hsbase_unsetenv} / {@code createAdjustor} value leg, leaving the
     * canonical answer on the stack (INT32 answers on the long lane via
     * {@code i2l}; the adjustor answer on the reference lane). Routes to
     * the synchronous {@code EnvOps} guest-overlay legs and, for the
     * adjustor, through {@code MallocOps.invokeForeign} into the private
     * {@code createAdjustorStub} leg with the exact generic eager
     * signature {@code addr,addr,addr->addr} (the stub reads slots 0 and
     * 2 of the three-value array; the middle label lane rides for parity).
     * Scan admitted the exact Admission/generic shapes; every guard below
     * stays as a backstop.
     */
    void envAdjustorForeign(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (Admission.SETENV_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 4);
        if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
          throw refuseDetail("bad pixel foreign result", label);
        }
        loadPureAddrArg(op.args().get(0), label);
        loadPureAddrArg(op.args().get(1), label);
        loadPureWordArg(op.args().get(2), label);
        if (!isVoidActual(op.args().get(3))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_ENVOPS, "setenv", MT_PURE_ENVOPS_SETENV);
        m.cb.i2l();
        return;
      }
      if (Admission.UNSETENV_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 2);
        if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
          throw refuseDetail("bad pixel foreign result", label);
        }
        loadPureAddrArg(op.args().get(0), label);
        if (!isVoidActual(op.args().get(1))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_ENVOPS, "unsetenv", MT_PURE_ENVOPS_UNSETENV);
        m.cb.i2l();
        return;
      }
      if (CREATE_ADJUSTOR_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 4);
        if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.ADDR))) {
          throw refuseDetail("bad pixel foreign result", label);
        }
        if (!isVoidActual(op.args().get(3))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.ldc(CREATE_ADJUSTOR_LABEL);
        m.cb.ldc("addr,addr,addr->addr");
        m.cb.iconst_3();
        m.cb.anewarray(CD_Object);
        m.cb.dup();
        m.cb.iconst_0();
        loadPureAddrArg(op.args().get(0), label);
        m.cb.aastore();
        m.cb.dup();
        m.cb.iconst_1();
        loadPureAdjustorMiddle(op.args().get(1), label);
        m.cb.aastore();
        m.cb.dup();
        m.cb.iconst_2();
        loadPureAddrArg(op.args().get(2), label);
        m.cb.aastore();
        m.cb.invokestatic(CD_PURE_MALLOC, "invokeForeign", MT_PURE_INVOKE_FOREIGN);
        m.cb.checkcast(Codegen.CD_ADDR);
        return;
      }
      throw refuseDetail("bad pixel foreign", label);
    }

    /**
     * W259-02: run one admitted void foreign effect ({@code
     * freeHaskellFunPtr} into {@code MallocOps}, {@code
     * __hscore_set_errno} into {@code RtsErrorAndMonadOps}, since W261
     * {@code setIOManagerControlFd} into {@code EventManagerStore}, since
     * W263 {@code setTimerManagerControlFd} / {@code setIOManagerWakeupFd}
     * into {@code PosixFdOps} -- the same long legs the eager
     * {@code Codegen} and {@code $jvmDirect} paths call): all
     * are synchronous, need no fiber, and fail closed at runtime (unknown
     * FunPtr handles and out-of-lane errno values refuse loudly).
     * Scan admitted the exact Admission shapes; every guard below
     * stays as a backstop.
     */
    void emitVoidForeignEffect(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (Admission.FREE_HASKELL_FUN_PTR_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 2);
        if (op.resultReps() == null || !op.resultReps().isEmpty()) {
          throw refuseDetail("bad pixel void foreign result", label);
        }
        loadPureAddrArg(op.args().get(0), label);
        if (!isVoidActual(op.args().get(1))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_MALLOC, "freeHaskellFunPtr", MT_PURE_FREE_HASKELL_FUN_PTR);
        return;
      }
      if (Admission.FD_SET_ERRNO_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 2);
        if (op.resultReps() == null || !op.resultReps().isEmpty()) {
          throw refuseDetail("bad pixel void foreign result", label);
        }
        loadPureWordArg(op.args().get(0), label);
        if (!isVoidActual(op.args().get(1))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_RTSERR, "__hscore_set_errno", MT_PURE_SET_ERRNO);
        return;
      }
      if (Admission.IO_MANAGER_CONTROL_FD_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 2);
        if (op.resultReps() == null || !op.resultReps().isEmpty()) {
          throw refuseDetail("bad pixel void foreign result", label);
        }
        loadPureWordArg(op.args().get(0), label);
        m.cb.l2i();
        if (!isVoidActual(op.args().get(1))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_EVTSTORE, "setIOManagerControlFd",
            MT_PURE_SET_IO_CONTROL_FD);
        return;
      }
      if (Admission.TIMER_MANAGER_CONTROL_FD_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 2);
        if (op.resultReps() == null || !op.resultReps().isEmpty()) {
          throw refuseDetail("bad pixel void foreign result", label);
        }
        loadPureWordArg(op.args().get(0), label);
        if (!isVoidActual(op.args().get(1))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_FDOPS, "setTimerManagerControlFd",
            MT_PURE_SET_TIMER_CONTROL_FD);
        return;
      }
      if (Admission.IO_MANAGER_WAKEUP_FD_LABEL.equals(label)) {
        checkPureForeignHead(op, label, 2);
        if (op.resultReps() == null || !op.resultReps().isEmpty()) {
          throw refuseDetail("bad pixel void foreign result", label);
        }
        loadPureWordArg(op.args().get(0), label);
        if (!isVoidActual(op.args().get(1))) {
          throw new Codegen.Failure(label + " argument lanes");
        }
        m.cb.invokestatic(CD_PURE_FDOPS, "setIOManagerWakeupFd",
            MT_PURE_SET_IO_WAKEUP_FD);
        return;
      }
      throw refuseDetail("bad pixel void foreign", label);
    }

    /**
     * W259-02: the validated {@code (##)} arm of a void foreign multi
     * (backstop re-validates the arm shape Scan admitted).
     */
    Alt voidForeignArm(CaseE c) throws Codegen.Failure {
      if (c.altType() == null || !"multi".equals(c.altType().t())
          || c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("pure worker: bad void foreign case shape");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null || !"(##)".equals(a.con().name())) {
        throw new Codegen.Failure("pure worker: bad void foreign alternative");
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        throw new Codegen.Failure("pure worker: bad void foreign binders");
      }
      return a;
    }

    /**
     * W259-02: sequence an admitted void foreign leg through its {@code
     * (##)} arm in value/tail position: run the effect once, then lower
     * the arm body (which binds nothing).
     */
    void voidForeignMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      Alt a = voidForeignArm(c);
      emitVoidForeignEffect(op);
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W259-02: sequence an admitted void foreign leg through its {@code
     * (##)} arm in multi position (a void multi nested in a {@code
     * $unboxed} body): run the effect once, then lower the arm body
     * through {@code multiTail} with the carrier lanes.
     */
    void voidForeignMultiInMulti(CaseE c, OpE op, List<Rep> lanes) throws Codegen.Failure {
      Alt a = voidForeignArm(c);
      emitVoidForeignEffect(op);
      multiTail(a.rhs(), lanes);
    }

    /**
     * W19-1: constant-divisor quot/rem on the native worker stack. The Scan
     * gate proved the divisor is a nonzero literal (powers of two on WORD),
     * so no sequence here can raise; magnitudes follow the magic/shift chain
     * in {@link EmitterSupport}.
     */
    void constDiv(OpE op, PrimDef def) throws Codegen.Failure {
      Arg divArg = op.args().get(1);
      if (!(divArg instanceof LitArg la)) {
        throw new Codegen.Failure("pure worker: const divisor is not a literal");
      }
      long d = litWord(la.lit());
      Rep lane = def.in0() == Rep.Kind.WORD ? Rep.WORD : Rep.INT;
      Codegen.Local num = tmp(lane);
      Codegen.Local res = tmp(lane);
      loadArg(op.args().get(0));
      storeLocal(num);
      if (def.in0() == Rep.Kind.WORD) {
        if ("quotWord#".equals(op.op().name())) {
          EmitterSupport.emitQuotWordPow2(m.cb, num.slot(), d, res.slot());
        } else {
          EmitterSupport.emitRemWordPow2(m.cb, num.slot(), d, res.slot());
        }
      } else {
        if ("quotInt#".equals(op.op().name())) {
          EmitterSupport.emitQuotIntConst(m.cb, num.slot(), d, res.slot());
        } else {
          Codegen.Local t = tmp(Rep.INT);
          EmitterSupport.emitRemIntConst(m.cb, num.slot(), d, res.slot(), t.slot());
        }
      }
      loadLocal(res);
    }

    /**
     * w286-e02: {@code mulIntMayOflo#} on the stack, mirroring
     * {@code IntFamily} instruction for instruction: the result is 1 iff
     * {@code Math.multiplyHigh(a, b)} differs from the sign-extension of
     * the truncated product {@code a * b} (0 exactly when the product
     * provably fits). The truncated product rides one staging local
     * ({@code IntFamily}'s result slot): {@code [exp, high] -> [cmp]} with
     * no cross-category stack surgery.
     */
    void emitMulIntMayOflo(OpE op) throws Codegen.Failure {
      Codegen.Local low = tmp(Rep.INT);
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      m.cb.lmul();
      m.cb.dup2();
      storeLocal(low);
      m.cb.bipush(63);
      m.cb.lshr();
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      m.cb.invokestatic(CD_MATH, "multiplyHigh", EmitterSupport.JJ_J);
      m.cb.lcmp();
      CompareFamily.selectNonzero(m.cb);
    }

    /**
     * W19-1: FP lane conversion. Lane-crossing conversions are single JVM
     * instructions; unsigned word widening materializes through a temp so it
     * reuses {@link EmitterSupport#unsignedToFloating} bit-for-bit.
     */
    void fpConv(String name, OpE op) throws Codegen.Failure {
      // w286-e02: raw-bit casts. The eager families leave these as the
      // identity on the long bit-lane; on the native FP lanes the same
      // bits cross through the java.lang raw-bit statics exactly once.
      if ("castDoubleToWord64#".equals(name)) {
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_JDOUBLE, "doubleToRawLongBits", MT_D_LONG);
        return;
      }
      if ("castWord64ToDouble#".equals(name)) {
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_JDOUBLE, "longBitsToDouble", MT_LONG_D);
        return;
      }
      if ("castFloatToWord32#".equals(name)) {
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_JFLOAT, "floatToRawIntBits", MT_F_INT);
        m.cb.i2l();
        narrow(32);
        return;
      }
      if ("castWord32ToFloat#".equals(name)) {
        loadArg(op.args().get(0));
        m.cb.l2i();
        m.cb.invokestatic(CD_JFLOAT, "intBitsToFloat", MT_INT_F);
        return;
      }
      if ("word2Double#".equals(name)) {
        Codegen.Local t = tmp(Rep.WORD);
        loadArg(op.args().get(0));
        storeLocal(t);
        EmitterSupport.unsignedToFloating(m.cb, t.slot(), true);
        return;
      }
      if ("word2Float#".equals(name)) {
        Codegen.Local t = tmp(Rep.WORD);
        loadArg(op.args().get(0));
        storeLocal(t);
        EmitterSupport.unsignedToFloating(m.cb, t.slot(), false);
        return;
      }
      loadArg(op.args().get(0));
      FloatLaneLowering.emitFpConv(name, m.cb);
    }

    /**
     * W16-5a: bit-manipulation primops, mirroring {@code WordFamily} and
     * {@code Word64Ops} bit-for-bit: narrow inputs are masked first (a
     * no-op at 64 bits), narrow zero-counts use the sentinel/mask form, and
     * narrow shuffles shift the reversed full-width value down.
     */
    void bitOp(OpE op, PrimDef def) throws Codegen.Failure {
      String name = op.op().name();
      int bits = def.bits();
      loadArg(op.args().get(0));
      if (name.startsWith("popCnt")) {
        narrow(bits);
        m.cb.invokestatic(CD_JLONG, "bitCount", MT_J_LONG_INT);
        m.cb.i2l();
      } else if (name.startsWith("clz") || name.startsWith("ctz")) {
        boolean leading = name.startsWith("clz");
        if (bits == 64) {
          m.cb.invokestatic(CD_JLONG,
              leading ? "numberOfLeadingZeros" : "numberOfTrailingZeros", MT_J_LONG_INT);
          m.cb.i2l();
        } else {
          narrow(bits);
          if (!leading) {
            // The sentinel makes a zero low-width input count exactly its width.
            EmitterSupport.pushLong(m.cb, 1L << bits);
            m.cb.lor();
          }
          m.cb.invokestatic(CD_JLONG,
              leading ? "numberOfLeadingZeros" : "numberOfTrailingZeros", MT_J_LONG_INT);
          if (leading) {
            // Discard the leading zeros introduced above the input width.
            m.cb.bipush(64 - bits);
            m.cb.isub();
          }
          m.cb.i2l();
        }
      } else if (name.startsWith("byteSwap")) {
        m.cb.invokestatic(CD_JLONG, "reverseBytes", MT_J_LONG_LONG);
        if (bits < 64) {
          m.cb.bipush(64 - bits);
          m.cb.lushr();
        }
      } else if (name.startsWith("bitReverse")) {
        m.cb.invokestatic(CD_JLONG, "reverse", MT_J_LONG_LONG);
        if (bits < 64) {
          m.cb.bipush(64 - bits);
          m.cb.lushr();
        }
      } else {
        throw refuseBadPrimop(name);
      }
    }

    /** W16-5a: re-establish the canonical form of a narrow word-lane value. */
    void narrow(int bits) {
      if (bits == 64) {
        return;
      }
      EmitterSupport.pushLong(m.cb, (1L << bits) - 1);
      m.cb.land();
    }

    /** w278: re-establish a narrow lane's canonical form on the stack. */
    void narrowResult(Rep.Kind k) {
      if (k == Rep.Kind.INT8 || k == Rep.Kind.INT16 || k == Rep.Kind.INT32) {
        int shift = 64 - narrowBits(k);
        m.cb.bipush(shift);
        m.cb.lshl();
        m.cb.bipush(shift);
        m.cb.lshr();
      } else if (k == Rep.Kind.WORD8 || k == Rep.Kind.WORD16 || k == Rep.Kind.WORD32) {
        narrow(narrowBits(k));
      }
    }

    /**
     * W20-4: guarded division. The divisor is materialized once, compared
     * against zero, and a zero divisor bails out to the guard abort block
     * (the root callsite then runs the normal explicit-stack path, so the
     * standard RTS division-by-zero path executes with exact Haskell
     * frames). Signed lanes use raw {@code ldiv}/{@code lrem} exactly like
     * the eager emitters (Java wraps {@code MIN_VALUE / -1} to {@code
     * MIN_VALUE} and {@code MIN_VALUE % -1} to {@code 0} precisely as GHC
     * does, so no {@code -1} guard); unsigned lanes use {@code
     * Long.divideUnsigned}/{@code Long.remainderUnsigned}.
     *
     * <p>w296-e01: unsigned lanes take a signed fast path first. When
     * both canonical operands are non-negative as signed longs the
     * signed and unsigned interpretations coincide, so a raw
     * {@code ldiv}/{@code lrem} is exact and avoids the library call
     * per step (the Graal integer-divmod/primes hot loops carry small
     * non-negative words). Either operand with its top bit set goes to
     * the slow label, which runs the unsigned library call unchanged;
     * the zero-divisor bail above fires before either path, so div0
     * semantics are untouched on both.
     */
    void divOp(OpE op) throws Codegen.Failure {
      if (guardFlag == null || guardAbort == null) {
        throw refuseDetail("guarded division needs an abort channel:", op.op().name());
      }
      String name = op.op().name();
      boolean unsigned = DIV_UNSIGNED.contains(name);
      if (!unsigned
          && !name.equals("quotInt#") && !name.equals("remInt#")
          && !name.equals("quotInt64#") && !name.equals("remInt64#")
          && !isNarrowSignedDiv(name)) {
        throw refuseBadDivision(name);
      }
      Codegen.Local divisor = m.alloc(false);
      loadArg(op.args().get(1));
      storeLocal(divisor);
      loadLocal(divisor);
      m.cb.lconst_0();
      m.cb.lcmp();
      bounceUsed = true;
      m.cb.ifeq(guardAbort);
      if (inTile) {
        tileAbortTaken = true;
      }
      // w278: quotient/remainder by name family (wide and narrow lanes);
      // the admission check above already refused every other name.
      boolean quot = name.startsWith("quot");
      if (!unsigned) {
        loadArg(op.args().get(0));
        loadLocal(divisor);
        if (quot) {
          m.cb.ldiv();
        } else {
          m.cb.lrem();
        }
      } else {
        // w296-e01: signed fast path for canonical non-negative pairs;
        // the unsigned library call remains the exact slow path.
        Codegen.Local dividend = m.alloc(false);
        loadArg(op.args().get(0));
        storeLocal(dividend);
        Label slow = m.cb.newLabel();
        Label done = m.cb.newLabel();
        loadLocal(divisor);
        m.cb.lconst_0();
        m.cb.lcmp();
        m.cb.iflt(slow);
        loadLocal(dividend);
        m.cb.lconst_0();
        m.cb.lcmp();
        m.cb.iflt(slow);
        loadLocal(dividend);
        loadLocal(divisor);
        if (quot) {
          m.cb.ldiv();
        } else {
          m.cb.lrem();
        }
        m.cb.goto_(done);
        m.cb.labelBinding(slow);
        loadLocal(dividend);
        loadLocal(divisor);
        m.cb.invokestatic(CD_JLONG, quot ? "divideUnsigned" : "remainderUnsigned",
            EmitterSupport.JJ_J);
        m.cb.labelBinding(done);
      }
      if (op.resultReps() != null && op.resultReps().size() == 1
          && op.resultReps().get(0) != null) {
        narrowResult(op.resultReps().get(0).kind());
      }
    }

    /*
     * W34AE: lower a saturated word-bit call site fully inline, leaving
     * the result box ({@code Con.W1}) on the stack. The shape mirrors
     * Codegen's {@code $direct} intrinsic bit-for-bit: unwrap the lifted
     * actual without forcing ({@code Thunk#unwrapIfCon} only peeks at
     * evaluated thunks, so an unevaluated or exception-raising thunk
     * yields a non-{@code W1} value), take the guard channel on any
     * non-{@code Con.W1} shape (the root callsite reruns the exact
     * explicit-stack {@code $direct} path, preserving lazy thunk
     * evaluation and INV-STACK-001..005), and otherwise compute the exact
     * {@code Long}/{@code Integer} reference formula. Same-box results
     * reuse the input box's own info (no descriptor needed); int-returning
     * results box with the {@code I#} descriptor proven present by
     * admission (re-checked fail-closed here, so a skewed document fails
     * compilation, never miscompiles). A total site in an unguarded leaf
     * has no abort channel: the shape check becomes a loud {@code
     * checkcast} (valid JSTG types guarantee the single-constructor box).
     * Allocation charges mirror the eager intrinsic ({@code WORD} for
     * same-box, {@code INT} for int-returning). Multi-result carrier
     * workers refuse (admission never places a site there).
     */
    /**
     * W34AE (slot3 slice C): validated opcodes for one saturated word-bit
     * call site. The int-returning family carries the {@code I#} box key
     * proven present; the same-box family carries none (it reuses the input
     * box's own info, or the input constructor's descriptor when the input
     * forwarded from a payload local and was never materialized).
     */
    record WordBitPrep(int sameBox, int intOp, String iKey, String name) {}

    WordBitPrep checkWordBit(App app) throws Codegen.Failure {
      if (multiOut != null) {
        throw new Codegen.Failure("pure worker: word-bit site in carrier worker");
      }
      if (!ghcjvm.rts.Info.isNoPrompts()) {
        throw new Codegen.Failure("pure worker: word-bit intrinsic unavailable");
      }
      if (app.args() == null || app.args().size() != 1) {
        throw new Codegen.Failure("pure worker: bad word-bit arity");
      }
      String name = app.fun() == null ? null : app.fun().name();
      int sameBox = WordBitCallSiteIntrinsic.sameBoxOp(name);
      int intOp = sameBox < 0 ? WordBitCallSiteIntrinsic.intOp(name) : -1;
      if (sameBox < 0 && intOp < 0) {
        throw refuseBadWordBit(name);
      }
      if (!(app.args().get(0) instanceof VarArg)) {
        throw new Codegen.Failure("pure worker: word-bit argument is not a variable");
      }
      String iKey = null;
      if (intOp >= 0) {
        iKey = WordBitCallSiteIntrinsic.INT_BOX_KEY;
        List<Rep> box = ctx.conFields(iKey);
        if (box == null || !box.equals(List.of(Rep.INT))) {
          throw new Codegen.Failure("pure worker: word-bit I# box unavailable");
        }
      }
      return new WordBitPrep(sameBox, intOp, iKey, name);
    }

    /**
     * W34AE (slot3 slice C): the forwarded payload for a word-bit site
     * actual, or null. A let-bound single-field box that never escapes is
     * never materialized (see {@link #let}); its payload local already holds
     * the raw long the box would have carried. The entry is live only while
     * the environment still binds the box key to this exact local: an inner
     * scope that rebinds the key (case and let binders shadow by environment
     * replacement) deactivates the forwarder by identity, and the consumer
     * falls back to the legacy box path.
     */
    FwdBox fwdPayload(App app) {
      if (app.args() == null || app.args().size() != 1
          || !(app.args().get(0) instanceof VarArg va)) {
        return null;
      }
      FwdBox f = fwdBoxes.get(va.id().key());
      if (f == null) {
        return null;
      }
      if (!f.payload().equals(env.get(va.id().key()))) {
        return null;
      }
      return f;
    }

    void wordBitValue(App app) throws Codegen.Failure {
      WordBitPrep prep = checkWordBit(app);
      WordBitLong raw = emitWordBitLong(app, prep);
      emitWordBitBox(prep, raw);
    }

    /**
     * W34AE (slot3 slice C): the unboxed result of one saturated word-bit
     * site, left as a raw long on the stack. A forwarded payload local (see
     * {@link #fwdPayload}) is already an evaluated long: it loads directly,
     * skipping {@code unwrapIfCon}, the shape check, and the guard edge (a
     * computed long runs no code, so no bailout can trigger). Any other
     * actual takes the legacy unwrap path unchanged.
     */
    record WordBitLong(Codegen.Local info, FwdBox fwd) {}

    WordBitLong emitWordBitLong(App app, WordBitPrep prep) throws Codegen.Failure {
      ClassDesc w1 = Codegen.shapeClass(Con.shape(1, 0));
      FwdBox fwd = fwdPayload(app);
      Codegen.Local info = null;
      if (fwd != null) {
        loadLocal(fwd.payload());
      } else {
        loadArg(app.args().get(0));
        m.cb.invokestatic(CD_THUNK, "unwrapIfCon", MT_THUNK_UNWRAP);
        Codegen.Local unwrapped = tmp(Rep.LIFTED);
        storeLocal(unwrapped);
        boolean guarded = guardFlag != null && guardAbort != null;
        loadLocal(unwrapped);
        if (guarded) {
          m.cb.instanceOf(w1);
          bounceUsed = true;
          m.cb.ifeq(guardAbort);
          if (inTile) {
            tileAbortTaken = true;
          }
          loadLocal(unwrapped);
        }
        m.cb.checkcast(w1);
        Codegen.Local held = tmp(Rep.LIFTED);
        storeLocal(held);
        if (prep.sameBox() >= 0) {
          loadLocal(held);
          m.cb.getfield(w1, "info", Codegen.CD_INFO);
          info = tmp(Rep.LIFTED);
          storeLocal(info);
        }
        loadLocal(held);
        m.cb.getfield(w1, "w0", CD_long);
        Codegen.Local w = tmp(Rep.INT);
        storeLocal(w);
        loadLocal(w);
      }
      int sameBox = prep.sameBox();
      int intOp = prep.intOp();
      String name = prep.name();
      if (sameBox == WordBitCallSiteIntrinsic.BSWAP64
          || sameBox == WordBitCallSiteIntrinsic.BSWAP) {
        m.cb.invokestatic(CD_JLONG, "reverseBytes", MT_J_LONG_LONG);
      } else if (sameBox == WordBitCallSiteIntrinsic.BREV64
          || sameBox == WordBitCallSiteIntrinsic.BREV) {
        m.cb.invokestatic(CD_JLONG, "reverse", MT_J_LONG_LONG);
      } else if (sameBox == WordBitCallSiteIntrinsic.BSWAP32) {
        // Canonical narrow shuffle (see WordFamily.byteSwap): the reversed
        // full width shifted down. Bit-identical to the Integer narrowing
        // form over every 64-bit input, with no helper call.
        m.cb.invokestatic(CD_JLONG, "reverseBytes", MT_J_LONG_LONG);
        m.cb.bipush(32);
        m.cb.lushr();
      } else if (sameBox == WordBitCallSiteIntrinsic.BSWAP16) {
        // Canonical narrow shuffle (see WordFamily.byteSwap): the reversed
        // full width shifted down; the upper bits stay zero either way, so
        // no java.lang.Short reference is needed.
        m.cb.invokestatic(CD_JLONG, "reverseBytes", MT_J_LONG_LONG);
        m.cb.bipush(48);
        m.cb.lushr();
      } else if (intOp == WordBitCallSiteIntrinsic.POPCOUNT64
          || intOp == WordBitCallSiteIntrinsic.POPCOUNT) {
        m.cb.invokestatic(CD_JLONG, "bitCount", MT_J_LONG_INT);
        m.cb.i2l();
      } else if (intOp == WordBitCallSiteIntrinsic.CLZ64
          || intOp == WordBitCallSiteIntrinsic.CLZ) {
        m.cb.invokestatic(CD_JLONG, "numberOfLeadingZeros", MT_J_LONG_INT);
        m.cb.i2l();
      } else if (intOp == WordBitCallSiteIntrinsic.CTZ64
          || intOp == WordBitCallSiteIntrinsic.CTZ) {
        m.cb.invokestatic(CD_JLONG, "numberOfTrailingZeros", MT_J_LONG_INT);
        m.cb.i2l();
      } else {
        throw refuseBadWordBit(name);
      }
      return new WordBitLong(info, fwd);
    }

    /**
     * W34AE (slot3 slice C): box the raw long on the stack into a fresh
     * {@code Con.W1} result. The info edge mirrors the legacy path exactly:
     * the input box's own info when the input materialized, the input
     * constructor's descriptor when a same-box input forwarded from a payload
     * local (the descriptor is bit-identically what {@link #con} would have
     * stored, since skipped allocation charges nothing), and the {@code I#}
     * descriptor for the int-returning family. Allocation charges mirror the
     * eager intrinsic per family.
     */
    void emitWordBitBox(WordBitPrep prep, WordBitLong raw)
        throws Codegen.Failure {
      ClassDesc w1 = Codegen.shapeClass(Con.shape(1, 0));
      Codegen.Local r = tmp(Rep.INT);
      storeLocal(r);
      m.cb.new_(w1);
      m.cb.dup();
      if (prep.sameBox() >= 0) {
        if (raw.info() != null) {
          loadLocal(raw.info());
        } else {
          if (raw.fwd() == null) {
            throw new Codegen.Failure("pure worker: word-bit info unavailable");
          }
          int ci = ctx.consIndex(raw.fwd().conKey());
          m.cb.aload(0);
          m.cb.getfield(ctx.thisClass(), "cons", Codegen.CD_INFO_ARR);
          EmitterSupport.pushInt(m.cb, ci);
          m.cb.aaload();
        }
      } else {
        int ci = ctx.consIndex(prep.iKey());
        m.cb.aload(0);
        m.cb.getfield(ctx.thisClass(), "cons", Codegen.CD_INFO_ARR);
        EmitterSupport.pushInt(m.cb, ci);
        m.cb.aaload();
      }
      loadLocal(r);
      m.cb.invokespecial(w1, "<init>", MT_CON_W1_FIXUP);
      charge(prep.sameBox() >= 0 ? List.of(Rep.WORD) : List.of(Rep.INT));
    }

    /** W20-4: guard-channel abort block: set the flag, return a dummy value. */
    void emitGuardAbort() {
      loadLocal(guardFlag);
      EmitterSupport.pushInt(m.cb, 0);
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.iastore();
      if (multiOut != null) {
        // W23: a guarded carrier worker returns null (same contract as
        // the recursive abort path above).
        m.cb.aconst_null();
        m.cb.areturn();
        return;
      }
      if (guardWordResult) {
        m.cb.lconst_0();
        m.cb.lreturn();
      } else {
        m.cb.aconst_null();
        m.cb.areturn();
      }
    }

    /**
     * W254-05: {@code reallyUnsafePtrEquality#} emission. Both operands ride
     * reference locals and load raw (no WHNF peek, no unwrap: STG tests raw
     * closure identity, so thunks compare by reference and are never
     * entered). {@code if_acmpeq} pushes {@code 1L} for identical references
     * and {@code 0L} otherwise, joining with the same {@code lconst}
     * tail as {@link #cmpBranch} (the admission gate above proved two
     * reference args and one {@code INT} result, so no lane re-checks).
     */
    void ptrEq(OpE op) throws Codegen.Failure {
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      Label isTrue = m.cb.newLabel();
      Label end = m.cb.newLabel();
      m.cb.if_acmpeq(isTrue);
      m.cb.lconst_0();
      m.cb.goto_(end);
      m.cb.labelBinding(isTrue);
      m.cb.lconst_1();
      m.cb.labelBinding(end);
    }

    /**
     * W258-05: {@code reallyUnsafePtrEqualityUpToTag#} emission.
     * Routes through {@link ClosurePtrOps#reallyUnsafePtrEqualityUpToTag}
     * (which delegates to the same reference-identity verdict the
     * {@code if_acmpeq} leg above inlines: the JVM has no GC tag bits,
     * so masking is the identity). The gate proved two reference args
     * and one {@code INT} result; the int answer widens to the long
     * lane. Never enters, never forces, never mutates.
     */
    void ptrEqUpToTag(OpE op) throws Codegen.Failure {
      if (op.args() == null || op.args().size() != 2
          || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT))) {
        throw refuseDetail("bad ptr equality", "reallyUnsafePtrEqualityUpToTag#");
      }
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      m.cb.invokestatic(CD_CLOSUREPTR, "reallyUnsafePtrEqualityUpToTag", MT_PTR_EQ_UPTOTAG);
      m.cb.i2l();
    }

    /**
     * W258-05: {@code aToWord#} emission. Routes through {@link
     * ClosurePtrOps#aToWord} (deterministic process-stable identity
     * word, never {@code 0}; the input is never entered). The gate
     * proved one reference arg and one {@code WORD} result, so the
     * long answer rides the lane directly. A non-closure carrier
     * throws the RTS {@code REFUSED} loudly (fail-closed, mirroring
     * the eager link refusal).
     */
    void ptrWord(OpE op) throws Codegen.Failure {
      if (op.args() == null || op.args().size() != 1
          || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.WORD))) {
        throw refuseDetail("bad ptr word", "aToWord#");
      }
      loadArg(op.args().get(0));
      m.cb.invokestatic(CD_CLOSUREPTR, "aToWord", MT_PTR_WORD);
    }

    void cmpBranch(String name) throws Codegen.Failure {
      Label isTrue = m.cb.newLabel();
      Label end = m.cb.newLabel();
      switch (name) {
        // W19-1: FP names (double ## and float) branch the
        // dcmpl/dcmpg/fcmpl/fcmpg int via the single FloatLaneLowering
        // polarity table, matching the bit-lane families.
        case "==##", "/=##", "<##", "<=##", ">##", ">=##",
            "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#" ->
            FloatLaneLowering.emitFpCmpBranch(name, m.cb, isTrue);
        case "==#", "eqInt64#", "eqWord64#", "eqChar#", "eqWord#",
            "eqInt8#", "eqInt16#", "eqInt32#", "eqWord8#", "eqWord16#", "eqWord32#" ->
            m.cb.ifeq(isTrue);
        case "/=#", "neInt64#", "neWord64#", "neChar#", "neWord#",
            "neInt8#", "neInt16#", "neInt32#", "neWord8#", "neWord16#", "neWord32#" ->
            m.cb.ifne(isTrue);
        case "<#", "ltInt64#", "ltWord64#", "ltChar#", "ltWord#",
            "ltInt8#", "ltInt16#", "ltInt32#", "ltWord8#", "ltWord16#", "ltWord32#" ->
            m.cb.iflt(isTrue);
        case "<=#", "leInt64#", "leWord64#", "leChar#", "leWord#",
            "leInt8#", "leInt16#", "leInt32#", "leWord8#", "leWord16#", "leWord32#" ->
            m.cb.ifle(isTrue);
        case ">#", "gtInt64#", "gtWord64#", "gtChar#", "gtWord#",
            "gtInt8#", "gtInt16#", "gtInt32#", "gtWord8#", "gtWord16#", "gtWord32#" ->
            m.cb.ifgt(isTrue);
        case ">=#", "geInt64#", "geWord64#", "geChar#", "geWord#",
            "geInt8#", "geInt16#", "geInt32#", "geWord8#", "geWord16#", "geWord32#" ->
            m.cb.ifge(isTrue);
        default -> throw refuseDetail("bad comparison", name);
      }
      // Canonical comparison-tail constants (Wave 43 slice 22): the
      // single-byte lconst_0/lconst_1 push the identical 0L/1L with no
      // constant-pool entry, matching the reference EmitterSupport.compare
      // tail bit-for-bit on every comparison lane (no lane, name, or
      // workload constant participates).
      m.cb.lconst_0();
      m.cb.goto_(end);
      m.cb.labelBinding(isTrue);
      m.cb.lconst_1();
      m.cb.labelBinding(end);
    }

    /** Bind {@code key}, run the body, and restore any shadowed binding. */

    void scoped(String key, Codegen.Local l, Body body) throws Codegen.Failure {
      Codegen.Local prev = env.put(key, l);
      try {
        body.run();
      } finally {
        if (prev == null) {
          env.remove(key);
        } else {
          env.put(key, prev);
        }
      }
    }

    interface Body {
      void run() throws Codegen.Failure;
    }

    /**
     * W34AE (slot3 slice C): a forwardable single-field box payload, or null
     * when the box must materialize normally. Forwardable means: exactly one
     * constructor argument over a single non-void unboxed (non-FP) field, a
     * payload argument that loads as a raw long today (a literal, or a
     * variable whose current local carries a non-float word lane), an
     * argument that names no sibling bind of the same let group (no
     * transitive box/value confusion), and no escaping use anywhere in the
     * later sibling right-hand sides or the body (every remaining mention is
     * the single lifted actual of a saturated word-bit call site, which
     * loads the payload local instead of the box). Any gate missed returns
     * null and the caller materializes the box exactly as before.
     */
    FwdBox tryForwardPayload(LetE l, int idx, Bind b, ConRhs cr) {
      if (cr.args() == null || cr.args().size() != 1) {
        return null;
      }
      List<Rep> fields;
      try {
        fields = ctx.conFields(cr.con().key());
      } catch (Codegen.Failure e) {
        return null;
      }
      if (fields == null || fields.size() != 1 || fields.get(0) == null
          || fields.get(0).isVoid() || fields.get(0).isRef()
          || isFloatKind(fields.get(0).kind())) {
        return null;
      }
      Arg payload = cr.args().get(0);
      if (payload instanceof LitArg la) {
        String kind = la.lit() == null ? null : la.lit().kind();
        if ("double".equals(kind) || "float".equals(kind)) {
          return null;
        }
      } else if (payload instanceof VarArg va) {
        if (va.id() == null) {
          return null;
        }
        for (Bind sib : l.binds()) {
          if (sib.binder().id().key().equals(va.id().key())) {
            return null;
          }
        }
        Codegen.Local src = env.get(va.id().key());
        if (src == null) {
          return null;
        }
        Rep lane = lanes.get(src);
        if (lane == null) {
          if (src.ref()) {
            return null;
          }
        } else if (lane.isVoid() || lane.isRef() || isFloatKind(lane.kind())) {
          return null;
        }
      } else {
        return null;
      }
      String key = b.binder().id().key();
      // Later siblings evaluate in order: a use in Bj's right-hand side
      // sees this binding, while a later rebinding of the same key shadows
      // it for everything after (including the body).
      boolean sh = false;
      for (int j = idx + 1; j < l.binds().size(); j++) {
        Bind bj = l.binds().get(j);
        if (!sh && rhsEscapes(bj.rhs(), key)) {
          return null;
        }
        if (bj.binder().id().key().equals(key)) {
          sh = true;
        }
      }
      if (!sh && boxUseEscapes(l.body(), key)) {
        return null;
      }
      return new FwdBox(cr.con().key(), null, fields.get(0));
    }

    void let(LetE l, boolean tail) throws Codegen.Failure {
      if (l.rec()) {
        throw new Codegen.Failure("pure worker: recursive let");
      }
      List<String> keys = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      List<String> fwdKeys = new ArrayList<>();
      List<FwdBox> fwdPrevs = new ArrayList<>();
      for (int i = 0; i < l.binds().size(); i++) {
        var b = l.binds().get(i);
        if (!(b.rhs() instanceof ConRhs cr)) {
          throw new Codegen.Failure("pure worker: non-constructor let");
        }
        if (b.binder().reps() == null || b.binder().reps().size() != 1
            || b.binder().reps().get(0).isVoid()) {
          throw new Codegen.Failure("pure worker: bad let binder");
        }
        // W34AE (slot3 slice C): a non-escaping single-field box never
        // materializes: its payload long stores straight into a raw local
        // and every word-bit consumer loads it instead of the box (see
        // above). Any escaping use (or any gate surprise) materializes the
        // box exactly as before.
        FwdBox fwd = tryForwardPayload(l, i, b, cr);
        if (fwd == null) {
          con(cr.con().key(), cr.args());
          Codegen.Local t = tmp(b.binder().reps().get(0));
          storeLocal(t);
          keys.add(b.binder().id().key());
          prevs.add(env.put(b.binder().id().key(), t));
          continue;
        }
        loadArg(cr.args().get(0));
        Codegen.Local p = tmp(fwd.lane());
        storeLocal(p);
        keys.add(b.binder().id().key());
        prevs.add(env.put(b.binder().id().key(), p));
        fwdKeys.add(b.binder().id().key());
        fwdPrevs.add(fwdBoxes.put(b.binder().id().key(),
            new FwdBox(fwd.conKey(), p, fwd.lane())));
      }
      try {
        if (tail) {
          tail(l.body());
        } else {
          value(l.body());
        }
      } finally {
        for (int i = 0; i < keys.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(keys.get(i));
          } else {
            env.put(keys.get(i), prevs.get(i));
          }
        }
        for (int i = 0; i < fwdKeys.size(); i++) {
          if (fwdPrevs.get(i) == null) {
            fwdBoxes.remove(fwdKeys.get(i));
          } else {
            fwdBoxes.put(fwdKeys.get(i), fwdPrevs.get(i));
          }
        }
      }
    }

    void kase(CaseE c, boolean tail) throws Codegen.Failure {
      // W31: the strip-mined tile re-emits the recognized counted loop
      // with the exit arm rerouted to the scalar head (the iteration state
      // is unchanged, so the scalar re-evaluation runs the exit exactly)
      // and self backedges joining the tile continuation.
      if (inTile && tilePlan != null && c == tilePlan.topCase()) {
        if (!tail) {
          throw new Codegen.Failure("pure worker: tile case in value position");
        }
        emitTileTopCase(c, tilePlan);
        return;
      }
      // W20-4: a multi unboxed-tuple case over an admitted two-result carry
      // primop binds both results to locals and lowers the body (the eager
      // path's bindAndDispatch multi arm binds the same way).
      if (c.scrut() instanceof OpE mop
          && "primop".equals(mop.op().k())
          && MULTI_OPS.containsKey(mop.op().name())) {
        multiCase(c, mop, tail);
        return;
      }
      // W259-02: a void multi case over an admitted void foreign leg
      // (freeHaskellFunPtr, __hscore_set_errno; W261/W263 also the
      // setIOManagerControlFd / setTimerManagerControlFd /
      // setIOManagerWakeupFd fd setters) runs the effect once, then
      // lowers the (##) arm body. Scan admitted the exact shape via
      // voidForeignKind; emitVoidForeignEffect re-validates fail-closed.
      if (c.scrut() instanceof OpE fop
          && "foreign".equals(fop.op().k())
          && (Admission.FREE_HASKELL_FUN_PTR_LABEL.equals(fop.op().name())
              || Admission.FD_SET_ERRNO_LABEL.equals(fop.op().name())
              || Admission.IO_MANAGER_CONTROL_FD_LABEL.equals(fop.op().name())
              || Admission.TIMER_MANAGER_CONTROL_FD_LABEL.equals(fop.op().name())
              || Admission.IO_MANAGER_WAKEUP_FD_LABEL.equals(fop.op().name()))) {
        voidForeignMulti(c, fop, tail);
        return;
      }
      Rep scrutRep = c.altType() == null ? null : c.altType().rep();
      if (scrutRep == null) {
        // W34AE (slot3 slice C): alg/poly cases carry no declared rep (see
        // the Scan derivation above); route by alternative kind exactly like
        // the eager Codegen dispatch on alt_type.t(). Admission already
        // proved the scrutinee evaluates to a lifted value with
        // constructor-exact alternatives, so the data path is sound; any
        // other tagless shape still fails closed.
        String t = c.altType() == null ? null : c.altType().t();
        if ("alg".equals(t) || "poly".equals(t)) {
          dataCase(c, tail);
          return;
        }
        throw new Codegen.Failure("pure worker: bad case scrutinee type");
      }
      if (scrutRep.isVoid()) {
        throw new Codegen.Failure("pure worker: bad case scrutinee type");
      }
      if (!scrutRep.isRef()) {
        wordCase(c, tail);
        return;
      }
      dataCase(c, tail);
    }

    /**
     * W20-4: lower a {@code multi} case over an admitted two-result carry
     * primop. Both args are materialized once, the emitter stores both
     * results to scratch locals with the exact eager formulas ({@code
     * IntFamily.signedOverflow} for {@code addIntC#}/{@code subIntC#}, the
     * unsigned carry/borrow test for {@code plusWord2#}/{@code subWordC#},
     * {@code Math.unsignedMultiplyHigh} plus the truncated product for
     * {@code timesWord2#}), both alternative binders are scoped, and the
     * body lowers in value or tail position.
     */
    void multiCase(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      MultiDef md = MULTI_OPS.get(op.op().name());
      if (md == null) {
        throw refuseDetail("bad multi primop", op.op().name());
      }
      if (c.altType() == null || !"multi".equals(c.altType().t())
          || c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("pure worker: bad multi case shape");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.binders() == null || a.binders().size() != 2) {
        throw new Codegen.Failure("pure worker: bad multi alternative");
      }
      if (op.args() == null || op.args().size() != 2
          || op.resultReps() == null || op.resultReps().size() != 2) {
        throw new Codegen.Failure("pure worker: bad multi scrutinee arity");
      }
      Codegen.Local x = m.alloc(false);
      Codegen.Local y = m.alloc(false);
      loadArg(op.args().get(0));
      storeLocal(x);
      loadArg(op.args().get(1));
      storeLocal(y);
      Codegen.Local r0 = m.alloc(false);
      Codegen.Local r1 = m.alloc(false);
      emitMultiBody(op.op().name(), x, y, r0, r1);
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      try {
        for (int i = 0; i < 2; i++) {
          List<Rep> breps = a.binders().get(i).reps();
          Rep.Kind want = i == 0 ? md.out0() : md.out1();
          if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
              || breps.get(0).isRef() || breps.get(0).kind() != want) {
            throw new Codegen.Failure("pure worker: bad multi field binder");
          }
          Codegen.Local l = m.alloc(false);
          if (i == 0) {
            loadLocal(r0);
          } else {
            loadLocal(r1);
          }
          storeLocal(l);
          added.add(a.binders().get(i).id().key());
          prevs.add(env.put(a.binders().get(i).id().key(), l));
        }
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * W20-4: two-result carry/overflow body with results in {@code r0} (first
     * result) and {@code r1} (second result), mirroring the eager family
     * emitters exactly: signed overflow via the double-xor test ({@code
     * IntFamily.signedOverflow}), unsigned carry/borrow via {@code
     * Long.compareUnsigned} ({@code WordArithmeticFamily.carryOp}; note
     * {@code plusWord2#} stores the sum second and the carry first), and the
     * unsigned wide multiply via {@code Math.unsignedMultiplyHigh} plus the
     * truncated product.
     */
    void emitMultiBody(String name, Codegen.Local x, Codegen.Local y, Codegen.Local r0,
        Codegen.Local r1) throws Codegen.Failure {
      switch (name) {
        case "addIntC#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.ladd();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.lxor();
          m.cb.ldc(-1L);
          m.cb.lxor();
          loadLocal(x);
          loadLocal(r0);
          m.cb.lxor();
          m.cb.land();
          m.cb.bipush(63);
          m.cb.lushr();
          storeLocal(r1);
        }
        case "subIntC#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.lsub();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.lxor();
          loadLocal(x);
          loadLocal(r0);
          m.cb.lxor();
          m.cb.land();
          m.cb.bipush(63);
          m.cb.lushr();
          storeLocal(r1);
        }
        case "plusWord2#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.ladd();
          storeLocal(r1);
          loadLocal(r1);
          loadLocal(x);
          m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
          Label one = m.cb.newLabel();
          Label done = m.cb.newLabel();
          m.cb.iflt(one);
          m.cb.lconst_0();
          m.cb.goto_(done);
          m.cb.labelBinding(one);
          m.cb.lconst_1();
          m.cb.labelBinding(done);
          storeLocal(r0);
        }
        case "addWordC#" -> {
          // w286-e02: (# low sum, carry-out #); carry iff the truncated
          // sum wrapped below its first addend (WordArithmeticFamily.
          // carryOp(false, 0, 1)), mirroring the plusWord2# arm below
          // with the result order unswapped.
          loadLocal(x);
          loadLocal(y);
          m.cb.ladd();
          storeLocal(r0);
          loadLocal(r0);
          loadLocal(x);
          m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
          Label one = m.cb.newLabel();
          Label done = m.cb.newLabel();
          m.cb.iflt(one);
          m.cb.lconst_0();
          m.cb.goto_(done);
          m.cb.labelBinding(one);
          m.cb.lconst_1();
          m.cb.labelBinding(done);
          storeLocal(r1);
        }
        case "subWordC#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.lsub();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
          Label one = m.cb.newLabel();
          Label done = m.cb.newLabel();
          m.cb.iflt(one);
          m.cb.lconst_0();
          m.cb.goto_(done);
          m.cb.labelBinding(one);
          m.cb.lconst_1();
          m.cb.labelBinding(done);
          storeLocal(r1);
        }
        case "timesWord2#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.invokestatic(CD_MATH, "unsignedMultiplyHigh", EmitterSupport.JJ_J);
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.lmul();
          storeLocal(r1);
        }
        case "quotRemInt#" -> {
          // w291-e08: one signed division plus the exact remainder identity
          // r = x - q*y (IntFamily.truncQuotRem discipline), results in two
          // long locals (no boxed pair). Divisor zero and the MIN_VALUE/-1
          // overflow row bail to the guard abort block, where the eager
          // path raises exactly; a Java ArithmeticException never escapes
          // the worker.
          if (guardAbort == null) {
            throw refuseDetail("quotRem needs an abort channel:", name);
          }
          // w296-e01: one product test replaces the two always-taken
          // compares above. y*(y+1) is 0 mod 2^64 iff y is 0 or -1:
          // exactly one factor is odd, so the 2-adic valuation of the
          // product is that of the even factor, which reaches 64 only
          // for 0/-1. The common (nonzero-product) path pays one lcmp;
          // the rare branch below re-checks the exact original rows.
          loadLocal(y);
          loadLocal(y);
          m.cb.lconst_1();
          m.cb.ladd();
          m.cb.lmul();
          m.cb.lconst_0();
          m.cb.lcmp();
          Label ok = m.cb.newLabel();
          m.cb.ifne(ok);
          bounceUsed = true;
          if (inTile) {
            tileAbortTaken = true;
          }
          loadLocal(y);
          m.cb.lconst_0();
          m.cb.lcmp();
          m.cb.ifeq(guardAbort);
          loadLocal(x);
          m.cb.ldc(Long.MIN_VALUE);
          m.cb.lcmp();
          m.cb.ifne(ok);
          m.cb.goto_(guardAbort);
          m.cb.labelBinding(ok);
          loadLocal(x);
          loadLocal(y);
          m.cb.ldiv();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(r0);
          loadLocal(y);
          m.cb.lmul();
          m.cb.lsub();
          storeLocal(r1);
        }
        case "quotRemWord#" -> {
          // w291-e08: one unsigned division (Long.divideUnsigned) plus
          // r = x - q*y; q*y <= x unsigned so the truncated product is
          // exact. Divisor zero bails like the signed arm above.
          if (guardAbort == null) {
            throw refuseDetail("quotRem needs an abort channel:", name);
          }
          loadLocal(y);
          m.cb.lconst_0();
          m.cb.lcmp();
          bounceUsed = true;
          m.cb.ifeq(guardAbort);
          if (inTile) {
            tileAbortTaken = true;
          }
          // w296-e01: signed fast path when both canonical lanes are
          // non-negative (signed == unsigned there); the library call
          // stays exact on the slow label for top-bit-set operands.
          Label slow = m.cb.newLabel();
          Label haveQ = m.cb.newLabel();
          loadLocal(y);
          m.cb.lconst_0();
          m.cb.lcmp();
          m.cb.iflt(slow);
          loadLocal(x);
          m.cb.lconst_0();
          m.cb.lcmp();
          m.cb.iflt(slow);
          loadLocal(x);
          loadLocal(y);
          m.cb.ldiv();
          m.cb.goto_(haveQ);
          m.cb.labelBinding(slow);
          loadLocal(x);
          loadLocal(y);
          m.cb.invokestatic(CD_JLONG, "divideUnsigned", EmitterSupport.JJ_J);
          m.cb.labelBinding(haveQ);
          storeLocal(r0);
          loadLocal(x);
          loadLocal(r0);
          loadLocal(y);
          m.cb.lmul();
          m.cb.lsub();
          storeLocal(r1);
        }
        // w293-e05: narrow quotRem pairs share one emission helper.
        case "quotRemInt8#" -> emitNarrowQuotRemBody(8, true, x, y, r0, r1, name);
        case "quotRemInt16#" -> emitNarrowQuotRemBody(16, true, x, y, r0, r1, name);
        case "quotRemInt32#" -> emitNarrowQuotRemBody(32, true, x, y, r0, r1, name);
        case "quotRemWord8#" -> emitNarrowQuotRemBody(8, false, x, y, r0, r1, name);
        case "quotRemWord16#" -> emitNarrowQuotRemBody(16, false, x, y, r0, r1, name);
        case "quotRemWord32#" -> emitNarrowQuotRemBody(32, false, x, y, r0, r1, name);
        default -> throw refuseDetail("bad multi primop", name);
      }
    }

    /**
     * w293-e05: narrow simultaneous quotRem, mirroring {@code SizedFamily}
     * bit-for-bit: one signed {@code ldiv} on the canonical lanes (signed
     * lanes sign-extended, word lanes zero-extended non-negative, so the
     * signed divide is exact for both), quotient narrowed to width, then
     * {@code r = x - q*y} narrowed. The narrowed quotient is congruent to
     * the true quotient mod 2^bits, so the identity remainder is exact
     * after narrowing. Unlike wide {@code quotRemInt#}, the narrow eager
     * emitter wraps {@code MIN/-1} through the same narrowing instead of
     * raising, so no overflow bail is emitted (eliding it is sound, not
     * an unsound overflow elision); the zero divisor still bails to the
     * guard abort block so the eager path raises exactly and no Java
     * {@code ArithmeticException} escapes the worker.
     */
    void emitNarrowQuotRemBody(int bits, boolean signed, Codegen.Local x, Codegen.Local y,
        Codegen.Local r0, Codegen.Local r1, String name) throws Codegen.Failure {
      if (guardAbort == null) {
        throw refuseDetail("quotRem needs an abort channel:", name);
      }
      loadLocal(y);
      m.cb.lconst_0();
      m.cb.lcmp();
      bounceUsed = true;
      m.cb.ifeq(guardAbort);
      if (inTile) {
        tileAbortTaken = true;
      }
      loadLocal(x);
      loadLocal(y);
      m.cb.ldiv();
      EmitterSupport.narrow(m.cb, bits, signed);
      storeLocal(r0);
      loadLocal(x);
      loadLocal(r0);
      loadLocal(y);
      m.cb.lmul();
      m.cb.lsub();
      EmitterSupport.narrow(m.cb, bits, signed);
      storeLocal(r1);
    }

    // ------------------------------------------------- W23 multi emission

    /**
     * W23: invoke a same-module multi worker and leave its carrier (or the
     * null bounce) on the stack. Recursive targets take {@code depth - 1}
     * plus the shared abort cell (a fresh depth budget and {@code int[2]}
     * cell for leaf callers, exactly the root-callsite protocol); guarded
     * leaves take the shared cell inside recursive workers and a fresh
     * {@code int[1]} cell inside leaves. Returns a fresh abort cell the
     * caller must check, or null when no fresh cell was allocated.
     */
    Codegen.Local invokeUnboxed(App app, UnboxedTarget t) throws Codegen.Failure {
      List<Arg> payload = payloadArgs(app);
      if (payload.size() != t.params().size()) {
        throw new Codegen.Failure("pure worker: multi call arity mismatch");
      }
      if (rec != null) {
        // W34E: multi workers never open spines: always charge singly and end
        // any spine a nested single-lane case may have opened (conservative:
        // later sites charge singly, keeping the total exact).
        fuelQuantum(1);
        fuelDebt = 0;
      }
      // The depth guard must run with an empty operand stack: every abort
      // edge merges at the shared bounce block, so a guard fired above
      // pushed call arguments would poison the merge (verifier stack
      // mismatch). Check first, push the invoke arguments after.
      if (t.recursive() && rec != null) {
        depthCheck();
      }
      // W23: clear any stale bounce status (the Codegen $unboxed caller
      // protocol): a null return with zero status is a retryable pure
      // bounce; a nonzero status stored by the callee propagates outward.
      m.cb.aload(1);
      EmitterSupport.pushInt(m.cb, 0);
      m.cb.putfield(CD_FIBER, "unboxedStatus", CD_int);
      m.cb.aload(0);
      m.cb.aload(1);
      for (Arg a : payload) {
        loadArg(a);
      }
      Codegen.Local freshAbort = null;
      if (t.recursive()) {
        if (rec != null) {
          m.cb.iload(rec.depth().slot());
          EmitterSupport.pushInt(m.cb, 1);
          m.cb.isub();
          loadLocal(rec.flag());
        } else {
          // A leaf calling a recursive member: fabricate the root
          // protocol. Sound: the leaf is acyclic, so every leaf-to-member
          // edge strictly descends the SCC reachability order (a member
          // that could reach back would put the leaf on a cycle) and Java
          // nesting stays bounded.
          // B3: bipush is the same two bytes as ldc with one fewer pool entry.
          EmitterSupport.pushInt(m.cb, MAX_PURE_DEPTH);
          EmitterSupport.pushInt(m.cb, 2);
          m.cb.newarray(java.lang.classfile.TypeKind.INT);
          m.cb.dup();
          freshAbort = m.alloc(true);
          storeLocal(freshAbort);
        }
      } else if (t.needsAbort()) {
        if (rec != null) {
          loadLocal(rec.flag());
        } else {
          EmitterSupport.pushInt(m.cb, 1);
          m.cb.newarray(java.lang.classfile.TypeKind.INT);
        }
      }
      String name = "b" + t.label() + (t.recursive() ? "$pureRec" : "$unboxed");
      java.lang.constant.MethodTypeDesc mt = t.recursive()
          ? Codegen.pureRecCarrierMt(t.params(), t.lanes())
          : Codegen.unboxedMt(t.params(), t.lanes(), t.needsAbort());
      m.cb.invokevirtual(ctx.thisClass(), name, mt);
      return freshAbort;
    }

    /**
     * W23: after a multi invoke: a null carrier unwinds to the bounce
     * target at once (every abort funnels through null, so no flag check
     * is needed on the way out); a bounded sibling abort also sets the
     * shared flag, which propagates here for recursive callers; a fresh
     * leaf-allocated cell is checked directly.
     */
    void postInvokeUnboxed(UnboxedTarget t, Codegen.Local freshAbort) {
      bounceCheck();
      if (t.recursive() && rec != null) {
        flagPropagate(Rep.LIFTED);
      }
      if (freshAbort != null) {
        loadLocal(freshAbort);
        EmitterSupport.pushInt(m.cb, 0);
        m.cb.iaload();
        bounceUsed = true;
        m.cb.ifne(bounceLab);
      }
      if (t.needsAbort() && !t.recursive() && rec != null) {
        flagPropagate(Rep.LIFTED);
      }
    }

    /**
     * W23: after an invoke leaving a carrier (or the null bounce) on the
     * stack: fall through with the carrier, or discard it and jump to the
     * bounce target.
     */
    void bounceCheck() {
      Label ok = m.cb.newLabel();
      m.cb.dup();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      bounceUsed = true;
      m.cb.goto_(bounceLab);
      m.cb.labelBinding(ok);
    }

    /**
     * W23: a bare single-lane call nested in a multi-result leaf (a
     * scrutinee helper). Only {@code $pure} leaves resolve here (a leaf
     * owns no depth/abort linkage for anything else); the admission gate
     * ({@code nestedSingleOk} with {@code allowRec=false}) allows exactly
     * these, so anything else fails loudly. A guarded callee takes a fresh
     * {@code int[1]} cell whose flag unwinds to the worker's own bounce
     * target (its dummy value is unread: the null check below subsumes the
     * abort either way, but a zero divisor must still set the outer cell
     * when the worker itself is guarded).
     */
    void callLeafValue(App app) throws Codegen.Failure {
      RecTarget t = ctx.recTarget(app.fun().key());
      if (t == null || t.recursive()) {
        throw refuseDetail("callee has no $pure leaf worker:", app.fun());
      }
      List<Arg> payload = payloadArgs(app);
      if (payload.size() != t.params().size()) {
        throw new Codegen.Failure("pure worker: leaf call arity mismatch");
      }
      m.cb.aload(0);
      m.cb.aload(1);
      for (Arg a : payload) {
        loadArg(a);
      }
      Codegen.Local cell = null;
      if (t.needsAbort()) {
        EmitterSupport.pushInt(m.cb, 1);
        m.cb.newarray(java.lang.classfile.TypeKind.INT);
        m.cb.dup();
        cell = m.alloc(true);
        storeLocal(cell);
      }
      m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pure",
          Codegen.pureMt(t.params(), t.resultRep(), t.needsAbort()));
      if (cell != null) {
        loadLocal(cell);
        EmitterSupport.pushInt(m.cb, 0);
        m.cb.iaload();
        bounceUsed = true;
        m.cb.ifne(bounceLab);
      }
    }

    /**
     * W23: lower a multi-result body in tail position: every arm constructs
     * its carrier and returns it, so no join block is needed (each arm is
     * unreachable past its {@code areturn}; the end label is still bound
     * for label-table well-formedness, mirroring the single-lane joins).
     */
    void multiTail(Expr e, List<Rep> lanes) throws Codegen.Failure {
      if (e instanceof TickE t) {
        multiTail(t.body(), lanes);
        return;
      }
      if (e instanceof LetE l) {
        multiLet(l, lanes);
        return;
      }
      if (e instanceof ConE c) {
        multiTuple(c, lanes);
        return;
      }
      if (e instanceof CaseE c) {
        multiKase(c, lanes);
        return;
      }
      if (e instanceof App app) {
        multiCallTail(app, lanes);
        return;
      }
      throw new Codegen.Failure("pure worker: unsupported multi tail expression");
    }

    /**
     * W23: a non-recursive constructor binding in a multi body (mirrors
     * {@link #let}, generalized to a multi tail).
     */
    void multiLet(LetE l, List<Rep> lanes) throws Codegen.Failure {
      if (l.rec()) {
        throw new Codegen.Failure("pure worker: recursive let");
      }
      List<String> keys = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      for (var b : l.binds()) {
        if (!(b.rhs() instanceof ConRhs cr)) {
          throw new Codegen.Failure("pure worker: non-constructor let");
        }
        con(cr.con().key(), cr.args());
        if (b.binder().reps() == null || b.binder().reps().size() != 1
            || b.binder().reps().get(0).isVoid()) {
          throw new Codegen.Failure("pure worker: bad let binder");
        }
        Codegen.Local t = tmp(b.binder().reps().get(0));
        storeLocal(t);
        keys.add(b.binder().id().key());
        prevs.add(env.put(b.binder().id().key(), t));
      }
      try {
        multiTail(l.body(), lanes);
      } finally {
        for (int i = 0; i < keys.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(keys.get(i));
          } else {
            env.put(keys.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * W23: tail call to a same-module multi worker: the callee's carrier
     * (or its null bounce, propagated) is this worker's return. A self
     * call shuffles the atom actuals into the formals in parallel and
     * loops back to the method header in constant Java stack (no depth is
     * consumed, exactly like the single-lane loop-back; fuel still ticks).
     */
    void multiCallTail(App app, List<Rep> lanes) throws Codegen.Failure {
      if (app.args().isEmpty() && env.get(app.fun().key()) != null) {
        throw new Codegen.Failure("pure worker: tuple local in tail position");
      }
      UnboxedTarget t = ctx.unboxedTarget(app.fun().key());
      if (t == null) {
        throw refuseDetail("callee has no $unboxed worker:", app.fun());
      }
      if (rec != null && app.fun().key().equals(rec.selfKey())) {
        if (!t.recursive()) {
          throw new Codegen.Failure("pure worker: self tail needs $pureRec linkage");
        }
        List<Arg> payload = payloadArgs(app);
        if (payload.size() != rec.formals().size()) {
          throw new Codegen.Failure("pure worker: self-tail arity mismatch");
        }
        // Parallel-assignment order: snapshot every source first, then
        // write back (no invariant elision: always correct, and self-tail
        // multi loops are cold next to the register fast path).
        List<Codegen.Local> tmps = new ArrayList<>();
        for (int i = 0; i < payload.size(); i++) {
          Codegen.Local tmp = tmp(rec.formalReps().get(i));
          loadArg(payload.get(i));
          storeLocal(tmp);
          tmps.add(tmp);
        }
        // W34E: multi loop-backs always charge singly (see invokeUnboxed).
        fuelQuantum(1);
        fuelDebt = 0;
        for (int i = 0; i < tmps.size(); i++) {
          loadLocal(tmps.get(i));
          storeLocal(rec.formals().get(i));
        }
        m.cb.goto_(loopHead);
        return;
      }
      Codegen.Local freshAbort = invokeUnboxed(app, t);
      postInvokeUnboxed(t, freshAbort);
      m.cb.areturn();
    }

    /**
     * W23: case dispatch in a multi tail. Multi scrutinees (admitted carry
     * primops, multi-admitted calls) bind their lanes and lower the body;
     * anything else is a single-lane scrutinee lowered through {@code
     * value} (nested calls resolve through {@code callLeafValue} /
     * {@code callValue} exactly like the single-lane paths) and dispatched
     * by lane kind.
     */
    void multiKase(CaseE c, List<Rep> lanes) throws Codegen.Failure {
      if (c.scrut() instanceof OpE mop
          && "primop".equals(mop.op().k())
          && MULTI_OPS.containsKey(mop.op().name())) {
        multiCaseMulti(c, mop, lanes);
        return;
      }
      // W259-02: a void foreign multi nested in a $unboxed body runs the
      // effect once, then the (##) arm body carries the multi result
      // (W261/W263 fd setters included; see the kase dispatch above).
      if (c.scrut() instanceof OpE fop
          && "foreign".equals(fop.op().k())
          && (Admission.FREE_HASKELL_FUN_PTR_LABEL.equals(fop.op().name())
              || Admission.FD_SET_ERRNO_LABEL.equals(fop.op().name())
              || Admission.IO_MANAGER_CONTROL_FD_LABEL.equals(fop.op().name())
              || Admission.TIMER_MANAGER_CONTROL_FD_LABEL.equals(fop.op().name())
              || Admission.IO_MANAGER_WAKEUP_FD_LABEL.equals(fop.op().name()))) {
        voidForeignMultiInMulti(c, fop, lanes);
        return;
      }
      if (c.scrut() instanceof App sapp) {
        UnboxedTarget t = ctx.unboxedTarget(sapp.fun().key());
        if (t != null) {
          multiCaseApp(c, sapp, t, lanes);
          return;
        }
      }
      Rep scrutRep = c.altType() == null ? null : c.altType().rep();
      if (scrutRep == null || scrutRep.isVoid()) {
        throw new Codegen.Failure("pure worker: bad case scrutinee type");
      }
      if (!scrutRep.isRef()) {
        multiWordCase(c, lanes);
        return;
      }
      multiDataCase(c, lanes);
    }

    /**
     * W23: a multi case over an admitted two-result carry primop (mirrors
     * {@link #multiCase}, generalized to a multi tail).
     */
    void multiCaseMulti(CaseE c, OpE op, List<Rep> lanes) throws Codegen.Failure {
      MultiDef md = MULTI_OPS.get(op.op().name());
      if (md == null) {
        throw refuseDetail("bad multi primop", op.op().name());
      }
      if (c.altType() == null || !"multi".equals(c.altType().t())
          || c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("pure worker: bad multi case shape");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.binders() == null || a.binders().size() != 2) {
        throw new Codegen.Failure("pure worker: bad multi alternative");
      }
      if (op.args() == null || op.args().size() != 2
          || op.resultReps() == null || op.resultReps().size() != 2) {
        throw new Codegen.Failure("pure worker: bad multi scrutinee arity");
      }
      Codegen.Local x = m.alloc(false);
      Codegen.Local y = m.alloc(false);
      loadArg(op.args().get(0));
      storeLocal(x);
      loadArg(op.args().get(1));
      storeLocal(y);
      Codegen.Local r0 = m.alloc(false);
      Codegen.Local r1 = m.alloc(false);
      emitMultiBody(op.op().name(), x, y, r0, r1);
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      try {
        for (int i = 0; i < 2; i++) {
          List<Rep> breps = a.binders().get(i).reps();
          Rep.Kind want = i == 0 ? md.out0() : md.out1();
          if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
              || breps.get(0).isRef() || breps.get(0).kind() != want) {
            throw new Codegen.Failure("pure worker: bad multi field binder");
          }
          Codegen.Local l = m.alloc(false);
          if (i == 0) {
            loadLocal(r0);
          } else {
            loadLocal(r1);
          }
          storeLocal(l);
          added.add(a.binders().get(i).id().key());
          prevs.add(env.put(a.binders().get(i).id().key(), l));
        }
        multiTail(a.rhs(), lanes);
      } finally {
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * W23: a case over a multi-admitted call: invoke the callee worker,
     * propagate its null bounce at once, bind the carrier lanes to the
     * alternative binders positionally, and lower the body. The carrier
     * rides one temp local, so nested multi calls compose without any
     * Capability scratch (zero nested-call clobber by construction).
     */
    void multiCaseApp(CaseE c, App sapp, UnboxedTarget t, List<Rep> lanes)
        throws Codegen.Failure {
      if (c.altType() == null || !"multi".equals(c.altType().t())
          || c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("pure worker: bad multi call case shape");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.binders() == null) {
        throw new Codegen.Failure("pure worker: bad multi call alternative");
      }
      List<Binder> payloadBinders = new ArrayList<>();
      for (Binder b : a.binders()) {
        if (isVoidBinder(b)) {
          continue;
        }
        payloadBinders.add(b);
      }
      if (payloadBinders.size() != t.lanes().size()) {
        throw new Codegen.Failure("pure worker: bad multi call alternative");
      }
      for (int i = 0; i < t.lanes().size(); i++) {
        List<Rep> breps = payloadBinders.get(i).reps();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
            || !breps.get(0).equals(t.lanes().get(i))) {
          throw new Codegen.Failure("pure worker: bad multi call field binder");
        }
      }
      Codegen.Local freshAbort = invokeUnboxed(sapp, t);
      postInvokeUnboxed(t, freshAbort);
      ClassDesc carrier = carrierClassFor(t.lanes());
      if (carrier == null) {
        throw new Codegen.Failure("pure worker: no carrier for callee lanes");
      }
      Codegen.Local car = m.alloc(true);
      storeLocal(car);
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      try {
        int wi = 0;
        int di = 0;
        int ri = 0;
        for (int i = 0; i < t.lanes().size(); i++) {
          Rep lane = t.lanes().get(i);
          loadLocal(car);
          UnboxedLane ul = carrierLane(lane);
          if (ul == UnboxedLane.WORD) {
            m.cb.getfield(carrier, "w" + wi++, CD_long);
          } else if (ul == UnboxedLane.DOUBLE) {
            m.cb.getfield(carrier, "d" + di++, CD_double);
          } else if (ul == UnboxedLane.REF) {
            m.cb.getfield(carrier, "r" + ri++, CD_Object);
          } else {
            throw new Codegen.Failure("pure worker: bad multi call lane");
          }
          Codegen.Local l = tmp(lane);
          storeLocal(l);
          added.add(payloadBinders.get(i).id().key());
          prevs.add(env.put(payloadBinders.get(i).id().key(), l));
        }
        multiTail(a.rhs(), lanes);
      } finally {
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * W23: build one carrier from lane temps and return it (the tail of
     * every multi arm). The {@code new} + pure-{@code <init>} sequence is
     * exactly what C2 Escape Analysis and Graal PEA scalar-replace into
     * registers across inlined workers.
     */
    void multiTuple(ConE c, List<Rep> lanes) throws Codegen.Failure {
      if (!isTupleConE(c)) {
        throw new Codegen.Failure("pure worker: not an unboxed tuple");
      }
      if (c.args() == null) {
        throw new Codegen.Failure("pure worker: tuple arity mismatch");
      }
      List<Arg> payload = new ArrayList<>();
      for (int i = 0; i < c.args().size(); i++) {
        if (isVoidTupleArg(c, i)) {
          continue;
        }
        payload.add(c.args().get(i));
      }
      if (payload.size() != lanes.size()) {
        throw new Codegen.Failure("pure worker: tuple arity mismatch");
      }
      List<Codegen.Local> temps = new ArrayList<>();
      for (int i = 0; i < lanes.size(); i++) {
        Codegen.Local t = tmp(lanes.get(i));
        loadArg(payload.get(i));
        storeLocal(t);
        temps.add(t);
      }
      constructCarrier(lanes, temps);
    }

    /** W23: {@code new Carrier(lanes..)} plus {@code areturn}. */
    void constructCarrier(List<Rep> lanes, List<Codegen.Local> temps) throws Codegen.Failure {
      // B3: the shape match already proves every lane valid (the old
      // per-lane "bad carrier lane" arm was unreachable past a match), so
      // the cached table supplies both the carrier class and its <init>
      // descriptor with no per-emit list, parse, or descriptor allocation.
      // The refusal text is unchanged.
      CarrierShape shape = carrierShapeFor(lanes);
      if (shape == null || temps.size() != lanes.size()) {
        throw new Codegen.Failure("pure worker: no carrier for lanes");
      }
      ClassDesc carrier = CarrierTables.CLASS_BY_SHAPE.get(shape);
      m.cb.new_(carrier);
      m.cb.dup();
      for (int i = 0; i < lanes.size(); i++) {
        loadLocal(temps.get(i));
      }
      m.cb.invokespecial(carrier, "<init>", CarrierTables.INIT_MT_BY_SHAPE.get(shape));
      m.cb.areturn();
    }

    /**
     * W23: primitive dispatch in a multi tail (mirrors {@link #wordCase}:
     * the scrutinee evaluates once, literal arms compare by value, and
     * every arm binds the case binder and lowers the multi tail, ending
     * in its own carrier {@code areturn}).
     */
    void multiWordCase(CaseE c, List<Rep> lanes) throws Codegen.Failure {
      Rep scrutLane = c.altType() != null ? c.altType().rep() : Rep.INT;
      boolean fp = isFloatKind(scrutLane.kind());
      value(c.scrut());
      Codegen.Local t = tmp(fp ? scrutLane : Rep.INT);
      storeLocal(t);
      Label end = m.cb.newLabel();
      Label dflt = null;
      List<Label> arms = new ArrayList<>();
      List<Alt> lits = new ArrayList<>();
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          dflt = m.cb.newLabel();
        } else if ("lit".equals(a.c())) {
          lits.add(a);
          arms.add(m.cb.newLabel());
        } else {
          throw new Codegen.Failure("pure worker: bad prim alternative");
        }
      }
      if (dflt == null) {
        throw new Codegen.Failure("pure worker: prim case needs a default");
      }
      for (int i = 0; i < lits.size(); i++) {
        loadLocal(t);
        Lit lit = lits.get(i).lit();
        if ("double".equals(lit.kind())) {
          EmitterSupport.pushDoubleBits(m.cb, litWord(lit));
          m.cb.dcmpl();
        } else if ("float".equals(lit.kind())) {
          EmitterSupport.pushFloatBits(m.cb, (int) litWord(lit));
          m.cb.fcmpl();
        } else {
          EmitterSupport.pushLong(m.cb, litWord(lit));
          m.cb.lcmp();
        }
        m.cb.ifeq(arms.get(i));
      }
      m.cb.goto_(dflt);
      boolean afterScrut = depthProven;
      boolean joinProven = true;
      for (int i = 0; i < lits.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        depthProven = afterScrut;
        multiArm(c, lits.get(i), t, lanes);
        joinProven &= depthProven;
      }
      m.cb.labelBinding(dflt);
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          depthProven = afterScrut;
          multiArm(c, a, t, lanes);
          joinProven &= depthProven;
          break;
        }
      }
      depthProven = afterScrut && joinProven;
      // Tail arms return, so the join is unreachable on that path; bind it
      // anyway to keep the label table well-formed.
      m.cb.labelBinding(end);
    }

    /**
     * W23: one primitive arm in a multi tail: bind the case binder when
     * declared (failing closed on an FP lane surprise, like {@link
     * #altBody}) and lower the multi tail.
     */
    void multiArm(CaseE c, Alt a, Codegen.Local scrut, List<Rep> lanes) throws Codegen.Failure {
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        Rep sl = this.lanes.get(scrut);
        Rep bl = c.binder().reps().get(0);
        if (sl != null && (isFloatKind(sl.kind()) || isFloatKind(bl.kind())) && !bl.equals(sl)) {
          throw new Codegen.Failure("pure worker: case binder lane mismatch");
        }
        Codegen.Local t = tmp(c.binder().reps().get(0));
        loadLocal(scrut);
        storeLocal(t);
        scoped(c.binder().id().key(), t, () -> multiTail(a.rhs(), lanes));
        return;
      }
      multiTail(a.rhs(), lanes);
    }

    /**
     * W23: constructor dispatch in a multi tail (mirrors {@link #dataCase}:
     * one tag check per data alternative, field binders scoped per arm,
     * every arm lowering the multi tail to its own carrier return).
     */
    void multiDataCase(CaseE c, List<Rep> lanes) throws Codegen.Failure {
      value(c.scrut());
      Codegen.Local t = tmp(Rep.LIFTED);
      storeLocal(t);
      Label end = m.cb.newLabel();
      List<Alt> datas = new ArrayList<>();
      Alt dflt = null;
      for (Alt a : c.alts()) {
        if ("data".equals(a.c())) {
          datas.add(a);
        } else if ("default".equals(a.c())) {
          dflt = a;
        } else {
          throw new Codegen.Failure("pure worker: bad data alternative");
        }
      }
      if (datas.isEmpty()) {
        if (dflt == null) {
          throw new Codegen.Failure("pure worker: data case needs an alternative");
        }
        // Default-only data case in a multi tail (strictness driving
        // leaves only __DEFAULT): the evaluated scrutinee value is already
        // bound in `t`, so run the default arm exactly like the
        // single-data-arm fast path above.
        multiArm(c, dflt, t, lanes);
        m.cb.labelBinding(end);
        return;
      }
      if (datas.size() >= 2 && dflt == null) {
        throw new Codegen.Failure("pure worker: multi-constructor case needs a default");
      }
      if (datas.size() == 1 && dflt == null) {
        multiDataArm(c, t, datas.get(0), lanes);
        m.cb.labelBinding(end);
        return;
      }
      List<Label> arms = new ArrayList<>();
      for (int i = 0; i < datas.size(); i++) {
        arms.add(m.cb.newLabel());
      }
      Label dfltLabel = m.cb.newLabel();
      for (int i = 0; i < datas.size(); i++) {
        Alt a = datas.get(i);
        loadLocal(t);
        m.cb.getfield(Codegen.CD_CON, "info", Codegen.CD_INFO);
        m.cb.getfield(Codegen.CD_INFO, "tag", CD_int);
        EmitterSupport.pushInt(m.cb, ctx.conTag(a.con().key()));
        // W34AE (slot3 slice C): same single-bind discipline as the
        // single-lane dataCase above (the last alternative falls through
        // to the default label bound once below).
        boolean last = i + 1 >= datas.size();
        Label next = last ? dfltLabel : m.cb.newLabel();
        m.cb.if_icmpne(next);
        m.cb.goto_(arms.get(i));
        if (!last) {
          m.cb.labelBinding(next);
        }
      }
      boolean afterScrutData = depthProven;
      boolean joinProvenData = true;
      for (int i = 0; i < datas.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        depthProven = afterScrutData;
        multiDataArm(c, t, datas.get(i), lanes);
        joinProvenData &= depthProven;
      }
      m.cb.labelBinding(dfltLabel);
      if (dflt != null) {
        depthProven = afterScrutData;
        multiArm(c, dflt, t, lanes);
        joinProvenData &= depthProven;
      }
      depthProven = afterScrutData && joinProvenData;
      // Tail arms return; bind the join to keep the label table well-formed.
      m.cb.labelBinding(end);
    }

    /**
     * W23: one data arm in a multi tail: read the constructor fields into
     * scoped binder locals (mirrors {@link #dataArm}, including the
     * raw-bits FP boundary) and lower the multi tail.
     */
    void multiDataArm(CaseE c, Codegen.Local scrut, Alt a, List<Rep> lanes)
        throws Codegen.Failure {
      List<Rep> fields = ctx.conFields(a.con().key());
      if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
        throw new Codegen.Failure("pure worker: bad data alternative");
      }
      int nw = 0;
      int nr = 0;
      for (Rep f : fields) {
        if (f.isRef()) {
          nr++;
        } else {
          nw++;
        }
      }
      Con.Shape shape = Con.shape(nw, nr);
      ClassDesc cls = Codegen.shapeClass(shape);
      int wi = 0;
      int ri = 0;
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      for (int i = 0; i < fields.size(); i++) {
        boolean ref = fields.get(i).isRef();
        int index = ref ? ri++ : wi++;
        m.cb.aload(scrut.slot());
        m.cb.checkcast(cls);
        m.cb.getfield(cls, (ref ? "r" : "w") + index, ref ? CD_Object : CD_long);
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
            || breps.get(0).isRef() != ref) {
          throw new Codegen.Failure("pure worker: bad field binder");
        }
        if (!ref && isFloatKind(fields.get(i).kind())) {
          if (!breps.get(0).equals(fields.get(i))) {
            throw new Codegen.Failure("pure worker: FP field lane mismatch");
          }
          Codegen.Local bits = tmp(Rep.INT);
          storeLocal(bits);
          loadLocal(bits);
          if (fields.get(i).kind() == Rep.Kind.DOUBLE) {
            FloatLaneLowering.emitLongBitsToDouble(m.cb);
          } else {
            FloatLaneLowering.emitFloatToLongBits(m.cb);
          }
          Codegen.Local l = tmp(fields.get(i));
          storeLocal(l);
          added.add(a.binders().get(i).id().key());
          prevs.add(env.put(a.binders().get(i).id().key(), l));
          continue;
        }
        if (!ref && (isFloatKind(breps.get(0).kind()))) {
          throw new Codegen.Failure("pure worker: FP binder on word field");
        }
        Codegen.Local l = tmp(breps.get(0));
        storeLocal(l);
        added.add(a.binders().get(i).id().key());
        prevs.add(env.put(a.binders().get(i).id().key(), l));
      }
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        Codegen.Local t = tmp(c.binder().reps().get(0));
        loadLocal(scrut);
        storeLocal(t);
        added.add(c.binder().id().key());
        prevs.add(env.put(c.binder().id().key(), t));
      }
      try {
        multiTail(a.rhs(), lanes);
      } finally {
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * w287-e02: the FP comparison {@code OpE} to dispatch fused in
     * {@link #wordCase}, or null when the case keeps the materializing
     * dispatch. Fused shape, fail-closed on every miss: exactly one lit
     * alternative (value 0 or 1) plus one default, an INT-typed prim case,
     * a tick-transparent FP CMP primop scrutinee admitted in {@link
     * #PURE_PRIMOPS} with two arguments, and a case binder that is absent,
     * void, or mentioned by no alternative body (conservative scan: any
     * mention anywhere, shadowed or not, refuses).
     */
    OpE fusedFpCmpScrutinee(CaseE c) {
      if (c.alts() == null || c.alts().size() != 2 || c.altType() == null
          || c.altType().rep() == null || c.altType().rep().kind() != Rep.Kind.INT) {
        return null;
      }
      int lits = 0;
      int defaults = 0;
      for (Alt a : c.alts()) {
        if ("lit".equals(a.c())) {
          lits++;
          long v;
          try {
            v = litWord(a.lit());
          } catch (Codegen.Failure e) {
            return null;
          }
          if (v != 0 && v != 1) {
            return null;
          }
        } else if ("default".equals(a.c())) {
          defaults++;
        } else {
          return null;
        }
      }
      if (lits != 1 || defaults != 1) {
        return null;
      }
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        if (c.binder().reps().get(0).kind() != Rep.Kind.INT) {
          return null;
        }
        String key = c.binder().id().key();
        for (Alt a : c.alts()) {
          if (mentionsKey(a.rhs(), key)) {
            return null;
          }
        }
      }
      Expr e = c.scrut();
      while (e instanceof TickE tick) {
        e = tick.body();
      }
      if (!(e instanceof OpE op) || op.op() == null || !"primop".equals(op.op().k())
          || op.args() == null || op.args().size() != 2) {
        return null;
      }
      PrimDef def = PURE_PRIMOPS.get(op.op().name());
      if (def == null || def.cat() != PrimCat.CMP || !isFloatKind(def.in0())) {
        return null;
      }
      return op;
    }

    /** w287-e02: conservative mention scan for {@link #fusedFpCmpScrutinee}. */
    boolean mentionsKey(Expr e, String key) {
      if (e instanceof App app) {
        if (app.fun().key().equals(key)) {
          return true;
        }
        for (Arg a : app.args()) {
          if (a instanceof VarArg va && va.id().key().equals(key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof ConE con) {
        if (con.con().key().equals(key)) {
          return true;
        }
        for (Arg a : con.args()) {
          if (a instanceof VarArg va && va.id().key().equals(key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof OpE op) {
        for (Arg a : op.args()) {
          if (a instanceof VarArg va && va.id().key().equals(key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof CaseE nested) {
        if (mentionsKey(nested.scrut(), key)) {
          return true;
        }
        for (Alt a : nested.alts()) {
          if (mentionsKey(a.rhs(), key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof LetE let) {
        for (Bind b : let.binds()) {
          if (b.rhs() instanceof Closure cl && mentionsKey(cl.body(), key)) {
            return true;
          }
          if (b.rhs() instanceof ConRhs cr) {
            for (Arg a : cr.args()) {
              if (a instanceof VarArg va && va.id().key().equals(key)) {
                return true;
              }
            }
          }
        }
        return mentionsKey(let.body(), key);
      }
      if (e instanceof TickE tick) {
        return mentionsKey(tick.body(), key);
      }
      return false;
    }

    void wordCase(CaseE c, boolean tail) throws Codegen.Failure {
      // W19-1: an FP scrutinee stays native; literal arms compare by value
      // (dcmpl/fcmpl), so NaN matches nothing — exactly like compareLiteral.
      Rep scrutLane = c.altType() != null ? c.altType().rep() : Rep.INT;
      boolean fp = isFloatKind(scrutLane.kind());
      // W34E: charge a straight-line sibling spine once before its head call.
      fuelSpineHead(c, tail);
      // w287-e02: an FP comparison scrutinee over a lit-0/1 + default
      // case with a dead case binder dispatches fused (dcmp/fcmp plus the
      // dual-target branch straight to the arm labels): no 0/1 word
      // materialization into a temp and no second dispatch compare. The
      // dummy temp only gives altBody a lane-agreeing binder target; the
      // binder is proven unmentioned, so it is never loaded.
      OpE fusedCmp = fusedFpCmpScrutinee(c);
      Codegen.Local t;
      if (fusedCmp != null) {
        Rep binderRep = Rep.INT;
        if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid()) {
          binderRep = c.binder().reps().get(0);
        }
        t = tmp(binderRep);
      } else {
        // P0 B3 (See Note [Tight scalar worker materialization]): a
        // scrutinee already resident in a JVM local of the agreeing lane
        // dispatches straight from that local (no value spill, no fresh
        // slot); anything else materializes exactly as before.
        t = scrutineeLocal(c.scrut(), fp ? scrutLane : null);
        if (t == null) {
          value(c.scrut());
          t = tmp(fp ? scrutLane : Rep.INT);
          storeLocal(t);
        }
      }
      Label end = m.cb.newLabel();
      Label dflt = null;
      List<Label> arms = new ArrayList<>();
      List<Alt> lits = new ArrayList<>();
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          dflt = m.cb.newLabel();
        } else if ("lit".equals(a.c())) {
          lits.add(a);
          arms.add(m.cb.newLabel());
        } else {
          throw new Codegen.Failure("pure worker: bad prim alternative");
        }
      }
      if (dflt == null) {
        throw new Codegen.Failure("pure worker: prim case needs a default");
      }
      if (fusedCmp != null) {
        // w287-e02: the single lit arm matches exactly when the comparison
        // result equals its 0/1 literal, so the fused dual-target branch
        // goes straight to the lit arm or the default arm (NaN polarity
        // exactly as emitFpCmpBranchFused; see FloatLaneLowering).
        long litVal = litWord(lits.get(0).lit());
        Label litLabel = arms.get(0);
        loadArg(fusedCmp.args().get(0));
        loadArg(fusedCmp.args().get(1));
        FloatLaneLowering.emitFpCmpBranches(fusedCmp.op().name(), m.cb,
            litVal == 1 ? litLabel : dflt, litVal == 1 ? dflt : litLabel);
      } else {
        for (int i = 0; i < lits.size(); i++) {
          loadLocal(t);
          Lit lit = lits.get(i).lit();
          if ("double".equals(lit.kind())) {
            EmitterSupport.pushDoubleBits(m.cb, litWord(lit));
            m.cb.dcmpl();
          } else if ("float".equals(lit.kind())) {
            EmitterSupport.pushFloatBits(m.cb, (int) litWord(lit));
            m.cb.fcmpl();
          } else {
            EmitterSupport.pushLong(m.cb, litWord(lit));
            m.cb.lcmp();
          }
          m.cb.ifeq(arms.get(i));
        }
        m.cb.goto_(dflt);
      }
      // W21-5: alternatives are disjoint forks: each arm restarts from the
      // post-scrutinee proof (the scrutinee dominates every arm) and the
      // join keeps the proof only when every arm preserves it.
      boolean afterScrut = depthProven;
      boolean joinProven = true;
      // W34E: a multi-arm fork ends the fuel spine (each arm takes a
      // disjoint path, so no single charge can cover them); a lone default
      // arm keeps the spine. Mirrors the depthProven fork discipline.
      boolean singleArm = lits.isEmpty();
      int afterDebt = fuelDebt;
      for (int i = 0; i < lits.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        depthProven = afterScrut;
        fuelDebt = 0;
        altBody(c, lits.get(i), t, tail);
        joinProven &= depthProven;
        if (!tail) {
          m.cb.goto_(end);
        }
      }
      m.cb.labelBinding(dflt);
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          depthProven = afterScrut;
          fuelDebt = singleArm ? afterDebt : 0;
          altBody(c, a, t, tail);
          joinProven &= depthProven;
          break;
        }
      }
      depthProven = afterScrut && joinProven;
      if (!singleArm) {
        fuelDebt = 0;
      }
      // Tail arms return or loop back, so the join is unreachable on that
      // path; bind it anyway to keep the label table well-formed.
      m.cb.labelBinding(end);
    }

    /**
     * P0 B3 (See Note [Tight scalar worker materialization]): the JVM
     * local already holding a word-case scrutinee, or null when the
     * scrutinee must materialize. A bare variable (through ticks) that
     * resolves to an in-scope local of the agreeing lane dispatches
     * directly: the dispatch reads the local exactly as the spilled copy
     * would, and arm bodies address the value through the case binder
     * (which aliases or copies through its own discipline), so no arm
     * observes a difference. Binder slots are write-once and loop-back
     * write-backs target entry formals only (distinct monotone-allocated
     * slots), so no later store clobbers the reused local. Every other
     * shape (calls, primops, literals, lane surprises, unrecorded FP
     * locals) returns null and keeps the legacy spill.
     *
     * @param scrut the case scrutinee expression
     * @param wantLane the exact FP lane for FP cases, null for word lanes
     */
    Codegen.Local scrutineeLocal(Expr scrut, Rep wantLane) {
      Expr e = scrut;
      while (e instanceof TickE t) {
        e = t.body();
      }
      if (!(e instanceof App app) || app.args() == null || !app.args().isEmpty()) {
        return null;
      }
      Codegen.Local l = env.get(app.fun().key());
      if (l == null || l.ref()) {
        return null;
      }
      Rep have = lanes.get(l);
      if (wantLane != null) {
        // FP case: only an exactly agreeing recorded lane reuses (dload
        // vs fload differ, and an unrecorded wide local provably holds a
        // long, never a floating value).
        if (have == null || !have.equals(wantLane)) {
          return null;
        }
      } else if (have != null && (have.isRef() || isFloatKind(have.kind()))) {
        return null;
      }
      return l;
    }

    void altBody(CaseE c, Alt a, Codegen.Local scrut, boolean tail) throws Codegen.Failure {
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        // W19-1: fail closed on an FP lane surprise the Scan gate missed
        // (a cross-lane copy would fail verification downstream).
        Rep sl = lanes.get(scrut);
        Rep bl = c.binder().reps().get(0);
        if (sl != null && (isFloatKind(sl.kind()) || isFloatKind(bl.kind())) && !bl.equals(sl)) {
          throw new Codegen.Failure("pure worker: case binder lane mismatch");
        }
        // P2 self-recursion remediation (Batch 36 Slot 1A): when the binder lane agrees with
        // the scrutinee lane, bind the case binder straight to the already
        // materialized scrutinee slot instead of copying through a fresh
        // temp. The scrutinee temp is dead during arm bodies (literal/tag
        // dispatch reads all precede the arms; bodies address the value
        // through the binder), binder slots are write-once (loop-back
        // write-backs target entry formals only, which occupy distinct
        // monotone-allocated slots), and sibling arms restore their own
        // bindings via scoped, so aliasing changes no live state on any
        // path. Saves one load plus one store plus one local slot per
        // case level in every $pure/$pureRec worker (general: no
        // benchmark, symbol, or constant special-casing). A lane surprise
        // (including a null lane record) keeps the legacy copy.
        if (sl != null && bl.equals(sl)) {
          if (tail) {
            scoped(c.binder().id().key(), scrut, () -> tail(a.rhs()));
          } else {
            scoped(c.binder().id().key(), scrut, () -> value(a.rhs()));
          }
          return;
        }
        Codegen.Local t = tmp(c.binder().reps().get(0));
        loadLocal(scrut);
        storeLocal(t);
        if (tail) {
          scoped(c.binder().id().key(), t, () -> tail(a.rhs()));
        } else {
          scoped(c.binder().id().key(), t, () -> value(a.rhs()));
        }
        return;
      }
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W34AE (slot3 slice C): scalarize a single-alternative unboxed data
     * case over a saturated word-bit call site directly into the field binder
     * local. When the scrutinee is a word-bit site, the single data
     * alternative binds exactly one non-void unboxed (non-FP) field, and the
     * case binder is dead (absent, void, or never mentioned by the arm), the
     * site's raw result long stores straight into the field binder: no
     * {@code Con.W1} allocation, no heap charge, no {@code checkcast}, no
     * {@code getfield} (mirroring {@code Codegen#matchScalarResult}, keyed
     * strictly on alternative counts, binder lanes, and binder liveness never
     * on callee identity). Any shape surprise returns false and the legacy
     * box path runs unchanged.
     */
    boolean tryScalarWordBitCase(CaseE c, boolean tail) throws Codegen.Failure {
      if (!(c.scrut() instanceof App app)
          || !WordBitCallSiteIntrinsic.isWordBitSite(app.fun(), app.args())) {
        return false;
      }
      if (c.alts() == null) {
        return false;
      }
      Alt hit = null;
      for (Alt a : c.alts()) {
        if ("data".equals(a.c())) {
          if (hit != null) {
            return false;
          }
          hit = a;
        } else if ("default".equals(a.c())) {
          return false;
        } else {
          return false;
        }
      }
      if (hit == null || hit.binders() == null || hit.binders().size() != 1) {
        return false;
      }
      Binder f = hit.binders().get(0);
      if (f.reps() == null || f.reps().size() != 1 || f.reps().get(0).isVoid()
          || f.reps().get(0).isRef() || isFloatKind(f.reps().get(0).kind())) {
        return false;
      }
      if (hit.con() == null) {
        return false;
      }
      List<Rep> fields;
      try {
        fields = ctx.conFields(hit.con().key());
      } catch (Codegen.Failure e) {
        return false;
      }
      if (fields == null || fields.size() != 1 || fields.get(0) == null
          || fields.get(0).isVoid() || fields.get(0).isRef()
          || isFloatKind(fields.get(0).kind())) {
        return false;
      }
      // The case binder names the scrutinee box, which is never
      // materialized on this path: it must be absent, void, or dead in the
      // arm (any mention keeps the legacy box so the binder stays bound).
      if (c.binder() != null && c.binder().id() != null && c.binder().reps() != null
          && c.binder().reps().size() == 1 && !c.binder().reps().get(0).isVoid()
          && mentionsKey(hit.rhs(), c.binder().id().key())) {
        return false;
      }
      WordBitPrep prep = checkWordBit(app);
      WordBitLong raw = emitWordBitLong(app, prep);
      Codegen.Local l = tmp(f.reps().get(0));
      storeLocal(l);
      final Alt arm = hit;
      if (tail) {
        scoped(f.id().key(), l, () -> tail(arm.rhs()));
      } else {
        scoped(f.id().key(), l, () -> value(arm.rhs()));
      }
      return true;
    }

    void dataCase(CaseE c, boolean tail) throws Codegen.Failure {
      // W34E: charge a straight-line sibling spine once before its head call.
      fuelSpineHead(c, tail);
      // W34AE (slot3 slice C): a scalarizable word-bit scrutinee never
      // materializes its box (see above); the spine charge stays exact
      // either way (the site is straight-line, like a primop).
      if (tryScalarWordBitCase(c, tail)) {
        return;
      }
      value(c.scrut());
      Codegen.Local t = tmp(Rep.LIFTED);
      storeLocal(t);
      Label end = m.cb.newLabel();
      List<Alt> datas = new ArrayList<>();
      Alt dflt = null;
      for (Alt a : c.alts()) {
        if ("data".equals(a.c())) {
          datas.add(a);
        } else if ("default".equals(a.c())) {
          dflt = a;
        } else {
          throw new Codegen.Failure("pure worker: bad data alternative");
        }
      }
      if (datas.isEmpty()) {
        if (dflt == null) {
          throw new Codegen.Failure("pure worker: data case needs an alternative");
        }
        // Default-only data case (strictness driving leaves only
        // __DEFAULT): the evaluated scrutinee value is already bound in
        // `t`, so run the default arm exactly like the single-data-arm
        // fast path above.
        altBody(c, dflt, t, tail);
        m.cb.labelBinding(end);
        return;
      }
      if (datas.size() >= 2 && dflt == null) {
        throw new Codegen.Failure("pure worker: multi-constructor case needs a default");
      }
      if (datas.size() == 1 && dflt == null) {
        dataArm(c, t, datas.get(0), tail);
        m.cb.labelBinding(end);
        return;
      }
      List<Label> arms = new ArrayList<>();
      for (int i = 0; i < datas.size(); i++) {
        arms.add(m.cb.newLabel());
      }
      Label dfltLabel = m.cb.newLabel();
      for (int i = 0; i < datas.size(); i++) {
        Alt a = datas.get(i);
        loadLocal(t);
        m.cb.getfield(Codegen.CD_CON, "info", Codegen.CD_INFO);
        m.cb.getfield(Codegen.CD_INFO, "tag", CD_int);
        EmitterSupport.pushInt(m.cb, ctx.conTag(a.con().key()));
        // W34AE (slot3 slice C): the last data alternative falls through
        // to the default label (bound once below); binding it here as well
        // would set the same label target twice and fail class emission.
        boolean last = i + 1 >= datas.size();
        Label next = last ? dfltLabel : m.cb.newLabel();
        m.cb.if_icmpne(next);
        m.cb.goto_(arms.get(i));
        if (!last) {
          m.cb.labelBinding(next);
        }
      }
      // W21-5: disjoint-constructor forks get the same save/restore
      // discipline as primitive alternatives (see wordCase).
      boolean afterScrutData = depthProven;
      boolean joinProvenData = true;
      // W34E: a multi-arm fork ends the fuel spine (see wordCase). The
      // single-data-arm fast path above keeps the spine flowing untouched.
      for (int i = 0; i < datas.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        depthProven = afterScrutData;
        fuelDebt = 0;
        dataArm(c, t, datas.get(i), tail);
        joinProvenData &= depthProven;
        if (!tail) {
          m.cb.goto_(end);
        }
      }
      m.cb.labelBinding(dfltLabel);
      if (dflt != null) {
        depthProven = afterScrutData;
        fuelDebt = 0;
        altBody(c, dflt, t, tail);
        joinProvenData &= depthProven;
      }
      depthProven = afterScrutData && joinProvenData;
      fuelDebt = 0;
      // Tail arms return or loop back; bind the join to keep labels well-formed.
      m.cb.labelBinding(end);
    }

    void dataArm(CaseE c, Codegen.Local scrut, Alt a, boolean tail) throws Codegen.Failure {
      List<Rep> fields = ctx.conFields(a.con().key());
      if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
        throw new Codegen.Failure("pure worker: bad data alternative");
      }
      int nw = 0;
      int nr = 0;
      for (Rep f : fields) {
        if (f.isRef()) {
          nr++;
        } else {
          nw++;
        }
      }
      Con.Shape shape = Con.shape(nw, nr);
      ClassDesc cls = Codegen.shapeClass(shape);
      int wi = 0;
      int ri = 0;
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      // W34AE (slot3 slice C): shadowed field binders drop any outer
      // forwarded-payload entry for the same key (the known-ConRhs map)
      // alongside the environment rebinding below. A lazy reference field
      // shadows an evaluated outer box by key; without the removal the
      // stale payload local would satisfy a later consumer, and the
      // guarded word-bit site would load the wrong long with no guard
      // edge. Word fields never forward, but dropping a stale entry is
      // still exact.
      List<String> fwdAdded = new ArrayList<>();
      List<FwdBox> fwdPrevs = new ArrayList<>();
      for (int i = 0; i < fields.size(); i++) {
        boolean ref = fields.get(i).isRef();
        int index = ref ? ri++ : wi++;
        m.cb.aload(scrut.slot());
        m.cb.checkcast(cls);
        m.cb.getfield(cls, (ref ? "r" : "w") + index, ref ? CD_Object : CD_long);
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
            || breps.get(0).isRef() != ref) {
          throw new Codegen.Failure("pure worker: bad field binder");
        }
        // W19-1: heap fields are raw-bit longs; an FP field converts once
        // here (the Scan gate proved the exact lane). Fail closed on any
        // lane surprise instead of reinterpreting bits.
        if (!ref && isFloatKind(fields.get(i).kind())) {
          if (!breps.get(0).equals(fields.get(i))) {
            throw new Codegen.Failure("pure worker: FP field lane mismatch");
          }
          Codegen.Local bits = tmp(Rep.INT);
          storeLocal(bits);
          loadLocal(bits);
          if (fields.get(i).kind() == Rep.Kind.DOUBLE) {
            FloatLaneLowering.emitLongBitsToDouble(m.cb);
          } else {
            FloatLaneLowering.emitLongBitsToFloat(m.cb);
          }
          Codegen.Local l = tmp(fields.get(i));
          storeLocal(l);
          added.add(a.binders().get(i).id().key());
          prevs.add(env.put(a.binders().get(i).id().key(), l));
          fwdAdded.add(a.binders().get(i).id().key());
          fwdPrevs.add(fwdBoxes.remove(a.binders().get(i).id().key()));
          continue;
        }
        if (!ref
            && (isFloatKind(breps.get(0).kind()))) {
          throw new Codegen.Failure("pure worker: FP binder on word field");
        }
        Codegen.Local l = tmp(breps.get(0));
        storeLocal(l);
        added.add(a.binders().get(i).id().key());
        prevs.add(env.put(a.binders().get(i).id().key(), l));
        fwdAdded.add(a.binders().get(i).id().key());
        fwdPrevs.add(fwdBoxes.remove(a.binders().get(i).id().key()));
      }
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        // P2 self-recursion remediation (Batch 36 Slot 1A): same binder-slot aliasing as
        // altBody above. The whole-constructor binder names the already
        // materialized scrutinee slot (dataCase dispatches on it before the
        // arms run, and the slot is dead during arm bodies), so no copy is
        // needed when the lanes agree. A lane surprise keeps the legacy
        // copy.
        Rep bl = c.binder().reps().get(0);
        Rep sl = lanes.get(scrut);
        if (sl != null && bl.equals(sl)) {
          added.add(c.binder().id().key());
          prevs.add(env.put(c.binder().id().key(), scrut));
          fwdAdded.add(c.binder().id().key());
          fwdPrevs.add(fwdBoxes.remove(c.binder().id().key()));
        } else {
          Codegen.Local t = tmp(c.binder().reps().get(0));
          loadLocal(scrut);
          storeLocal(t);
          added.add(c.binder().id().key());
          prevs.add(env.put(c.binder().id().key(), t));
          fwdAdded.add(c.binder().id().key());
          fwdPrevs.add(fwdBoxes.remove(c.binder().id().key()));
        }
      }
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
        for (int i = 0; i < fwdAdded.size(); i++) {
          if (fwdPrevs.get(i) == null) {
            fwdBoxes.remove(fwdAdded.get(i));
          } else {
            fwdBoxes.put(fwdAdded.get(i), fwdPrevs.get(i));
          }
        }
      }
    }
  }
}
