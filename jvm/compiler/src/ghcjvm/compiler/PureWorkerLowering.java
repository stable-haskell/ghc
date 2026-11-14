// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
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
 * fits the raw convention: at most 6 single-rep formals of kind {@code INT,
 * WORD, INT64, WORD64, CHAR, LIFTED, UNLIFTED} and exactly one single-rep
 * result of a word kind (returned as {@code long}) or {@code LIFTED}/{@code
 * UNLIFTED} (returned as {@code Object}). The worker takes unboxed JVM
 * arguments, performs no {@code f.w}/{@code f.r} traffic, touches no
 * explicit stack, and consumes no fuel itself (bounded straight-line code
 * needs no safe point; the caller's {@code tryEnterDirect} grant accounts
 * the call).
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
   * W16-5a kill switch: when {@code -Dghcjvm.noPureWorker=true}, callsites
   * skip {@code $pureRec} workers and compile straight to the eager
   * explicit-stack path. Read by the compiler process (generated code may
   * not reference {@code java/lang/System}), so A/B measurement compiles
   * the module twice.
   */
  static final String NO_PURE_WORKER_PROPERTY = "ghcjvm.noPureWorker";

  /**
   * W21-5 kill switch for binary-call guard amortization: when {@code
   * -Dghcjvm.pureRecAmortize=false}, every recursive call in a {@code
   * $pureRec} worker emits its own depth countdown check (legacy W16-5a
   * shape). The default ({@code true}) shares one dominance-proven depth
   * check across sibling recursive calls on the same straight-line spine
   * (see {@code Emitter#depthCheck}). Read dynamically so harnesses can A/B
   * both modes in one JVM.
   */
  static final String PURE_REC_AMORTIZE_PROPERTY = "ghcjvm.pureRecAmortize";

  /** Whether binary-call guard amortization is enabled (default true). */
  static boolean pureRecAmortizeEnabled() {
    return Boolean.parseBoolean(System.getProperty(PURE_REC_AMORTIZE_PROPERTY, "true"));
  }

  /**
   * W21-5 kill switch for loop-invariant shuffle elision in {@code $pureRec}
   * self-tail loop-backs: when {@code -Dghcjvm.pureRecInvariantElide=false},
   * every self-tail actual is copied through a temporary (legacy W16-5a
   * shape). The default ({@code true}) skips the copy for loop-invariant
   * parameters (actual and formal already name the same JVM local, e.g. a
   * dictionary/function reference threaded unchanged as {@code go dict ...
   * -> go dict ...}). Read dynamically so harnesses can A/B both modes in
   * one JVM.
   */
  static final String PURE_REC_INVARIANT_ELIDE_PROPERTY = "ghcjvm.pureRecInvariantElide";

  /** Whether loop-invariant shuffle elision is enabled (default true). */
  static boolean pureRecInvariantElideEnabled() {
    return Boolean.parseBoolean(System.getProperty(PURE_REC_INVARIANT_ELIDE_PROPERTY, "true"));
  }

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
    Set<String> out = new HashSet<>();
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

  /** Verdict for one same-module top-level {@code FUNCTION} closure. */
  record Verdict(boolean pureStack, boolean leaf, boolean pureSig, boolean wordResult,
      boolean pureRec) {
    static final Verdict NONE = new Verdict(false, false, false, false, false);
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

  private static boolean isRefKind(Rep.Kind k) {
    return k == Rep.Kind.LIFTED || k == Rep.Kind.UNLIFTED;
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
    BITOP
  }

  /** W16-5a: admission shape of one {@code $pure} primop. */
  private record PrimDef(PrimCat cat, Rep.Kind in0, Rep.Kind in1, Rep.Kind out, int bits) {}

  private static PrimDef def(PrimCat cat, Rep.Kind in0, Rep.Kind in1, Rep.Kind out) {
    return new PrimDef(cat, in0, in1, out, 0);
  }

  private static PrimDef bitop(Rep.Kind in, Rep.Kind out, int bits) {
    return new PrimDef(PrimCat.BITOP, in, Rep.Kind.INT, out, bits);
  }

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
   *   <li>Division, remainder, and overflow-carry primops stay rejected (a
   *   zero divisor would raise, which needs the explicit-stack path).</li>
   * </ul>
   */
  private static final Map<String, PrimDef> PURE_PRIMOPS = Map.ofEntries(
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
      Map.entry("bitReverse64#", bitop(Rep.Kind.WORD64, Rep.Kind.WORD64, 64)));

  /** W16-5a: binary lane-preserving primop to JVM arithmetic/bitop. */
  private static final Map<String, Consumer<CodeBuilder>> BINARY_EMIT = Map.ofEntries(
      Map.entry("+#", (Consumer<CodeBuilder>) CodeBuilder::ladd),
      Map.entry("-#", (Consumer<CodeBuilder>) CodeBuilder::lsub),
      Map.entry("*#", (Consumer<CodeBuilder>) CodeBuilder::lmul),
      Map.entry("plusInt64#", (Consumer<CodeBuilder>) CodeBuilder::ladd),
      Map.entry("subInt64#", (Consumer<CodeBuilder>) CodeBuilder::lsub),
      Map.entry("timesInt64#", (Consumer<CodeBuilder>) CodeBuilder::lmul),
      Map.entry("plusWord64#", (Consumer<CodeBuilder>) CodeBuilder::ladd),
      Map.entry("subWord64#", (Consumer<CodeBuilder>) CodeBuilder::lsub),
      Map.entry("timesWord64#", (Consumer<CodeBuilder>) CodeBuilder::lmul),
      Map.entry("and64#", (Consumer<CodeBuilder>) CodeBuilder::land),
      Map.entry("or64#", (Consumer<CodeBuilder>) CodeBuilder::lor),
      Map.entry("xor64#", (Consumer<CodeBuilder>) CodeBuilder::lxor));

  /** W16-5a: shift primop to JVM shift (the count is narrowed to int first). */
  private static final Map<String, Consumer<CodeBuilder>> SHIFT_EMIT = Map.of(
      "uncheckedIShiftL#", CodeBuilder::lshl,
      "uncheckedIShiftRA#", CodeBuilder::lshr,
      "uncheckedIShiftRL#", CodeBuilder::lushr,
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
    Map<String, Boolean> pure = new LinkedHashMap<>();
    Map<String, Boolean> leaf = new LinkedHashMap<>();
    Map<String, Boolean> sig = new LinkedHashMap<>();
    Map<String, Boolean> wordRes = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      pure.put(e.getKey(), true);
      leaf.put(e.getKey(), true);
      boolean s = pureSig(e.getValue());
      sig.put(e.getKey(), s);
      // The $pure worker returns a raw long for every non-reference result
      // (word and opaque 64-bit kinds alike, matching pureMt/Emitter, which
      // split lanes on isRef, not on isWordKind). Gating on isWordKind here
      // would type the INT64/WORD64 worker as returning Object while the
      // emitter leaves a long on the stack.
      Rep single = singleResult(e.getValue());
      wordRes.put(e.getKey(), s && single != null && !single.isRef());
    }
    boolean changed = true;
    while (changed) {
      changed = false;
      for (Map.Entry<String, Closure> e : fns.entrySet()) {
        Scan scan = new Scan(fns, pure, conFields);
        boolean ok = scan.expr(e.getValue().body(), scan.scopeFor(e.getValue()), new HashSet<>());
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
    Map<String, Rep> bodyLane = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      Scan probe = new Scan(fns, pure, conFields);
      bodyLane.put(e.getKey(), probe.laneOf(e.getValue().body(), probe.scopeFor(e.getValue())));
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
    Map<String, Boolean> rec = pureRecScc(fns, callers, pure, leaf, sig, bodyLane, blocked, conFields);
    Map<String, Verdict> out = new LinkedHashMap<>();
    for (String k : fns.keySet()) {
      out.put(k, new Verdict(pure.get(k), leaf.get(k), sig.get(k), wordRes.get(k), rec.get(k)));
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
      Function<String, List<Rep>> conFields) {
    Map<String, Boolean> rec = new LinkedHashMap<>();
    for (String k : fns.keySet()) {
      rec.put(k, false);
    }
    // Forward call edges restricted to same-module FUNCTION targets.
    Map<String, Set<String>> succ = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), fns, edges);
      succ.put(e.getKey(), edges);
    }
    // Candidate nodes for the SCC pass: pure, raw signature, lane-agreed,
    // unblocked. Everything else can never host a worker.
    Set<String> nodes = new HashSet<>();
    for (String k : fns.keySet()) {
      if (!Boolean.TRUE.equals(pure.get(k)) || !Boolean.TRUE.equals(sig.get(k))) {
        continue;
      }
      if (blocked.test(k)) {
        continue;
      }
      Rep declared = singleResult(fns.get(k));
      Rep lane = bodyLane.get(k);
      if (lane == null || declared == null || lane.isRef() != declared.isRef()) {
        continue;
      }
      // W16-5a: $pureRec admits word lanes only (raw long registers). A
      // reference result would thread live lifted closures through
      // speculative Java locals that the abort path discards, and absorbing
      // explicit-stack frames would break protected oracles that count them
      // (Wave14 ping/pong materializes every frame); lifted recursion keeps
      // the eager $direct path, for which $pure leaves already cover refs.
      if (lane.isRef()) {
        continue;
      }
      nodes.add(k);
    }
    Map<String, Integer> comp = strongComponents(nodes, succ);
    Map<Integer, Integer> compSize = new HashMap<>();
    for (int c : comp.values()) {
      compSize.put(c, compSize.getOrDefault(c, 0) + 1);
    }
    // A member is cyclic when its component is non-trivial or it calls itself.
    Map<String, Boolean> cyclic = new LinkedHashMap<>();
    for (String k : nodes) {
      boolean selfLoop = succ.getOrDefault(k, Set.of()).contains(k);
      cyclic.put(k, selfLoop || compSize.getOrDefault(comp.get(k), 0) > 1);
    }
    // Greatest fixpoint: a cyclic candidate stays admitted exactly when every
    // call target is a pure raw-signature leaf or a fellow admitted member.
    Map<String, Boolean> admit = new LinkedHashMap<>();
    for (String k : fns.keySet()) {
      admit.put(k, nodes.contains(k) && Boolean.TRUE.equals(cyclic.get(k)));
    }
    changedFixpoint(fns, succ, leaf, sig, blocked, comp, admit);
    if (!admit.containsValue(true)) {
      return rec;
    }
    // External-caller gate at SCC granularity: an SCC is emitted when any
    // member has a caller outside the SCC (a THUNK/CAF caller, a driver, or
    // a member of another SCC). A self-contained SCC keeps eager $direct.
    Map<String, Set<String>> callerSucc = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : callers.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), fns, edges);
      callerSucc.put(e.getKey(), edges);
    }
    Map<Integer, Boolean> compExternal = new HashMap<>();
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
      }
    }
    return rec;
  }

  /** Greatest-fixpoint pruning for {@code $pureRec} admission (see above). */
  private static void changedFixpoint(
      Map<String, Closure> fns,
      Map<String, Set<String>> succ,
      Map<String, Boolean> leaf,
      Map<String, Boolean> sig,
      Predicate<String> blocked,
      Map<String, Integer> comp,
      Map<String, Boolean> admit) {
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
          if (cm != null && cm.equals(ct)) {
            ok = Boolean.TRUE.equals(admit.get(t));
          } else {
            ok = Boolean.TRUE.equals(leaf.get(t))
                && Boolean.TRUE.equals(sig.get(t))
                && !blocked.test(t);
          }
          if (!ok) {
            admit.put(m, false);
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
    Map<String, Integer> index = new HashMap<>();
    Map<String, Integer> low = new HashMap<>();
    Map<String, Integer> comp = new HashMap<>();
    Deque<String> stack = new ArrayDeque<>();
    Set<String> onStack = new HashSet<>();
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
    List<Rep> rs = new ArrayList<>();
    for (Rep r : cl.typeReps()) {
      if (!r.isVoid()) {
        rs.add(r);
      }
    }
    return rs.size() == 1 ? rs.get(0) : null;
  }

  /** Whether the closure's signature fits the raw {@code $pure} convention. */
  private static boolean pureSig(Closure cl) {
    if (cl.args().size() > 6) {
      return false;
    }
    for (Binder a : cl.args()) {
      if (a.reps() == null || a.reps().size() != 1 || a.reps().get(0).isVoid()) {
        return false;
      }
      Rep.Kind k = a.reps().get(0).kind();
      if (!isWordKind(k) && !isOpaqueWordKind(k) && !isRefKind(k)) {
        return false;
      }
    }
    Rep r = singleResult(cl);
    if (r == null) {
      return false;
    }
    Rep.Kind k = r.kind();
    return isWordKind(k) || isOpaqueWordKind(k) || isRefKind(k);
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
    Set<String> out = new HashSet<>();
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

  /** One body scan: purity plus whether any call was seen. */
  private static final class Scan {
    final Map<String, Closure> fns;
    final Map<String, Boolean> pureNow;
    final Function<String, List<Rep>> conFields;
    boolean calls;

    Scan(Map<String, Closure> fns, Map<String, Boolean> pureNow,
        Function<String, List<Rep>> conFields) {
      this.fns = fns;
      this.pureNow = pureNow;
      this.conFields = conFields;
    }

    /** Scope seed: formals with their single reps. */
    Map<String, Rep> scopeFor(Closure cl) {
      Map<String, Rep> scope = new LinkedHashMap<>();
      for (Binder a : cl.args()) {
        if (a.reps() != null && a.reps().size() == 1 && !a.reps().get(0).isVoid()) {
          scope.put(a.id().key(), a.reps().get(0));
        }
      }
      return scope;
    }

    /** Word value of a numeric literal, or null. */
    Long litWord(Lit l) {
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

    /** Lane of an argument, or null when not a plain value. */
    Rep argRep(Arg a, Map<String, Rep> scope) {
      if (a instanceof VarArg va) {
        return scope.get(va.id().key());
      }
      if (a instanceof LitArg la) {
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
        return Boolean.TRUE.equals(pureNow.get(app.fun().key())) && rootConE(tc.body());
      }
      return false;
    }

    /** Lane produced by an expression, or null when not a plain value. */
    Rep laneOf(Expr e, Map<String, Rep> scope) {
      if (e instanceof LitE le) {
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
        return l.rec() ? null : laneOf(l.body(), scope);
      }
      if (e instanceof App app && app.args().isEmpty() && scope.containsKey(app.fun().key())) {
        return scope.get(app.fun().key());
      }
      if (e instanceof App app && fns.containsKey(app.fun().key())) {
        return singleResult(fns.get(app.fun().key()));
      }
      if (e instanceof CaseE c) {
        Rep lane = null;
        for (Alt a : c.alts()) {
          Rep r = laneOf(a.rhs(), scope);
          if (r == null) {
            return null;
          }
          if (lane == null) {
            lane = r;
          } else if (!lane.equals(r)) {
            return null;
          }
        }
        return lane;
      }
      return null;
    }

    boolean expr(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (e instanceof LitE l) {
        return litWord(l.lit()) != null;
      }
      if (e instanceof TickE t) {
        return expr(t.body(), scope, eval);
      }
      if (e instanceof ConE c) {
        return conApp(c.con().key(), c.args(), scope);
      }
      if (e instanceof OpE op) {
        return primOp(op, scope);
      }
      if (e instanceof App app) {
        return appRef(app, scope, eval);
      }
      if (e instanceof LetE l) {
        return let(l, scope, eval);
      }
      if (e instanceof CaseE c) {
        return kase(c, scope, eval);
      }
      return false;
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
      if (words == 2 && refs >= 1 && refs <= 3) {
        return true;
      }
      return false;
    }

    /** Lane of an argument's kind, or null when not a plain value. */
    private Rep.Kind argKind(Arg a, Map<String, Rep> scope) {
      Rep r = argRep(a, scope);
      return r == null || r.isVoid() ? null : r.kind();
    }

    boolean primOp(OpE op, Map<String, Rep> scope) {
      if (!"primop".equals(op.op().k())) {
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
      return switch (def.cat()) {
        case BINARY, CMP -> op.args().size() == 2
            && argKind(op.args().get(0), scope) == def.in0()
            && argKind(op.args().get(1), scope) == def.in1();
        case SHIFT -> op.args().size() == 2
            && argKind(op.args().get(0), scope) == def.in0()
            && argKind(op.args().get(1), scope) == Rep.Kind.INT;
        case CONV, NEGNOT, BITOP -> op.args().size() == 1
            && argKind(op.args().get(0), scope) == def.in0();
      };
    }

    boolean appRef(App app, Map<String, Rep> scope, Set<String> eval) {
      String key = app.fun().key();
      if (scope.containsKey(key)) {
        return app.args().isEmpty();
      }
      Closure tc = fns.get(key);
      if (tc == null) {
        return false;
      }
      calls = true;
      List<Binder> formals = tc.args();
      int need = 0;
      for (Binder b : formals) {
        if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
          return false;
        }
        need++;
      }
      if (app.args().size() != need) {
        return false;
      }
      for (int i = 0; i < need; i++) {
        Rep want = formals.get(i).reps().get(0);
        Rep got = argRep(app.args().get(i), scope);
        if (got == null || !got.equals(want)) {
          return false;
        }
      }
      return Boolean.TRUE.equals(pureNow.get(key));
    }

    boolean let(LetE l, Map<String, Rep> scope, Set<String> eval) {
      if (l.rec()) {
        return false;
      }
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
        scope.put(b.binder().id().key(), b.binder().reps().get(0));
        eval.add(b.binder().id().key());
      }
      return expr(l.body(), scope, eval);
    }

    boolean kase(CaseE c, Map<String, Rep> scope, Set<String> eval) {
      if (c.alts() == null || c.alts().isEmpty()) {
        return false;
      }
      if (!expr(c.scrut(), scope, eval)) {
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
      boolean scrutEval = evalOf(c.scrut(), scope, eval);
      if (scrutRep.isRef() && !scrutEval) {
        return false;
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
            return false;
          }
          if (a.lit() == null || litWord(a.lit()) == null) {
            return false;
          }
        } else {
          return false;
        }
      }
      if (!scrutRep.isRef() && !hasDefault) {
        return false;
      }
      if (scrutRep.isRef()) {
        for (Alt a : c.alts()) {
          if ("default".equals(a.c())) {
            continue;
          }
          if (!"data".equals(a.c())) {
            return false;
          }
          List<Rep> fields = conFields.apply(a.con().key());
          if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
            return false;
          }
          for (int i = 0; i < fields.size(); i++) {
            Rep f = fields.get(i);
            List<Rep> breps = a.binders().get(i).reps();
            if (f == null || f.isVoid() || breps == null || breps.size() != 1
                || breps.get(0).isVoid() || breps.get(0).isRef() != f.isRef()) {
              return false;
            }
          }
        }
        if (dataAlts >= 2 && !hasDefault) {
          return false;
        }
      }
      Rep lane = null;
      for (Alt a : c.alts()) {
        Map<String, Rep> inner = new LinkedHashMap<>(scope);
        Set<String> innerEval = new HashSet<>(eval);
        if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid() && scrutEval) {
          inner.put(c.binder().id().key(), c.binder().reps().get(0));
          innerEval.add(c.binder().id().key());
        }
        if ("data".equals(a.c()) && c.scrut() instanceof ConE sc
            && a.con() != null && a.con().key().equals(sc.con().key())) {
          for (int i = 0; i < a.binders().size() && i < sc.args().size(); i++) {
            Arg carg = sc.args().get(i);
            Rep cargRep = argRep(carg, inner);
            if (cargRep == null) {
              continue;
            }
            boolean cargEval = !cargRep.isRef();
            if (carg instanceof VarArg va) {
              cargEval = cargEval || innerEval.contains(va.id().key());
            } else {
              cargEval = true;
            }
            if (cargEval) {
              inner.put(a.binders().get(i).id().key(), cargRep);
              innerEval.add(a.binders().get(i).id().key());
            }
          }
        }
        if (!expr(a.rhs(), inner, innerEval)) {
          return false;
        }
        Rep r = laneOf(a.rhs(), inner);
        if (r == null) {
          return false;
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
   */
  record RecTarget(int label, List<Rep> params, boolean wordResult, boolean recursive) {}

  /**
   * W16-5a: linkage of one {@code $pureRec} worker: its own identity key,
   * formals (mutable locals for self-tail loop-back), the depth countdown
   * and shared abort-cell locals, one scratch int local for the quantum
   * path, and whether the result is a word.
   */
  record RecInfo(String selfKey, List<Rep> formalReps, List<Codegen.Local> formals,
      Codegen.Local depth, Codegen.Local flag, Codegen.Local tmp, boolean wordResult) {}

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
  }

  /**
   * Emit the body of a {@code b<N>$pure} worker: the formals are already
   * bound in the method locals; evaluate the closure body to one stack
   * value and return it. Only verdict-pure leaves reach here; anything else
   * fails loudly instead of emitting an unsound worker.
   */
  static void emitPure(Codegen.Method m, Closure cl, Ctx ctx, boolean wordResult)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    emitter.value(cl.body());
    if (wordResult) {
      m.cb.lreturn();
    } else {
      m.cb.areturn();
    }
  }

  /**
   * W16-5a: emit the body of a {@code b<N>$pureRec} worker. The method
   * signature is {@code (Fiber, formals.., int depth, int[] abort) ->
   * long/Object}. The body runs in tail position from a loop header: tail
   * calls within the SCC either loop back (self) or invoke the sibling
   * worker with {@code depth - 1} (mutual); non-tail calls pass
   * {@code depth - 1} and propagate the abort flag. Every abort path jumps
   * to the shared block at the end, which sets the flag and returns a
   * dummy value, so the root callsite can run the explicit-stack fallback.
   */
  static void emitPureRec(Codegen.Method m, Closure cl, Ctx ctx, RecInfo info)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    emitter.rec = info;
    emitter.loopHead = m.cb.newLabel();
    emitter.abortLab = m.cb.newLabel();
    m.cb.labelBinding(emitter.loopHead);
    emitter.tail(cl.body());
    m.cb.labelBinding(emitter.abortLab);
    emitter.emitAbort();
  }

  /** W16-5a: runtime linkage reachable from generated {@code $pureRec} bodies. */
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_JLONG = ClassDesc.of("java.lang.Long");
  private static final MethodTypeDesc MT_J_LONG_INT = MethodTypeDesc.of(CD_int, CD_long);
  private static final MethodTypeDesc MT_J_LONG_LONG = MethodTypeDesc.of(CD_long, CD_long);

  /** Value evaluator: leaves exactly one word/ref value on the stack. */
  private static final class Emitter {
    final Codegen.Method m;
    final Ctx ctx;
    final Map<String, Codegen.Local> env;
    /** W16-5a: non-null while emitting a {@code $pureRec} worker body. */
    RecInfo rec;
    /** W16-5a: loop header for self-tail backedges. */
    Label loopHead;
    /** W16-5a: shared abort block (sets the flag, returns a dummy value). */
    Label abortLab;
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

    Emitter(Codegen.Method m, Ctx ctx, Map<String, Codegen.Local> env) {
      this.m = m;
      this.ctx = ctx;
      this.env = env;
    }

    void loadLocal(Codegen.Local l) {
      if (l.ref()) {
        m.cb.aload(l.slot());
      } else {
        m.cb.lload(l.slot());
      }
    }

    void storeLocal(Codegen.Local l) {
      if (l.ref()) {
        m.cb.astore(l.slot());
      } else {
        m.cb.lstore(l.slot());
      }
    }

    void loadArg(Arg a) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        Codegen.Local l = env.get(va.id().key());
        if (l == null) {
          throw new Codegen.Failure("pure worker: local " + va.id() + " is not in scope");
        }
        loadLocal(l);
      } else if (a instanceof LitArg la) {
        m.cb.ldc(litWord(la.lit()));
      } else {
        throw new Codegen.Failure("pure worker: bad argument");
      }
    }

    static long litWord(Lit l) throws Codegen.Failure {
      if (!"number".equals(l.kind())) {
        throw new Codegen.Failure("pure worker: literal kind " + l.kind());
      }
      try {
        if ("int".equals(l.type()) || "int64".equals(l.type())) {
          return Long.parseLong(l.value());
        }
        if ("word".equals(l.type()) || "word64".equals(l.type())) {
          return Long.parseUnsignedLong(l.value());
        }
      } catch (NumberFormatException e) {
        throw new Codegen.Failure("pure worker: bad literal " + l.value());
      }
      throw new Codegen.Failure("pure worker: literal type " + l.type());
    }

    /** Evaluate {@code e} to one stack value of the lane the gate proved. */
    void value(Expr e) throws Codegen.Failure {
      if (e instanceof LitE l) {
        m.cb.ldc(litWord(l.lit()));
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
          throw new Codegen.Failure("pure worker: local " + app.fun() + " is not in scope");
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
        if (rec == null) {
          throw new Codegen.Failure("pure worker: unsupported expression");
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

    /** W16-5a: return the stack top as the {@code $pureRec} method result. */
    void returnResult() {
      if (rec.wordResult()) {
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

    /** W16-5a: return a dummy value on an abort unwind (flag already set). */
    void returnDummy() {
      if (rec.wordResult()) {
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
      m.cb.ldc(0);
      m.cb.ldc(1);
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
      RecTarget t = ctx.recTarget(app.fun().key());
      if (t == null) {
        throw new Codegen.Failure("pure worker: callee has no $pure worker: " + app.fun());
      }
      fuelQuantum();
      if (t.recursive()) {
        depthCheck();
        m.cb.aload(0);
        m.cb.aload(1);
        for (Arg a : app.args()) {
          loadArg(a);
        }
        m.cb.iload(rec.depth().slot());
        m.cb.ldc(1);
        m.cb.isub();
        loadLocal(rec.flag());
        m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pureRec",
            Codegen.pureRecMt(t.params(), t.wordResult()));
        flagPropagate();
        return;
      }
      m.cb.aload(0);
      m.cb.aload(1);
      for (Arg a : app.args()) {
        loadArg(a);
      }
      m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pure",
          Codegen.pureMt(t.params(), t.wordResult()));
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
     * written, so no later source can observe a clobbered value. Disabled
     * by {@code -Dghcjvm.pureRecInvariantElide=false} (legacy copy-all
     * shape). INV-STACK-003 holds: the invariant reference already lives
     * in the caller's JVM frame, so skipping its shuffle changes no live
     * state on any path, including the slow-path bounce.
     */
    void callTail(App app) throws Codegen.Failure {
      RecTarget t = ctx.recTarget(app.fun().key());
      if (t == null) {
        throw new Codegen.Failure("pure worker: callee has no $pure worker: " + app.fun());
      }
      if (!t.recursive()) {
        m.cb.aload(0);
        m.cb.aload(1);
        for (Arg a : app.args()) {
          loadArg(a);
        }
        m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pure",
            Codegen.pureMt(t.params(), t.wordResult()));
        returnResult();
        return;
      }
      if (app.fun().key().equals(rec.selfKey())) {
        if (app.args().size() != rec.formals().size()) {
          throw new Codegen.Failure("pure worker: self-tail arity mismatch");
        }
        // W21-5: snapshot non-invariant sources first (parallel-assignment
        // order), then write back. Invariant actuals need no temporary and
        // no write-back.
        List<Codegen.Local> tmps = new ArrayList<>();
        List<Boolean> invariant = new ArrayList<>();
        for (int i = 0; i < app.args().size(); i++) {
          if (pureRecInvariantElideEnabled() && isSelfLocal(app.args().get(i), rec.formals().get(i))) {
            tmps.add(null);
            invariant.add(true);
            continue;
          }
          invariant.add(false);
          Codegen.Local tmp = m.alloc(rec.formalReps().get(i).isRef());
          loadArg(app.args().get(i));
          storeLocal(tmp);
          tmps.add(tmp);
        }
        fuelQuantum();
        for (int i = 0; i < tmps.size(); i++) {
          if (invariant.get(i)) {
            continue;
          }
          loadLocal(tmps.get(i));
          storeLocal(rec.formals().get(i));
        }
        m.cb.goto_(loopHead);
        return;
      }
      fuelQuantum();
      depthCheck();
      m.cb.aload(0);
      m.cb.aload(1);
      for (Arg a : app.args()) {
        loadArg(a);
      }
      m.cb.iload(rec.depth().slot());
      m.cb.ldc(1);
      m.cb.isub();
      loadLocal(rec.flag());
      m.cb.invokevirtual(ctx.thisClass(), "b" + t.label() + "$pureRec",
          Codegen.pureRecMt(t.params(), t.wordResult()));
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
      m.cb.aload(1);
      m.cb.dup();
      m.cb.getfield(CD_FIBER, "fuel", CD_long);
      m.cb.lconst_1();
      m.cb.lsub();
      m.cb.putfield(CD_FIBER, "fuel", CD_long);
      m.cb.aload(1);
      m.cb.getfield(CD_FIBER, "fuel", CD_long);
      m.cb.lconst_0();
      m.cb.lcmp();
      Label cont = m.cb.newLabel();
      m.cb.ifgt(cont);
      abortIfSet("checking");
      abortIfSet("deliveringAsync");
      abortIfSet("allocLimitEnabled");
      abortIfSet("yieldToScheduler");
      m.cb.aload(1);
      m.cb.ldc((long) PURE_QUANTUM);
      m.cb.putfield(CD_FIBER, "fuel", CD_long);
      loadLocal(rec.flag());
      m.cb.ldc(1);
      m.cb.iaload();
      m.cb.ldc(PURE_QUANTUM);
      m.cb.iadd();
      m.cb.istore(rec.tmp().slot());
      loadLocal(rec.flag());
      m.cb.ldc(1);
      m.cb.iload(rec.tmp().slot());
      m.cb.iastore();
      m.cb.iload(rec.tmp().slot());
      m.cb.ldc(PURE_MAX_STEPS);
      m.cb.isub();
      m.cb.ifgt(abortLab);
      m.cb.labelBinding(cont);
    }

    /** W16-5a: bail out to the shared abort block when a fiber flag is set. */
    void abortIfSet(String field) {
      m.cb.aload(1);
      m.cb.getfield(CD_FIBER, field, CD_boolean);
      m.cb.ifne(abortLab);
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
     * depth guard amortizes. Disabled by {@code -Dghcjvm.pureRecAmortize=
     * false} (legacy per-call checks).
     */
    void depthCheck() {
      if (depthProven && pureRecAmortizeEnabled()) {
        return;
      }
      m.cb.iload(rec.depth().slot());
      m.cb.ifle(abortLab);
      if (pureRecAmortizeEnabled()) {
        depthProven = true;
      }
    }

    /** W16-5a: after a non-tail recursive call, unwind at once if it bailed out. */
    void flagPropagate() {
      Label ok = m.cb.newLabel();
      loadLocal(rec.flag());
      m.cb.ldc(0);
      m.cb.iaload();
      m.cb.ifeq(ok);
      returnDummy();
      m.cb.labelBinding(ok);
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
          Codegen.Local t = m.alloc(true);
          loadArg(args.get(i));
          storeLocal(t);
          refs.add(t);
        } else {
          Codegen.Local t = m.alloc(false);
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
      m.cb.ldc(ci);
      m.cb.aaload();
      List<ClassDesc> params = new ArrayList<>();
      params.add(Codegen.CD_INFO);
      for (Codegen.Local w : words) {
        loadLocal(w);
        params.add(CD_long);
      }
      for (Codegen.Local r : refs) {
        loadLocal(r);
        params.add(CD_Object);
      }
      m.cb.invokespecial(cls, "<init>",
          java.lang.constant.MethodTypeDesc.of(CD_void, params.toArray(new ClassDesc[0])));
      charge(fields);
    }

    void charge(List<Rep> fields) throws Codegen.Failure {
      long bytes = Codegen.constructorChargeBytes(fields);
      m.cb.aload(1);
      m.cb.ldc(bytes);
      m.cb.invokestatic(Codegen.CD_CHARGE, "chargeAfterSuccess", Codegen.MT_CHARGE_AFTER_SUCCESS);
    }

    void primOp(OpE op) throws Codegen.Failure {
      String name = op.op().name();
      PrimDef def = PURE_PRIMOPS.get(name);
      if (def == null) {
        throw new Codegen.Failure("pure worker: bad primop " + name);
      }
      switch (def.cat()) {
        case BINARY -> {
          Consumer<CodeBuilder> emit = BINARY_EMIT.get(name);
          if (emit == null) {
            throw new Codegen.Failure("pure worker: bad primop " + name);
          }
          loadArg(op.args().get(0));
          loadArg(op.args().get(1));
          emit.accept(m.cb);
        }
        case SHIFT -> {
          Consumer<CodeBuilder> emit = SHIFT_EMIT.get(name);
          if (emit == null) {
            throw new Codegen.Failure("pure worker: bad primop " + name);
          }
          // The shift count is an Int# lane; the JVM takes an int.
          loadArg(op.args().get(0));
          loadArg(op.args().get(1));
          m.cb.l2i();
          emit.accept(m.cb);
        }
        case CONV -> {
          // Conversions between word lanes are bitwise identities.
          loadArg(op.args().get(0));
        }
        case NEGNOT -> {
          loadArg(op.args().get(0));
          if (name.equals("negateInt64#")) {
            m.cb.lneg();
          } else if (name.equals("not64#")) {
            m.cb.ldc(-1L);
            m.cb.lxor();
          } else {
            throw new Codegen.Failure("pure worker: bad primop " + name);
          }
        }
        case CMP -> {
          // Unsigned lanes (WORD, WORD64) bias by MIN_VALUE so a signed
          // lcmp orders them; signed lanes (INT, INT64) compare directly.
          boolean unsigned =
              def.in0() == Rep.Kind.WORD || def.in0() == Rep.Kind.WORD64;
          if (unsigned) {
            Codegen.Local a = m.alloc(false);
            Codegen.Local b = m.alloc(false);
            loadArg(op.args().get(0));
            storeLocal(a);
            loadArg(op.args().get(1));
            storeLocal(b);
            loadLocal(a);
            m.cb.ldc(Long.MIN_VALUE);
            m.cb.lxor();
            loadLocal(b);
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
      }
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
            m.cb.ldc(1L << bits);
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
        throw new Codegen.Failure("pure worker: bad primop " + name);
      }
    }

    /** W16-5a: re-establish the canonical form of a narrow word-lane value. */
    void narrow(int bits) {
      if (bits == 64) {
        return;
      }
      m.cb.ldc((1L << bits) - 1);
      m.cb.land();
    }

    void cmpBranch(String name) throws Codegen.Failure {
      Label isTrue = m.cb.newLabel();
      Label end = m.cb.newLabel();
      switch (name) {
        case "==#", "eqInt64#", "eqWord64#" -> m.cb.ifeq(isTrue);
        case "/=#", "neInt64#", "neWord64#" -> m.cb.ifne(isTrue);
        case "<#", "ltInt64#", "ltWord64#" -> m.cb.iflt(isTrue);
        case "<=#", "leInt64#", "leWord64#" -> m.cb.ifle(isTrue);
        case ">#", "gtInt64#", "gtWord64#" -> m.cb.ifgt(isTrue);
        case ">=#", "geInt64#", "geWord64#" -> m.cb.ifge(isTrue);
        default -> throw new Codegen.Failure("pure worker: bad comparison " + name);
      }
      m.cb.ldc(0L);
      m.cb.goto_(end);
      m.cb.labelBinding(isTrue);
      m.cb.ldc(1L);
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

    void let(LetE l, boolean tail) throws Codegen.Failure {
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
        Codegen.Local t = m.alloc(b.binder().reps().get(0).isRef());
        storeLocal(t);
        keys.add(b.binder().id().key());
        prevs.add(env.put(b.binder().id().key(), t));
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
      }
    }

    void kase(CaseE c, boolean tail) throws Codegen.Failure {
      Rep scrutRep = c.altType() == null ? null : c.altType().rep();
      if (scrutRep == null || scrutRep.isVoid()) {
        throw new Codegen.Failure("pure worker: bad case scrutinee type");
      }
      if (!scrutRep.isRef()) {
        wordCase(c, tail);
        return;
      }
      dataCase(c, tail);
    }

    void wordCase(CaseE c, boolean tail) throws Codegen.Failure {
      value(c.scrut());
      Codegen.Local t = m.alloc(false);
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
        m.cb.ldc(litWord(lits.get(i).lit()));
        m.cb.lcmp();
        m.cb.ifeq(arms.get(i));
      }
      m.cb.goto_(dflt);
      // W21-5: alternatives are disjoint forks: each arm restarts from the
      // post-scrutinee proof (the scrutinee dominates every arm) and the
      // join keeps the proof only when every arm preserves it.
      boolean afterScrut = depthProven;
      boolean joinProven = true;
      for (int i = 0; i < lits.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        depthProven = afterScrut;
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
          altBody(c, a, t, tail);
          joinProven &= depthProven;
          break;
        }
      }
      depthProven = afterScrut && joinProven;
      // Tail arms return or loop back, so the join is unreachable on that
      // path; bind it anyway to keep the label table well-formed.
      m.cb.labelBinding(end);
    }

    void altBody(CaseE c, Alt a, Codegen.Local scrut, boolean tail) throws Codegen.Failure {
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        Codegen.Local t = m.alloc(c.binder().reps().get(0).isRef());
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

    void dataCase(CaseE c, boolean tail) throws Codegen.Failure {
      value(c.scrut());
      Codegen.Local t = m.alloc(true);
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
        throw new Codegen.Failure("pure worker: data case needs an alternative");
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
        m.cb.ldc(ctx.conTag(a.con().key()));
        Label next = i + 1 < datas.size() ? m.cb.newLabel() : dfltLabel;
        m.cb.if_icmpne(next);
        m.cb.goto_(arms.get(i));
        m.cb.labelBinding(next);
      }
      // W21-5: disjoint-constructor forks get the same save/restore
      // discipline as primitive alternatives (see wordCase).
      boolean afterScrutData = depthProven;
      boolean joinProvenData = true;
      for (int i = 0; i < datas.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        depthProven = afterScrutData;
        dataArm(c, t, datas.get(i), tail);
        joinProvenData &= depthProven;
        if (!tail) {
          m.cb.goto_(end);
        }
      }
      m.cb.labelBinding(dfltLabel);
      if (dflt != null) {
        depthProven = afterScrutData;
        altBody(c, dflt, t, tail);
        joinProvenData &= depthProven;
      }
      depthProven = afterScrutData && joinProvenData;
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
        Codegen.Local l = m.alloc(ref);
        storeLocal(l);
        added.add(a.binders().get(i).id().key());
        prevs.add(env.put(a.binders().get(i).id().key(), l));
      }
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        Codegen.Local t = m.alloc(c.binder().reps().get(0).isRef());
        loadLocal(scrut);
        storeLocal(t);
        added.add(c.binder().id().key());
        prevs.add(env.put(c.binder().id().key(), t));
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
      }
    }
  }
}
