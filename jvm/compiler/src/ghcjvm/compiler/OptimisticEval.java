// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.SpeculationProfiler;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.BiFunction;
import java.util.function.Function;

/**
 * W15-2 Ennals–Peyton Jones optimistic evaluation: static analysis deciding
 * whether a non-recursive {@code let} thunk may evaluate eagerly with zero
 * {@code Thunk} allocation.
 *
 * <p><b>Critical invariant (bottom preservation):</b> this analysis must never
 * turn a terminating program into a diverging, raising, or side-effecting
 * one. Every accepted shape is provably total, terminating, non-throwing and
 * side-effect-free; every doubted shape stays lazy. In particular the
 * analysis never accepts unguarded division/rem/quot (only {@link
 * #GUARDED_DIV_PRIMOPS} with a provably non-zero divisor), {@code raise#}
 * and friends,
 * array/addr reads, FFI/IO/STM/MVar primops, calls (Tier 1), recursion, or
 * self-references.
 *
 * <p>Tier 1 accepts total/cheap trees inline: boxed constructor allocation,
 * copies of already-evaluated references, and non-looping primitive cases
 * (at most {@link #TIER1_NODE_BUDGET} nodes) over already-evaluated values or
 * whitelisted total primops, plus single-constructor selectors whose
 * scrutinee constructor is statically proven. Tier 2 inlines one level of a
 * same-module pure helper call under {@link SpeculationProfiler#SPECULATION_BUDGET}
 * fuel and accepts the site only when the inlined tree is Tier-1 total;
 * anything else (a partial op, a nested call, an unevaluated inner thunk in
 * a strict position, fuel exhaustion) aborts cleanly back to the lazy
 * {@code Thunk} shape.
 *
 * <p>This class is pure analysis over JSTG plus small emission prechecks. It
 * never emits bytecode itself; {@code Codegen} revalidates every accepted
 * shape at emission and fails the compile on any mismatch, so a classifier
 * bug can only break compilation, never runtime semantics.
 *
 * <p>W20-3 guarded division: the six {@link #GUARDED_DIV_PRIMOPS} ops are
 * admitted like total primops when the divisor provably cannot be zero — a
 * non-zero literal divisor needs no guard — or when the divisor is an outer
 * available word local, in which case {@code Codegen} emits an inline
 * {@code divisor != 0} branch around the whole eager tree and allocates the
 * lazy {@code Thunk} on the zero path, so {@code divZeroError} laziness is
 * preserved bit-for-bit ({@code let x = quotInt# 1 0 in 42} still yields
 * {@code 42} without throwing). A literal-zero divisor, an inner-binder
 * divisor (not yet bound at the let-entry guard point), or any other shape
 * stays lazy.
 */
public final class OptimisticEval {
  private OptimisticEval() {}

  /** Tier-1 node budget: non-looping case trees above this size stay lazy. */
  public static final int TIER1_NODE_BUDGET = 12;

  /**
   * Wave 32A Tier-2 node budget: inlined unboxed-worker trees above this
   * size stay lazy. Numerically identical to {@link
   * SpeculationProfiler#SPECULATION_BUDGET} (16) by design; the separate
   * name keeps the Tier-2 validation budget pinned independently of the
   * Tier-1 budget above.
   */
  public static final int TIER2_NODE_BUDGET = 16;

  /**
   * w279-s2b bound: maximum distinct-callee head-call inlines in one Tier-2
   * chain (nested pure numeric wrappers f -> g -> h -> total tree). The
   * distinct-callee set forbids cycles and the final tree must still prove
   * Tier-1 total under {@link #TIER2_NODE_BUDGET}, so bottom is preserved.
   */
  public static final int MAX_TIER2_CHAIN = 4;

  /**
   * Master switch, on by default in production compilation, {@code ghcd} and
   * CLI {@code Codegen}: {@code -Dghcjvm.optimisticEval=false} keeps every
   * thunk lazy (the retired legacy escape hatch always reads as unset).
   * Read dynamically on every classification
   * (never cached in {@code <clinit>}) so in-JVM harnesses and {@code ghcd}
   * workers can toggle or A/B both modes in one JVM.
   */
  public static boolean isEnabled() {
    String v = System.getProperty("ghcjvm.optimisticEval", "true");
    // W287 monomorphic fastpath: still read dynamically on every call
    // (in-JVM harnesses toggle the property in one JVM, so caching the
    // verdict in <clinit> would break that contract), but the dominant
    // unset/default shape is the interned literal "true" itself, so an
    // identity hit skips parseBoolean's equalsIgnoreCase scan. Every
    // other string (dynamically built "true", "false", garbage) rides
    // the unchanged parseBoolean verdict bit-for-bit.
    return v == "true" || Boolean.parseBoolean(v);
  }

  /** Classification outcome for one thunk right-hand side. */
  public enum Outcome {
    /** Provably total/cheap: evaluate inline, no {@code Thunk} allocated. */
    EAGER_TIER1,
    /** One-level pure-helper inline proved total within budget: evaluate inline. */
    EAGER_TIER2,
    /** Anything else: keep the lazy {@code Thunk} shape. */
    LAZY
  }

  /**
   * Wave 33E: a runtime check the emitter must prove before running an
   * otherwise-unevaluated eager tree. {@code conOrNull != null} is a {@code
   * ConGuard}: at runtime {@code var} must be an evaluated {@code Con} of
   * exactly that constructor's shape and {@code Info}; {@code conOrNull ==
   * null} is a {@code WhnfGuard}: at runtime {@code var} must be non-null
   * and not a {@code Thunk}. A guarded tree never forces the guarded
   * variable on the fallback path, so bottom is preserved bit-for-bit.
   */
  public record RuntimeGuard(Ident var, Ident conOrNull) {}

  /** Max distinct runtime guards emitted around one eager tree (branch budget). */
  public static final int MAX_RUNTIME_GUARDS = 2;

  /**
   * w284-s6a canonical guard plan: the exact guards {@code Codegen} emits,
   * tightened so no branch is wasted. Duplicates collapse by variable key;
   * a constructor guard subsumes a WHNF guard on the same variable (one
   * {@code instanceof}+info check replaces both); cheap WHNF guards sort
   * before constructor guards so the likeliest miss fails fastest, then by
   * key for deterministic emission. Fail-closed: a null list/entry/var,
   * conflicting constructors on one variable, or more than
   * {@link #MAX_RUNTIME_GUARDS} distinct variables yield the empty plan
   * (caller stays lazy / emits no guard branches). Pure checks only --
   * reordering never forces a guarded variable.
   */
  public static List<RuntimeGuard> canonicalRuntimeGuards(List<RuntimeGuard> guards) {
    if (guards == null) {
      return List.of();
    }
    // W287 small-plan fastpath: the dominant shapes carry at most
    // MAX_RUNTIME_GUARDS entries, so the map + list + sort + copy below
    // allocated four objects (and a comparator lambda) to canonicalize
    // one or two records. canonicalSmallGuards returns the identical
    // plan (same validation, merge, conflict, and ordering verdicts)
    // with zero allocation beyond the immutable result list; larger
    // inputs keep the general map path unchanged.
    if (guards.size() <= MAX_RUNTIME_GUARDS) {
      return canonicalSmallGuards(guards);
    }
    Map<String, RuntimeGuard> byKey = new LinkedHashMap<>();
    for (RuntimeGuard g : guards) {
      // W295: a null-key constructor guard fails closed like a null var;
      // proposeGuard dereferences con keys when merging duplicates.
      if (g == null || g.var() == null || g.var().key() == null
          || (g.conOrNull() != null && g.conOrNull().key() == null)) {
        return List.of();
      }
      if (!proposeGuard(byKey, g.var(), g.conOrNull())) {
        return List.of();
      }
    }
    if (byKey.isEmpty() || byKey.size() > MAX_RUNTIME_GUARDS) {
      return List.of();
    }
    List<RuntimeGuard> out = new ArrayList<>(byKey.values());
    out.sort((a, b) -> {
      int c = Boolean.compare(a.conOrNull() != null, b.conOrNull() != null);
      return c != 0 ? c : a.var().key().compareTo(b.var().key());
    });
    return List.copyOf(out);
  }

  /**
   * Zero-map canonicalization for plans of at most {@link
   * #MAX_RUNTIME_GUARDS} entries (the only sizes the fastpath above
   * routes here). Verdict-identical to the map path: a null entry,
   * variable, or key fails closed to the empty plan; duplicate keys
   * merge exactly like {@link #proposeGuard} (a constructor guard
   * subsumes a WHNF guard, keeping the upgrading entry's variable;
   * conflicting constructors empty the plan); distinct keys sort WHNF
   * before constructor, then by key. Distinct-count overflow cannot
   * occur at this size, so no size check is needed.
   */
  private static List<RuntimeGuard> canonicalSmallGuards(List<RuntimeGuard> guards) {
    if (guards.isEmpty()) {
      return List.of();
    }
    RuntimeGuard a = guards.get(0);
    if (a == null || a.var() == null || a.var().key() == null
        || (a.conOrNull() != null && a.conOrNull().key() == null)) {
      return List.of();
    }
    if (guards.size() == 1) {
      return List.of(a);
    }
    RuntimeGuard b = guards.get(1);
    if (b == null || b.var() == null || b.var().key() == null
        || (b.conOrNull() != null && b.conOrNull().key() == null)) {
      return List.of();
    }
    String ka = a.var().key();
    String kb = b.var().key();
    if (ka.equals(kb)) {
      if (a.conOrNull() != null && b.conOrNull() != null
          && !a.conOrNull().key().equals(b.conOrNull().key())) {
        return List.of();
      }
      if (a.conOrNull() == null && b.conOrNull() != null) {
        return List.of(new RuntimeGuard(b.var(), b.conOrNull()));
      }
      return List.of(a);
    }
    boolean aCon = a.conOrNull() != null;
    boolean bCon = b.conOrNull() != null;
    if (aCon != bCon) {
      return aCon ? List.of(b, a) : List.of(a, b);
    }
    return ka.compareTo(kb) <= 0 ? List.of(a, b) : List.of(b, a);
  }

  /**
   * Outcome plus a short machine-readable reason, recorded per site for
   * tests. An eager decision carries the exact tree to emit: the original
   * body for Tier 1, the inlined tree for Tier 2 (the original call must
   * never be emitted). A guarded eager decision additionally carries the
   * runtime checks the emitter must prove (empty for unconditional trees).
   */
  public record Decision(Outcome outcome, String reason, Expr tree,
      List<RuntimeGuard> runtimeGuards) {
    public Decision(Outcome outcome, String reason, Expr tree) {
      this(outcome, reason, tree, List.of());
    }

    public boolean eager() {
      return outcome() != Outcome.LAZY;
    }

    static Decision tier1(String reason, Expr body) {
      return new Decision(Outcome.EAGER_TIER1, "tier1:" + reason, body);
    }

    static Decision tier2(String reason, Expr inlined) {
      return new Decision(Outcome.EAGER_TIER2, "tier2:" + reason, inlined);
    }

    static Decision lazy(String reason) {
      return new Decision(Outcome.LAZY, "lazy:" + reason, null);
    }
  }

  /**
   * Compiler-side context for one classification. All binder keys are
   * {@link Ident#key()} strings.
   *
   * @param selfKey the thunk binder itself (any occurrence aborts to lazy)
   * @param availableKeys locals bound and initialized at the emission point
   *     (outer scope plus earlier same-group binds; later siblings excluded)
   * @param evaluatedKeys the subset of {@code availableKeys} proven WHNF
   *     (slots in {@code knownWhnf} plus earlier eager slots)
   * @param refOf bank of each available local (true = reference lane)
   * @param ctorOf statically proven constructor per binder key (resolved
   *     through the live slot, so shadowing stays sound), or null when
   *     unknown; extended as eager slots emit in bind order
   * @param ctors document constructor descriptors
   * @param callees same-module admitted top-level FUNCTION bodies by key
   *     (Tier-2 inline candidates; null when unknown)
   * @param staticRefs non-local binder keys naming admitted program bindings
   *     or nullary constructors (a static load stays total)
   * @param siteKey stable per-site key for speculation accounting
   */
  public record Ctx(
      String selfKey,
      Set<String> availableKeys,
      Set<String> evaluatedKeys,
      Map<String, Boolean> refOf,
      Function<String, Ident> ctorOf,
      Map<String, Constructor> ctors,
      Function<String, Closure> callees,
      Set<String> staticRefs,
      String siteKey,
      Function<String, Set<Integer>> whnfFieldsOf,
      BiFunction<String, Integer, String> fieldCtorOf) {
    public Ctx(
        String selfKey,
        Set<String> availableKeys,
        Set<String> evaluatedKeys,
        Map<String, Boolean> refOf,
        Function<String, Ident> ctorOf,
        Map<String, Constructor> ctors,
        Function<String, Closure> callees,
        Set<String> staticRefs,
        String siteKey) {
      this(selfKey, availableKeys, evaluatedKeys, refOf, ctorOf, ctors, callees, staticRefs,
          siteKey, k -> Set.of(), (k, i) -> null);
    }
  }

  /**
   * Provably total, terminating, non-throwing, side-effect-free primops.
   * Integer/word/float/char/double add, sub, mul, neg, abs, bitwise ops,
   * shifts, comparisons, bit-cast and narrowing/widening conversions. Never
   * division/rem/quot/mod, never {@code raise#} and friends, never
   * {@code tagToEnum#} (needs a range proof the emitter cannot reuse), never
   * float/double-to-int conversions (platform saturation), never array/addr
   * reads, never FFI/IO/STM/MVar. A use-site guard additionally requires a
   * usable spec with no custom handler and no control effect, so a name that
   * does not lower through the plain straight-line emitter can never pass.
   */
  private static final Set<String> TOTAL_PRIMOPS = Set.of(
      "+#", "-#", "*#", "negateInt#", "notI#", "andI#", "orI#", "xorI#",
      "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
      "==#", "/=#", "<#", "<=#", ">#", ">=#", "int2Word#", "chr#",
      "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#", "not#",
      "uncheckedShiftL#", "uncheckedShiftRL#",
      "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#", "word2Int#",
      "ord#", "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#",
      "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "negateFloat#", "fabsFloat#",
      "sqrtFloat#",
      "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#",
      "castFloatToWord32#", "castWord32ToFloat#",
      "+##", "-##", "*##", "/##", "negateDouble#", "fabsDouble#", "sqrtDouble#",
      "==##", "/=##", "<##", "<=##", ">##", ">=##",
      "castDoubleToWord64#", "castWord64ToDouble#",
      "plusInt8#", "subInt8#", "timesInt8#", "negateInt8#",
      "andInt8#", "orInt8#", "xorInt8#", "notInt8#",
      "uncheckedShiftLInt8#", "uncheckedShiftRAInt8#", "uncheckedShiftRLInt8#",
      "eqInt8#", "neInt8#", "ltInt8#", "leInt8#", "gtInt8#", "geInt8#",
      "plusInt16#", "subInt16#", "timesInt16#", "negateInt16#",
      "andInt16#", "orInt16#", "xorInt16#", "notInt16#",
      "uncheckedShiftLInt16#", "uncheckedShiftRAInt16#", "uncheckedShiftRLInt16#",
      "eqInt16#", "neInt16#", "ltInt16#", "leInt16#", "gtInt16#", "geInt16#",
      "plusInt32#", "subInt32#", "timesInt32#", "negateInt32#",
      "andInt32#", "orInt32#", "xorInt32#", "notInt32#",
      "uncheckedShiftLInt32#", "uncheckedShiftRAInt32#", "uncheckedShiftRLInt32#",
      "eqInt32#", "neInt32#", "ltInt32#", "leInt32#", "gtInt32#", "geInt32#",
      "plusInt64#", "subInt64#", "timesInt64#", "negateInt64#",
      "and64#", "or64#", "xor64#", "not64#",
      "uncheckedIShiftL64#", "uncheckedIShiftRL64#", "uncheckedIShiftRA64#",
      "eqInt64#", "neInt64#", "ltInt64#", "leInt64#", "gtInt64#", "geInt64#",
      "plusWord8#", "subWord8#", "timesWord8#",
      "andWord8#", "orWord8#", "xorWord8#", "notWord8#",
      "uncheckedShiftLWord8#", "uncheckedShiftRLWord8#",
      "eqWord8#", "neWord8#", "ltWord8#", "leWord8#", "gtWord8#", "geWord8#",
      "plusWord16#", "subWord16#", "timesWord16#",
      "andWord16#", "orWord16#", "xorWord16#", "notWord16#",
      "uncheckedShiftLWord16#", "uncheckedShiftRLWord16#",
      "eqWord16#", "neWord16#", "ltWord16#", "leWord16#", "gtWord16#", "geWord16#",
      "plusWord32#", "subWord32#", "timesWord32#",
      "andWord32#", "orWord32#", "xorWord32#", "notWord32#",
      "uncheckedShiftLWord32#", "uncheckedShiftRLWord32#",
      "eqWord32#", "neWord32#", "ltWord32#", "leWord32#", "gtWord32#", "geWord32#",
      "plusWord64#", "subWord64#", "timesWord64#",
      "uncheckedShiftLWord64#", "uncheckedShiftRLWord64#",
      "eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#",
      "intToInt8#", "intToInt16#", "intToInt32#", "intToInt64#",
      "int8ToInt#", "int16ToInt#", "int32ToInt#", "int64ToInt#",
      "wordToWord8#", "wordToWord16#", "wordToWord32#", "wordToWord64#",
      "word8ToWord#", "word16ToWord#", "word32ToWord#", "word64ToWord#",
      "int8ToWord8#", "int16ToWord16#", "int32ToWord32#", "int64ToWord64#",
      "word8ToInt8#", "word16ToInt16#", "word32ToInt32#", "word64ToInt64#",
      "narrow8Int#", "narrow16Int#", "narrow32Int#",
      "narrow8Word#", "narrow16Word#", "narrow32Word#");

  /** True for primops the analysis may treat as total straight-line steps. */
  public static boolean isTotalPrimop(String name) {
    return TOTAL_PRIMOPS.contains(name);
  }

  /**
   * W20-3: integer division/remainder primops admissible ONLY with a
   * provably non-zero divisor — a non-zero literal (no guard needed) or an
   * outer available word local ({@code Codegen} emits an inline {@code
   * divisor != 0} branch with a lazy-{@code Thunk} fallback). A literal-zero
   * divisor stays lazy so {@code divZeroError} bottom is preserved. The
   * 64-bit {@code Int64#} names are listed for the contract even where this
   * backend lowers them through other families: admission additionally
   * requires a binary word-lane {@link Primops.Spec}, so unregistered names
   * stay inert and lazy.
   */
  static final Set<String> GUARDED_DIV_PRIMOPS = Set.of(
      "quotInt#", "remInt#", "quotInt64#", "remInt64#", "quotWord#", "remWord#");

  /** True for the W20-3 guarded-division primops (divisor proof required). */
  public static boolean isGuardedDivPrimop(String name) {
    return GUARDED_DIV_PRIMOPS.contains(name);
  }

  /**
   * True for a divisor literal that provably cannot be zero (a {@code
   * number} literal parsing to a non-zero value in its own lane). Anything
   * else — zero, unparseable, or a non-number literal — is not a proof and
   * stays lazy.
   */
  public static boolean isNonZeroDivisorLit(Lit lit) {
    if (lit == null || !"number".equals(lit.kind()) || lit.value() == null) {
      return false;
    }
    try {
      if (lit.type() != null && lit.type().startsWith("word")) {
        return Long.parseUnsignedLong(lit.value()) != 0L;
      }
      return Long.parseLong(lit.value()) != 0L;
    } catch (NumberFormatException e) {
      return false;
    }
  }

  /**
   * Classify one thunk right-hand side: Tier 1 first, then Tier-2 head-call
   * speculation, else lazy. Never throws: unexpected shapes stay lazy.
   */
  public static Decision classify(Expr body, Ctx ctx) {
    try {
      if (!isEnabled()) {
        return Decision.lazy("disabled");
      }
      if (mentions(body, ctx.selfKey())) {
        return Decision.lazy("self-reference");
      }
      int[] fuel = {TIER1_NODE_BUDGET};
      if (isEagerRef(body, Map.of(), ctx, fuel)) {
        return Decision.tier1("total-tree", body);
      }
      Decision integerLet = classifyIntegerLet(body, ctx);
      if (integerLet != null) {
        return integerLet;
      }
      // B3 two-level Tier-2 speculation, extended w279-s2b to a bounded
      // distinct-callee chain (f -> g -> h -> total tree, at most
      // MAX_TIER2_CHAIN inlines): every level re-checks self-reference and
      // the final tree must still prove Tier-1 total under the same node
      // budget, so bottom is preserved exactly as for one level. A callee
      // already inlined in this chain never inlines again (a recursive
      // helper re-inline would merely restate the same call), and anything
      // partial falls through to guarded Tier-1, else lazy.
      boolean[] speculated = {false};
      Decision chained = tier2Chain(body, ctx, speculated);
      if (chained != null) {
        return chained;
      }
      // w279-s2b: let-bound nested helper consumed by a scrutinee
      // (let t = g x in case t of ...): peel the binding into the
      // scrutinee, then run the same bounded chain on the result. Any
      // other use of the bound variable keeps it free in the peeled tree,
      // so the Tier-1 proof fails closed to lazy.
      Expr peeled = peelLetCall(body, ctx);
      if (peeled != null) {
        speculated[0] = true;
        int[] peelFuel = {TIER2_NODE_BUDGET};
        if (isEagerRef(peeled, Map.of(), ctx, peelFuel)) {
          return Decision.tier2("speculated-total", peeled);
        }
        Decision letChained = tier2Chain(peeled, ctx, speculated);
        if (letChained != null) {
          return letChained;
        }
      }
      boolean speculatedAny = speculated[0];
      // Wave 33E: runtime-WHNF-guarded Tier-1. The tree is total provided
      // one or two outer locals are WHNF (or a proven constructor) at
      // runtime; the emitter checks each guard around the eager tree and
      // allocates the lazy Thunk on any miss, so bottom is preserved.
      Decision guarded = classifyGuardedTier1(body, ctx);
      if (guarded != null) {
        return guarded;
      }
      return Decision.lazy(!speculatedAny ? "non-total-shape" : "speculation-abort");
    } catch (RuntimeException e) {
      return Decision.lazy("analysis-error");
    }
  }

  /**
   * w279-s2b: bounded distinct-callee Tier-2 head-chain. Inlines the head
   * call up to {@link #MAX_TIER2_CHAIN} times, re-checking self-reference
   * and Tier-1 totality at every level; returns the eager decision, a
   * self-reference lazy decision, or null (partial chain; caller falls
   * through). {@code speculated[0]} records whether any inline happened.
   */
  private static Decision tier2Chain(Expr start, Ctx ctx, boolean[] speculated) {
    Set<String> seen = new HashSet<>();
    String headKey = headCalleeKey(start);
    if (headKey != null) {
      seen.add(headKey);
    }
    Expr inlined = inlineHeadCall(start, ctx);
    int inlines = 0;
    while (inlined != null) {
      speculated[0] = true;
      inlines++;
      if (mentions(inlined, ctx.selfKey())) {
        return Decision.lazy("speculation-self");
      }
      int[] fuel2 = {TIER2_NODE_BUDGET};
      if (isEagerRef(inlined, Map.of(), ctx, fuel2)) {
        return inlines == 1 && headKey != null
            ? Decision.tier2("speculated-total", inlined)
            : Decision.tier2("speculated-total-chained", inlined);
      }
      if (inlines >= MAX_TIER2_CHAIN) {
        return null;
      }
      String nextHead = headCalleeKey(inlined);
      if (nextHead == null || !seen.add(nextHead)) {
        return null;
      }
      inlined = inlineHeadCall(inlined, ctx);
    }
    return null;
  }

  /**
   * w279-s2b: peel a single non-recursive let-bound saturated helper call
   * consumed as a case scrutinee into the scrutinee position
   * ({@code let t = g x in case t of alts} becomes {@code case g-body of
   * alts} with actuals substituted). Returns null for every other shape;
   * soundness is discharged by the caller's Tier-1 proof of the peeled
   * tree (any surviving use of the bound variable stays free and refuses).
   */
  private static Expr peelLetCall(Expr body, Ctx ctx) {
    if (ctx.callees() == null || !(body instanceof LetE let) || let.rec()
        || let.noEscape() || let.binds().size() != 1) {
      return null;
    }
    Bind b = let.binds().get(0);
    // JSTG let binds pend only Closure/ConRhs: a let-bound call is a
    // zero-argument Closure whose body is the saturated App.
    if (!(b.rhs() instanceof Closure thunk) || !thunk.args().isEmpty()
        || !(thunk.body() instanceof App app) || app.args().isEmpty()) {
      return null;
    }
    Closure callee = ctx.callees().apply(app.fun().key());
    if (callee == null) {
      return null;
    }
    // w280-s2b: a let-bound strict multi-field helper consumed by a
    // multi case peels like the single-lane shape (result lanes must
    // match the arm binders; the peeled tree still proves total).
    boolean allowMulti = let.body() instanceof CaseE mc && mc.altType() != null
        && "multi".equals(mc.altType().t()) && multiWordLanes(callee) != null
        && multiArmMatches(mc, multiWordLanes(callee));
    Map<String, Arg> subst = matchFormals(callee, app.args(), ctx, false, allowMulti);
    if (subst == null) {
      return null;
    }
    if (!(let.body() instanceof CaseE c) || !(c.scrut() instanceof App s)
        || !s.args().isEmpty() || !s.fun().key().equals(b.binder().id().key())) {
      return null;
    }
    List<String> shadow = new ArrayList<>();
    if (isValueBinder(c.binder())) {
      shadow.add(c.binder().id().key());
    }
    int[] budget = {SpeculationProfiler.SPECULATION_BUDGET};
    Expr scrut = substExpr(callee.body(), subst, shadow, budget);
    if (scrut == null) {
      return null;
    }
    return new CaseE(scrut, c.binder(), c.altType(), c.alts());
  }

  /**
   * Wave 33E: admit an eager tree guarded by at most two runtime WHNF
   * checks over otherwise-unevaluated outer locals. Returns the eager
   * decision, or null when no 1..2-guard cover admits the tree (the caller
   * stays lazy).
   */
  private static Decision classifyGuardedTier1(Expr body, Ctx ctx) {
    Map<String, RuntimeGuard> guards = new LinkedHashMap<>();
    if (!collectGuards(body, ctx, guards)) {
      return null;
    }
    // W287: collectGuards already merged duplicates through
    // proposeGuard, so an over-budget distinct count canonicalizes to
    // the empty plan by construction; refusing here skips the values
    // copy plus the canonical map/sort on every over-budget attempt.
    // At or under budget, List.copyOf shares the small-plan fastpath.
    if (guards.size() > MAX_RUNTIME_GUARDS) {
      return null;
    }
    List<RuntimeGuard> canonical = canonicalRuntimeGuards(List.copyOf(guards.values()));
    if (canonical.isEmpty()) {
      return null;
    }
    Map<String, Alias> guardedEnv = new HashMap<>();
    for (RuntimeGuard g : canonical) {
      guardedEnv.put(g.var().key(),
          new Alias(false, true, g.conOrNull() == null ? null : g.conOrNull().key(),
              Set.of(), Map.of()));
    }
    int[] gfuel = {TIER1_NODE_BUDGET};
    if (isEagerRef(body, guardedEnv, ctx, gfuel)) {
      return new Decision(Outcome.EAGER_TIER1, "tier1:guarded-whnf", body, canonical);
    }
    return null;
  }

  /**
   * Wave 33E: walk a thunk body collecting runtime-guard candidates over
   * unevaluated outer local references. Every bare variable use and every
   * algebraic-case scrutinee over such a variable proposes a guard (a
   * {@code ConGuard} when a single-constructor dispatch proves the exact
   * constructor shape, else a {@code WhnfGuard}); constructor arguments and
   * saturated calls never propose. Conflicting constructor proofs on one
   * variable abort to lazy (returns false).
   */
  private static boolean collectGuards(Expr e, Ctx ctx, Map<String, RuntimeGuard> out) {
    if (e instanceof App app && app.args().isEmpty()) {
      if (!isGuardedCandidate(app.fun(), ctx)) {
        return true;
      }
      return proposeGuard(out, app.fun(), null);
    }
    if (e instanceof CaseE c && c.scrut() instanceof App s && s.args().isEmpty()) {
      if (isGuardedCandidate(s.fun(), ctx) && ("alg".equals(c.altType().t())
          || "poly".equals(c.altType().t()))) {
        List<Alt> datas = new ArrayList<>();
        Alt deflt = null;
        for (Alt alt : c.alts()) {
          if (alt.c().equals("data")) {
            datas.add(alt);
          } else if (alt.c().equals("default")) {
            if (deflt != null) {
              return true;
            }
            deflt = alt;
          } else {
            return true;
          }
        }
        if ("alg".equals(c.altType().t())
            && datas.size() == 1 && deflt == null && datas.get(0).con() != null) {
          Constructor desc;
          try {
            desc = ctx.ctors().get(datas.get(0).con().key());
          } catch (RuntimeException ex) {
            return true;
          }
          if (desc != null && desc.unboxed() == null && desc.fieldReps() != null) {
            boolean voidField = false;
            int nw = 0;
            int nr = 0;
            for (Rep fr : desc.fieldReps()) {
              if (fr == null || fr.isVoid()) {
                voidField = true;
                break;
              }
              if (fr.isRef()) {
                nr++;
              } else {
                nw++;
              }
            }
            if (!voidField && ghcjvm.rts.Con.shape(nw, nr) != ghcjvm.rts.Con.Shape.N) {
              if (!proposeGuard(out, s.fun(), datas.get(0).con())) {
                return false;
              }
            } else if (!proposeGuard(out, s.fun(), null)) {
              return false;
            }
          } else if (!proposeGuard(out, s.fun(), null)) {
            return false;
          }
        } else if (datas.isEmpty() && deflt != null) {
          if (!proposeGuard(out, s.fun(), null)) {
            return false;
          }
        }
      }
      for (Alt alt : c.alts()) {
        if (!collectGuards(alt.rhs(), ctx, out)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof CaseE c2) {
      for (Alt alt : c2.alts()) {
        if (!collectGuards(alt.rhs(), ctx, out)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE let) {
      return collectGuards(let.body(), ctx, out);
    }
    return true;
  }

  /** True for an outer local reference not yet proven evaluated. */
  private static boolean isGuardedCandidate(Ident var, Ctx ctx) {
    return var.isLocal()
        && ctx.availableKeys().contains(var.key())
        && Boolean.TRUE.equals(ctx.refOf().get(var.key()))
        && !ctx.evaluatedKeys().contains(var.key());
  }

  /**
   * Record a guard, merging with any existing guard on the same variable:
   * {@code null + con} upgrades to {@code con}; two different constructors
   * abort (returns false).
   */
  private static boolean proposeGuard(Map<String, RuntimeGuard> out, Ident var, Ident conOrNull) {
    RuntimeGuard prev = out.get(var.key());
    if (prev == null) {
      out.put(var.key(), new RuntimeGuard(var, conOrNull));
      return true;
    }
    if (prev.conOrNull() == null && conOrNull == null) {
      return true;
    }
    if (prev.conOrNull() != null && conOrNull != null
        && prev.conOrNull().key().equals(conOrNull.key())) {
      return true;
    }
    if (prev.conOrNull() == null) {
      out.put(var.key(), new RuntimeGuard(var, conOrNull));
      return true;
    }
    if (conOrNull == null) {
      return true;
    }
    return false;
  }

  /** Value knowledge for case binders inside the analysed tree. */
  private record Alias(boolean word, boolean evaluated, String ctorKey, Set<Integer> whnfFields,
      Map<Integer, String> fieldCtors) {
    Alias(boolean word, String ctorKey) {
      this(word, true, ctorKey, Set.of(), Map.of());
    }
  }

  // ---------------------------------------------------------- Tier-1 trees

  /**
   * True when {@code e} evaluates to a lifted value with no divergence,
   * throw, suspension or effects, given {@code env} binder knowledge.
   * Consumes {@code fuel[0]} per node; exhaustion fails (stays lazy).
   */
  private static boolean isEagerRef(Expr e, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (e instanceof ConE con) {
      return isEagerCon(con, env, ctx);
    }
    if (e instanceof App app) {
      if (!app.args().isEmpty()) {
        return isEagerUndersatPap(app, env, ctx);
      }
      Alias a = env.get(app.fun().key());
      if (a != null) {
        return !a.word() && a.evaluated();
      }
      if (!app.fun().isLocal()) {
        // A static constructor worker load is total; any other non-local
        // (CAF, function) stays lazy.
        if (!ctx.staticRefs().contains(app.fun().key())) {
          return false;
        }
        try {
          Constructor cdesc = ctx.ctors().get(Admission.conKeyOfWorker(app.fun()));
          return cdesc != null && cdesc.unboxed() == null
              && cdesc.fieldReps() != null && cdesc.fieldReps().isEmpty();
        } catch (RuntimeException ex) {
          return false;
        }
      }
      if (!ctx.evaluatedKeys().contains(app.fun().key())) {
        return false;
      }
      Boolean ref = ctx.refOf().get(app.fun().key());
      return Boolean.TRUE.equals(ref);
    }
    if (e instanceof LetE let) {
      return isEagerConLet(let, env, ctx, fuel);
    }
    if (e instanceof CaseE c) {
      return isEagerCase(c, env, ctx, fuel);
    }
    return false;
  }

  /**
   * Wave 33E: a partial application {@code f a b} with {@code 0 < args <
   * callee formals} never invokes {@code f}: it constructs a WHNF {@code
   * Pap}. Admit it when the same-module callee is known, no formal (supplied
   * or remaining) is void, and every supplied actual matches its formal's
   * bank. Evaluating an actual a local thunk would be forcing it: {@link
   * #checkArg} only passes available (evaluated, static, or literal) values.
   */
  private static boolean isEagerUndersatPap(App app, Map<String, Alias> env, Ctx ctx) {
    if (ctx.callees() == null) {
      return false;
    }
    Closure callee;
    try {
      callee = ctx.callees().apply(app.fun().key());
    } catch (RuntimeException e) {
      return false;
    }
    if (callee == null || callee.args().isEmpty()
        || app.args().size() >= callee.args().size()) {
      return false;
    }
    for (Binder formal : callee.args()) {
      if (Codegen.isVoidFormal(formal) || formal.reps().size() != 1) {
        return false;
      }
    }
    for (int i = 0; i < app.args().size(); i++) {
      if (!checkArg(app.args().get(i), callee.args().get(i).reps().get(0).isRef(), env, ctx)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Wave 33E: a non-recursive {@code LetE} of {@code ConRhs} bindings (the
   * STG/JSTG ANF shape binding intermediate boxes) around an eager body.
   * Each bound box is WHNF by construction; at most four binds keep the
   * tree bounded.
   */
  private static boolean isEagerConLet(LetE let, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (let.rec() || let.noEscape() || let.binds().isEmpty() || let.binds().size() > 4) {
      return false;
    }
    Map<String, Alias> inner = new HashMap<>(env);
    for (Bind b : let.binds()) {
      if (fuel[0]-- <= 0) {
        return false;
      }
      if (!(b.rhs() instanceof ConRhs con)) {
        return false;
      }
      if (b.binder().reps().size() != 1 || b.binder().reps().get(0).isVoid()
          || !b.binder().reps().get(0).isRef()) {
        return false;
      }
      if (!isEagerCon(new ConE(con.con(), con.args(), List.of()), inner, ctx)) {
        return false;
      }
      // B3 V2: one provenance pass per box (the old shape scanned the
      // arguments twice: once for the WHNF set, once inside the field-ctor
      // walk that recomputed the same set).
      Set<Integer> whnf = whnfFieldsOfConArgs(con, inner, ctx);
      inner.put(b.binder().id().key(),
          new Alias(false, true, con.con().key(), whnf, fieldCtorsOfConArgs(con, whnf, inner, ctx)));
    }
    return isEagerRef(let.body(), inner, ctx, fuel);
  }

  /** Proven-WHNF reference-field indices for a freshly built {@code ConRhs} box. */
  private static Set<Integer> whnfFieldsOfConArgs(ConRhs con, Map<String, Alias> env, Ctx ctx) {
    Set<Integer> out = new HashSet<>();
    Constructor desc;
    try {
      desc = ctx.ctors().get(con.con().key());
    } catch (RuntimeException e) {
      return Set.of();
    }
    if (desc == null || desc.fieldReps() == null) {
      return Set.of();
    }
    for (int i = 0; i < con.args().size() && i < desc.fieldReps().size(); i++) {
      if (desc.fieldReps().get(i) == null || !desc.fieldReps().get(i).isRef()) {
        continue;
      }
      Arg arg = con.args().get(i);
      if (arg instanceof LitArg la) {
        if (litBank(la.lit()) == 1) {
          out.add(i);
        }
      } else if (arg instanceof VarArg va) {
        Alias a = env.get(va.id().key());
        if (a != null) {
          if (!a.word() && a.evaluated()) {
            out.add(i);
          }
        } else if (!va.id().isLocal()) {
          if (ctx.staticRefs().contains(va.id().key())) {
            out.add(i);
          }
        } else if (ctx.evaluatedKeys().contains(va.id().key())
            && Boolean.TRUE.equals(ctx.refOf().get(va.id().key()))) {
          out.add(i);
        }
      }
    }
    return out;
  }

  /** Proven field constructors for a freshly built {@code ConRhs} box. */
  private static Map<Integer, String> fieldCtorsOfConArgs(ConRhs con, Map<String, Alias> env,
      Ctx ctx) {
    return fieldCtorsOfConArgs(con, whnfFieldsOfConArgs(con, env, ctx), env, ctx);
  }

  /**
   * B3 V2: field constructors over a precomputed WHNF set (see the
   * single-pass note at the {@code isEagerConLet} call site): same map as
   * the recomputing shape above with no second argument scan.
   */
  private static Map<Integer, String> fieldCtorsOfConArgs(ConRhs con, Set<Integer> whnf,
      Map<String, Alias> env, Ctx ctx) {
    Map<Integer, String> out = new HashMap<>();
    for (int i : whnf) {
      Arg arg = con.args().get(i);
      if (!(arg instanceof VarArg va)) {
        continue;
      }
      Alias a = env.get(va.id().key());
      if (a != null && a.ctorKey() != null) {
        out.put(i, a.ctorKey());
        continue;
      }
      try {
        Ident ck = ctx.ctorOf().apply(va.id().key());
        if (ck != null) {
          out.put(i, ck.key());
        }
      } catch (RuntimeException ignored) {
      }
    }
    return out;
  }

  /** True for a boxed constructor allocation over available arguments. */
  private static boolean isEagerCon(ConE con, Map<String, Alias> env, Ctx ctx) {
    Constructor desc = ctx.ctors().get(con.con().key());
    if (desc == null || desc.unboxed() != null || desc.fieldReps() == null) {
      return false;
    }
    List<Rep> fields = desc.fieldReps();
    if (con.args().size() != fields.size()) {
      return false;
    }
    for (int i = 0; i < fields.size(); i++) {
      Rep field = fields.get(i);
      if (field == null || field.isVoid()) {
        return false;
      }
      if (!checkArg(con.args().get(i), field.isRef(), env, ctx)) {
        return false;
      }
    }
    return true;
  }

  /**
   * True for an argument usable in an eager position: a literal of matching
   * bank, an available local of matching bank, or (reference positions only)
   * a non-local naming an admitted program binding (a static load, total).
   */
  private static boolean checkArg(Arg arg, boolean wantRef, Map<String, Alias> env, Ctx ctx) {
    if (arg instanceof LitArg la) {
      return litBank(la.lit()) == (wantRef ? 1 : 0);
    }
    if (arg instanceof VarArg va) {
      Alias alias = env.get(va.id().key());
      if (alias != null) {
        return alias.word() == !wantRef;
      }
      if (va.id().isLocal()) {
        if (!ctx.availableKeys().contains(va.id().key())) {
          return false;
        }
        Boolean ref = ctx.refOf().get(va.id().key());
        return ref != null && ref == wantRef;
      }
      return wantRef && ctx.staticRefs().contains(va.id().key());
    }
    return false;
  }

  /**
   * Literal bank: 0 for word lanes (number, char, float, double, single
   * word-lane rubbish, mirroring {@code Codegen.literal}), 1 for reference
   * lanes (string, null-addr, label), -1 for anything else.
   */
  private static int litBank(Lit lit) {
    return switch (lit.kind()) {
      case "number", "char", "float", "double" -> 0;
      case "string", "null-addr", "label" -> 1;
      case "rubbish" -> {
        List<Rep> reps = lit.rubbishReps();
        boolean wordLane = reps != null && reps.size() == 1 && switch (reps.get(0).kind()) {
          case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> true;
          default -> false;
        };
        yield wordLane ? 0 : -1;
      }
      default -> -1;
    };
  }

  private static boolean isEagerCase(CaseE c, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    return switch (c.altType().t()) {
      case "prim" -> isEagerPrimCase(c, env, ctx, fuel);
      case "alg", "poly" -> isEagerAlgCase(c, env, ctx, fuel);
      case "multi" -> isEagerMultiCase(c, env, ctx, fuel);
      default -> false;
    };
  }

  /** w280-s2b: whether a rep rides the one long word lane (sub-word masked). */
  private static boolean isWordLaneRep(Rep r) {
    return r != null && switch (r.kind()) {
      case INT, WORD, INT8, INT16, INT32, INT64, WORD8, WORD16, WORD32, WORD64 -> true;
      default -> false;
    };
  }

  /** w280-s2b: 2-3 non-void all-word result lanes of a helper, or null. */
  private static List<Rep> multiWordLanes(Closure callee) {
    if (callee == null || callee.typeReps() == null) {
      return null;
    }
    List<Rep> lanes = new ArrayList<>();
    for (Rep r : callee.typeReps()) {
      if (r != null && !r.isVoid()) {
        lanes.add(r);
      }
    }
    if (lanes.size() < 2 || lanes.size() > 3) {
      return null;
    }
    for (Rep r : lanes) {
      if (!isWordLaneRep(r)) {
        return null;
      }
    }
    return lanes;
  }

  /**
   * w280-s2b: a {@code multi} case whose scrutinee is a scalar-total strict
   * numeric tuple (a literal unboxed tuple, or a primitive case returning
   * one in every arm) and whose single arm is eager over the bound word
   * fields. The emitter binds the fields straight into locals, so no
   * boxed carrier is allocated for the intermediate product.
   */
  private static boolean isEagerMultiCase(CaseE c, Map<String, Alias> env, Ctx ctx,
      int[] fuel) {
    if (c.alts() == null || c.alts().size() != 1) {
      return false;
    }
    Alt a = c.alts().get(0);
    if (!"data".equals(a.c()) || a.con() == null || a.binders() == null
        || a.binders().size() < 2 || a.binders().size() > 3) {
      return false;
    }
    List<Rep> lanes = new ArrayList<>();
    for (Binder binder : a.binders()) {
      if (binder.reps() == null || binder.reps().size() != 1
          || binder.reps().get(0).isVoid() || binder.reps().get(0).isRef()
          || !isWordLaneRep(binder.reps().get(0))) {
        return false;
      }
      lanes.add(binder.reps().get(0));
    }
    if (!isEagerTuple(c.scrut(), lanes, env, ctx, fuel)) {
      return false;
    }
    Map<String, Alias> inner = new HashMap<>(env);
    for (Binder binder : a.binders()) {
      if (isValueBinder(binder)) {
        inner.put(binder.id().key(), new Alias(true, null));
      }
    }
    return isEagerRef(a.rhs(), inner, ctx, fuel);
  }

  /** w280-s2b: scalar-total strict tuple tree of exactly {@code lanes}. */
  private static boolean isEagerTuple(Expr e, List<Rep> lanes, Map<String, Alias> env,
      Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (e instanceof ConE con) {
      Constructor desc = ctx.ctors() == null ? null : ctx.ctors().get(con.con().key());
      if (desc == null || !"tuple".equals(desc.unboxed()) || desc.fieldReps() == null
          || desc.fieldReps().size() != lanes.size() || con.args().size() != lanes.size()) {
        return false;
      }
      for (int i = 0; i < lanes.size(); i++) {
        Rep field = desc.fieldReps().get(i);
        if (field == null || field.isVoid() || field.isRef() || !isWordLaneRep(field)
            || (!field.equals(lanes.get(i)) && !Admission.sameWordLane(field, lanes.get(i)))) {
          return false;
        }
        if (!checkArg(con.args().get(i), false, env, ctx)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof CaseE c) {
      if (c.altType() == null || !"prim".equals(c.altType().t())
          || !isEagerWord(c.scrut(), env, ctx, fuel)) {
        return false;
      }
      Map<String, Alias> inner = new HashMap<>(env);
      if (isValueBinder(c.binder())) {
        if (c.binder().reps().size() != 1 || c.binder().reps().get(0).isRef()) {
          return false;
        }
        inner.put(c.binder().id().key(), new Alias(true, null));
      }
      boolean seenDefault = false;
      for (Alt alt : c.alts()) {
        if (fuel[0]-- <= 0) {
          return false;
        }
        if (alt.c().equals("default")) {
          if (seenDefault) {
            return false;
          }
          seenDefault = true;
        } else if (!alt.c().equals("lit") || alt.lit() == null) {
          return false;
        }
        if (!isEagerTuple(alt.rhs(), lanes, inner, ctx, fuel)) {
          return false;
        }
      }
      return seenDefault;
    }
    return false;
  }

  /** Primitive case: total scrutinee, every alternative eagerly total. */
  private static boolean isEagerPrimCase(CaseE c, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (!isEagerWord(c.scrut(), env, ctx, fuel)) {
      return false;
    }
    Map<String, Alias> inner = new HashMap<>(env);
    if (isValueBinder(c.binder())) {
      if (c.binder().reps().size() != 1 || c.binder().reps().get(0).isRef()) {
        return false;
      }
      inner.put(c.binder().id().key(), new Alias(true, null));
    }
    Alt seenDefault = null;
    for (Alt alt : c.alts()) {
      if (fuel[0]-- <= 0) {
        return false;
      }
      if (!alt.c().equals("lit") && !alt.c().equals("default")) {
        return false;
      }
      if (alt.c().equals("lit") && alt.lit() == null) {
        return false;
      }
      if (alt.c().equals("default")) {
        if (seenDefault != null) {
          return false;
        }
        seenDefault = alt;
      }
      if (!isEagerRef(alt.rhs(), inner, ctx, fuel)) {
        return false;
      }
    }
    // P2: a non-exhaustive primitive case without an explicit default is
    // partial: an unused thunk holding it must stay lazy to preserve bottom.
    if (seenDefault == null) {
      return false;
    }
    return true;
  }

  /**
   * Algebraic case: either a default-only dispatch over an evaluated
   * reference (evaluating the scrutinee is a no-op), or a single-constructor
   * selector whose scrutinee constructor is statically proven.
   */
  private static boolean isEagerAlgCase(CaseE c, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (!(c.scrut() instanceof App scrut) || !scrut.args().isEmpty()) {
      return false;
    }
    String scrutCtor = scrutCtor(scrut.fun().key(), env, ctx);
    if (scrutCtor == null && !isEvaluatedRef(scrut.fun().key(), env, ctx)) {
      return false;
    }
    List<Alt> datas = new ArrayList<>();
    Alt deflt = null;
    for (Alt alt : c.alts()) {
      if (alt.c().equals("data")) {
        datas.add(alt);
      } else if (alt.c().equals("default")) {
        if (deflt != null) {
          return false;
        }
        deflt = alt;
      } else {
        return false;
      }
    }
    if (datas.isEmpty()) {
      // Default-only over an evaluated reference: the dispatch is a no-op.
      if (deflt == null) {
        return false;
      }
      if (!isEvaluatedRef(scrut.fun().key(), env, ctx)) {
        return false;
      }
      Map<String, Alias> inner = new HashMap<>(env);
      if (isValueBinder(c.binder())) {
        if (c.binder().reps().size() != 1 || !c.binder().reps().get(0).isRef()) {
          return false;
        }
        // P1: the binder aliases the scrutinee object, so it inherits the
        // scrutinee's per-field WHNF provenance.
        // B3 V2: one provenance probe (the old shape probed twice: once
        // for the set, once inside the map walk that recomputed it).
        Set<Integer> scrutProven = provenFields(scrut.fun().key(), env, ctx);
        inner.put(c.binder().id().key(),
            new Alias(false, true, scrutCtor,
                Set.copyOf(scrutProven),
                Map.copyOf(provenFieldCtors(scrut.fun().key(), env, ctx, scrutProven))));
      }
      return deflt != null && isEagerRef(deflt.rhs(), inner, ctx, fuel);
    }
    // Single-constructor dispatch over a proven constructor: either the
    // legacy direct-copy selector fast path, or (Wave 33E) any total
    // right-hand side over the pattern binders (e.g. a rebuilt box over
    // incremented fields or swapped fields).
    if (datas.size() != 1 || scrutCtor == null) {
      return false;
    }
    Alt data = datas.get(0);
    if (data.con() == null || !data.con().key().equals(scrutCtor)) {
      return false;
    }
    Constructor desc = ctx.ctors().get(scrutCtor);
    if (desc == null || desc.unboxed() != null || desc.fieldReps() == null
        || data.binders().size() != desc.fieldReps().size()) {
      return false;
    }
    for (int i = 0; i < data.binders().size(); i++) {
      Binder binder = data.binders().get(i);
      Rep field = desc.fieldReps().get(i);
      if (field == null || field.isVoid() || binder.reps().size() != 1
          || binder.reps().get(0).isVoid()
          || binder.reps().get(0).isRef() != field.isRef()) {
        return false;
      }
    }
    // B3 V2: one provenance probe for the selector and the generalized
    // case below (the old shape re-probed per field: twice per reference
    // field plus once per alias build).
    Set<Integer> scrutProven = provenFields(scrut.fun().key(), env, ctx);
    Map<Integer, String> scrutProvenCtors =
        provenFieldCtors(scrut.fun().key(), env, ctx, scrutProven);
    if (data.rhs() instanceof App rhs && rhs.args().isEmpty()) {
      int selIdx = -1;
      for (int i = 0; i < data.binders().size(); i++) {
        Binder binder = data.binders().get(i);
        if (binder.id().key().equals(rhs.fun().key())) {
          if (binder.reps().size() != 1 || !binder.reps().get(0).isRef()) {
            return false;
          }
          selIdx = i;
        }
      }
      if (selIdx >= 0) {
        // P1: a reference-field selector is total only when that specific
        // field was proven WHNF at construction; a lazy field stays lazy
        // so a later case cannot cast a Thunk to Con.
        if (!scrutProven.contains(selIdx)) {
          return false;
        }
        return deflt == null || isEagerRef(deflt.rhs(), env, ctx, fuel);
      }
    }
    // Wave 33E generalized proven single-constructor case: the case binder
    // aliases the scrutinee object (inheriting its per-field provenance)
    // and every pattern field binds with its own evaluated knowledge —
    // unboxed scalars are always evaluated, reference fields only when
    // proven WHNF at construction. Any total right-hand side is then
    // accepted (rebuilding a box over lazy field references is total: the
    // box stores the references without forcing them).
    Map<String, Alias> inner = new HashMap<>(env);
    if (isValueBinder(c.binder())) {
      if (c.binder().reps().size() != 1 || !c.binder().reps().get(0).isRef()) {
        return false;
      }
      inner.put(c.binder().id().key(),
          new Alias(false, true, scrutCtor, Set.copyOf(scrutProven),
              Map.copyOf(scrutProvenCtors)));
    }
    for (int i = 0; i < data.binders().size(); i++) {
      Binder binder = data.binders().get(i);
      Rep field = desc.fieldReps().get(i);
      if (!isValueBinder(binder)) {
        continue;
      }
      if (!field.isRef()) {
        inner.put(binder.id().key(), new Alias(true, true, null, Set.of(), Map.of()));
        continue;
      }
      boolean fieldEval = scrutProven.contains(i);
      String fCtor = fieldEval ? scrutProvenCtors.get(i) : null;
      inner.put(binder.id().key(), new Alias(false, fieldEval, fCtor, Set.of(), Map.of()));
    }
    if (!isEagerRef(data.rhs(), inner, ctx, fuel)) {
      return false;
    }
    return deflt == null || isEagerRef(deflt.rhs(), env, ctx, fuel);
  }

  private static boolean isValueBinder(Binder binder) {
    return !binder.reps().isEmpty()
        && !(binder.reps().size() == 1 && binder.reps().get(0).isVoid());
  }

  private static boolean isEvaluatedRef(String key, Map<String, Alias> env, Ctx ctx) {
    Alias a = env.get(key);
    if (a != null) {
      return !a.word() && a.evaluated();
    }
    return ctx.evaluatedKeys().contains(key) && Boolean.TRUE.equals(ctx.refOf().get(key));
  }

  private static String scrutCtor(String key, Map<String, Alias> env, Ctx ctx) {
    Alias a = env.get(key);
    if (a != null) {
      return a.ctorKey();
    }
    try {
      Ident id = ctx.ctorOf().apply(key);
      return id == null ? null : id.key();
    } catch (RuntimeException e) {
      return null;
    }
  }

  /** Proven-WHNF reference-field indices for a scrutinee key (empty when unknown). */
  private static Set<Integer> provenFields(String key, Map<String, Alias> env, Ctx ctx) {
    Alias a = env.get(key);
    if (a != null) {
      return a.whnfFields() == null ? Set.of() : a.whnfFields();
    }
    try {
      if (ctx.whnfFieldsOf() == null) {
        return Set.of();
      }
      Set<Integer> s = ctx.whnfFieldsOf().apply(key);
      return s == null ? Set.of() : s;
    } catch (RuntimeException e) {
      return Set.of();
    }
  }

  /** Proven field-constructor map for a scrutinee key (empty when unknown). */
  private static Map<Integer, String> provenFieldCtors(
      String key, Map<String, Alias> env, Ctx ctx) {
    Alias a = env.get(key);
    if (a != null) {
      return a.fieldCtors() == null ? Map.of() : a.fieldCtors();
    }
    return provenFieldCtors(key, env, ctx, provenFields(key, env, ctx));
  }

  /**
   * B3 V2: field constructors over a precomputed WHNF set (see the hoisted
   * call sites in {@code isEagerAlgCase}): same map as the recomputing
   * shape above with no second provenance probe per field.
   */
  private static Map<Integer, String> provenFieldCtors(
      String key, Map<String, Alias> env, Ctx ctx, Set<Integer> fields) {
    Alias a = env.get(key);
    if (a != null) {
      return a.fieldCtors() == null ? Map.of() : a.fieldCtors();
    }
    if (ctx.fieldCtorOf() == null) {
      return Map.of();
    }
    Map<Integer, String> out = new HashMap<>();
    for (int i : fields) {
      try {
        String ck = ctx.fieldCtorOf().apply(key, i);
        if (ck != null) {
          out.put(i, ck);
        }
      } catch (RuntimeException ignored) {
      }
    }
    return out;
  }

  /**
   * True when {@code e} evaluates to an unboxed word with no divergence,
   * throw or effects: an available word local, an alias, a word literal, or
   * a whitelisted total primop over word arguments.
   */
  private static boolean isEagerWord(Expr e, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (e instanceof App app && app.args().isEmpty()) {
      Alias a = env.get(app.fun().key());
      if (a != null) {
        return a.word();
      }
      if (!app.fun().isLocal() || !ctx.availableKeys().contains(app.fun().key())) {
        return false;
      }
      return Boolean.FALSE.equals(ctx.refOf().get(app.fun().key()));
    }
    if (e instanceof LitE lit) {
      return litBank(lit.lit()) == 0;
    }
    if (e instanceof OpE op) {
      return isEagerPrimop(op, env, ctx);
    }
    return false;
  }

  /** True for a whitelisted total primop with word-lane arguments. */
  private static boolean isEagerPrimop(OpE op, Map<String, Alias> env, Ctx ctx) {
    if (!"primop".equals(op.op().k())) {
      return false;
    }
    // W20-3: guarded division is admitted only with a proven non-zero
    // divisor (non-zero literal, or an outer available word local guarded at
    // emission); every other division shape stays lazy.
    boolean guardedDiv = isGuardedDivPrimop(op.op().name());
    if (!guardedDiv && !isTotalPrimop(op.op().name())) {
      return false;
    }
    Primops.Spec spec = Primops.specOrNull(op.op().name());
    if (spec == null || Primops.isControlEffect(op.op().name())) {
      return false;
    }
    if (op.args().size() != spec.arity()) {
      return false;
    }
    for (Rep rep : spec.argReps()) {
      if (rep.isVoid()) {
        return false;
      }
    }
    int words = 0;
    for (int i = 0; i < spec.resultReps().size(); i++) {
      if (!spec.resultReps().get(i).isVoid()) {
        words++;
        if (spec.resultIsRef(i)) {
          return false;
        }
      }
    }
    if (words != 1) {
      return false;
    }
    if (guardedDiv && !isProvenNonZeroDivisor(op, env, ctx)) {
      return false;
    }
    for (int i = 0; i < op.args().size(); i++) {
      if (!checkArg(op.args().get(i), spec.argIsRef(i), env, ctx)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Wave 32C Tier-3: proven-WHNF reference argument. A local proven evaluated
   * (or constructor-proven, or a static program reference) can be forced
   * with no divergence and no bottom; anything else stays lazy. This is the
   * optimistic-side counterpart of {@code Codegen}'s {@code knownWhnf}: the
   * admission site seeds {@code evaluatedKeys} exactly from {@code
   * knownWhnf}, so "present in caller knownWhnf" is this predicate's
   * {@code evaluatedKeys} arm.
   */
  private static boolean isWhnfRefArg(Arg arg, Map<String, Alias> env, Ctx ctx) {
    if (arg instanceof VarArg va) {
      Alias a = env.get(va.id().key());
      if (a != null) {
        return !a.word();
      }
      if (!va.id().isLocal()) {
        return ctx.staticRefs().contains(va.id().key());
      }
      if (ctx.evaluatedKeys().contains(va.id().key())
          && Boolean.TRUE.equals(ctx.refOf().get(va.id().key()))) {
        return true;
      }
      return scrutCtor(va.id().key(), env, ctx) != null;
    }
    return false;
  }

  /** Wave 32C Tier-3: proven-available word argument (unboxed: never a thunk). */
  private static boolean isWhnfWordArg(Arg arg, Map<String, Alias> env, Ctx ctx) {
    if (arg instanceof LitArg la) {
      return litBank(la.lit()) == 0;
    }
    if (arg instanceof VarArg va) {
      Alias a = env.get(va.id().key());
      if (a != null) {
        return a.word();
      }
      if (!va.id().isLocal() || !ctx.availableKeys().contains(va.id().key())) {
        return false;
      }
      return Boolean.FALSE.equals(ctx.refOf().get(va.id().key()));
    }
    return false;
  }

  /**
   * Wave 32C Tier-3: a saturated call to an infallible total {@code
   * GHC.Internal.Bignum.Integer} worker with every argument proven WHNF.
   * Evaluating such a call cannot force any unknown thunk, cannot diverge,
   * and cannot raise: partial operators ({@code Quot}/{@code Rem}/{@code
   * Div}/{@code Mod}, which can raise {@code DivideByZero}) are never
   * admitted. The IS/I# constructor descriptors must be present (emission
   * loads their {@code Info} for the runtime shape guards).
   */
  private static boolean isEagerIntegerApp(App app, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (!IntegerCallSiteIntrinsic.isKnownIntegerFun(app.fun())) {
      return false;
    }
    String name = app.fun().name();
    if (!IntegerCallSiteIntrinsic.isEagerWorker(name)) {
      return false;
    }
    int arity = IntegerCallSiteIntrinsic.eagerArity(name);
    if (arity < 0 || app.args().size() != arity) {
      return false;
    }
    if (!hasIntegerCtor(ctx, "IS")) {
      return false;
    }
    if ("integerFromInt".equals(name) && !hasTypesCtor(ctx, "I#")) {
      return false;
    }
    for (int i = 0; i < app.args().size(); i++) {
      Arg a = app.args().get(i);
      if (IntegerCallSiteIntrinsic.eagerArgIsRef(name, i)) {
        if (!isWhnfRefArg(a, env, ctx)) {
          return false;
        }
      } else if (!isWhnfWordArg(a, env, ctx)) {
        return false;
      }
    }
    return true;
  }

  private static boolean hasIntegerCtor(Ctx ctx, String name) {
    return hasCtorIn(ctx, "ghc-internal", "GHC.Internal.Bignum.Integer", name);
  }

  private static boolean hasTypesCtor(Ctx ctx, String name) {
    return hasCtorIn(ctx, "ghc-internal", "GHC.Internal.Types", name);
  }

  private static boolean hasCtorIn(Ctx ctx, String unit, String module, String name) {
    try {
      for (Constructor c : ctx.ctors().values()) {
        if (unit.equals(c.id().unit()) && module.equals(c.id().module())
            && name.equals(c.id().name()) && "d".equals(c.id().ns())) {
          return true;
        }
      }
    } catch (RuntimeException ignored) {
    }
    return false;
  }

  /**
   * Wave 32C Tier-3: admit a non-recursive single-bind {@code LetE} ({@code
   * let x = cl in body}, zero-argument closure, lifted result) whose closure
   * body is a total Integer tree and whose inner body strictly consumes
   * {@code x} immediately. Returns the eager decision, or null when the
   * shape is not a Tier-3 let (the caller continues to Tier-2 speculation).
   */
  static Decision classifyIntegerLet(Expr body, Ctx ctx) {
    try {
      if (!(body instanceof LetE let) || let.rec() || let.noEscape() || let.binds().size() != 1) {
        return null;
      }
      Bind b = let.binds().get(0);
      if (!(b.rhs() instanceof Closure cl) || !cl.args().isEmpty()) {
        return null;
      }
      Binder xb = b.binder();
      if (xb.reps().size() != 1 || xb.reps().get(0).isVoid() || !xb.reps().get(0).isRef()) {
        return null;
      }
      String xKey = xb.id().key();
      if (mentions(cl.body(), xKey)) {
        return null;
      }
      int[] fuel = {TIER1_NODE_BUDGET};
      if (!isEagerIntegerLetRhs(cl.body(), Map.of(), ctx, fuel)) {
        return null;
      }
      Map<String, Alias> innerEnv = Map.of(xKey, new Alias(false, null));
      if (!isStrictIntegerConsumer(let.body(), xKey, innerEnv, ctx, fuel)) {
        return null;
      }
      return Decision.tier1("total-integer-let", body);
    } catch (RuntimeException e) {
      return null;
    }
  }

  /**
   * The bound closure body: a direct total Integer call, or a {@code LetE}
   * of {@code ConRhs} (constructor) bindings around one — the "LetE of
   * ConRhs IS around a saturated App" shape, where the boxes are WHNF by
   * construction.
   */
  private static boolean isEagerIntegerLetRhs(Expr e, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (e instanceof App app && !app.args().isEmpty()) {
      return isEagerIntegerApp(app, env, ctx, fuel);
    }
    if (e instanceof LetE let && !let.rec() && !let.noEscape() && !let.binds().isEmpty()) {
      Map<String, Alias> inner = new HashMap<>(env);
      for (Bind b : let.binds()) {
        if (!(b.rhs() instanceof ConRhs con)) {
          return false;
        }
        if (b.binder().reps().size() != 1 || b.binder().reps().get(0).isVoid()
            || !b.binder().reps().get(0).isRef()) {
          return false;
        }
        Constructor desc = ctx.ctors().get(con.con().key());
        if (desc == null || desc.unboxed() != null || desc.fieldReps() == null
            || con.args().size() != desc.fieldReps().size()) {
          return false;
        }
        for (int i = 0; i < desc.fieldReps().size(); i++) {
          if (desc.fieldReps().get(i).isVoid()) {
            return false;
          }
        }
        inner.put(b.binder().id().key(), new Alias(false, con.con().key()));
      }
      return isEagerIntegerLetRhs(let.body(), inner, ctx, fuel);
    }
    return false;
  }

  /**
   * The strict consumer: a case scrutinizing {@code x}, a saturated call to
   * a strict total Integer operator with {@code x} in forcing position
   * (argument 0, or argument 1 for binary operators), or a case whose
   * scrutinee is such a call. Every non-{@code x} argument is proven WHNF,
   * so eager evaluation cannot force anything the lazy program would not.
   */
  private static boolean isStrictIntegerConsumer(Expr inner, String xKey,
      Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (inner instanceof CaseE c && c.scrut() instanceof App s && s.args().isEmpty()
        && s.fun().key().equals(xKey)) {
      return isEagerIntegerCaseAlts(c, env, ctx, fuel);
    }
    if (inner instanceof App app && !app.args().isEmpty()) {
      return isStrictIntegerApp(app, xKey, env, ctx, fuel);
    }
    if (inner instanceof CaseE c2 && c2.scrut() instanceof App sapp && !sapp.args().isEmpty()) {
      if (!isStrictIntegerApp(sapp, xKey, env, ctx, fuel)) {
        return false;
      }
      Map<String, Alias> inner2 = new HashMap<>(env);
      if (isValueBinder(c2.binder())) {
        if (c2.binder().reps().size() != 1 || !c2.binder().reps().get(0).isRef()) {
          return false;
        }
        inner2.put(c2.binder().id().key(), new Alias(false, null));
      }
      return isEagerIntegerCaseAlts(c2, inner2, ctx, fuel);
    }
    return false;
  }

  /** Strict Integer call with {@code x} in forcing position and WHNF siblings. */
  private static boolean isStrictIntegerApp(App app, String xKey,
      Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (!IntegerCallSiteIntrinsic.isKnownIntegerFun(app.fun())) {
      return false;
    }
    String name = app.fun().name();
    if (!IntegerCallSiteIntrinsic.isEagerWorker(name)) {
      return false;
    }
    int arity = IntegerCallSiteIntrinsic.eagerArity(name);
    if (arity < 0 || app.args().size() != arity) {
      return false;
    }
    if (!hasIntegerCtor(ctx, "IS")) {
      return false;
    }
    if ("integerFromInt".equals(name) && !hasTypesCtor(ctx, "I#")) {
      return false;
    }
    boolean xFound = false;
    for (int i = 0; i < app.args().size(); i++) {
      Arg a = app.args().get(i);
      if (a instanceof VarArg va && va.id().key().equals(xKey)) {
        if (IntegerCallSiteIntrinsic.eagerArgIsRef(name, i)) {
          if (arity == 2 && i > 1) {
            return false;
          }
          xFound = true;
          continue;
        }
        return false;
      }
      if (IntegerCallSiteIntrinsic.eagerArgIsRef(name, i)) {
        if (!isWhnfRefArg(a, env, ctx)) {
          return false;
        }
      } else if (!isWhnfWordArg(a, env, ctx)) {
        return false;
      }
    }
    return xFound;
  }

  /**
   * N-way case over an Integer-typed scrutinee: a default alternative is
   * required (non-exhaustive dispatch without one would leave the slot
   * unbound), every data alternative names a known constructor, and every
   * right-hand side is eagerly total. No constructor proof is needed:
   * emission dispatches on the runtime tag.
   */
  private static boolean isEagerIntegerCaseAlts(CaseE c, Map<String, Alias> env,
      Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    boolean hasDefault = false;
    for (Alt alt : c.alts()) {
      if (fuel[0]-- <= 0) {
        return false;
      }
      if (!alt.c().equals("data") && !alt.c().equals("default")) {
        return false;
      }
      if (alt.c().equals("default")) {
        if (hasDefault) {
          return false;
        }
        hasDefault = true;
      }
    }
    if (!hasDefault) {
      return false;
    }
    Map<String, Alias> inner = new HashMap<>(env);
    if (isValueBinder(c.binder())) {
      if (c.binder().reps().size() != 1 || !c.binder().reps().get(0).isRef()) {
        return false;
      }
      inner.put(c.binder().id().key(), new Alias(false, null));
    }
    for (Alt alt : c.alts()) {
      if (!alt.c().equals("data")) {
        if (!isEagerRef(alt.rhs(), inner, ctx, fuel)) {
          return false;
        }
        continue;
      }
      if (alt.con() == null) {
        return false;
      }
      Constructor desc;
      try {
        desc = ctx.ctors().get(alt.con().key());
      } catch (RuntimeException e) {
        return false;
      }
      if (desc == null || desc.unboxed() != null || desc.fieldReps() == null
          || alt.binders().size() != desc.fieldReps().size()) {
        return false;
      }
      Map<String, Alias> altEnv = new HashMap<>(inner);
      for (int i = 0; i < alt.binders().size(); i++) {
        Binder binder = alt.binders().get(i);
        Rep field = desc.fieldReps().get(i);
        if (field == null || field.isVoid() || binder.reps().size() != 1
            || binder.reps().get(0).isVoid()
            || binder.reps().get(0).isRef() != field.isRef()) {
          return false;
        }
        if (!field.isRef() && isMachineWordRep(field)) {
          altEnv.put(binder.id().key(), new Alias(true, null));
        }
      }
      if (!isEagerRef(alt.rhs(), altEnv, ctx, fuel)) {
        return false;
      }
    }
    return true;
  }

  /** True for a machine-word representation (an unboxed value, never a thunk). */
  private static boolean isMachineWordRep(Rep rep) {
    return switch (rep.kind()) {
      case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> true;
      default -> false;
    };
  }

  /**
   * W20-3 divisor proof for {@link #GUARDED_DIV_PRIMOPS}: the divisor (last
   * argument of the binary op) is either a non-zero literal — no runtime
   * guard needed — or an outer available word local, for which
   * {@code Codegen} emits an inline {@code divisor != 0} branch. Inner case
   * binders ({@code env} aliases) are deliberately NOT accepted: they are
   * not bound yet at the let-entry point where the guard is emitted, so a
   * guard could not load them. Anything else stays lazy.
   */
  private static boolean isProvenNonZeroDivisor(OpE op, Map<String, Alias> env, Ctx ctx) {
    if (op.args().size() != 2) {
      return false;
    }
    Arg divisor = op.args().get(op.args().size() - 1);
    if (divisor instanceof LitArg la) {
      return isNonZeroDivisorLit(la.lit());
    }
    if (divisor instanceof VarArg va && va.id().isLocal()) {
      if (env.containsKey(va.id().key())) {
        return false;
      }
      if (!ctx.availableKeys().contains(va.id().key())) {
        return false;
      }
      return Boolean.FALSE.equals(ctx.refOf().get(va.id().key()));
    }
    return false;
  }

  // ------------------------------------------------------- Tier-2 speculation

  /**
   * Head callee key of a Tier-2 inline candidate: the applied function of a
   * head call, or of a primitive-case scrutinee call. Null when the shape
   * is not a head call.
   */
  private static String headCalleeKey(Expr body) {
    if (body instanceof App app && !app.args().isEmpty()) {
      return app.fun().key();
    }
    if (body instanceof CaseE c && c.scrut() instanceof App app && !app.args().isEmpty()) {
      return app.fun().key();
    }
    return null;
  }

  /**
   * Inline one head call of a same-module admitted helper (saturated, no
   * void formals, emittable actuals) into the call position, under the
   * speculation fuel. Returns null when the shape is not a head call or the
   * inline does not fit the budget: the site aborts cleanly to lazy.
   */
  private static Expr inlineHeadCall(Expr body, Ctx ctx) {
    if (ctx.callees() == null) {
      return null;
    }
    if (body instanceof App app && !app.args().isEmpty()) {
      Closure callee = ctx.callees().apply(app.fun().key());
      if (callee == null) {
        return null;
      }
      Map<String, Arg> subst = matchFormals(callee, app.args(), ctx);
      if (subst == null) {
        return null;
      }
      int[] budget = {SpeculationProfiler.SPECULATION_BUDGET};
      return substExpr(callee.body(), subst, new ArrayList<>(), budget);
    }
    if (body instanceof CaseE c && c.scrut() instanceof App app && !app.args().isEmpty()) {
      Closure callee = ctx.callees().apply(app.fun().key());
      if (callee == null) {
        return null;
      }
      // Wave 32A: an unboxed worker call scrutinized by a primitive case
      // admits Tier-2 speculation when the worker's single result
      // representation is exactly the case's primitive representation
      // (e.g. {@code let t = case $wcalc x# y# of r# -> Box r#}). A void or
      // mismatched result never speculates.
      boolean allowPrim = c.altType() != null
          && "prim".equals(c.altType().t())
          && c.altType().rep() != null
          && callee.typeReps() != null
          && callee.typeReps().size() == 1
          && callee.typeReps().get(0) != null
          && !callee.typeReps().get(0).isVoid()
          && sameRep(callee.typeReps().get(0), c.altType().rep());
      // w280-s2b: a strict multi-field numeric helper scrutinized by a
      // consuming multi case inlines when its 2-3 word result lanes match
      // the arm binders exactly; the peeled scrutinee must still prove
      // scalar-total under isEagerTuple, so bottom is preserved.
      List<Rep> multiLanes = multiWordLanes(callee);
      boolean allowMulti = c.altType() != null && "multi".equals(c.altType().t())
          && multiLanes != null && multiArmMatches(c, multiLanes);
      Map<String, Arg> subst = matchFormals(callee, app.args(), ctx, allowPrim, allowMulti);
      if (subst == null) {
        return null;
      }
      List<String> shadow = new ArrayList<>();
      if (isValueBinder(c.binder())) {
        shadow.add(c.binder().id().key());
      }
      int[] budget = {SpeculationProfiler.SPECULATION_BUDGET};
      Expr scrut = substExpr(callee.body(), subst, shadow, budget);
      if (scrut == null) {
        return null;
      }
      return new CaseE(scrut, c.binder(), c.altType(), c.alts());
    }
    return null;
  }

  /**
   * Representation equality for the Tier-2 unboxed-worker gate. Scalar
   * representations are interned singletons, but vector representations
   * compare by payload; neither side may be null.
   */
  private static boolean sameRep(Rep a, Rep b) {
    if (a == null || b == null) {
      return false;
    }
    if (a.kind() != b.kind()) {
      return false;
    }
    return a.kind() != Rep.Kind.VEC
        || (a.vecCount() == b.vecCount() && Objects.equals(a.vecElement(), b.vecElement()));
  }

  /**
   * Match callee formals against call actuals. Returns null for
   * under/oversaturated calls, void formals, unusable actuals, or a callee
   * result that could not fill a lifted thunk slot.
   */
  private static Map<String, Arg> matchFormals(Closure callee, List<Arg> actuals, Ctx ctx) {
    return matchFormals(callee, actuals, ctx, false, false);
  }

  /** w280-s2b: whether a multi case arm binders match helper result lanes. */
  private static boolean multiArmMatches(CaseE c, List<Rep> lanes) {
    if (c.alts() == null || c.alts().size() != 1) {
      return false;
    }
    Alt a = c.alts().get(0);
    if (!"data".equals(a.c()) || a.binders() == null || a.binders().size() != lanes.size()) {
      return false;
    }
    for (int i = 0; i < lanes.size(); i++) {
      Binder binder = a.binders().get(i);
      if (binder.reps() == null || binder.reps().size() != 1
          || binder.reps().get(0).isVoid() || binder.reps().get(0).isRef()
          || (!binder.reps().get(0).equals(lanes.get(i))
              && !Admission.sameWordLane(binder.reps().get(0), lanes.get(i)))) {
        return false;
      }
    }
    return true;
  }

  /**
   * Wave 32A worker-wrapped form of {@link #matchFormals(Closure, List,
   * Ctx)}: when {@code allowPrimResult} is true (set only by the primitive-
   * case head-call site after proving the worker's single result
   * representation is exactly the case's primitive representation), a
   * single non-void unboxed result is accepted alongside the lifted
   * result. Totality, non-throwing, guarded-division, no-recursion, and
   * rep-consistency checks downstream are unchanged.
   */
  private static Map<String, Arg> matchFormals(Closure callee, List<Arg> actuals, Ctx ctx,
      boolean allowPrimResult) {
    return matchFormals(callee, actuals, ctx, allowPrimResult, false);
  }

  /**
   * w280-s2b form of {@link #matchFormals(Closure, List, Ctx, boolean)}:
   * {@code allowMultiResult} additionally admits a strict 2-3 word-lane
   * product result, set only by the multi-case head-call site after
   * proving the arm binders match those lanes. Every other check
   * (totality, saturation, rep-consistent actuals) is unchanged.
   */
  private static Map<String, Arg> matchFormals(Closure callee, List<Arg> actuals, Ctx ctx,
      boolean allowPrimResult, boolean allowMultiResult) {
    if (callee.args().size() != actuals.size() || callee.args().isEmpty()) {
      return null;
    }
    if (allowMultiResult && multiWordLanes(callee) != null) {
      // w280-s2b: strict multi-field numeric result; fall through to the
      // shared formal/actual matching below.
    } else {
      if (callee.typeReps() == null || callee.typeReps().size() != 1) {
        return null;
      }
      Rep result = callee.typeReps().get(0);
      if (result == null || result.isVoid()) {
        return null;
      }
      if (!result.isRef() && !allowPrimResult) {
        return null;
      }
    }
    Map<String, Arg> subst = new HashMap<>();
    for (int i = 0; i < callee.args().size(); i++) {
      Binder formal = callee.args().get(i);
      if (Codegen.isVoidFormal(formal)) {
        return null;
      }
      if (formal.reps().size() != 1) {
        return null;
      }
      if (!checkArg(actuals.get(i), formal.reps().get(0).isRef(), Map.of(), ctx)) {
        return null;
      }
      subst.put(formal.id().key(), actuals.get(i));
    }
    return subst;
  }

  /**
   * Substitute formals in a callee body. Inner binders shadow substituted
   * formals. Returns null past the node budget.
   */
  private static Expr substExpr(Expr e, Map<String, Arg> subst, List<String> shadow, int[] budget) {
    if (budget[0]-- <= 0) {
      return null;
    }
    // B3: one map probe (the old shape probed twice per variable use).
    Arg actual = e instanceof App app && app.args().isEmpty() && !shadow.contains(app.fun().key())
        ? subst.get(app.fun().key())
        : null;
    if (actual != null) {
      if (actual instanceof VarArg va) {
        return new App(va.id(), List.of());
      }
      if (actual instanceof LitArg la) {
        return new LitE(la.lit());
      }
      return null;
    }
    if (e instanceof ConE con) {
      List<Arg> args = new ArrayList<>(con.args().size());
      for (Arg arg : con.args()) {
        Arg mapped = substArg(arg, subst, shadow);
        if (mapped == null) {
          return null;
        }
        args.add(mapped);
      }
      return new ConE(con.con(), args, con.argReps());
    }
    if (e instanceof OpE op) {
      List<Arg> args = new ArrayList<>(op.args().size());
      for (Arg arg : op.args()) {
        Arg mapped = substArg(arg, subst, shadow);
        if (mapped == null) {
          return null;
        }
        args.add(mapped);
      }
      return new OpE(op.op(), args, op.resultReps(), op.resultTycon());
    }
    if (e instanceof App app) {
      List<Arg> args = new ArrayList<>(app.args().size());
      for (Arg arg : app.args()) {
        Arg mapped = substArg(arg, subst, shadow);
        if (mapped == null) {
          return null;
        }
        args.add(mapped);
      }
      return new App(app.fun(), args);
    }
    if (e instanceof CaseE c) {
      Expr scrut = substExpr(c.scrut(), subst, shadow, budget);
      if (scrut == null) {
        return null;
      }
      List<String> inner = new ArrayList<>(shadow);
      if (isValueBinder(c.binder())) {
        inner.add(c.binder().id().key());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt alt : c.alts()) {
        List<String> altShadow = new ArrayList<>(inner);
        for (Binder binder : alt.binders()) {
          if (isValueBinder(binder)) {
            altShadow.add(binder.id().key());
          }
        }
        Expr rhs = substExpr(alt.rhs(), subst, altShadow, budget);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
      }
      return new CaseE(scrut, c.binder(), c.altType(), alts);
    }
    if (e instanceof LitE || e instanceof TickE) {
      return e;
    }
    // LetE and anything else: not inlined (stays lazy on the caller side).
    return null;
  }

  private static Arg substArg(Arg arg, Map<String, Arg> subst, List<String> shadow) {
    // B3: one map probe (the old shape probed twice per substituted variable).
    if (arg instanceof VarArg va && !shadow.contains(va.id().key())) {
      Arg actual = subst.get(va.id().key());
      if (actual != null) {
        return actual;
      }
    }
    return arg;
  }

  // --------------------------------- Tier-3 fault-reverting speculation (W32E)

  /**
   * Wave 32E Tier-3 node budget: speculative bodies above 32 nodes stay
   * lazy. Tier-3 covers the {@code (16, 32]} band Tier-2 cannot discharge
   * statically: the shape is pure with every fault revertible (arithmetic,
   * div-zero, {@code raise#}, forcing an unevaluated reference), so the
   * {@link ghcjvm.rts.SpeculationProfiler} fast path may evaluate it under
   * bounded fuel and materialize the exact lazy {@code Thunk} on any abort.
   * Admission never changes Tier-1/Tier-2 behavior: {@link #classify} does
   * not consult this section.
   */
  public static final int TIER3_NODE_BUDGET = 32;

  /**
   * Wave 32E: primops whose only faults revert cleanly at runtime. The
   * integer division/remainder family faults exclusively with
   * divide-by-zero (reverted to the lazy {@code Thunk}, preserving {@code
   * const 42 (1 `div` 0) == 42}); {@code raise#} raises a pure Haskell
   * error value (likewise reverted). Every other non-total primop (IO, STM,
   * {@code MVar}, {@code raiseIO#}, FFI, array/addr writes, tick) has
   * observable effects fuel-reversion cannot undo and stays lazy.
   */
  static final Set<String> TIER3_REVERTIBLE_PRIMOPS = Set.of(
      "quotInt#", "remInt#", "quotInt64#", "remInt64#", "quotWord#", "remWord#",
      "raise#");

  /** True for a primop whose faults revert cleanly under Tier-3 speculation. */
  public static boolean isTier3RevertiblePrimop(String name) {
    return TIER3_REVERTIBLE_PRIMOPS.contains(name);
  }

  /**
   * Wave 32E Tier-3 admission result. Pure AST analysis over JSTG: {@code
   * admit} is true only for fuel-bounded pure trees whose every fault is
   * runtime-revertible. The reason is machine-readable ({@code tier3:...}).
   */
  public record Tier3Result(boolean admit, String reason) {
    static Tier3Result admit(String reason) {
      return new Tier3Result(true, "tier3:" + reason);
    }

    static Tier3Result reject(String reason) {
      return new Tier3Result(false, "tier3:" + reason);
    }
  }

  /**
   * Wave 32E: classify one thunk right-hand side for fault-reverting
   * runtime speculation. Never throws: unexpected shapes reject (stay lazy).
   * This entry point is independent of {@link #classify}: Tier-1 and Tier-2
   * decisions are 100% unchanged.
   */
  public static Tier3Result classifyTier3(Expr body, Ctx ctx) {
    try {
      if (!isEnabled()) {
        return Tier3Result.reject("disabled");
      }
      if (mentions(body, ctx.selfKey())) {
        return Tier3Result.reject("self-reference");
      }
      int[] fuel = {TIER3_NODE_BUDGET};
      if (isTier3Tree(body, Map.of(), ctx, fuel)) {
        return Tier3Result.admit("fault-reverting-pure");
      }
      return Tier3Result.reject("non-speculative-shape");
    } catch (RuntimeException e) {
      return Tier3Result.reject("analysis-error");
    }
  }

  /** Wave 32E: shorthand for {@code classifyTier3(body, ctx).admit()}. */
  public static boolean isTier3SpeculativeCandidate(Expr body, Ctx ctx) {
    return classifyTier3(body, ctx).admit();
  }

  /**
   * True when {@code e} evaluates a fuel-bounded pure tree with no
   * observable side effects. Unlike Tier-1, bare references to unevaluated
   * locals, division by an unproven divisor, and {@code raise#} are
   * admitted: forcing may bounce, fault, or raise, and the runtime reverts
   * to the exact lazy {@code Thunk} under bounded fuel, so bottom is
   * preserved bit-for-bit. Calls, ticks, and effect primops are rejected.
   */
  private static boolean isTier3Tree(Expr e, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (e instanceof ConE con) {
      return isTier3Con(con, env, ctx);
    }
    if (e instanceof App app) {
      if (!app.args().isEmpty()) {
        return false;
      }
      return isTier3Loadable(app.fun(), env, ctx);
    }
    if (e instanceof LitE) {
      return true;
    }
    if (e instanceof OpE op) {
      return isTier3Primop(op, env, ctx);
    }
    if (e instanceof CaseE c) {
      return isTier3Case(c, env, ctx, fuel);
    }
    if (e instanceof LetE let) {
      return isTier3ConLet(let, env, ctx, fuel);
    }
    return false;
  }

  /**
   * A bare load is speculable when it names an available local (evaluated
   * or not — forcing may bounce and revert under fuel) or an admitted
   * static program reference.
   */
  private static boolean isTier3Loadable(Ident var, Map<String, Alias> env, Ctx ctx) {
    Alias a = env.get(var.key());
    if (a != null) {
      return !a.word();
    }
    if (!var.isLocal()) {
      return ctx.staticRefs().contains(var.key());
    }
    return ctx.availableKeys().contains(var.key())
        && Boolean.TRUE.equals(ctx.refOf().get(var.key()));
  }

  /** True for a boxed constructor allocation over available arguments. */
  private static boolean isTier3Con(ConE con, Map<String, Alias> env, Ctx ctx) {
    Constructor desc = ctx.ctors().get(con.con().key());
    if (desc == null || desc.unboxed() != null || desc.fieldReps() == null) {
      return false;
    }
    List<Rep> fields = desc.fieldReps();
    if (con.args().size() != fields.size()) {
      return false;
    }
    for (int i = 0; i < fields.size(); i++) {
      Rep field = fields.get(i);
      if (field == null || field.isVoid()) {
        return false;
      }
      if (!checkArg(con.args().get(i), field.isRef(), env, ctx)) {
        return false;
      }
    }
    return true;
  }

  /**
   * True for a whitelisted total primop over word-lane arguments, or a
   * {@link #TIER3_REVERTIBLE_PRIMOPS} fault-revertible primop over
   * available arguments (any divisor shape: a zero divisor reverts at
   * runtime). Effect, control, and unregistered primops stay lazy.
   */
  private static boolean isTier3Primop(OpE op, Map<String, Alias> env, Ctx ctx) {
    if (!"primop".equals(op.op().k())) {
      return false;
    }
    if ("raise#".equals(op.op().name())) {
      // Pure bottom: raises a Haskell error value with no prior effects.
      // Admitted when the error payload is available; the runtime reverts
      // to the lazy Thunk so `const 42 (error "boom") == 42` holds.
      return op.args().size() == 1 && checkArg(op.args().get(0), true, env, ctx);
    }
    boolean revertible = isTier3RevertiblePrimop(op.op().name());
    if (!revertible && !isTotalPrimop(op.op().name())) {
      return false;
    }
    Primops.Spec spec = Primops.specOrNull(op.op().name());
    if (spec == null || Primops.isControlEffect(op.op().name())) {
      return false;
    }
    if (op.args().size() != spec.arity()) {
      return false;
    }
    for (Rep rep : spec.argReps()) {
      if (rep.isVoid()) {
        return false;
      }
    }
    int words = 0;
    for (int i = 0; i < spec.resultReps().size(); i++) {
      if (!spec.resultReps().get(i).isVoid()) {
        words++;
        if (spec.resultIsRef(i)) {
          return false;
        }
      }
    }
    if (words != 1) {
      return false;
    }
    for (int i = 0; i < op.args().size(); i++) {
      if (!checkArg(op.args().get(i), spec.argIsRef(i), env, ctx)) {
        return false;
      }
    }
    return true;
  }

  /** Tier-3 case: a Tier-3 scrutinee with every alternative Tier-3. */
  private static boolean isTier3Case(CaseE c, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    boolean scrutOk;
    if (c.scrut() instanceof App scrut && scrut.args().isEmpty()) {
      scrutOk = isTier3Loadable(scrut.fun(), env, ctx) || isTier3Word(c.scrut(), env, ctx, fuel);
    } else {
      scrutOk = isTier3Word(c.scrut(), env, ctx, fuel);
    }
    if (!scrutOk) {
      return false;
    }
    Map<String, Alias> inner = new HashMap<>(env);
    if (isValueBinder(c.binder())) {
      if (c.binder().reps().size() != 1 || c.binder().reps().get(0).isVoid()) {
        return false;
      }
      inner.put(c.binder().id().key(),
          new Alias(c.binder().reps().get(0).isRef() ? false : true, null));
    }
    for (Alt alt : c.alts()) {
      if (fuel[0]-- <= 0) {
        return false;
      }
      if (!alt.c().equals("lit") && !alt.c().equals("data") && !alt.c().equals("default")) {
        return false;
      }
      Map<String, Alias> altEnv = new HashMap<>(inner);
      for (Binder binder : alt.binders()) {
        if (!isValueBinder(binder) || binder.reps().size() != 1
            || binder.reps().get(0).isVoid()) {
          return false;
        }
        altEnv.put(binder.id().key(),
            new Alias(binder.reps().get(0).isRef() ? false : true, null));
      }
      if (alt.lit() == null && alt.c().equals("lit")) {
        return false;
      }
      if (!isTier3Tree(alt.rhs(), altEnv, ctx, fuel)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Tier-3 non-recursive {@code LetE} of {@code ConRhs} (STG/JSTG ANF boxes,
   * WHNF by construction) around a Tier-3 body.
   */
  private static boolean isTier3ConLet(LetE let, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (let.rec() || let.noEscape() || let.binds().isEmpty()) {
      return false;
    }
    Map<String, Alias> inner = new HashMap<>(env);
    for (Bind b : let.binds()) {
      if (fuel[0]-- <= 0) {
        return false;
      }
      if (!(b.rhs() instanceof ConRhs con)) {
        return false;
      }
      if (b.binder().reps().size() != 1 || b.binder().reps().get(0).isVoid()
          || !b.binder().reps().get(0).isRef()) {
        return false;
      }
      if (!isTier3Con(new ConE(con.con(), con.args(), List.of()), inner, ctx)) {
        return false;
      }
      inner.put(b.binder().id().key(), new Alias(false, con.con().key()));
    }
    return isTier3Tree(let.body(), inner, ctx, fuel);
  }

  /**
   * True when {@code e} evaluates a word with no divergence, throw, or
   * effects beyond a revertible fault: an available word local, a word
   * literal, or a Tier-3 primop over word arguments.
   */
  private static boolean isTier3Word(Expr e, Map<String, Alias> env, Ctx ctx, int[] fuel) {
    if (fuel[0]-- <= 0) {
      return false;
    }
    if (e instanceof App app && app.args().isEmpty()) {
      Alias a = env.get(app.fun().key());
      if (a != null) {
        return a.word();
      }
      if (!app.fun().isLocal() || !ctx.availableKeys().contains(app.fun().key())) {
        return false;
      }
      return Boolean.FALSE.equals(ctx.refOf().get(app.fun().key()));
    }
    if (e instanceof LitE lit) {
      return litBank(lit.lit()) == 0;
    }
    if (e instanceof OpE op) {
      return isTier3Primop(op, env, ctx);
    }
    return false;
  }

  // ------------------------- v2 dynamic-remainder analysis (W41-07)

  /**
   * Note [OptimisticEval v2 Dynamic-Remainder Analysis]
   *
   * <p>Wave 41 iso-w41-07 (PRD section 7): Tier-1/2 discharge only the
   * <em>statically</em> total band. The large dynamic middle class —
   * non-recursive {@code let x = rhs} sites whose right-hand side is
   * non-effectful but not statically total (guarded division, case on
   * not-yet-proven input, bounded fuel) — stays lazy today and still pays
   * one {@code Thunk} alloc/claim/update round trip per site. This section
   * is the compiler-side static pre-check for the profile-guided remainder:
   * it admits exactly the sites the runtime can evaluate under fault
   * reversion, and defers or rejects everything else to the lazy
   * {@code Thunk} shape.
   * See Note [SpeculativeEvalBootstrap v2 Fault-Reverting Optimistic Eval].
   *
   * <p>Admission is the conjunction of three gates: (1) the master switch
   * ({@link #isEnabled}) is on; (2) the Tier-1/2 static classifier does
   * <em>not</em> already accept the tree (statically total sites stay on
   * the zero-overhead static path — v2 is the remainder, never a
   * duplicate); (3) the tree is fuel-bounded pure under the exact Tier-3
   * revertibility vocabulary ({@link #isTier3Tree} with
   * {@link #V2_NODE_BUDGET} fuel: unproven-divisor division, case on
   * unevaluated input, pure bottom, and bounded ANF lets revert cleanly,
   * while calls, ticks, unknown primops, and the explicit
   * {@link #V2_EFFECT_PRIMOPS} effect list stay lazy).
   *
   * <p>Gating and default state: v2 is inert in production until the
   * designated Codegen emission slice wires it behind the
   * {@code -foptimistic-eval-v2} / {@code ghcjvm.codegen.optimisticEvalV2}
   * gate (default false until A/B proven; per-compilation immutable
   * config, never a mutable static). Nothing in this wave's production
   * path calls {@link #classifyV2}: Tier-1/2 behavior is 100% unchanged,
   * and the analysis is covered by the Wave 41 triad check. A classifier
   * bug can only break compilation, never runtime semantics, because the
   * emitter (a later slice) must revalidate every accepted shape and the
   * runtime reverts any fault to the exact unevaluated {@code Thunk}.
   */
  public static final int V2_NODE_BUDGET = 16;

  /**
   * Wave 41 v2 warmup depth: a site samples consumption over this many
   * {@code warmupProbe} allocations before the runtime commits to
   * {@code $specFast} or permanently reverts to {@code $specLazy}. Mirrors
   * {@code SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES}; the two
   * constants are asserted equal by the triad check.
   */
  public static final int V2_WARMUP_SAMPLES = 16;

  /**
   * Wave 41 v2 eager fuel: at most this many nested eager steps run before
   * the runtime bounces to the lazy {@code Thunk}. Mirrors
   * {@code SpeculativeEvalBootstrap.EAGER_BUDGET}; asserted equal by the
   * triad check.
   */
  public static final int V2_EAGER_BUDGET = 16;

  /**
   * Wave 41 v2 steady-state abort ceiling: a committed fast site flips
   * permanently lazy once cumulative {@code aborts / evals} exceeds this
   * ratio (2%, i.e. 1/50). Mirrors the bootstrap constants; asserted by
   * the triad check.
   */
  public static final int V2_ABORT_FLIP_NUM = 1;

  /** Wave 41 v2 abort-ceiling denominator (percent-of-50 scale). */
  public static final int V2_ABORT_FLIP_DEN = 50;

  /**
   * Wave 41 v2 effect/doubt denylist (PRD section 7 strict side-effect
   * ban, C-11): mutable-state, STM, async-exception, and FFI-adjacent
   * primops that fuel reversion cannot undo. Membership is checked before
   * the Tier-3 vocabulary, so the reason always reads
   * {@code v2:effectful-primop}; primops outside this list are still gated
   * downstream by Tier-3's spec/control-effect checks (unknown primops
   * stay lazy). This list names representatives, not an exhaustive RTS
   * surface: exhaustiveness is not required because the downstream gate
   * defaults to reject.
   */
  static final Set<String> V2_EFFECT_PRIMOPS = Set.of(
      "readMutVar#", "writeMutVar#", "newMutVar#",
      "readMVar#", "takeMVar#", "putMVar#", "newMVar#",
      "readTVar#", "writeTVar#", "newTVar#", "retry#", "catchSTM#",
      "readMutableByteArray#", "writeMutableByteArray#",
      "newPinnedByteArray#", "raiseIO#", "catch#", "mask#",
      "fork#", "killThread#", "noDuplicate#");

  /** True for a primop name the v2 pre-check bans outright (C-11). */
  public static boolean isV2BannedPrimop(String name) {
    return name != null && V2_EFFECT_PRIMOPS.contains(name);
  }

  /**
   * Wave 41 v2 admission result. Pure AST analysis over JSTG:
   * {@code admit} is true only for the dynamic remainder band (pure,
   * fuel-bounded, fault-revertible, and not already statically total).
   * The reason is machine-readable ({@code v2:...}).
   */
  public record V2Result(boolean admit, String reason) {
    static V2Result admit(String reason) {
      return new V2Result(true, "v2:" + reason);
    }

    static V2Result reject(String reason) {
      return new V2Result(false, "v2:" + reason);
    }
  }

  /**
   * Wave 41 v2: classify one thunk right-hand side for profile-guided
   * fault-reverting speculation. Never throws: unexpected shapes reject
   * (stay lazy). Independent of {@link #classify}: Tier-1/2 decisions are
   * 100% unchanged (this method only <em>reads</em> them to defer the
   * statically total band back to the static path).
   */
  public static V2Result classifyV2(Expr body, Ctx ctx) {
    try {
      if (!isEnabled()) {
        return V2Result.reject("disabled");
      }
      if (mentions(body, ctx.selfKey())) {
        return V2Result.reject("self-reference");
      }
      if (classify(body, ctx).eager()) {
        return V2Result.reject("static-total");
      }
      String banned = bannedPrimopIn(body, new int[] {100000});
      if (banned != null) {
        return V2Result.reject("effectful-primop-" + banned);
      }
      int[] fuel = {V2_NODE_BUDGET};
      if (isTier3Tree(body, Map.of(), ctx, fuel)) {
        return V2Result.admit("dynamic-remainder");
      }
      return V2Result.reject("non-revertible-shape");
    } catch (RuntimeException e) {
      return V2Result.reject("analysis-error");
    }
  }

  /**
   * First banned-effect primop name occurring anywhere in {@code e}, or
   * null when the tree is clean. Conservative: exhaustion of the step
   * budget reports a hit (stays lazy).
   */
  private static String bannedPrimopIn(Expr e, int[] budget) {
    if (budget[0]-- <= 0) {
      return "<fuel>";
    }
    if (e instanceof OpE op) {
      if ("primop".equals(op.op().k()) && isV2BannedPrimop(op.op().name())) {
        return op.op().name();
      }
      return null;
    }
    if (e instanceof LitE) {
      return null;
    }
    if (e instanceof App app) {
      return null;
    }
    if (e instanceof ConE) {
      return null;
    }
    if (e instanceof CaseE c) {
      String hit = bannedPrimopIn(c.scrut(), budget);
      if (hit != null) {
        return hit;
      }
      for (Alt alt : c.alts()) {
        hit = bannedPrimopIn(alt.rhs(), budget);
        if (hit != null) {
          return hit;
        }
      }
      return null;
    }
    if (e instanceof LetE let) {
      for (Bind bind : let.binds()) {
        if (bind.rhs() instanceof Closure cl) {
          String hit = bannedPrimopIn(cl.body(), budget);
          if (hit != null) {
            return hit;
          }
        } else if (bind.rhs() instanceof ConRhs) {
          continue;
        } else {
          return "<rten>";
        }
      }
      return bannedPrimopIn(let.body(), budget);
    }
    if (e instanceof TickE tick) {
      return bannedPrimopIn(tick.body(), budget);
    }
    return "<shape>";
  }

  /** True when {@code key} occurs anywhere in {@code e} (conservative). */
  private static boolean mentions(Expr e, String key) {
    return mentions(e, key, new int[] {100000});
  }

  private static boolean mentions(Expr e, String key, int[] budget) {
    if (budget[0]-- <= 0) {
      return true;
    }
    // W287: LitE is a leaf; testing it first saves the App/ConE/
    // OpE instanceof chain on literal scrutinees (disjoint types).
    if (e instanceof LitE) {
      return false;
    }
    if (e instanceof App app) {
      if (app.fun().key() == key || app.fun().key().equals(key)) {
        return true;
      }
      for (Arg arg : app.args()) {
        if (arg instanceof VarArg va && (va.id().key() == key || va.id().key().equals(key))) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof ConE con) {
      for (Arg arg : con.args()) {
        if (arg instanceof VarArg va && (va.id().key() == key || va.id().key().equals(key))) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof OpE op) {
      for (Arg arg : op.args()) {
        if (arg instanceof VarArg va && (va.id().key() == key || va.id().key().equals(key))) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (mentions(c.scrut(), key, budget)) {
        return true;
      }
      for (Alt alt : c.alts()) {
        if (mentions(alt.rhs(), key, budget)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE let) {
      for (Bind bind : let.binds()) {
        if (bind.binder().id().key() == key || bind.binder().id().key().equals(key)) {
          return true;
        }
        if (bind.rhs() instanceof Closure cl && mentions(cl.body(), key, budget)) {
          return true;
        }
      }
      return mentions(let.body(), key, budget);
    }
    return true;
  }
}
