// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.ImportDirectLowering;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.Primops;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 40: general demand-driven thunk elision
 * ({@code "demand-thunk-elision"}).
 *
 * <p>Eliminates graph-reduction {@code Thunk} allocation and update traffic
 * using only general STG/JSTG semantics: callee strictness (frontend {@code
 * OptFacts} demand signatures plus locally derived entry strictness),
 * single-use cardinality, immediate-scrutinee evaluation, and provably total
 * right-hand sides. No benchmark, module, symbol, or literal recognition of
 * any kind: every rule is keyed on update markers, demand facts, use counts,
 * and expression shapes.
 *
 * <p>Rules (all fail closed, iterated to fixpoint; every rewrite preserves
 * exact lazy semantics):
 *
 * <ol>
 *   <li>{@code strict-call-arg}: a non-recursive {@code let}-bound
 *       {@code updatable} 0-argument thunk used exactly once, as argument
 *       {@code i} of a saturated call to a known function that provably
 *       demands argument {@code i}, is evaluated strictly at the call site:
 *       {@code let t = RHS in E[f ... t ...]} becomes {@code E[case RHS of
 *       t -> f ... t ...]} and the {@code let} binding disappears. The
 *       callee must be a known function value (a {@link Closure} with
 *       formal parameters, so entering it cannot fail), the call saturated,
 *       and the use reachable from the {@code let} body through
 *       {@code LetE}-body / {@code CaseE}-scrutinee spine positions only
 *       (never under a lambda, a case alternative, or a heap constructor),
 *       with ticks transparent (See Note [Tick-transparent strict-let
 *       elision]) and no shadowing of the right-hand side's free
 *       variables. Demand must be <em>demands-first</em> (the callee cases
 *       the formal on entry, derived locally, so the hoisted evaluation
 *       cannot overtake any other effect) or, for frontend {@code S} demand
 *       tokens whose order is unspecified, the right-hand side must be a
 *       provably total value ({@link LitE} or {@link ConE}). This removes
 *       the {@code Thunk} allocation, the {@code UpdateFrame} push, and the
 *       {@code Thunk.publish} entirely. A bottom callee, an unsaturated
 *       call, a lazy callee, a shared thunk, or any capture vetoes the
 *       rewrite.</li>
 *   <li>{@code enclosing-case-collapse}: {@code let t = RHS in case t of
 *       alts} (non-recursive, non-empty alternatives) becomes {@code case
 *       RHS of b { alts[t := b] }} via capture-avoiding substitution. A
 *       multi-bind group keeps its siblings outside the forced scrutinee
 *       ({@code let s.. in case RHS of b { ... }}). See Note [Multi-bind
 *       enclosing-case collapse]. The scrutinee is already demanded, so
 *       strict evaluation is identical; memoization is unobservable
 *       because the case binder holds the single computed value.</li>
 *   <li>{@code trivial-thunk-inline}: a single-use thunk whose body is
 *       already a value ({@link LitE}, {@link ConE}) is inlined at its one
 *       use; an indirection body ({@code App(v, [])}) is inlined only on a
 *       demanded spine. Values cannot diverge, so placement is
 *       unobservable; indirections evaluate at the same program point.</li>
 *   <li>{@code single-entry-demote}: a local non-recursive {@code
 *       updatable} thunk referenced exactly once, as a {@code CaseE}
 *       scrutinee outside any nested closure or heap capture and with no
 *       continuation capture in scope, is marked {@code "single-entry"} so
 *       lowering skips the {@code UpdateFrame} and the completion
 *       indirection. The marking mirrors {@link
 *       ghcjvm.compiler.SingleEntryThunkLowering}'s eligibility exactly, so
 *       code generation re-verifies it fail-closed.</li>
 *   <li>{@code strict-actual-prefetch}: a demanded call site {@code case
 *       (F y) of alts} whose callee's sole strict argument is a lifted
 *       variable actual {@code y} ({@link Kind#LAZY_S} frontend demand) is wrapped as
 *       {@code case y of { default -> case (F y) of alts }}. Forcing an
 *       argument the callee demands on every path preserves exact lazy
 *       semantics while evaluating a shared loop element once instead of
 *       re-entering its thunk at every strict use. See Note
 *       [Strict-actual prefetch].</li>
 * </ol>
 *
 * <p>Strictness source ({@link #strictnessEnvOf}): frontend {@code
 * strictness} {@code S} tokens (validated arity and vocabulary, trusted
 * like the existing {@code tag_sig == "whnf"} elision) union locally
 * derived entry strictness (a body that, past lazy {@code LetE} and {@code
 * TickE} prefixes, immediately cases a formal, or tail-calls a formal in
 * function position). Cross-module callees contribute frontend facts; the
 * whole-program document set is the closed program, never a benchmark
 * allowlist.
 */

/*
 * Note [Strict-call cases are poly, not alg]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The strict-call-arg case drives evaluation of an arbitrary lifted
 * right-hand side ({@code case RHS of b { default -> call }}): the
 * scrutinee's type constructor is unknowable in general, and only a
 * default alternative is emitted. The wire-representable kind for that
 * shape is {@code poly} (no tycon by definition): {@link Reader} refuses
 * an {@code alg} case with no tycon, and {@link Writer} throws on
 * {@code alg} without one, while {@link JstgOpt} promises {@link Writer}
 * round-trips optimized documents. Codegen evaluates the scrutinee
 * before dispatch identically for single-default {@code poly} and {@code
 * alg} (enter-then-case forces WHNF; the dispatch arms converge on the
 * default), so the kind change is behavior-preserving.
 *
 * <p>Note [Strict-actual prefetch].
 *
 * <p>A demanded call {@code case (F y) of alts} evaluates {@code F y} to
 * WHNF. When {@code F} demands {@code y} on every path (frontend {@code S}
 * demand, {@link Kind#LAZY_S}), {@code y} is forced during that evaluation
 * on every path that reaches the call. Wrapping the site as {@code case y
 * of { default -> case (F y) of alts }} forces {@code y} at the same
 * program point (no hoisting across bindings or effects: the wrapper sits
 * exactly around the site) and is denotationally identical: when {@code y}
 * is bottom both forms diverge, otherwise both evaluate {@code F y} with
 * an evaluated argument. This mirrors what GHC's own worker/wrapper split
 * does with {@code S} demands (case the demanded formal at the worker) and
 * trusts the same frontend demand facts as the other rules here.
 *
 * <p>The win is operational: without the wrapper, every strict use of a
 * shared lifted actual re-enters its thunk (slow-path call dispatch when
 * the argument is not yet evaluated). With the wrapper, the first strict
 * use evaluates it once and later uses observe an evaluated value. The
 * wrapper reuses the site's own binder key (dead: nothing references the
 * prefetch binder since the inner site rebinds the same key), so no fresh
 * names and no capture are introduced. The wrapper binder carries the
 * actual's representations, never the site's: the wrapper scrutinizes the
 * actual (a lifted variable), and reusing the site binder's reps binds a
 * lifted scrutinee as unboxed (or vice versa), emitting an ill-typed local
 * store (P0 job-1343: a lifted actual wrapped under an {@code int} site
 * binder emitted {@code ALOAD} into {@code LSTORE}, refused as "Operand
 * stack underflow"). Evaluation order is unchanged relative to the call
 * only when this actual is the callee's sole strict argument: with any
 * other strict argument present, the wrapper forces this actual before
 * an argument the callee evaluates first (frontend {@code S} fixes no
 * evaluation order; a callee seq-ing two strict arguments in order was
 * observed evaluating the second first, reversing trace order). So,
 * unlike {@code strict-call-arg} (which hoists evaluation across the
 * {@code let} and therefore needs entry demand or a total right-hand
 * side), multi-strict callees fail closed here. Sole-strict callees
 * fail closed the same way when the body head evaluates anything else
 * before demanding the formal (a case/call/primop on another expression,
 * or a prefix let rebinding the formal's key so the demanded variable
 * is the let's thunk): see {@link #headPrefetchSafe}, whose verdict is
 * filed per position in {@link StrictSig#prefetchSafe}.
 *
 * <p>Fail-closed gates: the callee must be saturated, carry exactly one
 * strict argument in total, and that argument must be a {@link
 * Kind#LAZY_S} demand on the actual position ({@link Kind#ENTRY} callees
 * already force first, so prefetching is pure overhead there); the actual
 * must be a lifted variable whose representations are known in scope (never
 * an unboxed payload, for which a {@code poly} force is not
 * wire-representable); the call result must be demanded (non-empty
 * alternatives); the site binder has a non-null identifier (reused on
 * the wrapper with the actual's single lifted representation, never the
 * site binder's unboxed/multi reps); and the actual must not already be
 * forced on the path (a
 * threaded forced set records enclosing evaluates: default-seq and data
 * case scrutinees plus case binders, which name WHNF values). No
 * benchmark, module, symbol, or literal recognition of any kind: the rule
 * keys only on demand facts, saturation, representations, and expression
 * shapes.
 */
public final class DemandThunkElisionPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "demand-thunk-elision";

  /** Rule names for match/rewrite statistics. */
  public static final String STRICT_CALL_ARG = "strict-call-arg";
  public static final String SINGLE_ENTRY_DEMOTE = "single-entry-demote";
  public static final String TRIVIAL_THUNK_INLINE = "trivial-thunk-inline";
  public static final String ENCLOSING_CASE_COLLAPSE = "enclosing-case-collapse";
  public static final String STRICT_ACTUAL_PREFETCH = "strict-actual-prefetch";
  public static final String STRICT_OP_ARG = "strict-op-arg";

  /** Maximum fixpoint sweeps over one document (rewrites are monotone). */
  private static final int MAX_ITERS = 8;

  /**
   * Strictness signature of one callee: arity plus, per argument position,
   * whether the callee demands that argument first on every path
   * ({@link Kind#ENTRY}) or merely demands it on every path ({@link
   * Kind#LAZY_S}, from frontend {@code S} tokens whose demand order is
   * unspecified).
   */
  public enum Kind {
    /** Entry demand: the callee cases (or tail-calls) the formal first. */
    ENTRY,
    /** Frontend {@code S}: demanded on every path, order unspecified. */
    LAZY_S
  }

  /**
   * Arity plus per-position demand kinds for one callee, and the
   * {@code LAZY_S} positions whose body head evaluates nothing before
   * demanding that formal (see {@link #headPrefetchSafe}); prefetch of a
   * position outside this set fails closed.
   */
  public record StrictSig(int arity, Map<Integer, Kind> strictArgs,
      Set<Integer> prefetchSafe) {
    /** Fail-closed construction: no position is prefetch-safe. */
    public StrictSig(int arity, Map<Integer, Kind> strictArgs) {
      this(arity, strictArgs, Set.of());
    }

    /** Null-normalizing canonical form: missing maps read as empty. */
    public StrictSig {
      strictArgs = strictArgs == null ? Map.of() : strictArgs;
      prefetchSafe = prefetchSafe == null ? Set.of() : Set.copyOf(prefetchSafe);
    }
  }

  private final Map<String, StrictSig> extraEnv;

  /** Intra-module pass: strictness is derived from this document alone. */
  public DemandThunkElisionPass() {
    this(Map.of());
  }

  /**
   * Pass with an additional cross-module strictness environment (binder key
   * to signature, see {@link #strictnessEnvOf}). Keys are canonical binder
   * keys, never symbol names.
   */
  public DemandThunkElisionPass(Map<String, StrictSig> extraEnv) {
    this.extraEnv = extraEnv == null ? Map.of() : Map.copyOf(extraEnv);
  }

  @Override
  public String name() {
    return NAME;
  }

  /**
   * Build a whole-program strictness environment from a closed set of
   * module documents: frontend {@code S} demand facts union locally
   * derived entry strictness, for every top-level function binding. Only
   * function closures (non-empty formal lists, non-join, non-dead-end)
   * contribute; thunks, constructors, and unknown shapes never do.
   */
  public static Map<String, StrictSig> strictnessEnvOf(Iterable<Doc> docs) {
    Map<String, StrictSig> env = new LinkedHashMap<>();
    if (docs == null) {
      return env;
    }
    List<Doc> list = new ArrayList<>();
    for (Doc doc : docs) {
      if (doc != null) {
        list.add(doc);
      }
    }
    // Pass 1 derives 1-level entry strictness; pass 2 adds one
    // through-call level against pass-1 facts (See Note [Two-level
    // strict scrutiny through a strict call]). ENTRY wins on merge.
    for (int pass = 0; pass < 2; pass++) {
      for (Doc doc : list) {
        for (Item item : doc.bindings()) {
          if (item instanceof BindGroup g) {
            for (Bind b : g.binds()) {
              StrictSig sig = strictSigOf(doc, b, null, pass == 0 ? null : env);
              if (sig != null) {
                env.merge(b.binder().id().key(), sig, DemandThunkElisionPass::mergeSig);
              }
            }
          }
        }
      }
    }
    return env;
  }

  /** Union of two sigs for one key: ENTRY beats LAZY_S, safe sets union. */
  private static StrictSig mergeSig(StrictSig a, StrictSig b) {
    Map<Integer, Kind> strict = new HashMap<>(a.strictArgs());
    for (Map.Entry<Integer, Kind> e : b.strictArgs().entrySet()) {
      if (e.getValue() == Kind.ENTRY || !strict.containsKey(e.getKey())) {
        strict.put(e.getKey(), e.getValue());
      }
    }
    Set<Integer> safe = new HashSet<>(a.prefetchSafe());
    safe.addAll(b.prefetchSafe());
    return new StrictSig(a.arity(), Map.copyOf(strict), Set.copyOf(safe));
  }

  /**
   * Strictness signature of one binding, or null when the binding is not a
   * known function or has no strict argument. Frontend {@code S} tokens are
   * validated (arity match, known vocabulary) and contribute {@link
   * Kind#LAZY_S}; locally derived entry strictness contributes {@link
   * Kind#ENTRY} and wins on shared positions.
   */
  static StrictSig strictSigOf(Doc doc, Bind b) {
    return strictSigOf(doc, b, null);
  }

  /**
   * {@link #strictSigOf(Doc, Bind)} with carried facts for rewritten binds:
   * {@code JstgOpt.carryFacts} only re-files facts after the whole pass, so
   * fixpoint iterations consult this map first (identity-keyed, arity is
   * never changed by this pass) and fall back to the document registry.
   */
  static StrictSig strictSigOf(Doc doc, Bind b, IdentityHashMap<Bind, OptFacts> carried) {
    return strictSigOf(doc, b, carried, null);
  }

  /**
   * {@link #strictSigOf(Doc, Bind, IdentityHashMap)} with the strictness
   * environment of already-derived callees, enabling one through-call
   * level of entry derivation. See Note [Two-level strict scrutiny
   * through a strict call]. A null environment derives 1-level facts only.
   */
  static StrictSig strictSigOf(Doc doc, Bind b, IdentityHashMap<Bind, OptFacts> carried,
      Map<String, StrictSig> env) {
    if (b == null || !(b.rhs() instanceof Closure c)) {
      return null;
    }
    if (c.args().isEmpty() || "jumped-to".equals(c.update()) || c.deadEnd()) {
      return null;
    }
    Map<Integer, Kind> strict = new HashMap<>();
    Map<String, Integer> formalIndex = new HashMap<>();
    for (int i = 0; i < c.args().size(); i++) {
      Binder a = c.args().get(i);
      if (a != null && a.id() != null) {
        formalIndex.putIfAbsent(a.id().key(), i);
      }
    }
    OptFacts facts = carried != null ? carried.get(b) : null;
    if (facts == null && doc != null) {
      facts = ImportDirectLowering.optFactsFor(doc, b);
    }
    if (facts != null && facts.strictness() != null) {
      List<String> toks = facts.strictness();
      boolean valid = toks.size() == c.args().size();
      if (valid) {
        for (String tok : toks) {
          if (!"S".equals(tok) && !"L".equals(tok) && !"A".equals(tok)) {
            valid = false;
            break;
          }
        }
      }
      if (valid) {
        for (int i = 0; i < toks.size(); i++) {
          if ("S".equals(toks.get(i))) {
            strict.put(i, Kind.LAZY_S);
          }
        }
      }
    }
    for (int entry : entryStrictPositions(c, formalIndex, env)) {
      strict.put(entry, Kind.ENTRY);
    }
    if (strict.isEmpty()) {
      return null;
    }
    Set<Integer> safe = new HashSet<>();
    for (Map.Entry<Integer, Kind> e : strict.entrySet()) {
      if (e.getValue() == Kind.LAZY_S && headPrefetchSafe(c, e.getKey(), env)) {
        safe.add(e.getKey());
      }
    }
    return new StrictSig(c.args().size(), Map.copyOf(strict), Set.copyOf(safe));
  }

  /**
   * Formal positions the closure demands first on every path: the body,
   * past lazy {@code LetE} and profiling {@code TickE} prefixes only,
   * either cases a formal ({@code case x of ...} with alternatives) or
   * tail-calls a formal in function position ({@code x args...}, entering
   * the formal before anything else). A prefix let rebinding the formal's
   * key shadows it: the following case/tail-call then enters the let
   * thunk (whose right-hand side evaluates first), not the formal, so a
   * shadowed key yields nothing. Any other body shape yields nothing
   * (fail closed).
   */
  private static Set<Integer> entryStrictPositions(
      Closure c, Map<String, Integer> formalIndex, Map<String, StrictSig> env) {
    Set<Integer> out = new HashSet<>();
    Set<String> shadowed = new HashSet<>();
    Expr e = c.body();
    while (true) {
      if (e instanceof TickE t) {
        e = t.body();
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b != null && b.binder() != null && b.binder().id() != null) {
            shadowed.add(b.binder().id().key());
          }
        }
        e = l.body();
      } else {
        break;
      }
      if (e == null) {
        return Set.of();
      }
    }
    if (e instanceof CaseE k) {
      if (k.alts() == null || k.alts().isEmpty()) {
        return Set.of();
      }
      Expr scrut = unwrapTicks(k.scrut());
      if (scrut instanceof OpE oe) {
        // See Note [Strict primop arguments].
        out.addAll(strictFormalsInOp(oe, formalIndex, shadowed));
        return out;
      }
      if (scrut instanceof App s && s.fun() != null) {
        if (s.args().isEmpty()) {
          Integer idx = formalIndex.get(s.fun().key());
          if (idx != null && !shadowed.contains(s.fun().key())) {
            out.add(idx);
          }
        } else {
          // See Note [Two-level strict scrutiny through a strict call].
          out.addAll(demandsThroughCall(s, formalIndex, shadowed, env));
        }
      }
      return out;
    }
    if (e instanceof OpE oe) {
      // See Note [Strict primop arguments].
      return strictFormalsInOp(oe, formalIndex, shadowed);
    }
    if (e instanceof App a) {
      if (a.fun() == null) {
        return Set.of();
      }
      Integer idx = formalIndex.get(a.fun().key());
      if (idx != null && !shadowed.contains(a.fun().key())) {
        out.add(idx);
      } else if (!a.args().isEmpty()) {
        out.addAll(demandsThroughCall(a, formalIndex, shadowed, env));
      }
    }
    return out;
  }

  /*
   * Note [Two-level strict scrutiny through a strict call]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * One-level entry derivation recognizes a body head that cases (or
   * tail-calls) a formal directly. The widened derivation also recognizes
   * a body head whose demanded evaluation goes through one saturated call
   * to a callee already known/entry-derived strict at the passed position:
   * {@code case (h ... x ...) of alts} with non-empty alternatives, or a
   * saturated tail call {@code h ... x ...}. Entering {@code h} cases its
   * formal before any other effect (that is what ENTRY certifies, and
   * ENTRY sigs in the environment are only ever derived from a genuine
   * non-empty case / tail-call head), so the outer formal is demanded
   * first on every path exactly as in the 1-level shape. This is the
   * common tree/parser shape: a tuple/Either-valued worker scrutinizes
   * its argument, and the caller-side function immediately cases the
   * worker's result ({@code case (h x) of (a, b) -> ...}). Derivation is
   * bounded to one through-call hop against a previously derived
   * environment (two passes in {@link #strictnessEnvOf}); no recursive
   * derivation is attempted, so self-through-calls cannot self-certify.
   *
   * <p>Fail closed: the inner call must be saturated against the inner
   * sig, the passed actual a plain variable argument at an ENTRY
   * position (a LAZY_S position certifies no order, and a formal passed
   * at a lazy position demands nothing), the callee must not be one of
   * the outer formals or shadowed by a prefix let, and the outer case
   * (when present) must have alternatives. Bottom semantics are
   * unchanged: a bottom formal diverges inside the same inner case that
   * already demanded it, at the same program point relative to every
   * other effect. INV-STACK is unchanged: the rewrite this unlocks is
   * the existing {@code case RHS of t -> call} shape evaluated by the
   * explicit-stack runtime; no Java frame becomes load-bearing and no
   * new expression shape is emitted.
   */
  /**
   * Formal positions demanded first through one saturated inner call whose
   * callee is ENTRY-strict at the passed variable-argument position.
   * See Note [Two-level strict scrutiny through a strict call].
   */
  private static Set<Integer> demandsThroughCall(App call,
      Map<String, Integer> formalIndex, Set<String> shadowed,
      Map<String, StrictSig> env) {
    if (env == null || call.fun() == null || call.args() == null
        || shadowed.contains(call.fun().key())
        || formalIndex.containsKey(call.fun().key())) {
      return Set.of();
    }
    StrictSig sig = env.get(call.fun().key());
    if (sig == null || call.args().size() != sig.arity()) {
      return Set.of();
    }
    Set<Integer> out = new HashSet<>();
    for (Map.Entry<Integer, Kind> e : sig.strictArgs().entrySet()) {
      if (e.getValue() != Kind.ENTRY || e.getKey() < 0
          || e.getKey() >= call.args().size()) {
        continue;
      }
      if (call.args().get(e.getKey()) instanceof VarArg v && v.id() != null
          && !shadowed.contains(v.id().key())) {
        Integer idx = formalIndex.get(v.id().key());
        if (idx != null) {
          out.add(idx);
        }
      }
    }
    return out;
  }

  /** Unwrap profiling/cost-centre ticks (evaluation-neutral). */
  private static Expr unwrapTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /**
   * True when {@code c}'s body head evaluates nothing before demanding
   * formal {@code pos}: past lazy {@code LetE}/{@code TickE} prefixes the
   * head either demands that formal (case scrutinee or tail-call head),
   * or is a manifest value ({@link LitE}/{@link ConE}, whose fields stay
   * unevaluated). A prefix let rebinding the formal's key shadows it (the
   * demanded variable is the let binder, whose right-hand side evaluates
   * first), and any other head shape (a case/call/primop evaluating a
   * different expression first) fails closed. Prefetching the actual
   * ahead of such a head would overtake that evaluation; see Note
   * [Strict-actual prefetch].
   */
  private static boolean headPrefetchSafe(Closure c, int pos, Map<String, StrictSig> env) {
    Binder formal = pos >= 0 && pos < c.args().size() ? c.args().get(pos) : null;
    if (formal == null || formal.id() == null) {
      return false;
    }
    String key = formal.id().key();
    Expr e = c.body();
    while (true) {
      if (e instanceof TickE t) {
        e = t.body();
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b != null && b.binder() != null && b.binder().id() != null
              && key.equals(b.binder().id().key())) {
            return false;
          }
        }
        e = l.body();
      } else {
        break;
      }
      if (e == null) {
        return false;
      }
    }
    if (e instanceof LitE || e instanceof ConE) {
      return true;
    }
    if (e instanceof CaseE k) {
      if (k.alts() == null || k.alts().isEmpty()) {
        return false;
      }
      Expr scrut = unwrapTicks(k.scrut());
      if (scrut instanceof OpE oe) {
        // See Note [Strict primop arguments].
        Map<String, Integer> fi = new HashMap<>();
        fi.put(key, pos);
        return strictFormalsInOp(oe, fi, Set.of()).contains(pos);
      }
      if (scrut instanceof App s && s.fun() != null && s.args().isEmpty()) {
        return key.equals(s.fun().key());
      }
      // See Note [Two-level strict scrutiny through a strict call]: a
      // demanded inner call that ENTRY-demands this formal first also
      // evaluates nothing before demanding it.
      return scrut instanceof App s && demandsFormalThroughCall(s, c, key, env);
    }
    if (e instanceof OpE oe) {
      // See Note [Strict primop arguments].
      Map<String, Integer> fi = new HashMap<>();
      fi.put(key, pos);
      return strictFormalsInOp(oe, fi, Set.of()).contains(pos);
    }
    if (e instanceof App a) {
      if (a.fun() != null && key.equals(a.fun().key())) {
        return true;
      }
      return a.fun() != null && !a.args().isEmpty()
          && demandsFormalThroughCall(a, c, key, env);
    }
    return false;
  }

  /**
   * True when saturated call {@code call} passes formal {@code formalKey}
   * at a position where its callee is ENTRY-strict. The callee must not be
   * one of {@code c}'s formals (an argument function value is unknown).
   * See Note [Two-level strict scrutiny through a strict call].
   */
  private static boolean demandsFormalThroughCall(App call, Closure c,
      String formalKey, Map<String, StrictSig> env) {
    if (env == null || call.fun() == null || call.args() == null) {
      return false;
    }
    for (Binder a : c.args()) {
      if (a != null && a.id() != null && call.fun().key().equals(a.id().key())) {
        return false;
      }
    }
    StrictSig sig = env.get(call.fun().key());
    if (sig == null || call.args().size() != sig.arity()) {
      return false;
    }
    for (Map.Entry<Integer, Kind> e : sig.strictArgs().entrySet()) {
      if (e.getValue() == Kind.ENTRY && e.getKey() >= 0
          && e.getKey() < call.args().size()
          && call.args().get(e.getKey()) instanceof VarArg v && v.id() != null
          && formalKey.equals(v.id().key())) {
        return true;
      }
    }
    return false;
  }

  /** Copy filed facts across a bind rebuild (arity never changes). */
  private static void copyFacts(
      IdentityHashMap<Bind, OptFacts> carried, Doc doc, Bind from, Bind to) {
    if (carried == null || from == null || to == null || from == to) {
      return;
    }
    OptFacts f = carried.get(from);
    if (f == null && doc != null) {
      f = ImportDirectLowering.optFactsFor(doc, from);
    }
    if (f != null) {
      carried.put(to, f);
    }
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    // Two-pass build (See Note [Two-level strict scrutiny through a
    // strict call]): document facts override any extra environment.
    Map<String, StrictSig> env = new LinkedHashMap<>(extraEnv);
    env.putAll(strictnessEnvOf(List.of(doc)));
    IdentityHashMap<Bind, OptFacts> carried = new IdentityHashMap<>();
    List<Item> items = new ArrayList<>(doc.bindings());
    boolean changed = true;
    boolean anyChanged = false;
    for (int iter = 0; iter < MAX_ITERS && changed; iter++) {
      // Cold sweep body lives out of line so the hot entry stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      SweepOut swept = sweepOnce(ctx, doc, items, env, carried);
      items = swept.items();
      changed = swept.changed();
      anyChanged |= changed;
    }
    if (!anyChanged) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** One fixpoint sweep over the document items. Pure move from {@link #apply}. */
  private record SweepOut(List<Item> items, boolean changed) {}

  private SweepOut sweepOnce(OptCtx ctx, Doc doc, List<Item> items,
      Map<String, StrictSig> env, IdentityHashMap<Bind, OptFacts> carried) {
    boolean changed = false;
    Map<String, StrictSig> round = new LinkedHashMap<>(env);
    List<Item> next = new ArrayList<>(items.size());
    for (Item item : items) {
      if (item instanceof BindGroup g) {
        // See Note [Shared scope maps cse-simpl-b3].
        List<Bind> binds = null;
        boolean groupChanged = false;
        List<Bind> gsrc = g.binds();
        for (int i = 0; i < gsrc.size(); i++) {
          Bind b = gsrc.get(i);
          Bind nb = rewriteBind(ctx, doc, b, round, carried);
          if (nb != b && binds == null) {
            binds = new ArrayList<>(gsrc.subList(0, i));
          }
          if (binds != null) {
            binds.add(nb);
          }
          groupChanged |= nb != b;
          StrictSig sig = strictSigOf(doc, nb, carried, round);
          if (sig != null) {
            round.put(nb.binder().id().key(), sig);
          }
        }
        changed |= groupChanged;
        next.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
      } else {
        next.add(item);
      }
    }
    return new SweepOut(next, changed);
  }

  /*
   * Note [Shared scope maps cse-simpl-b3]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The expression walks below never mutate their incoming scope maps:
   * {@code rewriteExpr} extends strictness only into a per-{@code LetE}
   * copy, and {@code prefetchWalk} copies the forced/representation maps
   * wherever it extends them, so every extension site already owns its
   * map. Three copies were still paid unconditionally: one full
   * strictness-environment copy per top-level closure in {@code
   * rewriteBind} (quadratic in the module: binds times environment
   * entries on every fixpoint sweep), one per {@code LetE} in both walks
   * even when no local bind contributed a signature, and one per nested
   * closure in the prefetch {@code LetE} arm even for argument-free
   * thunks. All three now share the incoming reference until the first
   * real extension; map contents on every path are unchanged, so every
   * demand decision is byte-identical while per-node analyzer work drops
   * to O(1) amortized on the common no-extension path.
   */
  private Bind rewriteBind(OptCtx ctx, Doc doc, Bind b, Map<String, StrictSig> env,
      IdentityHashMap<Bind, OptFacts> carried) {
    if (b.rhs() instanceof Closure c) {
      // See Note [Shared scope maps cse-simpl-b3]: rewriteExpr never
      // mutates its environment argument (every LetE extends a copy), so
      // the per-bind copy was pure garbage per sweep.
      Expr body = rewriteExpr(ctx, doc, c.body(), env, carried);
      Expr out = prefetchWalk(ctx, doc, body, env, new HashSet<>(),
          formalReps(c), carried);
      if (out != c.body()) {
        Closure nc = new Closure(c.update(), c.ccs(), c.free(), c.args(), out,
            c.typeReps(), c.deadEnd());
        Bind nb = new Bind(b.binder(), nc);
        copyFacts(carried, doc, b, nb);
        return nb;
      }
    }
    return b;
  }

  /** Representation environment seeded from one closure's formals. */
  private static Map<String, List<Rep>> formalReps(Closure c) {
    Map<String, List<Rep>> reps = new LinkedHashMap<>();
    for (Binder a : c.args()) {
      if (a != null && a.id() != null) {
        reps.put(a.id().key(), a.reps());
      }
    }
    return reps;
  }

  /**
   * Top-down strict-actual prefetch sweep for one closure body. Unlike
   * {@link #rewriteExpr}, which rebuilds bottom-up, this walk visits
   * {@code CaseE} sites before descending so an inserted prefetch marks its
   * actual forced for the whole dominated subtree (later sites on the same
   * value then fail closed as already forced instead of stacking
   * wrappers). Scoping is path-precise via copies: every binder
   * introduction refreshes the representation environment and drops the
   * shadowed key from the forced set.
   */
  private Expr prefetchWalk(OptCtx ctx, Doc doc, Expr e, Map<String, StrictSig> env,
      Set<String> forced, Map<String, List<Rep>> reps,
      IdentityHashMap<Bind, OptFacts> carried) {
    if (e instanceof CaseE c) {
      // Cold case arm lives out of line so the hot walker stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return prefetchCase(ctx, doc, c, env, forced, reps, carried);
    }
    if (e instanceof LetE l) {
      // Cold let arm lives out of line so the hot walker stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return prefetchLet(ctx, doc, l, env, forced, reps, carried);
    }
    if (e instanceof TickE t) {
      Expr body = prefetchWalk(ctx, doc, t.body(), env, forced, reps, carried);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Cold {@code CaseE} arm of {@link #prefetchWalk}: the alternative
   * lists and per-alternative scope maps stay lazy (see Note [Shared
   * scope maps cse-simpl-b3]); pure move otherwise, no decision change.
   */
  private Expr prefetchCase(OptCtx ctx, Doc doc, CaseE c,
      Map<String, StrictSig> env, Set<String> forced, Map<String, List<Rep>> reps,
      IdentityHashMap<Bind, OptFacts> carried) {
    Expr scrut = prefetchWalk(ctx, doc, c.scrut(), env, forced, reps, carried);
    CaseE cur = scrut == c.scrut() ? c
        : new CaseE(scrut, c.binder(), c.altType(), c.alts());
    CaseE wrapped = tryPrefetchSite(ctx, cur, env, forced, reps);
    CaseE node = wrapped != null ? wrapped : cur;
    Set<String> nf = new HashSet<>(forced);
    if (node.scrut() instanceof App f && f.args().isEmpty() && f.fun() != null) {
      nf.add(f.fun().key());
    }
    if (node.binder() != null && node.binder().id() != null) {
      nf.add(node.binder().id().key());
    }
    List<Alt> alts = null;
    boolean changed = node != c;
    List<Alt> src = node.alts();
    for (int i = 0; i < src.size(); i++) {
      Alt a = src.get(i);
      // See Note [Shared scope maps cse-simpl-b3]: binder-free
      // alternatives share the incoming maps (every extension site
      // copies first).
      Map<String, List<Rep>> areps = reps;
      Set<String> anf = nf;
      if (!a.binders().isEmpty()) {
        areps = new LinkedHashMap<>(reps);
        anf = new HashSet<>(nf);
        for (Binder bd : a.binders()) {
          if (bd != null && bd.id() != null) {
            areps.put(bd.id().key(), bd.reps());
            anf.remove(bd.id().key());
          }
        }
      }
      Expr rhs = prefetchWalk(ctx, doc, a.rhs(), env, anf, areps, carried);
      if (rhs != a.rhs()) {
        changed = true;
        if (alts == null) {
          alts = new ArrayList<>(src.subList(0, i));
        }
      }
      if (alts != null) {
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
    }
    return changed ? new CaseE(node.scrut(), node.binder(), node.altType(),
        alts == null ? node.alts() : List.copyOf(alts)) : node;
  }

  /**
   * Cold {@code LetE} arm of {@link #prefetchWalk}: pure move, no
   * decision change.
   */
  private Expr prefetchLet(OptCtx ctx, Doc doc, LetE l,
      Map<String, StrictSig> env, Set<String> forced, Map<String, List<Rep>> reps,
      IdentityHashMap<Bind, OptFacts> carried) {
    // See Note [Shared scope maps cse-simpl-b3]: every scope map below
    // is shared until its first real extension. Downstream walks only
    // read these maps (every extension site copies first), so sharing
    // the incoming reference is observationally identical.
    Map<String, StrictSig> inner = env;
    for (Bind b : l.binds()) {
      StrictSig sig = strictSigOf(doc, b, carried, inner);
      if (sig != null) {
        if (inner == env) {
          inner = new LinkedHashMap<>(env);
        }
        inner.put(b.binder().id().key(), sig);
      }
    }
    Map<String, List<Rep>> breps = reps;
    Set<String> bforced = forced;
    for (Bind b : l.binds()) {
      if (b.binder() != null && b.binder().id() != null) {
        if (breps == reps) {
          breps = new LinkedHashMap<>(reps);
          bforced = new HashSet<>(forced);
        }
        breps.put(b.binder().id().key(), b.binder().reps());
        bforced.remove(b.binder().id().key());
      }
    }
    List<Bind> binds = null;
    boolean changed = false;
    List<Bind> src = l.binds();
    for (int i = 0; i < src.size(); i++) {
      Bind b = src.get(i);
      Bind nb = b;
      if (b.rhs() instanceof Closure c) {
        Map<String, List<Rep>> creps = breps;
        Set<String> cforced = bforced;
        if (!c.args().isEmpty()) {
          creps = new LinkedHashMap<>(breps);
          cforced = new HashSet<>(bforced);
          for (Binder a : c.args()) {
            if (a != null && a.id() != null) {
              creps.put(a.id().key(), a.reps());
              cforced.remove(a.id().key());
            }
          }
        }
        Expr body = prefetchWalk(ctx, doc, c.body(), inner, cforced, creps,
            carried);
        if (body != c.body()) {
          nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
          copyFacts(carried, doc, b, nb);
        }
      }
      if (nb != b && binds == null) {
        binds = new ArrayList<>(src.subList(0, i));
      }
      if (binds != null) {
        binds.add(nb);
      }
      changed |= nb != b;
    }
    Expr body = prefetchWalk(ctx, doc, l.body(), inner, bforced, breps,
        carried);
    changed |= body != l.body();
    return changed
        ? new LetE(l.noEscape(), l.rec(),
            binds == null ? l.binds() : List.copyOf(binds), body) : l;
  }

  /**
   * Wrap one demanded strict call site with a prefetch of its lifted
   * variable actuals. See Note [Strict-actual prefetch]. Returns the
   * wrapped site, or null when any fail-closed gate fires (unknown or
   * entry-only callee, unsaturated call, non-variable or unlifted or
   * multi-rep or already-forced actual, undemanded result, or suspicious
   * control operator in scope).
   */
  private CaseE tryPrefetchSite(OptCtx ctx, CaseE site, Map<String, StrictSig> env,
      Set<String> forced, Map<String, List<Rep>> reps) {
    if (!(site.scrut() instanceof App call) || call.fun() == null) {
      return null;
    }
    if (site.alts() == null || site.alts().isEmpty()) {
      return null;
    }
    if (site.binder() == null || site.binder().id() == null) {
      return null;
    }
    StrictSig sig = env.get(call.fun().key());
    if (sig == null || call.args().size() != sig.arity()) {
      return null;
    }
    // See Note [Strict-actual prefetch]: with any other strict argument
    // present, forcing this actual before the call can overtake an
    // argument the callee evaluates first (frontend S fixes no order).
    if (sig.strictArgs().size() != 1) {
      return null;
    }
    List<VarArg> targets = new ArrayList<>(1);
    Set<String> seen = new HashSet<>(1);
    for (Map.Entry<Integer, Kind> se : sig.strictArgs().entrySet()) {
      if (se.getValue() != Kind.LAZY_S) {
        continue;
      }
      // See Note [Strict-actual prefetch]: a sole strict argument is not
      // enough -- the callee body head must also evaluate nothing before
      // demanding it, or the wrapper overtakes that evaluation.
      if (sig.prefetchSafe() == null || !sig.prefetchSafe().contains(se.getKey())) {
        continue;
      }
      int i = se.getKey();
      if (i < 0 || i >= call.args().size()) {
        continue;
      }
      if (!(call.args().get(i) instanceof VarArg v) || v.id() == null) {
        continue;
      }
      String k = v.id().key();
      if (forced.contains(k) || !seen.add(k)) {
        continue;
      }
      List<Rep> vreps = reps.get(k);
      // Single lifted representation only: the wrapper below rebinds the
      // actual with its own reps (see the P0 note at the wrap site), and
      // codegen binds single-rep binders only, so anything else (unknown,
      // unlifted, or multi-rep) fails closed here with no rewrite.
      if (!allRefsLifted(vreps) || vreps.size() != 1) {
        continue;
      }
      targets.add(v);
    }
    if (targets.isEmpty() || containsSuspiciousOp(site)) {
      return null;
    }
    if (site.binder() == null || site.binder().id() == null) {
      return null;
    }
    ctx.recordMatch(NAME, STRICT_ACTUAL_PREFETCH);
    Expr inner = site;
    for (VarArg v : targets) {
      // The wrapper scrutinizes `v`, not the site scrutinee, so its binder
      // must carry `v`'s reps: reusing the site binder's reps binds a lifted
      // scrutinee as unboxed (or vice versa) and emits an ill-typed local
      // store (P0 job-1343: ALOAD Con ref into LSTORE long, "Operand stack
      // underflow"), and on unboxed-tuple multi sites emits a multi-rep
      // binder refusal at Codegen. The key stays the site's (dead: the inner
      // site rebinds it), so scoping and capture behavior are unchanged; only
      // the reps are corrected to the single lifted ref rep guaranteed above.
      List<Rep> vreps = reps.get(v.id().key());
      Binder wrapperBinder =
          new Binder(site.binder().id(), List.copyOf(vreps), site.binder().exported());
      inner = new CaseE(new App(v.id(), List.of()), wrapperBinder,
          new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), inner)));
    }
    ctx.recordRewrite(NAME, STRICT_ACTUAL_PREFETCH);
    return (CaseE) inner;
  }

  /** True when the representations denote a lifted (boxed) value. */
  private static boolean allRefsLifted(List<Rep> r) {
    if (r == null || r.isEmpty()) {
      return false;
    }
    for (Rep x : r) {
      if (x == null || !x.isRef()) {
        return false;
      }
    }
    return true;
  }

  /** Rewrite one expression; locals extend {@code env} with functions. */
  private Expr rewriteExpr(OptCtx ctx, Doc doc, Expr e, Map<String, StrictSig> env,
      IdentityHashMap<Bind, OptFacts> carried) {
    if (e instanceof CaseE c) {
      // Cold case arm lives out of line so the hot walker stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return rewriteCaseExpr(ctx, doc, c, env, carried);
    }
    if (e instanceof LetE l) {
      // Cold let arm lives out of line so the hot walker stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return rewriteLetExpr(ctx, doc, l, env, carried);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, doc, t.body(), env, carried);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Cold {@code CaseE} arm of {@link #rewriteExpr}: pure move, no
   * decision change.
   */
  private Expr rewriteCaseExpr(OptCtx ctx, Doc doc, CaseE c,
      Map<String, StrictSig> env, IdentityHashMap<Bind, OptFacts> carried) {
    Expr scrut = rewriteExpr(ctx, doc, c.scrut(), env, carried);
    // See Note [Shared scope maps cse-simpl-b3]: the alternative list
    // is materialized only on the first changed arm.
    List<Alt> alts = null;
    boolean changed = scrut != c.scrut();
    List<Alt> src = c.alts();
    for (int i = 0; i < src.size(); i++) {
      Alt a = src.get(i);
      Expr rhs = rewriteExpr(ctx, doc, a.rhs(), env, carried);
      if (rhs != a.rhs()) {
        changed = true;
        if (alts == null) {
          alts = new ArrayList<>(src.subList(0, i));
        }
      }
      if (alts != null) {
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
    }
    return changed
        ? new CaseE(scrut, c.binder(), c.altType(),
            alts == null ? c.alts() : List.copyOf(alts))
        : c;
  }

  /**
   * Cold {@code LetE} arm of {@link #rewriteExpr}: pure move, no decision
   * change.
   */
  private Expr rewriteLetExpr(OptCtx ctx, Doc doc, LetE l,
      Map<String, StrictSig> env, IdentityHashMap<Bind, OptFacts> carried) {
    // Recursion does not invalidate entry strictness (it is a syntactic
    // property of the callee body, and callees are never moved), so both
    // recursive and non-recursive local functions contribute.
    // See Note [Shared scope maps cse-simpl-b3]: extend a copy only on
    // the first contributed signature instead of copying unconditionally.
    Map<String, StrictSig> inner = env;
    for (Bind b : l.binds()) {
      StrictSig sig = strictSigOf(doc, b, carried, inner);
      if (sig != null) {
        if (inner == env) {
          inner = new LinkedHashMap<>(env);
        }
        inner.put(b.binder().id().key(), sig);
      }
    }
    // See Note [Shared scope maps cse-simpl-b3]: the bind list is
    // materialized only on the first rewritten bind.
    List<Bind> binds = null;
    boolean changed = false;
    List<Bind> src = l.binds();
    for (int i = 0; i < src.size(); i++) {
      Bind b = src.get(i);
      Bind nb = b;
      if (b.rhs() instanceof Closure c) {
        Expr body = rewriteExpr(ctx, doc, c.body(), inner, carried);
        if (body != c.body()) {
          nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
          copyFacts(carried, doc, b, nb);
        }
      }
      if (nb != b && binds == null) {
        binds = new ArrayList<>(src.subList(0, i));
      }
      if (binds != null) {
        binds.add(nb);
      }
      changed |= nb != b;
    }
    Expr body = rewriteExpr(ctx, doc, l.body(), inner, carried);
    changed |= body != l.body();
    // Rec groups and changed children still get rule attempts below only
    // when non-recursive; rebuild first so rules see rewritten children.
    LetE cur = changed
        ? new LetE(l.noEscape(), l.rec(),
            binds == null ? l.binds() : List.copyOf(binds), body)
        : l;
    if (!cur.rec()) {
      Expr ruled = tryRules(ctx, doc, cur, inner);
      if (ruled != null) {
        return ruled;
      }
    }
    return cur;
  }

  // ---------------------------------------------------------- rule driver

  /**
   * Try every rule on one non-recursive {@code let}, in strength order:
   * enclosing-case collapse, strict-call-arg, trivial inline,
   * single-entry demote. Null when no rule fires.
   */
  private Expr tryRules(
      OptCtx ctx, Doc doc, LetE let, Map<String, StrictSig> env) {
    for (Bind b : let.binds()) {
      if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()
          || !"updatable".equals(c.update()) || !allRefsLifted(b.binder())) {
        continue;
      }
      String key = b.binder().id().key();
      if (mentions(c.body(), key, new HashSet<>())) {
        continue;
      }
      Expr hit = tryEnclosingCaseCollapse(ctx, let, b, c);
      if (hit != null) {
        return hit;
      }
      List<Occ> occs = new ArrayList<>();
      collectOccs(let.body(), key, new Scope(), true, 0, false, Parent.OTHER, occs);
      for (Bind sib : let.binds()) {
        if (sib != b) {
          collectRhsOccs(sib.rhs(), key, occs);
        }
      }
      if (occs.size() != 1 || occs.get(0).captured()) {
        continue;
      }
      Occ occ = occs.get(0);
      hit = tryStrictCallArg(ctx, doc, let, b, c, occ, env);
      if (hit != null) {
        return hit;
      }
      hit = tryStrictOpArg(ctx, doc, let, b, c, occ);
      if (hit != null) {
        return hit;
      }
      hit = tryTrivialInline(ctx, let, b, c, occ);
      if (hit != null) {
        return hit;
      }
      hit = trySingleEntryDemote(ctx, let, b, c, occ);
      if (hit != null) {
        return hit;
      }
    }
    return null;
  }

  /** True when the binder carries only reference (lifted) representations. */
  private static boolean allRefsLifted(Binder binder) {
    if (binder == null || binder.reps() == null || binder.reps().isEmpty()) {
      return false;
    }
    for (var rep : binder.reps()) {
      if (rep == null || !rep.isRef()) {
        return false;
      }
    }
    return true;
  }

  /*
   * Note [Scoped occurrence shadow]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Occurrence collection used to copy the whole in-scope shadow set at
   * every case/let boundary (`new HashSet<>(shadow)` per alternative,
   * per closure, per right-hand side, plus `Set.copyOf` per recorded
   * hit). One analyzer sweep over a depth-d nest therefore paid O(d) set
   * copies per visited node, and `tryRules` re-sweeps every `let` body
   * once per bind, so deeply nested documents (for example the codeGen
   * `T23002` blowfish module, ~3.4k single-bind lets) spent the bulk of
   * the pass in set copies and re-copies. The sweep now threads one
   * mutable `Scope`: binders push on entry and pop on exit, and only true
   * occurrence hits snapshot the set. Every `contains` answer matches the
   * copied set exactly, and snapshots carry the same members in the same
   * traversal order, so the collected occurrences -- and hence every
   * rewrite decision -- are unchanged while per-node analyzer work is
   * O(1) amortized. The `freeVarsInto` helper shared the same per-boundary
   * copy pattern and now threads the same scope.
   */
  /**
   * One mutable shadowing scope threaded through a single occurrence sweep.
   * See Note [Scoped occurrence shadow].
   */
  private static final class Scope {
    private final ArrayList<String> stack = new ArrayList<>();
    private final HashMap<String, Integer> depth = new HashMap<>();

    int mark() {
      return stack.size();
    }

    void push(String key) {
      stack.add(key);
      depth.merge(key, 1, Integer::sum);
    }

    void pushAll(Iterable<String> keys) {
      for (String key : keys) {
        push(key);
      }
    }

    void popTo(int mark) {
      while (stack.size() > mark) {
        String key = stack.remove(stack.size() - 1);
        int left = depth.get(key) - 1;
        if (left <= 0) {
          depth.remove(key);
        } else {
          depth.put(key, left);
        }
      }
    }

    boolean contains(String key) {
      return depth.containsKey(key);
    }

    Set<String> snapshot() {
      return depth.isEmpty() ? Set.of() : Set.copyOf(depth.keySet());
    }
  }

  /** Parent context of one variable occurrence. */
  private enum Parent {
    /** The occurrence is the whole expression in a body-like position. */
    OTHER,
    /** The occurrence is a {@code CaseE} scrutinee. */
    SCRUT,
    /** The occurrence is a call argument: {@code App(fun, ...)}. */
    CALL_ARG,
    /** The occurrence is a primop argument: {@code OpE(op, ...)}. */
    OP_ARG,
    /** The occurrence is captured (heap cell, closure, operand). */
    CAPTURED
  }

  /**
   * One scoped occurrence of the target key: whether it enters the thunk
   * ({@code App(t, [])} held in {@code node}), its parent context (for
   * {@link Parent#CALL_ARG}, {@code node} is the enclosing call and {@code
   * argIndex} the argument slot), whether the path from the {@code let}
   * body stayed on the demanded spine ({@code LetE} bodies and {@code
   * CaseE} scrutinees only), how many ticks were crossed, whether it sits
   * under a capture, and every binder key bound along the path (for shadow
   * checks).
   */
  private record Occ(boolean enter, Parent parent, App node, int argIndex,
      boolean spine, int ticks, boolean captured, Set<String> shadowed,
      OpE opNode, int opIndex) {
    Occ(boolean enter, Parent parent, App node, int argIndex,
        boolean spine, int ticks, boolean captured, Set<String> shadowed) {
      this(enter, parent, node, argIndex, spine, ticks, captured, shadowed, null, -1);
    }
  }

  private static void collectRhsOccs(Rhs rhs, String key, List<Occ> occs) {
    if (rhs instanceof Closure c) {
      for (Ident f : c.free()) {
        if (f != null && key.equals(f.key())) {
          occs.add(new Occ(false, Parent.CAPTURED, null, -1, false, 0, true, Set.of()));
        }
      }
      Scope shadow = new Scope();
      for (Binder a : c.args()) {
        if (a != null && a.id() != null) {
          shadow.push(a.id().key());
        }
      }
      collectOccs(c.body(), key, shadow, false, 0, true, Parent.OTHER, occs);
    } else if (rhs instanceof ConRhs cr) {
      for (Arg a : cr.args()) {
        if (a instanceof VarArg v && v.id() != null && key.equals(v.id().key())) {
          occs.add(new Occ(false, Parent.CAPTURED, null, -1, false, 0, true, Set.of()));
        }
      }
    }
  }

  /**
   * Collect occurrences of {@code key} in {@code e}. See Note [Scoped
   * occurrence shadow]: {@code shadow} is caller-owned mutable scope state
   * (push on entry, pop on exit); snapshots at hit sites carry exactly the
   * members the old per-boundary copies did.
   */
  private static void collectOccs(Expr e, String key, Scope shadow, boolean spine,
      int ticks, boolean captured, Parent parent, List<Occ> occs) {
    if (e == null) {
      return;
    }
    if (e instanceof App a) {
      if (a.fun() != null && key.equals(a.fun().key()) && !shadow.contains(key)) {
        occs.add(new Occ(a.args().isEmpty(), captured ? Parent.CAPTURED : parent, a, -1,
            spine && !captured, ticks, captured, shadow.snapshot()));
      }
      for (int i = 0; i < a.args().size(); i++) {
        Arg arg = a.args().get(i);
        if (arg instanceof VarArg v && v.id() != null
            && key.equals(v.id().key()) && !shadow.contains(key)) {
          occs.add(new Occ(false, Parent.CALL_ARG, a, i, spine && !captured, ticks,
              captured, shadow.snapshot()));
        }
      }
      return;
    }
    if (e instanceof LitE) {
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id() != null
            && key.equals(v.id().key()) && !shadow.contains(key)) {
          occs.add(new Occ(false, Parent.CAPTURED, null, -1, false, ticks, true,
              shadow.snapshot()));
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (int i = 0; i < o.args().size(); i++) {
        Arg arg = o.args().get(i);
        if (arg instanceof VarArg v && v.id() != null
            && key.equals(v.id().key()) && !shadow.contains(key)) {
          // See Note [Strict primop arguments]: a primop operand is a
          // same-point demanded position for strict primops, not a heap
          // capture; captured contexts keep the CAPTURED veto.
          occs.add(captured
              ? new Occ(false, Parent.CAPTURED, null, -1, false, ticks, true,
                  shadow.snapshot())
              : new Occ(false, Parent.OP_ARG, null, i, spine, ticks, false,
                  shadow.snapshot(), o, i));
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectOccs(c.scrut(), key, shadow, spine, ticks, captured,
          captured ? Parent.CAPTURED : Parent.SCRUT, occs);
      int mark = shadow.mark();
      if (c.binder() != null && c.binder().id() != null) {
        shadow.push(c.binder().id().key());
      }
      for (Alt a : c.alts()) {
        int alt = shadow.mark();
        for (Binder bd : a.binders()) {
          if (bd != null && bd.id() != null) {
            shadow.push(bd.id().key());
          }
        }
        collectOccs(a.rhs(), key, shadow, false, ticks, captured, Parent.OTHER, occs);
        shadow.popTo(alt);
      }
      shadow.popTo(mark);
      return;
    }
    if (e instanceof LetE l) {
      Set<String> group = new HashSet<>();
      for (Bind b : l.binds()) {
        if (b.binder() != null && b.binder().id() != null) {
          group.add(b.binder().id().key());
        }
      }
      int mark = shadow.mark();
      if (l.rec()) {
        shadow.pushAll(group);
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (Ident f : cl.free()) {
            if (f != null && key.equals(f.key()) && !shadow.contains(key)) {
              occs.add(new Occ(false, Parent.CAPTURED, null, -1, false, ticks, true,
                  shadow.snapshot()));
            }
          }
          int body = shadow.mark();
          for (Binder a : cl.args()) {
            if (a != null && a.id() != null) {
              shadow.push(a.id().key());
            }
          }
          collectOccs(cl.body(), key, shadow, false, ticks, true, Parent.OTHER, occs);
          shadow.popTo(body);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg a : cr.args()) {
            if (a instanceof VarArg v && v.id() != null
                && key.equals(v.id().key()) && !shadow.contains(key)) {
              occs.add(new Occ(false, Parent.CAPTURED, null, -1, false, ticks, true,
                  shadow.snapshot()));
            }
          }
        }
      }
      if (!l.rec()) {
        shadow.pushAll(group);
      }
      collectOccs(l.body(), key, shadow, spine, ticks, captured, Parent.OTHER, occs);
      shadow.popTo(mark);
      return;
    }
    if (e instanceof TickE t) {
      collectOccs(t.body(), key, shadow, spine, ticks + 1, captured, parent, occs);
    }
  }

  /** True when {@code key} occurs free in {@code e} (shadow-aware). */
  private static boolean mentions(Expr e, String key, Set<String> shadow) {
    List<Occ> occs = new ArrayList<>();
    Scope scope = new Scope();
    scope.pushAll(shadow);
    collectOccs(e, key, scope, false, 0, false, Parent.OTHER, occs);
    return !occs.isEmpty();
  }

  // ------------------------------------------------- enclosing-case rule

  /*
   * Note [Tick-transparent enclosing-case collapse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * GHC routinely wraps the demanding case (and its scrutinee) in
   * cost-centre / profiling ticks: {@code let t = RHS in
   * tick[case tick[t] of alts]}. The unticked matcher refused every such
   * site, leaving the thunk, its update frame, and its indirection in
   * place on exactly the profiled programs that measure them. Ticks are
   * evaluation-neutral annotations (no effect, no demand change, no
   * binding), so the collapse now unwraps both tick spines, applies the
   * identical substitution and capture vetoes to the underlying case,
   * and rebuilds both spines verbatim: the scrutinee ticks wrap the
   * right-hand side that is now actually entered, and the outer ticks
   * wrap the collapsed case exactly as they wrapped the let body. Tick
   * scopes and attribution are therefore preserved node-for-node; only
   * the demanded scrutinee's entry point moves from the thunk to its
   * right-hand side, at the same program point. Every other veto
   * (join points, empty alternatives, alternative-binder capture,
   * suspicious primops, non-single scrutinee use shapes past the ticks)
   * still fails closed, ticks first or not.
   */
  /**
   * {@code let t = RHS in case t of alts} becomes {@code case RHS of b {
   * alts[t := b] }}. Non-recursive only; the scrutinee is already demanded,
   * alternatives are preserved, and capture-avoiding substitution fails
   * closed. The thunk, its update frame, and its indirection disappear.
   * Single-bind groups collapse to the bare case; multi-bind groups keep
   * the sibling binds outside the forced scrutinee (see Note
   * [Multi-bind enclosing-case collapse]).
   */
  private Expr tryEnclosingCaseCollapse(OptCtx ctx, LetE let, Bind b, Closure c) {
    if (let.noEscape()) {
      return null;
    }
    // See Note [Tick-transparent enclosing-case collapse]: unwrap the
    // evaluation-neutral tick spine around the demanding case and around
    // its scrutinee; both spines are rebuilt verbatim around the collapse.
    List<TickE> outerTicks = new ArrayList<>();
    Expr body = let.body();
    while (body instanceof TickE t) {
      outerTicks.add(t);
      body = t.body();
    }
    if (!(body instanceof CaseE k) || k.binder() == null || k.binder().id() == null) {
      return null;
    }
    List<TickE> scrutTicks = new ArrayList<>();
    Expr scrut = k.scrut();
    while (scrut instanceof TickE t) {
      scrutTicks.add(t);
      scrut = t.body();
    }
    if (!(scrut instanceof App s) || !s.args().isEmpty() || s.fun() == null
        || !b.binder().id().key().equals(s.fun().key())) {
      return null;
    }
    if (k.alts() == null || k.alts().isEmpty()) {
      return null;
    }
    if (altRebindsCollapsed(k, b)) {
      return null;
    }
    if (containsSuspiciousOp(c.body()) || containsSuspiciousOp(let.body())) {
      return null;
    }
    Map<String, Arg> sub = new HashMap<>();
    sub.put(b.binder().id().key(), new VarArg(k.binder().id()));
    List<Alt> alts = new ArrayList<>(k.alts().size());
    for (Alt a : k.alts()) {
      Expr rhs = Substitution.apply(sub, a.rhs());
      if (rhs == null) {
        return null;
      }
      alts.add(rhs == a.rhs() ? a
          : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
    }
    if (let.binds().size() != 1 && !multiBindSafe(let, b, c)) {
      return null;
    }
    ctx.recordMatch(NAME, ENCLOSING_CASE_COLLAPSE);
    ctx.recordRewrite(NAME, ENCLOSING_CASE_COLLAPSE);
    // Rebuild both tick spines verbatim: the scrutinee ticks now wrap the
    // right-hand side (the expression actually entered), and the outer
    // ticks wrap the collapsed case exactly as they wrapped the let body.
    Expr rhs = c.body();
    for (int i = scrutTicks.size() - 1; i >= 0; i--) {
      rhs = new TickE(scrutTicks.get(i).tick(), rhs);
    }
    CaseE collapsed = new CaseE(rhs, k.binder(), k.altType(), List.copyOf(alts));
    Expr out = collapsed;
    for (int i = outerTicks.size() - 1; i >= 0; i--) {
      out = new TickE(outerTicks.get(i).tick(), out);
    }
    if (let.binds().size() == 1) {
      return out;
    }
    return dropBind(let, b, out);
  }

  /*
   * Note [Multi-bind enclosing-case collapse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The single-bind collapse generalizes to {@code let t = RHS, s.. in
   * case t of alts} by keeping the siblings outside the forced scrutinee:
   * {@code let s.. in case RHS of b { alts[t := b] }}. Two structural vetoes
   * keep the generalization sound, both keyed only on binder keys:
   *
   * <ul>
   *   <li>(scope) The right-hand side must not mention any sibling key.
   *       Non-recursive right-hand sides never see the group, so a shared
   *       key denotes an outer variable that floating the sibling outside
   *       would capture.</li>
   *   <li>(unambiguity) No sibling right-hand side or capture list may
   *       mention the target key. Dropping the bind must not dangle a live
   *       sibling use or leave a stale free entry behind.</li>
   * </ul>
   *
   * <p>Floating the siblings out duplicates nothing (one binding site is
   * kept, shared across all alternatives), reorders no evaluation (the
   * scrutinee was already strictly demanded), and preserves memoization
   * (single use becomes the case binder). Join points ({@code noEscape}),
   * recursive groups, empty alternatives, and capture-refusing
   * substitutions still fail closed exactly as before.
   */
  /*
   * Note [Alternative-binder capture]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The collapse substitutes the target with the case binder inside every
   * alternative body ({@code alts[t := b]}). {@link Substitution#apply} sees
   * only each body, so an alternative binder reusing the target key or the
   * case-binder key is invisible to its capture pre-check: the inserted
   * case reference would be captured (or a target occurrence stolen) by
   * the shadowing binder. Alternative binders with fresh keys are the
   * ordinary shape (constructor fields); rebinding either collapsed key
   * is pathological, so the rule fails closed on it.
   */
  /**
   * True when some alternative rebinds the collapsed target or the case
   * binder it is replaced with. See Note [Alternative-binder capture].
   */
  private static boolean altRebindsCollapsed(CaseE k, Bind b) {
    String target = b.binder().id().key();
    String replacement = k.binder().id().key();
    for (Alt a : k.alts()) {
      if (a.binders() == null) {
        continue;
      }
      for (var ab : a.binders()) {
        if (ab != null && ab.id() != null
            && (target.equals(ab.id().key()) || replacement.equals(ab.id().key()))) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * True when collapsing {@code b} out of a multi-bind {@code let} keeps
   * every sibling valid and unshadowed. See Note [Multi-bind
   * enclosing-case collapse].
   */
  private static boolean multiBindSafe(LetE let, Bind b, Closure c) {
    String key = b.binder().id().key();
    Set<String> sibKeys = new HashSet<>();
    for (Bind sib : let.binds()) {
      if (sib != b && sib.binder() != null && sib.binder().id() != null) {
        sibKeys.add(sib.binder().id().key());
      }
    }
    Set<String> rhsFree = freeVars(c.body());
    for (String sk : sibKeys) {
      if (rhsFree.contains(sk)) {
        return false;
      }
    }
    for (Bind sib : let.binds()) {
      if (sib != b && siblingMentions(sib, key)) {
        return false;
      }
    }
    return true;
  }

  /** True when the sibling's right-hand side or capture list names {@code key}. */
  private static boolean siblingMentions(Bind sib, String key) {
    Rhs rhs = sib.rhs();
    if (rhs instanceof Closure cl) {
      for (Ident f : cl.free()) {
        if (f != null && key.equals(f.key())) {
          return true;
        }
      }
      return mentions(cl.body(), key, new HashSet<>());
    }
    if (rhs instanceof ConRhs cr) {
      for (Arg a : cr.args()) {
        if (a instanceof VarArg v && v.id() != null && key.equals(v.id().key())) {
          return true;
        }
      }
    }
    return false;
  }

  // ---------------------------------------------------- strict-call rule

  /*
   * Note [Tick-transparent strict-let elision]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * GHC routinely wraps the demanding call, primop, or entering use in
   * cost-centre ticks: {@code let t = RHS in tick[f ... t ...]}. The
   * strict-call-arg, strict-op-arg, and trivial-inline rules refused
   * every tick-crossed single use ({@code occ.ticks() != 0}), leaving the
   * thunk, its update frame, and its indirection in place on exactly the
   * profiled programs that measure them. Ticks bind nothing and evaluate
   * nothing (See Note [Tick-transparent enclosing-case collapse], which
   * already relies on this), and every rewrite here is strictly local
   * to the use node: {@code replaceNode}/{@code replaceOpNode} descend
   * tick spines and rebuild them verbatim, so the inserted
   * {@code case RHS of t -> ...} (or the inlined value/indirection) sits
   * inside exactly the ticks that wrapped the use. Evaluation point,
   * demand order, and exception ordering are therefore unchanged: the
   * right-hand side is entered under the same ticks, at the same program
   * point, as the thunk entry it replaces. Every other veto (capture,
   * shadowing of the right-hand side's free variables, suspicious
   * primops, demand kind, totality) still fails closed, ticks first or
   * not; the recorded tick count is retained for attribution but no
   * longer decides eligibility.
   */
  /**
   * {@code let t = RHS in E[f ... t ...]} with the single use at strict
   * argument {@code i} of a saturated call to a known function becomes
   * {@code E[case RHS of t -> f ... t ...]} with the binding dropped.
   * Entry demand ({@link Kind#ENTRY}) admits any right-hand side: the
   * callee, a function value, evaluates the argument before any other
   * effect. Frontend demand ({@link Kind#LAZY_S}) admits only provably
   * total values ({@link LitE}/{@link ConE}), since demand order is
   * unspecified there.
   *
   * <p>Note [Arm-position strict calls]. The single use may sit inside a
   * {@code CaseE} alternative ({@code spine} false): the replacement is
   * strictly local to the call node (see {@link #replaceNode}), so the
   * right-hand side is still evaluated exactly when the taken arm reaches
   * the call -- no evaluation is hoisted above the case, and a divergent
   * right-hand side still diverges only on the paths that demanded it.
   * Uses under a nested closure or heap capture stay vetoed via {@code
   * captured}; tick spines are transparent (See Note [Tick-transparent
   * strict-let elision]), so only same-point demanded positions are
   * admitted.
   */
  private Expr tryStrictCallArg(OptCtx ctx, Doc doc, LetE let, Bind b, Closure c,
      Occ occ, Map<String, StrictSig> env) {
    if (occ.parent() != Parent.CALL_ARG || occ.node() == null
        || occ.captured()) {
      return null;
    }
    App call = occ.node();
    if (call.fun() == null || occ.argIndex() < 0 || occ.argIndex() >= call.args().size()) {
      return null;
    }
    StrictSig sig = env.get(call.fun().key());
    if (sig == null || call.args().size() != sig.arity()) {
      return null;
    }
    Kind kind = sig.strictArgs().get(occ.argIndex());
    if (kind == null) {
      return null;
    }
    if (kind == Kind.LAZY_S && !isTotalValue(c.body())) {
      return null;
    }
    if (containsSuspiciousOp(c.body()) || containsSuspiciousOp(let.body())) {
      return null;
    }
    Set<String> free = freeVars(c.body());
    free.remove(b.binder().id().key());
    for (String shadowed : occ.shadowed()) {
      if (free.contains(shadowed)) {
        return null;
      }
    }
    ctx.recordMatch(NAME, STRICT_CALL_ARG);
    // See Note [Strict-call cases are poly, not alg]: the scrutinee is an
    // arbitrary lifted right-hand side whose type constructor is unknown,
    // and only a default alternative is emitted, so the wire-representable
    // kind is poly (Reader requires a tycon for alg; Writer cannot write
    // alg without one). Codegen evaluates the scrutinee before dispatch
    // identically for single-default poly and alg.
    Expr strictCall = new CaseE(c.body(), b.binder(), new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), call)));
    Expr body = replaceNode(let.body(), call, strictCall);
    if (body == null) {
      return null;
    }
    ctx.recordRewrite(NAME, STRICT_CALL_ARG);
    return dropBind(let, b, body);
  }

  /*
   * Note [Strict primop arguments]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A primop executes only with every non-void operand in hand: the
   * arithmetic, comparison, and array primop families in {@link Primops}
   * are strict in each non-void position, so a single-use thunk feeding
   * such a position as {@code let t = RHS in E[op(... t ...)]} is already
   * demanded at exactly the primop node. Wrapping that node in place,
   * {@code case RHS of t -> op(... t ...)}, evaluates RHS at the same
   * program point (arm-local when the primop sits in a case arm, so an
   * untaken arm never forces it) and drops the thunk/update. Positions
   * the primop table marks rep-polymorphic ({@link Primops#argRepPoly}:
   * {@code touch#}, stable-pointer payloads, levpoly inits) never enter
   * their operand, control-effect and continuation primops are vetoed,
   * and unknown primops fail closed: only a known spec, matching arity,
   * and a non-void strictly-demanding position fire.
   *
   * <p>The same strictness feeds entry derivation: a body head that is
   * (or cases) a primop over a formal at a strict position, with every
   * other operand a literal, demands that formal before any other
   * effect, exactly like the case/tail-call heads. Any other operand
   * shape fails closed (operand evaluation order is unspecified).
   */
  /** True when known primop {@code name} strictly demands argument {@code i}. */
  static boolean isStrictOpArg(String name, int i, int arity) {
    if (name == null || i < 0 || Primops.isControlEffect(name)
        || Primops.argRepPoly(name, i) || isSuspiciousOpName(name)) {
      return false;
    }
    switch (name) {
      case "touch#", "keepAlive#", "makeStablePtr#", "reallyUnsafePtrEquality#",
          "getCurrentCCS#", "getCCSOf#", "prefetchValue0#", "prefetchValue1#",
          "prefetchValue2#", "prefetchValue3#" -> {
        return false;
      }
      default -> {
        // fall through to the spec check below
      }
    }
    Primops.Spec spec = Primops.specOrNull(name);
    return spec != null && spec.arity() == arity && i < spec.argReps().size()
        && !spec.argReps().get(i).isVoid();
  }

  /** Formal positions demanded by primop head {@code op} (see the note). */
  private static Set<Integer> strictFormalsInOp(OpE op,
      Map<String, Integer> formalIndex, Set<String> shadowed) {
    if (op.op() == null || op.args() == null || formalIndex == null) {
      return Set.of();
    }
    Set<Integer> out = new HashSet<>();
    for (int i = 0; i < op.args().size(); i++) {
      if (!isStrictOpArg(op.op().name(), i, op.args().size())) {
        continue;
      }
      boolean othersLit = true;
      for (int j = 0; j < op.args().size(); j++) {
        if (j != i && !(op.args().get(j) instanceof LitArg)) {
          othersLit = false;
          break;
        }
      }
      if (othersLit && op.args().get(i) instanceof VarArg v && v.id() != null
          && !shadowed.contains(v.id().key())) {
        Integer idx = formalIndex.get(v.id().key());
        if (idx != null) {
          out.add(idx);
        }
      }
    }
    return out;
  }

  /**
   * {@code let t = RHS in E[op(... t ...)]} with the single use at a
   * strictly-demanding primop position becomes
   * {@code E[case RHS of t -> op(... t ...)]} in place, binding dropped.
   * See Note [Strict primop arguments].
   */
  private Expr tryStrictOpArg(OptCtx ctx, Doc doc, LetE let, Bind b, Closure c, Occ occ) {
    if (occ.parent() != Parent.OP_ARG || occ.opNode() == null
        || occ.captured() || occ.opIndex() < 0
        || occ.opIndex() >= occ.opNode().args().size()) {
      return null;
    }
    OpE op = occ.opNode();
    if (op.op() == null || !isStrictOpArg(op.op().name(), occ.opIndex(), op.args().size())) {
      return null;
    }
    if (containsSuspiciousOp(c.body()) || containsSuspiciousOp(let.body())) {
      return null;
    }
    Set<String> free = freeVars(c.body());
    free.remove(b.binder().id().key());
    for (String shadowed : occ.shadowed()) {
      if (free.contains(shadowed)) {
        return null;
      }
    }
    ctx.recordMatch(NAME, STRICT_OP_ARG);
    Expr wrapped = new CaseE(c.body(), b.binder(), new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), op)));
    Expr body = replaceOpNode(let.body(), op, wrapped);
    if (body == null || body == let.body()) {
      return null;
    }
    ctx.recordRewrite(NAME, STRICT_OP_ARG);
    return dropBind(let, b, body);
  }

  /** Replace the exact {@code target} {@link OpE} node, or null if absent. */
  private static Expr replaceOpNode(Expr e, OpE target, Expr replacement) {
    if (e == null) {
      return null;
    }
    if (e instanceof OpE o) {
      return o == target ? replacement : e;
    }
    if (e instanceof App || e instanceof LitE || e instanceof ConE) {
      return e;
    }
    if (e instanceof CaseE cs) {
      Expr scrut = replaceOpNode(cs.scrut(), target, replacement);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>(cs.alts().size());
      boolean changed = scrut != cs.scrut();
      for (Alt a : cs.alts()) {
        Expr rhs = replaceOpNode(a.rhs(), target, replacement);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, cs.binder(), cs.altType(), List.copyOf(alts)) : cs;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind bind : l.binds()) {
        Bind nb = bind;
        if (bind.rhs() instanceof Closure cl) {
          Expr body = replaceOpNode(cl.body(), target, replacement);
          if (body == null) {
            return null;
          }
          if (body != cl.body()) {
            nb = new Bind(bind.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
                cl.args(), body, cl.typeReps(), cl.deadEnd()));
          }
        }
        binds.add(nb);
        changed |= nb != bind;
      }
      Expr body = replaceOpNode(l.body(), target, replacement);
      if (body == null) {
        return null;
      }
      changed |= body != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
    }
    if (e instanceof TickE t) {
      Expr body = replaceOpNode(t.body(), target, replacement);
      if (body == null) {
        return null;
      }
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /** True for right-hand sides that cannot diverge or raise: values. */
  private static boolean isTotalValue(Expr e) {
    return e instanceof LitE || e instanceof ConE;
  }

  // ------------------------------------------------------ trivial inline

  /**
   * A single-use thunk whose body is already a value ({@link LitE}, {@link
   * ConE}) is inlined at its one entering use, on or off the demanded
   * spine: values cannot diverge, so placement inside a taken arm is
   * unobservable; an indirection body ({@code App(v, [])}) only on a
   * demanded spine at the same program point. No evaluation order
   * changes; the binding disappears. See Note [Arm-position strict
   * calls] for why arm-local replacement preserves strictness.
   */
  private Expr tryTrivialInline(OptCtx ctx, LetE let, Bind b, Closure c, Occ occ) {
    if (!occ.enter() || occ.node() == null || occ.captured()) {
      return null;
    }
    Expr rhs = c.body();
    boolean indirection = rhs instanceof App a && a.args().isEmpty() && a.fun() != null;
    if (!isTotalValue(rhs) && !indirection) {
      return null;
    }
    if (indirection && !occ.spine()) {
      return null;
    }
    if (!occ.spine() && !isTotalValue(rhs)) {
      return null;
    }
    if (containsSuspiciousOp(c.body()) || containsSuspiciousOp(let.body())) {
      return null;
    }
    Set<String> free = freeVars(rhs);
    free.remove(b.binder().id().key());
    for (String shadowed : occ.shadowed()) {
      if (free.contains(shadowed)) {
        return null;
      }
    }
    ctx.recordMatch(NAME, TRIVIAL_THUNK_INLINE);
    Expr body = replaceNode(let.body(), occ.node(), rhs);
    if (body == null) {
      return null;
    }
    ctx.recordRewrite(NAME, TRIVIAL_THUNK_INLINE);
    return dropBind(let, b, body);
  }

  // ------------------------------------------------- single-entry demote

  /**
   * A thunk entered exactly once, as a {@code CaseE} scrutinee outside any
   * nested closure or heap capture, with no continuation capture in scope,
   * is marked {@code "single-entry"}. Mirrors the lowering eligibility, so
   * code generation re-verifies it fail-closed before dropping the update
   * frame.
   */
  private Expr trySingleEntryDemote(OptCtx ctx, LetE let, Bind b, Closure c, Occ occ) {
    if (!occ.enter() || occ.parent() != Parent.SCRUT || occ.captured()) {
      return null;
    }
    if (containsSuspiciousOp(c.body()) || containsSuspiciousOp(let.body())) {
      return null;
    }
    for (Bind sib : let.binds()) {
      if (sib != b && mentions(rhsExpr(sib.rhs()), b.binder().id().key(), new HashSet<>())) {
        return null;
      }
    }
    ctx.recordMatch(NAME, SINGLE_ENTRY_DEMOTE);
    Closure demoted = new Closure("single-entry", c.ccs(), c.free(), c.args(), c.body(),
        c.typeReps(), c.deadEnd());
    List<Bind> binds = new ArrayList<>(let.binds().size());
    for (Bind cur : let.binds()) {
      binds.add(cur == b ? new Bind(cur.binder(), demoted) : cur);
    }
    ctx.recordRewrite(NAME, SINGLE_ENTRY_DEMOTE);
    return new LetE(let.noEscape(), let.rec(), List.copyOf(binds), let.body());
  }

  private static Expr rhsExpr(Rhs rhs) {
    return rhs instanceof Closure c ? c.body() : null;
  }

  // ------------------------------------------------------------- helpers

  /**
   * Local binder keys referenced free in {@code e}. See Note [Scoped
   * occurrence shadow]: the bound set threads the same scope discipline
   * as the occurrence sweep.
   */
  private static Set<String> freeVars(Expr e) {
    Set<String> out = new HashSet<>();
    freeVarsInto(e, new Scope(), out);
    return out;
  }

  private static void freeVarsInto(Expr e, Scope scope, Set<String> out) {
    if (e == null) {
      return;
    }
    if (e instanceof App a) {
      if (a.fun() != null && a.fun().isLocal() && !scope.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id() != null && v.id().isLocal()
            && !scope.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id() != null && v.id().isLocal()
            && !scope.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id() != null && v.id().isLocal()
            && !scope.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof LitE) {
      return;
    }
    if (e instanceof CaseE c) {
      freeVarsInto(c.scrut(), scope, out);
      int mark = scope.mark();
      if (c.binder() != null && c.binder().id() != null) {
        scope.push(c.binder().id().key());
      }
      for (Alt a : c.alts()) {
        int alt = scope.mark();
        for (Binder bd : a.binders()) {
          if (bd != null && bd.id() != null) {
            scope.push(bd.id().key());
          }
        }
        freeVarsInto(a.rhs(), scope, out);
        scope.popTo(alt);
      }
      scope.popTo(mark);
      return;
    }
    if (e instanceof LetE l) {
      int mark = scope.mark();
      if (l.rec()) {
        for (Bind b : l.binds()) {
          if (b.binder() != null && b.binder().id() != null) {
            scope.push(b.binder().id().key());
          }
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          int body = scope.mark();
          for (Binder a : cl.args()) {
            if (a != null && a.id() != null) {
              scope.push(a.id().key());
            }
          }
          freeVarsInto(cl.body(), scope, out);
          scope.popTo(body);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && v.id() != null && v.id().isLocal()
                && !scope.contains(v.id().key())) {
              out.add(v.id().key());
            }
          }
        }
      }
      if (!l.rec()) {
        for (Bind b : l.binds()) {
          if (b.binder() != null && b.binder().id() != null) {
            scope.push(b.binder().id().key());
          }
        }
      }
      freeVarsInto(l.body(), scope, out);
      scope.popTo(mark);
      return;
    }
    if (e instanceof TickE t) {
      freeVarsInto(t.body(), scope, out);
    }
  }

  /**
   * True when the tree captures or resumes a multi-shot continuation.
   * Only the true continuation-capture primops veto; every other shape is
   * innocent.
   */
  private static boolean containsSuspiciousOp(Expr e) {
    if (e == null) {
      return false;
    }
    return switch (e) {
      case App ignored -> false;
      case LitE ignored -> false;
      case ConE ignored -> false;
      case OpE op -> isSuspiciousOpName(op.op().name());
      case CaseE c -> containsSuspiciousOp(c.scrut())
          || c.alts().stream().anyMatch(a -> containsSuspiciousOp(a.rhs()));
      case LetE l -> l.binds().stream().anyMatch(b -> containsSuspiciousOp(rhsExpr(b.rhs())))
          || containsSuspiciousOp(l.body());
      case TickE t -> containsSuspiciousOp(t.body());
    };
  }

  private static boolean isSuspiciousOpName(String name) {
    if (name == null) {
      return false;
    }
    String n = name.toLowerCase(java.util.Locale.ROOT);
    return n.contains("control0") || n.contains("prompt");
  }

  /**
   * Replace the exact {@code target} node (by reference) with {@code
   * replacement}, or null when the target is absent. Binders are untouched,
   * so no capture is introduced beyond the caller's shadow check.
   */
  private static Expr replaceNode(Expr e, App target, Expr replacement) {
    if (e == null) {
      return null;
    }
    if (e instanceof App a) {
      return a == target ? replacement : e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = replaceNode(c.scrut(), target, replacement);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = replaceNode(a.rhs(), target, replacement);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Expr body = replaceNode(cl.body(), target, replacement);
          if (body == null) {
            return null;
          }
          if (body != cl.body()) {
            nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
                cl.args(), body, cl.typeReps(), cl.deadEnd()));
          }
        }
        binds.add(nb);
        changed |= nb != b;
      }
      Expr body = replaceNode(l.body(), target, replacement);
      if (body == null) {
        return null;
      }
      changed |= body != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
    }
    if (e instanceof TickE t) {
      Expr body = replaceNode(t.body(), target, replacement);
      if (body == null) {
        return null;
      }
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Drop {@code dead} from the {@code let} binds, eliminating the group
   * entirely when no binds remain. The binding is dead by construction
   * (its single use was rewritten away), so removal only deletes the
   * {@code Thunk} allocation.
   */
  private static Expr dropBind(LetE let, Bind dead, Expr body) {
    List<Bind> binds = new ArrayList<>(let.binds().size());
    for (Bind b : let.binds()) {
      if (b != dead) {
        binds.add(b);
      }
    }
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(let.noEscape(), let.rec(), List.copyOf(binds), body);
  }
}
