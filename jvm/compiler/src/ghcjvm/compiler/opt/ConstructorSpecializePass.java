// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 34Z-P2: constructor specialization for {@code Either}-wrapped
 * recursive-descent parsers ({@code "constructor-specialize"}).
 *
 * <p>Gate findings (real {@code json-parse-render} {@code -O1}
 * {@code Jstg.Json} + {@code program.jar} bytecode on M4 Max):
 *
 * <ul>
 *   <li>{@code b350} builds one {@code Con$R2} (the {@code (,)} pair) plus
 *       one {@code Con$R1} (the {@code Right}) on the success path;
 *       {@code b51$direct} builds {@code Con$R2}+{@code Con$R1} at three
 *       return points; {@code b94}/{@code b99} build
 *       {@code Con$R1}+{@code Con$R2}+{@code Con$R1}. The consumers
 *       ({@code b232}/{@code b94}/{@code b81}/{@code b49}) immediately
 *       {@code enterForCaseReturn} + {@code pushContinuation}, unpack the
 *       pair fields, and re-wrap upstream. The {@code Right (val, rest)}
 *       layer is pure per-step overhead: the pair's {@code rest} is always
 *       an existing input suffix and the parsed value is rebuilt by the
 *       caller anyway.</li>
 *   <li>JSTG shape: every {@code Right}/{@code Left}/{@code (,)} site takes
 *       a single {@code *_sat} variable; every {@code Either} case (25)
 *       scrutinizes an {@code App} (a recursive parser call) or a
 *       {@code List} case whose arms return {@code Either}; every
 *       {@code Tuple2} case (26) unpacks the success payload. The success
 *       arms build updatable {@code *_sat} thunks that case the sub-result
 *       and re-wrap it, so each descent level allocates a thunk plus a
 *       {@code Right} plus a pair.</li>
 * </ul>
 *
 * <p>Rewrite (all rules fail closed, iterated to fixpoint):
 *
 * <ol>
 *   <li>{@code either-case-float}: {@code case (case X of Pi -&gt; Ei) of Qj
 *       -&gt; Fj} becomes {@code case X of Pi -&gt; case Ei of Qj -&gt; Fj}.
 *       Evaluation order is unchanged (X, then the taken Ei, then the
 *       taken Fj), so strictness, divergence, and tick scopes (the inner
 *       scrutinee may not be a {@code TickE}) are preserved. Size guard:
 *       at most 6 inner arms and at most 12 outer&times;inner copies.</li>
 *   <li>{@code either-con-reduce}: {@code case (Con C args) of alts} selects
 *       the matching arm (data constructor by key, literal by value,
 *       {@code default} as fallback) and substitutes the atomic args for
 *       the arm binders via {@link Substitution} (capture-avoiding; null
 *       fails closed). Fails closed when no arm matches, when arities
 *       disagree, or when the case binder is used in the arm body.</li>
 *   <li>{@code satellite-inline}: {@code case x of alts} where a
 *       non-recursive enclosing {@code let} binds {@code x} exactly once
 *       to a constructor application (expression {@code ConE} or
 *       {@code ConRhs} with atomic args) inlines the constructor into the
 *       scrutinee; a constructor-bound variable that is never used is
 *       dropped. Atomic constructor arguments duplicate no work, and the
 *       single scrutinee use keeps the allocation count identical until
 *       {@code either-con-reduce} removes it. Uses under a closure are
 *       refused (inlining under a lambda would duplicate the allocation
 *       per call).</li>
 *   <li>{@code scrutinee-inline}: {@code case (f a1..an) of alts} inlines
 *       the body of a same-module, non-{@code deadEnd} closure (recursive
 *       callees only under See Note [Recursive accumulator scrutinee unroll])
 *       closure at a saturated case-scrutinee call with atomic args, then
 *       lets the rules above collapse the exposed constructors. The
 *       original binding is kept (everything here is exported), so other
 *       sites are unaffected; in strict scrutinee position the inlined
 *       body is evaluated exactly once per site as before. Size guard: at
 *       most 96 nodes (64 for a recursive unroll), alpha-freshened against
 *       every taken key. See Note [Tiered callee budgets w296].</li>
 *   <li>Growth budget: each rewritten top-level closure stops iterating
 *       once its body exceeds three times (or 256 nodes more than) its
 *       initial size. This bounds the compounding a case-float cascade can
 *       produce across fixpoint sweeps on deep handler stacks, while every
 *       measured parser specialization settles far below the bound.</li>
 * </ol>
 *
 * <p>Net effect on the hot parsers: non-recursive wrappers ({@code expect},
 * {@code literal}, small {@code lvl} helpers) collapse at their
 * case-scrutinee use sites into flat decision trees with no {@code Right},
 * {@code Left}, pair, or error-thunk allocation on the success path; nested
 * {@code Either}-over-{@code List} dispatches float and reduce within each
 * recursive parser. Recursive boundary constructors (the value itself) are
 * still built exactly once per value, as the type requires.
 *
 * <p>Note [Recursive accumulator scrutinee unroll]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Rule 4 normally refuses recursive callees. A recursive tree/list
 * accumulator (a fold/worker threading a constructor accumulator) may
 * still unroll exactly once at a saturated scrutinee when its body is
 * top-level FV-closed under strict JstgVerify Rule 3 discipline (every
 * free key of the freshened body resolves to a top-level bind, an
 * external, the callee itself, or a freshened formal), contains a case
 * for the float/reduce rules to consume, and stays within the
 * per-document unroll budget on top of the rule-5 growth cap. The
 * inlined self-calls keep naming the original binder, so recursion is
 * preserved; any dangling free key refuses the unroll fail-closed.
 *
 * <p>Note [Ticked worker specialization]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A saturated worker whose body sits behind profiling ticks
 * ({@code mk x = tick (Just x)}) previously refused scrutinee-inline
 * outright: the freshening walk returned null on {@code TickE}. Ticks
 * are transparent to alpha-renaming, so {@code freshenExpr} now renames
 * through a tick and re-wraps it; the inlined body lands in strict
 * scrutinee position, where the call was already evaluated exactly
 * once, so every tick still evaluates exactly once. The node budget,
 * saturation, atomic-argument, and recursive-unroll gates are
 * unchanged, and a dead-end callee still refuses.
 *
 * <p>Note [Ticked satellite scrutinee]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A satellite force behind transparent ticks
 * ({@code case (tick sat) of alts}) is a scrutinee use for
 * satellite-inline exactly like the bare force: the use scan peels
 * ticks to the force, and the replacement peels and re-wraps them
 * around the inlined constructor, so the tick evaluates exactly once
 * at the same forcing point. Every other satellite guard (single use,
 * never under a closure, atomic constructor arguments) is unchanged
 * and still fails closed on the peeled shape.
 *
 * <p>Note [Let freshening scope]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Freshening a {@code let} mints a fresh identity for every group binder
 * occurrence unconditionally, then renames recursive right-hand sides
 * under the group identities, non-recursive right-hand sides under the
 * enclosing environment only (sibling binders are invisible there,
 * exactly as {@code JstgVerify} scopes them; progressively threading
 * earlier sibling identities into later right-hand sides would capture
 * outer references to same-keyed siblings), and the body under the
 * group identities. The same discipline guards the alpha-renames in
 * {@code SmallWrapperInlinePass} and {@code KnownHofSpecializePass}
 * (See Note [Let freshening scope] in {@code SmallWrapperInlinePass}).
 *
 * <p>Note [Tiered callee budgets w296]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Scrutinee-inline and satellite budgets tier by shape instead of one
 * flat cap: non-recursive callees admit {@code MAX_CALLEE_NODES} body
 * nodes (they evaluate once in scrutinee position, so only code
 * duplicates), recursive unrolls keep the tighter
 * {@code MAX_REC_CALLEE_NODES} under the per-document unroll budget,
 * satellite bodies admit {@code MAX_SAT_NODES}, and case-float admits
 * wider nests ({@code MAX_INNER_ALTS} inner arms, {@code MAX_COPIES}
 * outer&times;inner copies) under the unchanged per-binder growth cap.
 * Self-reference resolves before the cap is charged
 * ({@link #effectiveCalleeCap}), so a self-calling worker in a
 * non-recursive group never earns the non-recursive tier. Freshening,
 * substitution, FV-closedness, and tick discipline are untouched, so
 * {@code JstgVerify} capture safety holds by construction.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the sweep list and every scratch
 * list/map/set is pre-sized from its known bound (binding, arm, binder,
 * formal, free, group, or satellite count). Every rewrite decision is
 * unchanged.
 */
public final class ConstructorSpecializePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "constructor-specialize";

  /** Rule names for match/rewrite statistics. */
  public static final String CASE_FLOAT = "either-case-float";
  public static final String CON_REDUCE = "either-con-reduce";
  public static final String SAT_INLINE = "satellite-inline";
  public static final String SCRUT_INLINE = "scrutinee-inline";
  public static final String KNOWN_TAG = "known-tag-specialize";

  private static final int MAX_ITERS = 25;
  private static final long GROWTH_COUNT_CAP = 1_000_000L;
  private static final long GROWTH_SLACK = 256L;
  /**
   * Body-node cap for a non-recursive scrutinee-inline callee. A
   * non-recursive worker evaluated once in strict scrutinee position
   * duplicates code, never work, so the cap tracks the sizes workers
   * actually reach after tick wrapping; recursive callees keep the
   * tighter tier below (see {@link #effectiveCalleeCap}).
   */
  private static final int MAX_CALLEE_NODES = 96;
  /** Body-node cap for a recursive scrutinee unroll (pre-w296 flat cap). */
  private static final int MAX_REC_CALLEE_NODES = 64;
  private static final int MAX_INNER_ALTS = 6;
  private static final int MAX_COPIES = 12;
  private static final int MAX_SAT_NODES = 48;
  private static final int FRESH_BASE = 2000000;
  /** Per-document budget for recursive scrutinee unrolls (cascade guard). */
  private static final int MAX_REC_UNROLLS = 48;

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if ((doc.module() != null && doc.module().startsWith("GHC.Internal.Bignum."))
        || JstgOpt.exceedsModuleSpecBudget(doc)) {
      return doc;
    }
    Ctx c = new Ctx(doc);
    List<Item> raw = doc.bindings();
    // Pre-sized sweep list (see Note [B3 Opt Pass Throughput]); per-group
    // bind lists are already lazy prefix-copies.
    List<Item> items = new ArrayList<>(raw.size());
    boolean changed = false;
    for (Item item : raw) {
      if (item instanceof BindGroup g) {
        // See Note [Lazy alt lists cse-simpl-b3].
        List<Bind> binds = null;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind nb = rewriteTop(ctx, c, g.rec(), src.get(i));
          if (nb != src.get(i) && binds == null) {
            binds = new ArrayList<>(src.subList(0, i));
          }
          if (binds != null) {
            binds.add(nb);
          }
        }
        // See Note [Identity-stable no-op passes] in JstgOpt: keep the
        // input group (and document) identically when nothing fired, so
        // the pipeline skips the carry/verify bookkeeping walks.
        // See Note [Lazy alt lists cse-simpl-b3]: binds is non-null
        // exactly when a bind changed, so the helper comparison folds
        // into the null check.
        boolean groupChanged = binds != null;
        changed |= groupChanged;
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
      } else {
        items.add(item);
      }
    }
    // See Note [Identity-stable no-op passes] in JstgOpt.
    return changed ? finishDoc(doc, items) : doc;
  }

  /** Cold doc reconstruction helper (keeps apply under C2 325B inline budget). */
  private static Doc finishDoc(Doc doc, List<Item> items) {
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /*
   * Note [Lazy deep taken-set]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The fresh-name supply must avoid every key in the document, but the
   * deep key walk costs a full traversal while freshening runs only when
   * a case-float or scrutinee-inline actually fires. The shallow scope
   * (top-level binds plus external, constructor, and tycon keys) is built
   * up front; the deep nested keys are collected once on first freshening
   * demand. The union is exactly the eager set, so minted names and
   * module-scope pass-through answers are unchanged while
   * specialization-free documents skip the deep walk.
   */

  /** Per-run scope: module top-level binds plus the fresh-name supply. */
  private static final class Ctx {
    final Doc doc;
    final Map<String, Bind> tops = new LinkedHashMap<>();
    final Map<String, Boolean> topRec = new HashMap<>();
    final Set<String> taken = new HashSet<>();
    boolean deepTaken = false;
    int freshSeq;
    int recUnrolls;

    Ctx(Doc doc) {
      this.doc = doc;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            tops.put(b.binder().id().key(), b);
            topRec.put(b.binder().id().key(), g.rec());
            taken.add(b.binder().id().key());
          }
        }
      }
      if (doc.externals() != null) {
        taken.addAll(doc.externals().keySet());
      }
      if (doc.constructors() != null) {
        taken.addAll(doc.constructors().keySet());
      }
      if (doc.tycons() != null) {
        taken.addAll(doc.tycons().keySet());
      }
    }

    /** Collect the deep nested keys once, on first freshening demand. */
    void ensureDeepTaken() {
      if (deepTaken) {
        return;
      }
      deepTaken = true;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            collectKeysBind(b, taken);
          }
        }
      }
    }

    Ident mint(Ident like, String why) {
      // See Note [Lazy deep taken-set].
      ensureDeepTaken();
      String base = like.name() + "$cs" + why;
      for (int i = 0; ; i++) {
        String nm = i == 0 ? base : base + i;
        int ord = FRESH_BASE + freshSeq;
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("entity", "binding");
        if (like.module() != null) {
          m.put("module", like.module());
          m.put("unit", like.unit());
        }
        m.put("name", nm);
        m.put("ns", like.ns() == null ? "v" : like.ns());
        m.put("ord", ord);
        Ident id = new Ident(Json.render(m), like.entity(), like.unit(),
            like.module(), like.ns(), nm, like.parent(), ord);
        freshSeq++;
        if (taken.add(id.key())) {
          return id;
        }
      }
    }
  }

  private static void collectKeysBind(Bind b, Set<String> out) {
    out.add(b.binder().id().key());
    if (b.rhs() instanceof Closure c) {
      for (Binder a : c.args()) {
        out.add(a.id().key());
      }
      collectKeysExpr(c.body(), out);
    } else if (b.rhs() instanceof ConRhs cr) {
      for (Arg a : cr.args()) {
        if (a instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    }
  }

  private static void collectKeysExpr(Expr e, Set<String> out) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof ConE ce) {
      out.add(ce.con().key());
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof CaseE ce) {
      out.add(ce.binder().id().key());
      collectKeysExpr(ce.scrut(), out);
      for (Alt a : ce.alts()) {
        for (Binder bd : a.binders()) {
          out.add(bd.id().key());
        }
        collectKeysExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        collectKeysBind(b, out);
      }
      collectKeysExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectKeysExpr(t.body(), out);
    }
  }

  private Bind rewriteTop(OptCtx ctx, Ctx c, boolean rec, Bind b) {
    if (!(b.rhs() instanceof Closure cl)) {
      return b;
    }
    Expr body = cl.body();
    // See Note [Fused rewrite census]: one capped walk counts the body and
    // reports whether any case or let exists; without one no rule below
    // can fire (every rule is case- or let-driven), so the binder keeps
    // its input body without running the fixpoint sweeps.
    Census census = census(body, GROWTH_COUNT_CAP);
    if (!census.hasCaseOrLet) {
      return b;
    }
    // Growth budget: case-float duplicates the outer case into every inner
    // arm (up to MAX_COPIES per step), and each of the 25 fixpoint sweeps can
    // re-expose floatable nests inside the copies. On deep handler stacks
    // (freer/codensity-style Either layers over recursive loops, as in
    // nofib real/eff/CSD) that compounds exponentially and can push a
    // recursive handler past the downstream direct-lowering size caps, where
    // the loop falls back to slow heap continuations. Stop iterating a
    // binder once its body exceeds three times (or 256 nodes more than) its
    // initial size: every measured Either/Tuple2 specialization (including
    // the full Jstg.Json parser family) settles far below that bound, while
    // a compounding blowup trips it within a few sweeps. Fail-closed: the
    // binder keeps its input body, and earlier shrinking rewrites still
    // apply below.
    long initial = census.count;
    long cap = Math.max(3 * initial, initial + GROWTH_SLACK);
    for (int i = 0; i < MAX_ITERS; i++) {
      Expr next = rewriteOnce(ctx, c, body);
      if (next == body) {
        break;
      }
      body = next;
      if (nodeCount(body, cap + 1) > cap) {
        break;
      }
    }
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
        cl.args(), body, cl.typeReps(), cl.deadEnd()));
  }

  /*
   * Note [Lazy alt lists cse-simpl-b3]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The bottom-up sweep used to allocate a fresh alternative/bind list at
   * every {@code CaseE}/{@code LetE} node even when every child came back
   * identical, so a specialization-free subtree paid one backing array
   * per node on every one of the fixpoint sweeps. Both lists are now
   * materialized only on the first changed child (copying the unchanged
   * prefix); the cold rule chain below already lived in helpers, so the
   * hot spine stays a small dispatch and every rewrite decision is
   * unchanged.
   */
  /**
   * One bottom-up sweep: children first, then the first applicable rule at
   * this node. Returns the same reference when nothing fires.
   */
  private Expr rewriteOnce(OptCtx ctx, Ctx c, Expr e) {
    if (e instanceof CaseE ce) {
      Expr scrut = rewriteOnce(ctx, c, ce.scrut());
      // See Note [Lazy alt lists cse-simpl-b3].
      List<Alt> alts = null;
      boolean changed = scrut != ce.scrut();
      List<Alt> src = ce.alts();
      for (int i = 0; i < src.size(); i++) {
        Alt a = src.get(i);
        Expr rhs = rewriteOnce(ctx, c, a.rhs());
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
      CaseE cur = changed
          ? new CaseE(scrut, ce.binder(), ce.altType(),
              alts == null ? ce.alts() : List.copyOf(alts)) : ce;
      // Cold rule chain lives out of line so the hot bottom-up spine
      // stays small enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return finishCaseOnce(ctx, c, cur);
    }
    if (e instanceof LetE l) {
      // See Note [Lazy alt lists cse-simpl-b3].
      List<Bind> binds = null;
      boolean changed = false;
      List<Bind> src = l.binds();
      for (int i = 0; i < src.size(); i++) {
        Bind b = src.get(i);
        Bind nb = rewriteBindOnce(ctx, c, b);
        if (nb != b) {
          changed = true;
          if (binds == null) {
            binds = new ArrayList<>(src.subList(0, i));
          }
        }
        if (binds != null) {
          binds.add(nb);
        }
      }
      Expr body = rewriteOnce(ctx, c, l.body());
      if (body != l.body()) {
        changed = true;
      }
      LetE cur = changed
          ? new LetE(l.noEscape(), l.rec(),
              binds == null ? l.binds() : List.copyOf(binds), body) : l;
      Expr sat = trySatelliteInline(ctx, c, cur);
      return sat != null ? sat : cur;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteOnce(ctx, c, t.body());
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Cold rule chain for one rebuilt (or reused) case: kept out of {@link
   * #rewriteOnce} so the hot bottom-up spine stays small enough to
   * inline. Pure move, no decision change.
   */
  private Expr finishCaseOnce(OptCtx ctx, Ctx c, CaseE cur) {
    if (isPolyDefaultCase(cur)) {
      Expr out = tryConReduce(ctx, c, cur);
      return out != null ? out : cur;
    }
    if (!isAlgCase(cur)) {
      return cur;
    }
    Expr out = tryConReduce(ctx, c, cur);
    if (out != null) {
      return out;
    }
    out = tryKnownTagSpecialize(ctx, c, cur);
    if (out != null) {
      return out;
    }
    out = tryCaseFloat(ctx, c, cur);
    if (out != null) {
      return out;
    }
    out = tryCaseIntoLet(ctx, cur);
    if (out != null) {
      return out;
    }
    out = tryScrutineeInline(ctx, c, cur);
    if (out != null) {
      return out;
    }
    return cur;
  }

  private Bind rewriteBindOnce(OptCtx ctx, Ctx c, Bind b) {
    if (b.rhs() instanceof Closure cl) {
      Expr body = rewriteOnce(ctx, c, cl.body());
      if (body != cl.body()) {
        return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
            cl.args(), body, cl.typeReps(), cl.deadEnd()));
      }
    }
    return b;
  }

  // ---------------------------------------------------------- con-reduce

  private static boolean isBoxedRep(Rep r) {
    return r != null && (r.kind() == Rep.Kind.LIFTED || r.kind() == Rep.Kind.BOXED);
  }

  private static boolean isAlgCase(CaseE ce) {
    AltType at = ce.altType();
    return at != null && "alg".equals(at.t())
        && ce.binder().reps().size() == 1
        && isBoxedRep(ce.binder().reps().get(0));
  }

  /**
   * Note [Poly single-default con-reduce].
   *
   * <p>A polymorphic case over a known boxed constructor with one default
   * arm ({@code case (Con C args) of _ -> E}, as emitted for {@code pseq},
   * unboxed-tuple-free polymorphic continuations, and higher-order PAP
   * dispatch) reduces exactly like the {@code alg} single-default shape:
   * entering a constructor value is a no-op, polymorphic dispatch can only
   * take the default arm, and the binder names the already-WHNF value, so
   * the case disappears when the binder is unused in {@code E}. Data arms
   * can never appear under a {@code poly} kind (the type constructor is
   * unknown, so no arm could name it); any non-default or multi-arm
   * {@code poly} case fails closed. The default arm must bind nothing, or
   * its binders would lose their binding site.
   */
  private static boolean isPolyDefaultCase(CaseE ce) {
    AltType at = ce.altType();
    if (at == null || !"poly".equals(at.t())) {
      return false;
    }
    if (ce.binder().reps().size() != 1 || !isBoxedRep(ce.binder().reps().get(0))) {
      return false;
    }
    if (ce.alts().size() != 1) {
      return false;
    }
    Alt only = ce.alts().get(0);
    return "default".equals(only.c()) && only.binders().isEmpty();
  }

  private static boolean isBoxedAlgCon(Ctx c, Ident conId) {
    if (conId == null) {
      return false;
    }
    if (c.doc.constructors() != null && !c.doc.constructors().isEmpty()) {
      Constructor cd = c.doc.constructors().get(conId.key());
      return cd != null && cd.unboxed() == null;
    }
    return !conId.name().startsWith("(#");
  }

  private static boolean hasSingleBoxedResult(Closure cl) {
    return cl.typeReps() == null
        || (cl.typeReps().size() == 1 && isBoxedRep(cl.typeReps().get(0)));
  }

  /**
   * {@code case (Con C args) of alts}: select the matching arm and
   * substitute the atomic args for the arm binders.
   *
   * <p>Note [Ticked con-reduce]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The manifest constructor may sit behind transparent profiling ticks
   * ({@code case (tick (Con C args)) of alts}, as emitted around strict
   * scrutinee constructions): the ticks peel off for the tag match and
   * re-wrap the substituted body in order, so each tick still evaluates
   * exactly once and no allocation is duplicated or dropped. Every other
   * guard (unique hit, arity, unread case binder, capture-refusing
   * substitution) is unchanged and still fails closed on the peeled shape.
   */
  private Expr tryConReduce(OptCtx ctx, Ctx c, CaseE ce) {
    // See Note [Ticked con-reduce]: profiling ticks around the manifest
    // constructor scrutinee are transparent; they peel off here and
    // re-wrap the substituted arm body below, evaluating exactly once.
    if (!(peelTicks(ce.scrut()) instanceof ConE con) || !isBoxedAlgCon(c, con.con())) {
      return null;
    }
    Alt def = null;
    Alt hit = null;
    for (Alt a : ce.alts()) {
      if ("default".equals(a.c())) {
        if (def == null) {
          def = a;
        }
        continue;
      }
      if ("data".equals(a.c()) && a.con() != null
          && a.con().key().equals(con.con().key())) {
        if (hit != null) {
          return null;
        }
        hit = a;
        continue;
      }
      if ("lit".equals(a.c()) && con.args().size() == 1
          && a.lit() != null && matchLitCon(con, a.lit())) {
        if (hit != null) {
          return null;
        }
        hit = a;
      }
    }
    // A default arm on a multi-arm case may be partial (the scrutinee
    // constructor could match a missing arm), so the default is only
    // taken when it is the sole arm or when a data/lit arm matched.
    Alt sel = hit != null ? hit : (ce.alts().size() == 1 ? def : null);
    if (sel == null) {
      return null;
    }
    if (hit != null && sel.binders().size() != con.args().size()) {
      return null;
    }
    if (freeVars(sel.rhs()).contains(ce.binder().id().key())) {
      return null;
    }
    Expr out;
    if (hit != null) {
      // Pre-sized from the binder count (see Note [B3 Opt Pass
      // Throughput]).
      Map<String, Arg> sub = new HashMap<>((sel.binders().size() * 2) + 1);
      for (int i = 0; i < sel.binders().size(); i++) {
        sub.put(sel.binders().get(i).id().key(), con.args().get(i));
      }
      out = Substitution.apply(sub, sel.rhs());
    } else {
      out = sel.rhs();
    }
    if (out == null) {
      return null;
    }
    ctx.recordMatch(NAME, CON_REDUCE);
    ctx.recordRewrite(NAME, CON_REDUCE);
    // See Note [Ticked con-reduce]: ticks that wrapped the constructor
    // scrutinee re-wrap the substituted body in order (no-op unticked).
    return rewrapTicks(ce.scrut(), out);
  }

  /** Literal scrutinee check for single-field unboxed constructors. */
  private static boolean matchLitCon(ConE con, Lit lit) {
    if (con.args().size() != 1 || !(con.args().get(0) instanceof LitArg la)) {
      return false;
    }
    return la.lit().equals(lit);
  }

  /**
   * Note [Known-tag specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@code case (case X of Pi -> Con C ai) of Qj -> Fj} where every inner
   * arm builds a boxed tag covered by exactly one outer {@code data} hit
   * arm: the outer switch is decided on every non-bottom path, so each
   * hit arm substitutes into the inner arms building its tag, yielding
   * one case over {@code X}. Inner arms need not agree on one tag (a
   * mixed-tag inner switch under both outer hits collapses per tag, even
   * where case-float's copy budget would refuse the duplication below).
   * This runs before {@link #tryCaseFloat}, which would copy the whole
   * outer case -- including a duplicate {@code default} branch -- into
   * every inner arm; requiring a hit arm (never the default) means no
   * outer arm is duplicated at all. Guards mirror case-float (inner
   * scrutinee not a tick, outer bodies must not resolve to the preserved
   * inner binder, inner arm binders must not capture free variables of
   * the hit body) plus con-reduce discipline (one hit, arity agreement,
   * substitution fails closed on capture, outer binder unread in the
   * result, boxed constructor). See Note [Nested known-tag switches] in
   * {@code FoldCasePass}.
   *
   * <p>Note [Ticked known-tag specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Profiling ticks are transparent to the tag argument: an inner arm
   * that builds the tag behind ticks ({@code tick (Con C ai)}) and an
   * outer scrutinee that wraps the inner case in ticks both keep
   * their known tag. The ticks peel off per arm (and around the
   * inner case) and re-wrap the substituted arm bodies (and the
   * collapsed case) in order, so each tick still evaluates exactly
   * once and tick-before-inner-case forcing order is unchanged. The
   * inner case's own scrutinee tick still refuses (case-float
   * discipline above): the collapsed case keeps that scrutinee
   * verbatim either way, and the tick there is a forcing annotation
   * on {@code X} this rule does not move. Every other guard is
   * unchanged and still fails closed on the peeled shapes.
   */
  private Expr tryKnownTagSpecialize(OptCtx ctx, Ctx c, CaseE outer) {
    CaseE inner = innerOfKnownTag(outer.scrut());
    if (inner == null || !isAlgCase(inner) || !isAlgCase(outer)) {
      return null;
    }
    if (inner.scrut() instanceof TickE || inner.alts().isEmpty()
        || inner.alts().size() > MAX_COPIES) {
      return null;
    }
    for (Alt a : inner.alts()) {
      // See Note [Ticked known-tag specialization]: peel profiling
      // ticks to expose the built tag; the ticks re-wrap per arm below.
      if (!(peelTicks(a.rhs()) instanceof ConE ce) || ce.con() == null
          || !isBoxedAlgCon(c, ce.con())) {
        return null;
      }
    }
    // Per-tag hits (see Note [Known-tag specialization]): index the
    // outer data arms by constructor key; a duplicated hit for any tag
    // is ambiguous and fails closed, and an inner tag without a hit
    // refuses per arm below. Hits no inner arm builds drop out unused.
    Map<String, Alt> hitsByTag = new HashMap<>((outer.alts().size() * 2) + 1);
    for (Alt q : outer.alts()) {
      if ("data".equals(q.c()) && q.con() != null
          && hitsByTag.putIfAbsent(q.con().key(), q) != null) {
        return null;
      }
    }
    Set<String> outerFree = freeVarsAlts(outer.binder(), outer.alts());
    if (outerFree.contains(inner.binder().id().key())) {
      return null;
    }
    List<Alt> arms = new ArrayList<>(inner.alts().size());
    Map<String, Set<String>> hitFreeByTag = new HashMap<>();
    for (Alt a : inner.alts()) {
      ConE ce = (ConE) peelTicks(a.rhs());
      Alt hit = hitsByTag.get(ce.con().key());
      if (hit == null) {
        return null;
      }
      // Each used hit's free set (minus its own binders) is computed
      // once per tag and checked against both case binders, exactly as
      // the single-tag rule checked its one hit.
      Set<String> hitFree = hitFreeByTag.get(ce.con().key());
      if (hitFree == null) {
        hitFree = freeVars(hit.rhs());
        for (Binder hb : hit.binders()) {
          hitFree.remove(hb.id().key());
        }
        if (hitFree.contains(outer.binder().id().key())
            || hitFree.contains(inner.binder().id().key())) {
          return null;
        }
        hitFreeByTag.put(ce.con().key(), hitFree);
      }
      if (hit.binders().size() != ce.args().size()) {
        return null;
      }
      for (Binder bd : a.binders()) {
        if (hitFree.contains(bd.id().key())) {
          return null;
        }
      }
      Map<String, Arg> sub = new HashMap<>((hit.binders().size() * 2) + 1);
      for (int i = 0; i < hit.binders().size(); i++) {
        sub.put(hit.binders().get(i).id().key(), ce.args().get(i));
      }
      Expr body = Substitution.apply(sub, hit.rhs());
      if (body == null || freeVars(body).contains(outer.binder().id().key())) {
        return null;
      }
      // See Note [Ticked known-tag specialization]: the arm's own
      // ticks re-wrap its substituted body, evaluating exactly once.
      arms.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rewrapTicks(a.rhs(), body)));
    }
    ctx.recordMatch(NAME, KNOWN_TAG);
    ctx.recordRewrite(NAME, KNOWN_TAG);
    Expr collapsed = new CaseE(inner.scrut(), inner.binder(), inner.altType(), List.copyOf(arms));
    // Ticks that wrapped the inner case re-wrap the collapsed case.
    return rewrapTicks(outer.scrut(), collapsed);
  }

  /** The {@code Expr} under any transparent ticks wrapping {@code e}. */
  private static Expr peelTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** The case under any transparent ticks wrapping {@code e}, or null. */
  private static CaseE innerOfKnownTag(Expr e) {
    Expr peeled = peelTicks(e);
    return peeled instanceof CaseE ce ? ce : null;
  }

  /** Re-wrap the ticks peeled from {@code orig} around {@code body}, in order. */
  private static Expr rewrapTicks(Expr orig, Expr body) {
    List<String> ticks = new ArrayList<>();
    Expr e = orig;
    while (e instanceof TickE t) {
      ticks.add(t.tick());
      e = t.body();
    }
    for (int i = ticks.size() - 1; i >= 0; i--) {
      body = new TickE(ticks.get(i), body);
    }
    return body;
  }

  // ---------------------------------------------------------- case-float

  /**
   * {@code case (case X of Pi -&gt; Ei) of Qj -&gt; Fj} floats the outer
   * case into each inner arm. Guards: the inner scrutinee is not a tick,
   * the inner case binder is unused in every arm body (it disappears),
   * no inner-arm binder captures a variable free in the outer arms, and
   * the copy budget holds.
   */
  private Expr tryCaseFloat(OptCtx ctx, Ctx c, CaseE outer) {
    if (!(outer.scrut() instanceof CaseE inner) || !isAlgCase(inner)) {
      return null;
    }
    if (inner.scrut() instanceof TickE) {
      return null;
    }
    if (inner.alts().isEmpty() || inner.alts().size() > MAX_INNER_ALTS) {
      return null;
    }
    if (outer.alts().size() * inner.alts().size() > MAX_COPIES) {
      return null;
    }
    // Productivity: every inner arm must expose reduction material (a
    // constructor for con-reduce, a nested case for a further float, an
    // application for scrutinee-inline, or a transparent let thereof).
    // Otherwise the float only duplicates the outer case for no gain.
    for (Alt a : inner.alts()) {
      if (!reducingBody(a.rhs())) {
        return null;
      }
    }
    String innerBinder = inner.binder().id().key();
    Set<String> outerFree = freeVarsAlts(outer.binder(), outer.alts());
    // The inner binder is preserved (the replacement case node rebinds the
    // same key over the same scrutinee), so arm bodies using it keep their
    // meaning. Outer arm bodies must not reference it: after the float
    // they would resolve to the preserved binder instead of outer scope.
    if (outerFree.contains(innerBinder)) {
      return null;
    }
    // Pre-sized from the arm/binder counts (see Note [B3 Opt Pass
    // Throughput]).
    List<Alt> arms = new ArrayList<>(inner.alts().size());
    for (int armIdx = 0; armIdx < inner.alts().size(); armIdx++) {
      Alt a = inner.alts().get(armIdx);
      Set<String> armBinds = new HashSet<>((a.binders().size() * 2) + 1);
      for (Binder bd : a.binders()) {
        armBinds.add(bd.id().key());
      }
      boolean captures = armBinds.contains(outer.binder().id().key());
      if (!captures) {
        for (String k : armBinds) {
          if (outerFree.contains(k)) {
            captures = true;
            break;
          }
        }
      }
      if (captures) {
        return null;
      }
      Expr pushed = armIdx == 0
          ? new CaseE(a.rhs(), outer.binder(), outer.altType(), outer.alts())
          : freshenPushedCase(c, a.rhs(), outer);
      if (pushed == null) {
        return null;
      }
      arms.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), pushed));
    }
    ctx.recordMatch(NAME, CASE_FLOAT);
    ctx.recordRewrite(NAME, CASE_FLOAT);
    return new CaseE(inner.scrut(), inner.binder(), inner.altType(),
        List.copyOf(arms));
  }

  private Expr freshenPushedCase(Ctx c, Expr newScrut, CaseE outer) {
    Map<String, Ident> inner = new HashMap<>();
    Binder nb = freshBinder(c, inner, outer.binder());
    if (nb == null) {
      return null;
    }
    // Pre-sized from the arm/binder counts (see Note [B3 Opt Pass
    // Throughput]).
    List<Alt> alts = new ArrayList<>(outer.alts().size());
    for (Alt q : outer.alts()) {
      Map<String, Ident> altScope = new HashMap<>(inner);
      List<Binder> binders = new ArrayList<>(q.binders().size());
      for (Binder bd : q.binders()) {
        Binder f = freshBinder(c, altScope, bd);
        if (f == null) {
          return null;
        }
        binders.add(f);
      }
      Expr rhs = freshenExpr(c, q.rhs(), altScope);
      if (rhs == null) {
        return null;
      }
      alts.add(new Alt(q.c(), q.con(), q.lit(), List.copyOf(binders), rhs));
    }
    return new CaseE(newScrut, nb, outer.altType(), List.copyOf(alts));
  }

  /**
   * True when a case arm body can make progress under an outer case: a
   * constructor (con-reduce), a nested case (further float), an
   * application (scrutinee-inline or a join-point call), or a transparent
   * non-recursive let around one of those.
   */
  private static boolean reducingBody(Expr e) {
    // See Note [Ticked known-tag specialization]: a tick layer is
    // transparent to reduction material (the float re-wraps it around
    // the pushed case via the arm body, evaluated exactly once).
    if (e instanceof TickE t) {
      return reducingBody(t.body());
    }
    if (e instanceof ConE || e instanceof CaseE || e instanceof App) {
      return true;
    }
    if (e instanceof LetE l && !l.rec()) {
      return reducingBody(l.body());
    }
    return false;
  }

  // ---------------------------------------------------------- case-into-let

  /**
   * Float a case into a let scrutinee: {@code case (let bs in B) of alts}
   * becomes {@code let bs in case B of alts} when a constructor-bound
   * satellite is in scope (the float exposes it to {@code
   * satellite-inline}/{@code either-con-reduce}).
   *
   * <p>True when floating the case into the let can expose a reduction: the
   * let holds a constructor satellite used by the body, or the body is a
   * constructor, a nested case, or a join-point call (a nullary call of a
   * let-bound closure) that the satellite rules then consume.
   */
  private static boolean caseIntoLetUseful(LetE l) {
    Expr body = l.body();
    if (body instanceof ConE || body instanceof CaseE) {
      return true;
    }
    if (body instanceof App a && a.args().isEmpty()) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(a.fun().key())
            && b.rhs() instanceof Closure) {
          return true;
        }
      }
    }
    // Pre-sized from the group size (see Note [B3 Opt Pass Throughput]).
    Set<String> conKeys = new HashSet<>((l.binds().size() * 2) + 1);
    for (Bind b : l.binds()) {
      if (b.rhs() instanceof ConRhs) {
        conKeys.add(b.binder().id().key());
      }
    }
    if (!conKeys.isEmpty()) {
      Set<String> bodyFree = freeVars(l.body());
      for (String k : conKeys) {
        if (bodyFree.contains(k)) {
          return true;
        }
      }
    }
    return false;
  }

  private Expr tryCaseIntoLet(OptCtx ctx, CaseE ce) {
    if (!(ce.scrut() instanceof LetE l) || l.rec() || l.noEscape()) {
      return null;
    }
    if (l.body() instanceof TickE) {
      return null;
    }
    // The moved case lands under the let's binders: none of its free
    // variables may coincide with them, or they would be captured.
    // Pre-sized from the group size (see Note [B3 Opt Pass Throughput]).
    Set<String> letKeys = new HashSet<>((l.binds().size() * 2) + 1);
    for (Bind b : l.binds()) {
      letKeys.add(b.binder().id().key());
    }
    Set<String> outerFree = freeVarsAlts(ce.binder(), ce.alts());
    for (String k : letKeys) {
      if (outerFree.contains(k)) {
        return null;
      }
    }
    if (!caseIntoLetUseful(l)) {
      return null;
    }
    ctx.recordMatch(NAME, SAT_INLINE);
    CaseE inner = new CaseE(l.body(), ce.binder(), ce.altType(), ce.alts());
    ctx.recordRewrite(NAME, SAT_INLINE);
    return new LetE(l.noEscape(), l.rec(), l.binds(), inner);
  }

  // ---------------------------------------------------------- satellite-inline

  /**
   * In a non-recursive {@code let}, a constructor-bound satellite used
   * exactly once as a case scrutinee inlines into that scrutinee (a later
   * sweep reduces it), and a constructor-bound satellite that is never
   * used is dropped. Only constructor applications are inlined, so no work
   * is duplicated; uses under a closure are refused.
   */
  private Expr trySatelliteInline(OptCtx ctx, Ctx c, LetE l) {
    if (l.rec()) {
      return null;
    }
    // Pre-sized from the group/satellite counts (see Note [B3 Opt Pass
    // Throughput]).
    Map<String, Expr> conOf = new LinkedHashMap<>((l.binds().size() * 2) + 1);
    Set<String> conRhsKeys = new HashSet<>((l.binds().size() * 2) + 1);
    for (Bind b : l.binds()) {
      Expr con = satelliteExpr(c, b);
      if (con != null) {
        conOf.put(b.binder().id().key(), con);
        if (b.rhs() instanceof ConRhs) {
          conRhsKeys.add(b.binder().id().key());
        }
      }
    }
    if (conOf.isEmpty()) {
      return null;
    }
    Map<String, Integer> counts = new HashMap<>((conOf.size() * 2) + 1);
    Map<String, Boolean> underClosure = new HashMap<>((conOf.size() * 2) + 1);
    Map<String, Boolean> scrutineeUse = new HashMap<>((conOf.size() * 2) + 1);
    for (String k : conOf.keySet()) {
      counts.put(k, 0);
      underClosure.put(k, false);
      scrutineeUse.put(k, false);
    }
    for (Bind b : l.binds()) {
      scanSatUses(b.rhs(), conOf.keySet(), counts, underClosure, scrutineeUse, true);
    }
    scanSatUses(l.body(), conOf.keySet(), counts, underClosure, scrutineeUse, false);
    // At most one rewrite per sweep; the outer fixpoint re-sweeps.
    for (int i = 0; i < l.binds().size(); i++) {
      Bind b = l.binds().get(i);
      String key = b.binder().id().key();
      if (!conOf.containsKey(key)) {
        continue;
      }
      int n = counts.getOrDefault(key, 0);
      if (n == 0) {
        ctx.recordMatch(NAME, SAT_INLINE);
        List<Bind> rest = new ArrayList<>(l.binds());
        rest.remove(i);
        ctx.recordRewrite(NAME, SAT_INLINE);
        return rest.isEmpty() ? l.body()
            : new LetE(l.noEscape(), l.rec(), List.copyOf(rest), l.body());
      }
      if (n == 1 && !underClosure.getOrDefault(key, true)
          && scrutineeUse.getOrDefault(key, false)) {
        InlineResult inlined =
            inlineOneScrutinee(l, key, conOf.get(key), conRhsKeys.contains(key));
        if (inlined == null) {
          continue;
        }
        ctx.recordMatch(NAME, SAT_INLINE);
        ctx.recordRewrite(NAME, SAT_INLINE);
        return inlined.expr();
      }
    }
    return null;
  }

  /** The outcome of inlining one satellite into its scrutinee use. */
  private record InlineResult(Expr expr) {}

  /**
   * Inline the satellite into its single scrutinee use, wherever that use
   * lives (a bind RHS in this group or the group body), and drop the
   * satellite bind. Returns null when the use is not a plain top-level
   * {@code case key of alts} scrutinee.
   */
  private InlineResult inlineOneScrutinee(LetE l, String key, Expr con,
      boolean conIsConRhs) {
    Expr body = replaceScrutinee(l.body(), key, con, conIsConRhs);
    if (body == null) {
      return null;
    }
    // Pre-sized: every group bind but the dropped satellite survives
    // (see Note [B3 Opt Pass Throughput]).
    List<Bind> rest = new ArrayList<>(l.binds().size());
    for (Bind b : l.binds()) {
      if (!b.binder().id().key().equals(key)) {
        rest.add(b);
      }
    }
    Expr out = rest.isEmpty() ? body
        : new LetE(l.noEscape(), l.rec(), List.copyOf(rest), body);
    return new InlineResult(out);
  }

  /**
   * The inlinable expression behind a {@code let} satellite RHS: a
   * constructor application, or the body of a nullary, non-bottoming,
   * non-self-referential closure (a join point or an error/value thunk)
   * small enough to duplicate safely. Anything else is left alone.
   */
  private Expr satelliteExpr(Ctx ctxC, Bind b) {
    if (b.binder().reps().size() != 1 || !isBoxedRep(b.binder().reps().get(0))) {
      return null;
    }
    Rhs rhs = b.rhs();
    if (rhs instanceof ConRhs cr) {
      if (!isBoxedAlgCon(ctxC, cr.con())) {
        return null;
      }
      return new ConE(cr.con(), cr.args(), List.of());
    }
    if (rhs instanceof Closure c && c.args().isEmpty() && !c.deadEnd()
        && hasSingleBoxedResult(c)
        && !containsTick(c.body())
        && nodeCount(c.body(), MAX_SAT_NODES + 1) <= MAX_SAT_NODES
        && !selfRefers(c.body(), b.binder().id().key())) {
      // Pre-sized from the free count (see Note [B3 Opt Pass Throughput]).
      Map<String, Ident> ren = new HashMap<>((c.free().size() * 2) + 1);
      for (Ident f : c.free()) {
        ren.put(f.key(), f);
      }
      return freshenExpr(ctxC, c.body(), ren);
    }
    return null;
  }

  /**
   * Note [Refcounted analyzer scope]
   * The three JSTG analyzers in this pass (the satellite-use scan below,
   * free variables, and use counting) walk arbitrarily deep case/let/closure
   * nests to decide whether a rewrite fires. Each boundary used to copy the
   * whole in-scope binder-key set, so one sweep over a depth-d nest paid O(d)
   * set copies per visited node. They now thread one shared refcounted
   * {@link Scope}: push binder keys on entry, pop the same keys on exit in
   * {@code try/finally}. A key is in scope exactly when its count is
   * positive, so every contains-answer matches the copied set it replaces;
   * analyzer decisions, and hence every rewrite, are unchanged, while one
   * sweep costs O(1) amortized per node.
   */
  private static final class Scope {
    private final Map<String, Integer> counts = new HashMap<>();

    boolean contains(String key) {
      return counts.getOrDefault(key, 0) > 0;
    }

    void push(String key) {
      counts.merge(key, 1, Integer::sum);
    }

    void pushAll(List<String> keys) {
      for (String k : keys) {
        push(k);
      }
    }

    void pop(String key) {
      Integer n = counts.get(key);
      if (n == null) {
        return;
      }
      if (n <= 1) {
        counts.remove(key);
      } else {
        counts.put(key, n - 1);
      }
    }

    void popAll(List<String> keys) {
      for (String k : keys) {
        pop(k);
      }
    }
  }

  private static List<String> binderKeys(List<Binder> binders) {
    List<String> keys = new ArrayList<>(binders.size());
    for (Binder b : binders) {
      keys.add(b.id().key());
    }
    return keys;
  }

  private static List<String> bindKeys(List<Bind> binds) {
    List<String> keys = new ArrayList<>(binds.size());
    for (Bind b : binds) {
      keys.add(b.binder().id().key());
    }
    return keys;
  }

  /**
   * Count satellite uses. {@code inRhs} marks bind RHSs (a same-key bind
   * shadows); {@code scrutineeUse} records a use as a case scrutinee
   * outside any closure.
   *
   * <p>See Note [Refcounted analyzer scope].
   */
  private static void scanSatUses(Rhs rhs, Set<String> keys,
      Map<String, Integer> counts, Map<String, Boolean> underClosure,
      Map<String, Boolean> scrutineeUse, boolean inRhs) {
    if (rhs instanceof Closure c) {
      for (Ident f : c.free()) {
        if (keys.contains(f.key())) {
          counts.merge(f.key(), 1, Integer::sum);
          underClosure.put(f.key(), true);
        }
      }
      Scope shadowed = new Scope();
      List<String> argKeys = binderKeys(c.args());
      shadowed.pushAll(argKeys);
      try {
        scanSatUsesExpr(c.body(), keys, counts, underClosure, scrutineeUse,
            shadowed, true);
      } finally {
        shadowed.popAll(argKeys);
      }
    } else if (rhs instanceof ConRhs cr) {
      Scope shadowed = new Scope();
      for (Arg a : cr.args()) {
        countArg(a, keys, counts, underClosure, scrutineeUse, true, false,
            shadowed);
      }
    }
  }

  private static void scanSatUses(Expr e, Set<String> keys,
      Map<String, Integer> counts, Map<String, Boolean> underClosure,
      Map<String, Boolean> scrutineeUse, boolean underCl) {
    // See Note [Refcounted analyzer scope].
    scanSatUsesExpr(e, keys, counts, underClosure, scrutineeUse, new Scope(), underCl);
  }

  private static void scanSatUsesExpr(Expr e, Set<String> keys,
      Map<String, Integer> counts, Map<String, Boolean> underClosure,
      Map<String, Boolean> scrutineeUse, Scope shadowed, boolean underCl) {
    // See Note [Refcounted analyzer scope].
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && keys.contains(a.fun().key())) {
        counts.merge(a.fun().key(), 1, Integer::sum);
        if (underCl || !a.args().isEmpty()) {
          underClosure.put(a.fun().key(), true);
        }
      }
      for (Arg arg : a.args()) {
        countArg(arg, keys, counts, underClosure, scrutineeUse, underCl, false, shadowed);
      }
      return;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        countArg(arg, keys, counts, underClosure, scrutineeUse, underCl, false, shadowed);
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        countArg(arg, keys, counts, underClosure, scrutineeUse, underCl, false, shadowed);
      }
      return;
    }
    if (e instanceof CaseE ce) {
      scanScrutinee(ce.scrut(), keys, counts, underClosure, scrutineeUse, shadowed, underCl);
      String caseKey = ce.binder().id().key();
      shadowed.push(caseKey);
      try {
        for (Alt a : ce.alts()) {
          List<String> altKeys = binderKeys(a.binders());
          shadowed.pushAll(altKeys);
          try {
            scanSatUsesExpr(a.rhs(), keys, counts, underClosure, scrutineeUse, shadowed, underCl);
          } finally {
            shadowed.popAll(altKeys);
          }
        }
      } finally {
        shadowed.pop(caseKey);
      }
      return;
    }
    if (e instanceof LetE l) {
      if (l.rec()) {
        List<String> allKeys = bindKeys(l.binds());
        shadowed.pushAll(allKeys);
        try {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure c) {
              for (Ident f : c.free()) {
                if (!shadowed.contains(f.key()) && keys.contains(f.key())) {
                  counts.merge(f.key(), 1, Integer::sum);
                  underClosure.put(f.key(), true);
                }
              }
              List<String> argKeys = binderKeys(c.args());
              shadowed.pushAll(argKeys);
              try {
                scanSatUsesExpr(c.body(), keys, counts, underClosure, scrutineeUse,
                    shadowed, true);
              } finally {
                shadowed.popAll(argKeys);
              }
            } else if (b.rhs() instanceof ConRhs cr) {
              for (Arg a : cr.args()) {
                countArg(a, keys, counts, underClosure, scrutineeUse, true, false, shadowed);
              }
            }
          }
          scanSatUsesExpr(l.body(), keys, counts, underClosure, scrutineeUse, shadowed, underCl);
        } finally {
          shadowed.popAll(allKeys);
        }
      } else {
        // Pre-sized: one entry per group bind (see Note [B3 Opt Pass
        // Throughput]).
        List<String> pushed = new ArrayList<>(l.binds().size());
        try {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure c) {
              for (Ident f : c.free()) {
                if (!shadowed.contains(f.key()) && keys.contains(f.key())) {
                  counts.merge(f.key(), 1, Integer::sum);
                  underClosure.put(f.key(), true);
                }
              }
              List<String> argKeys = binderKeys(c.args());
              shadowed.pushAll(argKeys);
              try {
                scanSatUsesExpr(c.body(), keys, counts, underClosure, scrutineeUse,
                    shadowed, true);
              } finally {
                shadowed.popAll(argKeys);
              }
            } else if (b.rhs() instanceof ConRhs cr) {
              for (Arg a : cr.args()) {
                countArg(a, keys, counts, underClosure, scrutineeUse, true, false, shadowed);
              }
            }
            shadowed.push(b.binder().id().key());
            pushed.add(b.binder().id().key());
          }
          scanSatUsesExpr(l.body(), keys, counts, underClosure, scrutineeUse, shadowed, underCl);
        } finally {
          shadowed.popAll(pushed);
        }
      }
      return;
    }
    if (e instanceof TickE t) {
      scanSatUsesExpr(t.body(), keys, counts, underClosure, scrutineeUse, shadowed, underCl);
    }
  }

  private static void scanScrutinee(Expr s, Set<String> keys,
      Map<String, Integer> counts, Map<String, Boolean> underClosure,
      Map<String, Boolean> scrutineeUse, Scope shadowed, boolean underCl) {
    // See Note [Ticked satellite scrutinee]: peel transparent ticks to
    // the satellite force; the tick neither captures nor duplicates.
    if (s instanceof TickE t) {
      scanScrutinee(t.body(), keys, counts, underClosure, scrutineeUse, shadowed, underCl);
      return;
    }
    if (s instanceof App a && a.args().isEmpty()
        && !shadowed.contains(a.fun().key()) && keys.contains(a.fun().key())) {
      counts.merge(a.fun().key(), 1, Integer::sum);
      if (underCl) {
        underClosure.put(a.fun().key(), true);
      } else {
        scrutineeUse.put(a.fun().key(), true);
      }
      return;
    }
    scanSatUsesExpr(s, keys, counts, underClosure, scrutineeUse, shadowed, underCl);
  }

  private static void countArg(Arg arg, Set<String> keys,
      Map<String, Integer> counts, Map<String, Boolean> underClosure,
      Map<String, Boolean> scrutineeUse, boolean underCl, boolean scrut,
      Scope shadowed) {
    // See Note [Refcounted analyzer scope].
    if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
        && keys.contains(v.id().key())) {
      counts.merge(v.id().key(), 1, Integer::sum);
      if (underCl) {
        underClosure.put(v.id().key(), true);
      } else if (scrut) {
        scrutineeUse.put(v.id().key(), true);
      }
    }
  }

  /** Replace a top-level {@code case key of alts} scrutinee with {@code con}. */
  private static Expr replaceScrutinee(Expr e, String key, Expr con, boolean conIsConRhs) {
    // A polymorphic single-default case reduces exactly like the alg
    // single-default shape (see Note [Poly single-default con-reduce]),
    // so a pure constructor-application satellite inlines the same way;
    // con-reduce still demands the unused binder below. Closure-bodied
    // (suspended, possibly memoized) satellites stay on the alg path:
    // inlining a suspended body under an opaque polymorphic dispatch is
    // staged out, so poly keeps the established fail-closed boundary and
    // pinned direct-allocation shapes (such as the flat-thunk triple)
    // are undisturbed.
    if (e instanceof CaseE ce
        && (isAlgCase(ce) || (conIsConRhs && isPolyDefaultCase(ce)))) {
      // See Note [Ticked satellite scrutinee]: peel ticks around the
      // satellite force and re-wrap them around the inlined value.
      if (peelTicks(ce.scrut()) instanceof App a && a.args().isEmpty()
          && a.fun().key().equals(key)) {
        return new CaseE(rewrapTicks(ce.scrut(), con), ce.binder(), ce.altType(), ce.alts());
      }
    }
    return null;
  }

  // ---------------------------------------------------------- scrutinee-inline

  private static boolean isScalarUnboxOrSeqAlts(List<Alt> alts) {
    if (alts.size() != 1) {
      return false;
    }
    Alt a0 = alts.get(0);
    if ("default".equals(a0.c()) || "lit".equals(a0.c())) {
      return true;
    }
    if (a0.binders().isEmpty()) {
      return true;
    }
    if (a0.binders().size() == 1) {
      List<Rep> reps = a0.binders().get(0).reps();
      return reps.size() != 1 || !isBoxedRep(reps.get(0));
    }
    return false;
  }

  /**
   * {@code case (f a1..an) of alts} inlines a same-module, non-recursive,
   * non-bottoming closure at a saturated case-scrutinee call with atomic
   * args. The original binding is kept; the inlined copy is
   * alpha-freshened and the formals are substituted capture-safely.
   */
  private Expr tryScrutineeInline(OptCtx ctx, Ctx c, CaseE ce) {
    if (!(ce.scrut() instanceof App app) || app.args().isEmpty()
        || isScalarUnboxOrSeqAlts(ce.alts())) {
      return null;
    }
    for (Arg a : app.args()) {
      if (!(a instanceof VarArg) && !(a instanceof LitArg)) {
        return null;
      }
    }
    Bind callee = c.tops.get(app.fun().key());
    if (callee == null) {
      return null;
    }
    boolean recursiveCallee = Boolean.TRUE.equals(c.topRec.get(app.fun().key()));
    if (!(callee.rhs() instanceof Closure cl) || cl.deadEnd() || !cl.free().isEmpty()
        || !hasSingleBoxedResult(cl)) {
      return null;
    }
    // See Note [Recursive accumulator scrutinee unroll]: a recursive callee
    // unrolls exactly once here, and only under strict top-level FV
    // closedness plus a case in its body for the float/reduce rules to
    // consume; the per-document budget bounds cascade across sweeps.
    if (recursiveCallee && (c.recUnrolls >= MAX_REC_UNROLLS || !containsCase(cl.body()))) {
      return null;
    }
    // The call is saturated with at least one atomic argument in strict
    // scrutinee position, so the callee body is evaluated exactly once per
    // site either way: inlining duplicates code, never work. (Nullary
    // applications are excluded above, which is where sharing an updatable
    // thunk across sites would duplicate evaluation.)
    if (cl.args().size() != app.args().size()) {
      return null;
    }
    // See Note [Tiered callee budgets w296]: a self-referring callee in a
    // non-recursive group unrolls under the recursive tier exactly like
    // a group-recursive one, so self-reference is resolved before the
    // node cap is charged.
    if (selfRefers(cl.body(), app.fun().key())) {
      recursiveCallee = true;
    }
    if (recursiveCallee && (c.recUnrolls >= MAX_REC_UNROLLS || !containsCase(cl.body()))) {
      return null;
    }
    int calleeCap = effectiveCalleeCap(recursiveCallee);
    if (nodeCount(cl.body(), calleeCap + 1) > calleeCap) {
      return null;
    }
    // See Note [Ticked worker specialization]: a ticked callee body no
    // longer refuses here; freshenExpr renames through ticks and the
    // inlined copy evaluates each tick once in scrutinee position.
    FreshClosure fresh = freshenClosure(c, cl);
    if (fresh == null || fresh.args().size() != app.args().size()) {
      return null;
    }
    if (recursiveCallee) {
      // Strict top-level FV closedness (JstgVerify Rule 3): every free key
      // of the freshened body must resolve to a top-level bind, an
      // external, the callee itself, or a freshened formal. A dangling
      // local would be captured by the enclosing case binder scope.
      Set<String> closed = new HashSet<>(c.tops.keySet());
      if (c.doc.externals() != null) {
        closed.addAll(c.doc.externals().keySet());
      }
      closed.add(app.fun().key());
      for (Binder fa : fresh.args()) {
        closed.add(fa.id().key());
      }
      if (!fvClosed(fresh.body(), closed)) {
        return null;
      }
    }
    // Map the freshened formals to the call args. Pre-sized from the
    // formal count (see Note [B3 Opt Pass Throughput]).
    Map<String, Arg> sub = new HashMap<>((fresh.args().size() * 2) + 1);
    for (int i = 0; i < fresh.args().size(); i++) {
      sub.put(fresh.args().get(i).id().key(), app.args().get(i));
    }
    Expr inlined = Substitution.apply(sub, fresh.body());
    if (inlined == null) {
      return null;
    }
    if (recursiveCallee) {
      c.recUnrolls++;
    }
    ctx.recordMatch(NAME, SCRUT_INLINE);
    ctx.recordRewrite(NAME, SCRUT_INLINE);
    return new CaseE(inlined, ce.binder(), ce.altType(), ce.alts());
  }

  /**
   * Scrutinee-inline body-node cap by recursion tier. See Note [Tiered
   * callee budgets w296]: non-recursive workers (evaluated exactly once
   * in scrutinee position, so inlining duplicates code only) earn
   * {@link #MAX_CALLEE_NODES}; recursive unrolls keep the tighter
   * {@link #MAX_REC_CALLEE_NODES} because each unroll re-exposes the
   * callee's own recursive call to the next fixpoint sweep.
   */
  private static int effectiveCalleeCap(boolean recursiveCallee) {
    return recursiveCallee ? MAX_REC_CALLEE_NODES : MAX_CALLEE_NODES;
  }

  /** True when some {@code CaseE} occurs in {@code e} (unroll progress gate). */
  private static boolean containsCase(Expr e) {
    if (e instanceof CaseE) {
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && containsCase(cl.body())) {
          return true;
        }
      }
      return containsCase(l.body());
    }
    if (e instanceof TickE t) {
      return containsCase(t.body());
    }
    return false;
  }

  /** Strict FV closedness: every free key of {@code e} lies in {@code allowed}. */
  private static boolean fvClosed(Expr e, Set<String> allowed) {
    return allowed.containsAll(freeVars(e));
  }

  // (countUses remains for self-reference checks via selfRefers.)

  // ---------------------------------------------------------- free variables

  private static Set<String> freeVars(Expr e) {
    // See Note [Refcounted analyzer scope].
    Set<String> out = new HashSet<>();
    freeVarsInto(e, out, new Scope());
    return out;
  }

  private static Set<String> freeVarsAlts(Binder binder, List<Alt> alts) {
    // See Note [Refcounted analyzer scope].
    Set<String> out = new HashSet<>();
    Scope shadowed = new Scope();
    String caseKey = binder.id().key();
    shadowed.push(caseKey);
    try {
      for (Alt a : alts) {
        List<String> altKeys = binderKeys(a.binders());
        shadowed.pushAll(altKeys);
        try {
          freeVarsInto(a.rhs(), out, shadowed);
        } finally {
          shadowed.popAll(altKeys);
        }
      }
    } finally {
      shadowed.pop(caseKey);
    }
    return out;
  }

  private static void freeVarsInto(Expr e, Set<String> out, Scope shadowed) {
    // See Note [Refcounted analyzer scope].
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof CaseE ce) {
      freeVarsInto(ce.scrut(), out, shadowed);
      String caseKey = ce.binder().id().key();
      shadowed.push(caseKey);
      try {
        for (Alt a : ce.alts()) {
          List<String> altKeys = binderKeys(a.binders());
          shadowed.pushAll(altKeys);
          try {
            freeVarsInto(a.rhs(), out, shadowed);
          } finally {
            shadowed.popAll(altKeys);
          }
        }
      } finally {
        shadowed.pop(caseKey);
      }
      return;
    }
    if (e instanceof LetE l) {
      if (l.rec()) {
        List<String> allKeys = bindKeys(l.binds());
        shadowed.pushAll(allKeys);
        try {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure cl) {
              for (Ident f : cl.free()) {
                if (!shadowed.contains(f.key())) {
                  out.add(f.key());
                }
              }
              List<String> argKeys = binderKeys(cl.args());
              shadowed.pushAll(argKeys);
              try {
                freeVarsInto(cl.body(), out, shadowed);
              } finally {
                shadowed.popAll(argKeys);
              }
            } else if (b.rhs() instanceof ConRhs cr) {
              for (Arg arg : cr.args()) {
                if (arg instanceof VarArg v && !shadowed.contains(v.id().key())) {
                  out.add(v.id().key());
                }
              }
            }
          }
          freeVarsInto(l.body(), out, shadowed);
        } finally {
          shadowed.popAll(allKeys);
        }
      } else {
        // Pre-sized: one entry per group bind (see Note [B3 Opt Pass
        // Throughput]).
        List<String> pushed = new ArrayList<>(l.binds().size());
        try {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure cl) {
              for (Ident f : cl.free()) {
                if (!shadowed.contains(f.key())) {
                  out.add(f.key());
                }
              }
              List<String> argKeys = binderKeys(cl.args());
              shadowed.pushAll(argKeys);
              try {
                freeVarsInto(cl.body(), out, shadowed);
              } finally {
                shadowed.popAll(argKeys);
              }
            } else if (b.rhs() instanceof ConRhs cr) {
              for (Arg arg : cr.args()) {
                if (arg instanceof VarArg v && !shadowed.contains(v.id().key())) {
                  out.add(v.id().key());
                }
              }
            }
            shadowed.push(b.binder().id().key());
            pushed.add(b.binder().id().key());
          }
          freeVarsInto(l.body(), out, shadowed);
        } finally {
          shadowed.popAll(pushed);
        }
      }
      return;
    }
    if (e instanceof TickE t) {
      freeVarsInto(t.body(), out, shadowed);
    }
  }

  private static long countUses(Expr e, String key, Scope shadowed) {
    // See Note [Refcounted analyzer scope].
    if (e instanceof App a) {
      long n = (!shadowed.contains(a.fun().key()) && a.fun().key().equals(key)) ? 1 : 0;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof ConE ce) {
      long n = 0;
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof OpE o) {
      long n = 0;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof CaseE ce) {
      long n = countUses(ce.scrut(), key, shadowed);
      String caseKey = ce.binder().id().key();
      shadowed.push(caseKey);
      try {
        for (Alt a : ce.alts()) {
          List<String> altKeys = binderKeys(a.binders());
          shadowed.pushAll(altKeys);
          try {
            n += countUses(a.rhs(), key, shadowed);
          } finally {
            shadowed.popAll(altKeys);
          }
        }
      } finally {
        shadowed.pop(caseKey);
      }
      return n;
    }
    if (e instanceof LetE l) {
      long n = 0;
      if (l.rec()) {
        List<String> allKeys = bindKeys(l.binds());
        shadowed.pushAll(allKeys);
        try {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure cl) {
              List<String> argKeys = binderKeys(cl.args());
              shadowed.pushAll(argKeys);
              try {
                n += countUses(cl.body(), key, shadowed);
              } finally {
                shadowed.popAll(argKeys);
              }
            } else if (b.rhs() instanceof ConRhs cr) {
              for (Arg arg : cr.args()) {
                if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
                    && v.id().key().equals(key)) {
                  n++;
                }
              }
            }
          }
          n += countUses(l.body(), key, shadowed);
        } finally {
          shadowed.popAll(allKeys);
        }
        return n;
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          List<String> argKeys = binderKeys(cl.args());
          shadowed.pushAll(argKeys);
          try {
            n += countUses(cl.body(), key, shadowed);
          } finally {
            shadowed.popAll(argKeys);
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
                && v.id().key().equals(key)) {
              n++;
            }
          }
        }
      }
      List<String> bodyKeys = bindKeys(l.binds());
      shadowed.pushAll(bodyKeys);
      try {
        n += countUses(l.body(), key, shadowed);
      } finally {
        shadowed.popAll(bodyKeys);
      }
      return n;
    }
    if (e instanceof TickE t) {
      return countUses(t.body(), key, shadowed);
    }
    return 0;
  }

  /*
   * Note [Fused rewrite census]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every rule in the fixpoint is case- or let-driven (con-reduce,
   * case-float, and scrutinee-inline match on cases; satellite-inline and
   * case-into-let match on lets), so a body with neither can never change
   * no matter how many sweeps run. The census fuses that existence answer
   * with the capped node count the growth budget needs anyway: one walk
   * instead of a count walk plus up to twenty-five fruitless rewrite
   * sweeps. Counts agree with the unfused walk exactly; only the
   * case/let-free bodies (which rewrote to themselves) short-circuit.
   */

  /** Capped body census: node count plus whether any case or let exists. */
  private static final class Census {
    long count;
    boolean hasCaseOrLet;
  }

  /** One capped walk answering both the node count and the case/let test. */
  private static Census census(Expr e, long cap) {
    Census out = new Census();
    censusInto(e, out, cap);
    return out;
  }

  /** Mirror of {@link #nodeCount} fused with the case/let existence test. */
  private static void censusInto(Expr e, Census out, long cap) {
    if (out.count >= cap) {
      return;
    }
    out.count++;
    if (e instanceof App || e instanceof ConE || e instanceof OpE || e instanceof LitE) {
      return;
    }
    if (e instanceof CaseE ce) {
      out.hasCaseOrLet = true;
      censusInto(ce.scrut(), out, cap);
      for (Alt a : ce.alts()) {
        censusInto(a.rhs(), out, cap);
        if (out.count >= cap) {
          return;
        }
      }
      return;
    }
    if (e instanceof LetE l) {
      out.hasCaseOrLet = true;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          censusInto(cl.body(), out, cap);
        } else if (out.count < cap) {
          out.count++;
        }
        if (out.count >= cap) {
          return;
        }
      }
      censusInto(l.body(), out, cap);
      return;
    }
    if (e instanceof TickE t) {
      censusInto(t.body(), out, cap);
    }
  }

  private static long nodeCount(Expr e, long cap) {
    if (cap <= 0) {
      return cap;
    }
    long n = 1;
    if (e instanceof App || e instanceof ConE || e instanceof OpE || e instanceof LitE) {
      return n;
    }
    if (e instanceof CaseE ce) {
      n += nodeCount(ce.scrut(), cap - n);
      for (Alt a : ce.alts()) {
        n += nodeCount(a.rhs(), cap - n);
        if (n >= cap) {
          return n;
        }
      }
      return n;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += nodeCount(cl.body(), cap - n);
        } else {
          n += 1;
        }
        if (n >= cap) {
          return n;
        }
      }
      return n + nodeCount(l.body(), cap - n);
    }
    if (e instanceof TickE t) {
      return n + nodeCount(t.body(), cap - n);
    }
    return n;
  }

  private static boolean containsTick(Expr e) {
    if (e instanceof TickE) {
      return true;
    }
    if (e instanceof CaseE ce) {
      if (containsTick(ce.scrut())) {
        return true;
      }
      for (Alt a : ce.alts()) {
        if (containsTick(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && containsTick(cl.body())) {
          return true;
        }
      }
      return containsTick(l.body());
    }
    return false;
  }

  private static boolean selfRefers(Expr e, String key) {
    // See Note [Refcounted analyzer scope].
    return countUses(e, key, new Scope()) > 0;
  }

  // ---------------------------------------------------------- freshening

  /** An alpha-freshened closure copy with its renamed formals. */
  private record FreshClosure(List<Binder> args, Expr body) {}

  /**
   * Alpha-rename every locally bound key in a copied callee closure (its
   * formals first, so the call-site substitution targets the fresh keys),
   * so the inlined copy can never capture or be captured. Returns null on
   * any shape that cannot be renamed exactly.
   */
  private FreshClosure freshenClosure(Ctx c, Closure cl) {
    // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
    Map<String, Ident> ren = new HashMap<>((cl.args().size() * 2) + 1);
    List<Binder> args = new ArrayList<>(cl.args().size());
    for (Binder bd : cl.args()) {
      Binder f = freshBinder(c, ren, bd);
      if (f == null) {
        return null;
      }
      args.add(f);
    }
    Expr body = freshenExpr(c, cl.body(), ren);
    if (body == null) {
      return null;
    }
    return new FreshClosure(List.copyOf(args), body);
  }

  private Expr freshenExpr(Ctx c, Expr e, Map<String, Ident> ren) {
    if (e instanceof App a) {
      Ident fun = mapped(c, ren, a.fun());
      if (fun == null) {
        return null;
      }
      // Pre-sized: one entry per call argument (see Note [B3 Opt Pass
      // Throughput]).
      List<Arg> args = new ArrayList<>(a.args().size());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          Ident id = mapped(c, ren, v.id());
          if (id == null) {
            return null;
          }
          args.add(new VarArg(id));
        } else {
          args.add(arg);
        }
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE ce) {
      // Pre-sized: one entry per constructor argument (see Note [B3 Opt
      // Pass Throughput]).
      List<Arg> args = new ArrayList<>(ce.args().size());
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v) {
          Ident id = mapped(c, ren, v.id());
          if (id == null) {
            return null;
          }
          args.add(new VarArg(id));
        } else {
          args.add(arg);
        }
      }
      return new ConE(ce.con(), List.copyOf(args), ce.argReps());
    }
    if (e instanceof OpE o) {
      // Pre-sized: one entry per operand (see Note [B3 Opt Pass
      // Throughput]).
      List<Arg> args = new ArrayList<>(o.args().size());
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          Ident id = mapped(c, ren, v.id());
          if (id == null) {
            return null;
          }
          args.add(new VarArg(id));
        } else {
          args.add(arg);
        }
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE ce) {
      Map<String, Ident> inner = new HashMap<>(ren);
      Binder nb = freshBinder(c, inner, ce.binder());
      if (nb == null) {
        return null;
      }
      Expr scrut = freshenExpr(c, ce.scrut(), ren);
      if (scrut == null) {
        return null;
      }
      // Pre-sized from the arm/binder counts (see Note [B3 Opt Pass
      // Throughput]).
      List<Alt> alts = new ArrayList<>(ce.alts().size());
      for (Alt a : ce.alts()) {
        Map<String, Ident> alt = new HashMap<>(inner);
        List<Binder> binders = new ArrayList<>(a.binders().size());
        for (Binder bd : a.binders()) {
          Binder f = freshBinder(c, alt, bd);
          if (f == null) {
            return null;
          }
          binders.add(f);
        }
        Expr rhs = freshenExpr(c, a.rhs(), alt);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(binders), rhs));
      }
      return new CaseE(scrut, nb, ce.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> inner = new HashMap<>(ren);
      for (Bind b : l.binds()) {
        Ident nid = c.mint(b.binder().id(), "let");
        inner.put(b.binder().id().key(), nid);
      }
      // See Note [Let freshening scope]: non-recursive right-hand sides
      // rename under the enclosing environment only (sibling binders are
      // invisible there, exactly as JstgVerify scopes them; threading
      // earlier sibling identities into later right-hand sides would
      // capture outer references to same-keyed siblings), recursive
      // right-hand sides under the group identities, and the body under
      // the group identities.
      Map<String, Ident> rhsScope = l.rec() ? inner : ren;
      // Pre-sized from the group size (see Note [B3 Opt Pass Throughput]).
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        Rhs rhs = freshenRhs(c, b.rhs(), rhsScope);
        if (rhs == null) {
          return null;
        }
        binds.add(new Bind(new Binder(inner.get(b.binder().id().key()),
            b.binder().reps(), b.binder().exported()), rhs));
      }
      Expr bdy = freshenExpr(c, l.body(), inner);
      if (bdy == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), bdy);
    }
    if (e instanceof TickE t) {
      // See Note [Ticked worker specialization]: rename through the
      // tick and re-wrap it, so a ticked body freshens exactly like its
      // unticked shape and each tick still evaluates exactly once.
      Expr body = freshenExpr(c, t.body(), ren);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return e;
  }

  private Rhs freshenRhs(Ctx c, Rhs rhs, Map<String, Ident> scope) {
    if (rhs instanceof Closure cl) {
      Map<String, Ident> inner = new HashMap<>(scope);
      // Pre-sized from the formal/free counts (see Note [B3 Opt Pass
      // Throughput]).
      List<Binder> args = new ArrayList<>(cl.args().size());
      for (Binder bd : cl.args()) {
        Binder f = freshBinder(c, inner, bd);
        if (f == null) {
          return null;
        }
        args.add(f);
      }
      List<Ident> free = new ArrayList<>(cl.free().size());
      for (Ident f : cl.free()) {
        Ident id = mapped(c, scope, f);
        if (id == null) {
          return null;
        }
        free.add(id);
      }
      Expr body = freshenExpr(c, cl.body(), inner);
      if (body == null) {
        return null;
      }
      return new Closure(cl.update(), cl.ccs(), List.copyOf(free),
          List.copyOf(args), body, cl.typeReps(), cl.deadEnd());
    }
    if (rhs instanceof ConRhs cr) {
      // Pre-sized: one entry per constructor argument (see Note [B3 Opt
      // Pass Throughput]).
      List<Arg> args = new ArrayList<>(cr.args().size());
      for (Arg arg : cr.args()) {
        if (arg instanceof VarArg v) {
          Ident id = mapped(c, scope, v.id());
          if (id == null) {
            return null;
          }
          args.add(new VarArg(id));
        } else {
          args.add(arg);
        }
      }
      return new ConRhs(cr.ccs(), cr.con(), List.copyOf(args), cr.ticks());
    }
    return rhs;
  }

  private Binder freshBinder(Ctx c, Map<String, Ident> scope, Binder bd) {
    Ident nid = c.mint(bd.id(), "b");
    scope.put(bd.id().key(), nid);
    return new Binder(nid, bd.reps(), bd.exported());
  }

  /**
   * Resolve an identifier through the rename map; identifiers not in the
   * map refer to module scope and pass through unchanged.
   */
  private static Ident mapped(Ctx c, Map<String, Ident> ren, Ident id) {
    Ident hit = ren.get(id.key());
    if (hit != null) {
      return hit;
    }
    // See Note [Lazy deep taken-set].
    c.ensureDeepTaken();
    if (c.taken.contains(id.key())) {
      return id;
    }
    return null;
  }

}

