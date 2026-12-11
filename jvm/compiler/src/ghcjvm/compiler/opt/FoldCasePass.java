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
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General case-expression folding ({@code "fold-case"}).
 *
 * <p>Five shape-only normalizations over {@link CaseE}, keyed only on
 * alternative kinds, literal equality, constructor identity, single-
 * constructor type entries, and expression shapes. No workload,
 * module, symbol, literal, or constant is recognized anywhere. See Note
 * [Fold case].
 *
 * <p>Note [Fold case preserves refused arms]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A {@code lit} alternative over a string literal is never a matchable
 * value: a string alternative is not an {@code Addr} value
 * (expression literals and literal arguments are the H1 path), so
 * {@code Admission} refuses any case carrying one ({@code literal
 * string is not supported}). Every rule below only deletes arms or
 * narrows whole cases to one arm, so applying any of them to such a
 * case would destroy the downstream refusal and launder malformed
 * input into an accepted program (the H1Alt shape: a same-rhs
 * collapse deleted the refused arm and the link succeeded). A case
 * carrying a string {@code lit} arm therefore stays verbatim (fail
 * closed) for {@code Admission} to refuse. Well-typed programs never
 * carry string arms, so accepted programs are unaffected.
 *
 * <p>Note [Fold case]
 * ~~~~~~~~~~~~~~~~~~~
 * The backend compiles a {@code default} arm as the catch-all
 * fallthrough (literal and constructor arms test in order, the single
 * {@code default} takes the rest), exactly like GHC's own code
 * generator, so a {@code default} arm never kills a later arm by
 * position: the frontend routinely emits a {@code default} first with
 * live {@code lit} arms after it. A {@code case} over a manifest
 * literal scrutinee with a {@code prim} alternative kind takes exactly
 * one arm: the first {@code lit} arm whose literal equals the
 * scrutinee, or the {@code default} arm when no {@code lit} arm
 * matches. Dropping the other arms keeps the forced value, the taken
 * arm, and the case binder intact, so evaluation is unchanged while
 * the dead dispatch disappears; when only the {@code default} arm
 * survives, the case narrows to that single arm (see Note [Forcing
 * cases over manifest values]). A failing site (no matching
 * {@code lit} arm and no {@code default} arm) keeps its shape (fail
 * closed) rather than invent a stuck arm. The dual constructor rule
 * resolves a non-{@code prim} case over a manifest constructor value to
 * its taken arm: the first {@code data} arm for the same constructor
 * (by constructor key), else the {@code default} arm; a stuck dispatch
 * with neither keeps its shape. The taken constructor fields substitute
 * for the arm binders (arguments duplicate no work), a taken arm
 * that consumes nothing narrows to the single arm (see Note [Forcing
 * cases over manifest values]), a substituted arm
 * that still reads the case binder narrows to the single taken arm
 * instead (the binder disappears with the case), and anything else
 * narrows to the single taken arm. A transparent tick layer around a
 * manifest value scrutinee folds the same way with the ticks re-wrapped
 * outside the result (each tick still evaluates exactly once). A case
 * on a single-constructor type drops its dead arms: when the
 * alternative type names a type entry with exactly one constructor and
 * a {@code data} arm covers it, every {@code default} arm and every
 * {@code data} arm for another constructor is unreachable (any
 * non-bottom scrutinee matches the only constructor; bottom diverges
 * before dispatch), so they drop out. With no covering arm the shape
 * stays (fail closed) rather than invent one. Only arms that can never
 * arm on an already-seen literal, a repeated {@code data} arm on an
 * already-seen constructor, and a repeated {@code default} arm; arms
 * after the first {@code default} stay, because the backend tests
 * them before falling through. When every surviving arm carries a
 * structurally identical right-hand side that mentions none of its
 * own alternative binders, the dispatch itself is dead: one {@code
 * default} arm over the same scrutinee forces the same value and
 * computes the same result. The constructor, ticked-value, and
 * single-constructor rules only drop arms; whole cases narrow to the
 * taken arm the same way. Every arm-deleting rewrite additionally
 * fails closed when a surviving nested closure's stored capture list
 * names a binder key the rewrite deletes (see {@link
 * LoopBodyNormalizePass#orphansStoredFree}: stored lists can
 * over-approximate a dropped use, and the backend scope check
 * requires every stored free to resolve). All five rules only remove
 * arms or narrow whole cases to one arm, so they never grow the
 * program and never move a binding across a scope: no capture is
 * possible and no binder is minted.
 *
 * <p>Note [Let-bound manifest scrutinee]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Recursive workers commonly thread a boxed {@code Just (value, rest)}
 * (or a manifest literal) through a let-bound satellite and case on it
 * at the top of the let body:
 * {@code let sat = Just p in case sat of Just p -> case p of ...}.
 * The direct-manifest rules cannot see through the satellite force, so
 * {@link #tryLetManifestScrutinee} folds that shape only under strict
 * fail-closed discipline: a non-recursive, escapable let; the body is
 * (behind ticks) one case whose scrutinee is the nullary force of a
 * uniquely bound satellite; the satellite is a {@code ConRhs} or a
 * nullary non-bottoming closure whose body is directly a constructor
 * or literal expression, with the binder representation class matching
 * the case kind (boxed for constructors, non-boxed for literals); the
 * satellite key occurs exactly once in the whole let outside its own
 * right-hand side and never under a nested closure (see
 * {@link #countScatteredUses}); and the substituted case actually
 * folds under the existing manifest rules, which keep every forcing
 * evaluation (see Note [Forcing cases over manifest values]) and
 * fail closed on capture and orphaned stored frees. Only then is the
 * satellite bind dropped. Constructor arguments are atomic, so moving
 * the manifest value into the scrutinee position (evaluated in the
 * same let-body scope as the force it replaces) duplicates no work
 * and cannot be captured by the case or alternative binders, which
 * scope only the arm bodies.
 *
 * <p>Note [Forcing cases over manifest values]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A case over a manifest value (a {@link LitE} literal or a {@link
 * ConE} constructor application) whose taken arm consumes nothing --
 * a {@code default} arm, or a binder-free arm whose right-hand side
 * never mentions the case binder -- narrows to that single arm
 * instead of disappearing. The scrutinee's forcing evaluation is a
 * real evaluation point the backend lowers to real work: a manifest
 * string literal materializes its static address (admission records
 * the synthetic-literal edge and the link manifest defines it), and a
 * manifest constructor allocates (with its allocation charge), even
 * when the taken arm flows neither on. Deleting the case would delete
 * that work and drop the pinned allocation and static shapes (the
 * direct constructor allocation the flat-thunk checks pin; the
 * synthetic-literal manifest consistency the closure checks pin).
 * A consuming-nothing arm whose body would orphan a surviving stored
 * free fails closed outright (the old elimination veto): narrowing
 * must not launder a vetoed drop.
 * Deconstruction still eliminates the dispatch: a taken {@code data}
 * arm with binders substitutes the scrutinee's fields into the arm
 * body, so the scrutinee's value flows on and nothing is lost; a
 * taken {@code lit} arm narrows to the single matching arm. Keyed
 * only on arm kinds, binder counts, and mention checks; no workload,
 * module, symbol, literal, or constant recognition (INV-QUAL-006).
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: every scratch list/set is pre-sized from its
 * known bound (binding, arm, binder, or formal count), the per-case
 * tick prefix is lazy (no list when the scrutinee has no ticks), the
 * arm scans stop once the first hit and first default are both found,
 * the single-constructor rule fuses its coverage and drop-count walks
 * (allocating the keep list only on a real drop), and single-key
 * mention queries use an immutable singleton. Every rewrite decision
 * is unchanged.
 */
public final class FoldCasePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "fold-case";

  /** Rule name for case-over-literal match statistics. */
  public static final String FOLD_LIT = "fold-case-lit";

  /** Rule name for case-over-constructor match statistics. */
  public static final String FOLD_CON = "fold-case-con";

  /** Rule name for single-constructor dead-arm match statistics. */
  public static final String SINGLE_CON = "fold-case-single-con";

  /** Rule name for unreachable-arm match statistics. */
  public static final String DEDUP_ARM = "fold-case-dedup";

  /** Rule name for identical-arm match statistics. */
  public static final String SAME_RHS = "fold-case-same-rhs";

  /** Rule name for nested known-tag switch collapse statistics. */
  public static final String NESTED_CON = "nested-known-tag";

  /** Rule name for let-bound manifest scrutinee fold statistics. */
  public static final String LET_MANIFEST = "fold-case-let-manifest";

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    Map<String, TyConEntry> tycons = doc.tycons() == null ? Map.of() : doc.tycons();
    // Cold group walk lives out of line so the hot entry stays small
    // enough to inline (see the C2 budget pins in
    // PerfOptCseSimplB3Check). Pre-sized from the binding count so the
    // sweep never resizes (see Note [B3 Opt Pass Throughput]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      Item ni = rewriteItem(c, item, tycons);
      changed |= ni != item;
      items.add(ni);
    }
    // See Note [Identity-stable no-op passes] in JstgOpt.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /**
   * Cold per-item walk of {@link #apply}: pure move, no decision change.
   * The per-group bind list stays lazy (see Note [Lazy alt lists
   * cse-simpl-b3]).
   */
  private static Item rewriteItem(OptCtx ctx, Item item, Map<String, TyConEntry> tycons) {
    if (!(item instanceof BindGroup g)) {
      return item;
    }
    List<Bind> binds = null;
    boolean groupChanged = false;
    List<Bind> src = g.binds();
    for (int i = 0; i < src.size(); i++) {
      Bind b = src.get(i);
      Bind nb = rewriteBind(ctx, b, tycons);
      if (nb != b && binds == null) {
        binds = new ArrayList<>(src.subList(0, i));
      }
      if (binds != null) {
        binds.add(nb);
      }
      groupChanged |= nb != b;
    }
    return groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item;
  }

  private static Bind rewriteBind(OptCtx ctx, Bind b, Map<String, TyConEntry> tycons) {
    if (b.rhs() instanceof Closure cl) {
      if (cl.body() == null) {
        return b;
      }
      Expr body = rewriteExpr(ctx, cl.body(), tycons);
      if (body == cl.body()) {
        return b;
      }
      return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
          cl.typeReps(), cl.deadEnd()));
    }
    return b;
  }

  /*
   * Note [Lazy alt lists cse-simpl-b3]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The bottom-up walk used to allocate a fresh alternative/bind list at
   * every {@code CaseE}/{@code LetE} node even when every child came back
   * identical, so a fold-free subtree paid one backing array per node on
   * every pass. Both lists are now materialized only on the first changed
   * child (copying the unchanged prefix); the identity-stable contract
   * and every fold decision are unchanged.
   */
  private static Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, TyConEntry> tycons) {
    if (e instanceof CaseE c) {
      // Cold case arm lives out of line so the hot walker stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return rewriteCaseExpr(ctx, c, tycons);
    } else if (e instanceof LetE l) {
      // Cold let arm lives out of line for the same reason.
      return rewriteLetExpr(ctx, l, tycons);
    } else if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), tycons);
      if (body == t.body()) {
        return t;
      }
      return new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Cold {@code CaseE} arm of {@link #rewriteExpr}: pure move, no
   * decision change.
   */
  private static Expr rewriteCaseExpr(OptCtx ctx, CaseE c, Map<String, TyConEntry> tycons) {
    Expr scrut = rewriteExpr(ctx, c.scrut(), tycons);
    // See Note [Lazy alt lists cse-simpl-b3].
    List<Alt> alts = null;
    List<Alt> src = c.alts();
    for (int i = 0; i < src.size(); i++) {
      Alt a = src.get(i);
      Expr rhs = rewriteExpr(ctx, a.rhs(), tycons);
      if (rhs != a.rhs() && alts == null) {
        alts = new ArrayList<>(src.subList(0, i));
      }
      if (alts != null) {
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
    }
    CaseE cur = (scrut != c.scrut() || alts != null)
        ? new CaseE(scrut, c.binder(), c.altType(),
            alts == null ? c.alts() : List.copyOf(alts))
        : c;
    return foldCase(ctx, cur, tycons);
  }

  /**
   * Cold {@code LetE} arm of {@link #rewriteExpr}: pure move, no
   * decision change.
   */
  private static Expr rewriteLetExpr(OptCtx ctx, LetE l, Map<String, TyConEntry> tycons) {
    // See Note [Lazy alt lists cse-simpl-b3].
    List<Bind> binds = null;
    List<Bind> src = l.binds();
    for (int i = 0; i < src.size(); i++) {
      Bind b = src.get(i);
      Bind nb = rewriteBind(ctx, b, tycons);
      if (nb != b && binds == null) {
        binds = new ArrayList<>(src.subList(0, i));
      }
      if (binds != null) {
        binds.add(nb);
      }
    }
    Expr body = rewriteExpr(ctx, l.body(), tycons);
    LetE cur = (binds == null && body == l.body()) ? l
        : new LetE(l.noEscape(), l.rec(),
            binds == null ? l.binds() : List.copyOf(binds), body);
    // See Note [Let-bound manifest scrutinee]: the bottom-up walk cannot
    // fold a case over a satellite force, so try the let-level rule on
    // the rebuilt let (also when the children came back unchanged).
    Expr folded = tryLetManifestScrutinee(ctx, cur, tycons);
    return folded != null ? folded : cur;
  }

  /**
   * Fold {@code let sat = <manifest> in case sat of alts} by substituting
   * the manifest value for the satellite force and running the existing
   * manifest rules on the shadow case. Returns null (keep the let
   * verbatim) on every refused shape. See Note [Let-bound manifest
   * scrutinee].
   */
  private static Expr tryLetManifestScrutinee(OptCtx ctx, LetE l, Map<String, TyConEntry> tycons) {
    if (l.rec() || l.noEscape() || l.binds() == null || l.body() == null) {
      return null;
    }
    if (!(peelTicks(l.body()) instanceof CaseE case0) || case0.altType() == null
        || case0.scrut() == null || case0.binder() == null) {
      return null;
    }
    if (!(peelTicks(case0.scrut()) instanceof App satApp) || satApp.args() == null
        || !satApp.args().isEmpty() || satApp.fun() == null) {
      return null;
    }
    String key = satApp.fun().key();
    if (key == null) {
      return null;
    }
    int satIdx = -1;
    for (int i = 0; i < l.binds().size(); i++) {
      Bind b = l.binds().get(i);
      if (b == null || b.binder() == null || b.binder().id() == null) {
        return null;
      }
      if (key.equals(b.binder().id().key())) {
        if (satIdx >= 0) {
          return null;
        }
        satIdx = i;
      }
    }
    if (satIdx < 0) {
      return null;
    }
    Expr manifest = manifestOf(l.binds().get(satIdx));
    if (manifest == null) {
      return null;
    }
    boolean prim = "prim".equals(case0.altType().t());
    if ((manifest instanceof ConE) == prim) {
      return null;
    }
    // The satellite must not read itself, and its single scattered use
    // must be this scrutinee force, outside every nested closure.
    int[] own = {0, 0};
    countScatteredUsesRhs(l.binds().get(satIdx).rhs(), key, new HashSet<>(), own);
    if (own[0] > 0) {
      return null;
    }
    int[] acc = {0, 0};
    Set<String> bound = new HashSet<>((l.binds().size() * 2) + 1);
    for (int i = 0; i < satIdx; i++) {
      bound.add(l.binds().get(i).binder().id().key());
    }
    for (int i = satIdx + 1; i < l.binds().size(); i++) {
      countScatteredUsesRhs(l.binds().get(i).rhs(), key, bound, acc);
      bound.add(l.binds().get(i).binder().id().key());
    }
    countScatteredUses(l.body(), key, bound, false, acc);
    if (acc[0] != 1 || acc[1] != 0) {
      return null;
    }
    CaseE shadow = new CaseE(rewrapTicks(case0.scrut(), manifest), case0.binder(),
        case0.altType(), case0.alts());
    Expr folded = foldCase(ctx, shadow, tycons);
    if (folded == shadow) {
      return null;
    }
    Expr newBody = rewrapTicks(l.body(), folded);
    List<Bind> rest = new ArrayList<>(l.binds().size());
    for (int i = 0; i < l.binds().size(); i++) {
      if (i != satIdx) {
        rest.add(l.binds().get(i));
      }
    }
    Expr out = rest.isEmpty() ? newBody
        : new LetE(l.noEscape(), l.rec(), List.copyOf(rest), newBody);
    if (LoopBodyNormalizePass.orphansStoredFree(l, out)) {
      return null;
    }
    ctx.recordMatch(NAME, LET_MANIFEST);
    ctx.recordRewrite(NAME, LET_MANIFEST);
    return out;
  }

  /**
   * The manifest value behind a let satellite bind: a constructor
   * application (from a {@code ConRhs} or a nullary closure body) for a
   * boxed binder, or a literal expression for a non-boxed binder.
   * Returns null on every other shape. See Note [Let-bound manifest
   * scrutinee].
   */
  private static Expr manifestOf(Bind b) {
    if (b == null || b.binder() == null || b.binder().reps() == null
        || b.binder().reps().size() != 1 || b.binder().reps().get(0) == null
        || b.binder().reps().get(0).kind() == null) {
      return null;
    }
    Rep.Kind kind = b.binder().reps().get(0).kind();
    boolean boxed = kind == Rep.Kind.LIFTED || kind == Rep.Kind.BOXED;
    Rhs rhs = b.rhs();
    if (rhs instanceof ConRhs cr) {
      if (!boxed || cr.con() == null || cr.args() == null) {
        return null;
      }
      return new ConE(cr.con(), cr.args(), List.of());
    }
    if (rhs instanceof Closure cl) {
      if (cl.args() == null || !cl.args().isEmpty() || cl.deadEnd() || cl.body() == null) {
        return null;
      }
      if (cl.body() instanceof ConE ce && boxed && ce.con() != null && ce.args() != null) {
        return ce;
      }
      if (cl.body() instanceof LitE && !boxed) {
        return cl.body();
      }
    }
    return null;
  }

  /**
   * Count scattered (scope-resolved) uses of {@code key} under {@code e}
   * into {@code acc[0]}, and uses inside a nested closure body into
   * {@code acc[1]}. Scoping mirrors {@link #mentionsScoped}: recursive
   * let binders shadow their whole right-hand sides and body,
   * non-recursive binders shadow only later right-hand sides and the
   * body (progressively), and case/alternative binders shadow arm
   * bodies. Total on malformed shapes: null subtrees count as no use.
   */
  private static void countScatteredUses(Expr e, String key, Set<String> bound,
      boolean underCl, int[] acc) {
    if (e == null) {
      return;
    }
    if (e instanceof App a) {
      if (a.fun() != null && key.equals(a.fun().key()) && !bound.contains(key)) {
        acc[0]++;
        if (underCl) {
          acc[1]++;
        }
      }
      if (a.args() != null) {
        for (Arg arg : a.args()) {
          countArgUse(arg, key, bound, underCl, acc);
        }
      }
    } else if (e instanceof ConE c) {
      if (c.args() != null) {
        for (Arg arg : c.args()) {
          countArgUse(arg, key, bound, underCl, acc);
        }
      }
    } else if (e instanceof OpE o) {
      if (o.args() != null) {
        for (Arg arg : o.args()) {
          countArgUse(arg, key, bound, underCl, acc);
        }
      }
    } else if (e instanceof CaseE c) {
      countScatteredUses(c.scrut(), key, bound, underCl, acc);
      boolean pushed = c.binder() != null && c.binder().id() != null
          && bound.add(c.binder().id().key());
      try {
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a == null) {
              continue;
            }
            List<String> added = new ArrayList<>(a.binders() == null ? 0 : a.binders().size());
            if (a.binders() != null) {
              for (Binder bd : a.binders()) {
                if (bd != null && bd.id() != null && bound.add(bd.id().key())) {
                  added.add(bd.id().key());
                }
              }
            }
            countScatteredUses(a.rhs(), key, bound, underCl, acc);
            bound.removeAll(added);
          }
        }
      } finally {
        if (pushed) {
          bound.remove(c.binder().id().key());
        }
      }
    } else if (e instanceof LetE l) {
      if (l.binds() == null) {
        countScatteredUses(l.body(), key, bound, underCl, acc);
        return;
      }
      List<String> added = new ArrayList<>(l.binds().size());
      if (l.rec()) {
        for (Bind b : l.binds()) {
          if (b != null && b.binder() != null && b.binder().id() != null
              && bound.add(b.binder().id().key())) {
            added.add(b.binder().id().key());
          }
        }
        for (Bind b : l.binds()) {
          if (b != null) {
            countScatteredUsesRhs(b.rhs(), key, bound, acc);
          }
        }
      } else {
        for (Bind b : l.binds()) {
          if (b != null) {
            countScatteredUsesRhs(b.rhs(), key, bound, acc);
            if (b.binder() != null && b.binder().id() != null
                && bound.add(b.binder().id().key())) {
              added.add(b.binder().id().key());
            }
          }
        }
      }
      countScatteredUses(l.body(), key, bound, underCl, acc);
      bound.removeAll(added);
    } else if (e instanceof TickE t) {
      countScatteredUses(t.body(), key, bound, underCl, acc);
    }
  }

  /** Counted right-hand-side walk for {@link #countScatteredUses}. */
  private static void countScatteredUsesRhs(Rhs rhs, String key, Set<String> bound, int[] acc) {
    if (rhs instanceof Closure c) {
      List<String> added = new ArrayList<>(c.args() == null ? 0 : c.args().size());
      if (c.args() != null) {
        for (Binder a : c.args()) {
          if (a != null && a.id() != null && bound.add(a.id().key())) {
            added.add(a.id().key());
          }
        }
      }
      countScatteredUses(c.body(), key, bound, true, acc);
      bound.removeAll(added);
    } else if (rhs instanceof ConRhs c) {
      if (c.args() != null) {
        for (Arg arg : c.args()) {
          countArgUse(arg, key, bound, false, acc);
        }
      }
    }
  }

  /** Count one argument occurrence of {@code key} for the scattered-use walk. */
  private static void countArgUse(Arg arg, String key, Set<String> bound,
      boolean underCl, int[] acc) {
    if (arg instanceof VarArg v && v.id() != null && key.equals(v.id().key())
        && !bound.contains(key)) {
      acc[0]++;
      if (underCl) {
        acc[1]++;
      }
    }
  }

  /**
   * Try the Note [Fold case] rules on one bottom-up case.
   * See Note [Fold case]: every rule only drops arms or narrows whole
   * cases to one arm. See Note [Fold case preserves refused arms]: a
   * case carrying a string {@code lit} arm stays verbatim.
   */
  private static Expr foldCase(OptCtx ctx, CaseE c, Map<String, TyConEntry> tycons) {
    if (hasStringAlt(c)) {
      return c;
    }
    // Rule 1: case over a manifest literal takes exactly one arm.
    if (c.scrut() instanceof LitE lit && "prim".equals(c.altType().t())) {
      ctx.recordMatch(NAME, FOLD_LIT);
      Expr folded = foldLitCase(c, lit.lit());
      if (folded != c) {
        ctx.recordRewrite(NAME, FOLD_LIT);
        return folded;
      }
    }
    // Rule 2: case over a manifest constructor takes exactly one arm.
    if (c.scrut() instanceof ConE && c.altType() != null && !"prim".equals(c.altType().t())) {
      ctx.recordMatch(NAME, FOLD_CON);
      Expr folded = foldConCase(ctx, c, tycons);
      if (folded != c) {
        ctx.recordRewrite(NAME, FOLD_CON);
        return folded;
      }
    }
    // Rule 3: a transparent tick around a manifest value folds the same
    // way with the ticks re-wrapped outside the result.
    Expr ticked = foldTickedValue(ctx, c, tycons);
    if (ticked != c) {
      return ticked;
    }
    // Rule 3b: nested known-tag switch collapses to the single outer hit
    // arm per inner arm, with no duplicated outer default branch.
    Expr nested = collapseNestedKnownTag(ctx, c, tycons);
    if (nested != c) {
      return nested;
    }
    // Rule 4: unreachable duplicate and post-default arms drop out.
    List<Alt> deduped = dedupArms(c);
    CaseE cur = c;
    if (deduped != null) {
      ctx.recordMatch(NAME, DEDUP_ARM);
      cur = new CaseE(c.scrut(), c.binder(), c.altType(), deduped);
      ctx.recordRewrite(NAME, DEDUP_ARM);
    }
    // Rule 5: identical right-hand sides collapse the dispatch.
    Expr same = collapseSameRhs(ctx, cur);
    if (same != cur) {
      return same;
    }
    // Rule 6: a single-constructor dispatch drops its dead arms.
    Expr single = collapseSingleCon(ctx, cur, tycons);
    if (single != cur) {
      return single;
    }
    return cur;
  }

  /**
   * Note [Nested known-tag switches]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@code case (case X of Pi -> Con C ai) of Qj -> Fj}: when every inner
   * arm builds a constructor tag (behind optional ticks, rewrapped per
   * arm so each tick still evaluates exactly once) and the outer switch
   * carries exactly one {@code data} hit arm per built tag, the outer
   * switch is already decided on every non-bottom path. Each hit arm
   * substitutes into the inner arms building its tag, yielding one case
   * over {@code X} whose arms are the inner arms with substituted hit
   * bodies; inner arms need not agree on one tag, so a mixed-tag inner
   * switch ({@code Left}/{@code Right} arms under both outer hits)
   * collapses too. Floating the whole outer case into each inner arm
   * instead would duplicate its {@code default} branch per arm; by
   * requiring a hit arm per tag (never the default) no default is
   * duplicated and unreachable outer arms drop out. Fails closed when
   * an inner tag has no hit or a duplicate hit, arities disagree,
   * substitution refuses capture, an inner arm binder would capture a
   * free variable of the hit body, the hit body reads either case
   * binder, or the result would orphan a surviving stored free.
   * Evaluation order and count are
   * unchanged: {@code X}, then the taken inner construction, then the
   * substituted hit body. The same known-tag principle is applied before
   * case-float by
   * {@code ConstructorSpecializePass.tryKnownTagSpecialize}.
   *
   * <p>Note [Ticked nested known-tag switches]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The outer scrutinee may itself sit behind transparent profiling
   * ticks ({@code case (tick (case X ...)) of ...}): the ticks peel
   * off, the unticked nest collapses as above, and the ticks re-wrap
   * outside the result in order, so every tick still evaluates exactly
   * once and the forcing order (ticks, then {@code X}) is unchanged.
   * Each substituted hit body is refolded once (see the matching
   * refold in {@code foldConCase}): substitution can expose a case
   * over a now-manifest field or a further nested known-tag switch
   * that the bottom-up walk could not see while the field was still
   * an arm binder, and collapsing it in this same pass keeps the
   * one-case shape the rule exists to produce. A refolded body that
   * would orphan a surviving stored free fails the whole collapse
   * closed, exactly like the unrefolded result.
   */
  private static Expr collapseNestedKnownTag(OptCtx ctx, CaseE c, Map<String, TyConEntry> tycons) {
    if (c.altType() == null || "prim".equals(c.altType().t())
        || innerOf(c.scrut()) == null) {
      return c;
    }
    CaseE inner = innerOf(c.scrut());
    if (inner.altType() == null || "prim".equals(inner.altType().t())
        || inner.alts().isEmpty()) {
      return c;
    }
    // Per-tag hits (see Note [Nested known-tag switches]): inner arms may
    // build different tags, so index the outer data arms by constructor
    // key instead of requiring one shared tag. A duplicated hit for any
    // tag is ambiguous and fails closed; hits for tags no inner arm
    // builds are simply unreachable and drop out with the outer case.
    Map<String, Alt> hitsByTag = new HashMap<>((c.alts().size() * 2) + 1);
    for (Alt q : c.alts()) {
      if ("data".equals(q.c()) && q.con() != null
          && hitsByTag.putIfAbsent(q.con().key(), q) != null) {
        return c;
      }
    }
    List<Alt> arms = new ArrayList<>(inner.alts().size());
    Set<String> validatedTags = new HashSet<>();
    for (Alt a : inner.alts()) {
      if (!(peelTicks(a.rhs()) instanceof ConE ce) || ce.con() == null) {
        return c;
      }
      Alt hit = hitsByTag.get(ce.con().key());
      if (hit == null) {
        return c;
      }
      // Each used hit body is checked once against both case binders:
      // the outer binder disappears with the outer case and the inner
      // binder is rebound by the collapsed case over the inner scrutinee.
      if (validatedTags.add(ce.con().key())
          && (mentions(hit.rhs(), c.binder().id().key())
              || mentions(hit.rhs(), inner.binder().id().key()))) {
        return c;
      }
      if (hit.binders().size() != ce.args().size()) {
        return c;
      }
      Set<String> armKeys = new HashSet<>((a.binders().size() * 2) + 1);
      for (Binder b : a.binders()) {
        armKeys.add(b.id().key());
      }
      if (!armKeys.isEmpty() && mentionsAny(hit.rhs(), armKeys)) {
        return c;
      }
      Expr sub = substConArgs(ce, hit);
      if (sub == null || mentions(sub, c.binder().id().key())) {
        return c;
      }
      // See Note [Ticked nested known-tag switches]: refold the
      // substituted body so a case exposed by the substitution (a
      // now-manifest field, a further nested known-tag switch)
      // collapses here instead of surviving to a later pass.
      Expr refolded = rewriteExpr(ctx, sub, tycons);
      if (refolded != sub && (mentions(refolded, c.binder().id().key())
          || LoopBodyNormalizePass.orphansStoredFree(c, refolded))) {
        return c;
      }
      Expr body = rewrapTicks(a.rhs(), refolded);
      arms.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), body));
    }
    Expr out = new CaseE(inner.scrut(), inner.binder(), inner.altType(), List.copyOf(arms));
    // See Note [Ticked nested known-tag switches]: ticks that wrapped
    // the inner scrutinee re-wrap outside the collapsed case in order.
    out = rewrapTicks(c.scrut(), out);
    if (LoopBodyNormalizePass.orphansStoredFree(c, out)) {
      return c;
    }
    ctx.recordMatch(NAME, NESTED_CON);
    ctx.recordRewrite(NAME, NESTED_CON);
    return out;
  }

  /** The case under any transparent ticks wrapping {@code e}, or null. */
  private static CaseE innerOf(Expr e) {
    Expr peeled = peelTicks(e);
    return peeled instanceof CaseE ce ? ce : null;
  }

  private static Expr peelTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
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

  /**
   * True when a case carries a {@code lit} alternative over a string
   * literal. See Note [Fold case preserves refused arms]: such a case
   * is malformed input {@code Admission} must refuse, so no rule may
   * delete the arm. Keyed only on the alternative kind and the literal
   * kind; no workload, module, symbol, or constant is recognized.
   */
  private static boolean hasStringAlt(CaseE c) {
    for (int i = 0; i < c.alts().size(); i++) {
      Alt a = c.alts().get(i);
      if ("lit".equals(a.c()) && a.lit() != null && "string".equals(a.lit().kind())) {
        return true;
      }
    }
    return false;
  }

  /**
   * Resolve a {@code prim} case over a manifest literal to its taken arm.
   * See Note [Fold case]: fail closed when no arm applies, and fail
   * closed when the dropped arms would orphan a surviving stored free.
   * See Note [Forcing cases over manifest values]: a default-taken arm
   * never eliminates the case, it only narrows to the single arm.
   */
  private static Expr foldLitCase(CaseE c, Lit lit) {
    Alt hit = null;
    Alt def = null;
    for (Alt a : c.alts()) {
      if ("lit".equals(a.c()) && a.lit() != null && a.lit().equals(lit)) {
        if (hit == null) {
          hit = a;
        }
      } else if ("default".equals(a.c())) {
        if (def == null) {
          def = a;
        }
      }
      // First hit and first default are retained; later arms cannot change
      // the outcome, so stop the scan early (see Note [B3 Opt Pass
      // Throughput]).
      if (hit != null && def != null) {
        break;
      }
    }
    Alt taken = hit != null ? hit : def;
    if (taken == null) {
      return c;
    }
    // See Note [Forcing cases over manifest values]: even a default arm
    // taken outright only narrows to the single arm below. Replacing the
    // case with the arm body would delete the scrutinee's forcing
    // evaluation, which the backend lowers to real work (a manifest
    // string literal materializes its static; the taken arm consumes
    // nothing, so nothing flows on). A default-taken arm whose body
    // would orphan a surviving stored free fails closed outright (the
    // old elimination veto): narrowing must not launder a vetoed drop.
    if (taken == def && taken.binders().isEmpty()
        && !mentions(taken.rhs(), c.binder().id().key())
        && LoopBodyNormalizePass.orphansStoredFree(c, taken.rhs())) {
      return c;
    }
    if (c.alts().size() == 1 && c.alts().get(0) == taken) {
      return c;
    }
    CaseE single = new CaseE(c.scrut(), c.binder(), c.altType(), List.of(taken));
    if (LoopBodyNormalizePass.orphansStoredFree(c, single)) {
      return c;
    }
    return single;
  }

  /**
   * Resolve a non-{@code prim} case over a manifest constructor to its
   * taken arm: the first {@code data} arm for the same constructor key,
   * else the {@code default} arm. A stuck dispatch with neither keeps
   * its shape. The taken constructor fields substitute for the arm
   * binders (arguments duplicate no work, and capture is refused by
   * {@link Substitution}); a binder-free taken arm that never mentions
   * the case binder narrows to the single taken arm (see Note [Forcing
   * cases over manifest values]). A substituted arm that
   * still reads the case binder narrows to the single taken arm
   * instead: the binder disappears with the case, so returning the arm
   * body outright would dangle. Anything else narrows to the single
   * taken arm. Every dropping path fails closed
   * when a surviving nested closure's stored capture list names a
   * binder key the rewrite deletes. See Note [Fold case].
   */
  private static Expr foldConCase(OptCtx ctx, CaseE c, Map<String, TyConEntry> tycons) {
    ConE scrut = (ConE) c.scrut();
    Alt hit = null;
    Alt def = null;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null
          && a.con().key().equals(scrut.con().key())) {
        if (hit == null) {
          hit = a;
        }
      } else if ("default".equals(a.c())) {
        if (def == null) {
          def = a;
        }
      }
      // First hit and first default are retained; later arms cannot change
      // the outcome, so stop the scan early (see Note [B3 Opt Pass
      // Throughput]).
      if (hit != null && def != null) {
        break;
      }
    }
    Alt taken = hit != null ? hit : def;
    if (taken == null) {
      return c;
    }
    String binderKey = c.binder().id().key();
    // See Note [Forcing cases over manifest values]: a taken arm that
    // consumes nothing (default, or binder-free without a case-binder
    // mention) only narrows to the single arm below. Replacing the case
    // with the arm body would delete the scrutinee's forcing evaluation,
    // which the backend lowers to a real constructor allocation the
    // taken arm never flows on. Arms that consume the scrutinee (field
    // substitution below) still eliminate the dispatch. A consuming-nothing
    // arm whose body would orphan a surviving stored free fails closed
    // outright (the old elimination veto): narrowing must not launder a
    // vetoed drop.
    if (taken.binders().isEmpty() && !mentions(taken.rhs(), binderKey)
        && LoopBodyNormalizePass.orphansStoredFree(c, taken.rhs())) {
      return c;
    }
    if (taken == hit && !taken.binders().isEmpty()) {
      Expr sub = substConArgs(scrut, taken);
      // The substitution replaces the arm binders, but the case itself
      // (and its binder) disappears with the fold: a result that still
      // reads the case binder would dangle (e.g. {@code case Left x of
      // wild { Left l -> wild }}), so that shape narrows to the single
      // taken arm instead, keeping the binder. See Note [Fold case].
      if (sub != null && !mentions(sub, binderKey)) {
        if (LoopBodyNormalizePass.orphansStoredFree(c, sub)) {
          return c;
        }
        // See Note [Nested known-tag switches]: substitution may expose a
        // nested case over a now-manifest constructor field (the arm body
        // was walked while the field was still a binder). Refold the
        // strictly smaller arm body so the nested known-tag switch
        // collapses in this same pass instead of surviving to a later one.
        Expr refolded = rewriteExpr(ctx, sub, tycons);
        if (refolded != sub && LoopBodyNormalizePass.orphansStoredFree(c, refolded)) {
          return c;
        }
        return refolded;
      }
    }
    if (c.alts().size() == 1 && c.alts().get(0) == taken) {
      return c;
    }
    CaseE single = new CaseE(c.scrut(), c.binder(), c.altType(), List.of(taken));
    if (LoopBodyNormalizePass.orphansStoredFree(c, single)) {
      return c;
    }
    return single;
  }

  /**
   * Substitute a manifest constructor's fields for a taken {@code data}
   * arm's binders. Returns null when the arity disagrees (malformed) or
   * the substitution refuses capture, in which case the caller narrows
   * to the single taken arm instead.
   */
  private static Expr substConArgs(ConE scrut, Alt taken) {
    if (taken.binders().size() != scrut.args().size()) {
      return null;
    }
    // Pre-sized from the binder count so the fill never resizes (see
    // Note [B3 Opt Pass Throughput]).
    Map<String, Arg> sub = new HashMap<>((taken.binders().size() * 2) + 1);
    for (int i = 0; i < taken.binders().size(); i++) {
      sub.put(taken.binders().get(i).id().key(), scrut.args().get(i));
    }
    return Substitution.apply(sub, taken.rhs());
  }

  /**
   * Fold a case whose manifest value scrutinee hides behind transparent
   * ticks: peel the ticks, fold the inner case with the matching value
   * rule, and re-wrap the ticks outside the result so every tick still
   * evaluates exactly once. Returns the input case when the inner
   * scrutinee is not a foldable manifest value or the inner fold keeps
   * its shape. See Note [Fold case].
   */
  private static Expr foldTickedValue(OptCtx ctx, CaseE c, Map<String, TyConEntry> tycons) {
    // Lazy tick prefix: no list when the scrutinee has no ticks, so the
    // common path allocates nothing (see Note [B3 Opt Pass Throughput]).
    List<String> ticks = null;
    Expr inner = c.scrut();
    while (inner instanceof TickE t) {
      if (ticks == null) {
        ticks = new ArrayList<>();
      }
      ticks.add(t.tick());
      inner = t.body();
    }
    if (ticks == null) {
      return c;
    }
    boolean lit = inner instanceof LitE && "prim".equals(c.altType().t());
    boolean con = inner instanceof ConE && c.altType() != null && !"prim".equals(c.altType().t());
    if (!lit && !con) {
      return c;
    }
    String rule = lit ? FOLD_LIT : FOLD_CON;
    CaseE peeled = new CaseE(inner, c.binder(), c.altType(), c.alts());
    ctx.recordMatch(NAME, rule);
    Expr folded = lit ? foldLitCase(peeled, ((LitE) inner).lit())
        : foldConCase(ctx, peeled, tycons);
    if (folded == peeled) {
      return c;
    }
    Expr out = folded;
    for (int i = ticks.size() - 1; i >= 0; i--) {
      out = new TickE(ticks.get(i), out);
    }
    if (LoopBodyNormalizePass.orphansStoredFree(c, out)) {
      return c;
    }
    ctx.recordRewrite(NAME, rule);
    return out;
  }

  /**
   * Drop dead arms of a case on a single-constructor type: when the
   * alternative type names a type entry with exactly one constructor and
   * a {@code data} arm covers it, every {@code default} arm and every
   * {@code data} arm for another constructor is unreachable, so they
   * drop out. Returns the input case when the type entry is missing or
   * multi-constructor, when no arm covers the constructor (fail closed),
   * or when nothing drops. See Note [Fold case].
   */
  private static Expr collapseSingleCon(OptCtx ctx, CaseE c, Map<String, TyConEntry> tycons) {
    if (c.altType() == null || "prim".equals(c.altType().t())) {
      return c;
    }
    if (c.altType().tycon() == null || tycons == null) {
      return c;
    }
    TyConEntry entry = tycons.get(c.altType().tycon().key());
    if (entry == null || entry.constructors() == null || entry.constructors().size() != 1) {
      return c;
    }
    // A single arm can never drop (it is either uncovered, or it is the
    // covering arm and survives the filter below), so skip both walks.
    if (c.alts().size() < 2) {
      return c;
    }
    String only = entry.constructors().get(0).key();
    // Fused coverage/drop walk (see Note [B3 Opt Pass Throughput]): one
    // pass answers both whether the constructor is covered and how many
    // arms would drop, so the uncovered and nothing-drops outcomes pay
    // one walk and zero allocations; only a real drop builds the
    // pre-sized keep list. The drop predicate matches the filter below
    // arm for arm.
    boolean covered = false;
    int drops = 0;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null && a.con().key().equals(only)) {
        covered = true;
      } else if ("default".equals(a.c())) {
        drops++;
      } else if ("data".equals(a.c()) && a.con() != null) {
        drops++;
      }
    }
    if (!covered || drops == 0) {
      return c;
    }
    List<Alt> keep = new ArrayList<>(c.alts().size() - drops);
    for (Alt a : c.alts()) {
      if ("default".equals(a.c())) {
        continue;
      }
      if ("data".equals(a.c()) && a.con() != null && !a.con().key().equals(only)) {
        continue;
      }
      keep.add(a);
    }
    ctx.recordMatch(NAME, SINGLE_CON);
    CaseE reduced = new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(keep));
    if (LoopBodyNormalizePass.orphansStoredFree(c, reduced)) {
      return c;
    }
    ctx.recordRewrite(NAME, SINGLE_CON);
    return reduced;
  }

  /**
   * Drop arms that can never match: repeated {@code lit} arms on an
   * already-seen literal, repeated {@code data} arms on an already-seen
   * constructor, and repeated {@code default} arms. Arms after the first
   * {@code default} stay: the backend tests them before falling through
   * to the default, so they are live. Returns null when every arm
   * survives, or when dropping would orphan a surviving stored free.
   * See Note [Fold case].
   */
  private static List<Alt> dedupArms(CaseE c) {
    // Duplicate arms need at least two arms; skip the walk and all three
    // allocations otherwise (see Note [B3 Opt Pass Throughput]).
    if (c.alts().size() < 2) {
      return null;
    }
    List<Alt> keep = new ArrayList<>(c.alts().size());
    Set<Lit> seenLit = new HashSet<>((c.alts().size() * 2) + 1);
    Set<String> seenCon = new HashSet<>((c.alts().size() * 2) + 1);
    boolean seenDefault = false;
    boolean dropped = false;
    for (Alt a : c.alts()) {
      if ("default".equals(a.c())) {
        if (seenDefault) {
          dropped = true;
        } else {
          seenDefault = true;
          keep.add(a);
        }
      } else if ("lit".equals(a.c()) && a.lit() != null) {
        if (!seenLit.add(a.lit())) {
          dropped = true;
        } else {
          keep.add(a);
        }
      } else if ("data".equals(a.c()) && a.con() != null) {
        if (!seenCon.add(a.con().key())) {
          dropped = true;
        } else {
          keep.add(a);
        }
      } else {
        keep.add(a);
      }
    }
    if (!dropped) {
      return null;
    }
    CaseE deduped = new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(keep));
    if (LoopBodyNormalizePass.orphansStoredFree(c, deduped)) {
      return null;
    }
    return List.copyOf(keep);
  }

  /**
   * Collapse a multi-arm case whose arms all compute the same value.
   * Returns the input case when any arm differs, mentions its own
   * alternative binders, or would orphan a surviving stored free.
   * Cases carrying a string {@code lit} arm never reach this rule
   * (see Note [Fold case preserves refused arms]).
   * See Note [Fold case].
   */
  private static Expr collapseSameRhs(OptCtx ctx, CaseE c) {
    if (c.alts().size() < 2) {
      return c;
    }
    ctx.recordMatch(NAME, SAME_RHS);
    Expr first = c.alts().get(0).rhs();
    for (int i = 1; i < c.alts().size(); i++) {
      if (!c.alts().get(i).rhs().equals(first)) {
        return c;
      }
    }
    for (Alt a : c.alts()) {
      // Pre-sized from the binder count (see Note [B3 Opt Pass
      // Throughput]); empty sets still take the fast `isEmpty` exit.
      Set<String> armKeys = new HashSet<>((a.binders().size() * 2) + 1);
      for (Binder b : a.binders()) {
        armKeys.add(b.id().key());
      }
      if (!armKeys.isEmpty() && mentionsAny(first, armKeys)) {
        return c;
      }
    }
    CaseE collapsed = new CaseE(c.scrut(), c.binder(), c.altType(),
        List.of(new Alt("default", null, null, List.of(), first)));
    if (LoopBodyNormalizePass.orphansStoredFree(c, collapsed)) {
      return c;
    }
    ctx.recordRewrite(NAME, SAME_RHS);
    return collapsed;
  }

  /** True when {@code e} references {@code key} outside its shadowing binders. */
  private static boolean mentions(Expr e, String key) {
    // Single-key queries need no mutable set: `mentionsAny` only reads
    // `keys` (see Note [B3 Opt Pass Throughput]).
    return mentionsAny(e, Set.of(key));
  }

  /** True when {@code e} references any of {@code keys} outside shadowing binders. */
  private static boolean mentionsAny(Expr e, Set<String> keys) {
    Set<String> bound = new HashSet<>(8);
    return mentionsScoped(e, keys, bound);
  }

  private static boolean mentionsScoped(Expr e, Set<String> keys, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && keys.contains(a.fun().key())) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && keys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    } else if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && keys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && keys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    } else if (e instanceof LitE) {
      return false;
    } else if (e instanceof CaseE c) {
      if (mentionsScoped(c.scrut(), keys, bound)) {
        return true;
      }
      bound.add(c.binder().id().key());
      try {
        for (Alt a : c.alts()) {
          // Pre-sized from the binder count (see Note [B3 Opt Pass
          // Throughput]).
          List<String> added = new ArrayList<>(a.binders().size());
          for (Binder b : a.binders()) {
            if (bound.add(b.id().key())) {
              added.add(b.id().key());
            }
          }
          boolean hit = mentionsScoped(a.rhs(), keys, bound);
          bound.removeAll(added);
          if (hit) {
            return true;
          }
        }
        return false;
      } finally {
        bound.remove(c.binder().id().key());
      }
    } else if (e instanceof LetE l) {
      // Pre-sized from the group size: every added key is a group binder
      // (see Note [B3 Opt Pass Throughput]).
      List<String> added = new ArrayList<>(l.binds().size());
      if (l.rec()) {
        for (Bind b : l.binds()) {
          if (bound.add(b.binder().id().key())) {
            added.add(b.binder().id().key());
          }
        }
      }
      for (Bind b : l.binds()) {
        if (mentionsRhs(b.rhs(), keys, bound)) {
          bound.removeAll(added);
          return true;
        }
      }
      if (!l.rec()) {
        for (Bind b : l.binds()) {
          if (bound.add(b.binder().id().key())) {
            added.add(b.binder().id().key());
          }
        }
      }
      boolean hit = mentionsScoped(l.body(), keys, bound);
      bound.removeAll(added);
      return hit;
    } else if (e instanceof TickE t) {
      return mentionsScoped(t.body(), keys, bound);
    }
    return false;
  }

  private static boolean mentionsRhs(Rhs rhs, Set<String> keys, Set<String> bound) {
    if (rhs instanceof Closure c) {
      // Pre-sized from the formal count (see Note [B3 Opt Pass
      // Throughput]).
      List<String> added = new ArrayList<>(c.args().size());
      for (Binder a : c.args()) {
        if (bound.add(a.id().key())) {
          added.add(a.id().key());
        }
      }
      boolean hit = c.body() != null && mentionsScoped(c.body(), keys, bound);
      bound.removeAll(added);
      return hit;
    } else if (rhs instanceof ConRhs c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && keys.contains(v.id().key())) {
          return true;
        }
      }
    }
    return false;
  }
}
