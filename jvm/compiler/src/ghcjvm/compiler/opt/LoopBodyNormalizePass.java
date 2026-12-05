// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * General loop-body normalization ({@code "loop-body-normalize"}).
 *
 * <p>Two scope-safe structural normalizations, keyed only on binding
 * shapes and expression shapes. No workload, module, symbol, literal, or
 * constant is recognized anywhere. See Note [Loop body normalize].
 *
 * <p>Note [Loop body normalize]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A plain (non-escaping, non-recursive) {@code let} directly nested in
 * the body of another plain {@code let} with the same escaping marker
 * floats into a sibling single-bind nest when the binder keys are
 * disjoint, no inner right-hand side mentions an outer binder key, and
 * no stored capture list inside the inner group names an outer binder
 * key: the wire format allows exactly one bind per non-recursive let
 * (Reader V6.5), so no multi-bind group is ever built. Both groups
 * are lazy in the same order, every right-hand side keeps its scope
 * (inner right-hand sides never saw the outer binders as siblings, and
 * the disjointness gate keeps that true), and the body keeps the union
 * scope. Stored capture lists can over-approximate (an earlier pass
 * may drop a use without slimming the list), and {@code JstgVerify}
 * trusts them, so the merge fails closed on those too rather than
 * orphan a stored free. Transparent profiling ticks around the inner
 * group peel off and re-wrap the merged body in order: ticks bind
 * nothing and still evaluate exactly once. Join-point ({@code
 * no-escape}) and recursive groups never
 * merge (fail closed): their scoping and entry discipline differs. A
 * {@code case} over a directly nested plain {@code let} body floats the
 * case inside: {@code case (let bs in e) of { q -> b }} becomes {@code
 * let bs in case e of { q -> b }} when no outer-binder key collides
 * with the case binder, an alternative binder, or a name the
 * alternatives read. Ticks around the {@code let} scrutinee move with
 * it, so {@code case (tick t (let bs in e))} becomes {@code let bs in
 * case (tick t e)} with the same single tick evaluation. Allocation,
 * forcing, and order are unchanged (the
 * bindings are still allocated before the scrutinee runs, and the
 * alternatives still run after), while the scrutinee no longer hides
 * behind the bindings. Both rules only regroup existing bindings, so
 * they never grow the program, mint no binder, and repair no capture
 * list.
 */
public final class LoopBodyNormalizePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "loop-body-normalize";

  /** Rule name for let-flatten match statistics. */
  public static final String LET_FLATTEN = "let-flatten";

  /** Rule name for case-of-let match statistics. */
  public static final String CASE_OF_LET = "case-of-let";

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
    List<Item> items = new ArrayList<>();
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        boolean groupChanged = false;
        for (Bind b : g.binds()) {
          Bind nb = rewriteBind(c, b);
          binds.add(nb);
          groupChanged |= nb != b;
        }
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
        changed |= groupChanged;
      } else {
        items.add(item);
      }
    }
    // See Note [Identity-stable no-op passes] in JstgOpt.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private static Bind rewriteBind(OptCtx ctx, Bind b) {
    if (b.rhs() instanceof Closure cl) {
      if (cl.body() == null) {
        return b;
      }
      Expr body = rewriteExpr(ctx, cl.body());
      if (body == cl.body()) {
        return b;
      }
      return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
          cl.typeReps(), cl.deadEnd()));
    }
    return b;
  }

  private static Expr rewriteExpr(OptCtx ctx, Expr e) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut());
      List<Alt> alts = new ArrayList<>();
      boolean altChanged = false;
      for (Alt a : c.alts()) {
        Expr rhs = rewriteExpr(ctx, a.rhs());
        if (rhs != a.rhs()) {
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          altChanged = true;
        } else {
          alts.add(a);
        }
      }
      CaseE cur = (scrut != c.scrut() || altChanged)
          ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts))
          : c;
      return floatCaseOfLet(ctx, cur);
    } else if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean bindChanged = false;
      for (Bind b : l.binds()) {
        Bind nb = rewriteBind(ctx, b);
        binds.add(nb);
        bindChanged |= nb != b;
      }
      Expr body = rewriteExpr(ctx, l.body());
      LetE cur = (!bindChanged && body == l.body()) ? l
          : new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
      return flattenLet(ctx, cur);
    } else if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body());
      if (body == t.body()) {
        return t;
      }
      return new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Float a directly nested plain {@code let} into a sibling single-bind
   * nest under its plain parent. Transparent profiling ticks around the
   * inner group peel off and re-wrap the floated nest. See Note [Loop
   * body normalize]: join-point, recursive, mixed-marker,
   * key-colliding, and scope-dependent nests keep their shape, as do
   * groups that are not already single binds (Reader V6.5).
   */
  private static Expr flattenLet(OptCtx ctx, LetE outer) {
    List<String> ticks = new ArrayList<>();
    Expr innerBody = outer.body();
    while (innerBody instanceof TickE t) {
      ticks.add(t.tick());
      innerBody = t.body();
    }
    if (!(innerBody instanceof LetE inner)) {
      return outer;
    }
    ctx.recordMatch(NAME, LET_FLATTEN);
    if (outer.rec() || inner.rec() || outer.noEscape() || inner.noEscape()) {
      return outer;
    }
    Set<String> outerKeys = new HashSet<>();
    for (Bind b : outer.binds()) {
      outerKeys.add(b.binder().id().key());
    }
    Set<String> innerKeys = new HashSet<>();
    for (Bind b : inner.binds()) {
      if (!innerKeys.add(b.binder().id().key())) {
        return outer;
      }
    }
    for (String key : innerKeys) {
      if (outerKeys.contains(key)) {
        return outer;
      }
    }
    // See Note [Loop body normalize]: merged non-recursive siblings are
    // invisible to one another, so an inner right-hand side that reads
    // an outer binder keeps its nest.
    Set<String> scope = new HashSet<>();
    Set<String> innerRefs = new HashSet<>();
    for (Bind b : inner.binds()) {
      collectFreeRhs(b.rhs(), scope, innerRefs);
    }
    for (String key : innerRefs) {
      if (outerKeys.contains(key)) {
        return outer;
      }
    }
    // See Note [Loop body normalize]: stored capture lists can
    // over-approximate a dropped use, and JstgVerify trusts them, so an
    // inner stored free naming an outer binder also keeps its nest even
    // when no recomputed read mentions it.
    Set<String> storedRefs = new HashSet<>();
    for (Bind b : inner.binds()) {
      collectStoredFree(b.rhs(), storedRefs);
    }
    for (String key : storedRefs) {
      if (outerKeys.contains(key)) {
        return outer;
      }
    }
    // See Note [Loop body normalize]: the wire format (Reader V6.5)
    // allows exactly one bind per non-recursive let, so the merged group
    // is emitted as nested single-bind lets rather than one multi-bind
    // group. Each input group already carries exactly one bind (a valid
    // non-recursive input), and anything else keeps its nest.
    if (outer.binds().size() != 1 || inner.binds().size() != 1) {
      return outer;
    }
    ctx.recordRewrite(NAME, LET_FLATTEN);
    Expr out = new LetE(inner.noEscape(), false, inner.binds(), inner.body());
    out = new LetE(outer.noEscape(), false, outer.binds(), out);
    for (int i = ticks.size() - 1; i >= 0; i--) {
      out = new TickE(ticks.get(i), out);
    }
    return out;
  }

  /**
   * Float a {@code case} inside a directly nested plain {@code let} body.
   * Transparent profiling ticks around the {@code let} scrutinee move
   * with it and re-wrap the moved scrutinee. See Note [Loop body
   * normalize]: any collision between the moved bindings and the names
   * the case binds or reads keeps the shape.
   */
  private static Expr floatCaseOfLet(OptCtx ctx, CaseE c) {
    List<String> ticks = new ArrayList<>();
    Expr scrutBody = c.scrut();
    while (scrutBody instanceof TickE t) {
      ticks.add(t.tick());
      scrutBody = t.body();
    }
    if (!(scrutBody instanceof LetE l)) {
      return c;
    }
    ctx.recordMatch(NAME, CASE_OF_LET);
    if (l.rec() || l.noEscape()) {
      return c;
    }
    Set<String> letKeys = new HashSet<>();
    for (Bind b : l.binds()) {
      if (!letKeys.add(b.binder().id().key())) {
        return c;
      }
    }
    if (letKeys.contains(c.binder().id().key())) {
      return c;
    }
    Set<String> altBinderKeys = new HashSet<>();
    for (Alt a : c.alts()) {
      for (Binder b : a.binders()) {
        altBinderKeys.add(b.id().key());
      }
    }
    for (String key : letKeys) {
      if (altBinderKeys.contains(key)) {
        return c;
      }
    }
    Set<String> outerRefs = new HashSet<>();
    for (Alt a : c.alts()) {
      Set<String> bound = new HashSet<>();
      bound.add(c.binder().id().key());
      for (Binder b : a.binders()) {
        bound.add(b.id().key());
      }
      collectFree(a.rhs(), bound, outerRefs);
    }
    for (String key : outerRefs) {
      if (letKeys.contains(key)) {
        return c;
      }
    }
    ctx.recordRewrite(NAME, CASE_OF_LET);
    Expr movedScrut = l.body();
    for (int i = ticks.size() - 1; i >= 0; i--) {
      movedScrut = new TickE(ticks.get(i), movedScrut);
    }
    CaseE moved = new CaseE(movedScrut, c.binder(), c.altType(), c.alts());
    return new LetE(l.noEscape(), false, l.binds(), moved);
  }

  /** Collect keys referenced by {@code e} outside {@code bound}. */
  private static void collectFree(Expr e, Set<String> bound, Set<String> out) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof LitE) {
      // No references.
    } else if (e instanceof CaseE c) {
      collectFree(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        collectFree(a.rhs(), alt, out);
      }
    } else if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        collectFreeRhs(b.rhs(), rhsScope, out);
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      collectFree(l.body(), bodyScope, out);
    } else if (e instanceof TickE t) {
      collectFree(t.body(), bound, out);
    }
  }

  /**
   * Collect every stored capture-list key in a right-hand side subtree.
   * Stored lists can name binders nothing references anymore; merging
   * must fail closed on those exactly like on recomputed reads because
   * {@code JstgVerify} trusts them. Package-visible: arm-deleting
   * rewrites in sibling optimizer passes share this walker so every
   * orphan check sees the same capture lists.
   */
  static void collectStoredFree(Rhs rhs, Set<String> out) {
    if (rhs instanceof Closure c) {
      for (Ident id : c.free()) {
        if (id != null && id.key() != null) {
          out.add(id.key());
        }
      }
      if (c.body() != null) {
        collectStoredFreeExpr(c.body(), out);
      }
    }
  }

  static void collectStoredFreeExpr(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      collectStoredFreeExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectStoredFreeExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        collectStoredFree(b.rhs(), out);
      }
      collectStoredFreeExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectStoredFreeExpr(t.body(), out);
    }
  }

  /**
   * Collect every binder key bound anywhere in an expression subtree:
   * case binders, alternative binders, let binders, and closure formals.
   * Package-visible: shared with the arm-deleting rewrites in sibling
   * optimizer passes. See Note [Loop body normalize]: stored capture
   * lists can over-approximate, so a rewrite that deletes binders must
   * fail closed when a surviving stored free names a deleted key.
   */
  static void collectBinderKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      if (c.binder() != null) {
        out.add(c.binder().id().key());
      }
      collectBinderKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectBinderKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        collectBinderKeysRhs(b.rhs(), out);
      }
      collectBinderKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectBinderKeys(t.body(), out);
    }
  }

  /** Collect binder keys bound inside one right-hand side. */
  static void collectBinderKeysRhs(Rhs rhs, Set<String> out) {
    if (rhs instanceof Closure c) {
      for (Binder a : c.args()) {
        out.add(a.id().key());
      }
      if (c.body() != null) {
        collectBinderKeys(c.body(), out);
      }
    }
  }

  /**
   * True when replacing {@code original} with {@code surviving} would
   * orphan a stored capture: a nested closure in the surviving tree
   * names a binder key bound in the original tree but no longer bound
   * in the surviving tree. The backend scope check requires every
   * stored free to resolve, so arm-deleting rewrites (dropped case
   * arms, eliminated dispatches) must fail closed here. Conservative:
   * a key rebound outside the rewritten subtree still counts as lost,
   * which only skips the rewrite, never miscompiles.
   */
  static boolean orphansStoredFree(Expr original, Expr surviving) {
    Set<String> before = new HashSet<>();
    collectBinderKeys(original, before);
    Set<String> after = new HashSet<>();
    collectBinderKeys(surviving, after);
    before.removeAll(after);
    if (before.isEmpty()) {
      return false;
    }
    Set<String> live = new HashSet<>();
    collectStoredFreeExpr(surviving, live);
    live.retainAll(before);
    return !live.isEmpty();
  }

  private static void collectFreeRhs(Rhs rhs, Set<String> bound, Set<String> out) {
    if (rhs instanceof Closure c) {
      Set<String> inner = new HashSet<>(bound);
      for (Binder a : c.args()) {
        inner.add(a.id().key());
      }
      if (c.body() != null) {
        collectFree(c.body(), inner, out);
      }
    } else if (rhs instanceof ConRhs c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    }
  }
}
