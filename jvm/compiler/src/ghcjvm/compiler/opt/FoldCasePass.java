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
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * General case-expression folding ({@code "fold-case"}).
 *
 * <p>Three shape-only normalizations over {@link CaseE}, keyed only on
 * alternative kinds, literal equality, and expression shapes. No workload,
 * module, symbol, literal, or constant is recognized anywhere. See Note
 * [Fold case].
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
 * survives and its right-hand side never mentions the case binder, the
 * whole case is that right-hand side. A failing site (no matching
 * {@code lit} arm and no {@code default} arm) keeps its shape (fail
 * closed) rather than invent a stuck arm. Only arms that can never
 * match under any dispatch reading drop out: a repeated {@code lit}
 * arm on an already-seen literal, a repeated {@code data} arm on an
 * already-seen constructor, and a repeated {@code default} arm; arms
 * after the first {@code default} stay, because the backend tests
 * them before falling through. When every surviving arm carries a
 * structurally identical right-hand side that mentions none of its
 * own alternative binders, the dispatch itself is dead: one {@code
 * default} arm over the same scrutinee forces the same value and
 * computes the same result. Every arm-deleting rewrite additionally
 * fails closed when a surviving nested closure's stored capture list
 * names a binder key the rewrite deletes (see {@link
 * LoopBodyNormalizePass#orphansStoredFree}: stored lists can
 * over-approximate a dropped use, and the backend scope check
 * requires every stored free to resolve). All three rules only remove
 * arms or whole cases, so they never grow the program and never move
 * a binding across a scope: no capture is possible and no binder is
 * minted.
 */
public final class FoldCasePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "fold-case";

  /** Rule name for case-over-literal match statistics. */
  public static final String FOLD_LIT = "fold-case-lit";

  /** Rule name for unreachable-arm match statistics. */
  public static final String DEDUP_ARM = "fold-case-dedup";

  /** Rule name for identical-arm match statistics. */
  public static final String SAME_RHS = "fold-case-same-rhs";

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
      return foldCase(ctx, cur);
    } else if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean bindChanged = false;
      for (Bind b : l.binds()) {
        Bind nb = rewriteBind(ctx, b);
        binds.add(nb);
        bindChanged |= nb != b;
      }
      Expr body = rewriteExpr(ctx, l.body());
      if (!bindChanged && body == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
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
   * Try the three Note [Fold case] rules on one bottom-up case.
   * See Note [Fold case]: every rule only drops arms or whole cases.
   */
  private static Expr foldCase(OptCtx ctx, CaseE c) {
    // Rule 1: case over a manifest literal takes exactly one arm.
    if (c.scrut() instanceof LitE lit && "prim".equals(c.altType().t())) {
      ctx.recordMatch(NAME, FOLD_LIT);
      Expr folded = foldLitCase(c, lit.lit());
      if (folded != c) {
        ctx.recordRewrite(NAME, FOLD_LIT);
        return folded;
      }
    }
    // Rule 2: unreachable duplicate and post-default arms drop out.
    List<Alt> deduped = dedupArms(c);
    CaseE cur = c;
    if (deduped != null) {
      ctx.recordMatch(NAME, DEDUP_ARM);
      cur = new CaseE(c.scrut(), c.binder(), c.altType(), deduped);
      ctx.recordRewrite(NAME, DEDUP_ARM);
    }
    // Rule 3: identical right-hand sides collapse the dispatch.
    Expr same = collapseSameRhs(ctx, cur);
    if (same != cur) {
      return same;
    }
    return cur;
  }

  /**
   * Resolve a {@code prim} case over a manifest literal to its taken arm.
   * See Note [Fold case]: fail closed when no arm applies, and fail
   * closed when the dropped arms would orphan a surviving stored free.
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
    }
    Alt taken = hit != null ? hit : def;
    if (taken == null) {
      return c;
    }
    if (taken == def && taken.binders().isEmpty() && !mentions(taken.rhs(), c.binder().id().key())) {
      if (LoopBodyNormalizePass.orphansStoredFree(c, taken.rhs())) {
        return c;
      }
      return taken.rhs();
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
   * Drop arms that can never match: repeated {@code lit} arms on an
   * already-seen literal, repeated {@code data} arms on an already-seen
   * constructor, and repeated {@code default} arms. Arms after the first
   * {@code default} stay: the backend tests them before falling through
   * to the default, so they are live. Returns null when every arm
   * survives, or when dropping would orphan a surviving stored free.
   * See Note [Fold case].
   */
  private static List<Alt> dedupArms(CaseE c) {
    List<Alt> keep = new ArrayList<>();
    Set<Lit> seenLit = new HashSet<>();
    Set<String> seenCon = new HashSet<>();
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
      Set<String> armKeys = new HashSet<>();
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
    Set<String> one = new HashSet<>();
    one.add(key);
    return mentionsAny(e, one);
  }

  /** True when {@code e} references any of {@code keys} outside shadowing binders. */
  private static boolean mentionsAny(Expr e, Set<String> keys) {
    Set<String> bound = new HashSet<>();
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
          List<String> added = new ArrayList<>();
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
      List<String> added = new ArrayList<>();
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
      List<String> added = new ArrayList<>();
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
