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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General closure-environment slimming ({@code "closure-env-slim"}).
 *
 * <p>Drops dead entries from {@code Closure.free}: a captured variable that
 * is never referenced (unshadowed) anywhere in the closure body costs one
 * environment slot at every closure allocation plus one load at every entry
 * that threads the environment, yet contributes nothing to the result. The
 * NoFib slow workloads behind this slice ({@code scc}, {@code pretty},
 * {@code mandel2}, {@code eff/VSD}, {@code fulsom}, tight polymorphic loops
 * with boxed/unboxed mixes) all build deep nests of strict lets and local
 * workers whose environments accumulate captures that later rewrites
 * (inlining, case-of-case, dead-branch pruning) stop using; slimming them is
 * pure allocation/traffic removal with zero semantic content.
 *
 * <p>Rule ({@code slim-env}, fail closed): for each {@code Closure}, rewrite
 * nested closures bottom-up first, then keep exactly the {@code free} entries
 * whose key occurs as an unshadowed reference in the rewritten body. A
 * reference is an {@link App} function position, a {@link VarArg} in any
 * argument list, or a surviving nested {@code Closure.free} entry (nested
 * captures resolve through the outer environment, exactly as {@link
 * JstgVerify} rule 3 requires). Shadowing by the closure's own formals,
 * {@link CaseE} binders/alternative binders, and {@link LetE} binders is
 * respected with depth counting, so a key that is only mentioned under a
 * shadower is dead and a key used both under and outside a shadower is kept.
 * Over-capture is always legal per {@link JstgVerify} (no rule forbids extra
 * entries), so keeping a strict subset of the entries that still covers
 * every unshadowed reference preserves verification and semantics: the
 * dropped slots are never read.
 *
 * <p>Zero benchmark, module, symbol, literal, or constant recognition of any
 * kind: the rule is keyed only on binder keys and expression shapes. No
 * arity, update marker, strictness fact, or representation gates the
 * rewrite; recursive groups are handled by the same scope walk.
 *
 * <p>Dead-thunk elimination (see Note [Dead-thunk elimination]): in a
 * non-recursive group, a constructor-thunk bind referenced nowhere is
 * removed with its argument captures. Recursive groups stay conservative.
 *
 * <p>Note [Identity-stable no-op passes]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A pass that rewrites nothing returns its input document identically (see
 * {@code Note [Identity-stable no-op passes]} in {@link JstgOpt}). Every
 * rewrite helper below returns the input reference unless a nested rewrite
 * really changed something, so a dead-entry-free document costs one
 * discovery walk instead of a full rebuild.
 */
public final class ClosureEnvSlimPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "closure-env-slim";

  /** Rule name for match/rewrite statistics. */
  public static final String SLIM_ENV = "slim-env";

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
          Bind nb = slimBind(c, b);
          binds.add(nb);
          groupChanged |= nb != b;
        }
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
        changed |= groupChanged;
      } else {
        items.add(item);
      }
    }
    // See Note [Identity-stable no-op passes] above.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private Bind slimBind(OptCtx ctx, Bind b) {
    if (b.rhs() instanceof Closure cl) {
      Closure ncl = slimClosure(ctx, cl);
      if (ncl == cl) {
        return b;
      }
      return new Bind(b.binder(), ncl);
    }
    return b;
  }

  /**
   * Slim one closure bottom-up: nested closures first, then this
   * environment. Malformed closures (null body) are left identically rather
   * than crashing the pipeline; {@link JstgVerify} reports them.
   */
  private Closure slimClosure(OptCtx ctx, Closure cl) {
    if (cl.body() == null) {
      return cl;
    }
    Expr body = slimExpr(ctx, cl.body());
    if (cl.free().isEmpty()) {
      if (body == cl.body()) {
        return cl;
      }
      return new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
          cl.typeReps(), cl.deadEnd());
    }
    ctx.recordMatch(NAME, SLIM_ENV);
    Map<String, Integer> shadowed = new HashMap<>();
    for (Binder a : cl.args()) {
      scopeAdd(shadowed, a.id().key());
    }
    Set<String> used = new HashSet<>();
    collectUsed(body, shadowed, used);
    List<Ident> kept = new ArrayList<>();
    for (Ident f : cl.free()) {
      if (used.contains(f.key())) {
        kept.add(f);
      }
    }
    if (kept.size() == cl.free().size() && body == cl.body()) {
      return cl;
    }
    ctx.recordRewrite(NAME, SLIM_ENV);
    return new Closure(cl.update(), cl.ccs(), List.copyOf(kept), cl.args(), body,
        cl.typeReps(), cl.deadEnd());
  }

  /**
   * Bottom-up expression rewrite; returns the input reference when unchanged.
   *
   * <p>Note [Dead-thunk elimination]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A constructor-thunk ({@code ConRhs}) bind in a non-recursive group
   * whose binder is referenced nowhere — neither from the let body nor
   * from any sibling right-hand side — is dead: it is never entered, so
   * removing it (together with its argument captures) preserves laziness
   * and exception behavior exactly while shrinking the enclosing closure
   * environment (tight NoFib loops leave exactly this residue behind
   * inlining and case-of-case). The liveness set is deliberately
   * over-approximated: every mention anywhere, including from other dead
   * binds, counts as live, and a mention of a group key from a sibling
   * right-hand side (which in a non-recursive group can only resolve to
   * an outer binding) also counts as live. Recursive groups skip the
   * analysis entirely and stay conservative, and dead {@code Closure}
   * binds are kept (removing code is outside this pass's contract; only
   * their captures are slimmed). Because the dead bind is removed with
   * its references, the enclosing closure's used set genuinely shrinks
   * while every remaining reference still resolves, which is exactly what
   * {@link JstgVerify} rule 3 requires. Transitive dead chains are
   * handled by iterating to a fixpoint. Zero benchmark, module, symbol,
   * literal, or constant recognition: gates are purely structural.
   */
  private Expr slimLet(OptCtx ctx, LetE l) {
    List<Bind> binds = new ArrayList<>(l.binds().size());
    boolean nestedChanged = false;
    for (Bind b : l.binds()) {
      Bind nb = slimBind(ctx, b);
      nestedChanged |= (nb != b);
      binds.add(nb);
    }
    Expr body = slimExpr(ctx, l.body());
    boolean prunedAny = false;
    if (!l.rec()) {
      boolean dropped = true;
      while (dropped) {
        dropped = false;
        Set<String> mentions = new HashSet<>();
        Map<String, Integer> scope = new HashMap<>();
        for (Bind b : binds) {
          collectBindRhsRefs(b, scope, mentions);
        }
        collectUsed(body, scope, mentions);
        List<Bind> kept = new ArrayList<>(binds.size());
        for (Bind b : binds) {
          if (b.rhs() instanceof ConRhs && !mentions.contains(b.binder().id().key())) {
            dropped = true;
            prunedAny = true;
            continue;
          }
          kept.add(b);
        }
        binds = kept;
      }
      if (binds.isEmpty()) {
        return body;
      }
    }
    if (!nestedChanged && !prunedAny && body == l.body()) {
      return l;
    }
    return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
  }

  private Expr slimExpr(OptCtx ctx, Expr e) {
    if (e instanceof CaseE c) {
      Expr scrut = slimExpr(ctx, c.scrut());
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Expr rhs = slimExpr(ctx, a.rhs());
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (scrut == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      return slimLet(ctx, l);
    }
    if (e instanceof TickE t) {
      Expr inner = slimExpr(ctx, t.body());
      if (inner == t.body()) {
        return e;
      }
      return new TickE(t.tick(), inner);
    }
    return e;
  }

  /**
   * Collect every key referenced in {@code e} that is not shadowed by a
   * binder introduced inside the closure under analysis. Mirrors the
   * reference positions of {@code JstgVerify.collectRefs} (application
   * heads, variable arguments, nested capture lists) but records all
   * unshadowed references instead of only the uncaptured ones.
   */
  private void collectUsed(Expr e, Map<String, Integer> inner, Set<String> used) {
    if (e instanceof App a) {
      noteUsed(a.fun().key(), inner, used);
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id().key(), inner, used);
        }
      }
    } else if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id().key(), inner, used);
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id().key(), inner, used);
        }
      }
    } else if (e instanceof LitE) {
      // No variable references.
    } else if (e instanceof CaseE c) {
      collectUsed(c.scrut(), inner, used);
      scopeAdd(inner, c.binder().id().key());
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          scopeAdd(inner, b.id().key());
        }
        collectUsed(a.rhs(), inner, used);
        for (Binder b : a.binders()) {
          scopeRemove(inner, b.id().key());
        }
      }
      scopeRemove(inner, c.binder().id().key());
    } else if (e instanceof LetE l) {
      List<String> group = new ArrayList<>();
      for (Bind b : l.binds()) {
        group.add(b.binder().id().key());
      }
      for (Bind b : l.binds()) {
        collectBindRhsRefs(b, inner, used);
      }
      if (!l.rec()) {
        for (String k : group) {
          scopeAdd(inner, k);
        }
      }
      collectUsed(l.body(), inner, used);
      for (String k : group) {
        scopeRemove(inner, k);
      }
    } else if (e instanceof TickE t) {
      collectUsed(t.body(), inner, used);
    }
  }

  /**
   * Collect the outer references of one let-bound right-hand side into
   * {@code out}. For a {@code Closure} this is its declared capture list
   * plus every unshadowed reference in its body (formals scoped); for a
   * {@code ConRhs} thunk this is its variable arguments. The caller owns
   * the group scope: right-hand sides of a non-recursive group are walked
   * without the group keys in scope (a same-key mention there can only
   * resolve to an outer binding), exactly as the inline walk did before
   * See Note [Dead-thunk-capture pruning].
   */
  private void collectBindRhsRefs(Bind b, Map<String, Integer> inner, Set<String> out) {
    if (b.rhs() instanceof Closure c) {
      for (Binder a : c.args()) {
        scopeAdd(inner, a.id().key());
      }
      for (Ident f : c.free()) {
        noteUsed(f.key(), inner, out);
      }
      collectUsed(c.body(), inner, out);
      for (Binder a : c.args()) {
        scopeRemove(inner, a.id().key());
      }
    } else if (b.rhs() instanceof ConRhs cr) {
      for (Arg arg : cr.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id().key(), inner, out);
        }
      }
    }
  }

  private static void noteUsed(String key, Map<String, Integer> inner, Set<String> used) {
    if (!inner.containsKey(key)) {
      used.add(key);
    }
  }

  /** Depth-counted scope: shadowing the same key restores exactly. */
  private static void scopeAdd(Map<String, Integer> scope, String key) {
    scope.put(key, scope.getOrDefault(key, 0) + 1);
  }

  private static void scopeRemove(Map<String, Integer> scope, String key) {
    int n = scope.getOrDefault(key, 0);
    if (n <= 1) {
      scope.remove(key);
    } else {
      scope.put(key, n - 1);
    }
  }
}
