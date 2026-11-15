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
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28B seed pass ({@code "peephole-licm"}): sound post-STG
 * {@code Doc -> Doc} simplifications.
 *
 * <ol>
 *   <li><b>Known-constructor {@code CaseE} folding.</b> When a
 *       {@code case} scrutinizes a variable bound in scope to a manifest
 *       {@code ConRhs} (top-level or local {@code LetE}) or an inline
 *       {@code ConE}, and a matching {@code data} alternative (or
 *       {@code DEFAULT} when no {@code data} alternative matches) exists,
 *       the case rewrites to the chosen arm with the constructor arguments
 *       substituted for the alternative binders. Only {@code alg}
 *       alternatives whose {@code con} equals the scrutinee constructor
 *       fold; every other {@code AltType} shape is left alone.</li>
 *   <li><b>Dead unused local {@code LetE} pruning.</b> A local
 *       {@code nonrec} {@code ConRhs} binding, or a {@code rec} /
 *       {@code nonrec} {@code Closure} binding, whose binder is referenced
 *       nowhere in the {@code LetE} body (nor in sibling {@code rec} right
 *       hand sides) is removed. Bindings are constructor allocations or
 *       closures (pure allocation); forced {@code OpE} / {@code CaseE}
 *       expressions are never removed by this rule.</li>
 * </ol>
 */
public final class PeepholeLicmPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "peephole-licm";

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    Map<String, ConInfo> top = new HashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof ConRhs c) {
            top.put(b.binder().id().key(), new ConInfo(c.con(), c.args()));
          }
        }
      }
    }
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          binds.add(rewriteTopBind(ctx, b, top));
        }
        items.add(new BindGroup(g.rec(), List.copyOf(binds)));
      } else {
        items.add(item);
      }
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private record ConInfo(Ident con, List<Arg> args) {}

  private Bind rewriteTopBind(OptCtx ctx, Bind b, Map<String, ConInfo> top) {
    if (b.rhs() instanceof Closure c) {
      Expr body = rewriteExpr(ctx, c.body(), top);
      if (body != c.body()) {
        Closure nc = new Closure(c.update(), c.ccs(), c.free(), c.args(), body,
            c.typeReps(), c.deadEnd());
        return new Bind(b.binder(), nc);
      }
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, ConInfo> env) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), env);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = rewriteExpr(ctx, a.rhs(), envForAlt(env, c, scrut));
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      CaseE rebuilt = changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
      Expr folded = tryFoldCase(ctx, rebuilt, env);
      if (folded == null) {
        return rebuilt;
      }
      // Cascading folds: one fold can expose another (e.g. a used case
      // binder rewritten back to the scrutinee variable). Each iteration
      // removes a case node, so this terminates; the cap is a backstop.
      for (int i = 0; i < 8 && folded instanceof CaseE fc; i++) {
        Expr again = tryFoldCase(ctx, fc, env);
        if (again == null) {
          break;
        }
        folded = again;
      }
      return folded;
    }
    if (e instanceof LetE l) {
      Map<String, ConInfo> inner = new HashMap<>(env);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof ConRhs c) {
          inner.put(b.binder().id().key(), new ConInfo(c.con(), c.args()));
        }
      }
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        binds.add(rewriteBind(ctx, b, inner));
      }
      Expr body = rewriteExpr(ctx, l.body(), inner);
      List<Bind> pruned = pruneDead(ctx, binds, body, l.rec());
      if (pruned.size() != binds.size() || body != l.body() || bindsChanged(binds, l.binds())) {
        if (pruned.isEmpty()) {
          return body;
        }
        return new LetE(l.noEscape(), l.rec(), List.copyOf(pruned), body);
      }
      return l;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), env);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Inside the alternatives of a case over a known constructor, the case
   * binder itself names that constructor value.
   */
  private Map<String, ConInfo> envForAlt(Map<String, ConInfo> env, CaseE c, Expr scrut) {
    ConInfo known = resolveCon(scrut, env);
    if (known == null || !"alg".equals(c.altType().t())) {
      return env;
    }
    Map<String, ConInfo> inner = new HashMap<>(env);
    inner.put(c.binder().id().key(), known);
    return inner;
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, Map<String, ConInfo> env) {
    if (b.rhs() instanceof Closure c) {
      Expr body = rewriteExpr(ctx, c.body(), envWithout(env, c));
      if (body != c.body()) {
        return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
            c.args(), body, c.typeReps(), c.deadEnd()));
      }
    }
    return b;
  }

  private Map<String, ConInfo> envWithout(Map<String, ConInfo> env, Closure c) {
    Map<String, ConInfo> inner = new HashMap<>(env);
    for (Binder a : c.args()) {
      inner.remove(a.id().key());
    }
    return inner;
  }

  private boolean bindsChanged(List<Bind> a, List<Bind> b) {
    if (a.size() != b.size()) {
      return true;
    }
    for (int i = 0; i < a.size(); i++) {
      if (a.get(i) != b.get(i)) {
        return true;
      }
    }
    return false;
  }

  /** Resolve a scrutinee to a manifest constructor value, if possible. */
  private ConInfo resolveCon(Expr scrut, Map<String, ConInfo> env) {
    if (scrut instanceof ConE c) {
      return new ConInfo(c.con(), c.args());
    }
    if (scrut instanceof App a && a.args().isEmpty()) {
      return env.get(a.fun().key());
    }
    return null;
  }

  /**
   * Fold a case over a known constructor. Returns the replacement
   * expression, or null when no fold applies.
   */
  private Expr tryFoldCase(OptCtx ctx, CaseE c, Map<String, ConInfo> env) {
    if (!"alg".equals(c.altType().t())) {
      return null;
    }
    ConInfo known = resolveCon(c.scrut(), env);
    if (known == null) {
      return null;
    }
    ctx.recordMatch(NAME, "case-con-fold");
    Alt hit = null;
    Alt dflt = null;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null && a.con().key().equals(known.con().key())) {
        if (a.binders().size() == known.args().size()) {
          hit = a;
          break;
        }
      } else if ("default".equals(a.c()) && dflt == null) {
        dflt = a;
      }
    }
    // A manifest constructor value takes its matching data arm, or
    // DEFAULT when no data arm names it (a missing DEFAULT with no
    // match cannot fire on this value, so there is nothing to fold to).
    Alt chosen = hit != null ? hit : dflt;
    if (chosen == null) {
      return null;
    }
    Map<String, Arg> sub = new HashMap<>();
    if (hit != null) {
      for (int i = 0; i < chosen.binders().size(); i++) {
        sub.put(chosen.binders().get(i).id().key(), known.args().get(i));
      }
    }
    Expr rhs = Substitution.apply(sub, chosen.rhs());
    if (rhs == null) {
      return null;
    }
    String binderKey = c.binder().id().key();
    if (occursFree(rhs, binderKey, new HashSet<>())) {
      if (c.scrut() instanceof App s && s.args().isEmpty()) {
        Expr again = Substitution.apply(Map.of(binderKey, new VarArg(s.fun())), rhs);
        if (again == null) {
          return null;
        }
        rhs = again;
      } else if (c.scrut() instanceof ConE) {
        rhs = new LetE(false, false,
            List.of(new Bind(c.binder(), new ConRhs("none", known.con(), known.args(), List.of()))),
            rhs);
      } else {
        return null;
      }
    }
    ctx.recordRewrite(NAME, "case-con-fold");
    return rhs;
  }

  /** Drop unused local bindings; returns the surviving binds. */
  private List<Bind> pruneDead(OptCtx ctx, List<Bind> binds, Expr body, boolean rec) {
    // Recursive groups (any size, including a single self-recursive
    // binding) are pruned member-wise against the body plus every sibling
    // right hand side, so a self-loop with no body use is never dropped.
    // A non-recursive single binding cannot name itself, so the body
    // suffices there.
    Set<String> refs = new HashSet<>();
    collectRefs(body, refs);
    if (rec) {
      for (Bind b : binds) {
        if (b.rhs() instanceof Closure c) {
          collectRefs(c.body(), refs);
        } else if (b.rhs() instanceof ConRhs cr) {
          collectArgRefs(cr.args(), refs);
        }
      }
    }
    List<Bind> kept = new ArrayList<>();
    for (Bind b : binds) {
      if (refs.contains(b.binder().id().key())) {
        kept.add(b);
      } else {
        ctx.recordMatch(NAME, "dead-let");
        ctx.recordRewrite(NAME, "dead-let");
      }
    }
    return kept;
  }

  private void collectRefs(Expr e, Set<String> refs) {
    if (e instanceof App a) {
      refs.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          refs.add(v.id().key());
        }
      }
    } else if (e instanceof ConE c) {
      collectArgRefs(c.args(), refs);
    } else if (e instanceof OpE o) {
      collectArgRefs(o.args(), refs);
    } else if (e instanceof CaseE c) {
      collectRefs(c.scrut(), refs);
      for (Alt a : c.alts()) {
        collectRefs(a.rhs(), refs);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          for (Ident f : c.free()) {
            refs.add(f.key());
          }
          collectRefs(c.body(), refs);
        } else if (b.rhs() instanceof ConRhs cr) {
          collectArgRefs(cr.args(), refs);
        }
      }
      collectRefs(l.body(), refs);
    } else if (e instanceof TickE t) {
      collectRefs(t.body(), refs);
    }
  }

  private void collectArgRefs(List<Arg> args, Set<String> refs) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        refs.add(v.id().key());
      }
    }
  }

  /** True when {@code key} occurs free in {@code e} (scope-aware). */
  static boolean occursFree(Expr e, String key, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof ConE c) {
      return argsFree(c.args(), key, bound);
    }
    if (e instanceof OpE o) {
      return argsFree(o.args(), key, bound);
    }
    if (e instanceof CaseE c) {
      if (occursFree(c.scrut(), key, bound)) {
        return true;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (occursFree(a.rhs(), key, alt)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          for (Ident f : c.free()) {
            if (!inner.contains(f.key()) && f.key().equals(key)) {
              return true;
            }
          }
          if (occursFree(c.body(), key, inner)) {
            return true;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsFree(cr.args(), key, rhsScope)) {
            return true;
          }
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      return occursFree(l.body(), key, body);
    }
    if (e instanceof TickE t) {
      return occursFree(t.body(), key, bound);
    }
    return false;
  }

  private static boolean argsFree(List<Arg> args, String key, Set<String> bound) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !bound.contains(v.id().key())
          && v.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }
}
