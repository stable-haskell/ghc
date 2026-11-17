// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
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
 * Wave 28B: capture-avoiding substitution of {@link VarArg} keys by
 * {@link Arg}s, shared by the {@code opt} passes.
 *
 * <p>{@link #apply} returns the rewritten expression, or null when the
 * substitution cannot be performed soundly (a replacement variable would
 * be captured, or a non-variable replacement is required in function
 * position). Callers fail closed on null by leaving the site unrewritten.
 */
final class Substitution {
  private Substitution() {}

  /** Substitute every free occurrence of each key in {@code sub}. */
  static Expr apply(Map<String, Arg> sub, Expr e) {
    if (sub == null || sub.isEmpty() || e == null) {
      return e;
    }
    Set<String> replFree = new HashSet<>();
    for (Arg a : sub.values()) {
      if (a instanceof VarArg v) {
        replFree.add(v.id().key());
      }
    }
    Set<String> bound = new HashSet<>();
    collectBound(e, bound);
    for (String k : replFree) {
      if (bound.contains(k)) {
        return null;
      }
    }
    return subst(e, sub, new HashSet<>());
  }

  private static void collectBound(Expr e, Set<String> bound) {
    if (e instanceof CaseE c) {
      bound.add(c.binder().id().key());
      collectBound(c.scrut(), bound);
      for (Alt a : c.alts()) {
        for (var b : a.binders()) {
          bound.add(b.id().key());
        }
        collectBound(a.rhs(), bound);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        bound.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (var a : c.args()) {
            bound.add(a.id().key());
          }
          collectBound(c.body(), bound);
        }
      }
      collectBound(l.body(), bound);
    } else if (e instanceof TickE t) {
      collectBound(t.body(), bound);
    }
  }

  private static Expr subst(Expr e, Map<String, Arg> sub, Set<String> shadowed) {
    if (e instanceof App a) {
      Ident fun = a.fun();
      List<Arg> args = new ArrayList<>();
      if (!shadowed.contains(fun.key()) && sub.containsKey(fun.key())) {
        Arg r = sub.get(fun.key());
        if (!(r instanceof VarArg v)) {
          return null;
        }
        fun = v.id();
      }
      for (Arg arg : a.args()) {
        Arg s = substArg(arg, sub, shadowed);
        if (s == null) {
          return null;
        }
        args.add(s);
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : c.args()) {
        Arg s = substArg(arg, sub, shadowed);
        if (s == null) {
          return null;
        }
        args.add(s);
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : o.args()) {
        Arg s = substArg(arg, sub, shadowed);
        if (s == null) {
          return null;
        }
        args.add(s);
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = subst(c.scrut(), sub, shadowed);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (var b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = subst(a.rhs(), sub, alt);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        Rhs rhs = substRhs(b.rhs(), sub, rhsScope);
        if (rhs == null) {
          return null;
        }
        binds.add(new Bind(b.binder(), rhs));
      }
      Set<String> body = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      Expr be = subst(l.body(), sub, body);
      if (be == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = subst(t.body(), sub, shadowed);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return e;
  }

  private static Rhs substRhs(Rhs rhs, Map<String, Arg> sub, Set<String> shadowed) {
    if (rhs instanceof Closure c) {
      List<Ident> free = new ArrayList<>();
      Set<String> seenFree = new HashSet<>();
      for (Ident f : c.free()) {
        Ident keep;
        if (!shadowed.contains(f.key()) && sub.containsKey(f.key())) {
          Arg r = sub.get(f.key());
          if (r instanceof LitArg) {
            keep = null;
          } else if (r instanceof VarArg v) {
            // Top-level/external bindings resolve via module scope and are
            // forbidden in closure.free() by Admission.funValueCapacity.
            keep = v.id().isLocal() ? v.id() : null;
          } else {
            return null;
          }
        } else {
          keep = f;
        }
        if (keep != null && seenFree.add(keep.key())) {
          free.add(keep);
        }
      }
      Set<String> inner = new HashSet<>(shadowed);
      for (var a : c.args()) {
        inner.add(a.id().key());
      }
      Expr body = subst(c.body(), sub, inner);
      if (body == null) {
        return null;
      }
      return new Closure(c.update(), c.ccs(), List.copyOf(free), c.args(), body,
          c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs c) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : c.args()) {
        Arg s = substArg(arg, sub, shadowed);
        if (s == null) {
          return null;
        }
        args.add(s);
      }
      return new ConRhs(c.ccs(), c.con(), List.copyOf(args), c.ticks());
    }
    return rhs;
  }

  private static Arg substArg(Arg arg, Map<String, Arg> sub, Set<String> shadowed) {
    if (arg instanceof VarArg v) {
      if (!shadowed.contains(v.id().key()) && sub.containsKey(v.id().key())) {
        return sub.get(v.id().key());
      }
      return arg;
    }
    if (arg instanceof LitArg) {
      return arg;
    }
    return null;
  }
}
