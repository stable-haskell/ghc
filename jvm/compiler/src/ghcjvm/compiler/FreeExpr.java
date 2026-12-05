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
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Single-pass free-variable collection over {@link Expr}.
 *
 * <p>Semantics match the previous {@code Codegen} scope-copying traversal
 * exactly: a jump to a join point bound outside the expression uses that
 * join point's free variables, a call of a local known function its lifted
 * free variables, and one bound inside it ({code innerJoins}) adds nothing
 * because its definition is part of the expression. Membership is by
 * identity key; the output is a {@link LinkedHashSet} in encounter order
 * whose duplicates collapse by full record equality.
 *
 * <p>Traversal cost is the fix: instead of copying the bound/inner-join
 * sets at every {@code Case} and {@code Let} (quadratic allocation on
 * deeply nested O0 modules), each call owns two membership sets plus two
 * scope rollback logs. Binding a key appends to the log only when the key
 * is newly added, so leaving a scope truncates the log and restores the
 * outer membership including shadowed keys. There is no global or
 * memoized state: every call allocates fresh sets and returns a fresh
 * output set.
 */
final class FreeExpr {
  private FreeExpr() {}

  /**
   * Local variables {@code e} uses and does not bind, in encounter order.
   *
   * @param e the expression to walk
   * @param innerJoins join points bound inside {@code e} (never mutated)
   * @param joins join points in scope with their free variables
   * @param fns local known functions in scope with their lifted variables
   */
  static Set<Ident> collect(
      Expr e, Set<String> innerJoins, Map<String, Codegen.Join> joins, Map<String, Codegen.LocalFn> fns) {
    Walker w = new Walker(innerJoins, joins, fns);
    w.into(e);
    return w.out;
  }

  /** Per-call traversal state: two membership sets, two rollback logs, one output set. */
  private static final class Walker {
    private final Map<String, Codegen.Join> joins;
    private final Map<String, Codegen.LocalFn> fns;
    private final Set<String> bound = new HashSet<>();
    private final List<String> boundLog = new ArrayList<>();
    private final Set<String> inJoin;
    private final List<String> joinLog = new ArrayList<>();
    private final Set<Ident> out = new LinkedHashSet<>();

    private Walker(Set<String> innerJoins, Map<String, Codegen.Join> joins, Map<String, Codegen.LocalFn> fns) {
      this.inJoin = new HashSet<>(innerJoins);
      this.joins = joins;
      this.fns = fns;
    }

    private void into(Expr e) {
      switch (e) {
        case App app -> {
          Ident f = app.fun();
          if (f.isLocal()) {
            // B3: one key read for the three scope lookups below.
            String fk = f.key();
            Codegen.Join j = joins.get(fk);
            Codegen.LocalFn fn = fns.get(fk);
            if (inJoin.contains(fk)) {
              // defined inside: accounted for by its let
            } else if (j != null) {
              for (Ident v : j.free()) {
                use(v);
              }
            } else if (fn != null) {
              for (Ident v : fn.lifted()) {
                use(v);
              }
            } else {
              use(f);
            }
          }
          for (Arg a : app.args()) {
            argInto(a);
          }
        }
        case LitE l -> {}
        case ConE c -> {
          for (Arg a : c.args()) {
            argInto(a);
          }
        }
        case OpE op -> {
          for (Arg a : op.args()) {
            argInto(a);
          }
        }
        case CaseE c -> {
          into(c.scrut());
          int outer = boundLog.size();
          bind(bound, boundLog, c.binder().id().key());
          for (Alt a : c.alts()) {
            int mark = boundLog.size();
            for (Binder b : a.binders()) {
              bind(bound, boundLog, b.id().key());
            }
            into(a.rhs());
            rollback(bound, boundLog, mark);
          }
          rollback(bound, boundLog, outer);
        }
        case LetE let -> {
          int joinMark = joinLog.size();
          for (Bind b : let.binds()) {
            if (let.noEscape() || b.rhs() instanceof Closure) {
              bind(inJoin, joinLog, b.binder().id().key());
            }
          }
          if (let.rec() || let.noEscape()) {
            int mark = boundLog.size();
            for (Bind b : let.binds()) {
              bind(bound, boundLog, b.binder().id().key());
            }
            for (Bind b : let.binds()) {
              rhsInto(b);
            }
            into(let.body());
            rollback(bound, boundLog, mark);
          } else {
            for (Bind b : let.binds()) {
              rhsInto(b);
            }
            int mark = boundLog.size();
            for (Bind b : let.binds()) {
              bind(bound, boundLog, b.binder().id().key());
            }
            into(let.body());
            rollback(bound, boundLog, mark);
          }
          rollback(inJoin, joinLog, joinMark);
        }
        case TickE t -> into(t.body());
      }
    }

    private void rhsInto(Bind b) {
      switch (b.rhs()) {
        case Closure cl -> {
          int mark = boundLog.size();
          for (Binder a : cl.args()) {
            bind(bound, boundLog, a.id().key());
          }
          into(cl.body());
          rollback(bound, boundLog, mark);
        }
        case ConRhs con -> {
          for (Arg a : con.args()) {
            argInto(a);
          }
        }
      }
    }

    private void argInto(Arg a) {
      if (a instanceof VarArg va && va.id().isLocal()) {
        use(va.id());
      }
    }

    private void use(Ident v) {
      if (!bound.contains(v.key())) {
        out.add(v);
      }
    }

    /** Adds {@code key}; logs it only when newly added so rollback restores shadowed keys. */
    private static void bind(Set<String> set, List<String> log, String key) {
      if (set.add(key)) {
        log.add(key);
      }
    }

    /** Removes every key logged since {@code mark}, restoring the outer membership. */
    private static void rollback(Set<String> set, List<String> log, int mark) {
      while (log.size() > mark) {
        set.remove(log.remove(log.size() - 1));
      }
    }
  }
}
