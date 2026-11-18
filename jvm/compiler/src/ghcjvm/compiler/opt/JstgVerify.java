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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28B: fast $O(N)$ structural and scoping verifier for {@link Doc}.
 *
 * <p>Rules (all validated against the real {@code .jstg.json} corpus):
 *
 * <ol>
 *   <li>Top-level {@code Bind}/{@code StringItem} {@code Ident.key()}
 *       uniqueness; {@code Binder}s and {@code Ident}s are non-null.</li>
 *   <li>Lexical scope soundness: every {@code Ident} in {@code VarArg},
 *       {@code App.fun()}, or {@code Closure.free()} position resolves to a
 *       top-level {@code Bind}/{@code StringItem}, a
 *       {@code Doc.externals()} entry, an enclosing {@code Closure.args()} /
 *       {@code Closure.free()}, an enclosing {@code LetE} binder (same-group
 *       siblings count for {@code rec} groups), or an enclosing
 *       {@code CaseE} binder / {@code Alt} binder.</li>
 *   <li>Heap capture soundness: every outer-local variable referenced
 *       inside a nested {@code LetE}-bound {@code Closure} body (anything
 *       that is not top-level, not external, and not declared inside the
 *       closure itself) is listed in {@code closure.free()}. Real frontend
 *       output lists join ({@code let-no-escape}) captures in
 *       {@code free} exactly like ordinary closures, so the rule applies
 *       uniformly.</li>
 *   <li>{@code LetE} binder uniqueness within a single {@code BindGroup};
 *       no duplicated keys inside one {@code Closure.args()} list or one
 *       {@code Alt.binders()} list.</li>
 * </ol>
 */
public final class JstgVerify {
  private JstgVerify() {}

  /** Verify {@code doc}; throws {@link JstgVerifyException} on violation. */
  public static void verify(Doc doc) {
    new Checker(doc).run();
  }

  private static final class Checker {
    private final Doc doc;
    private final Set<String> top = new HashSet<>();
    private final Set<String> ext = new HashSet<>();
    private final Deque<String> path = new ArrayDeque<>();

    Checker(Doc doc) {
      this.doc = doc;
    }

    void run() {
      if (doc == null) {
        throw new JstgVerifyException("<doc>", "document is null");
      }
      if (doc.bindings() == null) {
        throw new JstgVerifyException("<doc>", "bindings are null");
      }
      int i = 0;
      for (Item item : doc.bindings()) {
        path.addLast("bindings[" + i + "]");
        if (item instanceof BindGroup g) {
          int j = 0;
          for (Bind b : g.binds()) {
            path.addLast("bind[" + j + "]");
            requireBinder(b.binder());
            String key = b.binder().id().key();
            if (!top.add(key)) {
              fail("duplicate top-level binding for " + key);
            }
            path.removeLast();
            j++;
          }
        } else if (item instanceof StringItem s) {
          requireBinder(s.binder());
          String key = s.binder().id().key();
          if (!top.add(key)) {
            fail("duplicate top-level string item for " + key);
          }
        } else if (item == null) {
          fail("null binding item");
        } else {
          fail("unknown binding item " + item);
        }
        path.removeLast();
        i++;
      }
      if (doc.externals() != null) {
        ext.addAll(doc.externals().keySet());
      }
      i = 0;
      for (Item item : doc.bindings()) {
        path.addLast("bindings[" + i + "]");
        if (item instanceof BindGroup g) {
          checkTopGroup(g);
        }
        path.removeLast();
        i++;
      }
    }

    private boolean isTopOrExt(String key) {
      return top.contains(key) || ext.contains(key);
    }

    private void checkTopGroup(BindGroup g) {
      Set<String> gKeys = groupKeys(g);
      int j = 0;
      for (Bind b : g.binds()) {
        path.addLast("bind[" + j + "]#" + pretty(b.binder()));
        checkRhs(b.rhs(), Map.of(), gKeys, "top-level");
        path.removeLast();
        j++;
      }
    }

    private Set<String> groupKeys(BindGroup g) {
      Set<String> keys = new HashSet<>();
      for (Bind b : g.binds()) {
        keys.add(b.binder().id().key());
      }
      return keys;
    }

    /** Local scope for a closure RHS body: outer locals + free + args (top/ext checked separately). */
    private void checkRhs(Rhs rhs, Map<String, String> outer, Set<String> group, String where) {
      if (rhs instanceof Closure c) {
        path.addLast("closure");
        Map<String, String> scope = new HashMap<>(outer);
        Set<String> seenFree = new HashSet<>();
        for (Ident f : c.free()) {
          requireIdent(f, "free");
          String key = f.key();
          if (!f.isLocal()) {
            fail("non-local free variable " + key + " in " + where + " closure");
          }
          if (!seenFree.add(key)) {
            fail("duplicate free variable " + key + " in " + where + " closure");
          }
          if (!scope.containsKey(key) && (group == null || !group.contains(key))) {
            fail("free variable " + key + " of " + where + " closure is not bound");
          }
          scope.putIfAbsent(key, "free");
        }
        checkArgsUnique(c.args());
        for (Binder a : c.args()) {
          requireBinder(a);
          if (!a.id().isLocal()) {
            fail("non-local formal parameter " + a.id().key() + " in " + where + " closure");
          }
          scope.put(a.id().key(), "arg");
        }
        checkCapture(c, outer, group, where);
        if (c.body() == null) {
          fail("closure body is null");
        }
        path.addLast("body");
        checkExpr(c.body(), scope);
        path.removeLast();
        path.removeLast();
      } else if (rhs instanceof ConRhs c) {
        // Top-level group keys are already in top; only local LetRec ConRhs needs group keys.
        if (group == null || group.isEmpty() || "top-level".equals(where)) {
          checkConArgs(c.args(), outer);
        } else {
          Map<String, String> scope = new HashMap<>(outer);
          for (String k : group) {
            scope.putIfAbsent(k, "group");
          }
          checkConArgs(c.args(), scope);
        }
      } else if (rhs == null) {
        fail("null rhs in " + where + " binding");
      } else {
        fail("unknown rhs " + rhs + " in " + where + " binding");
      }
    }

    /**
     * Rule 3: every variable referenced inside the closure body that is
     * neither top-level, nor external, nor declared inside the closure
     * itself (args or a nested binder) must be listed in
     * {@code closure.free()}.
     */
    private void checkCapture(
        Closure c, Map<String, String> outer, Set<String> group, String where) {
      Set<String> free = new HashSet<>();
      for (Ident f : c.free()) {
        free.add(f.key());
      }
      Set<String> args = new HashSet<>();
      for (Binder a : c.args()) {
        args.add(a.id().key());
      }
      Map<String, Integer> inner = new HashMap<>();
      for (String a : args) {
        inner.put(a, 1);
      }
      Set<String> missing = new HashSet<>();
      collectRefs(c.body(), inner, free, missing);
      if (!missing.isEmpty()) {
        fail("uncaptured outer local " + missing.iterator().next()
            + " referenced in " + where + " closure body but missing from free="
            + free);
      }
    }

    /*
     * Walk {@code e}; {@code inner} accumulates keys declared inside the
     * closure under analysis. References that resolve to neither
     * {@code inner}, {@code free}, top-level, nor externals are outer
     * locals that must be captured.
     */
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

    private void collectRefs(
        Expr e, Map<String, Integer> inner, Set<String> free, Set<String> missing) {
      if (e instanceof App a) {
        noteRef(a.fun().key(), inner, free, missing);
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            noteRef(v.id().key(), inner, free, missing);
          }
        }
      } else if (e instanceof ConE c) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v) {
            noteRef(v.id().key(), inner, free, missing);
          }
        }
      } else if (e instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v) {
            noteRef(v.id().key(), inner, free, missing);
          }
        }
      } else if (e instanceof CaseE c) {
        collectRefs(c.scrut(), inner, free, missing);
        scopeAdd(inner, c.binder().id().key());
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            scopeAdd(inner, b.id().key());
          }
          collectRefs(a.rhs(), inner, free, missing);
          for (Binder b : a.binders()) {
            scopeRemove(inner, b.id().key());
          }
        }
        scopeRemove(inner, c.binder().id().key());
      } else if (e instanceof LetE l) {
        List<String> group = new java.util.ArrayList<>();
        for (Bind b : l.binds()) {
          group.add(b.binder().id().key());
        }
        if (l.rec()) {
          for (String k : group) {
            scopeAdd(inner, k);
          }
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            for (Binder a : c.args()) {
              scopeAdd(inner, a.id().key());
            }
            for (Ident f : c.free()) {
              noteRef(f.key(), inner, free, missing);
            }
            collectRefs(c.body(), inner, free, missing);
            for (Binder a : c.args()) {
              scopeRemove(inner, a.id().key());
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v) {
                noteRef(v.id().key(), inner, free, missing);
              }
            }
          }
        }
        if (!l.rec()) {
          for (String k : group) {
            scopeAdd(inner, k);
          }
        }
        collectRefs(l.body(), inner, free, missing);
        for (String k : group) {
          scopeRemove(inner, k);
        }
      } else if (e instanceof TickE t) {
        collectRefs(t.body(), inner, free, missing);
      }
    }

    private void noteRef(
        String key, Map<String, Integer> inner, Set<String> free, Set<String> missing) {
      if (inner.containsKey(key) || free.contains(key) || top.contains(key) || ext.contains(key)) {
        return;
      }
      missing.add(key);
    }

    private void checkExpr(Expr e, Map<String, String> scope) {
      if (e instanceof App a) {
        requireIdent(a.fun(), "app fun");
        needBound(a.fun().key(), scope, "application of " + a.fun().key());
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            requireIdent(v.id(), "var arg");
            needBound(v.id().key(), scope, "variable " + v.id().key());
          } else if (!(arg instanceof LitArg)) {
            fail("unknown arg " + arg);
          }
        }
      } else if (e instanceof ConE c) {
        requireIdent(c.con(), "con");
        checkConArgs(c.args(), scope);
      } else if (e instanceof OpE o) {
        checkConArgs(o.args(), scope);
      } else if (e instanceof LitE) {
        // No variable references.
      } else if (e instanceof CaseE c) {
        path.addLast("scrut");
        checkExpr(c.scrut(), scope);
        path.removeLast();
        Map<String, String> inner = new HashMap<>(scope);
        requireBinder(c.binder());
        inner.put(c.binder().id().key(), "case binder");
        int i = 0;
        for (Alt a : c.alts()) {
          path.addLast("alt[" + i + "]#" + a.c());
          Map<String, String> alt = new HashMap<>(inner);
          checkAltBindersUnique(a.binders());
          for (Binder b : a.binders()) {
            requireBinder(b);
            alt.put(b.id().key(), "alt binder");
          }
          path.addLast("rhs");
          checkExpr(a.rhs(), alt);
          path.removeLast();
          path.removeLast();
          i++;
        }
      } else if (e instanceof LetE l) {
        checkGroupUnique(l.binds());
        Map<String, String> with = new HashMap<>(scope);
        for (Bind b : l.binds()) {
          requireBinder(b.binder());
          with.putIfAbsent(b.binder().id().key(), "let");
        }
        Set<String> gKeys = l.rec() ? groupKeysOf(l.binds()) : null;
        int j = 0;
        for (Bind b : l.binds()) {
          path.addLast("letbind[" + j + "]#" + pretty(b.binder()));
          // Non-recursive bindings do not see themselves; recursive
          // group siblings are mutually visible (free entries and bodies
          // may name them; verified against the corpus).
          Map<String, String> rhsScope = l.rec() ? with : scope;
          checkRhs(b.rhs(), rhsScope, gKeys, "local");
          path.removeLast();
          j++;
        }
        path.addLast("body");
        checkExpr(l.body(), with);
        path.removeLast();
      } else if (e instanceof TickE t) {
        path.addLast("tick");
        checkExpr(t.body(), scope);
        path.removeLast();
      } else if (e == null) {
        fail("null expression");
      } else {
        fail("unknown expression " + e);
      }
    }

    private Set<String> groupKeysOf(List<Bind> binds) {
      Set<String> keys = new HashSet<>();
      for (Bind b : binds) {
        keys.add(b.binder().id().key());
      }
      return keys;
    }

    private void checkConArgs(List<Arg> args, Map<String, String> scope) {
      for (Arg arg : args) {
        if (arg instanceof VarArg v) {
          requireIdent(v.id(), "var arg");
          needBound(v.id().key(), scope, "variable " + v.id().key());
        } else if (!(arg instanceof LitArg)) {
          fail("unknown arg " + arg);
        }
      }
    }

    private void checkGroupUnique(List<Bind> binds) {
      Set<String> seen = new HashSet<>();
      for (Bind b : binds) {
        String key = b.binder().id().key();
        if (!seen.add(key)) {
          fail("duplicate binder " + key + " in one let group");
        }
      }
    }

    private void checkArgsUnique(List<Binder> args) {
      Set<String> seen = new HashSet<>();
      for (Binder b : args) {
        String key = b.id().key();
        if (!seen.add(key)) {
          fail("duplicate argument binder " + key);
        }
      }
    }

    private void checkAltBindersUnique(List<Binder> binders) {
      Set<String> seen = new HashSet<>();
      for (Binder b : binders) {
        String key = b.id().key();
        if (!seen.add(key)) {
          fail("duplicate alt binder " + key);
        }
      }
    }

    private void needBound(String key, Map<String, String> scope, String what) {
      if (!scope.containsKey(key) && !isTopOrExt(key)) {
        fail("unbound " + what);
      }
    }

    private void requireBinder(Binder b) {
      if (b == null) {
        fail("null binder");
      }
      requireIdent(b.id(), "binder");
    }

    private void requireIdent(Ident id, String what) {
      if (id == null) {
        fail("null " + what + " ident");
      }
      if (id.key() == null) {
        fail("null key for " + what + " ident");
      }
    }

    private String pretty(Binder b) {
      if (b == null || b.id() == null) {
        return "<null>";
      }
      return b.id().pretty();
    }

    private Void fail(String detail) {
      StringBuilder sb = new StringBuilder();
      for (String seg : path) {
        if (sb.length() > 0) {
          sb.append('/');
        }
        sb.append(seg);
      }
      throw new JstgVerifyException(sb.toString(), detail);
    }
  }
}
