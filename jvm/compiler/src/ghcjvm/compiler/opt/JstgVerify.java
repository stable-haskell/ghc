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
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayDeque;
import java.util.ArrayList;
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
 *   <li>Case-shape and operation soundness: every {@code CaseE} carries a
 *       known {@code AltType} ({@code poly}, {@code multi}, {@code alg},
 *       or {@code prim}), every {@code Alt} kind is {@code default}, {@code
 *       data} (with its constructor), or {@code lit} (with its literal),
 *       and every {@code OpE} carries a non-null {@code Op} descriptor.
 *       This mirrors the {@link ghcjvm.compiler.Reader} V6.3/V6.4 refusal
 *       rules, so the lint gate attributes malformed shapes to the exact
 *       offending pass instead of letting them die unlocated in {@link
 *       ghcjvm.compiler.Writer} or code generation. A type-constructor-less
 *       {@code alg} case is deliberately still accepted here: real
 *       test-only documents case directly on constructors without naming a
 *       tycon, and only the JSON wire format (guarded by {@link
 *       ghcjvm.compiler.Reader}/{@link ghcjvm.compiler.Writer} themselves)
 *       requires it.</li>
 * </ol>
 *
 * <p>Note [Copy-free verifier scopes]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The happy path allocates no per-node scope copies: one {@code CaseE}
 * shares a single working map across its alternatives (binder keys are
 * added before the right-hand side and removed after; an alternative
 * shadowing an enclosing key, which the old per-alternative copy
 * described, falls back to a private copy for that alternative only),
 * and one {@code LetE} checks its right-hand sides against the incoming
 * scope before augmenting it in place for the body (recursive groups
 * augment first, matching the old {@code with} map's
 * {@code putIfAbsent} contents key for key) and removes exactly the
 * added keys afterwards. The working map is always method-local (every
 * scope reaching {@code checkExpr} derives from a {@code checkRhs}
 * copy), so in-place add/remove never leaks into a caller's scope and
 * every accept/refuse decision agrees with the old copying walk.
 *
 * <p>Note [Cold verifier diagnostics]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Failure text is built only on the failing path: the per-{@code App}
 * and per-{@code VarArg} bound probes call kind-tagged gates ({@code
 * needVarBound}/{@code needFunBound}) whose message builders ({@code
 * coldUnboundVar}/{@code coldUnboundFun}) run solely when the probe
 * fails, instead of concatenating the description string at every
 * visited node. The builders are {@code static} cold methods, so the
 * hot walk methods stay small enough to share the C2 inline budget
 * with the traversal itself while every refusal text stays
 * byte-identical.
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
          for (Bind b : groupBinds(g)) {
            path.addLast("bind[" + j + "]");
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
      // One validation walk per group: the old shape walked the binds
      // twice (once for keys, once for bodies).
      List<Bind> binds = groupBinds(g);
      Set<String> gKeys = new HashSet<>();
      for (Bind b : binds) {
        gKeys.add(b.binder().id().key());
      }
      int j = 0;
      for (Bind b : binds) {
        path.addLast("bind[" + j + "]#" + pretty(b.binder()));
        checkRhs(b.rhs(), Map.of(), gKeys, "top-level");
        path.removeLast();
        j++;
      }
    }

    /** Bindings of one group, failing closed on nulls (never an NPE). */
    private List<Bind> groupBinds(BindGroup g) {
      if (g.binds() == null) {
        fail("null bind group");
      }
      for (Bind b : g.binds()) {
        if (b == null) {
          fail("null binding");
        }
        requireBinder(b.binder());
      }
      return g.binds();
    }

    /** Local scope for a closure RHS body: outer locals + free + args (top/ext checked separately). */
    private void checkRhs(Rhs rhs, Map<String, String> outer, Set<String> group, String where) {
      if (rhs instanceof Closure c) {
        path.addLast("closure");
        Map<String, String> scope = new HashMap<>(outer);
        Set<String> seenFree = new HashSet<>();
        if (c.free() == null) {
          fail("null closure free list in " + where + " closure");
        }
        if (c.args() == null) {
          fail("null closure formals in " + where + " closure");
        }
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
      Map<String, Integer> inner = new HashMap<>();
      for (Binder a : c.args()) {
        inner.put(a.id().key(), 1);
      }
      // Fail fast on the first uncaptured reference: the old shape
      // accumulated every uncaptured key into a set only to report one
      // of them, paying a set insert per walk plus the set itself on
      // every closure.
      collectRefs(c.body(), inner, free, where);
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
        Expr e, Map<String, Integer> inner, Set<String> free, String where) {
      if (e instanceof App a) {
        if (a.fun() == null || a.fun().key() == null) {
          fail("null application function");
        }
        if (a.args() == null) {
          fail("null argument list in application of " + a.fun().key());
        }
        noteRef(a.fun().key(), inner, free, where);
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            noteRef(v.id().key(), inner, free, where);
          }
        }
      } else if (e instanceof ConE c) {
        if (c.args() == null) {
          fail("null argument list");
        }
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v) {
            noteRef(v.id().key(), inner, free, where);
          }
        }
      } else if (e instanceof OpE o) {
        if (o.args() == null) {
          fail("null argument list");
        }
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v) {
            noteRef(v.id().key(), inner, free, where);
          }
        }
      } else if (e instanceof CaseE c) {
        collectRefs(c.scrut(), inner, free, where);
        if (c.binder() == null || c.binder().id() == null
            || c.binder().id().key() == null) {
          fail("null case binder");
        }
        if (c.alts() == null) {
          fail("null alternatives");
        }
        scopeAdd(inner, c.binder().id().key());
        for (Alt a : c.alts()) {
          if (a == null) {
            fail("null alternative");
          }
          if (a.binders() == null) {
            fail("null alt binders");
          }
          for (Binder b : a.binders()) {
            if (b == null || b.id() == null || b.id().key() == null) {
              fail("null alt binder");
            }
            scopeAdd(inner, b.id().key());
          }
          collectRefs(a.rhs(), inner, free, where);
          for (Binder b : a.binders()) {
            scopeRemove(inner, b.id().key());
          }
        }
        scopeRemove(inner, c.binder().id().key());
      } else if (e instanceof LetE l) {
        if (l.binds() == null) {
          fail("null let bindings");
        }
        List<String> group = new java.util.ArrayList<>();
        for (Bind b : l.binds()) {
          if (b == null || b.binder() == null || b.binder().id() == null
              || b.binder().id().key() == null) {
            fail("null let binder");
          }
          group.add(b.binder().id().key());
        }
        if (l.rec()) {
          for (String k : group) {
            scopeAdd(inner, k);
          }
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            if (c.args() == null) {
              fail("null closure formals");
            }
            if (c.free() == null) {
              fail("null closure free list");
            }
            for (Binder a : c.args()) {
              if (a == null || a.id() == null || a.id().key() == null) {
                fail("null closure formal");
              }
              scopeAdd(inner, a.id().key());
            }
            for (Ident f : c.free()) {
              if (f == null || f.key() == null) {
                fail("null closure free variable");
              }
              noteRef(f.key(), inner, free, where);
            }
            collectRefs(c.body(), inner, free, where);
            for (Binder a : c.args()) {
              scopeRemove(inner, a.id().key());
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            if (cr.args() == null) {
              fail("null argument list");
            }
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v) {
                noteRef(v.id().key(), inner, free, where);
              }
            }
          }
        }
        if (!l.rec()) {
          for (String k : group) {
            scopeAdd(inner, k);
          }
        }
        collectRefs(l.body(), inner, free, where);
        for (String k : group) {
          scopeRemove(inner, k);
        }
      } else if (e instanceof TickE t) {
        collectRefs(t.body(), inner, free, where);
      }
    }

    private void noteRef(
        String key, Map<String, Integer> inner, Set<String> free, String where) {
      if (inner.containsKey(key) || free.contains(key) || top.contains(key) || ext.contains(key)) {
        return;
      }
      // See Note [Cold verifier diagnostics]: the message concatenates
      // only on this failing path; the text matches the old report
      // exactly.
      fail("uncaptured outer local " + key
          + " referenced in " + where + " closure body but missing from free="
          + free);
    }

    private void checkExpr(Expr e, Map<String, String> scope) {
      if (e instanceof App a) {
        requireIdent(a.fun(), "app fun");
        // See Note [Cold verifier diagnostics]: no description string is
        // built on the happy path.
        needFunBound(a.fun().key(), scope);
        if (a.args() == null) {
          fail("null argument list in application of " + a.fun().key());
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            requireIdent(v.id(), "var arg");
            needVarBound(v.id().key(), scope);
          } else if (!(arg instanceof LitArg)) {
            fail("unknown arg " + arg);
          }
        }
      } else if (e instanceof ConE c) {
        requireIdent(c.con(), "con");
        checkConArgs(c.args(), scope);
      } else if (e instanceof OpE o) {
        checkOp(o.op());
        checkConArgs(o.args(), scope);
      } else if (e instanceof LitE) {
        // No variable references.
      } else if (e instanceof CaseE c) {
        checkAltType(c.altType());
        if (c.alts() == null) {
          fail("null alternatives");
        }
        path.addLast("scrut");
        checkExpr(c.scrut(), scope);
        path.removeLast();
        // See Note [Copy-free verifier scopes]: one working map per
        // case; alternative binders are added for the right-hand side
        // and removed after. Only a shadowing alternative (a binder key
        // already in scope, which the old per-alternative copy described)
        // pays for a private copy.
        Map<String, String> inner = new HashMap<>(scope);
        requireBinder(c.binder());
        inner.put(c.binder().id().key(), "case binder");
        int i = 0;
        for (Alt a : c.alts()) {
          checkAlt(a);
          path.addLast("alt[" + i + "]#" + a.c());
          checkAltBindersUnique(a.binders());
          boolean shadows = false;
          for (Binder b : a.binders()) {
            requireBinder(b);
            if (inner.containsKey(b.id().key())) {
              shadows = true;
              break;
            }
          }
          if (shadows) {
            Map<String, String> alt = new HashMap<>(inner);
            for (Binder b : a.binders()) {
              alt.put(b.id().key(), "alt binder");
            }
            path.addLast("rhs");
            checkExpr(a.rhs(), alt);
            path.removeLast();
          } else {
            for (Binder b : a.binders()) {
              inner.put(b.id().key(), "alt binder");
            }
            path.addLast("rhs");
            checkExpr(a.rhs(), inner);
            path.removeLast();
            for (Binder b : a.binders()) {
              inner.remove(b.id().key());
            }
          }
          path.removeLast();
          i++;
        }
      } else if (e instanceof LetE l) {
        if (l.binds() == null) {
          fail("null let bindings");
        }
        checkGroupUnique(l.binds());
        // See Note [Copy-free verifier scopes]: no whole-scope copy.
        // Non-recursive right-hand sides see the incoming scope;
        // recursive groups augment the scope first (putIfAbsent contents,
        // exactly the old with map); the body always sees the augmented
        // scope. Exactly the added keys are removed afterwards.
        Set<String> gKeys = l.rec() ? groupKeysOf(l.binds()) : null;
        if (!l.rec()) {
          // Binder validation precedes right-hand-side checks, exactly
          // as the old scope-copy prologue did.
          for (Bind b : l.binds()) {
            requireBinder(b.binder());
          }
          int j = 0;
          for (Bind b : l.binds()) {
            path.addLast("letbind[" + j + "]#" + pretty(b.binder()));
            checkRhs(b.rhs(), scope, gKeys, "local");
            path.removeLast();
            j++;
          }
        }
        List<String> added = new ArrayList<>();
        for (Bind b : l.binds()) {
          requireBinder(b.binder());
          String k = b.binder().id().key();
          if (!scope.containsKey(k)) {
            scope.put(k, "let");
            added.add(k);
          }
        }
        if (l.rec()) {
          int j = 0;
          for (Bind b : l.binds()) {
            path.addLast("letbind[" + j + "]#" + pretty(b.binder()));
            checkRhs(b.rhs(), scope, gKeys, "local");
            path.removeLast();
            j++;
          }
        }
        path.addLast("body");
        checkExpr(l.body(), scope);
        path.removeLast();
        for (String k : added) {
          scope.remove(k);
        }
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

    /**
     * Rule 5: the case kind is one {@link Reader} V6.4 accepts. A
     * type-constructor-less {@code alg} case is accepted (see the class
     * note): only the JSON wire format requires the tycon.
     */
    private void checkAltType(AltType t) {
      if (t == null) {
        fail("case has null alt_type");
      }
      if (t.t() == null) {
        fail("case has null alt type kind");
      }
      switch (t.t()) {
        case "poly", "multi", "alg", "prim" -> {}
        default -> fail("unknown alt type " + t.t());
      }
    }

    /** Rule 5: the alternative kind and its payload match Reader V6.4. */
    private void checkAlt(Alt a) {
      if (a == null) {
        fail("null alternative");
      }
      if (a.c() == null) {
        fail("alternative has null kind");
      }
      switch (a.c()) {
        case "default" -> {}
        case "data" -> {
          if (a.con() == null) {
            fail("data alternative has null constructor");
          }
        }
        case "lit" -> {
          if (a.lit() == null) {
            fail("lit alternative has null literal");
          }
        }
        default -> fail("unknown alternative kind " + a.c());
      }
    }

    /** Rule 5: every operation carries the descriptor Reader V6.3 requires. */
    private void checkOp(Op op) {
      if (op == null) {
        fail("op expression has null op");
      }
      if (op.k() == null) {
        fail("op has null kind");
      }
      if (op.name() == null) {
        fail("op has null name");
      }
    }

    private void checkConArgs(List<Arg> args, Map<String, String> scope) {
      if (args == null) {
        fail("null argument list");
      }
      for (Arg arg : args) {
        if (arg instanceof VarArg v) {
          requireIdent(v.id(), "var arg");
          needVarBound(v.id().key(), scope);
        } else if (!(arg instanceof LitArg)) {
          fail("unknown arg " + arg);
        }
      }
    }

    private void checkGroupUnique(List<Bind> binds) {
      Set<String> seen = new HashSet<>();
      for (Bind b : binds) {
        if (b == null) {
          fail("null binding");
        }
        requireBinder(b.binder());
        String key = b.binder().id().key();
        if (!seen.add(key)) {
          fail("duplicate binder " + key + " in one let group");
        }
      }
    }

    private void checkArgsUnique(List<Binder> args) {
      Set<String> seen = new HashSet<>();
      for (Binder b : args) {
        requireBinder(b);
        String key = b.id().key();
        if (!seen.add(key)) {
          fail("duplicate argument binder " + key);
        }
      }
    }

    private void checkAltBindersUnique(List<Binder> binders) {
      if (binders == null) {
        fail("null alt binders");
      }
      Set<String> seen = new HashSet<>();
      for (Binder b : binders) {
        requireBinder(b);
        String key = b.id().key();
        if (!seen.add(key)) {
          fail("duplicate alt binder " + key);
        }
      }
    }

    /**
     * Bound probe for an applied function. The description string is
     * built only when the probe fails (see Note [Cold verifier
     * diagnostics]); the refusal text matches the old report exactly.
     */
    private void needFunBound(String key, Map<String, String> scope) {
      if (!scope.containsKey(key) && !isTopOrExt(key)) {
        fail(coldUnboundFun(key));
      }
    }

    /**
     * Bound probe for a variable argument. See {@link #needFunBound}:
     * same cold-diagnostic discipline, same refusal text as before.
     */
    private void needVarBound(String key, Map<String, String> scope) {
      if (!scope.containsKey(key) && !isTopOrExt(key)) {
        fail(coldUnboundVar(key));
      }
    }

    /** Cold failure text for an unbound application callee. */
    private static String coldUnboundFun(String key) {
      return "unbound application of " + key;
    }

    /** Cold failure text for an unbound variable argument. */
    private static String coldUnboundVar(String key) {
      return "unbound variable " + key;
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
