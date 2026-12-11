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
 *
 * <p>Note [Single-walk capture-avoiding substitution]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The walk is fused: one descent both rebuilds the tree and accumulates
 * every binder key ({@code bound}) while carrying the shadowing scope
 * ({@code shadow}, depth-counted so add/remove restores exactly). The
 * capture check ({@code replFree} keys must avoid {@code bound}) runs once
 * at the end over the accumulated set, exactly as the old pre-scan did, so
 * accept/refuse decisions are identical on every input while the second
 * full walk is gone. Shadowing is tracked on the same path the old copied
 * sets described, so speculative rebuilding under a shadow agrees key for
 * key. Every node returns its input reference when nothing below it
 * changed (callers already treat null as failure, so unchanged-subtree
 * identity is safe), which also lets callers skip their own
 * occurs-free pre-walks: a key absent from the tree returns the tree
 * itself.
 *
 * <p>Note [Bound-free substitution fast path]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * When no replacement is a variable ({@code replFree} is empty) the
 * capture veto can never fire: only a variable replacement can be
 * captured. Such substitutions (literal-only maps, which the const-fold
 * and wrapper-inlining call sites build) therefore skip the binder
 * accumulation entirely by threading a null {@code bound} set: every
 * {@code bound.add} becomes a null-guarded no-op and the trailing veto
 * loop is skipped. A null {@code bound} is never read, only skipped, so
 * accept/refuse decisions agree with the tracking walk on every input
 * while literal-only substitutions pay no per-binder set traffic. The
 * shadowing scope ({@code shadow}) is still threaded: non-variable
 * replacements still fail closed in function position and under shadow
 * exactly as before.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the binder-accumulation, capture-repair, and
 * replacement-key sets are pre-sized from their known bounds. Every
 * accept/refuse decision is unchanged.
 *
 * <p>Note [Lazy scope and single-key bound tracker]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Most substitutions in the pipeline are single-entry renames over
 * binder-free or shallow trees, yet the fused walk still allocated a
 * depth-count {@code HashMap} (the shadowing scope) and a binder
 * {@code HashSet} before descending. Both are now lazy: the scope map is
 * allocated by the first binder actually crossed (see {@link Scope}),
 * and the capture tracker keeps a lone variable-replacement key in one
 * field plus a hit flag instead of a set (see {@link BoundTracker}).
 * Membership answers are identical to the eager sets on every input:
 * the scope still restores exactly at zero depth, and the tracker still
 * reports a replacement key the moment any binder with that key is
 * crossed. {@code substArg} and the function-position lookup also use
 * one {@code get} with a {@code containsKey} fallback only on a null
 * result, so a present non-null replacement costs one hash probe.
 */
final class Substitution {
  private Substitution() {}

  /** Substitute every free occurrence of each key in {@code sub}. */
  static Expr apply(Map<String, Arg> sub, Expr e) {
    if (sub == null || sub.isEmpty() || e == null) {
      return e;
    }
    // Pre-sized from the substitution size (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> replFree = new HashSet<>((sub.size() * 2) + 1);
    for (Arg a : sub.values()) {
      if (a instanceof VarArg v) {
        replFree.add(v.id().key());
      }
    }
    // See Note [Single-walk capture-avoiding substitution]: one fused
    // walk accumulates binders while rebuilding; the veto below matches
    // the old pre-scan exactly (an empty replacement set never vetoes).
    // See Note [Bound-free substitution fast path]: with no variable
    // replacement the veto cannot fire, so no bound set is allocated.
    // See Note [Lazy scope and single-key bound tracker]: the scope map
    // and (for one variable replacement) the bound set allocate lazily.
    BoundTracker bound = BoundTracker.forReplFree(replFree);
    Scope shadow = new Scope();
    Expr out = subst(e, sub, shadow, bound);
    if (out == null) {
      return null;
    }
    if (bound != null && bound.capturesAny(replFree)) {
      return null;
    }
    return out;
  }

  /**
   * Capture tracker over the variable-replacement keys. A null tracker
   * (no variable replacement) never vetoes. With exactly one key the
   * tracker is one field plus a hit flag; with more it falls back to
   * the pre-sized bound set. See Note [Lazy scope and single-key bound
   * tracker].
   */
  private static final class BoundTracker {
    private final String onlyKey;
    private final Set<String> bound;
    private boolean hit;

    private BoundTracker(String onlyKey, Set<String> bound) {
      this.onlyKey = onlyKey;
      this.bound = bound;
    }

    static BoundTracker forReplFree(Set<String> replFree) {
      if (replFree.isEmpty()) {
        return null;
      }
      if (replFree.size() == 1) {
        return new BoundTracker(replFree.iterator().next(), null);
      }
      return new BoundTracker(null, boundSetFor(replFree));
    }

    void add(String key) {
      if (bound != null) {
        bound.add(key);
      } else if (onlyKey.equals(key)) {
        hit = true;
      }
    }

    boolean capturesAny(Set<String> replFree) {
      if (bound != null) {
        for (String k : replFree) {
          if (bound.contains(k)) {
            return true;
          }
        }
        return false;
      }
      return hit;
    }
  }

  /**
   * Lazily allocated depth-counted shadowing scope. The count map is
   * created by the first {@link #add} (the first binder crossed), so a
   * binder-free tree never allocates it. See Note [Lazy scope and
   * single-key bound tracker].
   */
  private static final class Scope {
    private Map<String, Integer> counts;

    boolean contains(String key) {
      return counts != null && counts.containsKey(key);
    }

    void add(String key) {
      if (counts == null) {
        counts = new HashMap<>();
      }
      counts.put(key, counts.getOrDefault(key, 0) + 1);
    }

    void remove(String key) {
      if (counts == null) {
        return;
      }
      int n = counts.getOrDefault(key, 0);
      if (n <= 1) {
        counts.remove(key);
      } else {
        counts.put(key, n - 1);
      }
    }
  }

  /**
   * The binder-accumulation set for one substitution, or null when no
   * variable replacement exists and the capture veto cannot fire. See
   * Note [Bound-free substitution fast path].
   */
  static Set<String> boundSetFor(Set<String> replFree) {
    if (replFree.isEmpty()) {
      return null;
    }
    // Pre-sized from the replacement-key count (see Note [B3 Opt Pass
    // Throughput]).
    return new HashSet<>((replFree.size() * 2) + 1);
  }

  /** Accumulate one binder key unless bound tracking is skipped (null tracker). */
  private static void boundAdd(BoundTracker bound, String key) {
    if (bound != null) {
      bound.add(key);
    }
  }

  /** Depth-counted scope: shadowing the same key restores exactly. */
  private static void scopeAdd(Scope scope, String key) {
    scope.add(key);
  }

  /** Remove one shadowing layer, dropping the key at zero. */
  private static void scopeRemove(Scope scope, String key) {
    scope.remove(key);
  }

  private static Expr subst(Expr e, Map<String, Arg> sub, Scope shadowed,
      BoundTracker bound) {
    if (e instanceof App a) {
      Ident fun = a.fun();
      if (!shadowed.contains(fun.key())) {
        // One-probe lookup: {@code get} first, {@code containsKey} only
        // on a null result (absent vs present-null). See Note [Lazy
        // scope and single-key bound tracker].
        Arg r = sub.get(fun.key());
        if (r != null || sub.containsKey(fun.key())) {
          if (!(r instanceof VarArg v)) {
            return null;
          }
          fun = v.id();
        }
      }
      List<Arg> args = null;
      for (int i = 0; i < a.args().size(); i++) {
        Arg s = substArg(a.args().get(i), sub, shadowed);
        if (s == null) {
          return null;
        }
        if (s != a.args().get(i) && args == null) {
          args = new ArrayList<>(a.args());
        }
        if (args != null) {
          args.set(i, s);
        }
      }
      if (fun == a.fun() && args == null) {
        return e;
      }
      return new App(fun, args == null ? a.args() : List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = null;
      for (int i = 0; i < c.args().size(); i++) {
        Arg s = substArg(c.args().get(i), sub, shadowed);
        if (s == null) {
          return null;
        }
        if (s != c.args().get(i) && args == null) {
          args = new ArrayList<>(c.args());
        }
        if (args != null) {
          args.set(i, s);
        }
      }
      if (args == null) {
        return e;
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = null;
      for (int i = 0; i < o.args().size(); i++) {
        Arg s = substArg(o.args().get(i), sub, shadowed);
        if (s == null) {
          return null;
        }
        if (s != o.args().get(i) && args == null) {
          args = new ArrayList<>(o.args());
        }
        if (args != null) {
          args.set(i, s);
        }
      }
      if (args == null) {
        return e;
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = subst(c.scrut(), sub, shadowed, bound);
      if (scrut == null) {
        return null;
      }
      scopeAdd(shadowed, c.binder().id().key());
      boundAdd(bound, c.binder().id().key());
      List<Alt> alts = null;
      boolean ok = true;
      try {
        for (int i = 0; i < c.alts().size(); i++) {
          Alt a = c.alts().get(i);
          for (var b : a.binders()) {
            scopeAdd(shadowed, b.id().key());
            boundAdd(bound, b.id().key());
          }
          Expr rhs;
          try {
            rhs = subst(a.rhs(), sub, shadowed, bound);
          } finally {
            for (var b : a.binders()) {
              scopeRemove(shadowed, b.id().key());
            }
          }
          if (rhs == null) {
            ok = false;
            break;
          }
          if (rhs != a.rhs() && alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          if (alts != null) {
            alts.set(i, rhs == a.rhs() ? a
                : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          }
        }
      } finally {
        scopeRemove(shadowed, c.binder().id().key());
      }
      if (!ok) {
        return null;
      }
      if (scrut == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Right-hand-side scope: the enclosing scope plus the group keys
      // when recursive (a non-recursive group binds nothing in its own
      // right-hand sides).
      List<String> rhsAdded = new ArrayList<>();
      if (l.rec()) {
        for (Bind b : l.binds()) {
          scopeAdd(shadowed, b.binder().id().key());
          rhsAdded.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        boundAdd(bound, b.binder().id().key());
      }
      List<Bind> binds = null;
      boolean ok = true;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Rhs rhs = substRhs(b.rhs(), sub, shadowed, bound);
        if (rhs == null) {
          ok = false;
          break;
        }
        if (rhs != b.rhs() && binds == null) {
          binds = new ArrayList<>(l.binds());
        }
        if (binds != null) {
          binds.set(i, rhs == b.rhs() ? b : new Bind(b.binder(), rhs));
        }
      }
      for (String k : rhsAdded) {
        scopeRemove(shadowed, k);
      }
      if (!ok) {
        return null;
      }
      // Body scope: the enclosing scope plus every group key.
      List<String> bodyAdded = new ArrayList<>();
      for (Bind b : l.binds()) {
        scopeAdd(shadowed, b.binder().id().key());
        bodyAdded.add(b.binder().id().key());
      }
      Expr be = subst(l.body(), sub, shadowed, bound);
      for (String k : bodyAdded) {
        scopeRemove(shadowed, k);
      }
      if (be == null) {
        return null;
      }
      if (binds == null && be == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = subst(t.body(), sub, shadowed, bound);
      return body == null ? null : (body == t.body() ? e : new TickE(t.tick(), body));
    }
    return e;
  }

  private static Rhs substRhs(Rhs rhs, Map<String, Arg> sub, Scope shadowed,
      BoundTracker bound) {
    if (rhs instanceof Closure c) {
      // Detect free-list changes before rebuilding: drops, renames, and
      // duplicate keys all force a rebuild, exactly as before.
      boolean freeChanged = false;
      // Pre-sized from the free count (see Note [B3 Opt Pass Throughput]).
      Set<String> seen = new HashSet<>((c.free().size() * 2) + 1);
      for (Ident f : c.free()) {
        if (!seen.add(f.key())) {
          freeChanged = true;
          break;
        }
        Arg r = shadowed.contains(f.key()) ? null : sub.get(f.key());
        if (r != null || (!shadowed.contains(f.key()) && sub.containsKey(f.key()))) {
          if (r instanceof LitArg) {
            freeChanged = true;
            break;
          } else if (r instanceof VarArg v) {
            // Top-level/external bindings resolve via module scope and are
            // forbidden in closure.free() by Admission.funValueCapacity.
            Ident keep = v.id().isLocal() ? v.id() : null;
            if (keep != f) {
              freeChanged = true;
              break;
            }
          } else {
            return null;
          }
        }
      }
      for (var a : c.args()) {
        scopeAdd(shadowed, a.id().key());
        boundAdd(bound, a.id().key());
      }
      Expr body;
      try {
        body = subst(c.body(), sub, shadowed, bound);
      } finally {
        for (var a : c.args()) {
          scopeRemove(shadowed, a.id().key());
        }
      }
      if (body == null) {
        return null;
      }
      if (!freeChanged && body == c.body()) {
        return rhs;
      }
      List<Ident> free = new ArrayList<>(c.free().size());
      Set<String> seenFree = new HashSet<>((c.free().size() * 2) + 1);
      for (Ident f : c.free()) {
        Ident keep;
        Arg r = shadowed.contains(f.key()) ? null : sub.get(f.key());
        if (r != null || (!shadowed.contains(f.key()) && sub.containsKey(f.key()))) {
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
      return new Closure(c.update(), c.ccs(), List.copyOf(free), c.args(), body,
          c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs c) {
      List<Arg> args = null;
      for (int i = 0; i < c.args().size(); i++) {
        Arg s = substArg(c.args().get(i), sub, shadowed);
        if (s == null) {
          return null;
        }
        if (s != c.args().get(i) && args == null) {
          args = new ArrayList<>(c.args());
        }
        if (args != null) {
          args.set(i, s);
        }
      }
      if (args == null) {
        return rhs;
      }
      return new ConRhs(c.ccs(), c.con(), List.copyOf(args), c.ticks());
    }
    return rhs;
  }

  private static Arg substArg(Arg arg, Map<String, Arg> sub, Scope shadowed) {
    if (arg instanceof VarArg v) {
      if (!shadowed.contains(v.id().key())) {
        Arg r = sub.get(v.id().key());
        if (r != null || sub.containsKey(v.id().key())) {
          return r;
        }
      }
      return arg;
    }
    if (arg instanceof LitArg) {
      return arg;
    }
    return null;
  }
}
