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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General saturated tail-call retargeting ({@code "saturated-tail-call"}).
 *
 * <p>A saturated call to a module-local closed {@code reentrant} closure
 * whose body is exactly one application of its own formals (passed as
 * plain variables, in any order and multiplicity, or as literals) to a
 * target that resolves transitively to an external function collapses to
 * a direct call to that terminus with the actuals substituted. Entering
 * the wrapper binds the formals and evaluates the body, which is already
 * the target call, so every retargeted site computes exactly the same
 * value with one fewer closure entry, argument shuffle, and return jump
 * per site. No workload, module, symbol, literal, or constant is
 * recognized anywhere: the rule is keyed only on binder keys, formal
 * counts, update markers, cost centres, and expression shapes. See Note
 * [Saturated tail call].
 *
 * <p>Note [Saturated tail call]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A tail-call wrapper is a top-level {@link Closure} with at least one
 * formal, an empty capture list, a profiling-agnostic cost centre
 * ({@code "none"} or {@code "dont-care"}), and a body that is exactly
 * {@code App(g, pats)} where every pattern is either a formal passed as a
 * plain variable or a literal, the callee is neither the wrapper itself
 * nor one of the wrapper's own formals, and
 * no formal shares the wrapper's own key. A formal callee would leak
 * out of scope: retargeting {@code w a} to the bare formal names a
 * binder no call site can see (the {@code unIO} defect). Thunks (zero formals) never
 * qualify: collapsing {@code f = g ...} would duplicate the evaluation
 * the thunk memoizes. Updatable or single-entry closures never qualify
 * for the same sharing reason; only {@code reentrant} functions inline.
 * Dead-end closures never qualify (fail closed). Resolution runs once at
 * registration with a visited set: a wrapper whose target is another
 * registered wrapper inherits that wrapper's terminus with composed
 * patterns, while a cycle, a self-loop, or a chain ending at a local
 * non-wrapper registers nowhere, so retargeting can neither loop nor
 * strand a call at a local that the document still enters indirectly
 * (imports are never rewritten). The wrapper bindings themselves are
 * kept, so exported entry points and interface references stay intact;
 * only saturated call sites (exactly the formal count) are retargeted,
 * and actuals are always {@link Arg}s, so no work duplicates. Shadowing
 * is scope-tracked: a nested binder reusing the wrapper key means the
 * site names the nested binding and keeps its call, and a nested binder
 * reusing the terminus key deactivates the site, so no retargeted call
 * can capture. Substitution only swaps one {@link Arg} for another at
 * the same site, so nested-closure capture lists (which name locals, and
 * both wrapper and terminus are top-level) need no repair, and no binder
 * is minted. A key bound twice at top level registers nowhere, however
 * the sibling is shaped.
 */
public final class SaturatedTailCallPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "saturated-tail-call";

  /** Rule name for match/rewrite statistics. */
  public static final String SAT_TAIL_CALL = "sat-tail-call";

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
    Map<String, Integer> topCounts = new HashMap<>();
    Map<String, Bind> tops = new HashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String key = b.binder().id().key();
          topCounts.merge(key, 1, Integer::sum);
          tops.putIfAbsent(key, b);
        }
      }
    }
    Map<String, Wrapper> wrappers = new HashMap<>();
    Set<String> ambiguous = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          register(b, topCounts, wrappers, ambiguous, c);
        }
      }
    }
    if (wrappers.isEmpty()) {
      // See Note [Identity-stable no-op passes] in JstgOpt.
      return doc;
    }
    resolveAll(tops, wrappers);
    if (wrappers.isEmpty()) {
      // See Note [Identity-stable no-op passes] in JstgOpt.
      return doc;
    }
    List<Item> items = new ArrayList<>();
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        boolean groupChanged = false;
        for (Bind b : g.binds()) {
          Bind nb = rewriteTop(c, b, wrappers);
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

  /** One registered wrapper: formal keys plus the body patterns over them. */
  private static final class Wrapper {
    final List<String> formals;
    final List<Pattern> patterns;
    final String directTarget;
    final Ident directFun;
    String terminusKey;
    Ident terminusFun;
    List<Pattern> resolved;

    Wrapper(List<String> formals, List<Pattern> patterns, String directTarget, Ident directFun) {
      this.formals = formals;
      this.patterns = patterns;
      this.directTarget = directTarget;
      this.directFun = directFun;
    }
  }

  /** A body pattern: either formal {@code index} or a literal argument. */
  private sealed interface Pattern permits FormalAt, LitAt {
  }

  private record FormalAt(int index) implements Pattern {
  }

  private record LitAt(LitArg lit) implements Pattern {
  }

  /**
   * Register one top-level binding as a tail-call wrapper when its shape
   * proves the Note [Saturated tail call] contract.
   */
  private static void register(Bind b, Map<String, Integer> topCounts,
      Map<String, Wrapper> wrappers, Set<String> ambiguous, OptCtx ctx) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return;
    }
    String key = b.binder().id().key();
    // See Note [Saturated tail call]: a key bound twice at top level
    // registers nowhere, however the sibling is shaped.
    if (topCounts.getOrDefault(key, 0) != 1) {
      ambiguous.add(key);
      wrappers.remove(key);
      return;
    }
    if (ambiguous.contains(key) || wrappers.containsKey(key)) {
      return;
    }
    if (cl.args().isEmpty() || !"reentrant".equals(cl.update()) || cl.deadEnd()) {
      return;
    }
    if (!"none".equals(cl.ccs()) && !"dont-care".equals(cl.ccs())) {
      return;
    }
    if (!cl.free().isEmpty()) {
      return;
    }
    if (!(cl.body() instanceof App app)) {
      return;
    }
    String target = app.fun().key();
    if (target.equals(key)) {
      return;
    }
    List<String> formals = new ArrayList<>();
    for (Binder a : cl.args()) {
      if (a == null || a.id() == null || a.id().key() == null) {
        return;
      }
      if (a.id().key().equals(key)) {
        return;
      }
      formals.add(a.id().key());
    }
    Map<String, Integer> formalIndex = new HashMap<>();
    for (int i = 0; i < formals.size(); i++) {
      formalIndex.putIfAbsent(formals.get(i), i);
    }
    if (formalIndex.size() != formals.size()) {
      return;
    }
    // See Note [Saturated tail call]: the callee must not be one of the
    // wrapper's own formals. Retargeting {@code w a} to the bare formal
    // would name a binder no call site can see (the {@code unIO}
    // defect: {@code unIO1 = \ds -> ds} is not a redirection).
    if (formalIndex.containsKey(target)) {
      return;
    }
    List<Pattern> patterns = new ArrayList<>();
    for (Arg arg : app.args()) {
      if (arg instanceof VarArg v) {
        Integer idx = formalIndex.get(v.id().key());
        if (idx == null) {
          return;
        }
        patterns.add(new FormalAt(idx));
      } else if (arg instanceof LitArg l) {
        patterns.add(new LitAt(l));
      } else {
        return;
      }
    }
    ctx.recordMatch(NAME, SAT_TAIL_CALL);
    wrappers.put(key,
        new Wrapper(List.copyOf(formals), List.copyOf(patterns), target, app.fun()));
  }

  /**
   * Resolve every registered wrapper to its external terminus with
   * composed patterns. Wrappers whose chain cycles or ends at a local
   * non-wrapper register nowhere. See Note [Saturated tail call].
   */
  private static void resolveAll(Map<String, Bind> tops, Map<String, Wrapper> wrappers) {
    List<String> drop = new ArrayList<>();
    for (Map.Entry<String, Wrapper> e : wrappers.entrySet()) {
      if (resolveOne(e.getKey(), tops, wrappers, new HashSet<>()) == null) {
        drop.add(e.getKey());
      }
    }
    for (String key : drop) {
      wrappers.remove(key);
    }
  }

  private static Wrapper resolveOne(String key, Map<String, Bind> tops,
      Map<String, Wrapper> wrappers, Set<String> visiting) {
    Wrapper w = wrappers.get(key);
    if (w == null) {
      return null;
    }
    if (w.resolved != null) {
      return w;
    }
    if (!visiting.add(key)) {
      return null;
    }
    try {
      if (!tops.containsKey(w.directTarget)) {
        w.terminusKey = w.directTarget;
        w.terminusFun = w.directFun;
        w.resolved = w.patterns;
        return w;
      }
      Wrapper next = resolveOne(w.directTarget, tops, wrappers, visiting);
      if (next == null || next.resolved == null || next.terminusFun == null) {
        return null;
      }
      if (w.patterns.size() != next.formals.size()) {
        return null;
      }
      List<Pattern> composed = new ArrayList<>();
      for (Pattern p : next.patterns) {
        if (p instanceof FormalAt f) {
          composed.add(w.patterns.get(f.index()));
        } else if (p instanceof LitAt l) {
          composed.add(l);
        } else {
          return null;
        }
      }
      w.terminusKey = next.terminusKey;
      w.terminusFun = next.terminusFun;
      w.resolved = List.copyOf(composed);
      return w;
    } finally {
      visiting.remove(key);
    }
  }

  private static Bind rewriteTop(OptCtx ctx, Bind b, Map<String, Wrapper> wrappers) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    Set<String> shadowed = new HashSet<>();
    for (Binder a : cl.args()) {
      shadowed.add(a.id().key());
    }
    Expr body = rewriteExpr(ctx, cl.body(), wrappers, shadowed);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  private static Expr rewriteExpr(
      OptCtx ctx, Expr e, Map<String, Wrapper> wrappers, Set<String> shadowed) {
    if (e instanceof App a) {
      Wrapper w = wrappers.get(a.fun().key());
      if (w != null && w.resolved != null && w.terminusFun != null
          && a.args().size() == w.formals.size()
          && !shadowed.contains(a.fun().key()) && !shadowed.contains(w.terminusKey)) {
        ctx.recordMatch(NAME, SAT_TAIL_CALL);
        List<Arg> actuals = new ArrayList<>();
        boolean ok = true;
        for (Pattern p : w.resolved) {
          if (p instanceof FormalAt f) {
            actuals.add(a.args().get(f.index()));
          } else if (p instanceof LitAt l) {
            actuals.add(l.lit());
          } else {
            ok = false;
            break;
          }
        }
        if (ok) {
          ctx.recordRewrite(NAME, SAT_TAIL_CALL);
          return new App(w.terminusFun, List.copyOf(actuals));
        }
      }
      return e;
    } else if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), wrappers, shadowed);
      List<String> added = new ArrayList<>();
      if (shadowed.add(c.binder().id().key())) {
        added.add(c.binder().id().key());
      }
      List<Alt> alts = new ArrayList<>();
      boolean altChanged = scrut != c.scrut();
      for (Alt a : c.alts()) {
        List<String> altAdded = new ArrayList<>();
        for (Binder b : a.binders()) {
          if (shadowed.add(b.id().key())) {
            altAdded.add(b.id().key());
          }
        }
        Expr rhs = rewriteExpr(ctx, a.rhs(), wrappers, shadowed);
        shadowed.removeAll(altAdded);
        if (rhs != a.rhs()) {
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          altChanged = true;
        } else {
          alts.add(a);
        }
      }
      shadowed.removeAll(added);
      if (!altChanged) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    } else if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean bindChanged = false;
      Set<String> inner = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          inner.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        Bind nb = rewriteBindNested(ctx, b, wrappers, inner);
        binds.add(nb);
        bindChanged |= nb != b;
      }
      for (Bind b : l.binds()) {
        inner.add(b.binder().id().key());
      }
      Expr body = rewriteExpr(ctx, l.body(), wrappers, inner);
      if (!bindChanged && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    } else if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), wrappers, shadowed);
      if (body == t.body()) {
        return e;
      }
      return new TickE(t.tick(), body);
    }
    return e;
  }

  private static Bind rewriteBindNested(
      OptCtx ctx, Bind b, Map<String, Wrapper> wrappers, Set<String> shadowed) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    Set<String> inner = new HashSet<>(shadowed);
    for (Binder a : cl.args()) {
      inner.add(a.id().key());
    }
    Expr body = rewriteExpr(ctx, cl.body(), wrappers, inner);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

}
