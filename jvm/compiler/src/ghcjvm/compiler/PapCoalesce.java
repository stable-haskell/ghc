// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.function.Predicate;

/**
 * W20-6: coalesce multi-step unsaturated {@code Pap} chains.
 *
 * <p>Nested curried applications {@code let p1 = App(f, args1) in App(p1,
 * args2)} allocate an intermediate {@code Pap} (plus its {@code long[]} /
 * {@code Object[]} lanes) only to extend or saturate it on the very next
 * instruction. When the local binding is used exactly once as the callee of
 * the enclosing application, the pair fuses into a single multi-argument
 * {@code App(f, args1 ++ args2)}, which lowers through the combined
 * {@code Apply.applyRR/RW/WR/WW} entry points (or the stack-drain fold) with
 * zero intermediate {@code Pap}.
 *
 * <p>Soundness: both applications are pure variable/literal applications, so
 * argument evaluation order ({@code f}, then {@code args1}, then
 * {@code args2}) is unchanged; the fused call goes through the same
 * unknown-apply entry points whose arity/thunk/oversaturation semantics match
 * sequential single-argument applies exactly. Fusion is refused when the
 * inner callee needs an exact-arity call (local functions, joins, inline
 * joins, the loop function), when the binder is used more than once, exported,
 * or recursive, and when the right-hand side is not a thunk whose body is a
 * direct application. Case scrutinees, alternatives and closure bodies are
 * left to their own visits (each {@code LetE} is fused on emission), so this
 * pass walks only the nested-{@code LetE}-body spine (w290-e03: also
 * through {@code TickE} wrappers between levels, reapplied on rebuild),
 * capped at {@link #MAX_SPINE_FUSE} levels. Within the cap fusion is flat: the
 * innermost-out acc evolution is simulated over callee keys and
 * argument-key sets first, then the fused argument list is built in
 * one pre-sized allocation, so a spine coalesces in linear time
 * instead of re-copying the accumulated arguments at every level.
 */
public final class PapCoalesce {
  private PapCoalesce() {}

  /** Bound on nested single-use lets fused along one spine per visit. */
  static final int MAX_SPINE_FUSE = 16;

  /**
   * Fuse single-use staged applications along the nested-{@code LetE} spine.
   * Returns the replacement expression: a bare {@link App} when every spine
   * level fused, a rebuilt {@link LetE} when only inner levels fused, or the
   * identical input when nothing fused. {@code isKnownFun} names callee keys
   * that require exact-arity calls and must never be fused across.
   */
  public static Expr coalesceLets(LetE let, Predicate<String> isKnownFun) {
    if (let == null) {
      throw new IllegalArgumentException("coalesceLets requires a let");
    }
    if (isKnownFun == null) {
      // The exact-arity exclusion is load-bearing for soundness (fusing
      // across a local function, join, or loop binder would mis-lower the
      // saturated call): a missing predicate refuses loudly instead of
      // fusing unguarded.
      throw new IllegalArgumentException("coalesceLets requires an exact-arity callee predicate");
    }
    // w291-e09: single-level fast path -- the dominant fusion shape
    // (one staged Pap consumed by the enclosing application) fuses
    // through tryFuseSingle directly, skipping the spine lists, the
    // simulation HashSet, and the flag array the multi-level walk
    // allocates. Identical gates and tick reapplication; a refusal
    // here falls through to the full spine walk, which may still fuse
    // inner levels only.
    if (let.binds() != null && let.binds().size() == 1 && !let.rec()) {
      Expr fused = tryFuseSingle(let.binds().get(0), let.body(), isKnownFun);
      if (fused != null) {
        return fused;
      }
    }
    // B3: pre-sized to the fuse cap (no regrow on deep spines).
    List<LetE> spine = new ArrayList<>(MAX_SPINE_FUSE);
    // w290-e03: TickE wrappers between spine levels (a profiling tick
    // around the next let, per level; null = no tick). The spine walks
    // through them and the rebuild reapplies each tick around
    // everything inside its level, so a ticked intermediate let no
    // longer breaks fusion of the whole spine. Ticks around the final
    // core keep the established unwrap/reapply path below.
    List<List<String>> spineTicks = new ArrayList<>(MAX_SPINE_FUSE);
    Expr cur = let;
    while (cur instanceof LetE l
        && l.binds().size() == 1
        && !l.rec()
        && spine.size() < MAX_SPINE_FUSE) {
      spine.add(l);
      Expr body = l.body();
      // w291-e09: allocate the between-tick sink only when a tick is
      // actually present (the unticked spine is the hot shape).
      List<String> between = body instanceof TickE ? new ArrayList<>(2) : null;
      Expr next = between != null ? unwrapTicks(body, between) : body;
      if (next instanceof LetE) {
        spineTicks.add(between);
        cur = next;
      } else {
        spineTicks.add(null);
        cur = body;
        break;
      }
    }
    if (spine.isEmpty()) {
      return let;
    }
    // w289-e03: the common one-level spine delegates to tryFuseSingle
    // (identical gates, identical tick reapplication) and skips the
    // simulation's HashSet/flag-array allocation entirely.
    if (spine.size() == 1) {
      Expr fused = tryFuseSingle(spine.get(0).binds().get(0), cur, isKnownFun);
      return fused != null ? fused : let;
    }
    // Fuse through TickE wrappers around the innermost call (profiling
    // ticks annotate the call site, not the PAP frames); the ticks are
    // reapplied around the fused call in original order.
    List<String> ticks = new ArrayList<>(2);
    Expr core = unwrapTicks(cur, ticks);
    if (!(core instanceof App outer) || outer.fun() == null || outer.args() == null) {
      return let;
    }
    // Flat simulation of the innermost-out fusion the incremental
    // tryFuseSingle loop performs: track only the acc callee key and
    // the acc argument keys (rest arguments plus the staged segments
    // fused so far), applying tryFuseSingle's gates in its order per
    // level. Same fused set, same rebuild, no per-level arg copying.
    boolean[] fusedFlags = new boolean[spine.size()];
    // w289-e03: per-level inner-body ticks, recorded only on fusion.
    List<List<String>> levelTicks = new ArrayList<>(Collections.nCopies(spine.size(), null));
    Set<String> accKeys = new HashSet<>();
    for (Arg a : outer.args()) {
      if (a instanceof VarArg v && v.id() != null) {
        accKeys.add(v.id().key());
      }
    }
    String accFun = outer.fun().key();
    // w291-e09: unwrapped inner Apps per fused level, cached during
    // the simulation so the rebuild never re-unwraps (or re-allocates
    // a tick sink for) the same staged body a second time.
    App[] fusedInners = null;
    Ident fusedFun = null;
    int fusedArgCount = outer.args().size();
    boolean changed = false;
    for (int i = spine.size() - 1; i >= 0; i--) {
      Bind b = spine.get(i).binds().get(0);
      if (b.binder() == null || b.binder().id() == null) {
        continue;
      }
      String key = b.binder().id().key();
      if (!accFun.equals(key) || b.binder().exported() || accKeys.contains(key)) {
        continue;
      }
      if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
        continue;
      }
      // w289-e03: fuse through TickE wrappers around the inner staged
      // call, exactly as tryFuseSingle does for the one-level shape.
      // w291-e09: tick sink allocated only for a tick-wrapped body.
      List<String> innerTicks = c.body() instanceof TickE ? new ArrayList<>(2) : null;
      Expr innerCore = innerTicks != null ? unwrapTicks(c.body(), innerTicks) : c.body();
      if (!(innerCore instanceof App inner) || inner.args() == null || inner.fun() == null) {
        continue;
      }
      String innerKey = inner.fun().key();
      if (innerKey.equals(key) || argsMention(inner.args(), key)) {
        continue;
      }
      if (isKnownFun.test(innerKey)) {
        continue;
      }
      levelTicks.set(i, innerTicks);
      if (fusedInners == null) {
        fusedInners = new App[spine.size()];
      }
      fusedInners[i] = inner;
      fusedFlags[i] = true;
      changed = true;
      fusedFun = inner.fun();
      accFun = innerKey;
      fusedArgCount += inner.args().size();
      for (Arg a : inner.args()) {
        if (a instanceof VarArg v && v.id() != null) {
          accKeys.add(v.id().key());
        }
      }
    }
    if (!changed) {
      return let;
    }
    // One pre-sized allocation: staged segments outermost-fused first,
    // then the innermost call's rest arguments (the acc order the
    // incremental loop produced by successive prepends).
    List<Arg> fusedArgs = new ArrayList<>(fusedArgCount);
    for (int i = 0; i < spine.size(); i++) {
      if (fusedFlags[i]) {
        // w291-e09: the App the simulation fused, cached per level --
        // no second unwrap of the (possibly tick-wrapped) staged body.
        fusedArgs.addAll(fusedInners[i].args());
      }
    }
    fusedArgs.addAll(outer.args());
    Expr result = new App(fusedFun, Collections.unmodifiableList(fusedArgs));
    for (int i = 0; i < spine.size(); i++) {
      if (fusedFlags[i] && levelTicks.get(i) != null) {
        result = wrapTicks(result, levelTicks.get(i));
      }
    }
    result = wrapTicks(result, ticks);
    // w283-s6c: rebuild every non-fused spine let around the fused core,
    // innermost first (original nesting order), keeping every
    // referenced binder in scope. w290-e03: each level's between-tick
    // is reapplied around everything inside that level (fused or not)
    // before the level's own let is rebuilt, restoring the original
    // LetE(TickE(...)) nesting around the fused core.
    for (int i = spine.size() - 1; i >= 0; i--) {
      List<String> betweenTicks = spineTicks.get(i);
      if (betweenTicks != null) {
        result = wrapTicks(result, betweenTicks);
      }
      if (!fusedFlags[i]) {
        LetE l = spine.get(i);
        result = new LetE(l.noEscape(), l.rec(), l.binds(), result);
      }
    }
    return result;
  }

  /**
   * Strip {@code TickE} wrappers off {@code e} (outermost first), appending
   * their names to {@code sink}; returns the core expression (possibly
   * null). w289-e03: shared by the outer-call and inner-body unwraps.
   */
  static Expr unwrapTicks(Expr e, List<String> sink) {
    Expr cur = e;
    while (cur instanceof TickE t) {
      sink.add(t.tick());
      cur = t.body();
    }
    return cur;
  }

  /** Reapply {@code ticks} around {@code e} in original (outermost-first) order. */
  private static Expr wrapTicks(Expr e, List<String> ticks) {
    Expr result = e;
    for (int i = ticks.size() - 1; i >= 0; i--) {
      result = new TickE(ticks.get(i), result);
    }
    return result;
  }

  /**
   * Fuse one level: {@code b = \[] -> App(f, inner)} with body {@code
   * App(b, outer)} becomes {@code App(f, inner ++ outer)}. Returns null when
   * the shape or the single-use/side-effect conditions do not hold.
   * w289-e03: also fuses through {@code TickE} wrappers around the inner
   * staged call (profiling ticks annotate the call, not the PAP frame;
   * the old shape check refused every tick-wrapped inner body), and
   * every malformed coordinate -- null binder/id/fun/args, a null-id
   * argument -- refuses fail-closed instead of throwing.
   */
  static Expr tryFuseSingle(Bind b, Expr body, Predicate<String> isKnownFun) {
    if (b == null) {
      throw new IllegalArgumentException("tryFuseSingle requires a binding");
    }
    if (isKnownFun == null) {
      throw new IllegalArgumentException("tryFuseSingle requires an exact-arity callee predicate");
    }
    // w283-s6c + w289-e03: fuse through TickE wrappers around the outer
    // saturated call and around the inner staged call; every tick is
    // reapplied around the fused call (inner ticks innermost).
    List<String> outerTicks = new ArrayList<>(2);
    Expr core = unwrapTicks(body, outerTicks);
    if (!(core instanceof App outer) || outer.fun() == null || outer.args() == null) {
      return null;
    }
    Binder binder = b.binder();
    if (binder == null || binder.id() == null) {
      return null;
    }
    String key = binder.id().key();
    if (!outer.fun().key().equals(key)) {
      return null;
    }
    if (binder.exported()) {
      return null;
    }
    if (argsMention(outer.args(), key)) {
      return null;
    }
    if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
      return null;
    }
    List<String> innerTicks = new ArrayList<>(2);
    Expr innerCore = unwrapTicks(c.body(), innerTicks);
    if (!(innerCore instanceof App inner) || inner.fun() == null || inner.args() == null) {
      return null;
    }
    String innerKey = inner.fun().key();
    if (innerKey.equals(key) || argsMention(inner.args(), key)) {
      return null;
    }
    if (isKnownFun.test(innerKey)) {
      return null;
    }
    // B3 V2: one allocation for the fused argument list (the old shape
    // built a growable list and then copied it again into an immutable
    // one). The unmodifiable view is never retained elsewhere, so the
    // snapshot copy is redundant; iteration, equality, and immutability
    // from the outside are unchanged.
    List<Arg> fused = new ArrayList<>(inner.args().size() + outer.args().size());
    fused.addAll(inner.args());
    fused.addAll(outer.args());
    Expr result = new App(inner.fun(), Collections.unmodifiableList(fused));
    result = wrapTicks(result, innerTicks);
    return wrapTicks(result, outerTicks);
  }

  /**
   * Whether any argument names {@code key} (more than the callee use).
   *
   * <p>See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
   * the indexed walk avoids the iterator a for-each loop would allocate
   * per call on this hot single-use probe; the verdict is unchanged.
   */
  private static boolean argsMention(List<Arg> args, String key) {
    if (args == null) {
      return false;
    }
    for (int i = 0, n = args.size(); i < n; i++) {
      // w289-e03 totality: a null-id VarArg names nothing (matches the
      // spine simulation's accKeys build, which skips null ids) instead
      // of throwing on the hot single-use probe.
      if (args.get(i) instanceof VarArg v && v.id() != null && v.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }
}
