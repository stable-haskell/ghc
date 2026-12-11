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
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.Arrays;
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
 * removed with its argument captures; in a recursive group only
 * scalar-rep and single-lifted-lane evaluated-thunk binds unreachable
 * from live binds/body are removed (see Note [Scalar sink in rec
 * groups] and Note [Evaluated-thunk sink in rec groups]), and dead
 * closure binds unreachable from live binds/body sink likewise in
 * recursive groups (see Note [Dead rec-closure sink]). Dead closure binds in
 * non-recursive groups are likewise removed with their captures (see
 * Note [Dead-closure elimination]).
 *
 * <p>Note [Identity-stable no-op passes]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A pass that rewrites nothing returns its input document identically (see
 * {@code Note [Identity-stable no-op passes]} in {@link JstgOpt}). Every
 * rewrite helper below returns the input reference unless a nested rewrite
 * really changed something, so a dead-entry-free document costs one
 * discovery walk instead of a full rebuild.
 *
 * <p>Note [Lazy group rebuild cse-simpl-b3]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The top-level group walk used to allocate a fresh {@code ArrayList} per
 * group even when no bind changed, so a trigger-free document paid one
 * backing array (plus the copied group wrapper on a fire) per group on
 * every pass. The walk now keeps the input bind list by reference and
 * materializes the copy only on the first changed bind; reference
 * comparison stays exact and every rewrite decision is unchanged.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the sweep list and scratch sets/lists are
 * pre-sized from their known bounds (binding, free, formal, argument,
 * or group counts), and argument-free binds share the empty set in the
 * per-bind reference lists. Every rewrite decision is unchanged.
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
    // Pre-sized sweep list (see Note [B3 Opt Pass Throughput]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      // Cold per-item walk lives out of line so the hot entry stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      Item ni = slimItem(c, item);
      changed |= ni != item;
      items.add(ni);
    }
    // See Note [Identity-stable no-op passes] above.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /**
   * Cold per-item walk of {@link #apply}: pure move, no decision change.
   * The per-group bind list stays lazy (see Note [Lazy group rebuild
   * cse-simpl-b3]).
   */
  private Item slimItem(OptCtx ctx, Item item) {
    if (!(item instanceof BindGroup g)) {
      return item;
    }
    List<Bind> binds = null;
    boolean groupChanged = false;
    List<Bind> src = g.binds();
    for (int i = 0; i < src.size(); i++) {
      Bind b = src.get(i);
      Bind nb = slimBind(ctx, b);
      if (nb != b && binds == null) {
        binds = new ArrayList<>(src.subList(0, i));
      }
      if (binds != null) {
        binds.add(nb);
      }
      groupChanged |= nb != b;
    }
    return groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item;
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
    return slimNestedPrune(ctx, cl).closure();
  }

  /**
   * Slimmed nested closure plus its outer references, in one walk.
   *
   * <p>The rewrite and the use collection share a single descent (see the
   * fused {@link #slimUsed}): the threaded scope ({@code tScope},
   * seeded with the formals) feeds the pruned environment exactly as
   * {@code collectUsed} did, while a second scope ({@code eScope}, seeded
   * empty) mirrors the dead-thunk fixpoint's mention analysis. Callers
   * filter both reference sets against their own scope; the closure body
   * itself is visited once instead of twice (slim pass plus use pass) plus
   * once per dead-thunk fixpoint iteration.
   */
  private record NestedOut(Closure closure, Set<String> tRefs, Set<String> eRefs) {}

  private NestedOut slimNestedPrune(OptCtx ctx, Closure cl) {
    if (cl.body() == null) {
      // Pre-sized from the free count (see Note [B3 Opt Pass Throughput]).
      Set<String> refs = new HashSet<>((cl.free().size() * 2) + 1);
      for (Ident f : cl.free()) {
        refs.add(f.key());
      }
      return new NestedOut(cl, refs, new HashSet<>(refs));
    }
    // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
    Map<String, Integer> tScope = new HashMap<>((cl.args().size() * 2) + 1);
    for (Binder a : cl.args()) {
      scopeAdd(tScope, a.id().key());
    }
    Set<String> bodyT = new HashSet<>();
    Set<String> bodyE = new HashSet<>();
    Expr body = slimUsed(ctx, cl.body(), tScope, bodyT, new HashMap<>(), bodyE);
    return new NestedOut(finishClosure(ctx, cl, body, bodyT), bodyT, bodyE);
  }

  /**
   * Prune {@code cl.free()} against the collected uses and rebuild when
   * anything changed. Fires the same statistics as before.
   *
   * <p>Note [Duplicate free keys]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A repeated key in {@code free} addresses the same environment slot:
   * every lookup in this IR is keyed by {@link Ident#key()}, so keeping
   * both copies would allocate a dead slot at every closure creation
   * while contributing no distinct binding. The prune below therefore
   * keeps only the first used occurrence of each key. Inputs carrying a
   * duplicate are already refused by {@link JstgVerify} (rule: no
   * duplicate free variable), so the dedupe never legitimizes a shape
   * the verifier accepted unchanged; it simply stops this pass from
   * faithfully reproducing a dead slot the use analysis already proved
   * redundant whenever the duplicated key is live. Dead duplicates drop
   * with their key exactly as before.
   */
  private Closure finishClosure(OptCtx ctx, Closure cl, Expr body, Set<String> used) {
    if (cl.free().isEmpty()) {
      if (body == cl.body()) {
        return cl;
      }
      return new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
          cl.typeReps(), cl.deadEnd());
    }
    ctx.recordMatch(NAME, SLIM_ENV);
    List<Ident> kept = dedupFree(cl.free(), used);
    if (kept.size() == cl.free().size() && body == cl.body()) {
      return cl;
    }
    ctx.recordRewrite(NAME, SLIM_ENV);
    return new Closure(cl.update(), cl.ccs(), List.copyOf(kept), cl.args(), body,
        cl.typeReps(), cl.deadEnd());
  }

  /**
   * Used free entries in order, duplicate keys collapsed to their first
   * used occurrence (see Note [Duplicate free keys]). Pre-sized from the
   * free count (see Note [B3 Opt Pass Throughput]).
   */
  private static List<Ident> dedupFree(List<Ident> free, Set<String> used) {
    List<Ident> kept = new ArrayList<>(free.size());
    Set<String> seen = new HashSet<>((free.size() * 2) + 1);
    for (Ident f : free) {
      if (used.contains(f.key()) && seen.add(f.key())) {
        kept.add(f);
      }
    }
    return kept;
  }

  /**
   * Slimmed let plus its reference sets for the enclosing level.
   *
   * <p>{@code tRefs} merges into the enclosing threaded set as-is (the
   * threaded scope was carried through the walk); {@code eRefs} is
   * mention-based (fresh scope) and the caller filters it against its
   * own scope.
   */
  private record SlimResult(Expr expr, Set<String> tRefs, Set<String> eRefs) {}

  /**
   * Bottom-up let rewrite with single-pass dead-thunk pruning; returns
   * the replacement expression plus reference sets. The threaded scope
   * ({@code tScope}) is carried through right-hand-side and body walks
   * exactly as {@code collectUsed} did (restored on exit); the mention
   * analysis runs on a fresh scope mirroring the old fixpoint.
   *
   * <p>Note [Dead-thunk elimination]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~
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
   * an outer binding) also counts as live. Recursive groups instead run
   * the scalar-only reachability prune of Note [Scalar sink in rec
   * groups], and dead {@code Closure} binds in non-recursive groups
   * are removed too (see Note [Dead-closure elimination] below;
   * recursive-group closures stay). Because the dead bind is removed with
   * its references, the enclosing closure's used set genuinely shrinks
   * while every remaining reference still resolves, which is exactly what
   * {@link JstgVerify} rule 3 requires. Transitive dead chains resolve in
   * a single reverse pass: liveness propagates from the body backward,
   * and dropping is monotonic, so one pass reaches exactly the old
   * iterate-to-fixpoint set. Zero benchmark, module, symbol,
   * literal, or constant recognition: gates are purely structural.
   *
   * <p>Note [Dead-closure elimination]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~
   * A {@code Closure} bind in a non-recursive group reaches the same
   * single reverse pruning pass: when no live bind or the body mentions
   * its binder, the closure is never entered, so dropping the bind (and
   * therefore its surviving captures from the enclosing used sets)
   * preserves laziness and exception behavior exactly while shrinking
   * every enclosing environment by the dead closure's capture count.
   * Mentions propagate from the body backward exactly as for
   * constructor thunks, so a closure referenced only by a dead sibling
   * drops in the same pass, and one referenced by any surviving sibling
   * or the body stays with its captures intact. Recursive groups prune
   * closure binds by reachability instead (see Note [Dead rec-closure
   * sink]). Gates are purely structural: rhs
   * shape plus mention liveness, never names or modules.
   *
   * <p>Note [Rec-group inward used sets]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * In a recursive group every right-hand-side and body mention of a
   * group key resolves to the group binder, never to a same-keyed outer
   * capture. The threaded scope therefore gains the group keys for the
   * body walk in both group kinds, and the reference sets returned to
   * the enclosing level (used and mention alike) have the group keys
   * removed for recursive groups. Without this, {@code rec g = ...g...}
   * inside a closure capturing an outer {@code g} leaked the group key
   * into the enclosing used set and pinned the shadowed outer capture
   * in every enclosing environment; with it the shadowed capture sinks
   * while every genuine outer reference (a key that is not a group key,
   * referenced unshadowed) is kept exactly as before. No bind is
   * pruned by this rule: recursive-group binds keep the scalar-sink
   * discipline above, so liveness outcomes are unchanged and only the
   * leaked used-set entries disappear.
   */
  private SlimResult slimLetUsed(OptCtx ctx, LetE l, Map<String, Integer> tScope,
      Map<String, Integer> eScope) {
    // 1. Slim right-hand sides bottom-up, capturing per-bind references.
    // Right-hand sides never see the group keys in scope (a same-key
    // mention there can only resolve to an outer binding), exactly as the
    // inline walk did before. See Note [Dead-thunk-capture pruning].
    List<Bind> binds = new ArrayList<>(l.binds().size());
    List<Set<String>> bindT = new ArrayList<>(l.binds().size());
    List<Set<String>> bindE = new ArrayList<>(l.binds().size());
    boolean nestedChanged = false;
    for (Bind b : l.binds()) {
      if (b.rhs() instanceof Closure cl) {
        NestedOut n = slimNestedPrune(ctx, cl);
        Bind nb = n.closure() == cl ? b : new Bind(b.binder(), n.closure());
        nestedChanged |= (nb != b);
        binds.add(nb);
        bindT.add(filterScope(n.tRefs(), tScope));
        bindE.add(n.eRefs());
      } else {
        binds.add(b);
        // The per-bind sets below are only read downstream (single reverse
        // pruning pass), so binds with no constructor arguments share the
        // empty set instead of allocating two (see Note [B3 Opt Pass
        // Throughput]).
        if (b.rhs() instanceof ConRhs cr && !cr.args().isEmpty()) {
          Set<String> tLoc = new HashSet<>((cr.args().size() * 2) + 1);
          Set<String> eLoc = new HashSet<>((cr.args().size() * 2) + 1);
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v) {
              noteUsed(v.id().key(), tScope, tLoc);
              eLoc.add(v.id().key());
            }
          }
          bindT.add(tLoc);
          bindE.add(eLoc);
        } else {
          bindT.add(Set.of());
          bindE.add(Set.of());
        }
      }
    }
    // 2. Slim the body. The threaded scope gains the group keys (see
    // Note [Rec-group inward used sets]): body references to group keys
    // resolve inward in both group kinds; the mention scope stays fresh,
    // mirroring the old fixpoint.
    Set<String> bodyT = new HashSet<>();
    Set<String> bodyE = new HashSet<>();
    Map<String, Integer> bodyEScope = new HashMap<>();
    // Pre-sized from the group size (see Note [B3 Opt Pass Throughput]).
    List<String> tAdded = new ArrayList<>(l.binds().size());
    Set<String> groupKeys = new HashSet<>((l.binds().size() * 2) + 1);
    for (Bind b : l.binds()) {
      scopeAdd(tScope, b.binder().id().key());
      tAdded.add(b.binder().id().key());
      groupKeys.add(b.binder().id().key());
    }
    Expr newBody = slimUsed(ctx, l.body(), tScope, bodyT, bodyEScope, bodyE);
    for (String k : tAdded) {
      scopeRemove(tScope, k);
    }
    // 3. Single reverse pruning pass over the mention sets (non-recursive
    // groups only). See Note [Dead-thunk elimination].
    boolean prunedAny = false;
    boolean[] keep = new boolean[binds.size()];
    Arrays.fill(keep, true);
    if (!l.rec()) {
      Set<String> live = new HashSet<>(bodyE);
      for (int i = binds.size() - 1; i >= 0; i--) {
        Bind b = binds.get(i);
        // See Note [Dead-closure elimination]: closures prune beside
        // constructor thunks in non-recursive groups.
        if (b.rhs() instanceof ConRhs || b.rhs() instanceof Closure) {
          if (!live.contains(b.binder().id().key())) {
            keep[i] = false;
            prunedAny = true;
            continue;
          }
        }
        live.addAll(bindE.get(i));
      }
      if (prunedAny) {
        List<Bind> kept = new ArrayList<>(binds.size());
        for (int i = 0; i < binds.size(); i++) {
          if (keep[i]) {
            kept.add(binds.get(i));
          }
        }
        binds = kept;
      }
    } else {
      // Note [Scalar sink in rec groups]: a scalar-rep ConRhs bind in a
      // recursive group that no live bind or the body can reach (self
      // and dead-cycle mentions do not count) is dead; dropping it also
      // sinks its argument captures out of enclosing closure envs. Closure
      // binds sink by the same reachability (see Note [Dead rec-closure
      // sink]). All other binds stay and keep contributing mentions
      // (over-approx).
      // See Note [Evaluated-thunk sink in rec groups]: lifted-lane
      // candidates additionally require acyclicity within the group.
      Set<String> cyclicKeys = Set.of();
      for (int i = 0; i < binds.size(); i++) {
        Bind b = binds.get(i);
        if (isRecSinkConRhs(b) && !isScalarReps(b.binder().reps())) {
          cyclicKeys = cyclicGroupKeys(binds, bindE);
          break;
        }
      }
      Set<String> live = new HashSet<>(bodyE);
      boolean grew = true;
      while (grew) {
        grew = false;
        for (int i = 0; i < binds.size(); i++) {
          Bind b = binds.get(i);
          boolean candidate = isRecSinkCandidate(b, cyclicKeys);
          if (!candidate || live.contains(b.binder().id().key())) {
            grew |= live.addAll(bindE.get(i));
          }
        }
      }
      for (int i = 0; i < binds.size(); i++) {
        Bind b = binds.get(i);
        if (isRecSinkCandidate(b, cyclicKeys) && !live.contains(b.binder().id().key())) {
          keep[i] = false;
          prunedAny = true;
        }
      }
      if (prunedAny) {
        List<Bind> kept = new ArrayList<>(binds.size());
        for (int i = 0; i < binds.size(); i++) {
          if (keep[i]) {
            kept.add(binds.get(i));
          }
        }
        binds = kept;
      }
    }
    if (binds.isEmpty()) {
      Set<String> tRefs = new HashSet<>(bodyT);
      Set<String> eRefs = new HashSet<>(bodyE);
      if (l.rec()) {
        tRefs.removeAll(groupKeys);
        eRefs.removeAll(groupKeys);
      }
      return new SlimResult(newBody, tRefs, eRefs);
    }
    // 4. Reference sets for the enclosing level, over the surviving binds.
    Set<String> tRefs = new HashSet<>(bodyT);
    Set<String> eRefs = new HashSet<>(bodyE);
    for (int i = 0; i < bindT.size(); i++) {
      if (keep[i]) {
        tRefs.addAll(bindT.get(i));
        eRefs.addAll(bindE.get(i));
      }
    }
    // See Note [Rec-group inward used sets]: in a recursive group every
    // rhs/body mention of a group key resolves to the group binder, so
    // group keys never leak into the enclosing used/mention sets (a
    // same-keyed outer capture shadowed by the group then sinks).
    if (l.rec()) {
      tRefs.removeAll(groupKeys);
      eRefs.removeAll(groupKeys);
    }
    if (!nestedChanged && !prunedAny && newBody == l.body()) {
      return new SlimResult(l, tRefs, eRefs);
    }
    return new SlimResult(
        new LetE(l.noEscape(), l.rec(), List.copyOf(binds), newBody), tRefs, eRefs);
  }

  /** True for exactly one primitive (non-ref, non-void) rep lane. */
  private static boolean isScalarReps(List<Rep> reps) {
    return reps != null && reps.size() == 1 && reps.get(0) != null
        && !reps.get(0).isRef() && !reps.get(0).isVoid();
  }

  /*
   * Note [Evaluated-thunk sink in rec groups]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The scalar sink of Note [Scalar sink in rec groups] admitted only
   * single-lane primitive ConRhs binds as rec-group prune candidates.
   * An evaluated constructor thunk with a single lifted reference lane
   * (LIFTED/UNLIFTED/BOXED) is dead by the same reachability argument:
   * unreachable from the body and from every live bind (self/cycle
   * mentions among the unreachable set do not count), it is never
   * entered, its lazy constructor arguments are never forced, and
   * dropping it sinks exactly its argument captures out of every
   * enclosing environment — the common case, since constructor thunks
   * for pairs/lists/records ride the lifted lane, not a scalar one.
   * The lifted lane additionally requires acyclicity: a lifted bind
   * whose key reaches itself through group mentions (a self-loop or a
   * mutual cycle) is never a candidate and keeps contributing mentions
   * exactly as before, because a cyclic lifted thunk may be a
   * knot-tied lazy structure another kept bind can still observe
   * through the heap, whereas an acyclic lifted thunk unreachable from
   * every live root can only be entered through a reference that does
   * not exist. Scalar candidates keep the original discipline (dead
   * scalar cycles already sink). Candidate admission stays fail
   * closed on shape alone: exactly one
   * non-null, non-void rep lane; void, multi-lane, ADDR/VEC, and
   * unknown-rep binds are never candidates and keep contributing
   * mentions exactly as before, so a bind kept for any other reason
   * still pins everything it references. Recursive-group Closure binds
   * sink by reachability (see Note [Dead rec-closure sink]). Zero
   * benchmark, module, symbol, or constant recognition: gates are
   * purely rep-lane plus mention reachability.
   */
  /** True when {@code b} is an evaluated-thunk sink candidate in a rec group. */
  private static boolean isRecSinkConRhs(Bind b) {
    return b.rhs() instanceof ConRhs && isEvaluatedSinkReps(b.binder().reps());
  }

  /*
   * Note [Dead rec-closure sink]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A {@code Closure} bind in a recursive group joins the reachability
   * sink beside the constructor-thunk candidates: when neither the let
   * body nor any live (non-candidate or reached-candidate) bind mentions
   * its binder, the closure value is never entered — application heads,
   * variable arguments, and surviving nested capture lists are the only
   * entry paths in this IR, and the mention sets ({@code bindE}) cover
   * all three — so dropping the bind preserves laziness and exception
   * behavior exactly while sinking every capture it alone pinned out of
   * all enclosing environments (an unreachable self-recursive worker is
   * the common shape: its self-mention does not reach it from any root,
   * so the least-fixpoint liveness set never admits it). Cycles need no
   * acyclicity gate here, unlike the lifted constructor lane: a closure
   * is code plus environment, never a heap-observable knot-tied thunk,
   * so an unreachable cyclic cluster is as unenterable as an unreachable
   * acyclic one, and the fixpoint's root seeding decides membership
   * solely by reachability. A closure mentioned by any surviving bind
   * (candidate or not) or by the body stays with its captures intact.
   * Zero benchmark, module, symbol, or constant recognition: the gate is
   * rhs shape plus mention reachability only.
   */
  /** True when {@code b} carries a closure that may sink in a rec group. */
  private static boolean isRecSinkClosure(Bind b) {
    return b.rhs() instanceof Closure;
  }

  /**
   * Rec-sink candidate under the acyclicity discipline of Note
   * [Evaluated-thunk sink in rec groups]: evaluated-thunk shape, and
   * for the lifted lane only, acyclic within the group; closure binds
   * are candidates by reachability alone (see Note [Dead rec-closure
   * sink]).
   */
  private static boolean isRecSinkCandidate(Bind b, Set<String> cyclicKeys) {
    return isRecSinkClosure(b) || (isRecSinkConRhs(b)
        && (isScalarReps(b.binder().reps()) || !cyclicKeys.contains(b.binder().id().key())));
  }

  /**
   * Group keys lying on a mention cycle, by repeated leaf trimming:
   * a bind whose mentions touch no remaining group key leaves the set
   * (acyclic residue), and the survivors are exactly the keys that
   * reach themselves through group mentions. Computed only when a
   * lifted-lane candidate is present.
   */
  private static Set<String> cyclicGroupKeys(List<Bind> binds, List<Set<String>> bindE) {
    Set<String> remaining = new HashSet<>((binds.size() * 2) + 1);
    Map<String, Set<String>> mentions = new HashMap<>((binds.size() * 2) + 1);
    for (int i = 0; i < binds.size(); i++) {
      String key = binds.get(i).binder().id().key();
      remaining.add(key);
      mentions.put(key, bindE.get(i));
    }
    boolean trimmed = true;
    while (trimmed) {
      trimmed = false;
      for (String key : new ArrayList<>(remaining)) {
        Set<String> m = mentions.get(key);
        boolean refsRemaining = false;
        if (m != null) {
          for (String t : m) {
            if (remaining.contains(t)) {
              refsRemaining = true;
              break;
            }
          }
        }
        if (!refsRemaining) {
          remaining.remove(key);
          trimmed = true;
        }
      }
    }
    return remaining;
  }

  /** True for one scalar lane or one lifted reference lane; false otherwise. */
  private static boolean isEvaluatedSinkReps(List<Rep> reps) {
    if (reps == null || reps.size() != 1 || reps.get(0) == null) {
      return false;
    }
    if (isScalarReps(reps)) {
      return true;
    }
    Rep rep = reps.get(0);
    if (!rep.isRef() || rep.isVoid()) {
      return false;
    }
    return switch (rep.kind()) {
      case LIFTED, UNLIFTED, BOXED -> true;
      default -> false;
    };
  }

  /** Keys of {@code refs} not shadowed by the current scope. */
  private static Set<String> filterScope(Set<String> refs, Map<String, Integer> scope) {
    if (refs.isEmpty() || scope.isEmpty()) {
      return new HashSet<>(refs);
    }
    Set<String> out = new HashSet<>();
    for (String k : refs) {
      if (!scope.containsKey(k)) {
        out.add(k);
      }
    }
    return out;
  }

  /**
   * Fused bottom-up rewrite plus use collection; returns the rewritten
   * expression, accumulating every referenced key (unshadowed against
   * {@code tScope}) into {@code tUsed} and every mention (unshadowed
   * against {@code eScope}) into {@code eUsed}.
   *
   * <p>The two scopes mirror the two walks this fusion replaces:
   * {@code tScope} threads the enclosing binders exactly as
   * {@code collectUsed} did (seeded with the closure formals), while
   * {@code eScope} mirrors the dead-thunk mention analysis (reset to
   * empty at every let level by {@link #slimLetUsed}). Reference
   * positions are identical in both: application heads, variable
   * arguments, and nested capture lists.
   */
  private Expr slimUsed(OptCtx ctx, Expr e, Map<String, Integer> tScope, Set<String> tUsed,
      Map<String, Integer> eScope, Set<String> eUsed) {
    if (e instanceof App a) {
      noteUsed(a.fun().key(), tScope, tUsed);
      noteUsed(a.fun().key(), eScope, eUsed);
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id().key(), tScope, tUsed);
          noteUsed(v.id().key(), eScope, eUsed);
        }
      }
      return e;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id().key(), tScope, tUsed);
          noteUsed(v.id().key(), eScope, eUsed);
        }
      }
      return e;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id().key(), tScope, tUsed);
          noteUsed(v.id().key(), eScope, eUsed);
        }
      }
      return e;
    }
    if (e instanceof LitE) {
      // No variable references.
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = slimUsed(ctx, c.scrut(), tScope, tUsed, eScope, eUsed);
      scopeAdd(tScope, c.binder().id().key());
      scopeAdd(eScope, c.binder().id().key());
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        for (Binder b : a.binders()) {
          scopeAdd(tScope, b.id().key());
          scopeAdd(eScope, b.id().key());
        }
        Expr rhs = slimUsed(ctx, a.rhs(), tScope, tUsed, eScope, eUsed);
        for (Binder b : a.binders()) {
          scopeRemove(tScope, b.id().key());
          scopeRemove(eScope, b.id().key());
        }
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      scopeRemove(tScope, c.binder().id().key());
      scopeRemove(eScope, c.binder().id().key());
      if (scrut == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      SlimResult r = slimLetUsed(ctx, l, tScope, eScope);
      tUsed.addAll(r.tRefs());
      for (String k : r.eRefs()) {
        noteUsed(k, eScope, eUsed);
      }
      return r.expr();
    }
    if (e instanceof TickE t) {
      Expr inner = slimUsed(ctx, t.body(), tScope, tUsed, eScope, eUsed);
      if (inner == t.body()) {
        return e;
      }
      return new TickE(t.tick(), inner);
    }
    return e;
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
