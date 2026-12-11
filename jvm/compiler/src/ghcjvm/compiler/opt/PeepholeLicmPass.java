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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;

/**
 * Wave 28B + 29C pass ({@code "peephole-licm"}): sound post-STG
 * {@code Doc -> Doc} simplifications and loop-invariant {@code CaseE}
 * hoisting/unswitching.
 *
 * <ol>
 *   <li><b>Known-constructor &amp; evaluated-scrutinee {@code CaseE} folding.</b>
 *       Folds {@code case} over manifest {@code ConRhs}/{@code ConE} bindings AND
 *       over variables already scrutinized in an enclosing {@code alg} {@code data}
 *       alternative (standard STG evaluated-variable CSE).</li>
 *   <li><b>Dead unused local {@code LetE} pruning.</b> Drops unreferenced pure
 *       {@code ConRhs} / {@code Closure} bindings.</li>
 *   <li><b>Unconditional loop-header {@code CaseE} hoisting
 *       ({@code licm-header-case}).</b> Hoists a single-constructor {@code alg}
 *       {@code CaseE} on a loop-invariant variable out of the root of an
 *       immediately-entered {@code LetE} {@code rec} loop, preserving exact
 *       call-by-need strictness while keeping unboxed fields in registers across
 *       iterations.</li>
 *   <li><b>1-iteration guarded loop unswitching ({@code licm-branch-case}).</b>
 *       When a small recursive loop's continuation arm forces a loop-invariant
 *       single-constructor variable (e.g. {@code case seed of I# s -> ... go ...}
 *       guarded by {@code i < calls}), specializes a hot inner loop clone inside
 *       that arm where the variable's constructor fields are already unboxed,
 *       keeping 0-iteration laziness intact while running iterations {@code 1..N-1}
 *       with zero boxed forces or {@code Dispatcher} bounces.</li>
 *   <li><b>Loop-invariant multi-arm {@code prim} guard unswitching
 *       ({@code licm-prim-guard}).</b> When a small recursive loop cases a
 *       loop-invariant unboxed scrutinee with one {@code default} (hot) arm
 *       and literal (cold) arms (e.g. GHC's {@code remInt#} divisor guard
 *       {@code case d# of -1# -> ...; 0# -> divZeroError; default -> ...}
 *       inside a filter worker), specializes a guard-free hot inner loop
 *       clone inside the hot arm; cold arms keep the original loop, so
 *       laziness and cold-path behavior are unchanged.</li>
 *   <li><b>Loop-invariant total primop float ({@code licm-primop-float}).</b>
 *       A pure zero-argument thunk bound at the top of a recursive loop
 *       body whose body is one total bitwise/shift/arithmetic Int#/Word#
 *       primop over loop-invariant operands floats to a preheader above
 *       the loop (see Note [Loop-invariant alloc float-out]); quot/rem
 *       thunks and loop-variant operands stay put. Order-predicate and
 *       total conversion thunks float the same way
 *       ({@code licm-compare-float}): an invariant {@code seed <# bound}
 *       or {@code word2Int# w} compare/reinterpretation is computed once
 *       in the preheader instead of once per iteration. Invariant unboxed
 *       projection reads ({@code licm-unboxed-read-float}) -- a
 *       single-arm case returning one unboxed field/binder -- float
 *       the same way, so a per-iteration unpack of an invariant boxed
 *       value becomes one preheader read.</li>
 *   <li>Canonical {@code Integer} zero-divisor guard folding
 *       ({@code nonzero-int-guard-fold}). A {@code case m of default -> D;
 *       IS x -> case x of default -> R; 0# -> divZeroError/overflowError}
 *       guard folds to its default arm once {@code m} is a known-nonzero
 *       {@code Integer}; the inner check folds whenever the divisor is known
 *       nonzero. Nonzero facts flow from non-{@code IS} arms, the inner
 *       non-zero arm itself, {@code IP}/{@code IN} arms, specialized hot loops,
 *       and single-bind {@code let-no-escape} joins reached from both
 *       non-diverging guard arms.</li>
 *   <li>Single-call {@code let-no-escape} join inlining
 *       ({@code lne-single-inline}). A non-recursive single-bind
 *       {@code jumped-to} join referenced exactly once by a saturated tail
 *       call is beta-reduced in place with freshened binders.</li>
 *   <li>Guarded 1-iteration loop unswitching on loop-invariant {@code Integer}
 *       divisors ({@code licm-nonzero-int}). When a guarded loop body checks a
 *       loop-invariant divisor, a specialized {@code go_nz} loop with the
 *       divisor marked known-nonzero is hoisted over the guard, preserving
 *       0-iteration laziness while later iterations skip the check.</li>
 *   <li>GHC {@code -O2} {@code modInt#} sign-adjustment tower folding
 *       ({@code rem-sign-adjust-zero}). On the {@code default} arm of
 *       {@code case remInt#(x, d) of r#} the final {@code case +#(r#, s8) of
 *       mod# { lit:0 -> dead; default -> live }} always takes the live arm,
 *       so the whole tower folds to it once its binders occur nowhere in the
 *       live arm (an {@code ==#}/{@code /=#} final comparison folds too).</li>
 *   <li>Value-form {@code mod} sign-negation folding
 *       ({@code neg-sign-shift-fold}). The {@code remInt#} value-use adjust
 *       prefix {@code case <#(x#, 0) of s1 -> case andI#(s1, 1) of s2 ->
 *       case -#(0, s2) of s3 -> ...} computes {@code x < 0 ? -1 : 0} and
 *       folds to one {@code case uncheckedIShiftRA#(x#, 63) of s3 -> ...},
 *       reusing the {@code s3} binder downstream.</li>
 *   <li>Variable-alias {@code CaseE} folding
 *       ({@code case-var-alias-fold}). A single-{@code default}-arm
 *       {@code case v of wb { default -> BODY }} over a bare variable of
 *       unboxed non-{@code void} representation is just an alias bind, so it
 *       folds to {@code BODY[wb := v]}. This recovers the redundant
 *       re-scrutiny GHC leaves behind divisor-guard and unboxing towers,
 *       shrinking small recursive loops enough for
 *       {@code licm-branch-case} to unswitch their loop-invariant
 *       unpacks.</li>
 *   <li>Redundant prim guard collapse ({@code redundant-prim-guard}) and
 *       tick-wrapped header projections. In the {@code default} arm of a
 *       {@code prim} case on a bare variable, a nested {@code prim} case on
 *       the same variable whose literal arms were all already dispatched
 *       by the outer case collapses to its {@code default} arm
 *       (see Note [Loop-invariant projection hoist] in
 *       {@code LoopBodyNormalizePass}); ticks around the loop-header case
 *       of rule 3 peel for the match and re-wrap the loop body.</li>
 * </ol>
 *
 * <p>W34U-V2 Gate-2: the single-arm case-of-case float was removed after
 * paired 5-fork warm measurement showed it regressing
 * {@code ffi-downcall-upcall:unsafe-downcall} (same-host A/B 4.60x with
 * the float vs 3.87x without, Temurin warm). The
 * {@link #simplifyCloneBody} local cleanup (known-constructor fold plus
 * dead-let pruning) stays: it never floats across case scopes.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the worker-inline walkers and sweep lists are
 * lazy prefix-copies (unchanged nodes share the input lists), and the
 * harvest/census/extension scratch sets are pre-sized from their known
 * bounds. Every rewrite decision is unchanged.
 */
public final class PeepholeLicmPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "peephole-licm";

  private static final int MAX_HEADER_HOISTS = 4;
  private static final int MAX_UNSWITCH_DEPTH = 2;
  private static final int MAX_NZ_UNSWITCH_DEPTH = 4;
  private static final int MAX_UNSWITCH_SPINE_DEPTH = 4;
  private static final int MAX_NZ_SPINE_DEPTH = 7;
  private static final int MAX_UNSWITCH_NODES = 160;
  /**
   * Maximum arms of one loop-invariant {@code prim} guard
   * ({@code licm-prim-guard}): one {@code default} (hot) arm plus at most
   * three literal (cold) arms, so a single unswitch adds exactly one loop
   * clone however many cold paths the guard distinguishes.
   */
  private static final int MAX_PRIM_GUARD_ARMS = 4;
  /**
   * Total Int#/Word# primops whose thunk binds may float out of a loop
   * ({@code licm-primop-float}): bitwise, shift, and arithmetic lanes that
   * cannot bottom. {@code quot}/{@code rem} are deliberately absent. The
   * order predicates and the total bit-reinterpret / width conversions
   * are total for the same reason (unboxed inputs are already evaluated
   * values, and no comparison or reinterpretation can bottom), so an
   * invariant compare/conversion thunk floats under
   * {@code licm-compare-float}; see Note [Loop-invariant alloc float-out].
   */
  private static final Set<String> LICM_TOTAL_PRIMOPS = Set.of(
      "+#", "-#", "*#", "negateInt#", "andI#", "orI#", "xorI#", "notI#",
      "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
      "==#", "/=#", "<#", "<=#", ">#", ">=#",
      "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#", "not#",
      "uncheckedShiftL#", "uncheckedShiftRL#",
      "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
      "int2Word#", "word2Int#", "intToInt64#", "int64ToWord64#",
      "word32ToWord#", "wordToWord32#", "word8ToWord#", "wordToWord8#",
      // W292 length reads: array/ByteArray sizes are fixed at allocation
      // (mutable arrays never resize), so a sizeof read over an already
      // evaluated array value cannot bottom and is safe to share.
      "sizeofArray#", "sizeofMutableArray#", "sizeofSmallArray#",
      "sizeofSmallMutableArray#", "sizeofByteArray#", "sizeofMutableByteArray#");

  /**
   * Compare/conversion subset of {@link #LICM_TOTAL_PRIMOPS}, attributed
   * to {@code licm-compare-float} when one of these thunks is the reason
   * a loop body floated. Order predicates yield Int# {@code 1}/{@code 0};
   * conversions reinterpret or narrow/widen bits. Neither can bottom.
   */
  private static final Set<String> LICM_COMPARE_CONV_PRIMOPS = Set.of(
      "==#", "/=#", "<#", "<=#", ">#", ">=#",
      "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
      "int2Word#", "word2Int#", "intToInt64#", "int64ToWord64#",
      "word32ToWord#", "wordToWord32#", "word8ToWord#", "wordToWord8#");

  private int freshSeq;
  private Set<String> takenKeys;
  private Map<String, ConInfo> topEnv;
  /**
   * W34F: resolved {@code integerToInt#} external and {@code IS}
   * constructor for the {@code integer-mod-pow2-ring} lowering. Null
   * when the document does not declare them (fail-closed); set in
   * {@link #apply} alongside {@code topEnv}.
   */
  private Ident curIntegerToInt;
  private Ident curIntegerIS;

  /**
   * Wave 34Q fast-path kill switch: {@code -Dghcjvm.w34q.disable=true}
   * skips the {@code neg-sign-shift-fold} rule so the disabled pipeline is
   * exactly the pre-W34Q behavior for A/B comparison.
   */
  private static boolean w34qDisabled() {
    return "true".equalsIgnoreCase(System.getProperty("ghcjvm.w34q.disable", "false"));
  }
  private Set<String> totalTopKeys;
  private Map<String, Integer> totalTopArities;
  /**
   * W28F-3E: eligible small non-recursive top-level workers for {@code
   * inline-loop-worker} (phase 2 of {@link #apply}, over rewritten
   * bindings). Null outside that phase.
   */
  private Map<String, Closure> loopWorkers;

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    freshSeq = 0;
    takenKeys = collectDocKeys(doc);
    // Cold top-env build lives out of line so the hot entry stays small
    // enough to inline (see the C2 budget pins in
    // PerfOptCseSimplB3Check).
    topEnv = buildTopEnv(doc);
    curIntegerToInt = findIntegerExternal(doc, "integerToInt#");
    curIntegerIS = findIntegerConstructor(doc, "IS");
    computeTotalTopBindings(doc, topEnv.keySet());
    pendingPow2Top.clear();
    // See Note [Identity-stable no-op passes] in JstgOpt: keep the input
    // group (and the document) identically when nothing fired, so the
    // pipeline skips the carry/verify bookkeeping walks. Both rewrite
    // helpers return the input bind identically on a no-fire bind, and
    // inlineLoopWorkers returns the input list identically when it
    // changes nothing, so reference comparison is exact here.
    /*
     * Note [Lazy group rebuild cse-simpl-b3]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * Phase 1 used to allocate a fresh bind list per top-level group even
     * when the simplifier came back identical, so a trigger-free document
     * paid one backing array per group per pass. The walk now reuses the
     * input bind list until the first rewritten bind and copies only
     * then; reference comparison stays exact and every rewrite decision
     * is unchanged.
     */
    // Cold phase-1 group walk lives out of line so the hot entry stays
    // small enough to inline (see the C2 budget pins in
    // PerfOptCseSimplB3Check).
    TopGroups phase1 = rewriteTopGroups(ctx, doc);
    List<Item> items = phase1.items();
    boolean changed = phase1.changed();
    if (!pendingPow2Top.isEmpty()) {
      items.add(new BindGroup(false, List.copyOf(pendingPow2Top)));
      pendingPow2Top.clear();
      changed = true;
    }
    // W28F-3E phase 2: inline small non-recursive workers into recursive
    // loop bodies (top-level Rec groups and nested rec lets) over the
    // rewritten bindings, then redrive the simplifier on each result.
    List<Item> inlined = inlineLoopWorkers(ctx, items);
    changed |= inlined != items;
    takenKeys = null;
    topEnv = null;
    curIntegerToInt = null;
    curIntegerIS = null;
    totalTopKeys = null;
    totalTopArities = null;
    loopWorkers = null;
    // See Note [Identity-stable no-op passes] in JstgOpt.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(inlined),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /**
   * Cold top-level constructor environment of {@link #apply}: pure move,
   * no decision change.
   */
  private static Map<String, ConInfo> buildTopEnv(Doc doc) {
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
    return top;
  }

  /**
   * Cold phase-1 group walk of {@link #apply}: pure move, no decision
   * change. The per-group bind lists stay lazy (see Note [Lazy group
   * rebuild cse-simpl-b3]).
   */
  private record TopGroups(List<Item> items, boolean changed) {}

  private TopGroups rewriteTopGroups(OptCtx ctx, Doc doc) {
    List<Item> items = new ArrayList<>();
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        // See Note [Lazy group rebuild cse-simpl-b3].
        List<Bind> binds = null;
        boolean groupChanged = false;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind b = src.get(i);
          Bind nb = outlineNestedPow2(ctx, rewriteTopBind(ctx, b));
          if (nb != b && binds == null) {
            binds = new ArrayList<>(src.subList(0, i));
          }
          if (binds != null) {
            binds.add(nb);
          }
          groupChanged |= nb != b;
        }
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
        changed |= groupChanged;
      } else {
        items.add(item);
      }
    }
    return new TopGroups(items, changed);
  }

  // ---------------- W28F-3E inline-loop-worker ----------------
  //
  // Small non-recursive top-level workers inlined into recursive loop
  // bodies. A worker {@code f} is eligible when its RHS is a function
  // closure (non-updatable update, at least one formal), its body is tiny
  // (<= 24 nodes), it binds no escaping function/thunk closures itself
  // (join-point {@code jumped-to} closures inline soundly with freshening,
  // exactly the {@code $wlimb}/{$j1} shape), and it never calls itself.
  // Each recursive closure body of <= 120 nodes inlines up to 4 saturated
  // calls, both in standalone value position and as a {@code CaseE}
  // scrutinee (substituting into the scrutinee is valid JSTG, and the
  // redrive folds the resulting case-of-case/let shapes). Every local
  // binder of the inlined copy is freshened first, so multiple call sites
  // in one loop never collide.
  //
  // <p>Note [Rec-group worker harvest]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Grouping is a frontend presentation detail, not semantics: GHC/STG
  // top-level groups routinely bundle mutually independent bindings into
  // one {@code rec} group. A member whose body mentions no key bound in
  // its own group is semantically a non-recursive binding, so it harvests
  // exactly like a singleton non-{@code rec} binding (same candidate gate,
  // same freshening substitution, same budgets). Members mentioning any
  // group key stay out: inlining a (mutually) recursive binding would copy
  // a self-reference the freshening cannot discharge. Only top-level
  // groups harvest; nested groups keep their local scoping. See Note
  // [Rec-group worker harvest].
  //
  // <p>Inline targets stay loop-only: a worker inlines into a group member
  // only when that member lies on a dependency cycle inside its own group
  // (it reaches itself by following free group-key mentions, covering both
  // self-recursive loops and mutually-recursive loop nests). A member that
  // merely calls a group mate on a DAG edge (a 1-shot consumer bundled
  // into the same {@code rec} group by the frontend) is not a loop body:
  // inlining there would erase genuine non-tail calls (and their
  // {@code RETURN_POINT} return frames) outside any loop, which this
  // loop-worker pass must never do.

  /** W28F-3E: phase-2 driver over rewritten top-level bindings. */
  private List<Item> inlineLoopWorkers(OptCtx ctx, List<Item> items) {
    Map<String, Closure> workers = new LinkedHashMap<>();
    for (Item item : items) {
      if (item instanceof BindGroup g && !g.rec() && g.binds().size() == 1) {
        Bind b = g.binds().get(0);
        if (b.rhs() instanceof Closure c
            && isLoopWorkerCandidate(b.binder().id().key(), c)) {
          workers.put(b.binder().id().key(), c);
        }
      } else if (item instanceof BindGroup g && g.rec()) {
        // See Note [Rec-group worker harvest]. Pre-sized from the group
        // size (see Note [B3 Opt Pass Throughput]).
        Set<String> groupKeys = new HashSet<>((g.binds().size() * 2) + 1);
        for (Bind b : g.binds()) {
          groupKeys.add(b.binder().id().key());
        }
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c
              && isLoopWorkerCandidate(b.binder().id().key(), c)
              && mentionsNoGroupKey(c.body(), groupKeys)) {
            workers.put(b.binder().id().key(), c);
          }
        }
      }
    }
    if (workers.isEmpty()) {
      return items;
    }
    loopWorkers = workers;
    try {
      List<Item> out = new ArrayList<>(items.size());
      boolean changed = false;
      for (Item item : items) {
        if (item instanceof BindGroup g) {
          // See Note [Rec-group worker harvest]: only members on a
          // dependency cycle inside their own group are loop bodies and
          // may receive worker inlines.
          // Lazy bind list: unchanged groups share the input list (see
          // Note [B3 Opt Pass Throughput]).
          Set<String> loopKeys = g.rec() ? recursiveBindKeys(g.binds()) : Set.of();
          List<Bind> src = g.binds();
          List<Bind> binds = null;
          boolean gChanged = false;
          for (int i = 0, n = src.size(); i < n; i++) {
            Bind b = src.get(i);
            Bind nb = inlineInTopBind(ctx, loopKeys.contains(b.binder().id().key()), b);
            gChanged |= nb != b;
            if (binds != null) {
              binds.add(nb);
            } else if (nb != b) {
              binds = new ArrayList<>(src.subList(0, i));
              binds.add(nb);
            }
          }
          out.add(gChanged
              ? new BindGroup(g.rec(), binds == null ? src : List.copyOf(binds)) : item);
          changed |= gChanged;
        } else {
          out.add(item);
        }
      }
      return changed ? out : items;
    } finally {
      loopWorkers = null;
    }
  }

  /**
   * W28F-3E + W29H: keys of the group members lying on a dependency cycle
   * inside their own group (each member maps to the group keys mentioned
   * free in its closure body; a member is a loop body exactly when it
   * reaches itself). Covers self-recursive loops and mutually-recursive
   * loop nests; a member calling a group mate on a DAG edge stays out, so
   * its genuine non-tail calls (and {@code RETURN_POINT} frames) survive.
   * See Note [Rec-group worker harvest].
   * See Note [Single-pass free keys].
   */
  private static Set<String> recursiveBindKeys(List<Bind> binds) {
    // Pre-sized from the group size (see Note [B3 Opt Pass Throughput]).
    Set<String> groupKeys = new HashSet<>((binds.size() * 2) + 1);
    for (Bind b : binds) {
      groupKeys.add(b.binder().id().key());
    }
    Map<String, Set<String>> mentions = new LinkedHashMap<>((binds.size() * 2) + 1);
    for (Bind b : binds) {
      Set<String> edge = new HashSet<>((binds.size() * 2) + 1);
      if (b.rhs() instanceof Closure c) {
        // One free-key sweep per body replaces one occursFree scan per
        // group key; the collected edges match exactly.
        for (String free : freeKeys(c.body())) {
          if (groupKeys.contains(free)) {
            edge.add(free);
          }
        }
      }
      mentions.put(b.binder().id().key(), edge);
    }
    Set<String> recursive = new HashSet<>((binds.size() * 2) + 1);
    for (String key : mentions.keySet()) {
      Set<String> seen = new HashSet<>((mentions.size() * 2) + 1);
      List<String> work = new ArrayList<>(mentions.getOrDefault(key, Set.of()));
      while (!work.isEmpty()) {
        String cur = work.remove(work.size() - 1);
        if (cur.equals(key)) {
          recursive.add(key);
          break;
        }
        if (seen.add(cur)) {
          work.addAll(mentions.getOrDefault(cur, Set.of()));
        }
      }
    }
    return recursive;
  }

  /** W28F-3E: inline workers into one top-level closure body. */
  private Bind inlineInTopBind(OptCtx ctx, boolean inlineWorkers, Bind b) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Expr body = c.body();
    boolean changed = false;
    if (inlineWorkers) {
      Expr inlined = tryInlineLoopWorkerBody(ctx, body);
      if (inlined != body) {
        body = inlined;
        changed = true;
      }
    }
    Expr nested = inlineInNestedRecLets(ctx, body);
    if (nested != body) {
      body = nested;
      changed = true;
    }
    if (!changed) {
      return b;
    }
    Map<String, Ident> scope = new LinkedHashMap<>();
    for (Binder a : c.args()) {
      if (a.id().isLocal()) {
        scope.put(a.id().key(), a.id());
      }
    }
    body = syncLocalClosureFrees(body, scope);
    Closure nc =
        new Closure(c.update(), c.ccs(), c.free(), c.args(), body,
            c.typeReps(), c.deadEnd());
    return new Bind(b.binder(), nc);
  }

  /**
   * W28F-3E: walk an expression for nested {@code rec} lets and inline
   * workers into each recursive closure body (up to 4 sites each), with
   * free-list maintenance for the newly referenced worker frees.
   */
  private Expr inlineInNestedRecLets(OptCtx ctx, Expr e) {
    if (e instanceof LetE l) {
      // See Note [Rec-group worker harvest]: nested loop bodies are the
      // let members on a dependency cycle inside their own group; 1-shot
      // members bundled into the same rec let keep their calls.
      // Lazy bind list: unchanged lets share the input list (see Note [B3
      // Opt Pass Throughput]).
      Set<String> loopKeys = l.rec() ? recursiveBindKeys(l.binds()) : Set.of();
      List<Bind> src = l.binds();
      List<Bind> binds = null;
      boolean changed = false;
      for (int i = 0, n = src.size(); i < n; i++) {
        Bind b = src.get(i);
        Bind nb = b;
        if (b.rhs() instanceof Closure c) {
          if (l.rec() && loopKeys.contains(b.binder().id().key())) {
            Expr inlined = tryInlineLoopWorkerBody(ctx, c.body());
            if (inlined != c.body()) {
              nb = new Bind(b.binder(), withExtendedFrees(c, inlined));
            }
          } else if (!l.rec()) {
            Expr inner = inlineInNestedRecLets(ctx, c.body());
            if (inner != c.body()) {
              nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                  c.args(), inner, c.typeReps(), c.deadEnd()));
            }
          }
        }
        changed |= nb != b;
        if (binds != null) {
          binds.add(nb);
        } else if (nb != b) {
          binds = new ArrayList<>(src.subList(0, i));
          binds.add(nb);
        }
      }
      Expr body = inlineInNestedRecLets(ctx, l.body());
      changed |= body != l.body();
      if (!changed) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof CaseE c) {
      Expr scrut = inlineInNestedRecLets(ctx, c.scrut());
      // Lazy alt list: unchanged cases share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt a = caseAlts.get(i);
        Expr rhs = inlineInNestedRecLets(ctx, a.rhs());
        boolean rhsChanged = rhs != a.rhs();
        changed |= rhsChanged;
        if (alts != null) {
          alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
        } else if (rhsChanged) {
          alts = new ArrayList<>(caseAlts.subList(0, i));
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof TickE t) {
      Expr body = inlineInNestedRecLets(ctx, t.body());
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * W28F-3E: inline up to 4 saturated worker calls in one recursive closure
   * body and redrive the simplifier so the resulting case/let shapes fold.
   * Returns the original body when no site fires or the body is too large.
   */
  private Expr tryInlineLoopWorkerBody(OptCtx ctx, Expr body) {
    if (loopWorkers == null || loopWorkers.isEmpty()) {
      return body;
    }
    if (astNodes(body) > 160) {
      return body;
    }
    int[] budget = {4};
    Expr inlined = inlineWorkerCalls(ctx, body, budget);
    if (inlined == body) {
      return body;
    }
    return rewriteExpr(ctx, inlined, Map.of(), Map.of(), Set.of(), 0);
  }

  /**
   * W28F-3E: rewrite saturated worker calls (standalone or {@code CaseE}
   * scrutinee position) with freshened, substituted worker bodies.
   */
  private Expr inlineWorkerCalls(OptCtx ctx, Expr e, int[] budget) {
    if (budget[0] <= 0) {
      return e;
    }
    if (e instanceof App app) {
      Closure w = loopWorkers.get(app.fun().key());
      if (w != null && app.args().size() == w.args().size()) {
        Expr inlined = inlineWorkerAtSite(app.args(), w);
        if (inlined != null) {
          budget[0]--;
          ctx.recordMatch(NAME, "inline-loop-worker");
          ctx.recordRewrite(NAME, "inline-loop-worker");
          return inlined;
        }
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = c.scrut();
      Expr newScrut = scrut;
      if (scrut instanceof App app) {
        Closure w = loopWorkers.get(app.fun().key());
        if (w != null && budget[0] > 0 && app.args().size() == w.args().size()) {
          Expr inlined = inlineWorkerAtSite(app.args(), w);
          if (inlined != null) {
            budget[0]--;
            ctx.recordMatch(NAME, "inline-loop-worker");
            ctx.recordRewrite(NAME, "inline-loop-worker");
            newScrut = inlined;
          }
        }
      } else {
        newScrut = inlineWorkerCalls(ctx, scrut, budget);
      }
      // Lazy alt list: unchanged cases share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = newScrut != scrut;
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt a = caseAlts.get(i);
        Expr rhs = inlineWorkerCalls(ctx, a.rhs(), budget);
        boolean rhsChanged = rhs != a.rhs();
        changed |= rhsChanged;
        if (alts != null) {
          alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
        } else if (rhsChanged) {
          alts = new ArrayList<>(caseAlts.subList(0, i));
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (!changed) {
        return c;
      }
      return new CaseE(newScrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Nested closure bodies are separate units; only the straight-line
      // loop body inlines here.
      Expr body = inlineWorkerCalls(ctx, l.body(), budget);
      if (body == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), l.binds(), body);
    }
    if (e instanceof TickE t) {
      Expr body = inlineWorkerCalls(ctx, t.body(), budget);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * W28F-3E: freshen every local binder of the worker body, then substitute
   * the call args for its formals. Null when substitution cannot be sound.
   */
  private Expr inlineWorkerAtSite(List<Arg> callArgs, Closure w) {
    Closure fresh = alphaCloneClosure(w, Map.of());
    if (fresh == null) {
      return null;
    }
    Expr body = flattenSingleArgTailJoin(fresh.body());
    Map<String, Arg> sub = new HashMap<>();
    List<Binder> fargs = fresh.args();
    for (int i = 0; i < fargs.size(); i++) {
      sub.put(fargs.get(i).id().key(), callArgs.get(i));
    }
    return Substitution.apply(sub, body);
  }

  /**
   * W28F-3E: convert {@code let-no-escape j (x :: primRep) = jBody in outer}
   * where every tail of {@code outer} jumps to {@code j arg} into
   * {@code case outer[j arg -> arg] of x { default -> jBody }} so inlined
   * workers introduce zero local join closures into {@code $jvmDirect} loops.
   */
  private static Expr flattenSingleArgTailJoin(Expr e) {
    if (!(e instanceof LetE l) || !l.noEscape() || l.rec() || l.binds().size() != 1) {
      return e;
    }
    Bind jb = l.binds().get(0);
    if (!(jb.rhs() instanceof Closure jc) || !"jumped-to".equals(jc.update())
        || jc.args().size() != 1) {
      return e;
    }
    Binder xb = jc.args().get(0);
    if (xb.reps() == null || xb.reps().size() != 1
        || xb.reps().get(0).isRef() || xb.reps().get(0).isVoid()) {
      return e;
    }
    String jKey = jb.binder().id().key();
    if (occursFree(jc.body(), jKey, Set.of(xb.id().key()))) {
      return e;
    }
    Expr flatOuter = rewriteTailJumpsToArg(l.body(), jKey, Set.of());
    if (flatOuter == null) {
      return e;
    }
    return new CaseE(flatOuter, xb, new AltType("prim", 0, null, xb.reps().get(0)),
        List.of(new Alt("default", null, null, List.of(), jc.body())));
  }

  private static Expr rewriteTailJumpsToArg(Expr e, String jKey, Set<String> shadowed) {
    if (e instanceof TickE t) {
      Expr b = rewriteTailJumpsToArg(t.body(), jKey, shadowed);
      return b == null ? null : new TickE(t.tick(), b);
    }
    if (e instanceof App a) {
      if (shadowed.contains(a.fun().key()) || !a.fun().key().equals(jKey)
          || a.args().size() != 1 || argsFree(a.args(), jKey, shadowed)) {
        return null;
      }
      Arg arg = a.args().get(0);
      if (arg instanceof VarArg va) {
        return new App(va.id(), List.of());
      }
      if (arg instanceof LitArg la) {
        return new LitE(la.lit());
      }
      return null;
    }
    if (e instanceof CaseE c) {
      if (occursFree(c.scrut(), jKey, shadowed)) {
        return null;
      }
      Set<String> armShadow = new HashSet<>(shadowed);
      armShadow.add(c.binder().id().key());
      List<Alt> out = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Set<String> altShadow = new HashSet<>(armShadow);
        for (Binder bd : a.binders()) {
          altShadow.add(bd.id().key());
        }
        Expr nr = rewriteTailJumpsToArg(a.rhs(), jKey, altShadow);
        if (nr == null) {
          return null;
        }
        out.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), nr));
      }
      return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(out));
    }
    return null;
  }

  /** W28F-3E: eligibility for loop-worker inlining. */
  private static boolean isLoopWorkerCandidate(String key, Closure cl) {
    // "N" is the spec tag for a non-updatable function closure; the
    // pipeline spells it "reentrant".
    if (!"N".equals(cl.update()) && !"reentrant".equals(cl.update())) {
      return false;
    }
    if (cl.args().isEmpty()) {
      return false;
    }
    if (astNodes(cl.body()) > 64) {
      return false;
    }
    if (hasClosureInLet(cl.body())) {
      return false;
    }
    return !occursFree(cl.body(), key, new HashSet<>());
  }

  /**
   * See Note [Rec-group worker harvest]: true when {@code body} mentions no
   * key bound in its own {@code rec} group (shadow-aware via {@link
   * #occursFree}, which tracks case/alt/let binders). The worker's own key
   * is among the group keys, so self-mention is refused here as well.
   */
  private static boolean mentionsNoGroupKey(Expr body, Set<String> groupKeys) {
    // See Note [Single-pass free keys]: one free-key sweep answers for
    // every group key exactly as one occursFree scan per key would.
    return Collections.disjoint(freeKeys(body), groupKeys);
  }

  /** W28F-3E: true when a non-join closure is bound inside any let. */
  private static boolean hasClosureInLet(Expr e) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          // Join points (jumped-to) are case-merge binders, not escaping
          // functions: they inline soundly with the freshening above
          // (the $wlimb/$j1 shape). Anything else stays out of line.
          if (!"jumped-to".equals(c.update())) {
            return true;
          }
          if (hasClosureInLet(c.body())) {
            return true;
          }
        }
      }
      return hasClosureInLet(l.body());
    }
    if (e instanceof CaseE c) {
      if (hasClosureInLet(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasClosureInLet(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof TickE t) {
      return hasClosureInLet(t.body());
    }
    return false;
  }

  /** W28F-3E: node count of an expression (binders and args included). */
  private static int astNodes(Expr e) {
    if (e instanceof App a) {
      return 1 + a.args().size();
    }
    if (e instanceof ConE c) {
      return 1 + c.args().size();
    }
    if (e instanceof OpE o) {
      return 1 + o.args().size();
    }
    if (e instanceof LitE) {
      return 1;
    }
    if (e instanceof TickE t) {
      return 1 + astNodes(t.body());
    }
    if (e instanceof CaseE c) {
      int n = 2 + astNodes(c.scrut());
      for (Alt a : c.alts()) {
        n += 1 + a.binders().size() + astNodes(a.rhs());
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 1;
      for (Bind b : l.binds()) {
        n += 1;
        if (b.rhs() instanceof Closure c) {
          n += c.args().size() + astNodes(c.body());
        } else if (b.rhs() instanceof ConRhs cr) {
          n += cr.args().size();
        }
      }
      return n + astNodes(l.body());
    }
    return 1;
  }

  /*
   * Note [Single-sweep free extension cse-simpl-b3]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Extending a nested closure's free list used to run one full
   * scope-aware {@link #occursFree} scan of the rewritten body per
   * candidate capture (the closure's own frees plus every worker free),
   * so inlining into a body of size n with m candidates cost O(m*n)
   * full walks. {@link #freeKeys} mirrors {@code occursFree} exactly
   * (same reference positions, same shadowing, stored capture lists
   * included), and both take the formal keys as the seed scope, so
   * {@code occursFree(body, k, argKeys)} holds exactly when {@code
   * freeKeys(body)} contains {@code k} outside {@code argKeys}. One
   * sweep now answers every candidate in O(1) each; the extended free
   * lists (and hence every verifier decision) are unchanged.
   */
  /**
   * W28F-3E: extend a nested closure's free list with newly referenced
   * worker frees (pruning dead entries), keeping verifier-accepted lists.
   */
  private Closure withExtendedFrees(Closure c, Expr newBody) {
    Set<String> argKeys = argKeySet(c.args());
    // See Note [Single-sweep free extension cse-simpl-b3]: one sweep
    // replaces one occursFree scan per candidate capture.
    // Pre-sized from the free/list counts (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> free = freeKeys(newBody);
    List<Ident> frees = new ArrayList<>(c.free().size() + free.size());
    Set<String> have = new HashSet<>((c.free().size() + free.size()) * 2 + 1);
    for (Ident f : c.free()) {
      if (!argKeys.contains(f.key()) && free.contains(f.key()) && have.add(f.key())) {
        frees.add(f);
      }
    }
    if (loopWorkers != null) {
      // Cold worker-free merge lives out of line (see the C2 budget pins
      // in PerfOptCseSimplB3Check); pure move, no decision change.
      addWorkerFrees(loopWorkers.values(), argKeys, free, frees, have);
    }
    if (frees.equals(c.free())) {
      return new Closure(c.update(), c.ccs(), c.free(), c.args(), newBody,
          c.typeReps(), c.deadEnd());
    }
    return new Closure(c.update(), c.ccs(), List.copyOf(frees), c.args(), newBody,
        c.typeReps(), c.deadEnd());
  }

  /**
   * Cold worker-free merge of {@link #withExtendedFrees}: pure move, no
   * decision change.
   */
  private static void addWorkerFrees(Iterable<Closure> workers, Set<String> argKeys,
      Set<String> free, List<Ident> frees, Set<String> have) {
    for (Closure w : workers) {
      for (Ident f : w.free()) {
        if (f.isLocal() && !argKeys.contains(f.key()) && !have.contains(f.key())
            && free.contains(f.key())) {
          frees.add(f);
          have.add(f.key());
        }
      }
    }
  }

  private record ConInfo(Ident con, List<Arg> args) {}

  private record BoxPrimThunk(
      Ident srcVar, Ident con, OpE op, String xKey, AltType primAltType) {}

  private Bind rewriteTopBind(OptCtx ctx, Bind b) {
    if (b.rhs() instanceof Closure c) {
      // b82-scalar-divfold: seed the divisor-guard evaluated scope.
      Set<String> seed = new HashSet<>();
      for (Binder a : c.args()) {
        if (isEvaluatedWordBinder(a)) {
          seed.add(a.id().key());
        }
      }
      Expr pre = foldDivNegOneGuards(ctx, c.body(), seed);
      Expr body = rewriteExpr(ctx, pre, Map.of(), Set.of(), 0);
      if (body != c.body()) {
        Map<String, Ident> scope = new LinkedHashMap<>();
        for (Binder a : c.args()) {
          if (a.id().isLocal()) {
            scope.put(a.id().key(), a.id());
          }
        }
        body = syncLocalClosureFrees(body, scope);
        Closure nc = new Closure(c.update(), c.ccs(), List.of(), c.args(), body,
            c.typeReps(), c.deadEnd());
        return new Bind(b.binder(), nc);
      }
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, ConInfo> env, int unswitchDepth) {
    return rewriteExpr(ctx, e, env, Map.of(), Set.of(), unswitchDepth);
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, ConInfo> env,
      Set<String> knownNonZero, int unswitchDepth) {
    return rewriteExpr(ctx, e, env, Map.of(), knownNonZero, unswitchDepth);
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, ConInfo> env,
      Map<String, BoxPrimThunk> boxThunks, Set<String> knownNonZero, int unswitchDepth) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), env, boxThunks, knownNonZero, unswitchDepth);
      NonZeroGuard guard = matchNonZeroGuard(c, scrut);
      if (guard != null) {
        return rewriteNonZeroGuard(ctx, c, guard, scrut, env, boxThunks,
            knownNonZero, unswitchDepth);
      }
      // Lazy alt list: unchanged case nodes share the input list instead
      // of paying one ArrayList plus one copy per visited case.
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Expr rhs = rewriteExpr(ctx, a.rhs(), envForAlt(env, c, scrut, a),
            boxThunksForAlt(boxThunks, c, a), nzForAlt(knownNonZero, c, scrut, a),
            unswitchDepth);
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          changed = true;
        }
      }
      CaseE rebuilt = changed
          ? new CaseE(scrut, c.binder(), c.altType(),
              alts == null ? c.alts() : List.copyOf(alts))
          : c;
      rebuilt = collapseRedundantPrimGuards(ctx, rebuilt);
      Expr ringFolded = tryFoldIntegerModPow2Ring(ctx, rebuilt, env);
      if (ringFolded != null) {
        return ringFolded;
      }
      Expr folded = tryFoldCase(ctx, rebuilt, env, boxThunks);
      if (folded == null) {
        Expr aliasFolded = tryFoldVarAliasCase(ctx, rebuilt);
        if (aliasFolded != null) {
          return aliasFolded;
        }
        Expr remFolded = tryFoldRemSignAdjustZero(ctx, rebuilt);
        if (remFolded != null) {
          return remFolded;
        }
        Expr negFolded = tryFoldNegSignShift(ctx, rebuilt);
        return negFolded != null ? negFolded : rebuilt;
      }
      for (int i = 0; i < 8 && folded instanceof CaseE fc; i++) {
        Expr again = tryFoldCase(ctx, fc, env, boxThunks);
        if (again == null) {
          break;
        }
        folded = again;
      }
      return folded;
    }
    if (e instanceof LetE l) {
      // 0. W34B sink-base-case-thunk: a floated single-use pure leaf thunk
      //    feeding exactly one base arm of a single-path recursive loop
      //    sinks back into that arm (undoes the harmful Full Laziness
      //    float-out, e.g. rb-tree-map `lvl35` into `ins`'s `E` arm).
      //    Runs before child rewrites; the sunk loop redrives below.
      if (!l.noEscape() && !l.rec() && l.binds().size() == 1) {
        Expr sunk = trySinkBaseCaseThunk(ctx, l);
        if (sunk != null) {
          return rewriteExpr(ctx, sunk, env, boxThunks, knownNonZero, unswitchDepth);
        }
      }
      // 1. First hoist any unconditional loop-header single-arm CaseE out of an
      //    immediately-entered LetRec loop so its unboxed fields become visible in env!
      if (l.rec() && l.binds().size() == 1) {
        Expr hoisted = tryHoistLoopHeaderCase(ctx, l);
        if (hoisted != null) {
          return rewriteExpr(ctx, hoisted, env, boxThunks, knownNonZero, unswitchDepth);
        }
      }

      Map<String, ConInfo> inner = new HashMap<>(env);
      Map<String, BoxPrimThunk> innerBox = new HashMap<>(boxThunks);
      Set<String> letBoundKeys = new HashSet<>();
      for (Bind b : l.binds()) {
        String bk = b.binder().id().key();
        letBoundKeys.add(bk);
        killShadowed(inner, bk);
        killShadowedBox(innerBox, bk);
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof ConRhs c) {
          if (!argsMentionAny(c.args(), letBoundKeys)) {
            inner.put(b.binder().id().key(), new ConInfo(c.con(), c.args()));
          }
        } else if (!l.rec() && !l.noEscape()) {
          BoxPrimThunk bt = matchBoxPrimThunk(b, letBoundKeys);
          if (bt != null) {
            innerBox.put(b.binder().id().key(), bt);
          }
        }
      }
      Map<String, ConInfo> rhsEnv = l.rec() ? inner : env;
      Map<String, BoxPrimThunk> rhsBox = l.rec() ? innerBox : boxThunks;
      Set<String> innerNz = new HashSet<>(knownNonZero);
      for (Bind b : l.binds()) {
        innerNz.remove(b.binder().id().key());
      }
      Set<String> rhsNz = l.rec() ? innerNz : knownNonZero;
      Bind singleJoin =
          (l.noEscape() && l.binds().size() == 1
              && l.binds().get(0).rhs() instanceof Closure) ? l.binds().get(0) : null;
      List<Bind> binds;
      Expr body;
      if (singleJoin != null) {
        // Guard-join nonzero propagation and single-call join inlining share
        // one body-first traversal so the join seed observes the rewritten
        // call sites.
        body = rewriteExpr(ctx, l.body(), inner, innerBox, innerNz, unswitchDepth);
        Set<String> seed = matchJoinGuardSeed(body, singleJoin.binder().id().key());
        Set<String> bindNz = new HashSet<>(rhsNz);
        bindNz.addAll(seed);
        bindNz.remove(singleJoin.binder().id().key());
        binds = List.of(rewriteBind(ctx, singleJoin, rhsEnv, rhsBox, bindNz, unswitchDepth));
        Bind nb = binds.get(0);
        if (!l.rec() && nb.rhs() instanceof Closure ncl && "jumped-to".equals(ncl.update())) {
          Expr inlined = tryInlineSingleJoin(ctx, nb, ncl, body);
          if (inlined != null) {
            return inlined;
          }
        }
      } else {
        // Lazy bind list: unchanged groups share the input list instead
        // of paying one ArrayList plus one copy per visited let.
        List<Bind> tmp = null;
        for (int bi = 0; bi < l.binds().size(); bi++) {
          Bind b = l.binds().get(bi);
          Bind nb = rewriteBind(ctx, b, rhsEnv, rhsBox, rhsNz, unswitchDepth);
          if (nb != b && tmp == null) {
            tmp = new ArrayList<>(l.binds());
          }
          if (tmp != null) {
            tmp.set(bi, nb);
          }
        }
        binds = tmp == null ? l.binds() : tmp;
        body = rewriteExpr(ctx, l.body(), inner, innerBox, innerNz, unswitchDepth);
      }
      List<Bind> pruned = pruneDead(ctx, binds, body, l.rec());
      if (pruned.isEmpty()) {
        return body;
      }
      LetE rebuilt =
          (pruned.size() != l.binds().size() || body != l.body() || bindsChanged(pruned, l.binds()))
              ? new LetE(l.noEscape(), l.rec(), List.copyOf(pruned), body)
              : l;

      // 1b. W28F full-laziness float-out: hoist pure lambda-invariant lets
      // out of immediately-nested non-recursive closures (e.g. `modulus`
      // over outer-bound `bits` bound inside `\seed -> ...`). Thunk
      // allocation is pure, so sharing it across applications is sound;
      // only provably total RHSs float (potentially-throwing bindings such
      // as `2 ^ bits` on a negative `bits` stay put and ride the O(1)
      // `pow2` intrinsic + cache instead, keeping laziness exception-exact).
      if (!rebuilt.rec() && !rebuilt.noEscape()) {
        LetE floated = tryFloatLambdaInvariants(ctx, rebuilt);
        if (floated != null) {
          return floated;
        }
      }

      // 1c. Loop-invariant alloc float-out (licm-loop-alloc-float): hoist
      // pure constructor cells bound at the top of a recursive loop body to
      // a preheader above the loop (see Note [Loop-invariant alloc
      // float-out]). Redriven through rewriteExpr so the shrunk loop
      // re-enters the header-case/unswitch gates in the same pass run; the
      // inner loop no longer binds the floated keys, so the rule cannot
      // refire on its own output.
      if (rebuilt.rec() && rebuilt.binds().size() == 1) {
        Expr floated = tryFloatLoopInvariantAllocs(ctx, rebuilt);
        if (floated != null) {
          return rewriteExpr(ctx, floated, env, boxThunks, knownNonZero, unswitchDepth);
        }
      }

      // 2. Guarded 1-iteration loop unswitching on small recursive loops whose
      //    continuation arm forces a loop-invariant single-constructor variable.
      //    W28F Stage-3D: re-drive rewriting over a successful unswitch (same
      //    depth, at most 4 fires per visit) so a freshly specialized inner
      //    loop (go_hot/go_nz) gets its own spine walk in the same pass run.
      //    Each fire consumes its trigger (self-calls redirect inward, so the
      //    recursion check fails on re-match) and all rules preserve
      //    0-iteration laziness, so the chain terminates with strictly fewer
      //    unprocessed triggers per iteration.
      if (rebuilt.rec() && rebuilt.binds().size() == 1 && unswitchDepth < MAX_NZ_UNSWITCH_DEPTH) {
        LetE cur = rebuilt;
        for (int i = 0; i < 4; i++) {
          LetE unswitched = tryUnswitchBranchCase(ctx, cur, inner, innerNz, unswitchDepth);
          if (unswitched == null) {
            return cur;
          }
          Expr redriven = rewriteExpr(ctx, unswitched, env, boxThunks, knownNonZero, unswitchDepth);
          if (!(redriven instanceof LetE rl) || !rl.rec() || rl.binds().size() != 1) {
            return redriven;
          }
          cur = rl;
        }
        return cur;
      }
      return rebuilt;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), env, boxThunks, knownNonZero, unswitchDepth);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  // ---------------- W34B sink-base-case-thunk ----------------
  //
  // GHC's Full Laziness floats a leaf thunk out of a recursive loop even
  // when the loop visits the thunk's arm at most once per call (rb-tree-map:
  // `lvl35` floated out of `ins`, allocating one `Thunk` per `ins` call and
  // aborting `Main.ins$jvmDirect` at `E -> lvl35`). When the floated thunk
  // is pure, tiny, used exactly once (in tail/arm-result position of one
  // base arm), and the loop is single-path (at most one recursive call per
  // execution path), sinking the thunk body back into that arm is exactly
  // evaluation-order identical and removes the allocation (and the abort).
  //
  // All gates are 100% fail-closed: any shape deviation returns null and
  // the site is left untouched.

  /** Total scalar primops allowed in a sunk thunk body (no state/IO/div-by-zero). */
  private static final Set<String> SINK_TOTAL_PRIMOPS = Set.of(
      "+#", "-#", "*#", "negateInt#",
      "==#", "/=#", "<#", "<=#", ">#", ">=#",
      "andI#", "orI#", "xorI#", "notI#",
      "and#", "or#", "xor#", "not#",
      "plusWord#", "minusWord#", "timesWord#",
      "plusWord64#", "minusWord64#", "timesWord64#",
      "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
      "eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#",
      "intToWord#", "wordToInt#", "intToInt64#", "int64ToInt#",
      "wordToWord64#", "word64ToWord#",
      "narrow8Int#", "narrow16Int#", "narrow32Int#",
      "narrow8Word#", "narrow16Word#", "narrow32Word#",
      "extend8Int#", "extend16Int#", "extend32Int#",
      "extend8Word#", "extend16Word#", "extend32Word#",
      "chr#", "ord#", "eqChar#", "neChar#", "gtChar#", "geChar#", "ltChar#", "leChar#",
      "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "negateFloat#",
      "eqFloat#", "neFloat#", "gtFloat#", "geFloat#", "ltFloat#", "leFloat#",
      "plusDouble#", "minusDouble#", "timesDouble#", "divideDouble#", "negateDouble#",
      "eqDouble#", "neDouble#", "gtDouble#", "geDouble#", "ltDouble#", "leDouble#");

  /** 0-arg error-raising calls forbidden in a sunk thunk body. */
  private static final Set<String> SINK_ERROR_FUNS =
      Set.of("divZeroError", "overflowError", "error", "undefined", "absentError");

  /**
   * W34B {@code sink-base-case-thunk}: {@code let t = <pure leaf thunk> in
   * {@code let rec f ... in <body invoking f at most once>}} rewrites to the
   * {@code rec} let with {@code t}'s body spliced at its single use site.
   * Returns null unless every soundness gate holds.
   */
  private Expr trySinkBaseCaseThunk(OptCtx ctx, LetE l) {
    Bind tb = l.binds().get(0);
    if (!(tb.rhs() instanceof Closure thunkCl) || !thunkCl.args().isEmpty()
        || !"updatable".equals(thunkCl.update())) {
      return null;
    }
    String thunkKey = tb.binder().id().key();
    if (astNodes(thunkCl.body()) > 32
        || !isPureSinkableThunkBody(thunkCl.body(), thunkKey)) {
      return null;
    }
    Expr inner = l.body();
    List<String> ticks = new ArrayList<>();
    while (inner instanceof TickE t) {
      ticks.add(t.tick());
      inner = t.body();
    }
    if (!(inner instanceof LetE recLet) || !recLet.rec() || recLet.noEscape()
        || recLet.binds().size() != 1) {
      return null;
    }
    Bind rb = recLet.binds().get(0);
    if (!(rb.rhs() instanceof Closure recCl) || recCl.args().isEmpty()) {
      return null;
    }
    String recKey = rb.binder().id().key();
    // The thunk must not reference itself or the recursive function.
    if (countKeyRefs(thunkCl.body(), thunkKey) != 0
        || countKeyRefs(thunkCl.body(), recKey) != 0) {
      return null;
    }
    // The entry body must not mention the thunk at all, must invoke the
    // recursive function at most once per path, and must not capture it.
    if (countKeyRefs(recLet.body(), thunkKey) != 0) {
      return null;
    }
    if (maxRecCalls(recLet.body(), recKey, null, Set.of()) > 1) {
      return null;
    }
    // The thunk must not be shadowed by the loop formals, and its single
    // use must be a 0-arg tail/arm-result application.
    for (Binder a : recCl.args()) {
      if (a.id().key().equals(thunkKey)) {
        return null;
      }
    }
    ThunkSite site = findThunkAppSite(recCl.body(), thunkKey);
    if (site == null || site.goodCount != 1 || site.bad) {
      return null;
    }
    Set<String> thunkFreeKeys = new HashSet<>();
    for (Ident f : thunkCl.free()) {
      thunkFreeKeys.add(f.key());
    }
    for (String b : site.pathBinders) {
      if (thunkFreeKeys.contains(b)) {
        return null;
      }
    }
    // Single-path base-arm proof on the loop body.
    if (maxRecCalls(recCl.body(), recKey, thunkKey, Set.of()) > 1) {
      return null;
    }
    Expr cloned = alphaCloneExpr(thunkCl.body(), Map.of());
    if (cloned == null) {
      return null;
    }
    Expr newBody = spliceThunkAppSite(recCl.body(), thunkKey, cloned);
    if (newBody == null) {
      return null;
    }
    Set<String> argKeys = argKeySet(recCl.args());
    List<Ident> newFree = new ArrayList<>();
    Set<String> have = new HashSet<>();
    for (Ident f : recCl.free()) {
      if (!f.key().equals(thunkKey) && have.add(f.key())) {
        newFree.add(f);
      }
    }
    for (Ident f : thunkCl.free()) {
      if (f.key().equals(thunkKey) || argKeys.contains(f.key())) {
        continue;
      }
      if (have.add(f.key())) {
        newFree.add(f);
      }
    }
    Closure newRecCl = new Closure(recCl.update(), recCl.ccs(), List.copyOf(newFree),
        recCl.args(), newBody, recCl.typeReps(), recCl.deadEnd());
    Expr out = new LetE(recLet.noEscape(), recLet.rec(),
        List.of(new Bind(rb.binder(), newRecCl)), recLet.body());
    for (int i = ticks.size() - 1; i >= 0; i--) {
      out = new TickE(ticks.get(i), out);
    }
    ctx.recordMatch(NAME, "sink-base-case-thunk");
    ctx.recordRewrite(NAME, "sink-base-case-thunk");
    return out;
  }

  /**
   * W34B: true when a thunk body is a pure sinkable leaf: only
   * {@code CaseE}/{@code ConE}/{@code LitE}/{@code TickE}, non-recursive
   * {@code ConRhs}-only {@code LetE}s, total scalar primops, and 0-arg
   * applications of locals/tops. No closures, no calls with args, no errors.
   */
  private boolean isPureSinkableThunkBody(Expr e, String thunkKey) {
    if (e instanceof CaseE c) {
      if (!isPureSinkableThunkBody(c.scrut(), thunkKey)) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!isPureSinkableThunkBody(a.rhs(), thunkKey)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      if (l.rec()) {
        return false;
      }
      for (Bind b : l.binds()) {
        if (!(b.rhs() instanceof ConRhs)) {
          return false;
        }
      }
      return isPureSinkableThunkBody(l.body(), thunkKey);
    }
    if (e instanceof TickE t) {
      return isPureSinkableThunkBody(t.body(), thunkKey);
    }
    if (e instanceof ConE || e instanceof LitE) {
      return true;
    }
    if (e instanceof OpE o) {
      return "primop".equals(o.op().k()) && SINK_TOTAL_PRIMOPS.contains(o.op().name());
    }
    if (e instanceof App a) {
      if (!a.args().isEmpty() || SINK_ERROR_FUNS.contains(a.fun().name())) {
        return false;
      }
      if (a.fun().isLocal()) {
        return true;
      }
      return (topEnv != null && topEnv.containsKey(a.fun().key()))
          || (totalTopKeys != null && totalTopKeys.contains(a.fun().key()));
    }
    return false;
  }

  /** W34B: total textual occurrences of {@code key} in binding-ish positions. */
  private static int countKeyRefs(Expr e, String key) {
    int[] n = {0};
    countKeyRefsInto(e, key, n);
    return n[0];
  }

  private static void countKeyRefsInto(Expr e, String key, int[] n) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        n[0]++;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n[0]++;
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n[0]++;
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n[0]++;
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      countKeyRefsInto(c.scrut(), key, n);
      if (c.binder().id().key().equals(key)) {
        n[0]++;
      }
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          if (b.id().key().equals(key)) {
            n[0]++;
          }
        }
        countKeyRefsInto(a.rhs(), key, n);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(key)) {
          n[0]++;
        }
        if (b.rhs() instanceof Closure c) {
          for (Ident f : c.free()) {
            if (f.key().equals(key)) {
              n[0]++;
            }
          }
          for (Binder a : c.args()) {
            if (a.id().key().equals(key)) {
              n[0]++;
            }
          }
          countKeyRefsInto(c.body(), key, n);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && v.id().key().equals(key)) {
              n[0]++;
            }
          }
        }
      }
      countKeyRefsInto(l.body(), key, n);
      return;
    }
    if (e instanceof TickE t) {
      countKeyRefsInto(t.body(), key, n);
    }
  }

  /**
   * W34B: path-max recursive-call count with the single-path base-arm proof.
   * Returns the path-max call count, or {@code 2} (refuse) when any gate
   * fails. With non-null {@code thunkKey}, arms mentioning the thunk must be
   * call-free and the scrutinee must not mention it.
   */
  private static int maxRecCalls(Expr e, String recKey, String thunkKey, Set<String> shadow) {
    if (e instanceof App a) {
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadow.contains(v.id().key())
            && (v.id().key().equals(recKey)
                || (thunkKey != null && v.id().key().equals(thunkKey)))) {
          return 2;
        }
      }
      if (!shadow.contains(a.fun().key()) && a.fun().key().equals(recKey)) {
        return 1;
      }
      return 0;
    }
    if (e instanceof ConE c) {
      return argsHaveRecOrThunk(c.args(), recKey, thunkKey, shadow) ? 2 : 0;
    }
    if (e instanceof OpE o) {
      return argsHaveRecOrThunk(o.args(), recKey, thunkKey, shadow) ? 2 : 0;
    }
    if (e instanceof CaseE c) {
      int mScrut = maxRecCalls(c.scrut(), recKey, thunkKey, shadow);
      if (mScrut > 1) {
        return 2;
      }
      if (thunkKey != null && !shadow.contains(thunkKey)
          && occursFree(c.scrut(), thunkKey, shadow)) {
        return 2;
      }
      Set<String> inner = new HashSet<>(shadow);
      inner.add(c.binder().id().key());
      int best = 0;
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        int mAlt = maxRecCalls(a.rhs(), recKey, thunkKey, alt);
        if (mAlt > 1) {
          return 2;
        }
        if (thunkKey != null && !alt.contains(thunkKey)
            && occursFree(a.rhs(), thunkKey, alt)) {
          if (mScrut != 0 || mAlt != 0) {
            return 2;
          }
        }
        best = Math.max(best, mAlt);
      }
      return Math.min(2, mScrut + best);
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          if (thunkKey == null) {
            Set<String> inner = new HashSet<>(shadow);
            if (l.rec()) {
              for (Bind sb : l.binds()) {
                inner.add(sb.binder().id().key());
              }
            }
            for (Binder a : c.args()) {
              inner.add(a.id().key());
            }
            if (occursFree(c.body(), recKey, inner)) {
              return 2;
            }
          } else {
            // Strict mode: no nested closures at all in the loop body.
            return 2;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsHaveRecOrThunk(cr.args(), recKey, thunkKey, shadow)) {
            return 2;
          }
        }
      }
      Set<String> bodyShadow = new HashSet<>(shadow);
      for (Bind b : l.binds()) {
        bodyShadow.add(b.binder().id().key());
      }
      return maxRecCalls(l.body(), recKey, thunkKey, bodyShadow);
    }
    if (e instanceof TickE t) {
      return maxRecCalls(t.body(), recKey, thunkKey, shadow);
    }
    return 0;
  }

  private static boolean argsHaveRecOrThunk(
      List<Arg> args, String recKey, String thunkKey, Set<String> shadow) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !shadow.contains(v.id().key())
          && (v.id().key().equals(recKey)
              || (thunkKey != null && v.id().key().equals(thunkKey)))) {
        return true;
      }
    }
    return false;
  }

  /** W34B: outcome of the single-use-site search for a floated thunk. */
  private static final class ThunkSite {
    int goodCount;
    boolean bad;
    List<String> pathBinders = List.of();
  }

  /**
   * W34B: locate the single 0-arg tail/arm-result application of
   * {@code thunkKey} in a loop body. Result positions are alternative
   * right-hand sides, {@code LetE} bodies and {@code TickE} bodies;
   * scrutinees, call arguments and closure captures are failures.
   */
  private static ThunkSite findThunkAppSite(Expr e, String thunkKey) {
    ThunkSite site = new ThunkSite();
    findThunkAppSiteInto(e, thunkKey, new ArrayList<>(), new HashSet<>(), true, site);
    return site;
  }

  private static void findThunkAppSiteInto(Expr e, String thunkKey,
      List<String> path, Set<String> shadow, boolean inResult, ThunkSite site) {
    if (e instanceof App a) {
      boolean funIsThunk =
          a.fun().key().equals(thunkKey) && !shadow.contains(thunkKey);
      if (funIsThunk) {
        if (inResult && a.args().isEmpty()) {
          site.goodCount++;
          site.pathBinders = List.copyOf(path);
        } else {
          site.bad = true;
        }
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(thunkKey)
            && !shadow.contains(thunkKey)) {
          site.bad = true;
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(thunkKey)
            && !shadow.contains(thunkKey)) {
          site.bad = true;
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(thunkKey)
            && !shadow.contains(thunkKey)) {
          site.bad = true;
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      findThunkAppSiteInto(c.scrut(), thunkKey, path, shadow, false, site);
      Set<String> inner = new HashSet<>(shadow);
      inner.add(c.binder().id().key());
      List<String> innerPath = new ArrayList<>(path);
      innerPath.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        List<String> altPath = new ArrayList<>(innerPath);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
          altPath.add(b.id().key());
        }
        findThunkAppSiteInto(a.rhs(), thunkKey, altPath, alt, true, site);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> rhsShadow = new HashSet<>(shadow);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsShadow.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsShadow);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          if (occursFree(c.body(), thunkKey, inner)) {
            site.bad = true;
          }
          for (Ident f : c.free()) {
            if (f.key().equals(thunkKey) && !rhsShadow.contains(thunkKey)) {
              site.bad = true;
            }
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && v.id().key().equals(thunkKey)
                && !rhsShadow.contains(thunkKey)) {
              site.bad = true;
            }
          }
        }
      }
      Set<String> bodyShadow = new HashSet<>(shadow);
      List<String> bodyPath = new ArrayList<>(path);
      for (Bind b : l.binds()) {
        bodyShadow.add(b.binder().id().key());
        bodyPath.add(b.binder().id().key());
      }
      findThunkAppSiteInto(l.body(), thunkKey, bodyPath, bodyShadow, true, site);
      return;
    }
    if (e instanceof TickE t) {
      findThunkAppSiteInto(t.body(), thunkKey, path, shadow, inResult, site);
    }
  }

  /**
   * W34B: replace the single result-position 0-arg application of
   * {@code thunkKey} with {@code replacement}. Returns null unless exactly
   * one site is replaced.
   */
  private static Expr spliceThunkAppSite(Expr e, String thunkKey, Expr replacement) {
    int[] n = {0};
    Expr out = spliceThunkAppSiteInto(e, thunkKey, replacement, true, n);
    return out != null && n[0] == 1 ? out : null;
  }

  private static Expr spliceThunkAppSiteInto(
      Expr e, String thunkKey, Expr replacement, boolean inResult, int[] n) {
    if (e instanceof App a) {
      if (a.fun().key().equals(thunkKey) && inResult && a.args().isEmpty()) {
        n[0]++;
        return replacement;
      }
      return e;
    }
    if (e instanceof CaseE c) {
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = false;
      for (Alt a : c.alts()) {
        Expr rhs = spliceThunkAppSiteInto(a.rhs(), thunkKey, replacement, true, n);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed
          ? new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts)) : c;
    }
    if (e instanceof LetE l) {
      Expr body = spliceThunkAppSiteInto(l.body(), thunkKey, replacement, true, n);
      if (body == null) {
        return null;
      }
      return body == l.body() ? l
          : new LetE(l.noEscape(), l.rec(), l.binds(), body);
    }
    if (e instanceof TickE t) {
      Expr body = spliceThunkAppSiteInto(t.body(), thunkKey, replacement, inResult, n);
      if (body == null) {
        return null;
      }
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private static boolean argsMentionBinder(List<Arg> args, String key) {
    for (Arg a : args) {
      if (a instanceof VarArg v && v.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static boolean argsMentionAny(List<Arg> args, Set<String> keys) {
    if (keys.isEmpty()) {
      return false;
    }
    for (Arg a : args) {
      if (a instanceof VarArg v && keys.contains(v.id().key())) {
        return true;
      }
    }
    return false;
  }

  /**
   * Remove {@code key} both as a mapped scrutinee and from any {@link ConInfo}
   * whose field arguments reference {@code key}, preventing capture when an
   * inner binder shadows an outer constructor field.
   */
  private static void killShadowed(Map<String, ConInfo> env, String key) {
    if (env.isEmpty()) {
      return;
    }
    env.remove(key);
    if (!env.isEmpty()) {
      env.entrySet().removeIf(e -> argsMentionBinder(e.getValue().args(), key));
    }
  }

  private static void killShadowedBox(Map<String, BoxPrimThunk> boxThunks, String key) {
    if (boxThunks.isEmpty()) {
      return;
    }
    boxThunks.remove(key);
    if (!boxThunks.isEmpty()) {
      boxThunks.entrySet().removeIf(e ->
          e.getValue().srcVar().key().equals(key)
              || argsMentionBinder(e.getValue().op().args(), key));
    }
  }

  private static Map<String, BoxPrimThunk> boxThunksForAlt(
      Map<String, BoxPrimThunk> boxThunks, CaseE c, Alt a) {
    if (boxThunks.isEmpty()) {
      return boxThunks;
    }
    Map<String, BoxPrimThunk> inner = new HashMap<>(boxThunks);
    killShadowedBox(inner, c.binder().id().key());
    for (Binder b : a.binders()) {
      killShadowedBox(inner, b.id().key());
    }
    return inner;
  }

  private static boolean isTotalScalarBoxPrimop(String name) {
    return switch (name) {
      case "+#", "-#", "*#", "negateInt#", "xorI#", "andI#", "orI#",
          "plusWord#", "minusWord#", "timesWord#", "xor#", "and#", "or#" -> true;
      default -> false;
    };
  }

  private static BoxPrimThunk matchBoxPrimThunk(Bind b, Set<String> letBoundKeys) {
    if (!(b.rhs() instanceof Closure cl) || !cl.args().isEmpty()) {
      return null;
    }
    if (!"updatable".equals(cl.update()) && !"single-entry".equals(cl.update())) {
      return null;
    }
    if (!(cl.body() instanceof CaseE oc) || !"alg".equals(oc.altType().t())
        || !(oc.scrut() instanceof App sv) || !sv.args().isEmpty()
        || letBoundKeys.contains(sv.fun().key()) || oc.alts().size() != 1) {
      return null;
    }
    Alt da = oc.alts().get(0);
    if (!"data".equals(da.c()) || da.con() == null || da.binders().size() != 1) {
      return null;
    }
    Binder xB = da.binders().get(0);
    if (xB.reps() == null || xB.reps().size() != 1
        || xB.reps().get(0).isRef() || xB.reps().get(0).isVoid()) {
      return null;
    }
    String xKey = xB.id().key();
    String ocBinderKey = oc.binder().id().key();
    if (!(da.rhs() instanceof CaseE pc) || !"prim".equals(pc.altType().t())
        || pc.alts().size() != 1 || !"default".equals(pc.alts().get(0).c())
        || !pc.alts().get(0).binders().isEmpty()
        || !(pc.scrut() instanceof OpE op) || !"primop".equals(op.op().k())
        || !isTotalScalarBoxPrimop(op.op().name())) {
      return null;
    }
    for (Arg oa : op.args()) {
      if (oa instanceof LitArg) {
        continue;
      }
      if (oa instanceof VarArg va) {
        String vk = va.id().key();
        if (vk.equals(xKey)) {
          continue;
        }
        if (vk.equals(ocBinderKey) || letBoundKeys.contains(vk)) {
          return null;
        }
        continue;
      }
      return null;
    }
    if (!(pc.alts().get(0).rhs() instanceof ConE ce)
        || !ce.con().key().equals(da.con().key())
        || ce.args().size() != 1
        || !(ce.args().get(0) instanceof VarArg outV)
        || !outV.id().key().equals(pc.binder().id().key())) {
      return null;
    }
    return new BoxPrimThunk(sv.fun(), da.con(), op, xKey, pc.altType());
  }

  /**
   * Build the known-constructor environment inside alternative {@code a} of
   * {@code c}: removes shadowed binders, binds {@code c.binder}, and — for a
   * {@code data} alternative over a bare variable scrutinee {@code App(v, [])} —
   * records {@code v -> Con(altBinders)} so redundant inner cases over {@code v}
   * fold away.
   */
  private Map<String, ConInfo> envForAlt(
      Map<String, ConInfo> env, CaseE c, Expr scrut, Alt a) {
    Map<String, ConInfo> inner = new HashMap<>(env);
    String cbKey = c.binder().id().key();
    killShadowed(inner, cbKey);
    Set<String> altBinderKeys = new HashSet<>();
    for (Binder b : a.binders()) {
      killShadowed(inner, b.id().key());
      altBinderKeys.add(b.id().key());
    }
    if (!"alg".equals(c.altType().t())) {
      return inner;
    }
    if ("data".equals(a.c()) && a.con() != null) {
      List<Arg> fieldArgs = new ArrayList<>(a.binders().size());
      for (Binder b : a.binders()) {
        fieldArgs.add(new VarArg(b.id()));
      }
      ConInfo altCon = new ConInfo(a.con(), List.copyOf(fieldArgs));
      if (!altBinderKeys.contains(cbKey)) {
        inner.put(cbKey, altCon);
      }
      if (scrut instanceof App s && s.args().isEmpty()) {
        String sKey = s.fun().key();
        if (!sKey.equals(cbKey) && !altBinderKeys.contains(sKey)) {
          inner.put(sKey, altCon);
        }
      }
      return inner;
    }
    ConInfo known = resolveCon(scrut, env);
    if (known != null
        && !altBinderKeys.contains(cbKey)
        && !argsMentionBinder(known.args(), cbKey)
        && !argsMentionAny(known.args(), altBinderKeys)) {
      inner.put(cbKey, known);
    }
    return inner;
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, Map<String, ConInfo> env,
      Map<String, BoxPrimThunk> boxThunks, Set<String> knownNonZero, int unswitchDepth) {
    if (b.rhs() instanceof Closure c) {
      Map<String, BoxPrimThunk> innerBox = boxThunks;
      if (!boxThunks.isEmpty() && !c.args().isEmpty()) {
        innerBox = new HashMap<>(boxThunks);
        for (Binder a : c.args()) {
          killShadowedBox(innerBox, a.id().key());
        }
      }
      Expr body = rewriteExpr(ctx, c.body(), envWithoutArgs(env, c.args()),
          innerBox, nzWithoutArgs(knownNonZero, c.args()), unswitchDepth);
      if (body != c.body()) {
        Set<String> argKeys = argKeySet(c.args());
        List<Ident> prunedFree = new ArrayList<>(c.free().size());
        for (Ident f : c.free()) {
          if (occursFree(body, f.key(), argKeys)) {
            prunedFree.add(f);
          }
        }
        return new Bind(b.binder(), new Closure(c.update(), c.ccs(), List.copyOf(prunedFree),
            c.args(), body, c.typeReps(), c.deadEnd()));
      }
    }
    return b;
  }

  private Map<String, ConInfo> envWithoutArgs(Map<String, ConInfo> env, List<Binder> args) {
    if (args.isEmpty()) {
      return env;
    }
    Map<String, ConInfo> inner = new HashMap<>(env);
    for (Binder a : args) {
      killShadowed(inner, a.id().key());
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

  /**
   * Rule 3 ({@code licm-header-case}): hoist an unconditional loop-header
   * single-constructor {@code CaseE} on a loop-invariant variable out of an
   * immediately-entered {@code LetE} {@code rec} loop (up to
   * {@link #MAX_HEADER_HOISTS} chained headers).
   */
  private Expr tryHoistLoopHeaderCase(OptCtx ctx, LetE initialLet) {
    LetE curLet = initialLet;
    List<CaseHeader> hoistedHeaders = new ArrayList<>();
    for (int h = 0; h < MAX_HEADER_HOISTS; h++) {
      if (!curLet.rec() || curLet.binds().size() != 1) {
        break;
      }
      Bind lb = curLet.binds().get(0);
      if (!(lb.rhs() instanceof Closure cl) || !isLoopFunctionClosure(cl)) {
        break;
      }
      String gKey = lb.binder().id().key();
      App entryApp = null;
      if (curLet.body() instanceof App directApp) {
        entryApp = directApp;
      } else if (!curLet.noEscape()
          && curLet.body() instanceof CaseE bodyCase
          && bodyCase.scrut() instanceof App scrutApp) {
        // Non-tail immediately-entered recursive loop: `case g(initArgs) of ...`
        // still evaluates `g(initArgs)` first when entering the `LetE`, so the
        // header `case v of ...` inside `g` is unconditional. The `!noEscape`
        // guard keeps join-point bodies conservative even though STG
        // `let-no-escape` binders never appear as a `CaseE` scrutinee.
        entryApp = scrutApp;
      } else {
        break;
      }
      if (!entryApp.fun().key().equals(gKey)
          || entryApp.args().size() != cl.args().size()) {
        break;
      }
      // See Note [Loop-invariant projection hoist]: profiling ticks around
      // the header case peel off for the match and re-wrap the substituted
      // loop body below, so per-iteration tick multiplicity is preserved.
      List<String> headerTicks = null;
      Expr headerBody = cl.body();
      while (headerBody instanceof TickE ht) {
        if (headerTicks == null) {
          headerTicks = new ArrayList<>();
        }
        headerTicks.add(ht.tick());
        headerBody = ht.body();
      }
      if (!(headerBody instanceof CaseE hc)
          || !"alg".equals(hc.altType().t())
          || hc.alts().size() != 1) {
        break;
      }
      Alt alt = hc.alts().get(0);
      if (!"data".equals(alt.c()) || alt.con() == null) {
        break;
      }
      if (!(hc.scrut() instanceof App scrutApp) || !scrutApp.args().isEmpty()) {
        break;
      }
      Ident v = scrutApp.fun();
      if (v.key().equals(gKey) || isArgKey(cl.args(), v.key())) {
        break;
      }
      ctx.recordMatch(NAME, "licm-header-case");
      Map<String, Arg> rename = new LinkedHashMap<>();
      Binder freshCb = freshBinder(hc.binder());
      rename.put(hc.binder().id().key(), new VarArg(freshCb.id()));
      List<Binder> freshAbs = new ArrayList<>(alt.binders().size());
      for (Binder ab : alt.binders()) {
        Binder fab = freshBinder(ab);
        freshAbs.add(fab);
        rename.put(ab.id().key(), new VarArg(fab.id()));
      }
      Expr newLoopBody = Substitution.apply(rename, alt.rhs());
      if (newLoopBody == null) {
        break;
      }
      if (headerTicks != null) {
        for (int t = headerTicks.size() - 1; t >= 0; t--) {
          newLoopBody = new TickE(headerTicks.get(t), newLoopBody);
        }
      }
      ctx.recordRewrite(NAME, "licm-header-case");
      hoistedHeaders.add(new CaseHeader(hc.scrut(), freshCb, hc.altType(), alt.con(), freshAbs));
      boolean stillSelfRec = occursFree(newLoopBody, gKey, argKeySet(cl.args()));
      Closure nextCl = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
          newLoopBody, cl.typeReps(), cl.deadEnd());
      curLet = new LetE(curLet.noEscape(), stillSelfRec,
          List.of(new Bind(lb.binder(), nextCl)), curLet.body());
    }
    if (hoistedHeaders.isEmpty()) {
      return null;
    }
    Expr acc = curLet;
    for (int i = hoistedHeaders.size() - 1; i >= 0; i--) {
      CaseHeader ch = hoistedHeaders.get(i);
      acc = new CaseE(ch.scrut(), ch.caseBinder(), ch.altType(),
          List.of(new Alt("data", ch.con(), null, ch.altBinders(), acc)));
    }
    return acc;
  }

  private record CaseHeader(
      Expr scrut,
      Binder caseBinder,
      ghcjvm.compiler.Jstg.AltType altType,
      Ident con,
      List<Binder> altBinders) {}

  /**
   * Rule 4 ({@code licm-branch-case}): 1-iteration guarded loop unswitching.
   * When {@code l} is a small single-binding recursive loop whose body begins
   * with a {@code CaseE} guard/unpack spine (up to
   * {@link #MAX_UNSWITCH_SPINE_DEPTH} deep, e.g. {@code case >=# i y} or
   * {@code case xs of : y ys -> case y of I# ipv -> ...}) and a recursive arm
   * forces a single-constructor {@code alg} {@code CaseE} over a loop-invariant
   * variable {@code v}, specialize a fresh inner loop {@code g_hot} inside that
   * arm where {@code v}'s fields are already bound in registers.
   */
  private LetE tryUnswitchBranchCase(
      OptCtx ctx, LetE l, Map<String, ConInfo> env, Set<String> knownNonZero,
      int unswitchDepth) {
    Bind lb = l.binds().get(0);
    if (!(lb.rhs() instanceof Closure cl) || !isLoopFunctionClosure(cl)) {
      return null;
    }
    String gKey = lb.binder().id().key();
    if (countNodes(cl.body(), MAX_UNSWITCH_NODES + 1) > MAX_UNSWITCH_NODES) {
      return null;
    }
    if (!(cl.body() instanceof CaseE)) {
      return null;
    }
    if (!allCallsSaturated(cl.body(), gKey, cl.args().size(), new HashSet<>())) {
      return null;
    }
    Set<String> baseBound = argKeySet(cl.args());
    baseBound.add(gKey);
    Map<String, ConInfo> baseEnv = new HashMap<>(envWithoutArgs(env, cl.args()));
    killShadowed(baseEnv, gKey);
    Set<String> baseNz = nzWithoutArgs(knownNonZero, cl.args());
    baseNz.remove(gKey);

    Expr newOuterBody = tryUnswitchCaseSpine(
        ctx, l.noEscape(), lb.binder(), cl, cl.body(), 0, baseBound, baseEnv, baseNz,
        unswitchDepth);
    if (newOuterBody == null) {
      return null;
    }
    boolean stillSelfRec = occursFree(newOuterBody, gKey, argKeySet(cl.args()));
    Closure newOuterCl = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
        newOuterBody, cl.typeReps(), cl.deadEnd());
    return new LetE(l.noEscape(), stillSelfRec, List.of(new Bind(lb.binder(), newOuterCl)), l.body());
  }

  private Expr tryUnswitchCaseSpine(
      OptCtx ctx,
      boolean noEscape,
      Binder gBinder,
      Closure cl,
      Expr cur,
      int spineDepth,
      Set<String> boundInsideLoop,
      Map<String, ConInfo> envAtSite,
      Set<String> nzAtSite,
      int unswitchDepth) {
    if (cur instanceof LetE spineLet) {
      if (spineDepth >= 1
          && spineDepth <= MAX_NZ_SPINE_DEPTH
          && spineLet.noEscape()
          && !spineLet.rec()
          && spineLet.binds().size() == 1
          && stripTicks(spineLet.body()) instanceof CaseE guardCase) {
        Expr unswitchedJoinNz = tryUnswitchJoinWrappedNonZeroGuard(
            ctx, noEscape, gBinder, cl, spineLet, guardCase,
            boundInsideLoop, envAtSite, nzAtSite, unswitchDepth);
        if (unswitchedJoinNz != null) {
          return unswitchedJoinNz;
        }
      }
      // Wave 30A: step through `LetE` bindings interleaved in the guard/unpack
      // spine (e.g. `case xs of : y ys -> let thunk = ... in case seed ...`).
      // Every locally bound key becomes loop-internal (an invariant scrutinee
      // `v` bound here can never be loop-invariant), and its shadowing is
      // evicted from the constructor environment.
      if (spineDepth < 1 || spineDepth >= MAX_NZ_SPINE_DEPTH) {
        return null;
      }
      if (spineLet.noEscape()) {
        for (Bind b : spineLet.binds()) {
          if (b.rhs() instanceof Closure bc) {
            Set<String> bShadow = argKeySet(bc.args());
            if (spineLet.rec()) {
              for (Bind sb : spineLet.binds()) {
                bShadow.add(sb.binder().id().key());
              }
            }
            if (occursFree(bc.body(), gBinder.id().key(), bShadow)) {
              return null;
            }
          }
        }
      }
      Set<String> innerBound = new HashSet<>(boundInsideLoop);
      Map<String, ConInfo> bodyEnv = new HashMap<>(envAtSite);
      Set<String> bodyNz = new HashSet<>(nzAtSite);
      for (Bind b : spineLet.binds()) {
        innerBound.add(b.binder().id().key());
        killShadowed(bodyEnv, b.binder().id().key());
        bodyNz.remove(b.binder().id().key());
      }
      Expr rewrittenBody = tryUnswitchCaseSpine(
          ctx, noEscape, gBinder, cl, spineLet.body(),
          spineDepth + 1, innerBound, bodyEnv, bodyNz, unswitchDepth);
      if (rewrittenBody == null) {
        return null;
      }
      return new LetE(spineLet.noEscape(), spineLet.rec(), spineLet.binds(), rewrittenBody);
    }
    if (!(cur instanceof CaseE c)) {
      return null;
    }
    // At spineDepth >= 1 (strictly under at least one loop guard / spine unpack),
    // check whether c itself is a loop-invariant single-constructor CaseE, or a
    // loop-invariant Integer zero-divisor guard.
    if (spineDepth >= 1) {
      if (unswitchDepth < MAX_UNSWITCH_DEPTH && spineDepth <= MAX_UNSWITCH_SPINE_DEPTH) {
        CaseE unswitchedHere = tryUnswitchInvariantCase(
            ctx, noEscape, gBinder, cl, c, boundInsideLoop, envAtSite, nzAtSite,
            unswitchDepth);
        if (unswitchedHere != null) {
          return unswitchedHere;
        }
        CaseE unswitchedPrim = tryUnswitchInvariantPrimCase(
            ctx, noEscape, gBinder, cl, c, boundInsideLoop);
        if (unswitchedPrim != null) {
          return unswitchedPrim;
        }
      }
      Expr unswitchedNz = tryUnswitchNonZeroGuard(
          ctx, noEscape, gBinder, cl, c, boundInsideLoop, envAtSite, nzAtSite,
          unswitchDepth);
      if (unswitchedNz != null) {
        return unswitchedNz;
      }
    }
    if (spineDepth >= MAX_NZ_SPINE_DEPTH) {
      return null;
    }
    String cbKey = c.binder().id().key();
    List<Alt> newAlts = new ArrayList<>(c.alts().size());
    boolean didUnswitch = false;
    for (Alt alt : c.alts()) {
      if (didUnswitch) {
        newAlts.add(alt);
        continue;
      }
      Set<String> armBound = new HashSet<>(boundInsideLoop);
      armBound.add(cbKey);
      Map<String, ConInfo> armEnv = new HashMap<>(envAtSite);
      killShadowed(armEnv, cbKey);
      for (Binder b : alt.binders()) {
        armBound.add(b.id().key());
        killShadowed(armEnv, b.id().key());
      }
      Set<String> armNz = nzForAlt(nzAtSite, c, c.scrut(), alt);
      Expr rewrittenRhs = tryUnswitchCaseSpine(
          ctx, noEscape, gBinder, cl, alt.rhs(), spineDepth + 1, armBound, armEnv, armNz,
          unswitchDepth);
      if (rewrittenRhs != null) {
        didUnswitch = true;
        if (c.alts().size() == 1
            && "default".equals(alt.c())
            && alt.binders().isEmpty()
            && isTotalHelperCallScrut(c.scrut())
            && !occursFree(rewrittenRhs, cbKey, Set.of())) {
          return rewrittenRhs;
        }
        newAlts.add(new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rewrittenRhs));
      } else {
        newAlts.add(alt);
      }
    }
    if (!didUnswitch) {
      return null;
    }
    return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(newAlts));
  }

  private CaseE tryUnswitchInvariantCase(
      OptCtx ctx,
      boolean noEscape,
      Binder gBinder,
      Closure cl,
      CaseE innerCase,
      Set<String> boundInsideLoop,
      Map<String, ConInfo> envAtSite,
      Set<String> nzAtSite,
      int unswitchDepth) {
    if (!"alg".equals(innerCase.altType().t()) || innerCase.alts().size() != 1) {
      return null;
    }
    Alt dataAlt = innerCase.alts().get(0);
    if (!"data".equals(dataAlt.c()) || dataAlt.con() == null) {
      return null;
    }
    if (!(innerCase.scrut() instanceof App scrutApp) || !scrutApp.args().isEmpty()) {
      return null;
    }
    Ident v = scrutApp.fun();
    if (boundInsideLoop.contains(v.key())) {
      return null;
    }
    if (!noEscape && worstCaseLanes(cl, dataAlt.binders()) > Abi.REGISTER_CAPACITY) {
      return null;
    }
    String gKey = gBinder.id().key();
    Set<String> innerShadow = new HashSet<>();
    innerShadow.add(innerCase.binder().id().key());
    Set<String> altBinderKeys = new HashSet<>();
    List<Arg> fieldArgs = new ArrayList<>(dataAlt.binders().size());
    for (Binder b : dataAlt.binders()) {
      innerShadow.add(b.id().key());
      altBinderKeys.add(b.id().key());
      fieldArgs.add(new VarArg(b.id()));
    }
    if (altBinderKeys.contains(v.key())
        || innerShadow.contains(gKey)
        || !occursFree(dataAlt.rhs(), gKey, innerShadow)) {
      return null;
    }

    ctx.recordMatch(NAME, "licm-branch-case");
    Binder gHotBinder = new Binder(
        freshLocal(gBinder.id().name() + "_hot"), gBinder.reps(), false);
    Closure clHotRaw = alphaCloneClosure(cl, Map.of(gKey, gHotBinder.id()));
    if (clHotRaw == null) {
      return null;
    }
    Map<String, ConInfo> hotEnv = new HashMap<>(envAtSite);
    killShadowed(hotEnv, innerCase.binder().id().key());
    for (String k : altBinderKeys) {
      killShadowed(hotEnv, k);
    }
    hotEnv.put(v.key(), new ConInfo(dataAlt.con(), List.copyOf(fieldArgs)));

    long foldsBefore = ctx.statsFor(NAME).counters().getOrDefault("rewrote/case-con-fold", 0L);
    Expr hotBody = rewriteExpr(
        ctx, clHotRaw.body(), envWithoutArgs(hotEnv, clHotRaw.args()),
        nzWithoutArgs(nzAtSite, clHotRaw.args()), unswitchDepth + 1);
    long foldsAfter = ctx.statsFor(NAME).counters().getOrDefault("rewrote/case-con-fold", 0L);
    if (foldsAfter <= foldsBefore) {
      return null;
    }
    Expr redirectedFirstIter;
    if (isPureGuardSpineToTarget(cl.body(), innerCase, argKeySet(cl.args()))) {
      List<Arg> callArgs = new ArrayList<>(cl.args().size());
      for (Binder b : cl.args()) {
        callArgs.add(new VarArg(b.id()));
      }
      redirectedFirstIter = new App(gHotBinder.id(), List.copyOf(callArgs));
    } else {
      redirectedFirstIter =
          Substitution.apply(Map.of(gKey, new VarArg(gHotBinder.id())), dataAlt.rhs());
    }
    if (redirectedFirstIter == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "licm-branch-case");
    boolean hotSelfRec = occursFree(hotBody, gHotBinder.id().key(), argKeySet(clHotRaw.args()));
    Closure clHot = new Closure(clHotRaw.update(), clHotRaw.ccs(), List.of(),
        clHotRaw.args(), hotBody, clHotRaw.typeReps(), clHotRaw.deadEnd());
    LetE hotLet = new LetE(noEscape, hotSelfRec, List.of(new Bind(gHotBinder, clHot)), redirectedFirstIter);
    Alt newDataAlt = new Alt(dataAlt.c(), dataAlt.con(), dataAlt.lit(), dataAlt.binders(), hotLet);
    return new CaseE(innerCase.scrut(), innerCase.binder(), innerCase.altType(), List.of(newDataAlt));
  }

  /**
   * Rule ({@code licm-prim-guard}): 1-iteration unswitching of a
   * loop-invariant multi-arm {@code prim} guard.
   *
   * <p>When a small single-binding recursive loop bodies a spine case on a
   * loop-invariant unboxed scrutinee with one {@code default} (hot) arm and
   * one or more literal (cold) arms — the canonical shape is GHC's
   * {@code remInt#}/{@code quotInt#} divisor guard ({@code case d# of
   * -1# -> ...; 0# -> divZeroError; default -> ...}) inside a
   * {@code filter}-style worker whose divisor never changes — the guard is
   * re-inspected on every iteration even though its outcome is fixed for the
   * whole invocation. The rewrite specializes the hot arm: a fresh inner
   * loop {@code g_hot} runs the loop body with the guard replaced by the
   * hot arm's right-hand side (self-calls redirected inward, the guard's
   * case binder substituted by the invariant scrutinee), and the original
   * guard's hot arm enters it on the first iteration. Cold arms keep
   * calling the original loop, so their behavior (including divergence and
   * exception order) is bit-for-bit unchanged.
   *
   * <p>Soundness gates (all fail closed):
   *
   * <ul>
   *   <li>unboxed scrutinee only ({@code prim} alternative type over a bare
   *       variable): unboxed values are always evaluated, so inspecting them
   *       has no strictness, divergence, or exception effect, and hoisting
   *       the dispatch cannot reorder any observable forcing (the spine
   *       above the guard is preserved verbatim in the clone);</li>
   *   <li>loop invariance: an outer-bound scrutinee is invariant by scope
   *       (every loop-internal binder is recorded in {@code
   *       boundInsideLoop}); a loop formal is invariant only when every
   *       self-call passes it through unchanged (or forwards the guard's
   *       own case binder, which provably equals the scrutinee);</li>
   *   <li>the hot arm drives the loop (it mentions the loop binder outside
   *       any shadowing), so the clone pays for itself; cold arms are
   *       untouched, so 0-iteration laziness and cold-path behavior are
   *       identical by construction;</li>
   *   <li>all substitutions are capture-avoiding ({@link Substitution#apply}
   *       fails closed), arm binders are empty, and the loop stays small
   *       (the caller's {@code MAX_UNSWITCH_NODES} cap plus at most {@link
   *       #MAX_PRIM_GUARD_ARMS} arms bound the single clone).</li>
   * </ul>
   *
   * <p>No benchmark, module, symbol, or literal recognition of any kind:
   * the rule keys only on alternative types, binder scope, and use counts.
   * In particular the guarded literal values are never inspected — any
   * loop-invariant unboxed multi-arm guard unswitches, whether it guards a
   * divisor, a tag, or a flag.
   */
  private CaseE tryUnswitchInvariantPrimCase(
      OptCtx ctx,
      boolean noEscape,
      Binder gBinder,
      Closure cl,
      CaseE innerCase,
      Set<String> boundInsideLoop) {
    if (!"prim".equals(innerCase.altType().t())) {
      return null;
    }
    if (!(innerCase.scrut() instanceof App scrutApp) || scrutApp.args() == null
        || !scrutApp.args().isEmpty() || scrutApp.fun() == null) {
      return null;
    }
    String vKey = scrutApp.fun().key();
    List<Alt> alts = innerCase.alts();
    if (alts == null || alts.size() < 2 || alts.size() > MAX_PRIM_GUARD_ARMS) {
      return null;
    }
    Alt hot = null;
    for (Alt a : alts) {
      if (a.binders() == null || !a.binders().isEmpty()) {
        return null;
      }
      if ("default".equals(a.c())) {
        if (hot != null) {
          return null;
        }
        hot = a;
      } else if (!"lit".equals(a.c()) || a.lit() == null) {
        return null;
      }
    }
    if (hot == null) {
      return null;
    }
    String gKey = gBinder.id().key();
    Set<String> hotShadow = new HashSet<>();
    if (innerCase.binder() != null && innerCase.binder().id() != null) {
      hotShadow.add(innerCase.binder().id().key());
    }
    if (!occursFree(hot.rhs(), gKey, hotShadow)) {
      return null;
    }
    // Loop invariance of the scrutinee (see method javadoc).
    int formalIdx = -1;
    List<Binder> formals = cl.args();
    for (int i = 0; i < formals.size(); i++) {
      Binder f = formals.get(i);
      if (f != null && f.id() != null && vKey.equals(f.id().key())) {
        formalIdx = i;
        break;
      }
    }
    String wildKey = innerCase.binder() == null || innerCase.binder().id() == null
        ? null : innerCase.binder().id().key();
    if (boundInsideLoop.contains(vKey)) {
      // A rebound formal still denotes a loop-varying value at the guard,
      // so only formals qualify, and only when the hot arm provably threads
      // the value through unchanged (see hotArmPreservesInvariant).
      if (formalIdx < 0
          || !hotArmPreservesInvariant(hot.rhs(), gKey, formals.size(), formalIdx,
              vKey, wildKey)) {
        return null;
      }
    }
    ctx.recordMatch(NAME, "licm-prim-guard");
    Ident gHotId = freshLocal(gBinder.id().name() + "_hot");
    // Two independent substitutions (fresh nodes each) so the clone and the
    // first-iteration arm never share a DAG node: the guard binder becomes
    // the invariant scrutinee, self-calls redirect into the hot loop.
    Map<String, Arg> sub = new HashMap<>();
    if (wildKey != null) {
      sub.put(wildKey, new VarArg(scrutApp.fun()));
    }
    sub.put(gKey, new VarArg(gHotId));
    Expr hotArm = Substitution.apply(sub, hot.rhs());
    Expr hotArmCopy = Substitution.apply(sub, hot.rhs());
    if (hotArm == null || hotArmCopy == null) {
      return null;
    }
    Expr hotBody = replaceCaseNode(cl.body(), innerCase, hotArmCopy);
    if (hotBody == null) {
      return null;
    }
    // rem-p2-perf-sub2x-bignum-alloc: alpha-rename the hot-loop clone's
    // formals. Reusing `cl.args()` verbatim declares two distinct binders
    // (the original loop's formals and the clone's) under identical keys,
    // breaking the key-uniqueness every key-indexed analysis downstream
    // (Substitution environments, occursFree bound sets, takenKeys
    // freshening, binder-slot codegen) assumes. The rename is
    // capture-avoiding (`Substitution.apply` fails closed); the
    // first-iteration arm keeps the original formals (it stays in the
    // original scope, so its free references still denote the original
    // loop's formals). Fails closed before recording the rewrite.
    Map<String, Arg> ren = new HashMap<>();
    List<Binder> freshArgs = new ArrayList<>(cl.args().size());
    for (Binder b : cl.args()) {
      Binder fb = freshBinder(b);
      freshArgs.add(fb);
      ren.put(b.id().key(), new VarArg(fb.id()));
    }
    Expr hotBodyRen = Substitution.apply(ren, hotBody);
    if (hotBodyRen == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "licm-prim-guard");
    boolean hotSelfRec = occursFree(hotBodyRen, gHotId.key(), argKeySet(freshArgs));
    Closure clHot = new Closure(cl.update(), cl.ccs(), List.of(), List.copyOf(freshArgs), hotBodyRen,
        cl.typeReps(), cl.deadEnd());
    Binder gHotBinder = new Binder(gHotId, gBinder.reps(), false);
    LetE hotLet =
        new LetE(noEscape, hotSelfRec, List.of(new Bind(gHotBinder, clHot)), hotArm);
    List<Alt> newAlts = new ArrayList<>(alts.size());
    for (Alt a : alts) {
      newAlts.add(a == hot
          ? new Alt(a.c(), a.con(), a.lit(), a.binders(), hotLet)
          : a);
    }
    return new CaseE(innerCase.scrut(), innerCase.binder(), innerCase.altType(),
        List.copyOf(newAlts));
  }

  /**
   * True when the hot arm provably threads the loop-invariant scrutinee
   * through unchanged, so the guard-free clone observes the same guard
   * outcome on every iteration it runs.
   *
   * <p>Two fail-closed gates. First, no binder anywhere inside the hot arm
   * may reuse a loop-meaningful key ({@code gKey}, the guard binder, or the
   * scrutinized formal): keys are unique, so every remaining occurrence
   * transparently denotes the loop-level variable and no shadow set is
   * needed. Second, every self-call in the hot arm is saturated and passes
   * either the formal itself or the guard binder (which provably equals the
   * scrutinee at every site the guard dominates) at the formal position.
   * Cold arms keep the original loop, so only the hot arm is audited.
   */
  private static boolean hotArmPreservesInvariant(Expr hotArm, String gKey, int nargs,
      int formalIdx, String formalKey, String wildKey) {
    Set<String> fenced = new HashSet<>();
    fenced.add(gKey);
    fenced.add(formalKey);
    if (wildKey != null) {
      fenced.add(wildKey);
    }
    if (bindsFencedKey(hotArm, fenced)) {
      return false;
    }
    return checkHotCalls(hotArm, gKey, nargs, formalIdx, formalKey, wildKey);
  }

  /** True when any nested binder in {@code e} reuses a fenced key. */
  private static boolean bindsFencedKey(Expr e, Set<String> fenced) {
    if (e == null) {
      return false;
    }
    if (e instanceof CaseE c) {
      if (c.binder() != null && c.binder().id() != null
          && fenced.contains(c.binder().id().key())) {
        return true;
      }
      if (bindsFencedKey(c.scrut(), fenced)) {
        return true;
      }
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          if (bd != null && bd.id() != null && fenced.contains(bd.id().key())) {
            return true;
          }
        }
        if (bindsFencedKey(a.rhs(), fenced)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder() != null && b.binder().id() != null
            && fenced.contains(b.binder().id().key())) {
          return true;
        }
        if (b.rhs() instanceof Closure cl) {
          for (Binder ba : cl.args()) {
            if (ba != null && ba.id() != null && fenced.contains(ba.id().key())) {
              return true;
            }
          }
          if (bindsFencedKey(cl.body(), fenced)) {
            return true;
          }
        }
      }
      return bindsFencedKey(l.body(), fenced);
    }
    if (e instanceof TickE t) {
      return bindsFencedKey(t.body(), fenced);
    }
    return false;
  }

  /**
   * True when every self-call in {@code e} is saturated and threads the
   * invariant (formal or guard binder) through at {@code formalIdx}.
   */
  private static boolean checkHotCalls(Expr e, String gKey, int nargs,
      int formalIdx, String formalKey, String wildKey) {
    if (e == null) {
      return true;
    }
    if (e instanceof App a) {
      if (a.fun().key().equals(gKey)) {
        if (a.args().size() != nargs || formalIdx >= a.args().size()) {
          return false;
        }
        Arg at = a.args().get(formalIdx);
        if (!(at instanceof VarArg v) || (!v.id().key().equals(formalKey)
            && (wildKey == null || !v.id().key().equals(wildKey)))) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LitE || e instanceof ConE || e instanceof OpE) {
      return true;
    }
    if (e instanceof CaseE c) {
      if (!checkHotCalls(c.scrut(), gKey, nargs, formalIdx, formalKey, wildKey)) {
        return false;
      }
      for (Alt a : c.alts()) {
        if (!checkHotCalls(a.rhs(), gKey, nargs, formalIdx, formalKey, wildKey)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl
            && !checkHotCalls(cl.body(), gKey, nargs, formalIdx, formalKey, wildKey)) {
          return false;
        }
      }
      return checkHotCalls(l.body(), gKey, nargs, formalIdx, formalKey, wildKey);
    }
    if (e instanceof TickE t) {
      return checkHotCalls(t.body(), gKey, nargs, formalIdx, formalKey, wildKey);
    }
    return true;
  }

  /**
   * Replace the exact {@code target} {@link CaseE} node (by reference) with
   * {@code replacement}, or null when the target is absent. Binders are
   * untouched; the caller substitutes the target's binder where needed.
   */
  private static Expr replaceCaseNode(Expr e, CaseE target, Expr replacement) {
    if (e == null) {
      return null;
    }
    if (e instanceof CaseE c) {
      if (c == target) {
        return replacement;
      }
      Expr scrut = replaceCaseNode(c.scrut(), target, replacement);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = replaceCaseNode(a.rhs(), target, replacement);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Expr body = replaceCaseNode(cl.body(), target, replacement);
          if (body == null) {
            return null;
          }
          if (body != cl.body()) {
            nb = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
                cl.args(), body, cl.typeReps(), cl.deadEnd()));
          }
        }
        binds.add(nb);
        changed |= nb != b;
      }
      Expr body = replaceCaseNode(l.body(), target, replacement);
      if (body == null) {
        return null;
      }
      changed |= body != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
    }
    if (e instanceof TickE t) {
      Expr body = replaceCaseNode(t.body(), target, replacement);
      if (body == null) {
        return null;
      }
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private static boolean isPureGuardSpineToTarget(
      Expr cur, CaseE target, Set<String> formalKeys) {
    while (cur instanceof TickE t) {
      cur = t.body();
    }
    if (cur == target) {
      return true;
    }
    if (!(cur instanceof CaseE c) || c.alts() == null) {
      return false;
    }
    Expr scrut = c.scrut();
    while (scrut instanceof TickE t) {
      scrut = t.body();
    }
    boolean okScrut = false;
    if (scrut instanceof App a
        && a.args() != null
        && a.args().isEmpty()
        && formalKeys.contains(a.fun().key())
        && c.alts().size() == 1
        && "default".equals(c.alts().get(0).c())) {
      okScrut = true;
    } else if (scrut instanceof OpE op
        && op.op() != null
        && "primop".equals(op.op().k())
        && "prim".equals(c.altType().t())) {
      String n = op.op().name();
      okScrut = ">=#".equals(n) || ">#".equals(n) || "<=#".equals(n)
          || "<#".equals(n) || "==#".equals(n) || "/=#".equals(n);
    }
    if (!okScrut) {
      return false;
    }
    for (Alt alt : c.alts()) {
      if (containsCaseIdentity(alt.rhs(), target)) {
        return isPureGuardSpineToTarget(alt.rhs(), target, formalKeys);
      }
    }
    return false;
  }

  private static boolean containsCaseIdentity(Expr cur, CaseE target) {
    if (cur == target) {
      return true;
    }
    if (cur instanceof TickE t) {
      return containsCaseIdentity(t.body(), target);
    }
    if (cur instanceof CaseE c && c.alts() != null) {
      for (Alt a : c.alts()) {
        if (containsCaseIdentity(a.rhs(), target)) {
          return true;
        }
      }
    }
    if (cur instanceof LetE l) {
      return containsCaseIdentity(l.body(), target);
    }
    return false;
  }

  private void computeTotalTopBindings(Doc doc, Set<String> conKeys) {
    Set<String> total = new HashSet<>(conKeys);
    Map<String, Integer> arities = new HashMap<>();
    // Worklist fixpoint over the same monotone operator: every candidate is
    // examined once up front and re-examined only when a top-level key it
    // references joins `total`. Eligibility can only flip false -> true when
    // such a key joins (every `totalTop.contains` in the predicates queries
    // a key occurring in the body, and `total` only grows), so this reaches
    // exactly the naive rescan's least fixpoint without rewalking every
    // body on every wave. Body sizes and reference sets are computed once:
    // neither depends on `total`.
    Set<String> topKeys = new HashSet<>();
    List<Bind> cands = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup g) || g.rec()) {
        continue;
      }
      for (Bind b : g.binds()) {
        topKeys.add(b.binder().id().key());
        if (b.rhs() instanceof Closure) {
          cands.add(b);
        }
      }
    }
    Map<String, Bind> byKey = new HashMap<>();
    Map<String, Integer> bodySize = new HashMap<>();
    Map<String, List<String>> rdeps = new HashMap<>();
    for (Bind b : cands) {
      String k = b.binder().id().key();
      byKey.put(k, b);
      Closure c = (Closure) b.rhs();
      bodySize.put(k, astNodes(c.body()));
      for (String ref : topRefKeys(c.body(), topKeys)) {
        rdeps.computeIfAbsent(ref, _r -> new ArrayList<>()).add(k);
      }
    }
    ArrayDeque<String> work = new ArrayDeque<>();
    for (Bind b : cands) {
      work.addLast(b.binder().id().key());
    }
    while (!work.isEmpty()) {
      String k = work.removeFirst();
      if (total.contains(k)) {
        continue;
      }
      Closure c = (Closure) byKey.get(k).rhs();
      boolean eligible;
      if (c.args().isEmpty()) {
        eligible = isTotalCafBody(c.body(), total, Set.of());
      } else if (!"updatable".equals(c.update()) && bodySize.get(k) <= 96) {
        eligible = isTotalWorkerBody(c.body(), total, argKeySet(c.args()));
        if (eligible) {
          arities.put(k, c.args().size());
        }
      } else {
        eligible = false;
      }
      if (eligible) {
        total.add(k);
        for (String d : rdeps.getOrDefault(k, List.of())) {
          if (!total.contains(d)) {
            work.addLast(d);
          }
        }
      }
    }
    totalTopKeys = total;
    totalTopArities = arities;
  }

  /**
   * Every top-level key referenced anywhere in a closure body (function
   * positions, arguments, scrutinees, nested right-hand sides). A superset
   * of the keys the totality predicates can observe, which is exactly what
   * the worklist needs: over-approximation only re-examines, never misses.
   */
  private static Set<String> topRefKeys(Expr e, Set<String> topKeys) {
    Set<String> out = new HashSet<>();
    topRefKeysInto(e, topKeys, out);
    return out;
  }

  private static void topRefKeysInto(Expr e, Set<String> topKeys, Set<String> out) {
    if (e == null) {
      return;
    }
    if (e instanceof App a) {
      if (topKeys.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      topRefArgsInto(a.args(), topKeys, out);
      return;
    }
    if (e instanceof ConE c) {
      topRefArgsInto(c.args(), topKeys, out);
      return;
    }
    if (e instanceof OpE o) {
      topRefArgsInto(o.args(), topKeys, out);
      return;
    }
    if (e instanceof LitE) {
      return;
    }
    if (e instanceof TickE t) {
      topRefKeysInto(t.body(), topKeys, out);
      return;
    }
    if (e instanceof CaseE c) {
      topRefKeysInto(c.scrut(), topKeys, out);
      for (Alt a : c.alts()) {
        topRefKeysInto(a.rhs(), topKeys, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure jc) {
          topRefKeysInto(jc.body(), topKeys, out);
        } else if (b.rhs() instanceof ConRhs cr) {
          topRefArgsInto(cr.args(), topKeys, out);
        }
      }
      topRefKeysInto(l.body(), topKeys, out);
      return;
    }
  }

  private static void topRefArgsInto(List<Arg> args, Set<String> topKeys, Set<String> out) {
    if (args == null) {
      return;
    }
    for (Arg a : args) {
      if (a instanceof VarArg va && topKeys.contains(va.id().key())) {
        out.add(va.id().key());
      }
    }
  }

  private static boolean isTotalCafBody(Expr e, Set<String> totalTop, Set<String> locals) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    if (e instanceof LitE || e instanceof ConE) {
      return true;
    }
    if (e instanceof App a) {
      if (a.args().isEmpty()) {
        return locals.contains(a.fun().key()) || totalTop.contains(a.fun().key());
      }
      return isTotalBignumFn(a.fun()) && allArgsSafe(a.args(), totalTop, locals);
    }
    if (e instanceof OpE op && op.op() != null && "primop".equals(op.op().k())) {
      String n = op.op().name();
      return ("newByteArray#".equals(n)
          || "copyAddrToByteArray#".equals(n)
          || "unsafeFreezeByteArray#".equals(n)
          || isTotalArithOrCmpPrimop(n));
    }
    if (e instanceof CaseE c && c.alts() != null && !c.alts().isEmpty()) {
      if (!isTotalCafBody(c.scrut(), totalTop, locals)) {
        return false;
      }
      Set<String> inner = new HashSet<>(locals);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> altS = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          altS.add(b.id().key());
        }
        if (!isTotalCafBody(a.rhs(), totalTop, altS)) {
          return false;
        }
      }
      return true;
    }
    return false;
  }

  private static boolean isTotalWorkerBody(Expr e, Set<String> totalTop, Set<String> scope) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    if (e instanceof LitE) {
      return true;
    }
    if (e instanceof ConE ce) {
      return allArgsSafe(ce.args(), totalTop, scope);
    }
    if (e instanceof App a) {
      if (a.args().isEmpty()) {
        return scope.contains(a.fun().key()) || totalTop.contains(a.fun().key());
      }
      if (scope.contains(a.fun().key())) {
        return allArgsSafe(a.args(), totalTop, scope);
      }
      return isTotalBignumFn(a.fun()) && allArgsSafe(a.args(), totalTop, scope);
    }
    if (e instanceof OpE op && op.op() != null && "primop".equals(op.op().k())) {
      return isTotalArithOrCmpPrimop(op.op().name())
          && allArgsSafe(op.args(), totalTop, scope);
    }
    if (e instanceof LetE l && !l.rec()) {
      Set<String> inner = new HashSet<>(scope);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof ConRhs cr) {
          if (!allArgsSafe(cr.args(), totalTop, scope)) {
            return false;
          }
          inner.add(b.binder().id().key());
        } else if (l.noEscape()
            && b.rhs() instanceof Closure jc
            && "jumped-to".equals(jc.update())) {
          Set<String> jScope = new HashSet<>(scope);
          for (Binder jb : jc.args()) {
            jScope.add(jb.id().key());
          }
          if (!isTotalWorkerBody(jc.body(), totalTop, jScope)) {
            return false;
          }
          inner.add(b.binder().id().key());
        } else {
          return false;
        }
      }
      return isTotalWorkerBody(l.body(), totalTop, inner);
    }
    if (e instanceof CaseE c && c.alts() != null && !c.alts().isEmpty()) {
      if (!isTotalWorkerBody(c.scrut(), totalTop, scope)) {
        return false;
      }
      Set<String> inner = new HashSet<>(scope);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> altS = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          altS.add(b.id().key());
        }
        if (!isTotalWorkerBody(a.rhs(), totalTop, altS)) {
          return false;
        }
      }
      return true;
    }
    return false;
  }

  private static boolean isTotalBignumFn(Ident fn) {
    if (fn == null || !"GHC.Internal.Bignum.Integer".equals(fn.module())) {
      return false;
    }
    String n = fn.name();
    return "integerAdd".equals(n) || "integerSub".equals(n) || "integerMul".equals(n);
  }

  private static boolean isTotalArithOrCmpPrimop(String n) {
    return "+#".equals(n) || "-#".equals(n) || "*#".equals(n) || "negateInt#".equals(n)
        || ">=#".equals(n) || ">#".equals(n) || "<=#".equals(n) || "<#".equals(n)
        || "==#".equals(n) || "/=#".equals(n);
  }

  private static boolean allArgsSafe(List<Arg> args, Set<String> totalTop, Set<String> scope) {
    if (args == null) {
      return true;
    }
    for (Arg a : args) {
      if (a instanceof VarArg va) {
        String k = va.id().key();
        if (!scope.contains(k)
            && !totalTop.contains(k)
            && !("void#".equals(va.id().name()) && "GHC.Internal.Prim".equals(va.id().module()))
            && !("realWorld#".equals(va.id().name())
                && "GHC.Internal.Prim".equals(va.id().module()))) {
          return false;
        }
      }
    }
    return true;
  }

  private boolean isTotalHelperCallScrut(Expr scrut) {
    while (scrut instanceof TickE t) {
      scrut = t.body();
    }
    if (!(scrut instanceof App a) || totalTopArities == null) {
      return false;
    }
    Integer ar = totalTopArities.get(a.fun().key());
    return ar != null && a.args() != null && a.args().size() == ar;
  }

  private boolean isPureGuardOrTotalHelperPrefixToLet(
      Expr cur, LetE target, Set<String> formalKeys) {
    while (cur instanceof TickE t) {
      cur = t.body();
    }
    if (cur == target) {
      return true;
    }
    if (!(cur instanceof CaseE c) || c.alts() == null) {
      return false;
    }
    Expr scrut = c.scrut();
    while (scrut instanceof TickE t) {
      scrut = t.body();
    }
    boolean okScrut = false;
    if (scrut instanceof App a
        && a.args() != null
        && a.args().isEmpty()
        && formalKeys.contains(a.fun().key())
        && c.alts().size() == 1
        && "default".equals(c.alts().get(0).c())) {
      okScrut = true;
    } else if (scrut instanceof OpE op
        && op.op() != null
        && "primop".equals(op.op().k())
        && "prim".equals(c.altType().t())
        && isTotalArithOrCmpPrimop(op.op().name())) {
      okScrut = true;
    } else if (isTotalHelperCallScrut(scrut)
        && c.alts().size() == 1
        && "default".equals(c.alts().get(0).c())
        && c.alts().get(0).binders().isEmpty()) {
      okScrut = true;
    }
    if (!okScrut) {
      return false;
    }
    for (Alt alt : c.alts()) {
      if (containsLetIdentity(alt.rhs(), target)) {
        return isPureGuardOrTotalHelperPrefixToLet(alt.rhs(), target, formalKeys);
      }
    }
    return false;
  }

  private static boolean containsLetIdentity(Expr cur, LetE target) {
    if (cur == target) {
      return true;
    }
    if (cur instanceof TickE t) {
      return containsLetIdentity(t.body(), target);
    }
    if (cur instanceof CaseE c && c.alts() != null) {
      for (Alt a : c.alts()) {
        if (containsLetIdentity(a.rhs(), target)) {
          return true;
        }
      }
    }
    if (cur instanceof LetE l) {
      return containsLetIdentity(l.body(), target);
    }
    return false;
  }

  private static CaseE rewriteNonZeroGuardToDirectCall(CaseE guardCase, App directCall) {
    List<Alt> outAlts = new ArrayList<>(guardCase.alts().size());
    for (Alt a : guardCase.alts()) {
      if ("data".equals(a.c()) && a.con() != null && "IS".equals(a.con().name())) {
        Expr isRhs = stripTicks(a.rhs());
        if (!(isRhs instanceof CaseE inner)) {
          return null;
        }
        List<Alt> innerAlts = new ArrayList<>(inner.alts().size());
        for (Alt ia : inner.alts()) {
          if ("lit".equals(ia.c()) && ia.lit() != null && "0".equals(ia.lit().value())) {
            innerAlts.add(ia);
          } else if ("default".equals(ia.c()) && ia.binders().isEmpty()) {
            innerAlts.add(new Alt(ia.c(), ia.con(), ia.lit(), ia.binders(), directCall));
          } else {
            return null;
          }
        }
        CaseE newInner = new CaseE(inner.scrut(), inner.binder(), inner.altType(),
            List.copyOf(innerAlts));
        outAlts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), newInner));
      } else {
        outAlts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), directCall));
      }
    }
    return new CaseE(guardCase.scrut(), guardCase.binder(), guardCase.altType(),
        List.copyOf(outAlts));
  }

  private static int worstCaseLanes(Closure cl, List<Binder> extraBinders) {
    int n = cl.free().size();
    for (Binder a : cl.args()) {
      n += Math.max(1, a.reps().size());
    }
    for (Binder b : extraBinders) {
      n += Math.max(1, b.reps().size());
    }
    return n;
  }

  private static boolean isLoopFunctionClosure(Closure cl) {
    return !cl.args().isEmpty()
        && ("reentrant".equals(cl.update()) || "jumped-to".equals(cl.update()));
  }

  private static boolean isArgKey(List<Binder> args, String key) {
    for (Binder a : args) {
      if (a.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static Set<String> argKeySet(List<Binder> args) {
    // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
    Set<String> out = new HashSet<>((args.size() * 2) + 1);
    for (Binder a : args) {
      out.add(a.id().key());
    }
    return out;
  }

  private boolean allCallsSaturated(Expr e, String fKey, int nargs, Set<String> shadowed) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(fKey)) {
        if (a.args().size() != nargs) {
          return false;
        }
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(fKey)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof ConE c) {
      return !argsEscape(c.args(), fKey, shadowed);
    }
    if (e instanceof OpE o) {
      return !argsEscape(o.args(), fKey, shadowed);
    }
    if (e instanceof CaseE c) {
      if (!allCallsSaturated(c.scrut(), fKey, nargs, shadowed)) {
        return false;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (!allCallsSaturated(a.rhs(), fKey, nargs, alt)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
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
          if (!allCallsSaturated(c.body(), fKey, nargs, inner)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsEscape(cr.args(), fKey, rhsScope)) {
            return false;
          }
        }
      }
      Set<String> bodyScope = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      return allCallsSaturated(l.body(), fKey, nargs, bodyScope);
    }
    if (e instanceof TickE t) {
      return allCallsSaturated(t.body(), fKey, nargs, shadowed);
    }
    return true;
  }

  private static boolean argsEscape(List<Arg> args, String fKey, Set<String> shadowed) {
    for (Arg a : args) {
      if (a instanceof VarArg v && !shadowed.contains(v.id().key())
          && v.id().key().equals(fKey)) {
        return true;
      }
    }
    return false;
  }

  private static int countNodes(Expr e, int cap) {
    if (cap <= 0) {
      return 1;
    }
    int n = 1;
    if (e instanceof CaseE c) {
      n += countNodes(c.scrut(), cap - n);
      for (Alt a : c.alts()) {
        if (n >= cap) {
          return n;
        }
        n += countNodes(a.rhs(), cap - n);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (n >= cap) {
          return n;
        }
        if (b.rhs() instanceof Closure c) {
          n += 1 + countNodes(c.body(), cap - n - 1);
        } else {
          n += 1;
        }
      }
      if (n < cap) {
        n += countNodes(l.body(), cap - n);
      }
    } else if (e instanceof TickE t) {
      n += countNodes(t.body(), cap - n);
    }
    return n;
  }

  /** Alpha-clone {@code cl} with brand-new local binders throughout its subtree. */
  private Closure alphaCloneClosure(Closure cl, Map<String, Ident> env) {
    Map<String, Ident> sub = new HashMap<>(env);
    List<Binder> newArgs = new ArrayList<>(cl.args().size());
    for (Binder a : cl.args()) {
      Binder fa = freshBinder(a);
      newArgs.add(fa);
      sub.put(a.id().key(), fa.id());
    }
    Expr body = alphaCloneExpr(cl.body(), sub);
    if (body == null) {
      return null;
    }
    return new Closure(cl.update(), cl.ccs(), List.of(),
        List.copyOf(newArgs), body, cl.typeReps(), cl.deadEnd());
  }

  private Expr alphaCloneExpr(Expr e, Map<String, Ident> sub) {
    if (e instanceof App a) {
      Ident fun = sub.getOrDefault(a.fun().key(), a.fun());
      List<Arg> args = new ArrayList<>(a.args().size());
      for (Arg arg : a.args()) {
        args.add(alphaCloneArg(arg, sub));
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = new ArrayList<>(c.args().size());
      for (Arg arg : c.args()) {
        args.add(alphaCloneArg(arg, sub));
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>(o.args().size());
      for (Arg arg : o.args()) {
        args.add(alphaCloneArg(arg, sub));
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = alphaCloneExpr(c.scrut(), sub);
      if (scrut == null) {
        return null;
      }
      Map<String, Ident> inner = new HashMap<>(sub);
      Binder cb = freshBinder(c.binder());
      inner.put(c.binder().id().key(), cb.id());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Map<String, Ident> altSub = new HashMap<>(inner);
        List<Binder> bs = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          Binder fb = freshBinder(b);
          bs.add(fb);
          altSub.put(b.id().key(), fb.id());
        }
        Expr rhs = alphaCloneExpr(a.rhs(), altSub);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(bs), rhs));
      }
      return new CaseE(scrut, cb, c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> bodySub = new HashMap<>(sub);
      List<Binder> newBinders = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        Binder fb = freshBinder(b.binder());
        newBinders.add(fb);
        bodySub.put(b.binder().id().key(), fb.id());
      }
      Map<String, Ident> rhsSub = l.rec() ? bodySub : sub;
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Binder fb = newBinders.get(i);
        if (b.rhs() instanceof Closure c) {
          Closure cc = alphaCloneClosure(c, rhsSub);
          if (cc == null) {
            return null;
          }
          binds.add(new Bind(fb, cc));
        } else if (b.rhs() instanceof ConRhs cr) {
          List<Arg> args = new ArrayList<>(cr.args().size());
          for (Arg arg : cr.args()) {
            args.add(alphaCloneArg(arg, rhsSub));
          }
          binds.add(new Bind(fb, new ConRhs(cr.ccs(), cr.con(), List.copyOf(args), cr.ticks())));
        } else {
          return null;
        }
      }
      Expr body = alphaCloneExpr(l.body(), bodySub);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = alphaCloneExpr(t.body(), sub);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return e;
  }

  private static Arg alphaCloneArg(Arg a, Map<String, Ident> sub) {
    if (a instanceof VarArg v) {
      Ident mapped = sub.get(v.id().key());
      return mapped == null ? v : new VarArg(mapped);
    }
    return a;
  }

  /**
   * Recompute exact, minimal, deduplicated {@code Closure.free()} lists across all
   * nested {@code LetE}-bound closures inside {@code e} (bottom-up), preserving
   * {@link JstgVerify} Rules 2–3 after CSE/hoisting/unswitching rewrites.
   */
  private Expr syncLocalClosureFrees(Expr e, Map<String, Ident> inScope) {
    if (e instanceof CaseE c) {
      Expr scrut = syncLocalClosureFrees(c.scrut(), inScope);
      Map<String, Ident> inner = new LinkedHashMap<>(inScope);
      if (c.binder().id().isLocal()) {
        inner.put(c.binder().id().key(), c.binder().id());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Map<String, Ident> altScope = new LinkedHashMap<>(inner);
        for (Binder b : a.binders()) {
          if (b.id().isLocal()) {
            altScope.put(b.id().key(), b.id());
          }
        }
        Expr rhs = syncLocalClosureFrees(a.rhs(), altScope);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
    }
    if (e instanceof LetE l) {
      Map<String, Ident> bodyScope = new LinkedHashMap<>(inScope);
      for (Bind b : l.binds()) {
        if (b.binder().id().isLocal()) {
          bodyScope.put(b.binder().id().key(), b.binder().id());
        }
      }
      Map<String, Ident> rhsScope = l.rec() ? bodyScope : inScope;
      List<Bind> newBinds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Map<String, Ident> clInner = new LinkedHashMap<>(rhsScope);
          Set<String> argKeys = new HashSet<>();
          for (Binder a : c.args()) {
            if (a.id().isLocal()) {
              clInner.put(a.id().key(), a.id());
            }
            argKeys.add(a.id().key());
          }
          Expr syncedBody = syncLocalClosureFrees(c.body(), clInner);
          Set<String> needed = new LinkedHashSet<>();
          collectUnboundLocalKeys(syncedBody, argKeys, needed);
          List<Ident> newFree = new ArrayList<>();
          Set<String> added = new HashSet<>();
          for (Ident oldF : c.free()) {
            if (oldF.isLocal() && rhsScope.containsKey(oldF.key()) && needed.contains(oldF.key())
                && added.add(oldF.key())) {
              newFree.add(rhsScope.get(oldF.key()));
            }
          }
          for (String req : needed) {
            Ident resolved = rhsScope.get(req);
            if (resolved != null && resolved.isLocal() && added.add(req)) {
              newFree.add(resolved);
            }
          }
          if (syncedBody != c.body() || !newFree.equals(c.free())) {
            changed = true;
            newBinds.add(new Bind(b.binder(), new Closure(
                c.update(), c.ccs(), List.copyOf(newFree),
                c.args(), syncedBody, c.typeReps(), c.deadEnd())));
          } else {
            newBinds.add(b);
          }
        } else {
          newBinds.add(b);
        }
      }
      Expr syncedLetBody = syncLocalClosureFrees(l.body(), bodyScope);
      if (changed || syncedLetBody != l.body()) {
        return new LetE(l.noEscape(), l.rec(), List.copyOf(newBinds), syncedLetBody);
      }
      return l;
    }
    if (e instanceof TickE t) {
      Expr body = syncLocalClosureFrees(t.body(), inScope);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Collect local identifier keys referenced inside {@code e} (or already
   * synced inner {@code Closure.free()} lists) that are not bound in {@code bound}.
   */
  private static void collectUnboundLocalKeys(Expr e, Set<String> bound, Set<String> out) {
    if (e instanceof App a) {
      if (a.fun().isLocal() && !bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      collectUnboundArgKeys(a.args(), bound, out);
    } else if (e instanceof ConE c) {
      collectUnboundArgKeys(c.args(), bound, out);
    } else if (e instanceof OpE o) {
      collectUnboundArgKeys(o.args(), bound, out);
    } else if (e instanceof CaseE c) {
      collectUnboundLocalKeys(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> altBound = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          altBound.add(b.id().key());
        }
        collectUnboundLocalKeys(a.rhs(), altBound, out);
      }
    } else if (e instanceof LetE l) {
      Set<String> rhsBound = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsBound.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          for (Ident f : c.free()) {
            if (f.isLocal() && !rhsBound.contains(f.key())) {
              out.add(f.key());
            }
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          collectUnboundArgKeys(cr.args(), rhsBound, out);
        }
      }
      Set<String> bodyBound = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyBound.add(b.binder().id().key());
      }
      collectUnboundLocalKeys(l.body(), bodyBound, out);
    } else if (e instanceof TickE t) {
      collectUnboundLocalKeys(t.body(), bound, out);
    }
  }

  private static void collectUnboundArgKeys(List<Arg> args, Set<String> bound, Set<String> out) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id().isLocal() && !bound.contains(v.id().key())) {
        out.add(v.id().key());
      }
    }
  }

  private Binder freshBinder(Binder proto) {
    return new Binder(freshLocal(proto.id().name()), proto.reps(), false);
  }

  private Ident freshLocal(String base) {
    for (int i = 0; ; i++) {
      String name = base + "_licm" + (freshSeq + i);
      int ord = 2_000_000 + freshSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (takenKeys == null || takenKeys.add(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }

  private static Set<String> collectDocKeys(Doc doc) {
    Set<String> out = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof Closure c) {
            for (Binder a : c.args()) {
              out.add(a.id().key());
            }
            collectDeclaredKeys(c.body(), out);
          }
        }
      }
    }
    if (doc.externals() != null) {
      out.addAll(doc.externals().keySet());
    }
    return out;
  }

  private static void collectDeclaredKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectDeclaredKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectDeclaredKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (Binder a : c.args()) {
            out.add(a.id().key());
          }
          collectDeclaredKeys(c.body(), out);
        }
      }
      collectDeclaredKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectDeclaredKeys(t.body(), out);
    }
  }

  /** Resolve a scrutinee to a manifest constructor value, if possible. */
  private ConInfo resolveCon(Expr scrut, Map<String, ConInfo> env) {
    if (scrut instanceof ConE c) {
      return new ConInfo(c.con(), c.args());
    }
    if (scrut instanceof App a && a.args().isEmpty()) {
      ConInfo local = env.get(a.fun().key());
      if (local != null) {
        return local;
      }
      return topEnv != null ? topEnv.get(a.fun().key()) : null;
    }
    return null;
  }

  /**
   * Fold a case over a known constructor. Returns the replacement
   * expression, or null when no fold applies.
   */
  private Expr tryFoldCase(OptCtx ctx, CaseE c, Map<String, ConInfo> env,
      Map<String, BoxPrimThunk> boxThunks) {
    if (!"alg".equals(c.altType().t())) {
      return null;
    }
    ConInfo known = resolveCon(c.scrut(), env);
    if (known == null) {
      if (!boxThunks.isEmpty() && c.scrut() instanceof App sa && sa.args().isEmpty()) {
        BoxPrimThunk bt = boxThunks.get(sa.fun().key());
        if (bt != null) {
          ConInfo srcKnown = resolveCon(new App(bt.srcVar(), List.of()), env);
          if (srcKnown != null
              && srcKnown.con().key().equals(bt.con().key())
              && srcKnown.args().size() == 1) {
            Alt hitAlt = null;
            for (Alt a : c.alts()) {
              if ("data".equals(a.c()) && a.con() != null
                  && a.con().key().equals(bt.con().key())
                  && a.binders().size() == 1) {
                hitAlt = a;
                break;
              }
            }
            if (hitAlt != null
                && !occursFree(hitAlt.rhs(), c.binder().id().key(), new HashSet<>())) {
              List<Arg> newOpArgs = new ArrayList<>(bt.op().args().size());
              for (Arg oa : bt.op().args()) {
                if (oa instanceof VarArg va && va.id().key().equals(bt.xKey())) {
                  newOpArgs.add(srcKnown.args().get(0));
                } else {
                  newOpArgs.add(oa);
                }
              }
              ctx.recordMatch(NAME, "box-thunk-fold");
              ctx.recordRewrite(NAME, "box-thunk-fold");
              OpE newOp = new OpE(bt.op().op(), List.copyOf(newOpArgs),
                  bt.op().resultReps(), bt.op().resultTycon());
              return new CaseE(newOp, hitAlt.binders().get(0), bt.primAltType(),
                  List.of(new Alt("default", null, null, List.of(), hitAlt.rhs())));
            }
          }
        }
      }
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

  /**
   * Redundant prim guard collapse ({@code redundant-prim-guard}). See Note
   * [Loop-invariant projection hoist]: in the {@code default} arm of a
   * {@code prim} case on a bare variable {@code v}, a nested tick-wrapped
   * {@code prim} case on the same {@code v} collapses to its {@code default}
   * arm when every literal arm of the inner case was already dispatched by
   * the outer case (so those arms are dead there and the inner default is
   * the only reachable arm). The inner case binder rewrites to the outer
   * case binder through capture-avoiding substitution; ticks around the
   * inner case re-wrap the survivor, and a surviving stored capture naming
   * a deleted binder vetoes the collapse. An inner literal the outer case
   * never dispatched, a nested binder, or a non-default outer arm keeps
   * the shape (fail closed).
   */
  private CaseE collapseRedundantPrimGuards(OptCtx ctx, CaseE c) {
    Rep rep = c.altType().rep();
    if (!"prim".equals(c.altType().t()) || rep == null || rep.isVoid()
        || !(c.scrut() instanceof App outerApp) || !outerApp.args().isEmpty()) {
      return c;
    }
    String vKey = outerApp.fun().key();
    Set<String> dispatched = new HashSet<>();
    for (Alt a : c.alts()) {
      if ("lit".equals(a.c()) && a.lit() != null) {
        dispatched.add(litSig(a.lit()));
      }
    }
    if (dispatched.isEmpty()) {
      return c;
    }
    List<Alt> alts = null;
    for (int i = 0; i < c.alts().size(); i++) {
      Alt a = c.alts().get(i);
      if (!"default".equals(a.c()) || !a.binders().isEmpty()) {
        continue;
      }
      List<String> ticks = null;
      Expr rhs = a.rhs();
      while (rhs instanceof TickE t) {
        if (ticks == null) {
          ticks = new ArrayList<>();
        }
        ticks.add(t.tick());
        rhs = t.body();
      }
      if (!(rhs instanceof CaseE inner) || !"prim".equals(inner.altType().t())
          || !inner.altType().equals(c.altType())
          || !(inner.scrut() instanceof App innerApp) || !innerApp.args().isEmpty()
          || !innerApp.fun().key().equals(vKey)) {
        continue;
      }
      Alt innerDefault = null;
      boolean ok = true;
      for (Alt ia : inner.alts()) {
        if (!ia.binders().isEmpty()) {
          ok = false;
          break;
        }
        if ("default".equals(ia.c())) {
          if (innerDefault != null) {
            ok = false;
            break;
          }
          innerDefault = ia;
        } else if (!"lit".equals(ia.c()) || ia.lit() == null
            || !dispatched.contains(litSig(ia.lit()))) {
          ok = false;
          break;
        }
      }
      if (!ok || innerDefault == null) {
        continue;
      }
      ctx.recordMatch(NAME, "redundant-prim-guard");
      String innerKey = inner.binder().id().key();
      Expr sub = innerKey.equals(c.binder().id().key()) ? innerDefault.rhs()
          : Substitution.apply(Map.of(innerKey, new VarArg(c.binder().id())),
              innerDefault.rhs());
      if (sub == null) {
        continue;
      }
      Expr collapsed = sub;
      if (ticks != null) {
        for (int t = ticks.size() - 1; t >= 0; t--) {
          collapsed = new TickE(ticks.get(t), collapsed);
        }
      }
      if (LoopBodyNormalizePass.orphansStoredFree(a.rhs(), collapsed)) {
        continue;
      }
      ctx.recordRewrite(NAME, "redundant-prim-guard");
      if (alts == null) {
        alts = new ArrayList<>(c.alts());
      }
      alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), collapsed));
    }
    return alts == null ? c
        : new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
  }

  /** Hash-stable literal signature (record {@code Lit} hashes its byte[] by identity). */
  private static String litSig(Lit lit) {
    return lit.kind() + "\0" + lit.type() + "\0" + lit.value() + "\0" + lit.bits()
        + "\0" + lit.labelName() + "\0" + lit.labelWhat();
  }

  /**
   * Variable-alias {@code CaseE} folding ({@code case-var-alias-fold}).
   *
   * <p>Eliminates {@code case v of wb { default -> BODY }} when the scrutinee
   * is a bare variable of unboxed (non-{@code void}) representation and the
   * single {@code default} arm binds nothing: the result is
   * {@code BODY[wb := v]}. A bare unboxed variable is always evaluated, so
   * forcing it is a no-op and the rewrite preserves exact strictness whether
   * or not {@code BODY} mentions {@code wb}; duplicating a variable reference
   * duplicates no work. Substitution is capture-avoiding
   * ({@link Substitution#apply} fails closed), and a {@code void} scrutinee
   * (zero-width {@code State#} lane) never folds.
   *
   * <p>This recovers the redundant re-scrutiny GHC's divisor-guard and
   * unboxing towers leave behind (e.g. {@code case x of wild { default ->
   * case wild of wild1 { default -> ...}}} in {@code !!}/modulo workers),
   * shrinking small recursive loops enough for {@code licm-branch-case} to
   * unswitch their loop-invariant unpacks.
   */
  private Expr tryFoldVarAliasCase(OptCtx ctx, CaseE c) {
    if (!"prim".equals(c.altType().t()) || c.alts().size() != 1) {
      return null;
    }
    Rep rep = c.altType().rep();
    if (rep == null || rep.isVoid() || rep.isRef()) {
      return null;
    }
    Alt only = c.alts().get(0);
    if (!"default".equals(only.c()) || !only.binders().isEmpty()) {
      return null;
    }
    if (!(c.scrut() instanceof App scrutApp) || !scrutApp.args().isEmpty()) {
      return null;
    }
    ctx.recordMatch(NAME, "case-var-alias-fold");
    Map<String, Arg> sub = Map.of(c.binder().id().key(), new VarArg(scrutApp.fun()));
    Expr out = Substitution.apply(sub, only.rhs());
    if (out == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "case-var-alias-fold");
    return out;
  }

  // ---------------- W34V nested (2 :: Integer) ^ exp outlining --------
  //
  // `(2 :: Integer) ^ bits` in `2 ^ bits - 159` or `show (2 ^ bits + ...)`
  // is a NESTED `GHC.Internal.Real.^` application, so
  // `BigNatIntrinsic.tryEmitPow2` (whole closure bodies only) never fires
  // and the power runs GHC's generic repeated squaring. This rule outlines
  // each eligible nested site into a fresh non-recursive top-level helper
  // `pow2 = \k -> let two = integerFromInt 2# in ^ two k` and replaces the
  // site with a saturated call. The helper body is exactly the shape
  // `tryEmitPow2` matches (literal-`2` base, unboxed-`INT`/`WORD` or
  // literal exponent formal), so Codegen routes it to the
  // single-allocation `BigNatOps.pow2` O(1) bit-shift instead of twelve
  // rounds of Haskell squaring.
  //
  // Fail-closed throughout: the base must resolve through non-recursive
  // lets to `integerFromInt[#] 2`; the exponent must be a non-negative
  // literal or an in-scope single-lane unboxed `INT`/`WORD` variable; the
  // `two` thunk must capture no let-bound local (it moves out); and a
  // closure whose whole body already matches keeps its shape for the direct
  // prelude. Helpers are top-level (same `pendingTop` pattern as the stream
  // fusion show-fold), so replacement sites at any depth need no free-list
  // resync: the helper name is top-level visible everywhere. The helper
  // carries no escaping closure in its let, so the worker-inliner never
  // absorbs it back, and 0-argument thunks are never lambda-lifted, so the
  // `two` binding stays put.

  /** W34V: `(^)` spellings that can carry a `(2 :: Integer) ^ exp` site. */
  private static final Set<String> POW2_HAT_MODULES = Set.of(
      "GHC.Internal.Num", "GHC.Num", "GHC.Internal.Real", "GHC.Real");

  /** W34V: one eligible nested `(2 :: Integer) ^ exp` site. */
  private record Pow2Site(Closure twoThunk, Binder twoBinder, Ident hat, Ident fromInt,
      Lit twoLit, Arg exp, List<Rep> expRep) {}

  /** W34V: strip profiling ticks (mirrors the simplifier's view). */
  private static Expr stripPow2Tick(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** W34V: single unboxed `INT`/`WORD` lane (mirrors the prelude gate). */
  private static boolean isPow2IntWordRep(List<Rep> reps) {
    if (reps == null || reps.size() != 1) {
      return false;
    }
    Rep r = reps.get(0);
    return !r.isRef() && !r.isVoid()
        && (r.kind() == Rep.Kind.INT || r.kind() == Rep.Kind.WORD);
  }

  /**
   * W34V: match one nested `(2 :: Integer) ^ exp` application. The exponent
   * stays at the original site (still in scope there); only the `two`
   * binding moves, so the caller separately checks it captures no local.
   */
  private static Pow2Site matchNestedPow2(
      App app, Map<String, Rhs> env, Map<String, Binder> binders) {
    if (app == null || app.fun() == null || !"^".equals(app.fun().name())
        || app.fun().module() == null || !POW2_HAT_MODULES.contains(app.fun().module())) {
      return null;
    }
    if (app.args() == null || app.args().size() != 2
        || !(app.args().get(0) instanceof VarArg base)) {
      return null;
    }
    Rhs baseRhs = env.get(base.id().key());
    if (!(baseRhs instanceof Closure bc) || bc.args() == null || !bc.args().isEmpty()
        || bc.body() == null) {
      return null;
    }
    Map<String, Rhs> inner = new LinkedHashMap<>();
    Expr cur = bc.body();
    for (int depth = 0; depth < 8; depth++) {
      cur = stripPow2Tick(cur);
      if (cur instanceof LetE l) {
        if (l.rec()) {
          return null;
        }
        for (Bind b : l.binds()) {
          inner.put(b.binder().id().key(), b.rhs());
        }
        cur = l.body();
        continue;
      }
      break;
    }
    cur = stripPow2Tick(cur);
    if (!(cur instanceof App from) || from.fun() == null
        || !("integerFromInt".equals(from.fun().name())
            || "integerFromInt#".equals(from.fun().name()))
        || !"GHC.Internal.Bignum.Integer".equals(from.fun().module())
        || from.args() == null || from.args().size() != 1
        || !(from.args().get(0) instanceof LitArg lit) || lit.lit() == null
        || !"number".equals(lit.lit().kind()) || !"2".equals(lit.lit().value())) {
      return null;
    }
    Binder twoB = binders.get(base.id().key());
    if (twoB == null || twoB.reps() == null || twoB.reps().isEmpty()) {
      return null;
    }
    Arg exp = app.args().get(1);
    List<Rep> expRep;
    if (exp instanceof LitArg elit && elit.lit() != null
        && "number".equals(elit.lit().kind())) {
      long k;
      try {
        k = Long.parseLong(elit.lit().value());
      } catch (NumberFormatException e) {
        return null;
      }
      if (k < 0) {
        return null;
      }
      expRep = List.of(Rep.INT);
    } else if (exp instanceof VarArg v) {
      Binder eb = binders.get(v.id().key());
      if (eb == null || !isPow2IntWordRep(eb.reps())) {
        return null;
      }
      expRep = eb.reps();
    } else {
      return null;
    }
    return new Pow2Site(bc, twoB, app.fun(), from.fun(), lit.lit(), exp, expRep);
  }

  /**
   * W34V: true when the closure body already matches the whole-body `pow2`
   * prelude shape (through non-recursive lets), so Codegen handles it and
   * outlining would only add a call.
   */
  private static boolean isWholeBodyPow2(Closure c) {
    if (c.body() == null) {
      return false;
    }
    Map<String, Rhs> env = new LinkedHashMap<>();
    Map<String, Binder> binders = new LinkedHashMap<>();
    if (c.args() != null) {
      for (Binder a : c.args()) {
        binders.put(a.id().key(), a);
      }
    }
    Expr cur = c.body();
    for (int depth = 0; depth < 8; depth++) {
      cur = stripPow2Tick(cur);
      if (cur instanceof LetE l) {
        if (l.rec()) {
          return false;
        }
        for (Bind b : l.binds()) {
          env.put(b.binder().id().key(), b.rhs());
          binders.put(b.binder().id().key(), b.binder());
        }
        cur = l.body();
        continue;
      }
      break;
    }
    cur = stripPow2Tick(cur);
    return cur instanceof App app && matchNestedPow2(app, env, binders) != null;
  }

  /**
   * W34V: top-level `pow2` helpers flushed by {@link #apply} (same
   * `pendingTop` pattern as the stream fusion show-fold). One shared list
   * per pass run; helpers reference only globals plus their own formal, so
   * a single trailing non-recursive group holds them all.
   */
  private final List<Bind> pendingPow2Top = new ArrayList<>();

  /**
   * W34V: outline eligible nested `(2 :: Integer) ^ exp` sites in one
   * top-level binding. Helpers go top-level (visible from every
   * replacement site with no free-list resync); the rewritten body keeps
   * its own lets untouched.
   */
  private Bind outlineNestedPow2(OptCtx ctx, Bind b) {
    if (!(b.rhs() instanceof Closure c) || c.body() == null) {
      return b;
    }
    if (isWholeBodyPow2(c)) {
      return b;
    }
    Set<String> letKeys = new HashSet<>();
    collectDeclaredKeys(c.body(), letKeys);
    Map<String, Rhs> env = new LinkedHashMap<>();
    Map<String, Binder> binders = new LinkedHashMap<>();
    if (c.args() != null) {
      for (Binder a : c.args()) {
        binders.put(a.id().key(), a);
      }
    }
    List<Bind> helpers = new ArrayList<>();
    Expr body = outlinePow2Expr(ctx, c.body(), env, binders, letKeys, helpers);
    if (helpers.isEmpty()) {
      return b;
    }
    pendingPow2Top.addAll(helpers);
    if (body == c.body()) {
      return b;
    }
    Closure nc =
        new Closure(c.update(), c.ccs(), c.free(), c.args(), body, c.typeReps(),
            c.deadEnd());
    return new Bind(b.binder(), nc);
  }

  /**
   * W34V: traversal for {@link #outlineNestedPow2}. Rebuilds on the
   * replacement path and returns the input node untouched when nothing fires
   * below it.
   */
  private Expr outlinePow2Expr(OptCtx ctx, Expr e, Map<String, Rhs> env,
      Map<String, Binder> binders, Set<String> letKeys, List<Bind> helpers) {
    if (e instanceof App app) {
      Pow2Site site = matchNestedPow2(app, env, binders);
      if (site == null) {
        return e;
      }
      for (String k : letKeys) {
        if (occursFree(site.twoThunk().body(), k, new HashSet<>())) {
          return e;
        }
      }
      return outlinePow2Site(ctx, site, helpers);
    }
    if (e instanceof CaseE c) {
      int n0 = helpers.size();
      Expr scrut = outlinePow2Expr(ctx, c.scrut(), env, binders, letKeys, helpers);
      Map<String, Rhs> env2 = new LinkedHashMap<>(env);
      Map<String, Binder> binders2 = new LinkedHashMap<>(binders);
      binders2.put(c.binder().id().key(), c.binder());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt alt : c.alts()) {
        Map<String, Rhs> altEnv = new LinkedHashMap<>(env2);
        Map<String, Binder> altBinders = new LinkedHashMap<>(binders2);
        for (Binder ab : alt.binders()) {
          altEnv.remove(ab.id().key());
          altBinders.put(ab.id().key(), ab);
        }
        Expr rhs = outlinePow2Expr(ctx, alt.rhs(), altEnv, altBinders, letKeys, helpers);
        changed |= rhs != alt.rhs();
        alts.add(rhs != alt.rhs()
            ? new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs)
            : alt);
      }
      if (!changed && helpers.size() == n0) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Rhs> env2 = new LinkedHashMap<>(env);
      Map<String, Binder> binders2 = new LinkedHashMap<>(binders);
      if (!l.rec()) {
        for (Bind b : l.binds()) {
          env2.put(b.binder().id().key(), b.rhs());
          binders2.put(b.binder().id().key(), b.binder());
        }
      } else {
        for (Bind b : l.binds()) {
          binders2.put(b.binder().id().key(), b.binder());
        }
      }
      int n0 = helpers.size();
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          Map<String, Binder> clBinders = new LinkedHashMap<>(binders2);
          if (cl.args() != null) {
            for (Binder a : cl.args()) {
              clBinders.put(a.id().key(), a);
            }
          }
          Expr rhsBody = outlinePow2Expr(ctx, cl.body(), env2, clBinders, letKeys, helpers);
          if (rhsBody != cl.body()) {
            nb = new Bind(b.binder(),
                new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), rhsBody,
                    cl.typeReps(), cl.deadEnd()));
            changed = true;
          }
        }
        binds.add(nb);
      }
      Expr body = outlinePow2Expr(ctx, l.body(), env2, binders2, letKeys, helpers);
      changed |= body != l.body();
      if (!changed && helpers.size() == n0) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = outlinePow2Expr(ctx, t.body(), env, binders, letKeys, helpers);
      return body != t.body() ? new TickE(t.tick(), body) : e;
    }
    return e;
  }

  /**
   * W34V: synthesize the `pow2` helper for one site. The helper body is the
   * exact whole-body prelude shape: the exponent formal (unboxed or
   * literal-fed) plus a private `two` thunk rebuilt from the original
   * `integerFromInt[#] 2` application (never shared nodes: every synthesized
   * node is fresh except the global idents and the immutable literal).
   */
  private App outlinePow2Site(OptCtx ctx, Pow2Site site, List<Bind> helpers) {
    // Free lists stay local-only (JstgVerify rule 3): the helper and its
    // `two` thunk reference only globals plus their own binders, so both
    // lists are empty and the helper name itself is top-level visible.
    Binder hB = new Binder(freshLocal("pow2"), List.of(Rep.LIFTED), false);
    Binder eB = new Binder(freshLocal("pow2k"), site.expRep(), false);
    Binder tB = new Binder(freshLocal("pow2two"), site.twoBinder().reps(), false);
    App twoApp = new App(site.fromInt(), List.of(new LitArg(site.twoLit())));
    Closure twoCopy = new Closure(site.twoThunk().update(), site.twoThunk().ccs(),
        List.of(), List.of(), twoApp, site.twoThunk().typeReps(),
        site.twoThunk().deadEnd());
    Closure helper = new Closure("reentrant", "none", List.of(), List.of(eB),
        new LetE(false, false, List.of(new Bind(tB, twoCopy)),
            new App(site.hat(),
                List.of(new VarArg(tB.id()), new VarArg(eB.id())))),
        List.of(Rep.LIFTED), false);
    helpers.add(new Bind(hB, helper));
    ctx.recordRewrite(NAME, "pow2-outline");
    Arg exp = site.exp();
    Arg expCopy =
        exp instanceof VarArg v ? new VarArg(v.id()) : new LitArg(((LitArg) exp).lit());
    return new App(hB.id(), List.of(expCopy));
  }

  /**
   * Simplify one detached higher-order-specialization clone body.
   *
   * <p>Runs the full {@code peephole-licm} expression rewriter (including
   * the single-arm case-of-case float above) over a clone body that never
   * sees the pipeline again, so beta-reduced wrappers (for example a
   * foreign-import worker unboxing to {@code W32#} and immediately
   * reboxing) collapse to unboxed form instead of stranding {@code ConE} /
   * {@code ConRhs} allocations. Freshened names reserve through the
   * caller's live {@code takenKeys} set (deterministic: one shared
   * reservation order per document), and nested closure {@code free} lists
   * are re-synced against the clone's kept formals afterwards. Never
   * returns null (the input is returned untouched when nothing fires).
   */
  static Expr simplifyCloneBody(
      OptCtx ctx, Expr body, List<Binder> args, Set<String> takenKeys) {
    if (body == null || ctx == null) {
      return body;
    }
    PeepholeLicmPass p = new PeepholeLicmPass();
    p.freshSeq = 0;
    p.takenKeys = takenKeys != null ? takenKeys : new HashSet<>();
    collectDeclaredKeys(body, p.takenKeys);
    if (args != null) {
      for (Binder a : args) {
        p.takenKeys.add(a.id().key());
      }
    }
    p.topEnv = new HashMap<>();
    p.curIntegerToInt = null;
    p.curIntegerIS = null;
    p.totalTopKeys = Set.of();
    p.totalTopArities = Map.of();
    p.loopWorkers = null;
    Expr out = p.rewriteExpr(ctx, body, Map.of(), Map.of(), Set.of(), 0);
    Map<String, Ident> scope = new LinkedHashMap<>();
    if (args != null) {
      for (Binder a : args) {
        if (a.id().isLocal()) {
          scope.put(a.id().key(), a.id());
        }
      }
    }
    return p.syncLocalClosureFrees(out, scope);
  }

  // ---------------- W34F integer-mod-pow2-ring ----------------
  //
  // Two tiny composable bottom-up rules, exact on the ring homomorphism
  // Z -> Z/2^64Z -> Z/2^kZ for a positive power-of-two IS modulus.
  //
  // Rule A (integerMod base): `case integerMod(x, 2^k) of s ->
  // case integerToInt#(s) of d -> rest` folds to
  // `projectLow64(x, v -> case andI#(v, 2^k - 1) of d -> rest)`.
  // Without a direct toInt consumer it folds to
  // `projectLow64(x, v -> case andI#(v, 2^k - 1) of w ->
  // let s = IS(w) in afterMod)`.
  //
  // Rule B (integerToInt# ring pushdown):
  // `case ringOp(a, b) of t -> body` where body carries exactly one use
  // of `t`, namely `case integerToInt#(t) of d -> rest` along the
  // unconditional single-default spine (up to 6 prefix levels), folds to
  // `projectLow64(a, wa -> projectLow64(b, wb ->
  // case primRingOp(wa, wb) of w -> prefix -> rest[d := w]))`.
  // The projections are emitted before the prefix, so the forcing order
  // (a, b, then the prefix scrutinees) is exactly preserved.
  //
  // ONLY integerMod folds: Haskell `mod` floors toward -infinity, so the
  // residue is the non-negative ring element even for negative dividends
  // (e.g. (-1) mod 2^31 == 2147483647 == (-1L) & 2147483647L), while
  // `integerRem` truncates and must never match. Two's-complement 64-bit
  // wrapping +#, -#, *#, negateInt# are exact ring homomorphisms mod 2^64
  // (2^k divides 2^64 for k <= 62), and integerToInt# is the exact
  // projection Z -> Z/2^64Z on IS, IP and IN alike. Every shape
  // deviation fails closed (null).

  /** W34F: find an Integer external's identity in this document. */
  private static Ident findIntegerExternal(Doc doc, String name) {
    if (doc == null || doc.externals() == null) {
      return null;
    }
    for (External e : doc.externals().values()) {
      if (e != null && e.id() != null
          && "GHC.Internal.Bignum.Integer".equals(e.id().module())
          && name.equals(e.id().name())) {
        return e.id();
      }
    }
    return null;
  }

  /** W34F: find an Integer constructor's identity in this document. */
  private static Ident findIntegerConstructor(Doc doc, String name) {
    if (doc == null || doc.constructors() == null) {
      return null;
    }
    for (Constructor c : doc.constructors().values()) {
      if (c != null && c.id() != null
          && "GHC.Internal.Bignum.Integer".equals(c.id().module())
          && name.equals(c.id().name())) {
        return c.id();
      }
    }
    return null;
  }

  private static boolean isIntegerFun(Ident fun, String name) {
    return fun != null && "GHC.Internal.Bignum.Integer".equals(fun.module())
        && name.equals(fun.name());
  }

  private static boolean isLiftedBinder(Binder b) {
    return b != null && b.reps() != null && b.reps().size() == 1
        && Rep.LIFTED.equals(b.reps().get(0));
  }

  private static boolean isIntBinder(Binder b) {
    return b != null && b.reps() != null && b.reps().size() == 1
        && Rep.INT.equals(b.reps().get(0));
  }

  /** W34F: a tick-peeled expression plus its ticks, outermost-first. */
  private record TickPeel(Expr expr, List<String> ticks) {}

  private static TickPeel peelTicks(Expr e) {
    List<String> ticks = new ArrayList<>();
    while (e instanceof TickE t) {
      ticks.add(t.tick());
      e = t.body();
    }
    return new TickPeel(e, ticks);
  }

  private static Expr rewrapTicks(List<String> ticks, Expr e) {
    for (int i = ticks.size() - 1; i >= 0; i--) {
      e = new TickE(ticks.get(i), e);
    }
    return e;
  }

  private static OpE intPrimOp(String name, List<Arg> args) {
    return new OpE(new Op("primop", name, null, null, null, null, null),
        List.copyOf(args), List.of(Rep.INT), null);
  }

  private static AltType primIntAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Lit intLit(long value) {
    return new Lit("number", "int", Long.toString(value), null, null, null, null, null);
  }

  /** W34F: Rule A and Rule B driver (called bottom-up, children first). */
  private Expr tryFoldIntegerModPow2Ring(OptCtx ctx, CaseE c, Map<String, ConInfo> env) {
    Expr base = tryFoldIntegerModPow2Base(ctx, c, env);
    if (base != null) {
      return base;
    }
    return tryPushIntegerToIntThroughRing(ctx, c, env);
  }

  /**
   * W34F Rule A: fold `case integerMod(x, 2^k) of s -> afterMod`.
   * Only `integerMod` (never `integerRem`) with a positive power-of-two
   * `IS` modulus (`1 <= k <= 62`, including `k == 0` whose mask is `0`).
   */
  private Expr tryFoldIntegerModPow2Base(OptCtx ctx, CaseE c, Map<String, ConInfo> env) {
    if (!"alg".equals(c.altType().t()) || c.alts().size() != 1) {
      return null;
    }
    Alt alt = c.alts().get(0);
    if (!"default".equals(alt.c()) || !alt.binders().isEmpty()
        || !isLiftedBinder(c.binder())) {
      return null;
    }
    TickPeel scrutPeel = peelTicks(c.scrut());
    if (!(scrutPeel.expr() instanceof App app) || !isIntegerFun(app.fun(), "integerMod")
        || app.args().size() != 2) {
      return null;
    }
    Long pow2 = pow2IsValue(app.args().get(1), env);
    if (pow2 == null) {
      return null;
    }
    long mask = pow2 - 1L;
    String modKey = c.binder().id().key();
    TickPeel afterPeel = peelTicks(alt.rhs());
    if (afterPeel.expr() instanceof CaseE tc && "prim".equals(tc.altType().t())
        && tc.alts().size() == 1) {
      Alt ta = tc.alts().get(0);
      TickPeel toIntPeel = peelTicks(tc.scrut());
      if ("default".equals(ta.c()) && ta.binders().isEmpty()
          && toIntPeel.expr() instanceof App tapp
          && isIntegerFun(tapp.fun(), "integerToInt#")
          && tapp.args().size() == 1
          && tapp.args().get(0) instanceof VarArg vv
          && vv.id().key().equals(modKey)
          && isIntBinder(tc.binder())
          && !occursFree(ta.rhs(), modKey, Set.of())) {
        Expr built = projectLow64(app.args().get(0), env, tapp.fun(),
            v -> rewrapTicks(toIntPeel.ticks(),
                new CaseE(intPrimOp("andI#", List.of(v, new LitArg(intLit(mask)))),
                    tc.binder(), tc.altType(),
                    List.of(new Alt("default", null, null, List.of(), ta.rhs())))));
        if (built == null) {
          return null;
        }
        ctx.recordMatch(NAME, "integer-mod-pow2-ring");
        ctx.recordRewrite(NAME, "integer-mod-pow2-ring");
        return rewrapTicks(scrutPeel.ticks(), rewrapTicks(afterPeel.ticks(), built));
      }
    }
    if (curIntegerIS == null || !occursFree(afterPeel.expr(), modKey, Set.of())) {
      return null;
    }
    Expr built = projectLow64(app.args().get(0), env, curIntegerToInt, v -> {
      Binder tmpW = new Binder(freshLocal("pow2ring"), List.of(Rep.INT), false);
      return new CaseE(intPrimOp("andI#", List.of(v, new LitArg(intLit(mask)))), tmpW,
          primIntAlt(),
          List.of(new Alt("default", null, null, List.of(),
              new LetE(false, false,
                  List.of(new Bind(c.binder(),
                      new ConRhs("none", curIntegerIS, List.of(new VarArg(tmpW.id())),
                          List.of()))),
                  afterPeel.expr()))));
    });
    if (built == null) {
      return null;
    }
    ctx.recordMatch(NAME, "integer-mod-pow2-ring");
    ctx.recordRewrite(NAME, "integer-mod-pow2-ring");
    return rewrapTicks(scrutPeel.ticks(), rewrapTicks(afterPeel.ticks(), built));
  }

  /**
   * W34F: read a positive power-of-two `IS` modulus value from an
   * argument resolved through the known-constructor environments.
   */
  private Long pow2IsValue(Arg modArg, Map<String, ConInfo> env) {
    ConInfo ci = null;
    if (modArg instanceof VarArg v) {
      ci = env.get(v.id().key());
      if (ci == null && topEnv != null) {
        ci = topEnv.get(v.id().key());
      }
    } else {
      return null;
    }
    if (ci == null || ci.con() == null
        || !"GHC.Internal.Bignum.Integer".equals(ci.con().module())
        || !"IS".equals(ci.con().name())
        || ci.args().size() != 1
        || !(ci.args().get(0) instanceof LitArg la)
        || la.lit() == null) {
      return null;
    }
    Lit lit = la.lit();
    if (!"number".equals(lit.kind()) || !"int".equals(lit.type())) {
      return null;
    }
    long val;
    try {
      val = Long.parseLong(lit.value());
    } catch (NumberFormatException e) {
      return null;
    }
    if (val < 1L || (val & (val - 1L)) != 0L) {
      return null;
    }
    return val;
  }

  /**
   * W34F: project an `Integer` argument to its low 64 bits. A manifest
   * `IS` value fast-paths to its field with zero calls; anything else is
   * forced once through `integerToInt#` (exact on `IS`, `IP` and `IN`).
   * Returns null when a runtime projection is needed but no `integerToInt#`
   * identity is available (fail-closed).
   */
  private Expr projectLow64(Arg arg, Map<String, ConInfo> env, Ident toIntFun,
      Function<Arg, Expr> k) {
    if (arg instanceof VarArg v) {
      ConInfo ci = env.get(v.id().key());
      if (ci == null && topEnv != null) {
        ci = topEnv.get(v.id().key());
      }
      if (ci != null && ci.con() != null
          && "GHC.Internal.Bignum.Integer".equals(ci.con().module())
          && "IS".equals(ci.con().name())
          && ci.args().size() == 1) {
        Expr body = k.apply(ci.args().get(0));
        if (body == null) {
          return null;
        }
        return body;
      }
      if (toIntFun == null) {
        return null;
      }
      Binder w = new Binder(freshLocal(v.id().name() + "_p64"), List.of(Rep.INT), false);
      Expr body = k.apply(new VarArg(w.id()));
      if (body == null) {
        return null;
      }
      return new CaseE(new App(toIntFun, List.of(new VarArg(v.id()))), w, primIntAlt(),
          List.of(new Alt("default", null, null, List.of(), body)));
    }
    if (arg instanceof LitArg) {
      Expr body = k.apply(arg);
      if (body == null) {
        return null;
      }
      return body;
    }
    return null;
  }

  /**
   * W34F Rule B: push `integerToInt#` through a ring op. On
   * `case ringOp(a[, b]) of t -> body` where `body` uses `t` exactly
   * once — as `case integerToInt#(t) of d -> rest` along the
   * unconditional single-default spine (at most 6 prefix levels) — the
   * ring computation moves to unboxed primops over the projected leaves.
   * Projections are emitted before the prefix, preserving the exact
   * forcing order. `ringOp` is `integerAdd`/`integerSub`/`integerMul`
   * (arity 2) or `integerNegate` (arity 1); `integerRem` never matches.
   */
  private Expr tryPushIntegerToIntThroughRing(OptCtx ctx, CaseE c, Map<String, ConInfo> env) {
    if (!"alg".equals(c.altType().t()) || c.alts().size() != 1) {
      return null;
    }
    Alt alt = c.alts().get(0);
    if (!"default".equals(alt.c()) || !alt.binders().isEmpty()
        || !isLiftedBinder(c.binder())) {
      return null;
    }
    TickPeel scrutPeel = peelTicks(c.scrut());
    if (!(scrutPeel.expr() instanceof App app)) {
      return null;
    }
    String primName;
    if (isIntegerFun(app.fun(), "integerAdd") && app.args().size() == 2) {
      primName = "+#";
    } else if (isIntegerFun(app.fun(), "integerSub") && app.args().size() == 2) {
      primName = "-#";
    } else if (isIntegerFun(app.fun(), "integerMul") && app.args().size() == 2) {
      primName = "*#";
    } else if (isIntegerFun(app.fun(), "integerNegate") && app.args().size() == 1) {
      primName = "negateInt#";
    } else {
      return null;
    }
    String tmpKey = c.binder().id().key();
    List<CaseE> prefix = new ArrayList<>();
    List<List<String>> prefixTicks = new ArrayList<>();
    Expr cur = alt.rhs();
    while (true) {
      List<String> levelTicks = new ArrayList<>();
      while (cur instanceof TickE t) {
        levelTicks.add(t.tick());
        cur = t.body();
      }
      if (!(cur instanceof CaseE cc) || cc.alts().size() != 1) {
        return null;
      }
      Alt ca = cc.alts().get(0);
      if (!"default".equals(ca.c()) || !ca.binders().isEmpty()) {
        return null;
      }
      TickPeel levelPeel = peelTicks(cc.scrut());
      if (levelPeel.expr() instanceof App tapp && isIntegerFun(tapp.fun(), "integerToInt#")
          && tapp.args().size() == 1 && tapp.args().get(0) instanceof VarArg vv
          && vv.id().key().equals(tmpKey)) {
        if (prefix.size() > 6 || !isIntBinder(cc.binder())) {
          return null;
        }
        String dstKey = cc.binder().id().key();
        if (dstKey.equals(tmpKey) || occursFree(ca.rhs(), tmpKey, Set.of())) {
          return null;
        }
        Set<String> prefixBound = new HashSet<>();
        for (CaseE p : prefix) {
          prefixBound.add(p.binder().id().key());
        }
        if (prefixBound.contains(tmpKey) || prefixBound.contains(dstKey)) {
          return null;
        }
        Binder wTmp = new Binder(freshLocal("pow2ring"), List.of(Rep.INT), false);
        Expr newRest = Substitution.apply(Map.of(dstKey, new VarArg(wTmp.id())), ca.rhs());
        if (newRest == null) {
          return null;
        }
        Expr tail = rewrapTicks(levelTicks,
            rewrapTicks(levelPeel.ticks(), newRest));
        for (int i = prefix.size() - 1; i >= 0; i--) {
          CaseE p = prefix.get(i);
          tail = rewrapTicks(prefixTicks.get(i),
              new CaseE(p.scrut(), p.binder(), p.altType(),
                  List.of(new Alt("default", null, null, List.of(), tail))));
        }
        Expr primTail = tail;
        String pn = primName;
        Ident projFun = tapp.fun();
        Expr built;
        if (app.args().size() == 2) {
          Arg aArg = app.args().get(0);
          Arg bArg = app.args().get(1);
          built = projectLow64(aArg, env, projFun,
              wa -> projectLow64(bArg, env, projFun,
                  wb -> new CaseE(intPrimOp(pn, List.of(wa, wb)), wTmp, primIntAlt(),
                      List.of(new Alt("default", null, null, List.of(), primTail)))));
        } else {
          Arg aArg = app.args().get(0);
          built = projectLow64(aArg, env, projFun,
              wa -> new CaseE(intPrimOp(pn, List.of(wa)), wTmp, primIntAlt(),
                  List.of(new Alt("default", null, null, List.of(), primTail))));
        }
        if (built == null) {
          return null;
        }
        ctx.recordMatch(NAME, "integer-mod-pow2-ring");
        ctx.recordRewrite(NAME, "integer-mod-pow2-ring");
        return rewrapTicks(scrutPeel.ticks(), built);
      }
      if (prefix.size() >= 6 || cc.binder().id().key().equals(tmpKey)
          || occursFree(levelPeel.expr(), tmpKey, Set.of())) {
        return null;
      }
      prefix.add(cc);
      prefixTicks.add(levelTicks);
      cur = ca.rhs();
    }
  }

  // ---------------- W34C rem-sign-adjust-zero ----------------
  //
  // GHC {@code -O2} compiles {@code x `mod` p /= 0} (Integral Int {@code mod}
  // via {@code $fIntegralInt_$cmod}) to {@code case remInt#(x, d) of r#} with
  // a {@code lit:0} zero arm and a {@code default} arm carrying the
  // sign-adjustment tower:
  //   {@code <#(d, 0) -> yn#; >#(x, 0); andI#; notI#; <#(x, 0); andI#; orI#;
  //   andI#(.., 1); -#(0, ..); andI#(.., d) -> s8;}
  //   {@code case +#(r#, s8) of mod# { lit:0 -> dead; default -> live }}.
  // On the {@code default} arm {@code r# != 0} and {@code 0 < |r#| < |d|}, so
  // {@code s8} is either {@code 0} ({@code mod# = r# != 0}) or {@code d}
  // ({@code mod# = r# + d != 0} since {@code 0 < |r# + d| < |d|}); the final
  // {@code lit:0} arm is unreachable. When none of the tower binders occurs
  // free in the live arm, the {@code default} arm folds to it. An
  // {@code ==#(mod#, 0)} / {@code /=#(mod#, 0)} comparison as the final
  // 2-arm case is folded the same way. Every deviation fails closed.
  private Expr tryFoldRemSignAdjustZero(OptCtx ctx, CaseE remCase) {
    if (!"prim".equals(remCase.altType().t())) {
      return null;
    }
    if (!(remCase.scrut() instanceof OpE remOp) || !isPrimop(remOp, "remInt#")
        || remOp.args().size() != 2 || remCase.alts().size() != 2) {
      return null;
    }
    Arg xArg = remOp.args().get(0);
    Arg dArg = remOp.args().get(1);
    Alt dflt = null;
    Alt zero = null;
    for (Alt a : remCase.alts()) {
      if ("default".equals(a.c()) && a.binders().isEmpty()) {
        if (dflt != null) {
          return null;
        }
        dflt = a;
      } else if ("lit".equals(a.c()) && isIntLit(a.lit(), "0") && a.binders().isEmpty()) {
        if (zero != null) {
          return null;
        }
        zero = a;
      } else {
        return null;
      }
    }
    if (dflt == null || zero == null || !(dflt.rhs() instanceof CaseE lvl)) {
      return null;
    }
    String rKey = remCase.binder().id().key();
    // L1: <#(d, 0) -> yn.
    Level l1 = asSingleLevel(lvl);
    if (l1 == null || !isPrimop(l1.op(), "<#") || !argEquals(l1.op().args(), dArg, 0)
        || !isIntLitArg(l1.op().args(), 1, "0")) {
      return null;
    }
    // L2: >#(x, 0).
    Level l2 = asSingleLevel(l1.body());
    if (l2 == null || !isPrimop(l2.op(), ">#") || !argEquals(l2.op().args(), xArg, 0)
        || !isIntLitArg(l2.op().args(), 1, "0")) {
      return null;
    }
    // L3: andI#(s0, yn) in either order.
    Level l3 = asSingleLevel(l2.body());
    if (l3 == null || !isPrimop(l3.op(), "andI#") || !isUnorderedPair(l3.op(), l2.key(), l1.key())) {
      return null;
    }
    // L4: notI#(yn).
    Level l4 = asSingleLevel(l3.body());
    if (l4 == null || !isPrimop(l4.op(), "notI#") || l4.op().args().size() != 1
        || !isVarKey(l4.op().args().get(0), l1.key())) {
      return null;
    }
    // L5: <#(x, 0).
    Level l5 = asSingleLevel(l4.body());
    if (l5 == null || !isPrimop(l5.op(), "<#") || !argEquals(l5.op().args(), xArg, 0)
        || !isIntLitArg(l5.op().args(), 1, "0")) {
      return null;
    }
    // L6: andI#(s3, s2) in either order.
    Level l6 = asSingleLevel(l5.body());
    if (l6 == null || !isPrimop(l6.op(), "andI#") || !isUnorderedPair(l6.op(), l5.key(), l4.key())) {
      return null;
    }
    // L7: orI#(s4, s1) in either order.
    Level l7 = asSingleLevel(l6.body());
    if (l7 == null || !isPrimop(l7.op(), "orI#") || !isUnorderedPair(l7.op(), l6.key(), l3.key())) {
      return null;
    }
    // L8: andI#(s5, 1) in either order.
    Level l8 = asSingleLevel(l7.body());
    if (l8 == null || !isPrimop(l8.op(), "andI#") || l8.op().args().size() != 2
        || !(isVarKey(l8.op().args().get(0), l7.key())
            && isIntLitArg(l8.op().args(), 1, "1")
            || isIntLitArg(l8.op().args(), 0, "1")
                && isVarKey(l8.op().args().get(1), l7.key()))) {
      return null;
    }
    // L9: -#(0, s6), exact order.
    Level l9 = asSingleLevel(l8.body());
    if (l9 == null || !isPrimop(l9.op(), "-#") || l9.op().args().size() != 2
        || !isIntLitArg(l9.op().args(), 0, "0")
        || !isVarKey(l9.op().args().get(1), l8.key())) {
      return null;
    }
    // L10: andI#(s7, d) in either order.
    Level l10 = asSingleLevel(l9.body());
    if (l10 == null || !isPrimop(l10.op(), "andI#") || l10.op().args().size() != 2
        || !(isVarKey(l10.op().args().get(0), l9.key()) && argEquals(l10.op().args(), dArg, 1)
            || argEquals(l10.op().args(), dArg, 0)
                && isVarKey(l10.op().args().get(1), l9.key()))) {
      return null;
    }
    FinalFold fin = matchFinalModCase(l10.body(), rKey, l10.key());
    if (fin == null) {
      return null;
    }
    Set<String> dead = new HashSet<>(
        List.of(rKey, l1.key(), l2.key(), l3.key(), l4.key(), l5.key(),
            l6.key(), l7.key(), l8.key(), l9.key(), l10.key(), fin.modKey()));
    if (fin.condKey() != null) {
      dead.add(fin.condKey());
    }
    if (dead.size() != (fin.condKey() != null ? 13 : 12)) {
      return null;
    }
    for (String key : dead) {
      if (occursFree(fin.liveArm(), key, Set.of())) {
        return null;
      }
    }
    ctx.recordMatch(NAME, "rem-sign-adjust-zero");
    List<Alt> alts = new ArrayList<>(remCase.alts().size());
    for (Alt a : remCase.alts()) {
      if (a == dflt) {
        alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), fin.liveArm()));
      } else {
        alts.add(a);
      }
    }
    ctx.recordRewrite(NAME, "rem-sign-adjust-zero");
    return new CaseE(remCase.scrut(), remCase.binder(), remCase.altType(), List.copyOf(alts));
  }

  /**
   * Fold a dead {@code -1} divisor arm into a {@code remInt#} divisor guard
   * (b82-scalar-divfold).
   * GHC emits guarded signed-remainder loops as
   * {@code case y of { 0# -> E0; -1# -> K; _ -> case remInt# x y of
   * { 0# -> K; _ -> D } }}, routing both the {@code -1} divisor and a zero
   * remainder to the same outcome (mathematically {@code x rem -1 == 0} for
   * every {@code x}, with no overflow unlike {@code quot}). When the two
   * {@code K} arms are structurally identical and {@code K} does not mention
   * the remainder binder, the {@code -1} arm is redundant: dropping it
   * routes {@code y == -1} through {@code remInt#}, which still yields
   * {@code K}. Soundness rests on the dividend already being evaluated:
   * routing {@code -1} through the primop forces {@code x}, so {@code x}
   * must be a literal or a variable proven evaluated on entry (a function
   * formal, a prim-case binder, or an unboxed field binder — all denote
   * evaluated words by calling convention and match semantics; see the
   * {@code evaluated} scope threaded by {@link #foldDivNegOneGuards}).
   * Anything else — differing arms, a live remainder binder, an unevaluated
   * dividend — keeps the guard unchanged.
   */
  private Expr tryFoldDivNegOneGuard(OptCtx ctx, CaseE c, Set<String> evaluated) {
    if (!"prim".equals(c.altType().t()) || c.alts().size() != 3) {
      return null;
    }
    if (!(c.scrut() instanceof App s) || !s.args().isEmpty()) {
      return null;
    }
    String yKey = s.fun().key();
    String wildKey = c.binder().id().key();
    Alt zeroArm = null;
    Alt negOneArm = null;
    Alt defaultArm = null;
    for (Alt a : c.alts()) {
      if ("default".equals(a.c())) {
        if (defaultArm != null || !a.binders().isEmpty()) {
          return null;
        }
        defaultArm = a;
      } else if ("lit".equals(a.c()) && a.binders().isEmpty() && a.lit() != null) {
        if (isIntLit(a.lit(), "0") && zeroArm == null) {
          zeroArm = a;
        } else if (isIntLit(a.lit(), "-1") && negOneArm == null) {
          negOneArm = a;
        } else {
          return null;
        }
      } else {
        return null;
      }
    }
    if (zeroArm == null || negOneArm == null || defaultArm == null) {
      return null;
    }
    if (!(defaultArm.rhs() instanceof CaseE rem) || !"prim".equals(rem.altType().t())
        || rem.alts().size() != 2 || !(rem.scrut() instanceof OpE op)
        || !isPrimop(op, "remInt#") || op.args().size() != 2) {
      return null;
    }
    Arg dividend = op.args().get(0);
    Arg divisor = op.args().get(1);
    if (!(divisor instanceof VarArg dv)
        || (!dv.id().key().equals(yKey) && !dv.id().key().equals(wildKey))) {
      return null;
    }
    // The dividend is forced on the folded path, so it must already denote
    // an evaluated word: a literal, or a variable in the evaluated scope.
    if (dividend instanceof VarArg xv) {
      if (!evaluated.contains(xv.id().key())) {
        return null;
      }
    } else if (!(dividend instanceof LitArg la && la.lit() != null
        && "number".equals(la.lit().kind()) && "int".equals(la.lit().type()))) {
      return null;
    }
    Alt remZero = null;
    Alt remDefault = null;
    for (Alt a : rem.alts()) {
      if ("default".equals(a.c())) {
        if (remDefault != null || !a.binders().isEmpty()) {
          return null;
        }
        remDefault = a;
      } else if ("lit".equals(a.c()) && a.binders().isEmpty() && isIntLit(a.lit(), "0")) {
        if (remZero != null) {
          return null;
        }
        remZero = a;
      } else {
        return null;
      }
    }
    if (remZero == null || remDefault == null) {
      return null;
    }
    if (!negOneArm.rhs().equals(remZero.rhs())) {
      return null;
    }
    String rKey = rem.binder().id().key();
    if (occursFree(negOneArm.rhs(), rKey, new HashSet<>())
        || occursFree(remDefault.rhs(), rKey, new HashSet<>())) {
      return null;
    }
    ctx.recordMatch(NAME, "div-neg-one-guard-fold");
    List<Alt> alts = new ArrayList<>(2);
    for (Alt a : c.alts()) {
      if (a != negOneArm) {
        alts.add(a);
      }
    }
    ctx.recordRewrite(NAME, "div-neg-one-guard-fold");
    return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
  }

  /** True for binders denoting an evaluated word (single live flat lane). */
  private static boolean isEvaluatedWordBinder(Binder b) {
    return b != null && b.reps() != null && b.reps().size() == 1
        && !b.reps().get(0).isRef() && !b.reps().get(0).isVoid();
  }

  /**
   * Top-down driver for {@link #tryFoldDivNegOneGuard}: threads the set of
   * binder keys denoting evaluated words (function formals, prim-case
   * binders, and unboxed field binders, all strict by calling convention
   * and match semantics) so the fold's dividend-forcing is sound. Every
   * binder kills its key first; only word-lane binders re-add it.
   */
  private Expr foldDivNegOneGuards(OptCtx ctx, Expr e, Set<String> evaluated) {
    if (e instanceof CaseE c) {
      Expr folded = tryFoldDivNegOneGuard(ctx, c, evaluated);
      CaseE cur = folded instanceof CaseE fc ? fc : c;
      Expr scrut = foldDivNegOneGuards(ctx, cur.scrut(), evaluated);
      Set<String> binderScope = new HashSet<>(evaluated);
      binderScope.remove(cur.binder().id().key());
      if (isEvaluatedWordBinder(cur.binder())) {
        binderScope.add(cur.binder().id().key());
      }
      List<Alt> alts = new ArrayList<>(cur.alts().size());
      boolean changed = folded != null || scrut != cur.scrut();
      for (Alt a : cur.alts()) {
        Set<String> altScope = new HashSet<>(binderScope);
        for (Binder b : a.binders()) {
          altScope.remove(b.id().key());
        }
        for (Binder b : a.binders()) {
          if (isEvaluatedWordBinder(b)) {
            altScope.add(b.id().key());
          }
        }
        Expr rhs = foldDivNegOneGuards(ctx, a.rhs(), altScope);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, cur.binder(), cur.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> inner = new HashSet<>(evaluated);
      for (Bind b : l.binds()) {
        inner.remove(b.binder().id().key());
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Rhs rhs = b.rhs();
        if (rhs instanceof Closure cl) {
          Closure folded = foldClosureDivGuards(ctx, cl, inner);
          if (folded != cl) {
            changed = true;
            rhs = folded;
          }
        }
        binds.add(rhs == b.rhs() ? b : new Bind(b.binder(), rhs));
      }
      Expr body = foldDivNegOneGuards(ctx, l.body(), inner);
      if (!changed && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = foldDivNegOneGuards(ctx, t.body(), evaluated);
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    return e;
  }

  /** Fold inside a nested closure, seeding its word-lane formals. */
  private Closure foldClosureDivGuards(OptCtx ctx, Closure cl, Set<String> outer) {
    Set<String> inner = new HashSet<>(outer);
    for (Binder a : cl.args()) {
      inner.remove(a.id().key());
    }
    for (Binder a : cl.args()) {
      if (isEvaluatedWordBinder(a)) {
        inner.add(a.id().key());
      }
    }
    Expr body = foldDivNegOneGuards(ctx, cl.body(), inner);
    if (body == cl.body()) {
      return cl;
    }
    return new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body, cl.typeReps(),
        cl.deadEnd());
  }

  /** One single-{@code default} pure-primop tower level. */
  private record Level(OpE op, String key, Expr body) {}

  /** The live arm of the final {@code mod#} case plus its binder keys. */
  private record FinalFold(Expr liveArm, String modKey, String condKey) {}

  /** Match one single-{@code default} primop- {@code CaseE} level. */
  private static Level asSingleLevel(Expr e) {
    if (!(e instanceof CaseE c) || !"prim".equals(c.altType().t())
        || !(c.scrut() instanceof OpE op) || !"primop".equals(op.op().k())
        || c.alts().size() != 1) {
      return null;
    }
    Alt a = c.alts().get(0);
    if (!"default".equals(a.c()) || !a.binders().isEmpty()) {
      return null;
    }
    return new Level(op, c.binder().id().key(), a.rhs());
  }

  /**
   * Match the final 2-arm {@code mod#} case: either {@code +#(r#, s8)} with
   * {@code lit:0} + {@code default}, or a single-{@code default} {@code +#}
   * level binding {@code mod#} feeding a 2-arm {@code ==#}/{@code /=#}
   * comparison on {@code (mod#, 0)}.
   */
  private static FinalFold matchFinalModCase(Expr e, String rKey, String s8Key) {
    if (e instanceof CaseE fin && "prim".equals(fin.altType().t())
        && fin.scrut() instanceof OpE op && "primop".equals(op.op().k())) {
      if ("+#".equals(op.op().name()) && isUnorderedVarPair(op, rKey, s8Key)) {
        Expr live = null;
        boolean sawZero = false;
        for (Alt a : fin.alts()) {
          if ("default".equals(a.c()) && a.binders().isEmpty()) {
            if (live != null) {
              return null;
            }
            live = a.rhs();
          } else if ("lit".equals(a.c()) && isIntLit(a.lit(), "0") && a.binders().isEmpty()) {
            if (sawZero) {
              return null;
            }
            sawZero = true;
          } else {
            return null;
          }
        }
        if (live != null && sawZero) {
          return new FinalFold(live, fin.binder().id().key(), null);
        }
        return null;
      }
      if (("==#".equals(op.op().name()) || "/=#".equals(op.op().name()))
          && op.args().size() == 2) {
        boolean negated = "/=#".equals(op.op().name());
        return matchFinalCmpCase(fin, op, negated);
      }
    }
    // Possible +#(r#, s8) level directly above the comparison case.
    Level plus = asSingleLevel(e);
    if (plus != null && isPrimop(plus.op(), "+#")
        && isUnorderedVarPair(plus.op(), rKey, s8Key)
        && plus.body() instanceof CaseE fin && "prim".equals(fin.altType().t())
        && fin.scrut() instanceof OpE op && "primop".equals(op.op().k())
        && ("==#".equals(op.op().name()) || "/=#".equals(op.op().name()))
        && op.args().size() == 2) {
      FinalFold inner = matchFinalCmpCase(fin, op, "/=#".equals(op.op().name()));
      if (inner != null && inner.modKey().equals(plus.key())) {
        return new FinalFold(inner.liveArm(), plus.key(), inner.condKey());
      }
    }
    return null;
  }

  /**
   * Match a 2-arm {@code ==#(mod#, 0)} / {@code /=#(mod#, 0)} case (either
   * argument order): for {@code ==#} the {@code lit:1} arm is dead and the
   * {@code default} (or {@code lit:0}) arm is live; for {@code /=#} it is
   * the other way round.
   */
  private static FinalFold matchFinalCmpCase(CaseE fin, OpE op, boolean negated) {
    String modKey = null;
    for (int i = 0; i < 2; i++) {
      if (op.args().get(i) instanceof VarArg va
          && op.args().get(1 - i) instanceof LitArg la && isIntLit(la.lit(), "0")) {
        modKey = va.id().key();
      }
    }
    if (modKey == null || fin.alts().size() != 2) {
      return null;
    }
    Expr live = null;
    boolean sawOther = false;
    for (Alt a : fin.alts()) {
      boolean isOne = "lit".equals(a.c()) && isIntLit(a.lit(), "1") && a.binders().isEmpty();
      boolean isZeroish = ("default".equals(a.c())
          || "lit".equals(a.c()) && isIntLit(a.lit(), "0")) && a.binders().isEmpty();
      if (!isOne && !isZeroish) {
        return null;
      }
      boolean armLive = negated ? isOne : isZeroish;
      if (armLive) {
        if (live != null) {
          return null;
        }
        live = a.rhs();
      } else {
        if (sawOther) {
          return null;
        }
        sawOther = true;
      }
    }
    if (live != null && sawOther) {
      return new FinalFold(live, modKey, fin.binder().id().key());
    }
    return null;
  }

  private static boolean isPrimop(OpE op, String name) {
    return "primop".equals(op.op().k()) && name.equals(op.op().name());
  }

  private static boolean isVarKey(Arg arg, String key) {
    return arg instanceof VarArg va && va.id().key().equals(key);
  }

  private static boolean argEquals(List<Arg> args, Arg want, int index) {
    if (index < 0 || index >= args.size()) {
      return false;
    }
    Arg got = args.get(index);
    if (got instanceof VarArg gv && want instanceof VarArg wv) {
      return gv.id().key().equals(wv.id().key());
    }
    return got instanceof LitArg gl && want instanceof LitArg wl && gl.lit().equals(wl.lit());
  }

  private static boolean isIntLitArg(List<Arg> args, int index, String value) {
    return index >= 0 && index < args.size() && args.get(index) instanceof LitArg la
        && isIntLit(la.lit(), value);
  }

  private static boolean isIntLit(Lit lit, String value) {
    return lit != null && "number".equals(lit.kind()) && "int".equals(lit.type())
        && value.equals(lit.value());
  }

  /** True when the 2-arg op is exactly {@code f(aKey, bKey)} in either order. */
  private static boolean isUnorderedPair(OpE op, String aKey, String bKey) {
    return op.args().size() == 2
        && (isVarKey(op.args().get(0), aKey) && isVarKey(op.args().get(1), bKey)
            || isVarKey(op.args().get(0), bKey) && isVarKey(op.args().get(1), aKey));
  }

  private static boolean isUnorderedVarPair(OpE op, String aKey, String bKey) {
    if (aKey.equals(bKey)) {
      return false;
    }
    return isUnorderedPair(op, aKey, bKey);
  }

  // ---------------- W34Q neg-sign-shift-fold ----------------
  //
  // GHC {@code -O2} lowers value-form {@code Int} {@code mod} with a
  // positive literal divisor (bytestring-builder-binary {@code payloadByte}
  // {@code ... mod 251} and {@code tag} {@code ... mod 65521}: {@code
  // remInt#} with a zero shortcut plus an {@code x}-sign adjust tower
  // (never the {@code divInt#}/{@code modInt#} primops, and never the W34C
  // predicate tower with its {@code notI#}/{@code orI#} divisor-sign
  // levels) to:
  //   {@code case <#(x#, 0) of s1 -> case andI#(s1, 1) of s2 ->
  //   case -#(0, s2) of s3 -> cont}
  // The three levels compute {@code x < 0 ? -1 : 0} with no other effect:
  // an arithmetic shift right by 63 computes the identical value for every
  // {@code Int#} (two's complement sign bit; shift amount 63 is in range on
  // the pinned 64-bit machine model; no overflow is possible). The rewrite
  // replaces the three cases with one {@code case uncheckedIShiftRA#(x#,
  // 63) of s3 -> cont}, reusing the {@code s3} binder so {@code cont} (the
  // {@code andI#(s3, d)} adjust step and everything below it) is untouched.
  // The rule is a pure local value identity, so it applies anywhere the
  // exact triple occurs (never benchmark-specific: any op, divisor, or
  // variable names may appear); every deviation fails closed.
  private Expr tryFoldNegSignShift(OptCtx ctx, CaseE c) {
    if (w34qDisabled()) {
      return null;
    }
    if (!"prim".equals(c.altType().t()) || c.alts().size() != 1) {
      return null;
    }
    Alt a1 = c.alts().get(0);
    if (!"default".equals(a1.c()) || !a1.binders().isEmpty()
        || !(c.scrut() instanceof OpE lt) || !isPrimop(lt, "<#")
        || lt.args().size() != 2 || !List.of(Rep.INT).equals(lt.resultReps())
        || !List.of(Rep.INT).equals(c.binder().reps())) {
      return null;
    }
    if (!(lt.args().get(0) instanceof VarArg xv)
        || !isIntLitArg(lt.args(), 1, "0")) {
      return null;
    }
    if (!(a1.rhs() instanceof CaseE c2) || !"prim".equals(c2.altType().t())
        || c2.alts().size() != 1) {
      return null;
    }
    Alt a2 = c2.alts().get(0);
    if (!"default".equals(a2.c()) || !a2.binders().isEmpty()
        || !(c2.scrut() instanceof OpE and1) || !isPrimop(and1, "andI#")
        || and1.args().size() != 2
        || !List.of(Rep.INT).equals(and1.resultReps())
        || !List.of(Rep.INT).equals(c2.binder().reps())) {
      return null;
    }
    String s1 = c.binder().id().key();
    if (!((isVarKey(and1.args().get(0), s1) && isIntLitArg(and1.args(), 1, "1"))
        || (isIntLitArg(and1.args(), 0, "1")
            && isVarKey(and1.args().get(1), s1)))) {
      return null;
    }
    if (!(a2.rhs() instanceof CaseE c3) || !"prim".equals(c3.altType().t())
        || c3.alts().size() != 1) {
      return null;
    }
    Alt a3 = c3.alts().get(0);
    if (!"default".equals(a3.c()) || !a3.binders().isEmpty()
        || !(c3.scrut() instanceof OpE neg) || !isPrimop(neg, "-#")
        || neg.args().size() != 2
        || !List.of(Rep.INT).equals(neg.resultReps())
        || !List.of(Rep.INT).equals(c3.binder().reps())) {
      return null;
    }
    if (!isIntLitArg(neg.args(), 0, "0")
        || !isVarKey(neg.args().get(1), c2.binder().id().key())) {
      return null;
    }
    String s2 = c2.binder().id().key();
    String s3 = c3.binder().id().key();
    String x = xv.id().key();
    if (s1.equals(s2) || s1.equals(s3) || s2.equals(s3) || x.equals(s1)
        || x.equals(s2) || x.equals(s3)) {
      return null;
    }
    Expr cont = a3.rhs();
    if (occursFree(cont, s1, Set.of()) || occursFree(cont, s2, Set.of())) {
      return null;
    }
    if (!Primops.supported("uncheckedIShiftRA#")) {
      return null;
    }
    ctx.recordMatch(NAME, "neg-sign-shift-fold");
    OpE shift = intPrimOp("uncheckedIShiftRA#",
        List.of(new VarArg(xv.id()), new LitArg(intLit(63))));
    ctx.recordRewrite(NAME, "neg-sign-shift-fold");
    return new CaseE(shift, c3.binder(), primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), cont)));
  }

  /**
   * A canonical {@code Integer} zero-divisor guard: {@code case m of
   * default -> D; IS x -> case x of default -> R; 0# -> divZeroError}.
   * The default arm is optional (exhaustive GHC output spells out
   * {@code IS}/{@code IP}/{@code IN} instead).
   */
  private record NonZeroGuard(
      Ident divisor,
      Alt defaultAlt,
      Alt isAlt,
      Binder isBinder,
      CaseE inner,
      Alt innerDefault,
      Alt innerError) {}

  /** Match the canonical guard shape against already-rewritten scrutinee. */
  private static NonZeroGuard matchNonZeroGuard(CaseE c, Expr scrut) {
    if (!"alg".equals(c.altType().t())) {
      return null;
    }
    if (!(scrut instanceof App s) || !s.args().isEmpty()) {
      return null;
    }
    Alt dflt = null;
    Alt is = null;
    for (Alt a : c.alts()) {
      if ("default".equals(a.c()) && a.binders().isEmpty()) {
        if (dflt == null) {
          dflt = a;
        }
      } else if ("data".equals(a.c()) && a.con() != null
          && "IS".equals(a.con().name()) && a.binders().size() == 1) {
        if (is == null) {
          is = a;
        }
      }
    }
    if (is == null) {
      return null;
    }
    Expr isRhs = stripTicks(is.rhs());
    if (!(isRhs instanceof CaseE inner)) {
      return null;
    }
    if (!"prim".equals(inner.altType().t())) {
      return null;
    }
    if (!(inner.scrut() instanceof App xs) || !xs.args().isEmpty()) {
      return null;
    }
    if (!xs.fun().key().equals(is.binders().get(0).id().key())) {
      return null;
    }
    Alt iDflt = null;
    Alt iErr = null;
    for (Alt ia : inner.alts()) {
      if ("default".equals(ia.c()) && ia.binders().isEmpty()) {
        if (iDflt == null) {
          iDflt = ia;
        }
      } else if ("lit".equals(ia.c()) && ia.lit() != null
          && "0".equals(ia.lit().value())
          && stripTicks(ia.rhs()) instanceof App ea
          && isDivZeroError(ea.fun())) {
        if (iErr == null) {
          iErr = ia;
        }
      }
    }
    if (iDflt == null || iErr == null) {
      return null;
    }
    return new NonZeroGuard(s.fun(), dflt, is, is.binders().get(0), inner, iDflt, iErr);
  }

  private static boolean isDivZeroError(Ident fun) {
    String n = fun.name();
    return "divZeroError".equals(n) || "overflowError".equals(n) || n.contains("divZero");
  }

  private static Expr stripTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /**
   * Nonzero facts for an alternative body: shadowed keys leave scope, the
   * non-{@code IS} arm of a guard and {@code IP}/{@code IN} arms prove the
   * scrutinee nonzero, and the taken arm of a zero check proves its scrutinee
   * nonzero.
   */
  private static Set<String> nzForAlt(Set<String> nz, CaseE c, Expr scrut, Alt a) {
    Set<String> inner = new HashSet<>(nz);
    inner.remove(c.binder().id().key());
    for (Binder b : a.binders()) {
      inner.remove(b.id().key());
    }
    if (!(scrut instanceof App s) || !s.args().isEmpty()) {
      return inner;
    }
    if ("default".equals(a.c()) && a.binders().isEmpty()) {
      if ("prim".equals(c.altType().t())) {
        if (hasDivZeroArm(c)) {
          inner.add(s.fun().key());
        }
      } else if ("alg".equals(c.altType().t()) && matchNonZeroGuard(c, scrut) != null) {
        inner.add(s.fun().key());
      }
      return inner;
    }
    if ("data".equals(a.c()) && a.con() != null && "alg".equals(c.altType().t())) {
      String cn = a.con().name();
      if ("IP".equals(cn) || "IN".equals(cn)) {
        inner.add(s.fun().key());
      }
    }
    return inner;
  }

  private static boolean hasDivZeroArm(CaseE c) {
    for (Alt ia : c.alts()) {
      if ("lit".equals(ia.c()) && ia.lit() != null && "0".equals(ia.lit().value())
          && stripTicks(ia.rhs()) instanceof App ea && isDivZeroError(ea.fun())) {
        return true;
      }
    }
    return false;
  }

  private static Set<String> nzWithoutArgs(Set<String> nz, List<Binder> args) {
    if (args.isEmpty()) {
      return new HashSet<>(nz);
    }
    Set<String> inner = new HashSet<>(nz);
    for (Binder a : args) {
      inner.remove(a.id().key());
    }
    return inner;
  }

  /**
   * Guard-aware rewrite of a canonical {@code Integer} zero-divisor guard.
   * Non-diverging arms are rewritten with the divisor (and, inside the taken
   * zero-check arm, the unboxed field) marked known-nonzero, then the
   * existing constructor fold and the redundant-guard fold run.
   */
  private Expr rewriteNonZeroGuard(OptCtx ctx, CaseE c, NonZeroGuard guard, Expr scrut,
      Map<String, ConInfo> env, Map<String, BoxPrimThunk> boxThunks,
      Set<String> knownNonZero, int unswitchDepth) {
    Set<String> baseNz = new HashSet<>(knownNonZero);
    baseNz.remove(c.binder().id().key());
    List<Alt> newAlts = new ArrayList<>(c.alts().size());
    boolean changed = scrut != c.scrut();
    for (Alt a : c.alts()) {
      Expr newRhs;
      if (a == guard.isAlt()) {
        newRhs = rewriteGuardIsArm(ctx, c, guard, scrut, env, boxThunks,
            baseNz, unswitchDepth);
      } else {
        newRhs = rewriteExpr(ctx, a.rhs(), envForAlt(env, c, scrut, a),
            boxThunksForAlt(boxThunks, c, a), nzForAlt(baseNz, c, scrut, a),
            unswitchDepth);
      }
      if (newRhs != a.rhs()) {
        changed = true;
      }
      newAlts.add(newRhs == a.rhs() ? a
          : new Alt(a.c(), a.con(), a.lit(), a.binders(), newRhs));
    }
    CaseE rebuilt = changed
        ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(newAlts)) : c;
    Expr cur = rebuilt;
    Expr folded = tryFoldCase(ctx, rebuilt, env, boxThunks);
    if (folded != null) {
      cur = folded;
      for (int i = 0; i < 8 && cur instanceof CaseE fc; i++) {
        Expr again = tryFoldCase(ctx, fc, env, boxThunks);
        if (again == null) {
          break;
        }
        cur = again;
      }
      if (!(cur instanceof CaseE)) {
        return cur;
      }
    }
    Expr guardFold = tryFoldNonZeroGuard(ctx, (CaseE) cur, knownNonZero);
    if (guardFold != null) {
      if (guardFold instanceof CaseE gf) {
        Expr cascade = tryFoldCase(ctx, gf, env, boxThunks);
        if (cascade != null) {
          return cascade;
        }
      }
      return guardFold;
    }
    return cur;
  }

  /** Rewrite the {@code IS x} arm: the taken zero-check arm knows {@code x}. */
  private Expr rewriteGuardIsArm(OptCtx ctx, CaseE c, NonZeroGuard guard, Expr scrut,
      Map<String, ConInfo> env, Map<String, BoxPrimThunk> boxThunks,
      Set<String> baseNz, int unswitchDepth) {
    CaseE inner = guard.inner();
    String mKey = guard.divisor().key();
    String xKey = guard.isBinder().id().key();
    Map<String, ConInfo> isEnv = envForAlt(env, c, scrut, guard.isAlt());
    Map<String, BoxPrimThunk> isBox = boxThunksForAlt(boxThunks, c, guard.isAlt());
    Expr iscrut = rewriteExpr(ctx, inner.scrut(), isEnv, isBox, baseNz, unswitchDepth);
    List<Alt> newAlts = new ArrayList<>(inner.alts().size());
    boolean changed = iscrut != inner.scrut();
    for (Alt ia : inner.alts()) {
      Set<String> iaNz = nzForAlt(baseNz, inner, iscrut, ia);
      if (ia == guard.innerDefault()) {
        iaNz.add(xKey);
        iaNz.add(mKey);
      }
      Expr newRhs = rewriteExpr(ctx, ia.rhs(), envForAlt(isEnv, inner, iscrut, ia),
          boxThunksForAlt(isBox, inner, ia), iaNz, unswitchDepth);
      if (newRhs != ia.rhs()) {
        changed = true;
      }
      newAlts.add(newRhs == ia.rhs() ? ia
          : new Alt(ia.c(), ia.con(), ia.lit(), ia.binders(), newRhs));
    }
    if (!changed) {
      return guard.isAlt().rhs();
    }
    return new CaseE(iscrut, inner.binder(), inner.altType(), List.copyOf(newAlts));
  }

  /**
   * Fold a redundant zero-divisor guard once its divisor is known nonzero:
   * the canonical two-arm guard folds to the default arm (which must not
   * mention the unboxed field), otherwise the inner zero check folds to its
   * taken arm. Returns null when the divisor is unknown or Capture blocks.
   */
  private Expr tryFoldNonZeroGuard(OptCtx ctx, CaseE c, Set<String> knownNonZero) {
    NonZeroGuard guard = matchNonZeroGuard(c, c.scrut());
    if (guard == null || !knownNonZero.contains(guard.divisor().key())) {
      return null;
    }
    String xKey = guard.isBinder().id().key();
    String innerCbKey = guard.inner().binder().id().key();
    ctx.recordMatch(NAME, "nonzero-int-guard-fold");
    Expr isTaken = guard.innerDefault().rhs();
    if (c.alts().size() >= 2
        && !occursFree(isTaken, xKey, new HashSet<>())
        && !occursFree(isTaken, innerCbKey, new HashSet<>())) {
      Alt witnessAlt = null;
      boolean allEquivalent = true;
      for (Alt a : c.alts()) {
        if (a == guard.isAlt()) {
          continue;
        }
        for (Binder b : a.binders()) {
          if (occursFree(a.rhs(), b.id().key(), new HashSet<>())) {
            allEquivalent = false;
            break;
          }
        }
        if (!allEquivalent || !alphaEqualExpr(isTaken, a.rhs(), Map.of())) {
          allEquivalent = false;
          break;
        }
        if (witnessAlt == null) {
          witnessAlt = a;
        }
      }
      if (allEquivalent && witnessAlt != null) {
        Expr folded = Substitution.apply(
            Map.of(c.binder().id().key(), new VarArg(guard.divisor())), witnessAlt.rhs());
        if (folded != null) {
          ctx.recordRewrite(NAME, "nonzero-int-guard-fold");
          return folded;
        }
      }
    }
    Expr isRhs = guard.innerDefault().rhs();
    Expr foldedInner = Substitution.apply(
        Map.of(guard.inner().binder().id().key(), new VarArg(guard.isBinder().id())), isRhs);
    if (foldedInner == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "nonzero-int-guard-fold");
    List<Alt> newAlts = new ArrayList<>(c.alts().size());
    for (Alt a : c.alts()) {
      if (a == guard.isAlt()) {
        newAlts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), foldedInner));
      } else {
        newAlts.add(a);
      }
    }
    return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(newAlts));
  }

  /** Alpha-equivalence check for duplicate non-zero divisor guard branches. */
  private static boolean alphaEqualExpr(Expr a, Expr b, Map<String, String> ren) {
    Expr x = stripTicks(a);
    Expr y = stripTicks(b);
    if (x instanceof App ax && y instanceof App ay) {
      String fx = ren.getOrDefault(ax.fun().key(), ax.fun().key());
      if (!fx.equals(ay.fun().key()) || ax.args().size() != ay.args().size()) {
        return false;
      }
      for (int i = 0; i < ax.args().size(); i++) {
        if (!alphaEqualArg(ax.args().get(i), ay.args().get(i), ren)) {
          return false;
        }
      }
      return true;
    }
    if (x instanceof ConE cx && y instanceof ConE cy) {
      if (!cx.con().key().equals(cy.con().key()) || cx.args().size() != cy.args().size()) {
        return false;
      }
      for (int i = 0; i < cx.args().size(); i++) {
        if (!alphaEqualArg(cx.args().get(i), cy.args().get(i), ren)) {
          return false;
        }
      }
      return true;
    }
    if (x instanceof OpE ox && y instanceof OpE oy) {
      if (!ox.op().equals(oy.op()) || ox.args().size() != oy.args().size()) {
        return false;
      }
      for (int i = 0; i < ox.args().size(); i++) {
        if (!alphaEqualArg(ox.args().get(i), oy.args().get(i), ren)) {
          return false;
        }
      }
      return true;
    }
    if (x instanceof LitE lx && y instanceof LitE ly) {
      return lx.lit().equals(ly.lit());
    }
    if (x instanceof CaseE cx && y instanceof CaseE cy) {
      if (!cx.altType().equals(cy.altType())
          || cx.alts().size() != cy.alts().size()
          || !alphaEqualExpr(cx.scrut(), cy.scrut(), ren)) {
        return false;
      }
      Map<String, String> baseRen = new HashMap<>(ren);
      baseRen.put(cx.binder().id().key(), cy.binder().id().key());
      for (int i = 0; i < cx.alts().size(); i++) {
        Alt ax = cx.alts().get(i);
        Alt ay = cy.alts().get(i);
        if (!ax.c().equals(ay.c())
            || !java.util.Objects.equals(ax.con(), ay.con())
            || !java.util.Objects.equals(ax.lit(), ay.lit())
            || ax.binders().size() != ay.binders().size()) {
          return false;
        }
        Map<String, String> altRen = new HashMap<>(baseRen);
        for (int j = 0; j < ax.binders().size(); j++) {
          altRen.put(ax.binders().get(j).id().key(), ay.binders().get(j).id().key());
        }
        if (!alphaEqualExpr(ax.rhs(), ay.rhs(), altRen)) {
          return false;
        }
      }
      return true;
    }
    return false;
  }

  private static boolean alphaEqualArg(Arg a, Arg b, Map<String, String> ren) {
    if (a instanceof VarArg va && b instanceof VarArg vb) {
      String ka = ren.getOrDefault(va.id().key(), va.id().key());
      return ka.equals(vb.id().key());
    }
    if (a instanceof LitArg la && b instanceof LitArg lb) {
      return la.lit().equals(lb.lit());
    }
    return false;
  }

  /**
   * Seed for a single-bind {@code let-no-escape} join: when the (rewritten)
   * body is a zero-divisor guard whose non-diverging arms all tail-jump to
   * the join (with no reference in the zero-error arm or scrutinee), every
   * entry proves the divisor nonzero.
   */
  private static Set<String> matchJoinGuardSeed(Expr body, String bindKey) {
    Expr b = stripTicks(body);
    if (!(b instanceof CaseE c)) {
      return Set.of();
    }
    NonZeroGuard guard = matchNonZeroGuard(c, c.scrut());
    if (guard == null || c.alts().size() < 2 || guard.inner().alts().size() != 2) {
      return Set.of();
    }
    if (guard.divisor().key().equals(bindKey) || occursFree(c.scrut(), bindKey, new HashSet<>())) {
      return Set.of();
    }
    Set<String> outerShadow = new HashSet<>();
    outerShadow.add(c.binder().id().key());
    for (Alt a : c.alts()) {
      if (a == guard.isAlt()) {
        Set<String> isShadow = new HashSet<>(outerShadow);
        isShadow.add(guard.isBinder().id().key());
        isShadow.add(guard.inner().binder().id().key());
        if (occursFree(guard.innerError().rhs(), bindKey, isShadow)) {
          return Set.of();
        }
        if (!isTailJumpTo(guard.innerDefault().rhs(), bindKey, isShadow)) {
          return Set.of();
        }
      } else {
        Set<String> altShadow = new HashSet<>(outerShadow);
        for (Binder bd : a.binders()) {
          altShadow.add(bd.id().key());
        }
        if (!isTailJumpTo(a.rhs(), bindKey, altShadow)) {
          return Set.of();
        }
      }
    }
    return Set.of(guard.divisor().key());
  }

  private static boolean isTailJumpTo(Expr e, String key, Set<String> shadowed) {
    Expr b = stripTicks(e);
    if (b instanceof App a) {
      return !shadowed.contains(a.fun().key())
          && a.fun().key().equals(key)
          && !argsFree(a.args(), key, shadowed);
    }
    if (b instanceof CaseE c) {
      if (occursFree(c.scrut(), key, shadowed) || c.alts().isEmpty()) {
        return false;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      for (Alt alt : c.alts()) {
        Set<String> altS = new HashSet<>(inner);
        for (Binder bd : alt.binders()) {
          altS.add(bd.id().key());
        }
        if (!isTailJumpTo(alt.rhs(), key, altS)) {
          return false;
        }
      }
      return true;
    }
    if (b instanceof LetE l && !l.rec()) {
      for (Bind bd : l.binds()) {
        if (bd.rhs() instanceof Closure bc) {
          Set<String> s = new HashSet<>(shadowed);
          for (Binder a : bc.args()) {
            s.add(a.id().key());
          }
          if (occursFree(bc.body(), key, s)) {
            return false;
          }
        } else if (bd.rhs() instanceof ConRhs cr && argsFree(cr.args(), key, shadowed)) {
          return false;
        }
      }
      Set<String> inner = new HashSet<>(shadowed);
      for (Bind bd : l.binds()) {
        inner.add(bd.binder().id().key());
      }
      return isTailJumpTo(l.body(), key, inner);
    }
    return false;
  }

  /** Scope-aware free-occurrence count, saturating at 3. */
  private static int countFreeOcc(Expr e, String key, Set<String> bound) {
    if (e instanceof App a) {
      int n = 0;
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        n++;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          n++;
        }
      }
      return Math.min(3, n);
    }
    if (e instanceof ConE c) {
      return Math.min(3, countFreeArgs(c.args(), key, bound));
    }
    if (e instanceof OpE o) {
      return Math.min(3, countFreeArgs(o.args(), key, bound));
    }
    if (e instanceof CaseE c) {
      int n = countFreeOcc(c.scrut(), key, bound);
      if (n >= 3) {
        return 3;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          alt.add(bd.id().key());
        }
        n += countFreeOcc(a.rhs(), key, alt);
        if (n >= 3) {
          return 3;
        }
      }
      return Math.min(3, n);
    }
    if (e instanceof LetE l) {
      int n = 0;
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder ba : cc.args()) {
            inner.add(ba.id().key());
          }
          n += countFreeOcc(cc.body(), key, inner);
        } else if (b.rhs() instanceof ConRhs cr) {
          n += countFreeArgs(cr.args(), key, rhsScope);
        }
        if (n >= 3) {
          return 3;
        }
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      return Math.min(3, n + countFreeOcc(l.body(), key, bodyScope));
    }
    if (e instanceof TickE t) {
      return countFreeOcc(t.body(), key, bound);
    }
    return 0;
  }

  private static int countFreeArgs(List<Arg> args, String key, Set<String> bound) {
    int n = 0;
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !bound.contains(v.id().key())
          && v.id().key().equals(key)) {
        n++;
      }
    }
    return n;
  }

  /**
   * Single-call {@code let-no-escape} join inlining: a non-recursive
   * {@code jumped-to} join referenced exactly once, by a saturated tail call,
   * beta-reduces in place over freshened binders. Capture risk fails closed.
   */
  private Expr tryInlineSingleJoin(OptCtx ctx, Bind b, Closure cl, Expr body) {
    ctx.recordMatch(NAME, "lne-single-inline");
    Closure fresh = alphaCloneClosure(cl, Map.of());
    if (fresh == null) {
      return null;
    }
    InlineTailCall inliner = new InlineTailCall(b.binder().id().key(), fresh);
    Expr out = inliner.run(body);
    if (out == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "lne-single-inline");
    return out;
  }

  /** Exactly-once saturated tail-call replacement over a freshened join. */
  private static final class InlineTailCall {
    final String key;
    final List<Binder> formals;
    final Expr joinBody;
    boolean found;
    boolean failed;

    InlineTailCall(String key, Closure fresh) {
      this.key = key;
      this.formals = fresh.args();
      this.joinBody = fresh.body();
    }

    Expr run(Expr e) {
      Expr out = go(e, new HashSet<>());
      if (failed || !found) {
        return null;
      }
      return out;
    }

    private Expr go(Expr e, Set<String> bound) {
      if (failed) {
        return e;
      }
      if (e instanceof App a) {
        if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
          if (found || a.args().size() != formals.size()) {
            failed = true;
            return e;
          }
          Map<String, Arg> sub = new HashMap<>();
          for (int i = 0; i < formals.size(); i++) {
            sub.put(formals.get(i).id().key(), a.args().get(i));
          }
          Expr r = Substitution.apply(sub, joinBody);
          if (r == null) {
            failed = true;
            return e;
          }
          found = true;
          return r;
        }
        if (argsFree(a.args(), key, bound)) {
          failed = true;
        }
        return e;
      }
      if (e instanceof ConE c) {
        if (argsFree(c.args(), key, bound)) {
          failed = true;
        }
        return e;
      }
      if (e instanceof OpE o) {
        if (argsFree(o.args(), key, bound)) {
          failed = true;
        }
        return e;
      }
      if (e instanceof LitE) {
        return e;
      }
      if (e instanceof CaseE c) {
        if (occursFree(c.scrut(), key, bound)) {
          failed = true;
          return e;
        }
        Set<String> inner = new HashSet<>(bound);
        inner.add(c.binder().id().key());
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean changed = false;
        for (Alt a : c.alts()) {
          Set<String> alt = new HashSet<>(inner);
          for (Binder bd : a.binders()) {
            alt.add(bd.id().key());
          }
          Expr rhs = go(a.rhs(), alt);
          if (failed) {
            return e;
          }
          if (rhs != a.rhs()) {
            changed = true;
          }
          alts.add(rhs == a.rhs() ? a
              : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
        if (!changed) {
          return e;
        }
        return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
      }
      if (e instanceof LetE l) {
        Set<String> rhsScope = new HashSet<>(bound);
        if (l.rec()) {
          for (Bind b : l.binds()) {
            rhsScope.add(b.binder().id().key());
          }
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            Set<String> inner = new HashSet<>(rhsScope);
            for (Binder ba : cc.args()) {
              inner.add(ba.id().key());
            }
            if (occursFree(cc.body(), key, inner)) {
              failed = true;
              return e;
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            if (argsFree(cr.args(), key, rhsScope)) {
              failed = true;
              return e;
            }
          }
        }
        Set<String> bodyScope = new HashSet<>(bound);
        for (Bind b : l.binds()) {
          bodyScope.add(b.binder().id().key());
        }
        Expr nb = go(l.body(), bodyScope);
        if (failed) {
          return e;
        }
        if (nb == l.body()) {
          return e;
        }
        return new LetE(l.noEscape(), l.rec(), l.binds(), nb);
      }
      if (e instanceof TickE t) {
        Expr nb = go(t.body(), bound);
        if (failed) {
          return e;
        }
        if (nb == t.body()) {
          return e;
        }
        return new TickE(t.tick(), nb);
      }
      return e;
    }
  }

  /**
   * Rule ({@code licm-nonzero-int}): 1-iteration unswitching over a
   * loop-invariant {@code Integer} divisor guard. Hoists a specialized
   * {@code go_nz} loop (with the divisor marked known-nonzero) over the
   * guard, redirecting the non-diverging arms' self-calls into it. The
   * {@code let rec} binding stays lazy, so 0-iteration strictness is
   * unchanged; the rewrite only fires when the hot body folds at least one
   * redundant guard away.
   */
  private Expr tryUnswitchNonZeroGuard(
      OptCtx ctx,
      boolean noEscape,
      Binder gBinder,
      Closure cl,
      CaseE c,
      Set<String> boundInsideLoop,
      Map<String, ConInfo> envAtSite,
      Set<String> nzAtSite,
      int unswitchDepth) {
    NonZeroGuard guard = matchNonZeroGuard(c, c.scrut());
    if (guard == null) {
      return null;
    }
    String mKey = guard.divisor().key();
    if (boundInsideLoop.contains(mKey)) {
      return null;
    }
    String gKey = gBinder.id().key();
    Set<String> innerShadow = new HashSet<>();
    innerShadow.add(c.binder().id().key());
    for (Alt a : c.alts()) {
      for (Binder b : a.binders()) {
        innerShadow.add(b.id().key());
      }
    }
    if (innerShadow.contains(gKey)) {
      return null;
    }
    boolean recurs = false;
    for (Alt a : c.alts()) {
      if ("lit".equals(a.c())) {
        continue;
      }
      if (occursFree(a.rhs(), gKey, innerShadow)) {
        recurs = true;
        break;
      }
    }
    if (!recurs) {
      return null;
    }
    if (!noEscape && worstCaseLanes(cl, guard.isAlt().binders()) > Abi.REGISTER_CAPACITY) {
      return null;
    }
    ctx.recordMatch(NAME, "licm-nonzero-int");
    Binder gNzBinder =
        new Binder(freshLocal(gBinder.id().name() + "_nz"), gBinder.reps(), false);
    Closure clHotRaw = alphaCloneClosure(cl, Map.of(gKey, gNzBinder.id()));
    if (clHotRaw == null) {
      return null;
    }
    Map<String, ConInfo> hotEnv = new HashMap<>(envAtSite);
    killShadowed(hotEnv, c.binder().id().key());
    for (Alt a : c.alts()) {
      for (Binder b : a.binders()) {
        killShadowed(hotEnv, b.id().key());
      }
    }
    Set<String> hotNz = nzWithoutArgs(nzAtSite, clHotRaw.args());
    hotNz.remove(gNzBinder.id().key());
    hotNz.add(mKey);
    long foldsBefore =
        ctx.statsFor(NAME).counters().getOrDefault("rewrote/nonzero-int-guard-fold", 0L);
    Expr hotBody = rewriteExpr(ctx, clHotRaw.body(),
        envWithoutArgs(hotEnv, clHotRaw.args()), hotNz, unswitchDepth + 1);
    long foldsAfter =
        ctx.statsFor(NAME).counters().getOrDefault("rewrote/nonzero-int-guard-fold", 0L);
    if (foldsAfter <= foldsBefore) {
      return null;
    }
    Map<String, Arg> goSub = Map.of(gKey, new VarArg(gNzBinder.id()));
    List<Alt> newAlts = new ArrayList<>(c.alts().size());
    for (Alt a : c.alts()) {
      Expr r = Substitution.apply(goSub, a.rhs());
      if (r == null) {
        return null;
      }
      newAlts.add(r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
    }
    ctx.recordRewrite(NAME, "licm-nonzero-int");
    boolean hotSelfRec =
        occursFree(hotBody, gNzBinder.id().key(), argKeySet(clHotRaw.args()));
    Closure clHot = new Closure(clHotRaw.update(), clHotRaw.ccs(), List.of(),
        clHotRaw.args(), hotBody, clHotRaw.typeReps(), clHotRaw.deadEnd());
    return new LetE(noEscape, hotSelfRec,
        List.of(new Bind(gNzBinder, clHot)),
        new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(newAlts)));
  }

  /**
   * Join-wrapped variant of {@link #tryUnswitchNonZeroGuard}: matches
   * {@code let-no-escape $j = <BODY_CALLING_GO> in <NONZERO_GUARD_CALLING_J>}
   * where {@code m} is loop-invariant and {@code $j}'s body recurses back to
   * {@code gBinder}. Hoists {@code go_nz} over {@code spineLet} and redirects
   * {@code gBinder -> go_nz} across the whole {@code spineLet}.
   */
  private Expr tryUnswitchJoinWrappedNonZeroGuard(
      OptCtx ctx,
      boolean noEscape,
      Binder gBinder,
      Closure cl,
      LetE spineLet,
      CaseE guardCase,
      Set<String> boundInsideLoop,
      Map<String, ConInfo> envAtSite,
      Set<String> nzAtSite,
      int unswitchDepth) {
    Bind jb = spineLet.binds().get(0);
    if (!(jb.rhs() instanceof Closure jcl) || !"jumped-to".equals(jcl.update())) {
      return null;
    }
    String jKey = jb.binder().id().key();
    NonZeroGuard guard = matchNonZeroGuard(guardCase, guardCase.scrut());
    if (guard == null || guardCase.alts().size() < 2) {
      return null;
    }
    String mKey = guard.divisor().key();
    if (boundInsideLoop.contains(mKey) || mKey.equals(jKey)) {
      return null;
    }
    if (matchJoinGuardSeed(guardCase, jKey).isEmpty()) {
      return null;
    }
    String gKey = gBinder.id().key();
    if (jKey.equals(gKey)) {
      return null;
    }
    Set<String> jShadow = argKeySet(jcl.args());
    if (!occursFree(jcl.body(), gKey, jShadow)) {
      return null;
    }
    if (!noEscape && worstCaseLanes(cl, guard.isAlt().binders()) > Abi.REGISTER_CAPACITY) {
      return null;
    }
    ctx.recordMatch(NAME, "licm-nonzero-int");
    Binder gNzBinder =
        new Binder(freshLocal(gBinder.id().name() + "_nz"), gBinder.reps(), false);
    Closure clHotRaw = alphaCloneClosure(cl, Map.of(gKey, gNzBinder.id()));
    if (clHotRaw == null) {
      return null;
    }
    Map<String, ConInfo> hotEnv = new HashMap<>(envAtSite);
    killShadowed(hotEnv, jKey);
    killShadowed(hotEnv, guardCase.binder().id().key());
    for (Alt a : guardCase.alts()) {
      for (Binder b : a.binders()) {
        killShadowed(hotEnv, b.id().key());
      }
    }
    Set<String> hotNz = nzWithoutArgs(nzAtSite, clHotRaw.args());
    hotNz.remove(gNzBinder.id().key());
    hotNz.add(mKey);
    long foldsBefore =
        ctx.statsFor(NAME).counters().getOrDefault("rewrote/nonzero-int-guard-fold", 0L);
    Expr hotBody = rewriteExpr(ctx, clHotRaw.body(),
        envWithoutArgs(hotEnv, clHotRaw.args()), hotNz, unswitchDepth + 1);
    long foldsAfter =
        ctx.statsFor(NAME).counters().getOrDefault("rewrote/nonzero-int-guard-fold", 0L);
    if (foldsAfter <= foldsBefore) {
      return null;
    }
    Expr redirected = null;
    if (isPureGuardOrTotalHelperPrefixToLet(cl.body(), spineLet, argKeySet(cl.args()))) {
      List<Arg> callArgs = new ArrayList<>(cl.args().size());
      for (Binder b : cl.args()) {
        callArgs.add(new VarArg(b.id()));
      }
      redirected = rewriteNonZeroGuardToDirectCall(
          guardCase, new App(gNzBinder.id(), List.copyOf(callArgs)));
    }
    if (redirected == null) {
      redirected = Substitution.apply(Map.of(gKey, new VarArg(gNzBinder.id())), spineLet);
    }
    if (redirected == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "licm-nonzero-int");
    boolean hotSelfRec =
        occursFree(hotBody, gNzBinder.id().key(), argKeySet(clHotRaw.args()));
    Closure clHot = new Closure(clHotRaw.update(), clHotRaw.ccs(), List.of(),
        clHotRaw.args(), hotBody, clHotRaw.typeReps(), clHotRaw.deadEnd());
    return new LetE(noEscape, hotSelfRec,
        List.of(new Bind(gNzBinder, clHot)),
        redirected);
  }

  /** Drop unused local bindings; returns the surviving binds. */
  private List<Bind> pruneDead(OptCtx ctx, List<Bind> binds, Expr body, boolean rec) {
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

  /**
   * W28F full-laziness float-out: hoist pure lambda-invariant binds out of
   * immediately-nested non-recursive closures into this (non-recursive)
   * {@code LetE}'s bind list. A bind floats when its right-hand side is
   * provably total (constructor allocation or an application of a total
   * Integer worker over already-bound variables, including
   * {@code $w$spowImpl1} with a literal non-negative exponent) and none of
   * its local free variables mentions the inner closure's formals or a
   * sibling bind that stays inside. Thunk allocation is pure, so sharing
   * the floated binding across applications preserves semantics; the
   * totality gate keeps laziness exception-exact (a binding that could
   * throw, such as {@code 2 ^ bits} for a negative {@code bits} that the
   * taken branch never forces, stays inside and rides the O(1)
   * {@code pow2} intrinsic instead).
   *
   * <p>Free-list maintenance is verifier-safe by construction: floated binds
   * keep their own (still outer-bound) free lists, and the shrunk closure
   * takes a superset of its exact free set (every old entry plus the
   * floated binder keys, all bound at or above this {@code LetE}), which
   * {@code JstgVerify} accepts while remaining codegen-exact.
   */
  private LetE tryFloatLambdaInvariants(OptCtx ctx, LetE l) {
    List<Bind> binds = l.binds();
    Set<String> outerKeys = new HashSet<>();
    for (Bind b : binds) {
      outerKeys.add(b.binder().id().key());
    }
    List<Bind> allFloated = new ArrayList<>();
    List<Bind> out = new ArrayList<>(binds.size());
    boolean fired = false;
    for (Bind b : binds) {
      if (!(b.rhs() instanceof Closure c)
          || "jumped-to".equals(c.update())
          || c.args().isEmpty()
          || !(c.body() instanceof LetE inner)
          || inner.rec()
          || inner.noEscape()) {
        out.add(b);
        continue;
      }
      String selfKey = b.binder().id().key();
      Set<String> argKeys = argKeySet(c.args());
      if (occursFree(c.body(), selfKey, argKeys)) {
        out.add(b);
        continue;
      }
      Set<String> allInnerKeys = new HashSet<>();
      for (Bind ib : inner.binds()) {
        allInnerKeys.add(ib.binder().id().key());
      }
      Set<String> floatedKeys = new HashSet<>();
      List<Bind> floated = new ArrayList<>();
      List<Bind> kept = new ArrayList<>();
      for (Bind ib : inner.binds()) {
        String ibKey = ib.binder().id().key();
        Set<String> blocked = new HashSet<>(argKeys);
        for (String k : allInnerKeys) {
          if (!floatedKeys.contains(k)) {
            blocked.add(k);
          }
        }
        blocked.remove(ibKey);
        if (isFloatableRhs(ib)
            && !anyBlocked(floatFreeKeys(ib), blocked)
            && !outerKeys.contains(ibKey)
            && !selfKey.equals(ibKey)
            && !occursFree(l, ibKey, Set.of())) {
          floated.add(ib);
          floatedKeys.add(ibKey);
          outerKeys.add(ibKey);
        } else {
          kept.add(ib);
        }
      }
      if (floated.isEmpty()) {
        out.add(b);
        continue;
      }
      Expr newInnerBody = kept.isEmpty()
          ? inner.body()
          : new LetE(inner.noEscape(), false, List.copyOf(kept), inner.body());
      List<Ident> newFree = new ArrayList<>();
      Set<String> added = new HashSet<>();
      for (Ident f : c.free()) {
        if (added.add(f.key())) {
          newFree.add(f);
        }
      }
      for (Bind fb : floated) {
        if (added.add(fb.binder().id().key())) {
          newFree.add(fb.binder().id());
        }
      }
      Closure shrunk = new Closure(c.update(), c.ccs(), List.copyOf(newFree),
          c.args(), newInnerBody, c.typeReps(), c.deadEnd());
      allFloated.addAll(floated);
      out.add(new Bind(b.binder(), shrunk));
      ctx.recordMatch(NAME, "licm-lambda-float");
      ctx.recordRewrite(NAME, "licm-lambda-float");
      fired = true;
    }
    if (!fired) {
      return null;
    }
    LetE res = new LetE(l.noEscape(), false, List.copyOf(out), l.body());
    for (int i = allFloated.size() - 1; i >= 0; i--) {
      res = new LetE(false, false, List.of(allFloated.get(i)), res);
    }
    return res;
  }

  /*
   * Note [Loop-invariant alloc float-out]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A recursive loop body that binds a pure constructor cell from
   * loop-invariant values at its top ({@code let t = C inv ... in ...})
   * rebuilds the cell every iteration. The cell is total (allocation
   * never bottoms) and non-strict (building it forces nothing), so
   * lifting it to a preheader above the loop preserves laziness and
   * exception behavior exactly while replacing N per-iteration
   * allocations with one. Candidates are {@code ConRhs} binds and, under
   * rule {@code licm-primop-float}, pure zero-argument {@code Closure}
   * thunks whose body is a single total bitwise/shift/arithmetic primop
   * ({@link #LICM_TOTAL_PRIMOPS}): thunk allocation stays lazy, the
   * primop cannot bottom (quot/rem are excluded, per INV-RTS-002), and
   * sharing the memoized pure result across iterations is sound.
   * Single-arm unboxed projection reads ({@code
   * licm-unboxed-read-float}) float identically: the case only
   * reifies an unboxed field/binder of its scrutinee. Order predicates
   * and total conversions ({@code licm-compare-float}) float under the
   * primop rule for the same reason: their unboxed operands are
   * evaluated values and the operation itself cannot bottom, so the
   * per-iteration recomputation of an invariant compare is exactly the
   * waste the float removes. {@code quot}/{@code rem} stay excluded.
   * {@code jumped-to}/{@code single-entry} closures never float.
   * Candidates mention neither the loop formals, the
   * loop key itself, nor a sibling bind that stays inside; the loop
   * entry body must not mention the floated key (no capture), the key
   * must be unique in the inner group and must not shadow a loop-bound
   * key, and joins ({@code noEscape}) stay put. Mentions elsewhere
   * inside the loop need no gate (bound uses stay bound, sibling uses
   * observe the same value, and nested-capture entries keep resolving
   * above the loop, as {@link JstgVerify} rule 3 requires). The loop
   * closure grows its declared free list by the floated keys, exactly as
   * {@link #tryFloatLambdaInvariants} does. Zero benchmark, module,
   * symbol, or literal recognition: gates are purely structural
   * ({@code ConRhs} plus scope membership).
   */
  /** One plain-let spine level of {@link #tryFloatLoopInvariantAllocs}. */
  private static final class SpineLevel {
    private final List<String> ticks;
    private final LetE let;
    private final List<Bind> kept = new ArrayList<>();

    private SpineLevel(List<String> ticks, LetE let) {
      this.ticks = ticks;
      this.let = let;
    }
  }

  private Expr tryFloatLoopInvariantAllocs(OptCtx ctx, LetE l) {
    Bind b = l.binds().get(0);
    if (!(b.rhs() instanceof Closure c) || !isLoopFunctionClosure(c) || c.body() == null) {
      return null;
    }
    // W292 spine float: peel up to three plain non-recursive,
    // non-join-point let levels (ticks re-wrap at their own level) so an
    // invariant compare / shift-mask guard / length read bound BELOW a
    // variant accumulator let floats to the preheader too, exactly like
    // the below-variant peel in LoopBodyNormalizePass. Variant binds stay
    // at their level; every candidate still passes the blocked-set gate.
    List<SpineLevel> levels = new ArrayList<>();
    List<String> pendingTicks = null;
    Expr core = c.body();
    while (levels.size() < 3) {
      while (core instanceof TickE t) {
        if (pendingTicks == null) {
          pendingTicks = new ArrayList<>();
        }
        pendingTicks.add(t.tick());
        core = t.body();
      }
      if (core instanceof LetE le && !le.rec() && !le.noEscape()
          && le.binds() != null && !le.binds().isEmpty()) {
        levels.add(new SpineLevel(pendingTicks, le));
        pendingTicks = null;
        core = le.body();
      } else {
        break;
      }
    }
    if (levels.isEmpty()) {
      return null;
    }
    String selfKey = b.binder().id().key();
    Set<String> loopInternal = argKeySet(c.args());
    loopInternal.add(selfKey);
    Set<String> allInnerKeys = new HashSet<>();
    Map<String, Integer> innerKeyCounts = new HashMap<>();
    for (SpineLevel lv : levels) {
      for (Bind ib : lv.let.binds()) {
        allInnerKeys.add(ib.binder().id().key());
        innerKeyCounts.merge(ib.binder().id().key(), 1, Integer::sum);
      }
    }
    Set<String> floatedKeys = new HashSet<>();
    boolean primopFloated = false;
    boolean compareFloated = false;
    boolean guardFloated = false;
    boolean readFloated = false;
    List<Bind> floated = new ArrayList<>();
    for (SpineLevel lv : levels) {
      for (Bind ib : lv.let.binds()) {
        String ibKey = ib.binder().id().key();
        boolean primopThunk = isInvariantPrimopThunk(ib);
        boolean readThunk = isInvariantUnboxedReadThunk(ib);
        boolean guardThunk = isInvariantGuardThunk(ib);
        if ((!(ib.rhs() instanceof ConRhs) && !primopThunk && !readThunk && !guardThunk)
            || loopInternal.contains(ibKey)) {
          lv.kept.add(ib);
          continue;
        }
        Set<String> blocked = new HashSet<>(loopInternal);
        for (String k : allInnerKeys) {
          if (!floatedKeys.contains(k)) {
            blocked.add(k);
          }
        }
        blocked.remove(ibKey);
        // The entry body must not mention the floated key: the preheader
        // wraps the loop, so an entry-side reference to an outer binding of
        // the same key would be captured. Mentions elsewhere inside the loop
        // need no gate: bound uses stay bound, sibling value uses observe the
        // same closed-over-outer value, and nested-capture (free-list)
        // entries keep resolving because the floated cell stays in scope
        // above the loop — which is exactly what JstgVerify rule 3 requires.
        // The key must also be unique in the spine so no sibling shadows it.
        if (!anyBlocked(floatFreeKeys(ib), blocked)
            && !selfKey.equals(ibKey)
            && innerKeyCounts.getOrDefault(ibKey, 0) == 1
            && !occursFree(l.body(), ibKey, Set.of())) {
          floated.add(ib);
          primopFloated |= primopThunk;
          compareFloated |= primopThunk && isCompareConvThunk(ib);
          guardFloated |= guardThunk;
          readFloated |= readThunk;
          floatedKeys.add(ibKey);
        } else {
          lv.kept.add(ib);
        }
      }
    }
    if (floated.isEmpty()) {
      return null;
    }
    Expr newInnerBody = core;
    for (int i = levels.size() - 1; i >= 0; i--) {
      SpineLevel lv = levels.get(i);
      Expr rebuilt = lv.kept.isEmpty() ? newInnerBody
          : new LetE(lv.let.noEscape(), false, List.copyOf(lv.kept), newInnerBody);
      newInnerBody = wrapTicks(lv.ticks, rebuilt);
    }
    newInnerBody = wrapTicks(pendingTicks, newInnerBody);
    List<Ident> newFree = new ArrayList<>();
    Set<String> added = new HashSet<>();
    for (Ident f : c.free()) {
      if (added.add(f.key())) {
        newFree.add(f);
      }
    }
    for (Bind fb : floated) {
      if (added.add(fb.binder().id().key())) {
        newFree.add(fb.binder().id());
      }
    }
    Closure shrunk = new Closure(c.update(), c.ccs(), List.copyOf(newFree),
        c.args(), newInnerBody, c.typeReps(), c.deadEnd());
    LetE res =
        new LetE(l.noEscape(), true, List.of(new Bind(b.binder(), shrunk)), l.body());
    for (int i = floated.size() - 1; i >= 0; i--) {
      res = new LetE(false, false, List.of(floated.get(i)), res);
    }
    String rule = guardFloated ? "licm-shift-mask-guard-float"
        : compareFloated ? "licm-compare-float"
        : primopFloated ? "licm-primop-float"
        : readFloated ? "licm-unboxed-read-float" : "licm-loop-alloc-float";
    ctx.recordMatch(NAME, rule);
    ctx.recordRewrite(NAME, rule);
    return res;
  }

  /** Re-wrap peeled profiling ticks (in peel order) around {@code body}. */
  private static Expr wrapTicks(List<String> ticks, Expr body) {
    Expr out = body;
    if (ticks != null) {
      for (int i = ticks.size() - 1; i >= 0; i--) {
        out = new TickE(ticks.get(i), out);
      }
    }
    return out;
  }

  /**
   * {@code licm-shift-mask-guard-float} candidate shape (W292): a pure
   * zero-argument thunk whose (tick-unwrapped) body is a {@code prim}
   * case with one {@code default} and up to three distinct {@code lit}
   * arms over a single total primop scrutinee (a shift/mask/compare or
   * sizeof length read in {@link #LICM_TOTAL_PRIMOPS}), every arm
   * returning a bare variable force or a literal. The masking primop
   * cannot bottom and the invariant scrutinee selects the same arm on
   * every iteration, so sharing the memoized guard result across
   * iterations is sound once the caller's blocked-set gate proves the
   * operands loop-invariant. Duplicate literals, missing default,
   * non-total scrutinee primops (quot/rem excluded), and effectful arm
   * bodies all fail closed. See Note [Loop-invariant alloc float-out].
   */
  private static boolean isInvariantGuardThunk(Bind ib) {
    if (!(ib.rhs() instanceof Closure c) || c.args() == null || !c.args().isEmpty()
        || "jumped-to".equals(c.update()) || "single-entry".equals(c.update())) {
      return false;
    }
    Expr body = c.body();
    while (body instanceof TickE t) {
      body = t.body();
    }
    if (!(body instanceof CaseE sc) || sc.altType() == null || !"prim".equals(sc.altType().t())
        || sc.binder() == null || !isUnboxedBinder(sc.binder())
        || sc.alts() == null || sc.alts().size() < 2 || sc.alts().size() > MAX_PRIM_GUARD_ARMS
        || !(sc.scrut() instanceof OpE o) || o.op() == null || !"primop".equals(o.op().k())
        || o.op().name() == null || !LICM_TOTAL_PRIMOPS.contains(o.op().name())
        || o.args() == null || o.resultReps() == null || o.resultReps().size() != 1
        || o.resultReps().get(0) == null) {
      return false;
    }
    for (Arg a : o.args()) {
      if (a instanceof VarArg va) {
        if (va.id() == null || va.id().key() == null) {
          return false;
        }
      } else if (!(a instanceof LitArg)) {
        return false;
      }
    }
    int defaults = 0;
    Set<String> litKeys = new HashSet<>();
    for (Alt alt : sc.alts()) {
      if (alt == null || alt.rhs() == null) {
        return false;
      }
      if ("default".equals(alt.c())) {
        defaults++;
      } else if ("lit".equals(alt.c()) && alt.lit() != null
          && alt.lit().kind() != null && alt.lit().value() != null) {
        if (!litKeys.add(alt.lit().kind() + "#" + alt.lit().value())) {
          return false;
        }
      } else {
        return false;
      }
      Expr rhs = alt.rhs();
      while (rhs instanceof TickE t) {
        rhs = t.body();
      }
      boolean bareForce = rhs instanceof App app && app.fun() != null
          && app.fun().key() != null && app.args() != null && app.args().isEmpty();
      if (!bareForce && !(rhs instanceof LitE)) {
        return false;
      }
    }
    return defaults == 1;
  }

  /**
   * {@code licm-primop-float} candidate shape: a pure zero-argument thunk
   * whose (tick-unwrapped) body is one total Int#/Word# primop with a
   * single unboxed result rep. Loop invariance of the operands is proven
   * by the caller's blocked-set gate over {@link #floatFreeKeys}; see
   * Note [Loop-invariant alloc float-out].
   */
  private static boolean isInvariantPrimopThunk(Bind ib) {
    if (!(ib.rhs() instanceof Closure c) || c.args() == null || !c.args().isEmpty()
        || "jumped-to".equals(c.update()) || "single-entry".equals(c.update())) {
      return false;
    }
    Expr body = c.body();
    while (body instanceof TickE t) {
      body = t.body();
    }
    if (!(body instanceof OpE o) || o.op() == null || !"primop".equals(o.op().k())
        || o.op().name() == null || !LICM_TOTAL_PRIMOPS.contains(o.op().name())
        || o.args() == null || o.resultReps() == null || o.resultReps().size() != 1
        || o.resultReps().get(0) == null) {
      return false;
    }
    for (Arg a : o.args()) {
      if (a instanceof VarArg va) {
        if (va.id() == null || va.id().key() == null) {
          return false;
        }
      } else if (!(a instanceof LitArg)) {
        return false;
      }
    }
    return true;
  }

  /**
   * True when a floated primop thunk's (tick-unwrapped) primop is an
   * order predicate or a total conversion, for {@code licm-compare-float}
   * attribution. See {@link #LICM_COMPARE_CONV_PRIMOPS}.
   */
  private static boolean isCompareConvThunk(Bind ib) {
    if (!(ib.rhs() instanceof Closure c) || c.body() == null) {
      return false;
    }
    Expr body = c.body();
    while (body instanceof TickE t) {
      body = t.body();
    }
    return body instanceof OpE o && o.op() != null && o.op().name() != null
        && LICM_COMPARE_CONV_PRIMOPS.contains(o.op().name());
  }

  /**
   * {@code licm-unboxed-read-float} candidate shape: a pure
   * zero-argument thunk whose (tick-unwrapped) body is a single-arm
   * case returning one unboxed binder -- the {@code prim} default arm
   * returning the case binder, or an {@code alg} {@code data} arm
   * returning one unboxed field binder -- over a bare-variable
   * scrutinee. The projection cannot bottom beyond the scrutinee's
   * own forcing, which the first iteration performs anyway; sharing
   * the memoized read across iterations is sound once the caller's
   * blocked-set gate proves the scrutinee loop-invariant. See Note
   * [Loop-invariant alloc float-out].
   */
  private static boolean isInvariantUnboxedReadThunk(Bind ib) {
    if (!(ib.rhs() instanceof Closure c) || c.args() == null || !c.args().isEmpty()
        || "jumped-to".equals(c.update()) || "single-entry".equals(c.update())) {
      return false;
    }
    Expr body = c.body();
    while (body instanceof TickE t) {
      body = t.body();
    }
    if (!(body instanceof CaseE sc) || sc.altType() == null || sc.altType().t() == null
        || sc.binder() == null || sc.binder().id() == null
        || sc.alts() == null || sc.alts().size() != 1
        || !(sc.scrut() instanceof App scrut) || scrut.fun() == null
        || scrut.args() == null || !scrut.args().isEmpty()) {
      return false;
    }
    Alt alt = sc.alts().get(0);
    if (alt == null || alt.rhs() == null || alt.binders() == null
        || !(alt.rhs() instanceof App app) || app.fun() == null
        || app.fun().key() == null || app.args() == null || !app.args().isEmpty()) {
      return false;
    }
    boolean primDefault = "prim".equals(sc.altType().t()) && "default".equals(alt.c());
    boolean algData = "alg".equals(sc.altType().t()) && "data".equals(alt.c());
    if (!primDefault && !algData) {
      return false;
    }
    if (primDefault && app.fun().key().equals(sc.binder().id().key())) {
      return isUnboxedBinder(sc.binder());
    }
    for (Binder f : alt.binders()) {
      if (f != null && f.id() != null && app.fun().key().equals(f.id().key())) {
        return isUnboxedBinder(f);
      }
    }
    return false;
  }

  /** True for a binder with exactly one non-lifted, non-void representation. */
  private static boolean isUnboxedBinder(Binder b) {
    if (b == null || b.reps() == null || b.reps().size() != 1 || b.reps().get(0) == null) {
      return false;
    }
    Rep.Kind kind = b.reps().get(0).kind();
    return kind != Rep.Kind.LIFTED && kind != Rep.Kind.VOID;
  }

  /** W28F: local free-variable keys of a float candidate bind RHS. */
  private static Set<String> floatFreeKeys(Bind b) {
    Set<String> out = new HashSet<>();
    if (b.rhs() instanceof ConRhs cr) {
      collectUnboundArgKeys(cr.args(), new HashSet<>(), out);
    } else if (b.rhs() instanceof Closure c) {
      collectUnboundLocalKeys(c.body(), argKeySet(c.args()), out);
    }
    return out;
  }

  /** True when any free key is blocked, without a stream allocation. */
  private static boolean anyBlocked(Set<String> freeKeys, Set<String> blocked) {
    for (String k : freeKeys) {
      if (blocked.contains(k)) {
        return true;
      }
    }
    return false;
  }

  /** W28F: true when a bind RHS is provably total (float-safe). */
  private static boolean isFloatableRhs(Bind b) {
    if (b.rhs() instanceof ConRhs) {
      return true;
    }
    if (b.rhs() instanceof Closure c) {
      if ("jumped-to".equals(c.update()) || "single-entry".equals(c.update())
          || !c.args().isEmpty()) {
        return false;
      }
      Expr body = c.body();
      while (body instanceof TickE t) {
        body = t.body();
      }
      if (body instanceof ConE) {
        return true;
      }
      if (body instanceof App app) {
        return isTotalFloatableApp(app);
      }
    }
    return false;
  }

  /** W28F: total Integer workers safe to share across applications. */
  private static boolean isTotalFloatableApp(App app) {
    Ident f = app.fun();
    String m = f.module();
    String n = f.name();
    if ("GHC.Internal.Bignum.Integer".equals(m)
        && ("integerAdd".equals(n) || "integerSub".equals(n)
            || "integerMul".equals(n) || "integerNegate".equals(n))) {
      return true;
    }
    if ("GHC.Internal.Real".equals(m)
        && ("$w$spowImpl1".equals(n) || "$w$spowImpl".equals(n))) {
      if (app.args() == null || app.args().size() != 2) {
        return false;
      }
      Arg exp = app.args().get(1);
      if (exp instanceof LitArg lit && lit.lit() != null
          && "number".equals(lit.lit().kind())) {
        try {
          return Long.parseLong(lit.lit().value()) >= 0L;
        } catch (NumberFormatException e) {
          return false;
        }
      }
    }
    return false;
  }

  /*
   * Note [Single-pass free keys]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The loop-worker harvest asked one question per group key per body:
   * {@code mentionsNoGroupKey} ran one {@link #occursFree} full-tree scan
   * per group key, and {@link #recursiveBindKeys} built its cycle edges
   * with one scan per key per body -- {@code O(V^2 * N)} per top-level
   * {@code rec} group and per nested {@code rec} let, which dominated
   * compile time on large modules. {@link #freeKeys} collects the exact
   * free-key set of one body in a single pass, so both call sites test set
   * membership instead: one sweep per body, {@code O(V * N)} edge work.
   * The traversal mirrors {@link #occursFree} exactly -- the same binder
   * shadowing at every {@code case} / alternative / {@code let} / closure
   * boundary and the same recorded capture-list discipline (a closure
   * {@code free} entry counts unless its key is bound) -- adding keys
   * instead of comparing against one, so {@code freeKeys(e).contains(k)}
   * answers exactly what {@code occursFree(e, k, Set.of())} answers and
   * every analyzer decision downstream is unchanged. Keyed only on binder
   * keys and expression shapes: no benchmark, module, symbol, literal, or
   * constant is recognized anywhere.
   */
  /**
   * Free binder keys of one expression in a single pass. See Note
   * [Single-pass free keys]: the traversal mirrors {@link #occursFree}
   * exactly, so membership answers match one scan per key.
   */
  static Set<String> freeKeys(Expr e) {
    Set<String> out = new HashSet<>();
    freeKeysInto(e, Set.of(), out);
    return out;
  }

  private static void freeKeysInto(Expr e, Set<String> bound, Set<String> out) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      argsFreeKeys(c.args(), bound, out);
      return;
    }
    if (e instanceof OpE o) {
      argsFreeKeys(o.args(), bound, out);
      return;
    }
    if (e instanceof CaseE c) {
      freeKeysInto(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        freeKeysInto(a.rhs(), alt, out);
      }
      return;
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
            if (!inner.contains(f.key())) {
              out.add(f.key());
            }
          }
          freeKeysInto(c.body(), inner, out);
        } else if (b.rhs() instanceof ConRhs cr) {
          argsFreeKeys(cr.args(), rhsScope, out);
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      freeKeysInto(l.body(), body, out);
      return;
    }
    if (e instanceof TickE t) {
      freeKeysInto(t.body(), bound, out);
    }
  }

  private static void argsFreeKeys(List<Arg> args, Set<String> bound, Set<String> out) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
        out.add(v.id().key());
      }
    }
  }

  /** True when {@code key} occurs free in {@code e} (scope-aware). */
  static boolean occursFree(Expr e, String key, Set<String> bound) {
    // One seed copy, then a single add/remove-disciplined walk: the same
    // shadowing decisions without a set copy per case/alt/let/closure
    // node. The seed copy also protects immutable caller sets.
    Map<String, Integer> depth = new HashMap<>(bound.size() * 2 + 1);
    for (String k : bound) {
      depth.put(k, 1);
    }
    return occursFreeDepth(e, key, depth);
  }

  /** Depth-counted scope put: shadowing the same key restores exactly. */
  private static void depthAdd(Map<String, Integer> scope, String key) {
    scope.put(key, scope.getOrDefault(key, 0) + 1);
  }

  /** Remove one shadowing layer, dropping the key at zero. */
  private static void depthRemove(Map<String, Integer> scope, String key) {
    int n = scope.getOrDefault(key, 0);
    if (n <= 1) {
      scope.remove(key);
    } else {
      scope.put(key, n - 1);
    }
  }

  private static boolean occursFreeDepth(Expr e, String key, Map<String, Integer> bound) {
    if (e instanceof App a) {
      if (!bound.containsKey(a.fun().key()) && a.fun().key().equals(key)) {
        return true;
      }
      return argsFreeDepth(a.args(), key, bound);
    }
    if (e instanceof ConE c) {
      return argsFreeDepth(c.args(), key, bound);
    }
    if (e instanceof OpE o) {
      return argsFreeDepth(o.args(), key, bound);
    }
    if (e instanceof CaseE c) {
      if (occursFreeDepth(c.scrut(), key, bound)) {
        return true;
      }
      depthAdd(bound, c.binder().id().key());
      try {
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            depthAdd(bound, b.id().key());
          }
          boolean hit;
          try {
            hit = occursFreeDepth(a.rhs(), key, bound);
          } finally {
            for (Binder b : a.binders()) {
              depthRemove(bound, b.id().key());
            }
          }
          if (hit) {
            return true;
          }
        }
        return false;
      } finally {
        depthRemove(bound, c.binder().id().key());
      }
    }
    if (e instanceof LetE l) {
      List<String> rhsAdded = new ArrayList<>();
      if (l.rec()) {
        for (Bind b : l.binds()) {
          depthAdd(bound, b.binder().id().key());
          rhsAdded.add(b.binder().id().key());
        }
      }
      try {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            for (Binder a : c.args()) {
              depthAdd(bound, a.id().key());
            }
            try {
              for (Ident f : c.free()) {
                if (!bound.containsKey(f.key()) && f.key().equals(key)) {
                  return true;
                }
              }
              if (occursFreeDepth(c.body(), key, bound)) {
                return true;
              }
            } finally {
              for (Binder a : c.args()) {
                depthRemove(bound, a.id().key());
              }
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            if (argsFreeDepth(cr.args(), key, bound)) {
              return true;
            }
          }
        }
      } finally {
        for (String k : rhsAdded) {
          depthRemove(bound, k);
        }
      }
      List<String> bodyAdded = new ArrayList<>();
      for (Bind b : l.binds()) {
        depthAdd(bound, b.binder().id().key());
        bodyAdded.add(b.binder().id().key());
      }
      try {
        return occursFreeDepth(l.body(), key, bound);
      } finally {
        for (String k : bodyAdded) {
          depthRemove(bound, k);
        }
      }
    }
    if (e instanceof TickE t) {
      return occursFreeDepth(t.body(), key, bound);
    }
    return false;
  }

  private static boolean argsFreeDepth(List<Arg> args, String key, Map<String, Integer> bound) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !bound.containsKey(v.id().key())
          && v.id().key().equals(key)) {
        return true;
      }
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
