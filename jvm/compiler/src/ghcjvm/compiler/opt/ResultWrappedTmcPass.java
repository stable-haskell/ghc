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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 34Q: tail-modulo-cons for {@code Either}-wrapped list builders
 * ({@code "result-wrapped-tmc"}), extended with the filter-style guarded
 * variant (see Note [Guarded-cons TMC]).
 *
 * <p>Note [Guarded-cons TMC]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A filter-style builder dispatches on a total guard after the
 * {@code Either}/{@code Tuple2} unpack: one arm builds
 * {@code (:) val more} / {@code (,) cell r3} / {@code Right} exactly as
 * the classic rule, while the other arm passes the tail through with a
 * single {@code (,) [more, r3]} pair build and no cons. The worker
 * mirrors the dispatch: the build arm extends the accumulator and
 * loops, the skip arm loops with the accumulator untouched. Soundness
 * rests on guard totality: the scrutinee must be a bare reference to a
 * case binder on the descent path (already evaluated to WHNF, so
 * scrutinizing it cannot bottom or diverge), a constructor, or a
 * literal. The guard is therefore evaluated at exactly the same demand
 * point in both versions; only total inspections move ahead of deeper
 * recursion, which is unobservable. All other gates (single saturated
 * self-call, single uses, terminator shape, fresh idents) are unchanged,
 * applied per arm.
 *
 * <p>Gate findings (real {@code json-parse-render} {@code Jstg.Json} group
 * 140): {@code restOfArray}/{@code restOfObject} case the input list with a
 * {@code []} arm (fixed error value) and a {@code (:)} arm that, behind a
 * character dispatch, cases {@code parseValue} ({@code Either} with a
 * {@code Left}-propagates-scrutinee arm and a {@code Right}-then-
 * {@code Tuple2}-unpack arm binding {@code (val, r1)}), recurses once as
 * {@code restOfArray sat1}, and cases that result the same way
 * ({@code Left} propagates, {@code Right (more, r3)} builds
 * {@code Right ((val : more), r3)} through two single-use lets). The
 * terminator arm builds {@code Right (([], rest))}. This is textbook
 * tail-modulo-cons: the recursive result is consumed by exactly one
 * {@code (:)} cons, so the traversal is equivalent to a tail-recursive
 * worker threading an immutable reverse accumulator.
 *
 * <p>Rewrite (only when every gate below holds, else the function is left
 * untouched): lift a private worker {@code loop(acc, input...)} into the
 * same {@code rec} group, replace the recursion case with
 * {@code let acc1 = val : acc in loop acc1 X}, replace the terminator's
 * {@code []} with a lazy {@code reverse acc} thunk, and re-point the
 * original binding at {@code loop [] input...}. Concretely, for
 * {@code restOfArray}:
 *
 * <pre>
 * restOfArray ds = loop nil ds
 * loop acc ds = case ds of
 *   [] -&gt; lvl44
 *   (c : rest) -&gt; ... -- unchanged dispatch, errors unchanged
 *     ',' arm: case parseValue ... of
 *       Left l -&gt; wild            -- untouched, acc never touched on Left
 *       Right (val, r1) -&gt; let acc1 = val : acc in loop acc1 sat1
 *     ']' arm: let rev = tmc_flip_rev acc
 *              let s4 = (rev, rest) in Right s4
 *
 * <p>Wave 34T slab: the accumulator cell is minted as {@code tmc_slab_acc_<N>}
 * (a single non-recursive {@code ConRhs} {@code (:)} bind of {@code [val,
 * acc]}), which {@link ghcjvm.compiler.Codegen} lowers to {@code
 * Con.tmcSlabPrepend} while the slab lane is enabled and to a plain {@code
 * Con.R2} cell when {@code -Dghcjvm.w34q.disable=true}. The terminator thunk
 * applies the shared {@code tmc_flip_rev[_<N>]} helper, which the
 * list-intrinsic lane lowers to {@code materializeTmcSlab}.
 * </pre>
 *
 * <p>Soundness argument. Laziness: nothing is forced that the reference
 * does not force — the worker cases the same scrutinees in the same order,
 * {@code val} is already a case binder (WHNF) where the accumulator
 * extends, and both introduced lets are lazy thunks demanded exactly where
 * the original lets were demanded. Left-abort: {@code Left} arms return
 * before any accumulator extension and never mention {@code acc}, so an
 * early abort discards the accumulator exactly as the reference discards
 * the partial spine. Reverse identity: {@code acc} holds the parsed
 * elements newest-first, so {@code reverse acc} is the parse-order spine
 * the reference builds directly; the reverse call itself only walks an
 * already-fully-evaluated spine. Divergence: on infinite input both the
 * reference (strict in the recursive result) and the worker (which never
 * reaches a terminator) diverge.
 *
 * <p>Fail-closed gates: top-level {@code rec} group; closed
 * ({@code free = []}) closure; outer case on one formal with exactly
 * {@code []}/{@code :} arms; exactly one self-reference in the whole body
 * and it is a saturated case scrutinee (never under a lazy bind, never in
 * a scrutinee or argument position); strict {@code Either}
 * ({@code Left}-propagates) + single-{@code Tuple2} nesting on both the
 * outer and the recursion-result case; the cons build is exactly
 * {@code (:) val more} / {@code (,) cell r3} / {@code Right} with single
 * uses; the terminator {@code Right ((,) [] T)} shape occurs exactly once
 * outside the recursion case; the {@code reverse} reference resolves in
 * {@code doc.externals()} (pinned {@code GHC.Internal.List.reverse},
 * arity 1); no binder shadowing of the element key between its unpack and
 * the recursion site; fresh worker/accumulator keys.
 *
 * <p>Note [Maybe-wrapped TMC]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The {@code Maybe}-wrapped twin ({@code Just ((val : more), r3)} /
 * {@code Nothing} abort / {@code Just (([], rest))} terminator) runs the
 * identical machinery with {@code Just}/{@code Nothing} in the
 * {@code Right}/{@code Left} slots, retried only when the {@code Either}
 * attempt fails and both {@code Maybe} constructors are present. The
 * per-iteration {@code Just} and {@code (,)} boxes vanish exactly as in
 * the {@code Either} case: the worker threads the slab accumulator and
 * builds {@code Just} + pair once, at the terminator. Strict ordering on
 * the aborting branch is preserved by construction: the {@code Nothing}
 * arm either rebuilds the 0-ary {@code Nothing} or re-propagates the
 * evaluated case binder, mentions no accumulator-derived binder, and is
 * never reached by the worker's tail call -- the worker replays the
 * outer dispatch verbatim, so an abort (or a bottom in any descent
 * scrutinee) surfaces at the same demand point as in the reference,
 * before any accumulator extension is forced (the extension bind is a
 * lazy {@code ConRhs} thunk the abort path never demands).
 *
 * <p>Pair-built-element variant (recorded as
 * {@code either-right-tuple-tmc-pair-elem}): the {@code restOfObject} shape,
 * where the accumulated element is itself a freshly built {@code (,)} cell
 * (such as {@code (key, val)}) rather than a bare unpacked variable. The
 * recursion-result chain then holds three single-use {@code ConRhs} lets
 * ({@code (,) key val}, {@code (:) pair more}, {@code (,) cell r3}); the
 * worker rebuilds the element pair per step (a plain pair cell, never
 * slab-routed) and threads it into the slab accumulator exactly as the
 * classic rule threads the bare element. Extra fail-closed gates: both pair
 * fields are variables with exactly one definition each on the descent
 * path, single uses outside the recursion arguments, distinct from every
 * vanishing binder, and at least one field is the strictly unpacked value
 * that anchors the {@code Either}/{@code Tuple2} chain.
 *
 * <p>Note [W287 strict-frame TMC]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The recursion-result chain may additionally carry up to two strict
 * single-field wrapper frames ({@code let f = F [cell]}) around the
 * pair cell, the cons cell, or the element, and the terminator/skip
 * arms may carry one framed pair. A frame bind is linear and
 * alias-free by gate: its constructor is disjoint from
 * cons/pair/Right/Left, its binder key is distinct from every claimed
 * key (case binders, tails, cell binders, the element), its sole
 * argument peels through other frames to exactly the expected cell,
 * and every frame binder is used exactly once in the self-case.
 * Pair/cons frames are discarded with the intermediate result (the
 * worker replays the terminator arm verbatim, framed or not); an
 * element frame is rebuilt per step around the element (or the
 * rebuilt pair element), exactly like the pair-built variant. Any
 * aliasing (a frame binder named after the element, a cell consumed
 * by two frames, an unused frame) refuses fail-closed.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the sweep list is pre-sized from the binding
 * count, and the path-selection gates use a fail-fast existence check
 * (same counting discipline as the full counter) instead of whole-subtree
 * counts. Exact-count gates keep the counter and histograms. Every
 * rewrite decision is unchanged.
 */
public final class ResultWrappedTmcPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "result-wrapped-tmc";

  /** Rule name for match/rewrite statistics. */
  private static final String RULE = "either-right-tuple-tmc";

  /**
   * Pair-built-element variant ({@code restOfObject} shape): the accumulated
   * element is itself a freshly built {@code (,)} cell (such as
   * {@code (key, val)}) instead of a bare unpacked variable. Recorded
   * separately so the classic {@code restOfArray} counts stay comparable.
   */
  private static final String RULE_PAIR_ELEM = "either-right-tuple-tmc-pair-elem";

  /**
 * Filter-style guarded-cons variant (see Note [Guarded-cons TMC]): the
 * tuple-unpack body dispatches on a total {@code True}/{@code False}
 * guard with one build arm and one tail-passthrough arm.
 */
  private static final String RULE_GUARDED = "either-right-tuple-tmc-guarded";

  /** Pair-built-element shape under a total guard. */
  private static final String RULE_GUARDED_PAIR = "either-right-tuple-tmc-guarded-pair-elem";

  /** Maybe-wrapped twin (see Note [Maybe-wrapped TMC]). */
  private static final String RULE_MAYBE = "maybe-just-tuple-tmc";

  /** Maybe-wrapped shape under a total guard. */
  private static final String RULE_MAYBE_GUARDED = "maybe-just-tuple-tmc-guarded";

  /** Fresh-key ordinal base for worker-local idents (mirrors the sink pass). */
  private static final int FRESH_LOCAL_BASE = 1000000;

  private int freshSeq;
  private Set<String> taken;
  private String docUnit;
  private String docModule;
  /**
   * Per-module shared non-recursive flip helper ({@code tmc_flip_rev[_<N>]},
   * minted lazily on the first rewrite): {@code xs -> reverse xs}. Routing
   * the worker's slab accumulator through this indirection keeps the
   * materialization out of any self-tail-recursive worker, so downstream
   * direct-call lowering (which only fires on self-recursive workers) never
   * captures it. The {@code tmc_flip_rev} name routes the helper into the
   * {@code materializeTmcSlab} list-intrinsic lane instead of any worker
   * loop.
   */
  private Ident flipRevHelper;
  private String flipRevKey;
  private List<Bind> pendingHelpers;

  // Note [Result-wrapped-TMC loop-invariant hoisting]
  //
  // matchSite used to re-scan document-invariant tables for every
  // top-level binding: five whole-constructor-table findCon lookups plus
  // a whole-externals-table sweep, O(bindings x (constructors +
  // externals)) per apply() with zero rewrites on modules that lack the
  // list-producer shape (measured pre-fix: 451 ms best-of-3 on a
  // 6000-binding call ring beside 1500 constructors and 3000 externals,
  // zero rewrites, full document rebuild). The hoist below resolves each
  // input once per document in apply() (see TmcScope). Documents missing
  // any required ident return the identical Doc immediately, and
  // documents where no site fires return the identical Doc instead of a
  // content-equal rebuild. This is semantics-preserving: the hoisted
  // values are pure functions of the immutable input Doc, so every
  // per-binding match decision is unchanged; the per-binding body walks
  // (shape gates, use counts, descents) are untouched. Identical-reference
  // returns carry no new bytes downstream (JstgOpt skips the post-pass
  // lint re-verify on identical references; carryFacts already
  // early-outs on identity).
  //
  // Per-document loop-invariant TMC matcher inputs.
  // See Note [Result-wrapped-TMC loop-invariant hoisting].
  private record TmcScope(Ident cons, Ident right, Ident pair, Ident left,
      Ident nilCons, Ident reverse, Set<String> nilKeys,
      Ident trueIdent, Ident falseIdent, Ident just, Ident nothing) {
    /** True exactly when the old per-binding gates could pass. */
    boolean armed() {
      return cons != null && right != null && pair != null && left != null
          && nilCons != null && reverse != null && !nilKeys.isEmpty();
    }

    /** True when the Maybe-wrapped twin (Note [Maybe-wrapped TMC]) may fire. */
    boolean maybeArmed() {
      return armed() && just != null && nothing != null;
    }

    static TmcScope of(Doc doc) {
      Map<String, Constructor> ctors =
          doc.constructors() == null ? Map.of() : doc.constructors();
      Map<String, External> exts =
          doc.externals() == null ? Map.of() : doc.externals();
      Ident cons = findCon(ctors, ":", 2);
      Ident right = findCon(ctors, "Right", 1);
      Ident pair = findCon(ctors, "(,)", 2);
      Ident left = findCon(ctors, "Left", 1);
      Ident nilCons = findCon(ctors, "[]", 0);
      Ident trueIdent = findCon(ctors, "True", 0);
      Ident falseIdent = findCon(ctors, "False", 0);
      Ident reverse = null;
      Set<String> nilKeys = new HashSet<>();
      for (External e : exts.values()) {
        if ("reverse".equals(e.id().name()) && "GHC.Internal.List".equals(e.id().module())
            && e.arity() == 1) {
          reverse = e.id();
        }
        if ("[]".equals(e.id().name()) && e.arity() == 0) {
          nilKeys.add(e.id().key());
        }
      }
      Ident just = findCon(ctors, "Just", 1);
      Ident nothing = findCon(ctors, "Nothing", 0);
      return new TmcScope(cons, right, pair, left, nilCons, reverse,
          Set.copyOf(nilKeys), trueIdent, falseIdent, just, nothing);
    }
  }

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (w34qDisabled()) {
      return doc;
    }
    // Loop-invariant matcher inputs, computed once per document. A
    // document missing any required ident can never match, so it returns
    // identically without the taken scan, the rewrite loop, or a rebuild.
    // See Note [Result-wrapped-TMC loop-invariant hoisting].
    TmcScope scope = TmcScope.of(doc);
    if (!scope.armed()) {
      return doc;
    }
    freshSeq = 0;
    taken = new HashSet<>();
    docUnit = doc.unit();
    docModule = doc.module();
    flipRevHelper = null;
    flipRevKey = null;
    pendingHelpers = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          taken.add(b.binder().id().key());
        }
      } else if (item instanceof StringItem s) {
        taken.add(s.binder().id().key());
      }
    }
    if (doc.externals() != null) {
      taken.addAll(doc.externals().keySet());
    }
    if (doc.constructors() != null) {
      taken.addAll(doc.constructors().keySet());
    }
    if (doc.tycons() != null) {
      taken.addAll(doc.tycons().keySet());
    }
    // Pre-sized sweep list (see Note [B3 Opt Pass Throughput]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        BindGroup ng = rewriteGroup(ctx, g, scope);
        if (ng != g) {
          changed = true;
        }
        items.add(ng);
      } else {
        items.add(item);
      }
    }
    for (Bind w : pendingHelpers) {
      items.add(new BindGroup(false, List.of(w)));
    }
    boolean helpersPending = !pendingHelpers.isEmpty();
    taken = null;
    docUnit = null;
    docModule = null;
    flipRevHelper = null;
    flipRevKey = null;
    pendingHelpers = null;
    // No site fired and no helper was minted: return the identical
    // document instead of a content-equal rebuild, so downstream stages
    // (carryFacts, post-pass lint) see the same verified bytes.
    // See Note [Result-wrapped-TMC loop-invariant hoisting].
    if (!changed && !helpersPending) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /**
   * Mint (once per module, shared across sites) the non-recursive flip
   * helper {@code tmc_flip_rev[_<N>](xs) = reverse xs}. The helper is a plain
   * reentrant function (never a thunk, never self-recursive), so it sails
   * through downstream lowering into the {@code materializeTmcSlab}
   * list-intrinsic lane instead of any worker loop.
   */
  private Ident flipRevWorker(Ident reverseIdent) {
    if (flipRevHelper != null && flipRevKey.equals(reverseIdent.key())) {
      return flipRevHelper;
    }
    Ident helper = freshTop("tmc_flip_rev");
    Ident xs = freshLocal("tmc_flip_revXs");
    if (helper == null || xs == null) {
      return null;
    }
    Binder xsBinder = new Binder(xs, List.of(Rep.LIFTED), false);
    Closure cl = new Closure("reentrant", "current", List.of(), List.of(xsBinder),
        new App(reverseIdent, List.of(new VarArg(xs))), List.of(Rep.LIFTED), false);
    Bind w = new Bind(new Binder(helper, List.of(Rep.LIFTED), false), cl);
    pendingHelpers.add(w);
    flipRevHelper = helper;
    flipRevKey = reverseIdent.key();
    return helper;
  }

  private BindGroup rewriteGroup(OptCtx ctx, BindGroup g, TmcScope scope) {
    if (!g.rec()) {
      return g;
    }
    // Lazy per-group lists: unchanged groups share the input list instead
    // of paying two ArrayLists plus a defensive copy per visited group.
    // See Note [Fused histogram and taken walk].
    List<Bind> binds = null;
    List<Bind> workers = null;
    List<Bind> src = g.binds();
    for (int i = 0; i < src.size(); i++) {
      TmcSite site = matchSite(ctx, src.get(i), scope);
      if (site == null) {
        continue;
      }
      if (binds == null) {
        binds = new ArrayList<>(src);
        workers = new ArrayList<>();
      }
      binds.set(i, site.entry());
      workers.add(site.worker());
    }
    if (binds == null) {
      return g;
    }
    List<Bind> all = new ArrayList<>(binds);
    all.addAll(workers);
    return new BindGroup(g.rec(), List.copyOf(all));
  }

  /** Successful rewrite: replacement entry bind plus the lifted worker bind. */
  private record TmcSite(Bind entry, Bind worker) {}

  /**
   * Attempt the worker-lifting rewrite of one top-level bind. Returns null
   * fail-closed (the bind is left untouched) unless every gate holds.
   */
  private TmcSite matchSite(OptCtx ctx, Bind b, TmcScope scope) {
    if (!(b.rhs() instanceof Closure cl)) {
      return null;
    }
    if (!cl.free().isEmpty() || cl.args().isEmpty()) {
      return null;
    }
    // Document-invariant inputs arrive hoisted in scope (computed once per
    // apply()); an unarmed scope never reaches a matchSite call.
    // See Note [Result-wrapped-TMC loop-invariant hoisting].
    Ident consIdent = scope.cons();
    Ident rightIdent = scope.right();
    Ident pairIdent = scope.pair();
    Ident leftIdent = scope.left();
    // Alt-con idents are constructor-entity keys (unlike the external-entity
    // nil references used in value position), so the outer nil arm resolves
    // through the constructors table.
    Ident nilConsIdent = scope.nilCons();
    Ident reverseIdent = scope.reverse();
    Set<String> nilKeys = scope.nilKeys();
    Expr body = stripTicks(cl.body());
    if (!(body instanceof CaseE outer) || !"alg".equals(outer.altType().t())) {
      return null;
    }
    int inputIdx = -1;
    if (outer.scrut() instanceof App s && s.args().isEmpty()) {
      for (int i = 0; i < cl.args().size(); i++) {
        if (cl.args().get(i).id().key().equals(s.fun().key())) {
          inputIdx = i;
          break;
        }
      }
    }
    if (inputIdx < 0) {
      return null;
    }
    if (!cl.args().get(inputIdx).reps().equals(List.of(Rep.LIFTED))) {
      return null;
    }
    Alt nilArm = null;
    Alt consArm = null;
    if (outer.alts().size() != 2) {
      return null;
    }
    for (Alt a : outer.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (a.con().key().equals(nilConsIdent.key())) {
        if (nilArm != null || !a.binders().isEmpty()) {
          return null;
        }
        nilArm = a;
      } else if (a.con().key().equals(consIdent.key())) {
        if (consArm != null || a.binders().size() != 2) {
          return null;
        }
        consArm = a;
      } else {
        return null;
      }
    }
    if (nilArm == null || consArm == null) {
      return null;
    }
    String fKey = b.binder().id().key();
    // One fused histogram+taken walk per region replaces both the ~20
    // single-key countUses scans and the second full binder walk; counting
    // stays shadowing-unaware, so map lookups agree exactly. Fresh keys
    // must avoid every binder in this function.
    // See Note [Fused histogram and taken walk].
    Map<String, Integer> bodyHist = new HashMap<>();
    histAndTakenInto(body, bodyHist, taken);
    if (uses(bodyHist, fKey) != 1) {
      return null;
    }
    for (Binder a : cl.args()) {
      taken.add(a.id().key());
    }
    // Descend the cons arm to the recursion case, verifying positions.
    // See Note [Maybe-wrapped TMC]: the Either attempt runs first; only
    // when it fails wholesale is the Maybe twin retried with
    // Just/Nothing in the Right/Left slots.
    Descent d = new Descent(fKey, leftIdent.key(), rightIdent.key(), pairIdent.key(), false);
    descend(consArm.rhs(), d);
    SelfCase self = null;
    boolean maybe = false;
    Ident wrapperIdent = rightIdent;
    if (!d.failed && d.selfCase != null && d.valKey != null) {
      // Strict recursion-case match.
      self = matchSelfCase(d.selfCase, cl, fKey, leftIdent, rightIdent,
          pairIdent, consIdent, scope.trueIdent(), scope.falseIdent(), d.valKey,
          d.pathCaseBinders, false);
    }
    if (self == null && scope.maybeArmed()) {
      Descent md =
          new Descent(fKey, scope.nothing().key(), scope.just().key(), pairIdent.key(), true);
      descend(consArm.rhs(), md);
      if (!md.failed && md.selfCase != null && md.valKey != null) {
        SelfCase ms = matchSelfCase(md.selfCase, cl, fKey, scope.nothing(), scope.just(),
            pairIdent, consIdent, scope.trueIdent(), scope.falseIdent(), md.valKey,
            md.pathCaseBinders, true);
        if (ms != null) {
          self = ms;
          d = md;
          maybe = true;
          wrapperIdent = scope.just();
        }
      }
    }
    if (self == null) {
      return null;
    }
    String rule = maybe
        ? (self.guarded() ? RULE_MAYBE_GUARDED : RULE_MAYBE)
        : self.guarded()
            ? (self.pairElem() ? RULE_GUARDED_PAIR : RULE_GUARDED)
            : (self.pairElem() ? RULE_PAIR_ELEM : RULE);
    if (!self.frameBinderKeys().isEmpty()
        || (self.guarded() && self.guard().skipFrameKey() != null)) {
      rule = rule + "-framed";
    }
    ctx.recordMatch(NAME, rule);
    // Element key must be the unpacked value; uses must be single and the
    // recursion argument must not capture vanishing binders. The pair-built
    // variant instead pins both pair fields to single path definitions with
    // single uses outside the recursion arguments. The guarded variant
    // applies the same accounting per arm (see Note [Guarded-cons TMC]):
    // the tail spine is consumed once per arm, so two total.
    Map<String, Integer> selfHist = useHistogram(d.selfCase);
    if (self.guarded()) {
      Expr buildRhs = self.guard().buildAlt().rhs();
      Expr skipRhs = self.guard().skipAlt().rhs();
      Map<String, Integer> buildHist = useHistogram(buildRhs);
      Map<String, Integer> skipHist = useHistogram(skipRhs);
      if (!self.pairElem()) {
        if (!self.elemKey().equals(d.valKey)) {
          return null;
        }
        if (uses(buildHist, self.elemKey()) != 1
            || uses(skipHist, self.elemKey()) != 0) {
          return null;
        }
      } else {
        for (String field : List.of(self.elemKeyAIdent().key(), self.elemKeyBIdent().key())) {
          if (uses(buildHist, field) != 1 || uses(skipHist, field) != 0) {
            return null;
          }
        }
        if (uses(buildHist, self.elemPairCellKey()) != 1
            || uses(skipHist, self.elemPairCellKey()) != 0) {
          return null;
        }
      }
      if (uses(buildHist, self.moreKey()) != 1
          || uses(skipHist, self.moreKey()) != 1) {
        return null;
      }
      if (uses(buildHist, self.r3Key()) != 1
          || uses(skipHist, self.r3Key()) != 1) {
        return null;
      }
      if (uses(selfHist, self.moreKey()) - countUsesArgs(self.xArgs(), self.moreKey())
          != 2
          || uses(selfHist, self.r3Key()) - countUsesArgs(self.xArgs(), self.r3Key())
          != 2) {
        return null;
      }
      if (!self.pairElem()) {
        if (uses(selfHist, self.elemKey())
            - countUsesArgs(self.xArgs(), self.elemKey()) != 1) {
          return null;
        }
      } else {
        for (String field : List.of(self.elemKeyAIdent().key(), self.elemKeyBIdent().key())) {
          if (uses(selfHist, field) - countUsesArgs(self.xArgs(), field) != 1) {
            return null;
          }
        }
        if (uses(selfHist, self.elemPairCellKey())
            - countUsesArgs(self.xArgs(), self.elemPairCellKey()) != 1) {
          return null;
        }
      }
      if (uses(selfHist, self.guard().skipPairKey())
          - countUsesArgs(self.xArgs(), self.guard().skipPairKey()) != 1) {
        return null;
      }
    } else if (!self.pairElem()) {
      if (!self.elemKey().equals(d.valKey)) {
        return null;
      }
      if (uses(selfHist, self.elemKey()) - countUsesArgs(self.xArgs(), self.elemKey())
          != 1) {
        return null;
      }
    } else {
      for (String field : List.of(self.elemKeyAIdent().key(), self.elemKeyBIdent().key())) {
        if (uses(selfHist, field) - countUsesArgs(self.xArgs(), field) != 1) {
          return null;
        }
      }
      if (uses(selfHist, self.elemPairCellKey())
          - countUsesArgs(self.xArgs(), self.elemPairCellKey()) != 1) {
        return null;
      }
    }
    if (!self.guarded()) {
      if (uses(selfHist, self.moreKey()) - countUsesArgs(self.xArgs(), self.moreKey())
          != 1
          || uses(selfHist, self.r3Key()) != 1) {
        return null;
      }
    }
    // A 0-ary Nothing abort has no binder to leave unused, and its arm
    // may either rebuild Nothing (case binder unused) or re-propagate it
    // (used once); every other shape keeps the exact Either counts.
    int caseWant = self.leftBinderKey() == null ? -1 : 1;
    int caseUses = uses(selfHist, self.caseBinderKey());
    // See Note [W287 strict-frame TMC]: every frame binder used once.
    for (String frameKey : self.frameBinderKeys()) {
      if (uses(selfHist, frameKey) != 1) {
        return null;
      }
    }
    if (self.guarded() && self.guard().skipFrameKey() != null) {
      Map<String, Integer> skipHist = useHistogram(self.guard().skipAlt().rhs());
      Map<String, Integer> buildHistNow = useHistogram(self.guard().buildAlt().rhs());
      if (uses(skipHist, self.guard().skipFrameKey()) != 1
          || uses(buildHistNow, self.guard().skipFrameKey()) != 0) {
        return null;
      }
    }
    if (uses(selfHist, self.consCellKey()) != 1
        || uses(selfHist, self.pairCellKey()) != 1
        || (self.leftBinderKey() != null && uses(selfHist, self.leftBinderKey()) != 0)
        || uses(selfHist, self.r2Key()) != 1
        || (caseWant < 0 ? caseUses > 1 : caseUses != caseWant)) {
      return null;
    }
    Set<String> vanishing = new HashSet<>(self.internalBinders());
    for (Arg a : self.xArgs()) {
      if (a instanceof VarArg v && vanishing.contains(v.id().key())) {
        return null;
      }
    }
    // Element key bound exactly once on the path (its unpack): no shadowing
    // between the unpack and the recursion site. The pair-built variant
    // requires the same of both pair fields.
    List<String> elemFields = self.pairElem()
        ? List.of(self.elemKeyAIdent().key(), self.elemKeyBIdent().key())
        : List.of(d.valKey);
    for (String field : elemFields) {
      int valDefs = 0;
      for (String k : d.pathBinders) {
        if (k.equals(field)) {
          valDefs++;
        }
      }
      if (valDefs != 1) {
        return null;
      }
    }
    // Exactly one terminator build outside the recursion case.
    List<ReverseArm> revs = new ArrayList<>();
    findReverseArms(body, d.selfCase, wrapperIdent, pairIdent, nilKeys, revs);
    if (revs.size() != 1) {
      return null;
    }
    ReverseArm rev = revs.get(0);
    // Mint fresh idents (fail-closed when the module identity is absent).
    Ident loopIdent = freshTop(b.binder().id().name() + "$tmc");
    Ident accIdent = freshLocal("tmc_acc");
    // Slab accumulator cell: the single-ConRhs-bind shape below keeps
    // Codegen.allocatesNoBlocksExpr true (non-recursive LetE of ConRhs binds
    // only), so the worker loop avoids the allocating-continuation trap.
    // Codegen maps this exact binder prefix to Con.tmcSlabPrepend while the
    // slab lane is enabled and to a plain Con.R2 cell when disabled.
    Ident acc1Ident = freshLocal("tmc_slab_acc");
    Ident revIdent = freshLocal("tmc_rev");
    Ident elemPairIdent = self.pairElem() ? freshLocal("tmc_elem_acc") : null;
    if (loopIdent == null || accIdent == null || acc1Ident == null || revIdent == null
        || (self.pairElem() && elemPairIdent == null)) {
      return null;
    }
    Binder accBinder = new Binder(accIdent, List.of(Rep.LIFTED), false);
    // acc1 = val : acc at the recursion site. The pair-built variant first
    // rebuilds the (key, val) element cell (a plain pair, never slab-routed),
    // then threads it into the slab accumulator cell. See Note [W287
    // strict-frame TMC]: element frames rebuild innermost-first around
    // the (possibly pair-built) element before the slab extend.
    List<Bind> preBinds = new ArrayList<>();
    Ident accHeadIdent = self.pairElem() ? elemPairIdent : self.elemIdent();
    if (self.pairElem()) {
      preBinds.add(new Bind(new Binder(elemPairIdent, List.of(Rep.LIFTED), false),
          new ConRhs(self.elemPairCcs(), pairIdent,
              List.of(new VarArg(self.elemKeyAIdent()), new VarArg(self.elemKeyBIdent())),
              self.elemPairTicks())));
    }
    for (int fi = self.elemFrames().size() - 1; fi >= 0; fi--) {
      FrameStep step = self.elemFrames().get(fi);
      Ident frameIdent = freshLocal("tmc_elem_frame");
      if (frameIdent == null) {
        return null;
      }
      preBinds.add(new Bind(new Binder(frameIdent, List.of(Rep.LIFTED), false),
          new ConRhs(step.ccs(), step.con(), List.of(new VarArg(accHeadIdent)), step.ticks())));
      accHeadIdent = frameIdent;
    }
    Bind acc1Bind = new Bind(new Binder(acc1Ident, List.of(Rep.LIFTED), false),
        new ConRhs(self.consCcs(), consIdent,
            List.of(new VarArg(accHeadIdent), new VarArg(accIdent)),
            self.consTicks()));
    List<Arg> loopArgs = new ArrayList<>();
    loopArgs.add(new VarArg(acc1Ident));
    loopArgs.addAll(self.xArgs());
    Expr loopCall = new App(loopIdent, List.copyOf(loopArgs));
    Expr buildReplacement = new LetE(false, false, List.of(acc1Bind), loopCall);
    for (int pi = preBinds.size() - 1; pi >= 0; pi--) {
      buildReplacement = new LetE(false, false, List.of(preBinds.get(pi)), buildReplacement);
    }
    // Guarded variant: rebuild the total-guard dispatch with the same
    // scrutinee, binder, and arm order; the build arm extends the
    // accumulator and loops, the skip arm loops with it untouched.
    Expr replacement = buildReplacement;
    if (self.guarded()) {
      Guard gd = self.guard();
      List<Arg> skipArgs = new ArrayList<>();
      skipArgs.add(new VarArg(accIdent));
      skipArgs.addAll(self.xArgs());
      Expr skipCall = new App(loopIdent, List.copyOf(skipArgs));
      Alt buildArm = new Alt(gd.buildAlt().c(), gd.buildAlt().con(), gd.buildAlt().lit(),
          gd.buildAlt().binders(), buildReplacement);
      Alt skipArm = new Alt(gd.skipAlt().c(), gd.skipAlt().con(), gd.skipAlt().lit(),
          gd.skipAlt().binders(), skipCall);
      List<Alt> newAlts =
          gd.buildFirst() ? List.of(buildArm, skipArm) : List.of(skipArm, buildArm);
      replacement = new CaseE(gd.scrut(), gd.binder(), gd.altType(), newAlts);
    }
    // rev = flip acc, where flip is the shared non-recursive module helper
    // `tmc_flip_rev[_<N>](xs) = reverse xs`. The slab accumulator is fully
    // evaluated, but rev itself is demanded repeatedly (force/render/equality
    // traversals of the result), so the thunk must be updatable: a
    // single-entry thunk would re-evaluate the materialization on every demand.
    // Routing through the non-recursive helper (instead of calling `reverse`
    // inline) keeps direct-call lowering away from the worker loop: the
    // helper sails into the materializeTmcSlab list-intrinsic lane.
    Ident flipRev = flipRevWorker(reverseIdent);
    if (flipRev == null) {
      return null;
    }
    Bind revBind = new Bind(new Binder(revIdent, List.of(Rep.LIFTED), false),
        new Closure("updatable", rev.pairCcs(), List.of(accIdent), List.of(),
            new App(flipRev, List.of(new VarArg(accIdent))),
            List.of(Rep.LIFTED), false));
    Bind newPairBind = new Bind(rev.pairBind().binder(),
        new ConRhs(rev.pairCcs(), pairIdent,
            List.of(new VarArg(revIdent), rev.tailArg()), rev.pairBindTicks()));
    Rewrote swapped = replaceBind(rev.root(), rev.pairBindKey(), newPairBind);
    if (!swapped.changed()) {
      return null;
    }
    Expr newRevRoot = new LetE(rev.rootNoEscape(), false, List.of(revBind), swapped.expr());
    // Assemble the worker body.
    Rewrote r1 = replaceNode(body, d.selfCase, replacement);
    if (!r1.changed()) {
      return null;
    }
    Rewrote r2 = replaceNode(r1.expr(), rev.root(), newRevRoot);
    if (!r2.changed()) {
      return null;
    }
    List<Binder> workerFormals = new ArrayList<>();
    workerFormals.add(accBinder);
    workerFormals.addAll(cl.args());
    Closure workerCl = new Closure(cl.update(), cl.ccs(), List.of(),
        List.copyOf(workerFormals), r2.expr(), cl.typeReps(), cl.deadEnd());
    Bind workerBind = new Bind(new Binder(loopIdent, b.binder().reps(), false), workerCl);
    List<Arg> entryArgs = new ArrayList<>();
    entryArgs.add(new VarArg(rev.nilIdent()));
    for (Binder f : cl.args()) {
      entryArgs.add(new VarArg(f.id()));
    }
    Closure entryCl = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
        new App(loopIdent, List.copyOf(entryArgs)), cl.typeReps(), cl.deadEnd());
    ctx.recordRewrite(NAME, rule);
    return new TmcSite(new Bind(b.binder(), entryCl), workerBind);
  }

  /** Path state for the descent from the cons arm to the recursion case. */
  private static final class Descent {
    final String fKey;
    final String leftKey;
    final String rightKey;
    final String pairKey;
    /** True for the Maybe attempt: the abort constructor is 0-ary. */
    final boolean maybe;
    final List<String> pathBinders = new ArrayList<>();
    /**
     * Wild-binder keys of {@code CaseE} nodes on the descent path. A case
     * binder names an already-evaluated scrutinee (WHNF), so a bare
     * reference to one is a total guard scrutinee (see Note
     * [Guarded-cons TMC]).
     */
    final List<String> pathCaseBinders = new ArrayList<>();
    boolean failed;
    CaseE selfCase;
    String valKey;

    Descent(String fKey, String leftKey, String rightKey, String pairKey, boolean maybe) {
      this.fKey = fKey;
      this.leftKey = leftKey;
      this.rightKey = rightKey;
      this.pairKey = pairKey;
      this.maybe = maybe;
    }
  }

  /**
   * Descend from the cons-arm right-hand side to the recursion case. The
   * single self-reference must be reached through case-alt spines, let
   * bodies, and ticks only: a self-call under a lazy bind right-hand side,
   * in a scrutinee, or in an argument is a strictness change and fails.
   * Records every binder introduced on the path plus the innermost
   * {@code Either}/{@code Tuple2} unpack (the element source).
   */
  private static void descend(Expr node, Descent d) {
    if (d.failed || d.selfCase != null) {
      return;
    }
    if (node instanceof CaseE c) {
      if (c.scrut() instanceof App a && a.fun().key().equals(d.fKey)) {
        d.selfCase = c;
        return;
      }
      if (usesPresent(c.scrut(), d.fKey)) {
        d.failed = true;
        return;
      }
      Alt pathAlt = null;
      for (Alt alt : c.alts()) {
        if (usesPresent(alt.rhs(), d.fKey)) {
          if (pathAlt != null) {
            d.failed = true;
            return;
          }
          pathAlt = alt;
        }
      }
      if (pathAlt == null) {
        d.failed = true;
        return;
      }
      d.pathBinders.add(c.binder().id().key());
      d.pathCaseBinders.add(c.binder().id().key());
      for (Binder b : pathAlt.binders()) {
        d.pathBinders.add(b.id().key());
      }
      detectOuterUnpack(c, pathAlt, d);
      descend(pathAlt.rhs(), d);
      return;
    }
    if (node instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (usesPresentRhs(b.rhs(), d.fKey)) {
          d.failed = true;
          return;
        }
        d.pathBinders.add(b.binder().id().key());
      }
      descend(l.body(), d);
      return;
    }
    if (node instanceof TickE t) {
      descend(t.body(), d);
      return;
    }
    d.failed = true;
  }

  /**
   * Opportunistic outer-unpack detection: a path case shaped as
   * {@code Either} with a {@code Left}-propagates-scrutinee arm whose
   * {@code Right} arm is directly the single-{@code Tuple2} case containing
   * the path. Never fails; the innermost such unpack wins. The tuple's
   * first binder is the accumulator element.
   */
  private static void detectOuterUnpack(CaseE c, Alt pathAlt, Descent d) {
    if (!"alg".equals(c.altType().t()) || c.alts().size() != 2) {
      return;
    }
    Alt left = null;
    Alt right = null;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return;
      }
      if (a.con().key().equals(d.leftKey)) {
        if (left != null || (a.binders().size() != 1 && !(d.maybe && a.binders().isEmpty()))) {
          return;
        }
        left = a;
      } else if (a.con().key().equals(d.rightKey)) {
        if (right != null || a.binders().size() != 1) {
          return;
        }
        right = a;
      } else {
        return;
      }
    }
    if (left == null || right == null || pathAlt != right) {
      return;
    }
    // Abort arm (see Note [Maybe-wrapped TMC]): Either Left propagates
    // the case binder; Maybe Nothing either propagates it or rebuilds
    // the 0-ary constructor. Anything else touches accumulators.
    boolean propagates = left.rhs() instanceof App la && la.args().isEmpty()
        && la.fun().key().equals(c.binder().id().key());
    boolean rebuilds = d.maybe && left.binders().isEmpty()
        && left.rhs() instanceof ConE nc && nc.con().key().equals(d.leftKey)
        && nc.args().isEmpty();
    // See Note [Abort-arm payload rebuild]: the Either abort may also
    // rebuild its one-field constructor around the evaluated case binder.
    boolean rebuildsPayload = !d.maybe && left.binders().size() == 1
        && abortRebuildsPayload(left.rhs(), d.leftKey, c.binder().id().key());
    if (!propagates && !rebuilds && !rebuildsPayload) {
      return;
    }
    if (!(right.rhs() instanceof CaseE t) || !"alg".equals(t.altType().t())) {
      return;
    }
    if (!(t.scrut() instanceof App ts) || !ts.args().isEmpty()
        || !ts.fun().key().equals(right.binders().get(0).id().key())) {
      return;
    }
    if (t.alts().size() != 1) {
      return;
    }
    Alt p = t.alts().get(0);
    if (!"data".equals(p.c()) || p.con() == null
        || !p.con().key().equals(d.pairKey) || p.binders().size() != 2) {
      return;
    }
    if (!usesPresent(p.rhs(), d.fKey)) {
      return;
    }
    // The tuple case and its binders are recorded by the generic descent
    // when it visits them next; adding them here would double-count and
    // make the single-definition gate below unsatisfiable.
    d.valKey = p.binders().get(0).id().key();
  }

  /** One strict wrapper frame step (see Note [W287 strict-frame TMC]). */
  private record FrameStep(Ident con, String ccs, List<String> ticks) {}

  /** A key peeled through zero or more frame binds (frames outermost-first). */
  private record Peeled(String key, List<Bind> frames) {}

  /*
   * Note [Abort-arm payload rebuild]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The abort arm of the {@code Either} case historically had to return
   * the case binder bare ({@code wild}), which is the shape STG emits
   * for a scrutinee re-propagation. Later passes (case-of-case,
   * constructor specialization) equally often leave the arm as a
   * one-field rebuild {@code Left wild}: a {@code ConE} of the abort
   * constructor whose sole argument is exactly the case binder. The two
   * shapes are demand-identical — the binder was already evaluated to
   * WHNF by the case dispatch, the rebuild only re-wraps that value in
   * the same constructor, and the payload binder of the arm stays
   * unused — so the worker may replay either spelling verbatim on its
   * abort path without moving any demand: the rebuild executes at
   * exactly the demand point the bare propagation did, touches no
   * accumulator-derived binder, and is unreachable from the worker's
   * tail call. The extension is Either-only (one-field abort): the
   * Maybe twin's 0-ary {@code Nothing} rebuild is already admitted, and
   * a payload rebuild there would be a malformed constructor shape.
   * Admission stays fail-closed on the exact shape: abort constructor,
   * exactly one {@code VarArg}, sole argument the case binder key. Any
   * other payload (an element, a tail, a frame cell) refuses, because
   * counting it against the case binder would desynchronize the
   * single-use gates downstream.
   */
  /**
   * True when {@code rhs} rebuilds the one-field abort constructor
   * {@code conKey} around exactly the evaluated case binder
   * {@code caseBinderKey} (see Note [Abort-arm payload rebuild]).
   */
  private static boolean abortRebuildsPayload(Expr rhs, String conKey, String caseBinderKey) {
    if (!(rhs instanceof ConE ce) || ce.con() == null || ce.args() == null
        || caseBinderKey == null || !ce.con().key().equals(conKey)
        || ce.args().size() != 1) {
      return false;
    }
    return ce.args().get(0) instanceof VarArg v && v.id() != null
        && caseBinderKey.equals(v.id().key());
  }

  /**
   * Strict recursion-case match: {@code Either} scrutinee, {@code Left}
   * propagates the case binder, {@code Right} unpacks one {@code Tuple2}
   * and builds exactly {@code (:) val more} / {@code (,) cell r3} /
   * {@code Right} through two single-use {@code ConRhs} lets, optionally
   * under a total {@link Guard} dispatch (see Note [Guarded-cons TMC])
   * and up to two strict frame binds (see Note [W287 strict-frame TMC]).
   */
  private record SelfCase(List<Arg> xArgs, String elemKey, Ident elemIdent,
      String moreKey, String r3Key, String consCellKey, String pairCellKey,
      String leftBinderKey, String r2Key, String caseBinderKey,
      List<String> internalBinders, String consCcs, List<String> consTicks,
      String elemPairCellKey, Ident elemKeyAIdent, Ident elemKeyBIdent,
      String elemPairCcs, List<String> elemPairTicks, Guard guard,
      List<String> frameBinderKeys, List<FrameStep> elemFrames) {
    /** True for the pair-built-element ({@code restOfObject}) variant. */
    boolean pairElem() {
      return elemPairCellKey != null;
    }

    /** True for the filter-style total-guard variant. */
    boolean guarded() {
      return guard != null;
    }
  }

  /**
   * Total-guard dispatch for the filter-style variant (see Note
   * [Guarded-cons TMC]): the scrutinee is a total inspection, one arm
   * holds the classic cons build and the other passes the tail through.
   */
  private record Guard(Expr scrut, Binder binder, AltType altType, Alt buildAlt,
      Alt skipAlt, String skipPairKey, boolean buildFirst, String skipFrameKey) {}

  /** Skip-arm match: the pair bind plus an optional strict frame binder key. */
  private record SkipMatch(Bind pairBind, String frameKey) {}

  /** Peel a key through frame binds; null on a cycle or non-variable frame argument. */
  private static Peeled peelFrames(String start, Map<String, Bind> frameByKey) {
    List<Bind> frames = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    String cur = start;
    while (frameByKey.containsKey(cur)) {
      if (!seen.add(cur)) {
        return null;
      }
      Bind fb = frameByKey.get(cur);
      ConRhs cr = (ConRhs) fb.rhs();
      if (cr.args().size() != 1 || !(cr.args().get(0) instanceof VarArg av)
          || av.id() == null) {
        return null;
      }
      frames.add(fb);
      cur = av.id().key();
    }
    return new Peeled(cur, frames);
  }

  private static List<FrameStep> frameSteps(List<Bind> frames) {
    List<FrameStep> out = new ArrayList<>();
    for (Bind fb : frames) {
      ConRhs cr = (ConRhs) fb.rhs();
      out.add(new FrameStep(cr.con(), cr.ccs(), cr.ticks()));
    }
    return List.copyOf(out);
  }

  /**
   * Length of a non-recursive {@code LetE} chain ending in
   * {@code ConE Right}, or -1 when the shape deviates (recursive lets,
   * non-{@code Right} tails). Used to pre-classify guarded-cons arms: a
   * build arm holds at least the cons and pair binds (2+), a skip arm
   * exactly the pair bind (1).
   */
  private static int letChainBinds(Expr rhs, Ident rightIdent) {
    int n = 0;
    Expr cur = rhs;
    while (cur instanceof LetE l) {
      if (l.rec()) {
        return -1;
      }
      n += l.binds().size();
      cur = l.body();
    }
    if (cur instanceof ConE ce && ce.con().key().equals(rightIdent.key())) {
      return n;
    }
    return -1;
  }

  /**
   * Skip-arm single pair bind ({@code let s = (,) [more, r3] in
   * {@code Right s}}), or null. The arm rebuilds the tail pair unchanged
   * and mentions neither the element nor any cons cell.
   */
  private static SkipMatch matchSkipBind(Expr rhs, Ident rightIdent, Ident pairIdent,
      String moreKey, String r3Key) {
    List<Bind> binds = new ArrayList<>();
    Expr cur = rhs;
    while (cur instanceof LetE l) {
      if (l.rec() || l.binds() == null || l.binds().isEmpty()) {
        return null;
      }
      binds.addAll(l.binds());
      cur = l.body();
    }
    if (binds.size() != 1 && binds.size() != 2) {
      return null;
    }
    if (!(cur instanceof ConE ce) || !ce.con().key().equals(rightIdent.key())
        || ce.args().size() != 1 || !(ce.args().get(0) instanceof VarArg pv)
        || pv.id() == null) {
      return null;
    }
    Bind pb = null;
    String frameKey = null;
    for (Bind bnd : binds) {
      if (!(bnd.rhs() instanceof ConRhs cr) || cr.con() == null || cr.args() == null) {
        return null;
      }
      if (cr.con().key().equals(pairIdent.key()) && cr.args().size() == 2) {
        if (pb != null
            || !(cr.args().get(0) instanceof VarArg mv) || !mv.id().key().equals(moreKey)
            || !(cr.args().get(1) instanceof VarArg rv) || !rv.id().key().equals(r3Key)) {
          return null;
        }
        pb = bnd;
      } else if (cr.args().size() == 1 && !cr.con().key().equals(pairIdent.key())
          && !cr.con().key().equals(rightIdent.key())
          && cr.args().get(0) instanceof VarArg fv && fv.id() != null) {
        if (frameKey != null) {
          return null;
        }
        frameKey = bnd.binder().id().key();
      } else {
        return null;
      }
    }
    if (pb == null) {
      return null;
    }
    // See Note [W287 strict-frame TMC]: at most one frame around the skip
    // pair, alias-free (its binder differs from the pair binder).
    if (frameKey != null) {
      if (frameKey.equals(pb.binder().id().key())
          || !pv.id().key().equals(frameKey)) {
        return null;
      }
      for (Bind bnd : binds) {
        if (bnd.binder().id().key().equals(frameKey)) {
          ConRhs cr = (ConRhs) bnd.rhs();
          if (!((VarArg) cr.args().get(0)).id().key().equals(pb.binder().id().key())) {
            return null;
          }
        }
      }
    } else if (!pv.id().key().equals(pb.binder().id().key())) {
      return null;
    }
    return new SkipMatch(pb, frameKey);
  }

  /**
   * Total-guard dispatch for the filter-style variant (see Note
   * [Guarded-cons TMC]). Exactly one arm must be the skip shape
   * ({@link #matchSkipBind}) and the other a 2+ bind {@code Right} chain
   * (fully validated by the main flow); the scrutinee must be total (a
   * bare reference to a descent-path case binder, a constructor, or a
   * literal) and mentioned nowhere else, so moving it ahead of deeper
   * recursion is unobservable.
   */
  private static Guard matchGuard(CaseE guardCase, CaseE selfCase, String fKey,
      Ident rightIdent, Ident pairIdent, Ident trueIdent, Ident falseIdent,
      String moreKey, String r3Key, List<String> pathCaseBinders) {
    if (trueIdent == null || falseIdent == null) {
      return null;
    }
    if (!"alg".equals(guardCase.altType().t()) || guardCase.alts().size() != 2) {
      return null;
    }
    Alt trueArm = null;
    Alt falseArm = null;
    for (Alt a : guardCase.alts()) {
      if (!"data".equals(a.c()) || a.con() == null || !a.binders().isEmpty()) {
        return null;
      }
      if (a.con().key().equals(trueIdent.key())) {
        if (trueArm != null) {
          return null;
        }
        trueArm = a;
      } else if (a.con().key().equals(falseIdent.key())) {
        if (falseArm != null) {
          return null;
        }
        falseArm = a;
      } else {
        return null;
      }
    }
    if (trueArm == null || falseArm == null) {
      return null;
    }
    Expr scrutinee = stripTicks(guardCase.scrut());
    if (scrutinee instanceof App sa && sa.args().isEmpty()) {
      String v = sa.fun().key();
      if (v.equals(fKey) || !pathCaseBinders.contains(v)) {
        return null;
      }
      if (countUses(selfCase, v) != 1) {
        return null;
      }
    } else if (!(scrutinee instanceof ConE) && !(scrutinee instanceof LitE)) {
      return null;
    }
    Alt buildAlt = null;
    Alt skipAlt = null;
    String skipPairKey = null;
    String skipFrameKey = null;
    boolean buildFirst = false;
    List<Alt> alts = guardCase.alts();
    for (int i = 0; i < alts.size(); i++) {
      Alt a = alts.get(i);
      SkipMatch skip = matchSkipBind(a.rhs(), rightIdent, pairIdent, moreKey, r3Key);
      if (skip != null) {
        if (skipAlt != null) {
          return null;
        }
        skipAlt = a;
        skipPairKey = skip.pairBind().binder().id().key();
        skipFrameKey = skip.frameKey();
      } else {
        if (buildAlt != null || letChainBinds(a.rhs(), rightIdent) < 2) {
          return null;
        }
        buildAlt = a;
        buildFirst = (i == 0);
      }
    }
    if (buildAlt == null || skipAlt == null) {
      return null;
    }
    return new Guard(guardCase.scrut(), guardCase.binder(), guardCase.altType(),
        buildAlt, skipAlt, skipPairKey, buildFirst, skipFrameKey);
  }

  private static SelfCase matchSelfCase(CaseE sc, Closure cl, String fKey,
      Ident leftIdent, Ident rightIdent, Ident pairIdent, Ident consIdent,
      Ident trueIdent, Ident falseIdent, String valKey, List<String> pathCaseBinders,
      boolean maybe) {
    if (!"alg".equals(sc.altType().t())) {
      return null;
    }
    if (!(sc.scrut() instanceof App s) || !s.fun().key().equals(fKey)) {
      return null;
    }
    if (s.args().size() != cl.args().size()) {
      return null;
    }
    if (sc.alts().size() != 2) {
      return null;
    }
    Alt left = null;
    Alt right = null;
    for (Alt a : sc.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (a.con().key().equals(leftIdent.key())) {
        if (left != null || (a.binders().size() != 1 && !(maybe && a.binders().isEmpty()))) {
          return null;
        }
        left = a;
      } else if (a.con().key().equals(rightIdent.key())) {
        if (right != null || a.binders().size() != 1) {
          return null;
        }
        right = a;
      } else {
        return null;
      }
    }
    if (left == null || right == null) {
      return null;
    }
    String wKey = sc.binder().id().key();
    // Abort arm (see Note [Maybe-wrapped TMC]): a 1-binder abort must
    // propagate the evaluated case binder; a 0-ary Nothing abort may
    // rebuild Nothing or propagate it. Neither may touch the element,
    // the tail, or any accumulator-derived binder.
    boolean propagates = left.rhs() instanceof App la && la.args().isEmpty()
        && la.fun().key().equals(wKey);
    boolean rebuilds = left.binders().isEmpty()
        && left.rhs() instanceof ConE nc && nc.con().key().equals(leftIdent.key())
        && nc.args().isEmpty();
    // See Note [Abort-arm payload rebuild]: a one-field abort rebuilt
    // around the evaluated case binder (Either Left only; the 0-ary
    // Nothing rebuild above already covers the Maybe twin).
    boolean rebuildsPayload = !maybe && left.binders().size() == 1
        && abortRebuildsPayload(left.rhs(), leftIdent.key(), wKey);
    if (!propagates && !rebuilds && !rebuildsPayload) {
      return null;
    }
    String lKey = left.binders().isEmpty() ? null : left.binders().get(0).id().key();
    String r2Key = right.binders().get(0).id().key();
    if (!(right.rhs() instanceof CaseE t) || !"alg".equals(t.altType().t())) {
      return null;
    }
    if (!(t.scrut() instanceof App ts) || !ts.args().isEmpty()
        || !ts.fun().key().equals(r2Key)) {
      return null;
    }
    if (t.alts().size() != 1) {
      return null;
    }
    Alt p = t.alts().get(0);
    if (!"data".equals(p.c()) || p.con() == null
        || !p.con().key().equals(pairIdent.key()) || p.binders().size() != 2) {
      return null;
    }
    String moreKey = p.binders().get(0).id().key();
    String r3Key = p.binders().get(1).id().key();
    // Filter-style guarded variant: the tuple-unpack body dispatches on a
    // total True/False guard. The build arm flows through the classic chain
    // matcher below; the skip arm was validated by matchGuard (see Note
    // [Guarded-cons TMC]).
    Guard guard = null;
    Expr chainRoot = p.rhs();
    if (chainRoot instanceof CaseE guardCase) {
      guard = matchGuard(guardCase, sc, fKey, rightIdent, pairIdent, trueIdent,
          falseIdent, moreKey, r3Key, pathCaseBinders);
      if (guard == null) {
        return null;
      }
      chainRoot = guard.buildAlt().rhs();
    }
    List<Bind> chain = new ArrayList<>();
    Expr cur = chainRoot;
    while (cur instanceof LetE l) {
      if (l.rec()) {
        return null;
      }
      chain.addAll(l.binds());
      cur = l.body();
    }
    if (!(cur instanceof ConE ce) || !ce.con().key().equals(rightIdent.key())
        || ce.args().size() != 1 || !(ce.args().get(0) instanceof VarArg pv)
        || pv.id() == null) {
      return null;
    }
    // Chain classification (see Note [W287 strict-frame TMC]): exactly one
    // cons bind, one or two pair binds, and up to two strict frame binds
    // (single-field constructors disjoint from cons/pair/Right/Left).
    Bind consBind = null;
    List<Bind> pairBinds = new ArrayList<>();
    List<Bind> frameBinds = new ArrayList<>();
    for (Bind bnd : chain) {
      if (bnd.binder() == null || bnd.binder().id() == null
          || !(bnd.rhs() instanceof ConRhs)) {
        return null;
      }
      ConRhs cr = (ConRhs) bnd.rhs();
      if (cr.con() == null || cr.args() == null) {
        return null;
      }
      if (cr.con().key().equals(consIdent.key()) && cr.args().size() == 2) {
        if (consBind != null) {
          return null;
        }
        consBind = bnd;
      } else if (cr.con().key().equals(pairIdent.key()) && cr.args().size() == 2) {
        pairBinds.add(bnd);
      } else if (cr.args().size() == 1
          && !cr.con().key().equals(consIdent.key())
          && !cr.con().key().equals(pairIdent.key())
          && !cr.con().key().equals(rightIdent.key())
          && !cr.con().key().equals(leftIdent.key())) {
        frameBinds.add(bnd);
      } else {
        return null;
      }
    }
    if (consBind == null || pairBinds.isEmpty() || pairBinds.size() > 2
        || frameBinds.size() > 2) {
      return null;
    }
    Map<String, Bind> frameByKey = new HashMap<>();
    for (Bind fb : frameBinds) {
      if (frameByKey.putIfAbsent(fb.binder().id().key(), fb) != null) {
        return null;
      }
    }
    // Aliasing guard: frame binders distinct from every claimed key.
    Set<String> alias = new HashSet<>(List.of(wKey, r2Key, moreKey, r3Key,
        t.binder().id().key(), consBind.binder().id().key()));
    if (lKey != null) {
      alias.add(lKey);
    }
    if (valKey != null) {
      alias.add(valKey);
    }
    for (Bind pb : pairBinds) {
      alias.add(pb.binder().id().key());
    }
    for (Bind fb : frameBinds) {
      if (!alias.add(fb.binder().id().key())) {
        return null;
      }
    }
    // Peel the three strict sites; every frame must be consumed once.
    Peeled outerPeeled = peelFrames(pv.id().key(), frameByKey);
    Bind pairBind = null;
    Bind elemPairBind = null;
    for (Bind pb : pairBinds) {
      if (pb.binder().id().key().equals(outerPeeled == null ? null : outerPeeled.key())) {
        pairBind = pb;
      } else {
        elemPairBind = pb;
      }
    }
    if (outerPeeled == null || pairBind == null) {
      return null;
    }
    ConRhs consCr = (ConRhs) consBind.rhs();
    ConRhs pairCr = (ConRhs) pairBind.rhs();
    if (!(consCr.args().get(1) instanceof VarArg mv)
        || !mv.id().key().equals(moreKey)) {
      return null;
    }
    if (!(consCr.args().get(0) instanceof VarArg headV) || headV.id() == null
        || !(pairCr.args().get(0) instanceof VarArg cv) || cv.id() == null
        || !(pairCr.args().get(1) instanceof VarArg rv)
        || !rv.id().key().equals(r3Key)) {
      return null;
    }
    Peeled headPeeled = peelFrames(headV.id().key(), frameByKey);
    Peeled consPeeled = peelFrames(cv.id().key(), frameByKey);
    if (headPeeled == null || consPeeled == null
        || !consPeeled.key().equals(consBind.binder().id().key())) {
      return null;
    }
    Set<String> consumed = new HashSet<>();
    for (Peeled peeled : List.of(outerPeeled, headPeeled, consPeeled)) {
      for (Bind fb : peeled.frames()) {
        if (!consumed.add(fb.binder().id().key())) {
          return null;
        }
      }
    }
    if (consumed.size() != frameBinds.size()) {
      return null;
    }
    String elemPairCellKey = null;
    Ident elemKeyAIdent = null;
    Ident elemKeyBIdent = null;
    String elemPairCcs = null;
    List<String> elemPairTicks = null;
    String classicElemKey = null;
    Ident classicElemIdent = null;
    List<FrameStep> elemFrames = frameSteps(headPeeled.frames());
    if (elemPairBind == null) {
      if (!headPeeled.key().equals(valKey)) {
        return null;
      }
      classicElemKey = valKey;
      classicElemIdent = headPeeled.frames().isEmpty() ? headV.id()
          : ((ConRhs) headPeeled.frames()
              .get(headPeeled.frames().size() - 1).rhs()).args().get(0) instanceof VarArg bv
              ? bv.id() : null;
      if (classicElemIdent == null) {
        return null;
      }
    } else {
      if (!headPeeled.key().equals(elemPairBind.binder().id().key())) {
        return null;
      }
      ConRhs elemCr = (ConRhs) elemPairBind.rhs();
      if (!(elemCr.args().get(0) instanceof VarArg ka)
          || !(elemCr.args().get(1) instanceof VarArg kb)) {
        return null;
      }
      Set<String> claimed = new HashSet<>(List.of(wKey, lKey, r2Key, moreKey, r3Key,
          t.binder().id().key(), consBind.binder().id().key(),
          pairBind.binder().id().key(), elemPairBind.binder().id().key()));
      if (!claimed.add(ka.id().key()) || !claimed.add(kb.id().key())) {
        return null;
      }
      if (valKey == null
          || (!ka.id().key().equals(valKey) && !kb.id().key().equals(valKey))) {
        return null;
      }
      elemPairCellKey = elemPairBind.binder().id().key();
      elemKeyAIdent = ka.id();
      elemKeyBIdent = kb.id();
      elemPairCcs = elemCr.ccs();
      elemPairTicks = elemCr.ticks();
    }
    List<String> frameBinderKeys = new ArrayList<>();
    for (Bind fb : frameBinds) {
      frameBinderKeys.add(fb.binder().id().key());
    }
    List<String> internal = new ArrayList<>();
    internal.add(wKey);
    if (lKey != null) {
      internal.add(lKey);
    }
    internal.add(r2Key);
    internal.add(moreKey);
    internal.add(r3Key);
    internal.add(t.binder().id().key());
    for (Bind bnd : chain) {
      internal.add(bnd.binder().id().key());
    }
    if (guard != null) {
      internal.add(guard.binder().id().key());
      internal.add(guard.skipPairKey());
      if (guard.skipFrameKey() != null) {
        internal.add(guard.skipFrameKey());
      }
    }
    if (elemPairBind == null) {
      return new SelfCase(List.copyOf(s.args()), classicElemKey, classicElemIdent, moreKey,
          r3Key, consBind.binder().id().key(), pairBind.binder().id().key(), lKey, r2Key,
          wKey, internal, consCr.ccs(), consCr.ticks(), null, null, null, null, null,
          guard, List.copyOf(frameBinderKeys), elemFrames);
    }
    return new SelfCase(List.copyOf(s.args()), elemPairCellKey, null, moreKey, r3Key,
        consBind.binder().id().key(), pairBind.binder().id().key(), lKey, r2Key, wKey,
        internal, consCr.ccs(), consCr.ticks(), elemPairCellKey, elemKeyAIdent,
        elemKeyBIdent, elemPairCcs, elemPairTicks, guard,
        List.copyOf(frameBinderKeys), elemFrames);
  }

  /**
   * A terminator build {@code Right ((,) [] T)} in arm position: the root
   * let node, the pair bind, its tail argument, and the nil ident used.
   */
  private record ReverseArm(Expr root, boolean rootNoEscape, Bind pairBind,
      String pairBindKey, String pairCcs, List<String> pairBindTicks, Arg tailArg,
      Ident nilIdent) {}

  /** Find terminator builds outside the recursion case (arm positions only). */
  private static void findReverseArms(Expr node, CaseE selfCase, Ident rightIdent,
      Ident pairIdent, Set<String> nilKeys, List<ReverseArm> out) {
    if (node == null || node == selfCase) {
      return;
    }
    if (node instanceof CaseE c) {
      for (Alt a : c.alts()) {
        ReverseArm r = matchReverseArm(a.rhs(), rightIdent, pairIdent, nilKeys);
        if (r != null) {
          out.add(r);
        } else {
          findReverseArms(a.rhs(), selfCase, rightIdent, pairIdent, nilKeys, out);
        }
      }
      return;
    }
    if (node instanceof LetE l) {
      findReverseArms(l.body(), selfCase, rightIdent, pairIdent, nilKeys, out);
      return;
    }
    if (node instanceof TickE t) {
      findReverseArms(t.body(), selfCase, rightIdent, pairIdent, nilKeys, out);
    }
  }

  /**
   * Match one terminator right-hand side: a non-recursive let nest ending
   * in {@code ConE Right [pair]} with exactly one {@code ConRhs (,)}
   * {@code [nil, T]} bind (other binds are kept verbatim) and a unique
   * pair-binder key.
   */
  private static ReverseArm matchReverseArm(Expr rhs, Ident rightIdent, Ident pairIdent,
      Set<String> nilKeys) {
    if (!(rhs instanceof LetE root)) {
      return null;
    }
    List<Bind> chain = new ArrayList<>();
    Expr cur = rhs;
    while (cur instanceof LetE l) {
      if (l.rec()) {
        return null;
      }
      chain.addAll(l.binds());
      cur = l.body();
    }
    if (!(cur instanceof ConE ce) || !ce.con().key().equals(rightIdent.key())
        || ce.args().size() != 1 || !(ce.args().get(0) instanceof VarArg pv)
        || pv.id() == null) {
      return null;
    }
    // See Note [W287 strict-frame TMC]: peel up to two frame binds around
    // the terminator pair; the frame binds stay verbatim in the chain and
    // keep referencing the swapped pair bind.
    String pairKey = pv.id().key();
    for (int hops = 0; hops < 2; hops++) {
      Bind frameBind = null;
      for (Bind bnd : chain) {
        if (bnd.binder().id().key().equals(pairKey)
            && bnd.rhs() instanceof ConRhs cr && cr.con() != null
            && !cr.con().key().equals(pairIdent.key())
            && !cr.con().key().equals(rightIdent.key())
            && cr.args().size() == 1 && cr.args().get(0) instanceof VarArg fv
            && fv.id() != null) {
          frameBind = bnd;
          pairKey = fv.id().key();
          break;
        }
      }
      if (frameBind == null) {
        break;
      }
      if (hops == 1 && pairKey.equals(pv.id().key())) {
        return null;
      }
    }
    Bind pairBind = null;
    for (Bind bnd : chain) {
      if (bnd.rhs() instanceof ConRhs cr && cr.con().key().equals(pairIdent.key())
          && cr.args().size() == 2 && cr.args().get(0) instanceof VarArg nv
          && nilKeys.contains(nv.id().key()) && cr.args().get(1) instanceof VarArg
          && bnd.binder().id().key().equals(pairKey)) {
        if (pairBind != null) {
          return null;
        }
        pairBind = bnd;
      }
    }
    if (pairBind == null) {
      return null;
    }
    int keyCount = 0;
    for (Bind bnd : chain) {
      if (bnd.binder().id().key().equals(pairBind.binder().id().key())) {
        keyCount++;
      }
    }
    if (keyCount != 1) {
      return null;
    }
    ConRhs pr = (ConRhs) pairBind.rhs();
    return new ReverseArm(rhs, root.noEscape(), pairBind,
        pairBind.binder().id().key(), pr.ccs(), pr.ticks(), pr.args().get(1),
        ((VarArg) pr.args().get(0)).id());
  }

  /** Identity-based expression replacement with a changed flag. */
  private record Rewrote(Expr expr, boolean changed) {}

  /**
   * Replace the {@code target} node (by identity) with {@code replacement},
   * rebuilding case-alt spines, let bodies, and ticks. Bind right-hand
   * sides and scrutinees are not descended into (the targets live in strict
   * result positions by construction).
   */
  private static Rewrote replaceNode(Expr node, Expr target, Expr replacement) {
    if (node == target) {
      return new Rewrote(replacement, true);
    }
    if (node instanceof CaseE c) {
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Rewrote r = replaceNode(a.rhs(), target, replacement);
        if (r.changed()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), r.expr()));
        }
      }
      if (alts == null) {
        return new Rewrote(node, false);
      }
      return new Rewrote(new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts)),
          true);
    }
    if (node instanceof LetE l) {
      Rewrote b = replaceNode(l.body(), target, replacement);
      if (!b.changed()) {
        return new Rewrote(node, false);
      }
      return new Rewrote(new LetE(l.noEscape(), l.rec(), l.binds(), b.expr()), true);
    }
    if (node instanceof TickE t) {
      Rewrote b = replaceNode(t.body(), target, replacement);
      if (!b.changed()) {
        return new Rewrote(node, false);
      }
      return new Rewrote(new TickE(t.tick(), b.expr()), true);
    }
    return new Rewrote(node, false);
  }

  /**
   * Replace the bind with {@code bindKey} (by key) with {@code replacement}
   * through nested let bodies.
   */
  private static Rewrote replaceBind(Expr node, String bindKey, Bind replacement) {
    if (node instanceof LetE l) {
      List<Bind> bs = null;
      boolean ch = false;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind bnd = l.binds().get(i);
        if (bnd.binder().id().key().equals(bindKey)) {
          if (bs == null) {
            bs = new ArrayList<>(l.binds());
          }
          bs.set(i, replacement);
          ch = true;
        }
      }
      Rewrote body = replaceBind(l.body(), bindKey, replacement);
      if (body.changed()) {
        if (bs == null) {
          bs = new ArrayList<>(l.binds());
        }
        return new Rewrote(new LetE(l.noEscape(), l.rec(), List.copyOf(bs), body.expr()),
            true);
      }
      if (!ch) {
        return new Rewrote(node, false);
      }
      return new Rewrote(new LetE(l.noEscape(), l.rec(), List.copyOf(bs), l.body()), true);
    }
    return new Rewrote(node, false);
  }

  /** Use counter over expressions (application heads count as uses). */
  private static int countUses(Expr e, String key) {
    if (e instanceof App a) {
      int n = a.fun().key().equals(key) ? 1 : 0;
      n += countUsesArgs(a.args(), key);
      return n;
    }
    if (e instanceof ConE c) {
      return countUsesArgs(c.args(), key);
    }
    if (e instanceof OpE o) {
      return countUsesArgs(o.args(), key);
    }
    if (e instanceof CaseE c) {
      int n = countUses(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countUses(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        n += countUsesRhs(b.rhs(), key);
      }
      return n + countUses(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countUses(t.body(), key);
    }
    if (e instanceof LitE) {
      return 0;
    }
    return 0;
  }

  private static int countUsesRhs(Rhs rhs, String key) {
    if (rhs instanceof Closure c) {
      int n = 0;
      for (Ident f : c.free()) {
        if (f.key().equals(key)) {
          n++;
        }
      }
      return n + countUses(c.body(), key);
    }
    if (rhs instanceof ConRhs c) {
      return countUsesArgs(c.args(), key);
    }
    return 0;
  }

  private static int countUsesArgs(List<Arg> args, String key) {
    int n = 0;
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id().key().equals(key)) {
        n++;
      }
    }
    return n;
  }

  /**
   * Existence check with exactly the {@link #countUses} counting
   * discipline, failing fast on the first hit. The path-selection gates
   * below only ask whether a use exists ({@code > 0} / {@code == 0}), so
   * they stop at the first witness instead of walking the whole subtree
   * (see Note [B3 Opt Pass Throughput]). Gates needing exact counts keep
   * {@link #countUses} or the {@link #useHistogram} histograms.
   */
  private static boolean usesPresent(Expr e, String key) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key) || usesPresentArgs(a.args(), key)) {
        return true;
      }
      return false;
    }
    if (e instanceof ConE c) {
      return usesPresentArgs(c.args(), key);
    }
    if (e instanceof OpE o) {
      return usesPresentArgs(o.args(), key);
    }
    if (e instanceof CaseE c) {
      if (usesPresent(c.scrut(), key)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (usesPresent(a.rhs(), key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (usesPresentRhs(b.rhs(), key)) {
          return true;
        }
      }
      return usesPresent(l.body(), key);
    }
    if (e instanceof TickE t) {
      return usesPresent(t.body(), key);
    }
    return false;
  }

  /** Existence check over right-hand sides, mirroring {@link #countUsesRhs}. */
  private static boolean usesPresentRhs(Rhs rhs, String key) {
    if (rhs instanceof Closure c) {
      for (Ident f : c.free()) {
        if (f.key().equals(key)) {
          return true;
        }
      }
      return c.body() != null && usesPresent(c.body(), key);
    }
    if (rhs instanceof ConRhs c) {
      return usesPresentArgs(c.args(), key);
    }
    return false;
  }

  /** Existence check over arguments, mirroring {@link #countUsesArgs}. */
  private static boolean usesPresentArgs(List<Arg> args, String key) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Single-walk use histogram with exactly the {@link #countUses} counting
   * discipline (application heads count as uses; shadowing-unaware). One
   * histogram answers every per-key gate for a region, replacing the
   * repeated full-subtree {@code countUses} scans in {@link #matchSite}.
   */
  private static Map<String, Integer> useHistogram(Expr e) {
    Map<String, Integer> out = new HashMap<>();
    histInto(e, out);
    return out;
  }

  private static int uses(Map<String, Integer> hist, String key) {
    return hist.getOrDefault(key, 0);
  }

  private static void histInto(Expr e, Map<String, Integer> out) {
    if (e instanceof App a) {
      bump(out, a.fun().key());
      histArgsInto(a.args(), out);
      return;
    }
    if (e instanceof ConE c) {
      histArgsInto(c.args(), out);
      return;
    }
    if (e instanceof OpE o) {
      histArgsInto(o.args(), out);
      return;
    }
    if (e instanceof CaseE c) {
      histInto(c.scrut(), out);
      for (Alt a : c.alts()) {
        histInto(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        histRhsInto(b.rhs(), out);
      }
      histInto(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      histInto(t.body(), out);
    }
  }

  private static void histRhsInto(Rhs rhs, Map<String, Integer> out) {
    if (rhs instanceof Closure c) {
      for (Ident f : c.free()) {
        bump(out, f.key());
      }
      histInto(c.body(), out);
      return;
    }
    if (rhs instanceof ConRhs c) {
      histArgsInto(c.args(), out);
    }
  }

  private static void histArgsInto(List<Arg> args, Map<String, Integer> out) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        bump(out, v.id().key());
      }
    }
  }

  private static void bump(Map<String, Integer> out, String key) {
    out.put(key, out.getOrDefault(key, 0) + 1);
  }

  /**
   * Note [Fused histogram and taken walk]
   * -------------------------------------
   * Every top-level candidate pays one use histogram (for the self-call
   * and element gates) plus one binder walk (fresh-key avoidance). The
   * previous code ran those as two full subtree walks per candidate; the
   * fused {@link #histAndTakenInto} walk computes both outputs in a
   * single pass with the exact counting discipline of {@link #histInto}
   * (application heads count as uses; shadowing-unaware) and the exact
   * binder key set the old second walk collected. Per-group bind/worker lists
   * are likewise lazy: unchanged groups share the input list instead of
   * paying two ArrayLists plus a defensive copy per visited group. All
   * gates still fail closed on exactly the same shapes.
   */
  private static void histAndTakenInto(Expr e, Map<String, Integer> hist, Set<String> taken) {
    if (e instanceof App a) {
      bump(hist, a.fun().key());
      histArgsInto(a.args(), hist);
      return;
    }
    if (e instanceof ConE c) {
      histArgsInto(c.args(), hist);
      return;
    }
    if (e instanceof OpE o) {
      histArgsInto(o.args(), hist);
      return;
    }
    if (e instanceof CaseE c) {
      taken.add(c.binder().id().key());
      histAndTakenInto(c.scrut(), hist, taken);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          taken.add(b.id().key());
        }
        histAndTakenInto(a.rhs(), hist, taken);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        histAndTakenRhsInto(b.rhs(), hist, taken);
      }
      histAndTakenInto(l.body(), hist, taken);
      return;
    }
    if (e instanceof TickE t) {
      histAndTakenInto(t.body(), hist, taken);
    }
  }

  private static void histAndTakenRhsInto(Rhs rhs, Map<String, Integer> hist, Set<String> taken) {
    if (rhs instanceof Closure c) {
      for (Ident f : c.free()) {
        bump(hist, f.key());
      }
      for (Binder a : c.args()) {
        taken.add(a.id().key());
      }
      histAndTakenInto(c.body(), hist, taken);
      return;
    }
    if (rhs instanceof ConRhs cr) {
      histArgsInto(cr.args(), hist);
    }
  }

  private static Expr stripTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  private static Ident findCon(Map<String, Constructor> ctors, String name, int fields) {
    for (Constructor c : ctors.values()) {
      if (!name.equals(c.id().name())) {
        continue;
      }
      if (c.fieldReps() == null) {
        if (fields == 0) {
          return c.id();
        }
      } else if (c.fieldReps().size() == fields) {
        return c.id();
      }
    }
    return null;
  }

  /**
   * Mint a fresh top-level ident in the owning document's namespace for the
   * lifted worker. Null when no usable identity exists (the lift is
   * skipped).
   */
  private Ident freshTop(String base) {
    if (docUnit == null || docModule == null) {
      return null;
    }
    for (int i = 0; ; i++) {
      String name = i == 0 ? base : base + "_" + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("module", docModule);
      m.put("name", name);
      m.put("ns", "v");
      m.put("unit", docUnit);
      Ident id = new Ident(Json.render(m), "binding", docUnit, docModule, "v", name, null,
          -1);
      if (taken.add(id.key())) {
        freshSeq++;
        return id;
      }
    }
  }

  /**
   * Wave 34Q fast-path kill switch: {@code -Dghcjvm.w34q.disable=true}
   * skips this pass entirely so the disabled pipeline is exactly the
   * pre-W34Q behavior for A/B comparison.
   */
  private static boolean w34qDisabled() {
    return "true".equalsIgnoreCase(System.getProperty("ghcjvm.w34q.disable", "false"));
  }

  /** Mint a fresh worker-local ident (unique against every taken key). */
  private Ident freshLocal(String base) {
    for (int i = 0; ; i++) {
      String name = base + "_" + (freshSeq + i);
      int ord = FRESH_LOCAL_BASE + freshSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (taken.add(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }
}
