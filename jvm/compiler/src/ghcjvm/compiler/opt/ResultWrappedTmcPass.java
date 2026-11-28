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
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 34Q: tail-modulo-cons for {@code Either}-wrapped list builders
 * ({@code "result-wrapped-tmc"}).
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
 * the recursion site; fresh worker/accumulator keys. A {@code Maybe}-
 * wrapped variant is not implemented: no fixture pins its shape, so it is
 * left for a follow-up rather than guessed.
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
      Ident nilCons, Ident reverse, Set<String> nilKeys) {
    /** True exactly when the old per-binding gates could pass. */
    boolean armed() {
      return cons != null && right != null && pair != null && left != null
          && nilCons != null && reverse != null && !nilKeys.isEmpty();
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
      return new TmcScope(cons, right, pair, left, nilCons, reverse,
          Set.copyOf(nilKeys));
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
    List<Item> items = new ArrayList<>();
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
    List<Bind> binds = new ArrayList<>();
    List<Bind> workers = new ArrayList<>();
    boolean changed = false;
    for (Bind b : g.binds()) {
      TmcSite site = matchSite(ctx, b, scope);
      if (site == null) {
        binds.add(b);
        continue;
      }
      binds.add(site.entry());
      workers.add(site.worker());
      changed = true;
    }
    if (!changed) {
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
    if (countUses(body, fKey) != 1) {
      return null;
    }
    // Fresh keys must avoid every binder in this function.
    collectTakenBinders(cl.body(), taken);
    for (Binder a : cl.args()) {
      taken.add(a.id().key());
    }
    // Descend the cons arm to the recursion case, verifying positions.
    Descent d = new Descent(fKey, leftIdent.key(), rightIdent.key(), pairIdent.key());
    descend(consArm.rhs(), d);
    if (d.failed || d.selfCase == null || d.valKey == null) {
      return null;
    }
    // Strict recursion-case match.
    SelfCase self = matchSelfCase(d.selfCase, cl, fKey, leftIdent, rightIdent,
        pairIdent, consIdent, d.valKey);
    if (self == null) {
      return null;
    }
    String rule = self.pairElem() ? RULE_PAIR_ELEM : RULE;
    ctx.recordMatch(NAME, rule);
    // Element key must be the unpacked value; uses must be single and the
    // recursion argument must not capture vanishing binders. The pair-built
    // variant instead pins both pair fields to single path definitions with
    // single uses outside the recursion arguments.
    if (!self.pairElem()) {
      if (!self.elemKey().equals(d.valKey)) {
        return null;
      }
      if (countUses(d.selfCase, self.elemKey()) - countUsesArgs(self.xArgs(), self.elemKey())
          != 1) {
        return null;
      }
    } else {
      for (String field : List.of(self.elemKeyAIdent().key(), self.elemKeyBIdent().key())) {
        if (countUses(d.selfCase, field) - countUsesArgs(self.xArgs(), field) != 1) {
          return null;
        }
      }
      if (countUses(d.selfCase, self.elemPairCellKey())
          - countUsesArgs(self.xArgs(), self.elemPairCellKey()) != 1) {
        return null;
      }
    }
    if (countUses(d.selfCase, self.moreKey()) - countUsesArgs(self.xArgs(), self.moreKey())
        != 1) {
      return null;
    }
    if (countUses(d.selfCase, self.r3Key()) != 1
        || countUses(d.selfCase, self.consCellKey()) != 1
        || countUses(d.selfCase, self.pairCellKey()) != 1
        || countUses(d.selfCase, self.leftBinderKey()) != 0
        || countUses(d.selfCase, self.r2Key()) != 1
        || countUses(d.selfCase, self.caseBinderKey()) != 1) {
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
    findReverseArms(body, d.selfCase, rightIdent, pairIdent, nilKeys, revs);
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
    // then threads it into the slab accumulator cell.
    Ident accHeadIdent = self.pairElem() ? elemPairIdent : self.elemIdent();
    Bind acc1Bind = new Bind(new Binder(acc1Ident, List.of(Rep.LIFTED), false),
        new ConRhs(self.consCcs(), consIdent,
            List.of(new VarArg(accHeadIdent), new VarArg(accIdent)),
            self.consTicks()));
    List<Arg> loopArgs = new ArrayList<>();
    loopArgs.add(new VarArg(acc1Ident));
    loopArgs.addAll(self.xArgs());
    Expr loopCall = new App(loopIdent, List.copyOf(loopArgs));
    Expr replacement = self.pairElem()
        ? new LetE(false, false,
            List.of(new Bind(new Binder(elemPairIdent, List.of(Rep.LIFTED), false),
                new ConRhs(self.elemPairCcs(), pairIdent,
                    List.of(new VarArg(self.elemKeyAIdent()), new VarArg(self.elemKeyBIdent())),
                    self.elemPairTicks()))),
            new LetE(false, false, List.of(acc1Bind), loopCall))
        : new LetE(false, false, List.of(acc1Bind), loopCall);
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
    final List<String> pathBinders = new ArrayList<>();
    boolean failed;
    CaseE selfCase;
    String valKey;

    Descent(String fKey, String leftKey, String rightKey, String pairKey) {
      this.fKey = fKey;
      this.leftKey = leftKey;
      this.rightKey = rightKey;
      this.pairKey = pairKey;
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
      if (countUses(c.scrut(), d.fKey) > 0) {
        d.failed = true;
        return;
      }
      Alt pathAlt = null;
      for (Alt alt : c.alts()) {
        if (countUses(alt.rhs(), d.fKey) > 0) {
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
      for (Binder b : pathAlt.binders()) {
        d.pathBinders.add(b.id().key());
      }
      detectOuterUnpack(c, pathAlt, d);
      descend(pathAlt.rhs(), d);
      return;
    }
    if (node instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (countUsesRhs(b.rhs(), d.fKey) > 0) {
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
        if (left != null || a.binders().size() != 1) {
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
    if (!(left.rhs() instanceof App la) || !la.args().isEmpty()
        || !la.fun().key().equals(c.binder().id().key())) {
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
    if (countUses(p.rhs(), d.fKey) == 0) {
      return;
    }
    // The tuple case and its binders are recorded by the generic descent
    // when it visits them next; adding them here would double-count and
    // make the single-definition gate below unsatisfiable.
    d.valKey = p.binders().get(0).id().key();
  }

  /**
   * Strict recursion-case match: {@code Either} scrutinee, {@code Left}
   * propagates the case binder, {@code Right} unpacks one {@code Tuple2}
   * and builds exactly {@code (:) val more} / {@code (,) cell r3} /
   * {@code Right} through two single-use {@code ConRhs} lets.
   */
  private record SelfCase(List<Arg> xArgs, String elemKey, Ident elemIdent,
      String moreKey, String r3Key, String consCellKey, String pairCellKey,
      String leftBinderKey, String r2Key, String caseBinderKey,
      List<String> internalBinders, String consCcs, List<String> consTicks,
      String elemPairCellKey, Ident elemKeyAIdent, Ident elemKeyBIdent,
      String elemPairCcs, List<String> elemPairTicks) {
    /** True for the pair-built-element ({@code restOfObject}) variant. */
    boolean pairElem() {
      return elemPairCellKey != null;
    }
  }

  private static SelfCase matchSelfCase(CaseE sc, Closure cl, String fKey,
      Ident leftIdent, Ident rightIdent, Ident pairIdent, Ident consIdent,
      String valKey) {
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
        if (left != null || a.binders().size() != 1) {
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
    if (!(left.rhs() instanceof App la) || !la.args().isEmpty()
        || !la.fun().key().equals(wKey)) {
      return null;
    }
    String lKey = left.binders().get(0).id().key();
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
    List<Bind> chain = new ArrayList<>();
    Expr cur = p.rhs();
    while (cur instanceof LetE l) {
      if (l.rec()) {
        return null;
      }
      chain.addAll(l.binds());
      cur = l.body();
    }
    if (!(cur instanceof ConE ce) || !ce.con().key().equals(rightIdent.key())
        || ce.args().size() != 1 || !(ce.args().get(0) instanceof VarArg pv)) {
      return null;
    }
    if (chain.size() != 2 && chain.size() != 3) {
      return null;
    }
    Bind consBind = null;
    Bind pairBind = null;
    Bind elemPairBind = null;
    for (Bind bnd : chain) {
      if (!(bnd.rhs() instanceof ConRhs)) {
        return null;
      }
      ConRhs cr = (ConRhs) bnd.rhs();
      if (cr.con().key().equals(consIdent.key()) && cr.args().size() == 2) {
        if (consBind != null) {
          return null;
        }
        consBind = bnd;
      } else if (cr.con().key().equals(pairIdent.key()) && cr.args().size() == 2) {
        if (chain.size() == 2) {
          if (pairBind != null) {
            return null;
          }
          pairBind = bnd;
        } else if (pairBind == null) {
          pairBind = bnd;
        } else if (elemPairBind == null) {
          elemPairBind = bnd;
        } else {
          return null;
        }
      } else {
        return null;
      }
    }
    if (consBind == null || pairBind == null
        || (chain.size() == 3) != (elemPairBind != null)) {
      return null;
    }
    if (elemPairBind != null) {
      boolean firstIsOuter =
          pairBind.binder().id().key().equals(pv.id().key());
      boolean secondIsOuter =
          elemPairBind.binder().id().key().equals(pv.id().key());
      if (firstIsOuter == secondIsOuter) {
        return null;
      }
      if (secondIsOuter) {
        Bind swap = pairBind;
        pairBind = elemPairBind;
        elemPairBind = swap;
      }
    }
    ConRhs consCr = (ConRhs) consBind.rhs();
    ConRhs pairCr = (ConRhs) pairBind.rhs();
    if (!(consCr.args().get(1) instanceof VarArg mv)
        || !mv.id().key().equals(moreKey)) {
      return null;
    }
    String elemPairCellKey = null;
    Ident elemKeyAIdent = null;
    Ident elemKeyBIdent = null;
    String elemPairCcs = null;
    List<String> elemPairTicks = null;
    String classicElemKey = null;
    Ident classicElemIdent = null;
    if (elemPairBind == null) {
      if (!(consCr.args().get(0) instanceof VarArg ev)) {
        return null;
      }
      if (!ev.id().key().equals(valKey)) {
        return null;
      }
      classicElemKey = ev.id().key();
      classicElemIdent = ev.id();
    } else {
      if (!(consCr.args().get(0) instanceof VarArg ceHead)
          || !ceHead.id().key().equals(elemPairBind.binder().id().key())) {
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
    if (!(pairCr.args().get(0) instanceof VarArg cv)
        || !(pairCr.args().get(1) instanceof VarArg rv)
        || !cv.id().key().equals(consBind.binder().id().key())
        || !rv.id().key().equals(r3Key)) {
      return null;
    }
    if (!pv.id().key().equals(pairBind.binder().id().key())) {
      return null;
    }
    List<String> internal = new ArrayList<>();
    internal.add(wKey);
    internal.add(lKey);
    internal.add(r2Key);
    internal.add(moreKey);
    internal.add(r3Key);
    internal.add(t.binder().id().key());
    for (Bind bnd : chain) {
      internal.add(bnd.binder().id().key());
    }
    if (elemPairBind == null) {
      return new SelfCase(List.copyOf(s.args()), classicElemKey, classicElemIdent, moreKey,
          r3Key, consBind.binder().id().key(), pairBind.binder().id().key(), lKey, r2Key,
          wKey, internal, consCr.ccs(), consCr.ticks(), null, null, null, null, null);
    }
    return new SelfCase(List.copyOf(s.args()), elemPairCellKey, null, moreKey, r3Key,
        consBind.binder().id().key(), pairBind.binder().id().key(), lKey, r2Key, wKey,
        internal, consCr.ccs(), consCr.ticks(), elemPairCellKey, elemKeyAIdent,
        elemKeyBIdent, elemPairCcs, elemPairTicks);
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
        || ce.args().size() != 1 || !(ce.args().get(0) instanceof VarArg pv)) {
      return null;
    }
    Bind pairBind = null;
    for (Bind bnd : chain) {
      if (bnd.rhs() instanceof ConRhs cr && cr.con().key().equals(pairIdent.key())
          && cr.args().size() == 2 && cr.args().get(0) instanceof VarArg nv
          && nilKeys.contains(nv.id().key()) && cr.args().get(1) instanceof VarArg
          && bnd.binder().id().key().equals(pv.id().key())) {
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

  /** Collect every binder key in a closure body (for fresh-ident avoidance). */
  private static void collectTakenBinders(Expr e, Set<String> taken) {
    if (e instanceof CaseE c) {
      taken.add(c.binder().id().key());
      collectTakenBinders(c.scrut(), taken);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          taken.add(b.id().key());
        }
        collectTakenBinders(a.rhs(), taken);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            taken.add(a.id().key());
          }
          collectTakenBinders(cl.body(), taken);
        }
      }
      collectTakenBinders(l.body(), taken);
      return;
    }
    if (e instanceof TickE t) {
      collectTakenBinders(t.body(), taken);
    }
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
