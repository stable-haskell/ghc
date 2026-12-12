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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Wave 29W pass ({@code "known-hof-specialize"}): specialize higher-order
 * top-level functions at known top-level function arguments.
 *
 * <p>A higher-order function ({@code HOF}) is a top-level single-binding
 * {@code reentrant} closure with a non-empty argument list. A call site
 * {@code App(h, args)} is specializable when it is saturated and at least
 * one argument position carries a {@code VarArg} naming another top-level
 * single-binding {@code reentrant} closure with a non-empty argument list
 * (a known function value; externals never qualify because applied
 * foreign imports lower through {@code OpE}, not {@code App}).
 *
 * <p>Rewrite (all fail-closed): for each distinct {@code (hof, pos->fun)}
 * mapping in document order, up to {@link #MAX_CLONES_PER_HOF} clones per
 * HOF and {@link #MAX_TOTAL_CLONES} clones per document, a fresh
 * top-level non-recursive binding {@code h$hofspecN} is synthesized whose
 * body is the HOF body with the known functions substituted for the
 * specialized formals ({@link Substitution}, which repairs nested
 * {@code free} lists and refuses on capture). Specialized formals are
 * dropped from the clone's argument list, so the clone keeps at least one
 * argument (a fully-applied clone would be a thunk, which top-level
 * admission refuses). Call sites carrying that exact mapping are rewritten
 * to saturated calls of the clone. Sites beyond the clone budget keep the
 * generic call. The generic HOF is never modified or removed.
 *
 * <p>Small wrappers are beta-reduced inside each fresh clone body: an
 * {@code App(g, actuals)} where {@code g} is a top-level single-binding
 * non-recursive {@code reentrant} closure with at most
 * {@link #MAX_WRAPPER_NODES} body nodes, no self-reference, and only
 * non-local free variables inlines {@code g}'s body with formals bound to
 * the actuals (again via {@link Substitution}, fail-closed). Actuals are
 * always {@code Arg}s (variables or literals), so no work duplicates.
 * Before substitution every bound local {@code Binder} inside the wrapper
 * body (including its formals) is alpha-renamed to a fresh
 * {@code hof_inl_} identity: frontend local names reset per top-level
 * function, so inlining without renaming would let wrapper binders
 * clobber same-keyed clone locals that share one JVM local slot in
 * {@code Codegen}. This exposes the wrapped operation (for example a
 * foreign-import worker closure applied by a looping combinator such as
 * the {@code ffi-downcall-upcall} {@code downcalls} loop) directly to the
 * downstream pipeline and {@code lambda-lift}.
 *
 * <p>Clone recursion is tracked exactly: after every rewrite round each
 * single-binding group whose body references its own binder is repaired to
 * {@code rec = true} (with its {@code TopFun} marked non-single), so a
 * self-recursive clone is never mistaken for a non-recursive wrapper or
 * lifted as one.
 *
 * <p>Capture lists are recomputed exactly after every round that rewrote
 * something (or landed clones the previous round): a {@code Lam}/{@code Pap}
 * call-site rewrite swaps the specialized function argument for the carried
 * variables, so any local closure enclosing the rewritten call may reference
 * newly captured locals (carried variables, including a mutually-recursive
 * sibling of the specialized lambda) while its recorded {@code free} list
 * still names the old argument. Every nested {@code free} list is therefore
 * reset to exactly the referenced outer locals (order-preserving and
 * idempotent, so unaffected documents stay byte-identical); a missing entry
 * would otherwise fail verification and miscompile the closure layout, a
 * stale entry would pointlessly retain a dead variable and its wrapper
 * allocation. Rounds with no rewrite and no newly landed clones skip the
 * sweep, so a refused (or absent) specialization returns the document
 * unchanged.
 *
 * <p>Benchmark-specific names, labels, or modules never select a rewrite:
 * selection is purely structural over binding shape, saturation, and node budgets,
 * and every constructed binder reuses the HOF's own binder objects with
 * a fresh top-level identity under the enclosing unit/module.
 *
 * <p>See Note [Local function specialization]: besides top-level function
 * arguments, a saturated call also specializes at a function-typed
 * argument naming a locally-defined function value (a {@code reentrant}
 * closure with formals bound in a dominating {@code let}, e.g. a partial
 * application floated to a single-argument worker). The clone drops the
 * formal, gains the lambda's local free variables as extra formals, and
 * beta-reduces every free call of the formal with the lambda body. Value
 * uses of the formal, arity mismatches, recursive lambdas, shadowed
 * formals, and {@code no-escape} region-local closure captures all fail
 * closed (evaluated data flows freely).
 *
 * <p>See Note [Staged PAP specialization]: besides locally-defined
 * function values, a saturated call also specializes at a function-typed
 * argument naming a staged partial application: a local zero-argument
 * closure whose body is an undersaturated application of a known
 * top-level function (e.g. {@code let p = F a b in hof p x} with ternary
 * {@code F}). The clone drops the formal, gains the PAP argument's local
 * free variables as extra formals, and completes every free call of the
 * formal to a saturated direct call of {@code F}. The intermediate
 * {@code Pap} allocation and the generic apply disappear from the
 * specialized path; saturated, oversaturated, or dead-end callees, value
 * uses of the formal, arity mismatches, recursive PAPs, shadowed carried
 * variables, and {@code no-escape} captures all fail closed.
 *
 * <p>See Note [Box actual specialization]: besides function-valued
 * arguments, a saturated call also specializes at a kept argument
 * naming a locally-built constructor box (e.g. {@code let t = C w in
 * hof t} with unboxed field {@code w}). The clone drops the formal,
 * gains the box fields as extra formals (unboxed where the definition
 * site proves it), and completes every free use of the formal with the
 * known constructor: {@code case} scrutinees fold to the matching arm
 * and a bare force rebuilds the already-evaluated box. The box
 * allocation disappears from the specialized path whenever every use
 * folds. Cyclic boxes, shadowed fields, {@code no-escape} captures,
 * uses under nested closures, missing alternatives, and representation
 * mismatches all fail closed.
 *
 * <p>See Note [Dead constructor-box pruning]: after box completion the
 * staging box is usually dead (the rewritten call site passes the fields
 * directly), and the same holds for any lambda staging consumed at every
 * use site. The dead-bind sweep below drops those unreferenced staging
 * bindings so the allocation disappears from the specialized path.
 *
 * <p>See Note [Carried-kept coincidence]: a carried variable naming a
 * kept formal refuses the clone, and every self-call retarget checks
 * its argument count against the clone layout, so no arity-wrong call
 * is ever synthesized.
 *
 * <p>See Note [Self-recursive HOF specialization]: saturated self-calls
 * carrying the same mapping thread directly to the fresh clone, so
 * recursive accumulator loops specialize instead of vetoing on the
 * threaded function parameter. See Note [Recursive group HOF indexing]
 * (multi-bind rec groups) and See Note [Strict clone FV closedness].
 *
 * <p>See Note [Clone-body dead-bind pruning]: staging bindings orphaned
 * inside the finished clone body itself are pruned bottom-up with the
 * same rule, so case-unboxed accumulators stop allocating per iteration.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the census sets and the clone/self-call
 * scratch lists/maps are pre-sized from their known bounds, the sweep
 * and walker lists are lazy prefix-copies, and the per-site callee key
 * is hoisted across the self-call gates. Every rewrite decision is
 * unchanged.
 *
 * <p>Note [Tiered specialization budgets w296]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Budget tiers keyed only on body size: small HOF bodies (at most
 * {@link #SMALL_HOF_BODY_NODES} nodes) may mint
 * {@link #MAX_CLONES_PER_SMALL_HOF} clones where large bodies stop at
 * {@link #MAX_CLONES_PER_HOF}, the per-document cap rises to
 * {@link #MAX_TOTAL_CLONES}, and the HOF/lambda body ceilings, the
 * clone-body wrapper budget, and the lambda call-site budget widen to
 * the sizes downstream passes already admit. Tiers select only how
 * many already-sound mappings mint; clone construction, substitution,
 * capture repair, and the mint-time allocation audit are untouched, so
 * {@code JstgVerify} capture safety is preserved by construction and
 * any over-tier mapping keeps the generic call fail-closed.
 */
public final class KnownHofSpecializePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "known-hof-specialize";

  /**
   * Maximum distinct clones synthesized for one large HOF (task
   * contract). Small HOF bodies earn the higher tier below: a clone of a
   * 20-node body costs a twentieth of a 500-node clone, so a flat cap
   * starves exactly the cheap, hot combinators that specialize best.
   * See Note [Tiered specialization budgets w296].
   */
  static final int MAX_CLONES_PER_HOF = 6;

  /** Maximum distinct clones for a small HOF body (see {@link #cloneCapFor}). */
  static final int MAX_CLONES_PER_SMALL_HOF = 8;

  /** Body-node ceiling of the small-HOF clone tier. */
  static final int SMALL_HOF_BODY_NODES = 150;

  /** Maximum clones synthesized per document (code-size guard). */
  static final int MAX_TOTAL_CLONES = 96;

  /** Maximum HOF body size (AST nodes) eligible for cloning. */
  static final int MAX_HOF_BODY_NODES = 640;

  /**
   * Maximum wrapper body size (AST nodes) eligible for beta-reduction
   * inside a clone. Aligns with the multi-step cascades
   * {@code SmallWrapperInlinePass} admits at top level; the per-clone
   * beta-step guard below still bounds total expansion.
   */
  static final int MAX_WRAPPER_NODES = 32;

  /** Beta-reduction steps per clone body (termination guard). */
  static final int MAX_BETA_STEPS = 64;

  /** Fixpoint rounds over the document (termination guard). */
  static final int MAX_ROUNDS = 3;

  /**
   * Maximum free call sites of one specialized formal beta-reduced per
   * clone (code-size guard; further sites keep the generic call).
   */
  static final int MAX_LAM_CALL_SITES = 12;

  /**
   * Maximum body nodes of a local lambda eligible for specialization
   * (same budget as HOF bodies).
   */
  static final int MAX_LAM_BODY_NODES = 640;

  /** Update flag of an eligible function value or HOF (never a thunk alias). */
  private static final String UPDATE_REENTRANT = "reentrant";

  /** Update flag that never qualifies as a specialization argument. */
  private static final String UPDATE_JUMPED_TO = "jumped-to";

  /** Update flag of a heap thunk sibling (bound before fun values). */
  private static final String UPDATE_UPDATABLE = "updatable";

  /** Update flag of a single-entry thunk sibling (bound before fun values). */
  private static final String UPDATE_SINGLE_ENTRY = "single-entry";

  /**
   * True for a zero-argument closure Codegen allocates as a heap thunk
   * (updatable or single-entry): only these nullary siblings ever receive
   * a local slot at a let point (See Note [Clone satellite allocation
   * scope]).
   */
  private static boolean isThunkShape(Closure c) {
    return c.args().isEmpty()
        && (UPDATE_UPDATABLE.equals(c.update()) || UPDATE_SINGLE_ENTRY.equals(c.update()));
  }

  /** Rule name for the nested capture-list repair sweep. */
  private static final String CAPTURE_REPAIR = "capture-repair";

  /**
   * Cold rewrite-accounting path for capture repair (kept out of the hot
   * recapture body so the fast path stays within the C2 inline budget).
   */
  private static void noteCaptureRepair(OptCtx ctx) {
    ctx.recordMatch(NAME, CAPTURE_REPAIR);
    ctx.recordRewrite(NAME, CAPTURE_REPAIR);
  }

  /** One eligible top-level function binding. */
  private record TopFun(Bind bind, Closure closure, boolean singleNonRec) {}

  /*
   * Note [Local function specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A higher-order call {@code App(hof, args)} is specializable not only
   * when a function-typed argument names a top-level function, but also
   * when it names a locally-defined function value: a {@code reentrant}
   * non-dead-end closure with a non-empty formal list, bound by a
   * {@code let} dominating the call site, whose body does not reference
   * its own binder (non-recursive). The clone drops the specialized
   * formal, gains one formal per local free variable of the lambda (top
   * level and external free variables need no formals), and every free
   * call {@code App(g, rest)} of the formal becomes the beta-reduced
   * lambda body with formals bound to {@code rest}. Call sites pass the
   * lambda's free variables alongside the kept arguments, so no dynamic
   * closure allocation or generic apply remains on the specialized path.
   * The lambda binding itself usually dies and is pruned by the same
   * dead-bind rule below. Soundness guards (all fail closed, generic call
   * kept): the lambda must be non-recursive; every free occurrence of the
   * formal must be a saturated call (value uses veto); lambda bodies must
   * not reference dropped formals; added formal keys must be distinct from
   * kept formal keys and unbound anywhere in the HOF body (no capture);
   * added formals must have enclosing binders (for representations) and
   * must never be {@code no-escape} captures (they move to top level);
   * beta substitution itself is capture-avoiding and refuses on capture.
   *
   * <p>
   * Note [Staged PAP specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A higher-order call {@code App(hof, args)} also specializes when a
   * function-typed argument names a staged partial application: a local
   * zero-argument closure (any pure-allocation update: {@code reentrant},
   * {@code updatable}, or {@code single-entry}; never {@code jumped-to},
   * which cannot be referenced as a value) whose body is an
   * undersaturated application {@code App(F, pargs)} of a known top-level
   * function {@code F} with {@code pargs.size() < arity(F)}. Entering the
   * thunk only allocates the intermediate {@code Pap} (atomic
   * variable/literal arguments evaluate nothing), so completing the
   * saturation is unobservable: every free call {@code App(g, rest)} of
   * the formal with {@code rest.size() == arity(F) - pargs.size()} becomes
   * the saturated direct call {@code App(F, carried ++ rest)}, where
   * {@code carried} are the clone's carried formals for the PAP
   * argument's local free variables (top-level and external argument
   * variables need no formals and are referenced directly, exactly as for
   * lambdas). Call sites pass the carried variables alongside the kept
   * arguments, so no intermediate {@code Pap} closure allocation or
   * generic apply remains on the specialized path. The staging {@code let}
   * usually dies and is pruned by the same dead-bind rule below.
   * Soundness guards (all fail closed, generic call kept): the inner
   * application must be strictly undersaturated (saturated and
   * oversaturated callees refuse: the former is a value, not a function,
   * and the latter needs the emission-time fusion contract); the callee
   * must be a known same-document top-level function and must not be
   * dead-end (dead code is never specialized); the PAP must not reference
   * itself; PAP arguments must not reference dropped or kept formals
   * (they would resolve to the wrong variable after insertion); added
   * formal keys must be distinct from kept formal keys and unbound
   * anywhere in the HOF body (no capture); added formals must have
   * enclosing binders (for representations) and must never be
   * {@code no-escape} captures (they move to top level); and the per-site
   * shadow check must hold (See Note [Local function specialization]).
   * The shared call-site budget ({@link #MAX_LAM_CALL_SITES}) and clone
   * budgets apply unchanged: one synthesized {@code App} node per site
   * costs the same as one beta-reduced lambda call.
   */

  /*
   * Note [Box actual specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A higher-order call {@code App(hof, args)} also specializes when a
   * kept argument position names a locally-built constructor box: a
   * non-recursive {@code let}-bound {@link ConRhs} right-hand side whose
   * fields are all variables or literals. The clone drops the formal,
   * gains one formal per local field (top-level and external fields are
   * referenced directly and gain none), and every free use of the formal
   * is completed with the known constructor: a {@code case} scrutinee
   * folds to the matching data alternative (or the binder-free default
   * arm) with representation-checked field substitution, and a nullary
   * {@code App} of the formal (a strict force of an already-evaluated
   * box) rebuilds it. Call sites pass the carried fields alongside the
   * kept arguments, so no box allocation remains on the specialized
   * path whenever every use folds. The same mapping may mix box
   * positions with known, lambda, and staged-PAP positions; when box
   * completion fails the site retries without its box positions, so a
   * surviving lambda or PAP specialization is never lost.
   * Soundness guards (all fail closed, generic call kept): the box must
   * not reference itself; fields must not reference dropped formals
   * (they would be unbound in the clone); carried keys must be unbound
   * in the HOF body (no capture); fields need definition-site binders
   * carrying representations; shadowing of the box, carried, or
   * directly-referenced keys fails the per-site shadow check; value
   * uses outside case scrutinees and nullary forces veto the rewrite,
   * as do uses under nested closures (which could re-execute the
   * allocation), missing alternatives, case-binder uses in folded arms,
   * and binder representation mismatches. A constructor box is already
   * in weak-head normal form, so completing its uses neither forces
   * evaluation earlier nor duplicates work beyond the bounded rebuilt
   * forces (at most two, each firing at most as often as the removed
   * box construction in straight-line code).
   * The shared use-site budget ({@link #MAX_LAM_CALL_SITES}) and clone
   * budgets apply unchanged.
   */

  /*
   * Note [Carried-kept coincidence]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A carried variable (a lambda free variable, a staged-PAP argument,
   * or a constructor-box field) that names a kept HOF formal can never
   * share the clone's formal layout, so the clone is refused. The
   * layout deduplicates by binder identity: when the carried binder
   * and the kept formal are the same object the formal is listed once,
   * but every rewritten call site still passes one actual per role --
   * the carried value for the specialized position plus the kept actual
   * for the kept position -- so the call carries one argument too many
   * for the clone (a recursive accumulator loop threads its
   * specialized formal through the self call while the staging box
   * is built from the kept integer accumulator: the retarget would
   * pass four arguments to a three-formal clone and trip the batch
   * driver admission check). Symmetrically, when the kept formal is
   * listed first the single shared formal would receive the kept
   * actual while the completed box still needs the definition-site
   * value, silently computing the wrong result. Both orders already
   * fail closed when the two binders merely share a key but are
   * distinct objects; the identical-object case now fails closed the
   * same way via the kept-key set ({@link #cloneShape},
   * {@link #carryVars}). Every self-call retarget ({@link #selfCall})
   * additionally checks its argument count against the clone layout
   * and fails the clone on any drift, so no arity-wrong call is ever
   * synthesized. The guard is purely structural over binder keys and
   * never names a workload, module, or symbol.
   */

  /*
   * Note [Dead constructor-box pruning]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A completed box position leaves its staging box dead: the rewritten
   * call site passes the carried fields directly, so the staging
   * {@code let}-bound {@link ConRhs} is unreferenced (and likewise for a
   * lambda staging consumed by specialization at every use site). The
   * dead-bind sweep ({@link #dropDeadBinds}) drops those unreferenced
   * staging bindings from a rebuilt non-recursive {@code let}, so the
   * allocation disappears from the specialized path instead of executing
   * once per iteration with no reader. A constructor right-hand side
   * with variable-or-literal fields performs no evaluation (the
   * {@link Jstg.Arg} sum type admits only variables and literals, and
   * naming a variable never forces it), so dropping an unreferenced box
   * removes only its allocation: the same allocation-only argument that
   * makes staging-soundness hold for staged PAPs and boxes
   * (See Note [Staged PAP specialization], Note [Box actual
   * specialization]). Soundness guards (all fail closed, binding kept):
   * ticked boxes are kept (dropping them would lose profiling samples,
   * exactly like ticked closures); recursive lets are never swept (a
   * group member may be referenced through the group); and a box
   * mentioned by the body or by any sibling right-hand side is kept
   * (sibling constructors name their field variables directly, and
   * sibling closures name them through bodies and capture lists, so a
   * stale capture entry pins the box exactly like a live one until the
   * capture repair recomputes it). Stale {@code free} entries naming a
   * dropped box are scrubbed so {@link JstgVerify} stays exact.
   */

  /**
   * One eligible local function value visible at a call site, with the
   * definition-site binders of its local free variables snapshotted (for
   * the representations of synthesized clone formals). The snapshot also
   * detects shadowing at use sites: a use under a different binder for the
   * same key fails closed.
   */
  private record LamDef(Bind bind, Closure closure, Map<String, Binder> freeBinders) {}

  /**
   * One staged partial application usable as a specialization argument,
   * with the definition-site binders of its local argument variables
   * snapshotted (for the representations of synthesized clone formals).
   * The snapshot also detects shadowing at use sites: a use under a
   * different binder for the same key fails closed. Structural record
   * equality shares one clone across call sites with the same callee and
   * the same argument keys (call-by-value actuals make sharing sound).
   * See Note [Staged PAP specialization].
   */
  private record PapDef(Bind bind, String funKey, List<Arg> partialArgs,
      Map<String, Binder> carriedBinders) {}

  /**
   * One constructor-allocated box usable as a specialization argument,
   * with the definition-site binders of its local field variables
   * snapshotted (for the representations of synthesized clone formals).
   * Non-local (top-level or external) fields need no formals and are
   * referenced directly by the clone, exactly as for lambdas. The
   * snapshot also detects shadowing at use sites: a use under a
   * different binder for the box or any carried field key fails closed.
   * Structural record equality shares one clone across call sites with
   * the same constructor and the same field keys. See Note [Box actual
   * specialization].
   */
  private record BoxDef(Bind bind, Ident con, List<Arg> fieldArgs,
      Map<String, Binder> carriedBinders, Set<String> directKeys) {}

  /**
   * Lexical scope threaded through the traversal: locally-defined
   * function values and staged partial applications usable as
   * specialization arguments, plus the innermost enclosing binder for
   * every visible local key (for the representations of synthesized clone
   * formals).
   */
  private static final class Scope {
    final Map<String, LamDef> lams = new LinkedHashMap<>();
    final Map<String, PapDef> paps = new LinkedHashMap<>();
    final Map<String, BoxDef> boxes = new LinkedHashMap<>();
    final Map<String, Binder> binders = new LinkedHashMap<>();

    Scope() {}

    Scope(Scope parent) {
      lams.putAll(parent.lams);
      paps.putAll(parent.paps);
      boxes.putAll(parent.boxes);
      binders.putAll(parent.binders);
    }
  }

  private int cloneSeq;
  private int inlSeq;
  private String unit;
  private String module;
  private Set<String> taken;
  private Set<String> noEscapeKeys;
  private Set<String> extKeys;
  private final Map<String, TopFun> tops = new LinkedHashMap<>();
  private final Map<String, Integer> clonesPerHof = new HashMap<>();
  /** Memoized HOF body-node counts for {@link #cloneCapFor} (one walk per HOF). */
  private final Map<String, Integer> hofBodyNodes = new HashMap<>();
  private final Map<String, String> cloneForMapping = new LinkedHashMap<>();
  private final Set<String> mintedClones = new LinkedHashSet<>();
  private int totalClones;

  /**
   * Per-HOF clone cap under Note [Tiered specialization budgets w296]:
   * bodies at or under {@link #SMALL_HOF_BODY_NODES} may mint up to
   * {@link #MAX_CLONES_PER_SMALL_HOF} clones (each clone is cheap);
   * larger bodies keep {@link #MAX_CLONES_PER_HOF}. The body-node count
   * is walked once per HOF key and memoized for the round fixpoint.
   * Purely a budget tier: every capture, arity, and FV-closedness gate
   * downstream of this check is unchanged, so a refused clone and an
   * admitted clone differ only in which mapping mint order reaches.
   */
  private int cloneCapFor(TopFun hof) {
    String key = hof.bind().binder().id().key();
    Integer cached = hofBodyNodes.get(key);
    int nodes = cached == null ? countNodes(hof.closure().body()) : cached;
    if (cached == null) {
      hofBodyNodes.put(key, nodes);
    }
    return nodes <= SMALL_HOF_BODY_NODES ? MAX_CLONES_PER_SMALL_HOF : MAX_CLONES_PER_HOF;
  }

  /** Lambda-free clone-count bump (avoids a per-clone {@code Integer::sum} capture). */
  private void bumpCloneCount(Bind hofBind) {
    String key = hofBind.binder().id().key();
    clonesPerHof.put(key, clonesPerHof.getOrDefault(key, 0) + 1);
  }

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (JstgOpt.exceedsModuleSpecBudget(doc)) {
      return doc;
    }
    cloneSeq = 0;
    inlSeq = 0;
    totalClones = 0;
    tops.clear();
    clonesPerHof.clear();
    hofBodyNodes.clear();
    cloneForMapping.clear();
    mintedClones.clear();
    unit = doc.unit();
    module = doc.module();
    indexTops(doc);
    noEscapeKeys = collectNoEscapeKeys(doc);
    extKeys = doc.externals() == null ? Set.of() : Set.copyOf(doc.externals().keySet());
    List<Item> items = new ArrayList<>(doc.bindings());
    boolean changed = false;
    boolean appendedLastRound = false;
    for (int round = 0; round < MAX_ROUNDS; round++) {
      List<BindGroup> pending = new ArrayList<>();
      List<Item> next = rewriteItems(ctx, items, pending, new Scope());
      List<Item> fixed = fixSelfRecursion(next);
      if (fixed != next) {
        next = fixed;
        changed = true;
      }
      // Repair capture lists only when this round rewrote something or the
      // previous round landed clones: a refused (or absent) specialization
      // leaves the document byte-identical, while every rewrite and every
      // appended clone is still swept exactly once (clones land after the
      // sweep, so the round after an append always re-sweeps).
      if (next != items || appendedLastRound) {
        List<Item> recaptured = repairLocalCapture(ctx, next);
        if (recaptured != next) {
          next = recaptured;
          changed = true;
        }
      }
      if (pending.isEmpty()) {
        if (next != items) {
          items = next;
          changed = true;
        }
        break;
      }
      items = next;
      for (BindGroup g : pending) {
        items.add(g);
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            tops.put(b.binder().id().key(), new TopFun(b, c, true));
          }
          taken.add(b.binder().id().key());
        }
      }
      appendedLastRound = true;
      changed = true;
    }
    if (appendedLastRound && changed) {
      // Clones appended by the final executed round land after that
      // round's sweep, so without this the MAX_ROUNDS exit leaves them
      // unswept: stale free entries survive into LambdaLift/Codegen,
      // which then fail closed on the uncaptured function value (for
      // example the Read.skip worker of codeGen/should_run T10245).
      // The sweep is exact and identity-stable, so documents that need
      // no repair stay byte-identical.
      List<Item> recaptured = repairLocalCapture(ctx, items);
      if (recaptured != items) {
        items = recaptured;
      }
    }
    // Later rounds and capture repair may have rewritten inside minted
    // clones; re-audit every clone against the final body (See Note
    // [Post-repair known-set fixpoint]) and fail closed on the whole
    // pass when any clone would now refuse at Codegen allocation.
    boolean clonesSound = mintedClones.isEmpty() || allClonesAuditOk(items);
    unit = null;
    module = null;
    taken = null;
    noEscapeKeys = null;
    extKeys = null;
    tops.clear();
    mintedClones.clear();
    if (!changed || !clonesSound) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** Index top-level single-binding closure bindings plus reserved keys. */
  private void indexTops(Doc doc) {
    // Pre-sized from the top-level binding/external counts (see Note [B3
    // Opt Pass Throughput]).
    int approx = doc.bindings().size()
        + (doc.externals() == null ? 0 : doc.externals().size());
    taken = new HashSet<>((approx * 2) + 1);
    if (doc.externals() != null) {
      taken.addAll(doc.externals().keySet());
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        // Note [Recursive group HOF indexing]: every function bind is
        // indexed from any group (single or multi-bind, rec or not), so a
        // recursive tree/list HOF sharing a rec group with its worker is
        // specializable exactly like a lone binder. Only the wrapper-inline
        // gate consumes singleNonRec (single-bind non-rec groups only).
        boolean singleNonRec = g.binds().size() == 1 && !g.rec();
        for (Bind b : g.binds()) {
          taken.add(b.binder().id().key());
          if (b.rhs() instanceof Closure c && isFunction(c)) {
            tops.put(b.binder().id().key(), new TopFun(b, c, singleNonRec));
          }
        }
      }
    }
  }

  /** A function value: reentrant closure with at least one argument. */
  private static boolean isFunction(Closure c) {
    return UPDATE_REENTRANT.equals(c.update()) && !c.args().isEmpty();
  }

  /**
   * Collect every closure binder key bound under a {@code noEscape}
   * {@code LetE} anywhere in the document. Clone formals move to top
   * level, so carrying such a region-local closure value outward could
   * break the join-point region contract (stack-allocated or jumped-to
   * entry); callers veto those keys (See Note [Local function
   * specialization]). Constructor and case-bound data flow freely: passing
   * an evaluated value to a call that executes inside the region is
   * unobservable.
   */
  private static Set<String> collectNoEscapeKeys(Doc doc) {
    // Pre-sized from the top-level binding count (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> out = new HashSet<>((doc.bindings().size() * 2) + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          collectNoEscapeRhs(b, out);
        }
      }
    }
    return out;
  }

  private static void collectNoEscapeRhs(Bind b, Set<String> out) {
    if (b.rhs() instanceof Closure c) {
      collectNoEscapeExpr(c.body(), out);
    }
  }

  private static void collectNoEscapeExpr(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      collectNoEscapeExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectNoEscapeExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      if (l.noEscape()) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure) {
            out.add(b.binder().id().key());
          }
        }
      }
      for (Bind b : l.binds()) {
        collectNoEscapeRhs(b, out);
      }
      collectNoEscapeExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectNoEscapeExpr(t.body(), out);
    }
  }

  /**
   * Eligible local function value for {@code bind} in {@code scope}, or
   * null: a {@code reentrant} non-dead-end closure with formals whose body
   * does not reference its own binder (non-recursive, so beta-reduction
   * terminates without unrolling), with every local free variable resolved
   * to a definition-site binder carrying representations.
   */
  private static LamDef lamDefOf(Bind bind, Scope scope) {
    if (!(bind.rhs() instanceof Closure c) || !isFunction(c) || c.deadEnd()) {
      return null;
    }
    String selfKey = bind.binder().id().key();
    if (PeepholeLicmPass.occursFree(c.body(), selfKey, new HashSet<>())) {
      return null;
    }
    // Derive local free variables directly from c.body() rather than
    // trusting c.free(), which lags behind an in-place rewriteBind inside the
    // same non-recursive let before the round-end repairLocalCapture sweep.
    Map<String, Integer> bound = new HashMap<>((c.args().size() * 2) + 1);
    for (Binder fa : c.args()) {
      scopeAdd(bound, fa.id().key());
    }
    LinkedHashSet<String> used = new LinkedHashSet<>();
    collectUsedKeys(c.body(), bound, used, new LinkedHashMap<>());
    used.remove(selfKey);
    Map<String, Binder> freeBinders = new LinkedHashMap<>();
    for (Ident f : c.free()) {
      if (!f.isLocal() || !used.contains(f.key())) {
        continue;
      }
      Binder fb = scope.binders.get(f.key());
      if (fb == null || fb.reps() == null || fb.reps().isEmpty()) {
        return null;
      }
      freeBinders.put(f.key(), fb);
    }
    for (String key : used) {
      if (freeBinders.containsKey(key)) {
        continue;
      }
      Binder fb = scope.binders.get(key);
      if (fb == null || fb.reps() == null || fb.reps().isEmpty()) {
        return null;
      }
      freeBinders.put(key, fb);
    }
    return new LamDef(bind, c, Map.copyOf(freeBinders));
  }

  /**
   * Eligible staged partial application for {@code bind} in {@code scope},
   * or null: a zero-argument closure (any pure-allocation update, never
   * {@code jumped-to}) whose body is a strictly undersaturated application
   * of a known same-document top-level function that is not dead-end.
   * Every local argument variable resolves to a definition-site binder
   * carrying representations; top-level and external argument variables
   * need no formals. See Note [Staged PAP specialization].
   */
  private PapDef papDefOf(Bind bind, Scope scope) {
    if (!(bind.rhs() instanceof Closure c) || !c.args().isEmpty() || c.deadEnd()) {
      return null;
    }
    if (UPDATE_JUMPED_TO.equals(c.update())) {
      return null;
    }
    if (!(c.body() instanceof App inner)) {
      return null;
    }
    TopFun fun = tops.get(inner.fun().key());
    if (fun == null || !isFunction(fun.closure()) || fun.closure().deadEnd()) {
      return null;
    }
    if (inner.args().size() >= fun.closure().args().size()) {
      return null;
    }
    if (PeepholeLicmPass.occursFree(inner, bind.binder().id().key(), new HashSet<>())) {
      return null;
    }
    Map<String, Binder> carried = new LinkedHashMap<>();
    for (Arg arg : inner.args()) {
      if (arg instanceof VarArg v && v.id().isLocal()) {
        Binder fb = scope.binders.get(v.id().key());
        if (fb == null || fb.reps() == null || fb.reps().isEmpty()) {
          return null;
        }
        carried.putIfAbsent(v.id().key(), fb);
      }
    }
    return new PapDef(bind, inner.fun().key(), List.copyOf(inner.args()), Map.copyOf(carried));
  }

  /**
   * Eligible constructor-allocated box for {@code bind} in {@code scope},
   * or null: a non-recursive {@code let}-bound nullary-argument
   * constructor application (a {@link ConRhs} right-hand side) whose
   * fields are all variables or literals. Every local field variable
   * resolves to a definition-site binder carrying representations;
   * top-level and external field variables need no formals. Cyclic
   * boxes (a field naming the box itself) fail closed, as do missing
   * representations. See Note [Box actual specialization].
   */
  private static BoxDef boxDefOf(Bind bind, Scope scope) {
    if (!(bind.rhs() instanceof ConRhs c)) {
      return null;
    }
    String boxKey = bind.binder().id().key();
    Map<String, Binder> carried = new LinkedHashMap<>();
    Set<String> direct = new LinkedHashSet<>();
    for (Arg arg : c.args()) {
      if (arg instanceof VarArg v) {
        if (v.id().key().equals(boxKey)) {
          return null;
        }
        if (v.id().isLocal()) {
          Binder fb = scope.binders.get(v.id().key());
          if (fb == null || fb.reps() == null || fb.reps().isEmpty()) {
            return null;
          }
          carried.putIfAbsent(v.id().key(), fb);
        } else {
          direct.add(v.id().key());
        }
      } else if (!(arg instanceof LitArg)) {
        return null;
      }
    }
    return new BoxDef(bind, c.con(), List.copyOf(c.args()), Map.copyOf(carried),
        Set.copyOf(direct));
  }

  private List<Item> rewriteItems(OptCtx ctx, List<Item> items, List<BindGroup> pending,
      Scope scope) {
    // Lazy per-group lists: unchanged groups share the input list instead
    // of paying one backing array per visited group (see Note [B3 Opt Pass
    // Throughput]).
    List<Item> out = null;
    for (int ti = 0, tn = items.size(); ti < tn; ti++) {
      Item item = items.get(ti);
      Item use = item;
      if (item instanceof BindGroup g) {
        List<Bind> groupBinds = g.binds();
        List<Bind> binds = null;
        for (int i = 0, n = groupBinds.size(); i < n; i++) {
          Bind nb = rewriteBind(ctx, groupBinds.get(i), pending, scope);
          if (binds != null) {
            binds.add(nb);
          } else if (nb != groupBinds.get(i)) {
            binds = new ArrayList<>(groupBinds.subList(0, i));
            binds.add(nb);
          }
        }
        if (binds != null) {
          use = new BindGroup(g.rec(), List.copyOf(binds));
        }
      }
      if (out != null) {
        out.add(use);
      } else if (use != item) {
        out = new ArrayList<>(items.subList(0, ti));
        out.add(use);
      }
    }
    return out == null ? items : out;
  }

  /**
   * Repair self-recursion flags after a rewrite round. A clone whose body
   * was rewritten to call the clone itself (the recursive HOF's own call
   * sites carry the same known-function mapping) is genuinely recursive:
   * keep it {@code rec = true} and mark its {@code TopFun} non-single so
   * {@link #tryInlineWrapper} never inlines it as a wrapper. Returns the
   * input list unchanged when nothing is self-recursive.
   */
  private List<Item> fixSelfRecursion(List<Item> items) {
    // Lazy output list: unchanged rounds share the input list (see Note
    // [B3 Opt Pass Throughput]).
    List<Item> out = null;
    for (int ti = 0, tn = items.size(); ti < tn; ti++) {
      Item item = items.get(ti);
      Item use = item;
      if (item instanceof BindGroup g && g.binds().size() == 1 && !g.rec()) {
        Bind b = g.binds().get(0);
        if (b.rhs() instanceof Closure c
            && PeepholeLicmPass.occursFree(c.body(), b.binder().id().key(), new HashSet<>())) {
          use = new BindGroup(true, g.binds());
          tops.put(b.binder().id().key(), new TopFun(b, c, false));
        }
      }
      if (out != null) {
        out.add(use);
      } else if (use != item) {
        out = new ArrayList<>(items.subList(0, ti));
        out.add(use);
      }
    }
    return out == null ? items : out;
  }

  /**
   * Recompute every nested {@code free} list in {@code items} exactly.
   *
   * <p>A {@code Lam}/{@code Pap} call-site rewrite replaces the specialized
   * function argument with the lambda's carried variables, so any local
   * closure enclosing the rewritten call can gain newly referenced locals
   * (the carried variables, including a mutually-recursive sibling of the
   * specialized lambda) and lose its only reference to the old argument.
   * The rebuilt ancestors keep their old {@code free} lists, which then
   * disagree with the rewritten bodies: a missing entry fails
   * {@link JstgVerify} (and silently miscompiles the closure layout with
   * lint off), a stale entry pointlessly retains a dead variable.
   *
   * <p>The sweep recomputes each closure's {@code free} as exactly the set
   * of referenced outer locals: entries still referenced keep their order
   * and identity, newly referenced locals are appended in first-use order,
   * and unreferenced entries are dropped. The walk is purely structural
   * (binding shape and saturation only, never names or modules), runs to a
   * fixpoint-free single pass because capture sets compose, and returns
   * the input list unchanged when every list is already exact, so
   * unaffected documents stay byte-identical. The caller ({@link #apply})
   * runs the sweep only after rounds that rewrote something or landed
   * clones, so refused specializations never churn the document.
   */
  private List<Item> repairLocalCapture(OptCtx ctx, List<Item> items) {
    // Lazy per-group lists: unchanged groups share the input list instead
    // of paying one backing array per visited group (see Note [B3 Opt Pass
    // Throughput]).
    List<Item> out = null;
    for (int ti = 0, tn = items.size(); ti < tn; ti++) {
      Item item = items.get(ti);
      Item use = item;
      if (item instanceof BindGroup g) {
        List<Bind> groupBinds = g.binds();
        List<Bind> binds = null;
        for (int i = 0, n = groupBinds.size(); i < n; i++) {
          Bind b = groupBinds.get(i);
          Bind nb = recaptureBind(ctx, b);
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(groupBinds.subList(0, i));
            binds.add(nb);
          }
        }
        if (binds != null) {
          use = new BindGroup(g.rec(), List.copyOf(binds));
        }
      }
      if (out != null) {
        out.add(use);
      } else if (use != item) {
        out = new ArrayList<>(items.subList(0, ti));
        out.add(use);
      }
    }
    return out == null ? items : out;
  }

  /** Recompute one binding's nested capture lists, or return it unchanged. */
  private Bind recaptureBind(OptCtx ctx, Bind b) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Expr body = recaptureExpr(ctx, c.body());
    LinkedHashSet<String> used = new LinkedHashSet<>();
    Map<String, Ident> idents = new LinkedHashMap<>();
    Map<String, Integer> bound = new HashMap<>();
    for (Binder fa : c.args()) {
      scopeAdd(bound, fa.id().key());
      idents.putIfAbsent(fa.id().key(), fa.id());
    }
    collectUsedKeys(body, bound, used, idents);
    List<Ident> free = new ArrayList<>(c.free().size() + used.size());
    Set<String> have = new HashSet<>();
    for (Ident f : c.free()) {
      if (used.contains(f.key())) {
        free.add(f);
        have.add(f.key());
      }
    }
    for (String key : used) {
      if (!have.contains(key)) {
        Ident id = idents.get(key);
        if (id == null || !id.isLocal()) {
          // Fail closed: never invent an identity. Keep the old capture
          // list (a later lint still flags the underlying rewrite exactly
          // as before).
          return body == c.body() ? b
              : new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(), c.args(),
                  body, c.typeReps(), c.deadEnd()));
        }
        free.add(id);
        have.add(key);
      }
    }
    boolean sameFree = free.equals(c.free());
    if (body == c.body() && sameFree) {
      return b;
    }
    if (!sameFree) {
      noteCaptureRepair(ctx);
    }
    return new Bind(b.binder(), new Closure(c.update(), c.ccs(), List.copyOf(free),
        c.args(), body, c.typeReps(), c.deadEnd()));
  }

  /** Repair nested capture lists under {@code e}, returning it unchanged when clean. */
  private Expr recaptureExpr(OptCtx ctx, Expr e) {
    if (e instanceof App || e instanceof ConE || e instanceof OpE || e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = recaptureExpr(ctx, c.scrut());
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = new ArrayList<>(caseAlts.size());
      boolean changed = scrut != c.scrut();
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt a = caseAlts.get(i);
        Expr rhs = recaptureExpr(ctx, a.rhs());
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
    }
    if (e instanceof LetE l) {
      List<Bind> letBinds = l.binds();
      List<Bind> binds = new ArrayList<>(letBinds.size());
      boolean changed = false;
      for (int i = 0, n = letBinds.size(); i < n; i++) {
        Bind b = letBinds.get(i);
        Bind nb = recaptureBind(ctx, b);
        binds.add(nb);
        changed |= nb != b;
      }
      Expr body = recaptureExpr(ctx, l.body());
      changed |= body != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
    }
    if (e instanceof TickE t) {
      Expr body = recaptureExpr(ctx, t.body());
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /** Collect referenced outer-local keys in first-use order, harvesting identities. */
  private static void collectUsedKeys(Expr e, Map<String, Integer> bound,
      LinkedHashSet<String> used, Map<String, Ident> idents) {
    if (e instanceof App a) {
      noteUsed(a.fun(), bound, used, idents);
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id(), bound, used, idents);
        }
      }
      return;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id(), bound, used, idents);
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          noteUsed(v.id(), bound, used, idents);
        }
      }
      return;
    }
    if (e instanceof LitE) {
      return;
    }
    if (e instanceof CaseE c) {
      collectUsedKeys(c.scrut(), bound, used, idents);
      scopeAdd(bound, c.binder().id().key());
      idents.putIfAbsent(c.binder().id().key(), c.binder().id());
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          scopeAdd(bound, bd.id().key());
          idents.putIfAbsent(bd.id().key(), bd.id());
        }
        collectUsedKeys(a.rhs(), bound, used, idents);
        for (Binder bd : a.binders()) {
          scopeRemove(bound, bd.id().key());
        }
      }
      scopeRemove(bound, c.binder().id().key());
      return;
    }
    if (e instanceof LetE l) {
      if (l.rec()) {
        for (Bind b : l.binds()) {
          scopeAdd(bound, b.binder().id().key());
          idents.putIfAbsent(b.binder().id().key(), b.binder().id());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          // A nested closure's free entries are captures at this let point
          // even when its body never references the variable directly
          // (See Note [Exact clone free-variable closures]): count them
          // as used so enclosing closures and lambda definitions carry
          // every local the nested value actually captures.
          for (Ident f : cl.free()) {
            noteUsed(f, bound, used, idents);
          }
          for (Binder fa : cl.args()) {
            scopeAdd(bound, fa.id().key());
            idents.putIfAbsent(fa.id().key(), fa.id());
          }
          collectUsedKeys(cl.body(), bound, used, idents);
          for (Binder fa : cl.args()) {
            scopeRemove(bound, fa.id().key());
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v) {
              noteUsed(v.id(), bound, used, idents);
            }
          }
        }
      }
      // Verifier scope discipline (See Note [Clone satellite allocation
      // scope]): a non-recursive group's binders are in scope only in the
      // body, never in a sibling right-hand side, so a same-keyed sibling
      // never shadows an outer local for capture purposes.
      if (!l.rec()) {
        for (Bind b : l.binds()) {
          scopeAdd(bound, b.binder().id().key());
          idents.putIfAbsent(b.binder().id().key(), b.binder().id());
        }
      }
      collectUsedKeys(l.body(), bound, used, idents);
      for (Bind b : l.binds()) {
        scopeRemove(bound, b.binder().id().key());
      }
      return;
    }
    if (e instanceof TickE t) {
      collectUsedKeys(t.body(), bound, used, idents);
    }
  }

  /** Record one local reference outside the bound set, harvesting its identity. */
  private static void noteUsed(Ident id, Map<String, Integer> bound,
      LinkedHashSet<String> used, Map<String, Ident> idents) {
    if (id == null || !id.isLocal()) {
      return;
    }
    idents.putIfAbsent(id.key(), id);
    if (!bound.containsKey(id.key())) {
      used.add(id.key());
    }
  }

  /*
   * Note [Strict clone FV closedness]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A minted clone lands at top level, where JstgVerify Rule 3 admits a
   * body reference only when it is bound inside the clone, listed in its
   * free captures, a top-level bind, or an external. collectUsedKeys only
   * notes local references, so a dangling non-local key (neither top nor
   * external) would slip the mint gate and fail verification downstream.
   * collectDanglingRefs therefore walks the finished clone body with the
   * same scope discipline (formals, case/alt binders, let groups) and
   * records every referenced key bound nowhere inside -- App callees,
   * variable arguments, and nested closure free entries, mirroring the
   * verifier's own reference walk; constructor identities are not variable
   * references and are never recorded. The mint gate refuses the clone
   * unless every dangling key is the clone itself, a known top-level bind,
   * or an external, and the clone free list keeps only still-referenced
   * local entries (stale captures scrubbed, non-local entries never
   * capture). All fail closed: the generic call is kept untouched.
   */
  private static void collectDanglingRefs(Expr e, Map<String, Integer> bound, Set<String> refs) {
    if (e instanceof App a) {
      if (!bound.containsKey(a.fun().key())) {
        refs.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
          refs.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
          refs.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
          refs.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof LitE) {
      return;
    }
    if (e instanceof CaseE c) {
      collectDanglingRefs(c.scrut(), bound, refs);
      scopeAdd(bound, c.binder().id().key());
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          scopeAdd(bound, bd.id().key());
        }
        collectDanglingRefs(a.rhs(), bound, refs);
        for (Binder bd : a.binders()) {
          scopeRemove(bound, bd.id().key());
        }
      }
      scopeRemove(bound, c.binder().id().key());
      return;
    }
    if (e instanceof LetE l) {
      // Depth-counted scope with verifier let discipline (See Note [Clone
      // satellite allocation scope]): shadowed outer keys survive the group.
      if (l.rec()) {
        for (Bind b : l.binds()) {
          scopeAdd(bound, b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (Ident f : cl.free()) {
            if (!bound.containsKey(f.key())) {
              refs.add(f.key());
            }
          }
          Map<String, Integer> inner = new HashMap<>(bound);
          for (Binder fa : cl.args()) {
            scopeAdd(inner, fa.id().key());
          }
          collectDanglingRefs(cl.body(), inner, refs);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !bound.containsKey(v.id().key())) {
              refs.add(v.id().key());
            }
          }
        }
      }
      if (!l.rec()) {
        for (Bind b : l.binds()) {
          scopeAdd(bound, b.binder().id().key());
        }
      }
      collectDanglingRefs(l.body(), bound, refs);
      for (Bind b : l.binds()) {
        scopeRemove(bound, b.binder().id().key());
      }
      return;
    }
    if (e instanceof TickE t) {
      collectDanglingRefs(t.body(), bound, refs);
    }
  }

  /*
   * Note [Exact clone free-variable closures]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A synthesized clone lands at top level, but its body may contain
   * nested function values whose free lists were inherited from the HOF
   * body, a beta-inserted lambda/PAP/box body, a self-call rewrite, or
   * wrapper inlining -- none of which recomputes every enclosing free
   * list. Codegen (unlike the flowing-scope verifier walk) resets scope
   * at each closure boundary to that closure's formals plus free list,
   * so a nested value listing an outer local that an enclosing closure
   * never captured fails with "free variable ... of function value ...
   * is not in scope" (live: '$w$sreadNumber2$hofspec61: free variable
   * n#0 of function value $w$sreadNumber2_sat#2 is not in scope'). The
   * mint gate therefore repairs the finished clone body bottom-up:
   * every nested closure's free list becomes exactly the locals its
   * repaired body references (directly or through nested captures),
   * and any needed local that is not in scope at the closure's let
   * point -- an uncaptured outer local -- declines the clone (null)
   * instead of minting a broken top-level binding. References in
   * ordinary positions are audited against the same let-point scope.
   *
   * <p>Note [Clone satellite allocation scope]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Lexical scope alone is not Codegen scope at a let point. Codegen
   * checks a fun-value's free list against the locals bound at group
   * allocation time: thunks and fun-values of the group are bound first,
   * recursive-group constructor binders are pre-registered, but
   * non-recursive constructor binders are bound only after fun-value
   * allocation and callee-only known-function siblings live in the
   * function table, never in locals. A satellite capturing either kind
   * (live: '$w$sreadNumber2$hofspec87: free variable n#0 of function
   * value $w$sreadNumber2_sat#2 is not in scope') must therefore decline.
   * The repair threads an allocation-available= set beside lexical scope
   * (formals, case/alt binders, zero-argument thunk binders, recursive
   * self/sibling constructor binders) and admits a needed free only when
   * it is allocation-available at the let point. Let scope itself follows
   * the verifier: non-recursive group binders are absent from sibling
   * right-hand sides, so a shadowed same-keyed sibling never hides the
   * outer local a satellite actually captures. Two further allocation
   * facts matter (live: '$w$sreadNumber2$hofspec113: free variable n#0 of
   * function value $w$sreadNumber2_sat#2 is not in scope'): only
   * thunk-shaped nullary siblings (updatable or single-entry) ever
   * receive a local slot -- a nullary reentrant or {@code jumped-to}
   * sibling is admitted upstream only as a join or not at all, never as
   * a heap thunk -- so availability adds thunk shapes only, never every
   * empty-argument closure; and a local known function (or join) body
   * snapshots the enclosing method's locals before any sibling thunk or
   * fun-value allocation (recursive-group pre-registration aside), so
   * its captures are admitted against that pre-allocation snapshot
   * ({@code preAvail}), with references to known functions themselves
   * resolving through the function table rather than locals. The known
   * set mirrors Codegen's local-known-function fixpoint over the
   * finished clone body ({@link #knownFunctions}).
   */
  /*
   * Note [Post-repair known-set fixpoint]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Exact repair rewrites nested free lists, and Codegen computes its
   * local-known-function set on the REPAIRED body, while admission above
   * mirrors that set on the pre-repair body. A repair-dropped stale free
   * entry can grow the known set (a binder admitted as a plain captured
   * local becomes a slotless known function), and a repair-added entry
   * can shrink it. Admission therefore iterates repair and known-set
   * recomputation to a fixpoint on the finished body (bounded; decline
   * when it does not converge), and the mint gate additionally audits
   * the repaired body against Codegen's allocation discipline
   * ({@link AllocAudit}): known-function lifted sets against the
   * pre-allocation snapshot, thunk free sets against bound thunk slots,
   * fun-value free lists against allocation-available locals, and
   * known-callee lifted loads at call sites inside every method scope.
   * The bypass in {@link #exactFreesClosure} is likewise scope-aware:
   * a mirror-known key bypasses allocation admission only when its
   * binder is in lexical scope at the let point, or when the capturing
   * closure is itself known (its lifted set is then audited directly);
   * a slotless known function captured by a plain fun-value or thunk
   * from a scope that never bound it declines the clone. All fail
   * closed: the generic call is kept untouched.
   */
  private Expr exactCloneFrees(Expr body, List<Binder> formals, Ident cloneId) {
    Map<String, Ident> scope = new LinkedHashMap<>();
    Set<String> avail = new HashSet<>();
    for (Binder fb : formals) {
      scope.put(fb.id().key(), fb.id());
      avail.add(fb.id().key());
    }
    Set<String> allowed = new HashSet<>(tops.keySet());
    allowed.addAll(extKeys);
    allowed.add(cloneId.key());
    Set<String> known = knownFunctions(body);
    Expr cur = body;
    for (int iter = 0; iter < 4; iter++) {
      Expr repaired = exactFreesExpr(cur, scope, avail, allowed, known);
      if (repaired == null) {
        return null;
      }
      Set<String> again = knownFunctions(repaired);
      if (again.equals(known)) {
        Set<String> formalKeys = new HashSet<>(avail);
        return auditCloneBody(repaired, formalKeys, allowed) ? repaired : null;
      }
      known = again;
      cur = repaired;
    }
    return null;
  }

  /** One recorded use of a local identity (mirrors Codegen's use scan). */
  private record KnownUse(char kind, int argc, String owner) {}

  /**
   * Local known functions of a finished clone body: the greatest fixpoint
   * of reentrant non-empty closures in non-{@code noEscape} lets whose
   * every use is an exact-arity call or a free-list entry of a join, a
   * chosen candidate, or itself (mirrors {@code LocalFunctions}).
   */
  private static Set<String> knownFunctions(Expr body) {
    Map<String, Integer> cand = new HashMap<>();
    Set<String> joins = new HashSet<>();
    Map<String, List<KnownUse>> uses = new HashMap<>();
    scanKnownUses(body, cand, joins, uses);
    boolean changed = true;
    while (changed) {
      changed = false;
      for (String key : new ArrayList<>(cand.keySet())) {
        boolean bad = false;
        for (KnownUse u : uses.getOrDefault(key, List.of())) {
          if (u.kind() == 'C') {
            bad |= u.argc() != cand.get(key);
          } else if (u.kind() == 'F') {
            bad |= !(joins.contains(u.owner()) || cand.containsKey(u.owner())
                || key.equals(u.owner()));
          } else {
            bad = true;
          }
        }
        if (bad) {
          cand.remove(key);
          changed = true;
        }
      }
    }
    return cand.keySet();
  }

  /** Record candidates, joins, and uses (mirrors {@code LocalFunctions.Scan}). */
  private static void scanKnownUses(Expr e, Map<String, Integer> cand, Set<String> joins,
      Map<String, List<KnownUse>> uses) {
    if (e instanceof App a) {
      noteKnownUse(uses, a.fun(), new KnownUse('C', a.args().size(), null));
      noteKnownArgUses(uses, a.args());
      return;
    }
    if (e instanceof ConE c) {
      noteKnownArgUses(uses, c.args());
      return;
    }
    if (e instanceof OpE o) {
      noteKnownArgUses(uses, o.args());
      return;
    }
    if (e instanceof CaseE c) {
      scanKnownUses(c.scrut(), cand, joins, uses);
      for (Alt a : c.alts()) {
        scanKnownUses(a.rhs(), cand, joins, uses);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        String key = b.binder().id().key();
        if (b.rhs() instanceof Closure cl) {
          if (l.noEscape()) {
            joins.add(key);
          } else if (isFunction(cl)) {
            cand.put(key, cl.args().size());
          }
          for (Ident f : cl.free()) {
            noteKnownUse(uses, f, new KnownUse('F', 0, key));
          }
          scanKnownUses(cl.body(), cand, joins, uses);
        } else if (b.rhs() instanceof ConRhs cr) {
          noteKnownArgUses(uses, cr.args());
        }
      }
      scanKnownUses(l.body(), cand, joins, uses);
      return;
    }
    if (e instanceof TickE t) {
      scanKnownUses(t.body(), cand, joins, uses);
    }
  }

  /** Record one value use per variable argument (mirrors {@code Scan.values}). */
  private static void noteKnownArgUses(Map<String, List<KnownUse>> uses, List<Arg> args) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        noteKnownUse(uses, v.id(), new KnownUse('O', 0, null));
      }
    }
  }

  /** Append one use under the identity key (locals only are ever chosen). */
  private static void noteKnownUse(Map<String, List<KnownUse>> uses, Ident id, KnownUse use) {
    if (id != null && id.isLocal()) {
      uses.computeIfAbsent(id.key(), k -> new ArrayList<>()).add(use);
    }
  }

  /** Exact-free repair over one clone-body expression, or null to decline. */
  private static Expr exactFreesExpr(Expr e, Map<String, Ident> scope, Set<String> avail,
      Set<String> allowed, Set<String> known) {
    if (e instanceof App a) {
      return refInScope(a.fun(), scope, allowed) && argsInScope(a.args(), scope, allowed) ? e : null;
    }
    if (e instanceof ConE c) {
      return argsInScope(c.args(), scope, allowed) ? e : null;
    }
    if (e instanceof OpE o) {
      return argsInScope(o.args(), scope, allowed) ? e : null;
    }
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = exactFreesExpr(c.scrut(), scope, avail, allowed, known);
      if (scrut == null) {
        return null;
      }
      Map<String, Ident> inner = new LinkedHashMap<>(scope);
      inner.put(c.binder().id().key(), c.binder().id());
      Set<String> innerAvail = new HashSet<>(avail);
      innerAvail.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Map<String, Ident> altScope = new LinkedHashMap<>(inner);
        Set<String> altAvail = new HashSet<>(innerAvail);
        for (Binder bd : a.binders()) {
          altScope.put(bd.id().key(), bd.id());
          altAvail.add(bd.id().key());
        }
        Expr rhs = exactFreesExpr(a.rhs(), altScope, altAvail, allowed, known);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      // Verifier let discipline: non-recursive binders join scope only for
      // the body (See Note [Clone satellite allocation scope]).
      Map<String, Ident> rhsScope = new LinkedHashMap<>(scope);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.put(b.binder().id().key(), b.binder().id());
        }
      }
      // Pre-allocation snapshot (See Note [Clone satellite allocation
      // scope]): known-function and join bodies read exactly the locals
      // bound before sibling allocation -- the entering allocation set
      // plus recursive-group pre-registration (constructor, thunk, and
      // fun-value binders that are not themselves known functions).
      Set<String> preAvail = new HashSet<>(avail);
      if (l.rec() && !l.noEscape()) {
        for (Bind b : l.binds()) {
          String key = b.binder().id().key();
          if (b.rhs() instanceof ConRhs) {
            preAvail.add(key);
          } else if (b.rhs() instanceof Closure cl && !known.contains(key)
              && (isThunkShape(cl) || isFunction(cl))) {
            preAvail.add(key);
          }
        }
      }
      Set<String> rhsAvail = new HashSet<>(avail);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && isThunkShape(cl)) {
          rhsAvail.add(b.binder().id().key());
        } else if (l.rec() && b.rhs() instanceof ConRhs) {
          rhsAvail.add(b.binder().id().key());
        }
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure cl) {
          Set<String> availForB = rhsAvail;
          if (known.contains(b.binder().id().key()) || l.noEscape()) {
            availForB = preAvail;
          } else if (l.rec() && !cl.args().isEmpty()) {
            availForB = new HashSet<>(rhsAvail);
            availForB.add(b.binder().id().key());
          }
          nb = exactFreesClosure(b, cl, rhsScope, availForB, allowed, known, l.rec());
          if (nb == null) {
            return null;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (!argsInScope(cr.args(), rhsScope, allowed)) {
            return null;
          }
        }
        binds.add(nb);
        changed |= nb != b;
      }
      Map<String, Ident> bodyScope = new LinkedHashMap<>(scope);
      Set<String> bodyAvail = new HashSet<>(avail);
      for (Bind b : l.binds()) {
        bodyScope.put(b.binder().id().key(), b.binder().id());
        if (b.rhs() instanceof ConRhs
            || (b.rhs() instanceof Closure cl && isThunkShape(cl))) {
          bodyAvail.add(b.binder().id().key());
        }
      }
      Expr be = exactFreesExpr(l.body(), bodyScope, bodyAvail, allowed, known);
      if (be == null) {
        return null;
      }
      changed |= be != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be) : e;
    }
    if (e instanceof TickE t) {
      Expr be = exactFreesExpr(t.body(), scope, avail, allowed, known);
      return be == null ? null : (be == t.body() ? e : new TickE(t.tick(), be));
    }
    return e;
  }

  /** Repair one nested closure bind: exact free list, or null to decline. */
  private static Bind exactFreesClosure(Bind b, Closure cl, Map<String, Ident> rhsScope,
      Set<String> rhsAvail, Set<String> allowed, Set<String> known, boolean recGroup) {
    Map<String, Integer> bound = new HashMap<>((cl.args().size() * 2) + 1);
    for (Binder fa : cl.args()) {
      scopeAdd(bound, fa.id().key());
    }
    LinkedHashSet<String> neededPre = new LinkedHashSet<>();
    Map<String, Ident> harvestPre = new LinkedHashMap<>();
    collectUsedKeys(cl.body(), bound, neededPre, harvestPre);
    Map<String, Ident> innerScope = new LinkedHashMap<>();
    Set<String> innerAvail = new HashSet<>();
    for (Binder fa : cl.args()) {
      innerScope.put(fa.id().key(), fa.id());
      innerAvail.add(fa.id().key());
    }
    // Scope-aware known bypass (See Note [Post-repair known-set
    // fixpoint]): a mirror-known key resolves without a local slot only
    // when its binder is in lexical scope at this let point, or when
    // this closure is itself a known function (its lifted set is then
    // audited directly by the mint gate). Otherwise the key falls
    // through to allocation admission below and declines.
    boolean ownerKnown = known.contains(b.binder().id().key());
    for (String key : neededPre) {
      if (allowed.contains(key)
          || (known.contains(key) && (ownerKnown || rhsScope.containsKey(key)))) {
        // Top-level, external, clone-self, and local known-function
        // references resolve without a local slot (See Note [Clone
        // satellite allocation scope]); carry the identity for body
        // reference checks when a binder is in lexical scope.
        Ident knownId = rhsScope.get(key);
        if (knownId != null) {
          innerScope.put(key, knownId);
        }
        continue;
      }
      Ident id = rhsScope.get(key);
      if (id == null || !rhsAvail.contains(key)) {
        return null;
      }
      innerScope.put(key, id);
      innerAvail.add(key);
    }
    if (recGroup) {
      // Sibling binders are already in rhsScope and neededPre above admits
      // the allocation-available ones; the body scope also carries them
      // via neededPre captures.
      for (Map.Entry<String, Ident> en : rhsScope.entrySet()) {
        if (neededPre.contains(en.getKey())) {
          innerScope.putIfAbsent(en.getKey(), en.getValue());
        }
      }
    }
    Expr newBody = exactFreesExpr(cl.body(), innerScope, innerAvail, allowed, known);
    if (newBody == null) {
      return null;
    }
    LinkedHashSet<String> needed = new LinkedHashSet<>();
    Map<String, Ident> harvest = new LinkedHashMap<>();
    collectUsedKeys(newBody, bound, needed, harvest);
    List<Ident> free = new ArrayList<>();
    Set<String> have = new HashSet<>();
    for (Ident f : cl.free()) {
      if (needed.contains(f.key()) && !allowed.contains(f.key()) && have.add(f.key())) {
        free.add(f);
      }
    }
    for (String key : needed) {
      if (allowed.contains(key) || !have.add(key)) {
        continue;
      }
      Ident id = harvest.get(key);
      if (id == null) {
        id = rhsScope.get(key);
      }
      if (id == null || !id.isLocal()) {
        return null;
      }
      free.add(id);
    }
    if (newBody == cl.body() && free.equals(cl.free())) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), List.copyOf(free),
        cl.args(), newBody, cl.typeReps(), cl.deadEnd()));
  }

  /** Audit a finished clone body against Codegen allocation discipline. */
  private static boolean auditCloneBody(Expr body, Set<String> formalKeys, Set<String> allowed) {
    return new AllocAudit(body, allowed).run(body, formalKeys);
  }

  /**
   * Codegen allocation audit over one finished clone body (See Note
   * [Post-repair known-set fixpoint]): mirrors {@code emitLetInline}
   * allocation order -- recursive pre-registration, known-function
   * snapshot, thunk allocation, fun-value allocation -- with method
   * scopes reset at every closure boundary (formals plus free list for
   * fun-values, formals plus lifted free variables for known functions,
   * the computed free set for thunks, formals plus the shared free list
   * minus the group for joins). Any allocation Codegen would refuse
   * (an uncaptured free variable, a lifted variable outside the
   * snapshot, a known-callee lifted load outside the method scope)
   * declines the clone. Fail closed on every shape it does not model.
   */
  private static final class AllocAudit {
    private final Map<String, Closure> byKey = new HashMap<>();
    private final Set<String> known;
    private final Set<String> allowed;

    AllocAudit(Expr body, Set<String> allowed) {
      collectClosures(body, byKey);
      this.known = knownFunctions(body);
      this.allowed = allowed;
    }

    boolean run(Expr body, Set<String> formalKeys) {
      return walk(body, new HashSet<>(formalKeys), Set.of(), Map.of());
    }

    /** Lifted free keys of one known function (free-list walk, known expanded). */
    private Set<String> lifted(String key) {
      Set<String> out = new LinkedHashSet<>();
      Set<String> seen = new HashSet<>();
      ArrayDeque<String> work = new ArrayDeque<>();
      work.add(key);
      seen.add(key);
      while (!work.isEmpty()) {
        Closure c = byKey.get(work.removeFirst());
        if (c == null) {
          continue;
        }
        for (Ident f : c.free()) {
          String fk = f.key();
          if (known.contains(fk)) {
            if (seen.add(fk)) {
              work.addLast(fk);
            }
          } else if (seen.add(fk)) {
            out.add(fk);
          }
        }
      }
      return out;
    }

    /** Free keys of {@code e} escaping {@code bound}, expanding known/join callees in scope. */
    private Set<String> flow(Expr e, Set<String> bound, Set<String> knownScope,
        Map<String, Set<String>> joins) {
      Set<String> out = new LinkedHashSet<>();
      flowInto(e, bound, knownScope, joins, out);
      return out;
    }

    private void flowInto(Expr e, Set<String> bound, Set<String> knownScope,
        Map<String, Set<String>> joins, Set<String> out) {
      if (e instanceof App a) {
        flowId(a.fun(), bound, knownScope, joins, out, true);
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg var) {
            flowId(var.id(), bound, knownScope, joins, out, false);
          }
        }
        return;
      }
      if (e instanceof ConE c) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg var) {
            flowId(var.id(), bound, knownScope, joins, out, false);
          }
        }
        return;
      }
      if (e instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg var) {
            flowId(var.id(), bound, knownScope, joins, out, false);
          }
        }
        return;
      }
      if (e instanceof CaseE c) {
        flowInto(c.scrut(), bound, knownScope, joins, out);
        Set<String> inner = new HashSet<>(bound);
        inner.add(c.binder().id().key());
        for (Alt alt : c.alts()) {
          Set<String> altBound = new HashSet<>(inner);
          for (Binder bd : alt.binders()) {
            altBound.add(bd.id().key());
          }
          flowInto(alt.rhs(), altBound, knownScope, joins, out);
        }
        return;
      }
      if (e instanceof LetE l) {
        Set<String> group = groupKeys(l);
        Set<String> rhsBound = new HashSet<>(bound);
        if (l.rec() || l.noEscape()) {
          rhsBound.addAll(group);
        }
        Set<String> innerKnown = union(knownScope, groupKnown(l));
        Map<String, Set<String>> innerJoins = l.noEscape()
            ? unionJoins(joins, joinFrees(l, knownScope, joins)) : joins;
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            Set<String> bodyBound = new HashSet<>(rhsBound);
            for (Binder fa : cl.args()) {
              bodyBound.add(fa.id().key());
            }
            flowInto(cl.body(), bodyBound, innerKnown, innerJoins, out);
          } else if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg var) {
                flowId(var.id(), rhsBound, knownScope, joins, out, false);
              }
            }
          }
        }
        Set<String> bodyBound = new HashSet<>(bound);
        bodyBound.addAll(group);
        flowInto(l.body(), bodyBound, innerKnown, innerJoins, out);
        return;
      }
      if (e instanceof TickE t) {
        flowInto(t.body(), bound, knownScope, joins, out);
      }
    }

    private void flowId(Ident id, Set<String> bound, Set<String> knownScope,
        Map<String, Set<String>> joins, Set<String> out, boolean callee) {
      if (id == null || !id.isLocal() || bound.contains(id.key())) {
        return;
      }
      if (callee && knownScope.contains(id.key())) {
        out.addAll(lifted(id.key()));
      } else if (callee && joins.containsKey(id.key())) {
        out.addAll(joins.get(id.key()));
      } else {
        out.add(id.key());
      }
    }

    /** Shared join free sets of one no-escape group (union minus the group). */
    private Map<String, Set<String>> joinFrees(LetE l, Set<String> knownScope,
        Map<String, Set<String>> joins) {
      Set<String> group = groupKeys(l);
      Set<String> innerKnown = union(knownScope, groupKnown(l));
      Set<String> unionFree = new HashSet<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> bound = new HashSet<>(group);
          for (Binder fa : cl.args()) {
            bound.add(fa.id().key());
          }
          unionFree.addAll(flow(cl.body(), bound, innerKnown, joins));
        }
      }
      unionFree.removeAll(group);
      Map<String, Set<String>> out = new HashMap<>();
      for (String key : group) {
        out.put(key, unionFree);
      }
      return out;
    }

    private Set<String> groupKnown(LetE l) {
      Set<String> out = new HashSet<>();
      for (Bind b : l.binds()) {
        if (known.contains(b.binder().id().key())) {
          out.add(b.binder().id().key());
        }
      }
      return out;
    }

    private boolean walk(Expr e, Set<String> locals, Set<String> knownScope,
        Map<String, Set<String>> joins) {
      if (e instanceof App a) {
        if (a.fun().isLocal() && knownScope.contains(a.fun().key())) {
          if (!locals.containsAll(lifted(a.fun().key()))) {
            return false;
          }
        }
        return refOk(a.fun(), locals, knownScope, joins)
            && argsOk(a.args(), locals, knownScope, joins);
      }
      if (e instanceof ConE c) {
        return argsOk(c.args(), locals, knownScope, joins);
      }
      if (e instanceof OpE o) {
        return argsOk(o.args(), locals, knownScope, joins);
      }
      if (e instanceof LitE) {
        return true;
      }
      if (e instanceof CaseE c) {
        if (!walk(c.scrut(), locals, knownScope, joins)) {
          return false;
        }
        Set<String> inner = new HashSet<>(locals);
        inner.add(c.binder().id().key());
        for (Alt alt : c.alts()) {
          Set<String> altLocals = new HashSet<>(inner);
          for (Binder bd : alt.binders()) {
            altLocals.add(bd.id().key());
          }
          if (!walk(alt.rhs(), altLocals, knownScope, joins)) {
            return false;
          }
        }
        return true;
      }
      if (e instanceof TickE t) {
        return walk(t.body(), locals, knownScope, joins);
      }
      if (e instanceof LetE l) {
        return l.noEscape() ? walkJoins(l, locals, knownScope, joins)
            : walkLet(l, locals, knownScope, joins);
      }
      return false;
    }

    private boolean walkJoins(LetE l, Set<String> locals, Set<String> knownScope,
        Map<String, Set<String>> joins) {
      Map<String, Set<String>> jf = joinFrees(l, knownScope, joins);
      Set<String> group = groupKeys(l);
      Set<String> shared = jf.isEmpty() ? Set.of() : jf.values().iterator().next();
      if (!locals.containsAll(shared)) {
        return false;
      }
      Map<String, Set<String>> innerJoins = unionJoins(joins, jf);
      for (Bind b : l.binds()) {
        if (!(b.rhs() instanceof Closure cl)) {
          return false;
        }
        Set<String> bodyLocals = new HashSet<>(shared);
        for (Binder fa : cl.args()) {
          bodyLocals.add(fa.id().key());
        }
        if (!walk(cl.body(), bodyLocals, knownScope, innerJoins)) {
          return false;
        }
      }
      return walk(l.body(), locals, knownScope, innerJoins);
    }

    private boolean walkLet(LetE l, Set<String> locals, Set<String> knownScope,
        Map<String, Set<String>> joins) {
      Set<String> groupKnown = groupKnown(l);
      Set<String> innerKnown = union(knownScope, groupKnown);
      Set<String> pre = new HashSet<>(locals);
      Set<String> thunkKeys = new HashSet<>();
      Set<String> funKeys = new HashSet<>();
      Set<String> conKeys = new HashSet<>();
      if (l.rec()) {
        for (Bind b : l.binds()) {
          String key = b.binder().id().key();
          if (b.rhs() instanceof ConRhs) {
            pre.add(key);
          } else if (b.rhs() instanceof Closure cl && !known.contains(key)
              && (isThunkShape(cl) || isFunction(cl))) {
            pre.add(key);
          }
        }
      }
      for (Bind b : l.binds()) {
        String key = b.binder().id().key();
        if (b.rhs() instanceof Closure cl && !known.contains(key)) {
          if (isThunkShape(cl)) {
            thunkKeys.add(key);
          } else if (isFunction(cl)) {
            funKeys.add(key);
          }
        } else if (b.rhs() instanceof ConRhs) {
          conKeys.add(key);
        }
      }
      for (Bind b : l.binds()) {
        String key = b.binder().id().key();
        if (b.rhs() instanceof Closure cl) {
          if (known.contains(key)) {
            Set<String> liftedSet = lifted(key);
            if (!pre.containsAll(liftedSet)) {
              return false;
            }
            Set<String> bodyLocals = new HashSet<>(liftedSet);
            for (Binder fa : cl.args()) {
              bodyLocals.add(fa.id().key());
            }
            if (!walk(cl.body(), bodyLocals, innerKnown, joins)) {
              return false;
            }
          } else if (isThunkShape(cl)) {
            Set<String> freeSet = flow(cl.body(), Set.of(), innerKnown, joins);
            Set<String> availSet = new HashSet<>(pre);
            availSet.addAll(thunkKeys);
            if (!availSet.containsAll(freeSet)) {
              return false;
            }
            if (!walk(cl.body(), freeSet, innerKnown, joins)) {
              return false;
            }
          } else if (isFunction(cl)) {
            Set<String> availSet = new HashSet<>(pre);
            availSet.addAll(thunkKeys);
            availSet.addAll(funKeys);
            for (Ident f : cl.free()) {
              if (f.isLocal() && !availSet.contains(f.key())) {
                return false;
              }
            }
            Set<String> bodyLocals = new HashSet<>();
            for (Binder fa : cl.args()) {
              bodyLocals.add(fa.id().key());
            }
            for (Ident f : cl.free()) {
              if (f.isLocal()) {
                bodyLocals.add(f.key());
              }
            }
            if (!walk(cl.body(), bodyLocals, innerKnown, joins)) {
              return false;
            }
          } else if (!walk(cl.body(), bodyLocalsOf(cl), innerKnown, joins)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          Set<String> conLocals = new HashSet<>(pre);
          conLocals.addAll(thunkKeys);
          conLocals.addAll(funKeys);
          if (!argsOk(cr.args(), conLocals, innerKnown, joins)) {
            return false;
          }
        }
      }
      Set<String> bodyLocals = new HashSet<>(locals);
      bodyLocals.addAll(thunkKeys);
      bodyLocals.addAll(funKeys);
      bodyLocals.addAll(conKeys);
      if (l.rec()) {
        bodyLocals.addAll(pre);
      }
      return walk(l.body(), bodyLocals, innerKnown, joins);
    }

    private boolean refOk(Ident id, Set<String> locals, Set<String> knownScope,
        Map<String, Set<String>> joins) {
      return id == null || !id.isLocal() || locals.contains(id.key())
          || knownScope.contains(id.key()) || joins.containsKey(id.key())
          || allowed.contains(id.key());
    }

    private boolean argsOk(List<Arg> args, Set<String> locals, Set<String> knownScope,
        Map<String, Set<String>> joins) {
      for (Arg arg : args) {
        if (arg instanceof VarArg var && !refOk(var.id(), locals, knownScope, joins)) {
          return false;
        }
      }
      return true;
    }
  }

  /** Method locals of an unallocated closure shape: formals plus captures. */
  private static Set<String> bodyLocalsOf(Closure cl) {
    Set<String> out = new HashSet<>();
    for (Binder fa : cl.args()) {
      out.add(fa.id().key());
    }
    for (Ident f : cl.free()) {
      if (f.isLocal()) {
        out.add(f.key());
      }
    }
    return out;
  }

  /** Binder keys of one let group. */
  private static Set<String> groupKeys(LetE l) {
    Set<String> out = new HashSet<>();
    for (Bind b : l.binds()) {
      out.add(b.binder().id().key());
    }
    return out;
  }

  /** Union of two join-free maps (fresh map). */
  private static Map<String, Set<String>> unionJoins(Map<String, Set<String>> a,
      Map<String, Set<String>> b) {
    Map<String, Set<String>> out = new HashMap<>(a);
    out.putAll(b);
    return out;
  }

  /** Collect closure binds by key in scan order (last wins, as in Codegen's scan). */
  private static void collectClosures(Expr e, Map<String, Closure> byKey) {
    if (e instanceof CaseE c) {
      collectClosures(c.scrut(), byKey);
      for (Alt alt : c.alts()) {
        collectClosures(alt.rhs(), byKey);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          byKey.put(b.binder().id().key(), cl);
          collectClosures(cl.body(), byKey);
        }
      }
      collectClosures(l.body(), byKey);
      return;
    }
    if (e instanceof TickE t) {
      collectClosures(t.body(), byKey);
    }
  }

  /** True when every minted clone still passes the allocation audit. */
  private boolean allClonesAuditOk(List<Item> items) {
    Set<String> allowedNow = new HashSet<>(tops.keySet());
    allowedNow.addAll(extKeys);
    for (Item item : items) {
      if (!(item instanceof BindGroup g)) {
        continue;
      }
      for (Bind b : g.binds()) {
        String key = b.binder().id().key();
        if (!mintedClones.contains(key) || !(b.rhs() instanceof Closure c)) {
          continue;
        }
        Set<String> allowed = new HashSet<>(allowedNow);
        allowed.add(key);
        Set<String> formalKeys = new HashSet<>();
        for (Binder fb : c.args()) {
          formalKeys.add(fb.id().key());
        }
        if (!auditCloneBody(c.body(), formalKeys, allowed)) {
          return false;
        }
      }
    }
    return true;
  }

  /** True when a variable reference resolves in scope, top level, or externals. */
  private static boolean refInScope(Ident id, Map<String, Ident> scope, Set<String> allowed) {
    return id == null || !id.isLocal() || scope.containsKey(id.key()) || allowed.contains(id.key());
  }

  /** True when every variable argument resolves in scope or above. */
  private static boolean argsInScope(List<Arg> args, Map<String, Ident> scope, Set<String> allowed) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !refInScope(v.id(), scope, allowed)) {
        return false;
      }
    }
    return true;
  }

  /** Depth-counted scope push (shadowing the same key restores exactly). */
  private static void scopeAdd(Map<String, Integer> scope, String key) {
    scope.put(key, scope.getOrDefault(key, 0) + 1);
  }

  /** Depth-counted scope pop. */
  private static void scopeRemove(Map<String, Integer> scope, String key) {
    int n = scope.getOrDefault(key, 0);
    if (n <= 1) {
      scope.remove(key);
    } else {
      scope.put(key, n - 1);
    }
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, List<BindGroup> pending, Scope scope) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Scope inner = new Scope(scope);
    for (Binder a : c.args()) {
      inner.lams.remove(a.id().key());
      inner.paps.remove(a.id().key());
      inner.boxes.remove(a.id().key());
      inner.binders.put(a.id().key(), a);
    }
    Expr body = rewriteExpr(ctx, c.body(), pending, inner);
    if (body != c.body()) {
      return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
          c.args(), body, c.typeReps(), c.deadEnd()));
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, List<BindGroup> pending, Scope scope) {
    if (e instanceof App a) {
      Expr specialized = trySpecializeCall(ctx, a, pending, scope);
      if (specialized != null) {
        return specialized;
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), pending, scope);
      // Lazy alt list: unchanged cases share the input list instead of
      // paying one backing array per visited case (see Note [B3 Opt Pass
      // Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int ai = 0, an = caseAlts.size(); ai < an; ai++) {
        Alt a = caseAlts.get(ai);
        Scope altScope = new Scope(scope);
        altScope.binders.put(c.binder().id().key(), c.binder());
        for (Binder bd : a.binders()) {
          altScope.lams.remove(bd.id().key());
          altScope.paps.remove(bd.id().key());
          altScope.boxes.remove(bd.id().key());
          altScope.binders.put(bd.id().key(), bd);
        }
        Expr rhs = rewriteExpr(ctx, a.rhs(), pending, altScope);
        boolean rhsChanged = rhs != a.rhs();
        changed |= rhsChanged;
        if (alts != null) {
          alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
        } else if (rhsChanged) {
          alts = new ArrayList<>(caseAlts.subList(0, ai));
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Lazy bind list: unchanged lets share the input list instead of
      // paying one backing array per visited let (see Note [B3 Opt Pass
      // Throughput]).
      List<Bind> src = l.binds();
      List<Bind> binds = null;
      boolean changed = false;
      Scope bodyScope = new Scope(scope);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          bodyScope.binders.put(b.binder().id().key(), b.binder());
        }
        for (Bind b : l.binds()) {
          LamDef lam = lamDefOf(b, bodyScope);
          if (lam != null) {
            bodyScope.lams.put(b.binder().id().key(), lam);
          }
          PapDef pap = papDefOf(b, bodyScope);
          if (pap != null) {
            bodyScope.paps.put(b.binder().id().key(), pap);
          }
          BoxDef box = boxDefOf(b, bodyScope);
          if (box != null) {
            bodyScope.boxes.put(b.binder().id().key(), box);
          }
        }
      }
      for (int i = 0, n = src.size(); i < n; i++) {
        Bind b = src.get(i);
        Scope rhsScope = l.rec() ? bodyScope : new Scope(bodyScope);
        Bind nb = rewriteBind(ctx, b, pending, rhsScope);
        boolean nbChanged = nb != b;
        changed |= nbChanged;
        if (binds != null) {
          binds.add(nb);
        } else if (nbChanged) {
          binds = new ArrayList<>(src.subList(0, i));
          binds.add(nb);
        }
        if (!l.rec()) {
          LamDef lam = lamDefOf(nb, bodyScope);
          if (lam != null) {
            bodyScope.lams.put(nb.binder().id().key(), lam);
          } else {
            bodyScope.lams.remove(nb.binder().id().key());
          }
          PapDef pap = papDefOf(nb, bodyScope);
          if (pap != null) {
            bodyScope.paps.put(nb.binder().id().key(), pap);
          } else {
            bodyScope.paps.remove(nb.binder().id().key());
          }
          BoxDef box = boxDefOf(nb, bodyScope);
          if (box != null) {
            bodyScope.boxes.put(nb.binder().id().key(), box);
          } else {
            bodyScope.boxes.remove(nb.binder().id().key());
          }
          bodyScope.binders.put(nb.binder().id().key(), nb.binder());
        }
      }
      Expr body = rewriteExpr(ctx, l.body(), pending, bodyScope);
      if (body != l.body()) {
        changed = true;
      }
      if (!changed) {
        return l;
      }
      LetE rebuilt = new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
      if (!l.rec()) {
        LetE pruned = dropDeadBinds(rebuilt);
        if (pruned != rebuilt) {
          ctx.recordRewrite(name(), "dead-bind-drop");
          return pruned;
        }
      }
      return rebuilt;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), pending, scope);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Drop unreferenced non-recursive {@code Closure}/{@code ConRhs} binds
   * from one rebuilt {@code let} (e.g. a lambda binding consumed by
   * specialization at every use site, or a staging box completed by box
   * specialization). Lazily unobservable: an unused binding is never
   * forced, so only its allocation disappears. Stale {@code free} entries
   * naming dropped binders are scrubbed so {@link JstgVerify} stays
   * exact. Ticked bindings are kept: dropping them would lose profiling
   * samples. See Note [Dead constructor-box pruning].
   */
  private static LetE dropDeadBinds(LetE let) {
    List<Bind> binds = new ArrayList<>(let.binds());
    Expr body = let.body();
    boolean dropped = true;
    while (dropped) {
      dropped = false;
      for (int i = 0; i < binds.size(); i++) {
        Bind b = binds.get(i);
        String key = b.binder().id().key();
        // See Note [Dead constructor-box pruning]: a staging constructor
        // box is pure allocation (variable-or-literal fields only), so an
        // unreferenced unticked box drops exactly like a consumed lambda.
        // Ticked boxes are kept (profiling samples), like ticked closures.
        boolean droppableClosure =
            b.rhs() instanceof Closure c && !containsTick(c.body());
        boolean droppableBox =
            b.rhs() instanceof ConRhs cr && cr.ticks().isEmpty();
        if (!droppableClosure && !droppableBox) {
          continue;
        }
        if (PeepholeLicmPass.occursFree(body, key, new HashSet<>())) {
          continue;
        }
        boolean used = false;
        for (int j = 0; j < binds.size() && !used; j++) {
          if (j == i) {
            continue;
          }
          if (bindMentions(binds.get(j), key)) {
            used = true;
          }
        }
        if (used) {
          continue;
        }
        binds.remove(i);
        body = scrubFree(body, key);
        for (int j = 0; j < binds.size(); j++) {
          binds.set(j, scrubBindFree(binds.get(j), key));
        }
        dropped = true;
        break;
      }
    }
    if (binds.size() == let.binds().size()) {
      return let;
    }
    return new LetE(let.noEscape(), let.rec(), List.copyOf(binds), body);
  }

  /** True when a bind's right-hand side mentions {@code key}. */
  private static boolean bindMentions(Bind b, String key) {
    if (b.rhs() instanceof Closure c) {
      if (PeepholeLicmPass.occursFree(c.body(), key, new HashSet<>())) {
        return true;
      }
      for (Ident f : c.free()) {
        if (key.equals(f.key())) {
          return true;
        }
      }
      return false;
    }
    if (b.rhs() instanceof ConRhs cr) {
      for (Arg arg : cr.args()) {
        if (arg instanceof VarArg v && key.equals(v.id().key())) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when {@code e} contains a profiling tick (kept, never pruned). */
  private static boolean containsTick(Expr e) {
    if (e instanceof TickE) {
      return true;
    }
    if (e instanceof CaseE c) {
      if (containsTick(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsTick(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && containsTick(c.body())) {
          return true;
        }
      }
      return containsTick(l.body());
    }
    return false;
  }

  /** Remove {@code key} from every nested {@code free} list under {@code e}. */
  private static Expr scrubFree(Expr e, String key) {
    if (e instanceof CaseE c) {
      Expr scrut = scrubFree(c.scrut(), key);
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = scrubFree(a.rhs(), key);
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = scrubBindFree(b, key);
        changed |= nb != b;
        binds.add(nb);
      }
      Expr body = scrubFree(l.body(), key);
      changed |= body != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : e;
    }
    if (e instanceof TickE t) {
      Expr body = scrubFree(t.body(), key);
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    return e;
  }

  /** Remove {@code key} from {@code b}'s own and nested {@code free} lists. */
  private static Bind scrubBindFree(Bind b, String key) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    List<Ident> free = new ArrayList<>();
    boolean dropped = false;
    for (Ident f : c.free()) {
      if (key.equals(f.key())) {
        dropped = true;
      } else {
        free.add(f);
      }
    }
    Expr body = scrubFree(c.body(), key);
    if (!dropped && body == c.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(c.update(), c.ccs(), List.copyOf(free),
        c.args(), body, c.typeReps(), c.deadEnd()));
  }

  /** One function-valued argument: a top-level function, a local lambda, or a staged PAP. */
  private sealed interface FunSpec permits FunSpec.Known, FunSpec.Lam, FunSpec.Pap, FunSpec.Box {
    /** Argument naming a top-level function binding. */
    record Known(String topKey) implements FunSpec {}
    /** Argument naming a locally-defined function value. */
    record Lam(LamDef lam) implements FunSpec {}
    /** Argument naming a staged partial application of a known function. */
    record Pap(PapDef pap) implements FunSpec {}
    /** Argument naming a locally-built constructor box unboxed into the clone. */
    record Box(BoxDef box) implements FunSpec {}
  }

  /*
   * Note [Single-pass specialization mapping census]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Classifying one call site's argument mapping used to run up to six
   * stream pipelines (three shape probes plus a removeIf and two more
   * probes on the box-free fallback), each allocating a pipeline and a
   * spliterator per saturated call site. The mapping is now censused in
   * a single linear pass answering all three shape questions, and the
   * fallback mapping is built in that same style with its own questions
   * answered inline. Classification is unchanged: the same shapes map
   * to the same clone kinds with the same budgets.
   */
  /**
   * Rewrite one saturated HOF call with function-valued arguments to its
   * clone, creating the clone (bounded) on first sight. Returns null when
   * the site is not specializable or no clone budget remains.
   */
  private Expr trySpecializeCall(OptCtx ctx, App a, List<BindGroup> pending, Scope scope) {
    TopFun hof = tops.get(a.fun().key());
    if (hof == null || a.args().size() != hof.closure().args().size()) {
      return null;
    }
    Map<Integer, FunSpec> mapping = new TreeMap<>();
    for (int i = 0; i < a.args().size(); i++) {
      Arg arg = a.args().get(i);
      if (arg instanceof VarArg v) {
        TopFun fun = tops.get(v.id().key());
        if (fun != null) {
          mapping.put(i, new FunSpec.Known(v.id().key()));
        } else {
          LamDef lam = scope.lams.get(v.id().key());
          if (lam != null) {
            mapping.put(i, new FunSpec.Lam(lam));
          } else {
            PapDef pap = scope.paps.get(v.id().key());
            if (pap != null) {
              mapping.put(i, new FunSpec.Pap(pap));
            } else {
              BoxDef box = scope.boxes.get(v.id().key());
              if (box != null) {
                mapping.put(i, new FunSpec.Box(box));
              }
            }
          }
        }
      }
    }
    if (mapping.isEmpty()) {
      return null;
    }
    // See Note [Single-pass specialization mapping census]: one linear
    // pass over the mapping answers all three shape questions, replacing
    // three stream pipelines (each allocating its own pipeline and
    // spliterator per call site) with a single indexed walk.
    boolean hasBox = false;
    boolean hasLam = false;
    boolean hasPap = false;
    for (FunSpec s : mapping.values()) {
      if (s instanceof FunSpec.Box) {
        hasBox = true;
      } else if (s instanceof FunSpec.Lam) {
        hasLam = true;
      } else if (s instanceof FunSpec.Pap) {
        hasPap = true;
      }
    }
    // A fully-mapped site still yields a callable clone when a lambda, PAP,
    // or box position carries local variables as extra formals (the thunk
    // hazard is only the all-known shape, which cloneShape independently
    // refuses via its empty-formals guard). See Note [Local function
    // specialization].
    if (mapping.size() >= hof.closure().args().size() && !hasBox && !hasLam && !hasPap) {
      return null;
    }
    if (hasLam || hasPap || hasBox) {
      for (Map.Entry<Integer, FunSpec> en : mapping.entrySet()) {
        if (en.getValue() instanceof FunSpec.Lam lam
            && !lamShadowIntact(lam.lam(), scope)) {
          return null;
        }
        if (en.getValue() instanceof FunSpec.Pap pap
            && !papShadowIntact(pap.pap(), scope)) {
          return null;
        }
        if (en.getValue() instanceof FunSpec.Box box
            && !boxShadowIntact(box.box(), scope)) {
          return null;
        }
      }
    }
    ctx.recordMatch(NAME,
        hasBox ? "box-fun-arg" : hasPap ? "pap-fun-arg" : hasLam ? "lam-fun-arg" : "hof-call");
    Expr specialized = specializeWithMapping(ctx, a, hof, mapping, pending, scope, hasBox
        ? "apply-box-clone" : hasPap ? "apply-pap-clone" : hasLam ? "apply-lam-clone" : "apply-clone");
    if (specialized != null) {
      return specialized;
    }
    if (!hasBox) {
      return null;
    }
    // See Note [Single-pass specialization mapping census]: the box-free
    // fallback mapping is built in the same single pass, answering its
    // own shape questions inline instead of paying a removeIf plus three
    // more stream pipelines.
    Map<Integer, FunSpec> fallback = new TreeMap<>();
    boolean fallbackLam = false;
    boolean fallbackPap = false;
    boolean fallbackKnown = false;
    for (Map.Entry<Integer, FunSpec> en : mapping.entrySet()) {
      FunSpec s = en.getValue();
      if (s instanceof FunSpec.Box) {
        continue;
      }
      fallback.put(en.getKey(), s);
      if (s instanceof FunSpec.Lam) {
        fallbackLam = true;
      } else if (s instanceof FunSpec.Pap) {
        fallbackPap = true;
      } else if (s instanceof FunSpec.Known) {
        fallbackKnown = true;
      }
    }
    if (fallback.isEmpty() || !(fallbackLam || fallbackPap || fallbackKnown)) {
      return null;
    }
    ctx.recordMatch(NAME,
        fallbackPap ? "pap-fun-arg" : fallbackLam ? "lam-fun-arg" : "hof-call");
    return specializeWithMapping(ctx, a, hof, fallback, pending, scope,
        fallbackPap ? "apply-pap-clone" : fallbackLam ? "apply-lam-clone" : "apply-clone");
  }

  /**
   * Build (or reuse) the clone for {@code (hof, mapping)} and rewrite the
   * call site to it. Returns null when the layout is impossible or the
   * clone cannot be synthesized. See Note [Box actual specialization].
   */
  private Expr specializeWithMapping(OptCtx ctx, App a, TopFun hof,
      Map<Integer, FunSpec> mapping, List<BindGroup> pending, Scope scope, String rewriteName) {
    String mapKey = hof.bind().binder().id().key() + "|" + mapping;
    String cloneKey = cloneForMapping.get(mapKey);
    if (cloneKey == null) {
      if (clonesPerHof.getOrDefault(hof.bind().binder().id().key(), 0) >= cloneCapFor(hof)
          || totalClones >= MAX_TOTAL_CLONES) {
        return null;
      }
      cloneKey = makeClone(ctx, hof, mapping, pending);
      if (cloneKey == null) {
        return null;
      }
    }
    CloneShape shape = cloneShape(hof, mapping);
    if (shape == null) {
      return null;
    }
    // Pre-sized: one entry per call argument at most (see Note [B3 Opt
    // Pass Throughput]).
    List<Arg> callArgs = new ArrayList<>(a.args().size());
    for (int i = 0; i < a.args().size(); i++) {
      FunSpec spec = mapping.get(i);
      if (spec instanceof FunSpec.Known) {
        continue;
      }
      if (spec instanceof FunSpec.Lam
          || spec instanceof FunSpec.Pap
          || spec instanceof FunSpec.Box) {
        for (CloneShape.Carried c : shape.lamFormals.get(i)) {
          if (c.owned()) {
            callArgs.add(new VarArg(c.binder().id()));
          }
        }
        continue;
      }
      callArgs.add(a.args().get(i));
    }
    TopFun clone = tops.get(cloneKey);
    if (clone == null || callArgs.size() != clone.closure().args().size()) {
      return null;
    }
    ctx.recordRewrite(NAME, rewriteName);
    return new App(clone.bind().binder().id(), List.copyOf(callArgs));
  }

  /**
   * The formal/call-argument layout of a clone. Carried lambda variables
   * become formals in mapping order; a variable shared by several lambda
   * positions is carried once (the owning position passes it, the others
   * share it). Any key collision between distinct variables (local keys
   * are reused across functions) fails closed.
   */
  private record CloneShape(List<Binder> formals, Map<Integer, List<Carried>> lamFormals) {
    /** One carried variable: only the owning position passes an argument. */
    record Carried(Binder binder, boolean owned) {}
  }

  /**
   * Compute the clone formal layout for {@code (hof, mapping)}. Returns
   * null when a carried key collides with a distinct variable or the
   * top-level namespace, captures a {@code no-escape} join point, or
   * names a kept formal (See Note [Local function specialization],
   * See Note [Carried-kept coincidence]). Binder snapshots come
   * from the lambda definition sites, so the layout is identical for
   * every call site sharing one mapping. Staged PAP positions carry
   * their PAP argument's local free variables the same way
   * (See Note [Staged PAP specialization]).
   */
  private CloneShape cloneShape(TopFun hof, Map<Integer, FunSpec> mapping) {
    Closure hc = hof.closure();
    // Pre-sized from the formal/mapping counts (see Note [B3 Opt Pass
    // Throughput]).
    List<Binder> formals = new ArrayList<>(hc.args().size());
    Map<Integer, List<CloneShape.Carried>> lamFormals = new HashMap<>((mapping.size() * 2) + 1);
    Map<String, Binder> added = new HashMap<>((hc.args().size() * 2) + 1);
    // Kept formal keys up front: a carried variable naming one can never
    // share the clone layout, whichever position the traversal meets
    // first (See Note [Carried-kept coincidence]).
    Set<String> keptKeys = new HashSet<>((hc.args().size() * 2) + 1);
    for (int i = 0; i < hc.args().size(); i++) {
      if (!mapping.containsKey(i)) {
        keptKeys.add(hc.args().get(i).id().key());
      }
    }
    for (int i = 0; i < hc.args().size(); i++) {
      FunSpec spec = mapping.get(i);
      if (spec instanceof FunSpec.Known) {
        continue;
      }
      if (spec instanceof FunSpec.Lam lam) {
        List<CloneShape.Carried> extra =
            carryVars(lam.lam().freeBinders(), formals, added, keptKeys);
        if (extra == null) {
          return null;
        }
        lamFormals.put(i, extra);
        continue;
      }
      if (spec instanceof FunSpec.Pap pap) {
        List<CloneShape.Carried> extra =
            carryVars(pap.pap().carriedBinders(), formals, added, keptKeys);
        if (extra == null) {
          return null;
        }
        lamFormals.put(i, extra);
        continue;
      }
      if (spec instanceof FunSpec.Box box) {
        List<CloneShape.Carried> extra =
            carryVars(box.box().carriedBinders(), formals, added, keptKeys);
        if (extra == null) {
          return null;
        }
        lamFormals.put(i, extra);
        continue;
      }
      Binder kept = hc.args().get(i);
      Binder prev = added.get(kept.id().key());
      if (prev == null) {
        added.put(kept.id().key(), kept);
        formals.add(kept);
      } else if (prev != kept) {
        return null;
      }
    }
    if (formals.isEmpty()) {
      return null;
    }
    return new CloneShape(List.copyOf(formals), Map.copyOf(lamFormals));
  }

  /**
   * Carry one mapping position's variables into the clone formal layout.
   * Returns the position's carried list, or null when a carried key
   * collides with the top-level namespace, a {@code no-escape} capture,
   * a distinct variable, or a kept formal (See Note [Local function
   * specialization], See Note [Carried-kept coincidence]).
   */
  private List<CloneShape.Carried> carryVars(Map<String, Binder> carried,
      List<Binder> formals, Map<String, Binder> added, Set<String> keptKeys) {
    List<CloneShape.Carried> extra = new ArrayList<>();
    for (Map.Entry<String, Binder> en : carried.entrySet()) {
      Binder fb = en.getValue();
      if (taken.contains(fb.id().key()) || noEscapeKeys.contains(fb.id().key())) {
        return null;
      }
      if (keptKeys.contains(fb.id().key())) {
        return null;
      }
      Binder prev = added.get(fb.id().key());
      if (prev == null) {
        added.put(fb.id().key(), fb);
        formals.add(fb);
        extra.add(new CloneShape.Carried(fb, true));
      } else if (prev == fb) {
        extra.add(new CloneShape.Carried(fb, false));
      } else {
        return null;
      }
    }
    return List.copyOf(extra);
  }

  /**
   * True when every definition-site binder of the lambda's free variables
   * is still the innermost binder for its key at the use site (no
   * shadowing between the lambda definition and the call, which would pass
   * the wrong values).
   */
  private static boolean lamShadowIntact(LamDef lam, Scope scope) {
    for (Map.Entry<String, Binder> en : lam.freeBinders().entrySet()) {
      if (scope.binders.get(en.getKey()) != en.getValue()) {
        return false;
      }
    }
    return true;
  }

  /**
   * True when every definition-site binder of the PAP argument's local
   * variables is still the innermost binder for its key at the use site
   * (no shadowing between the PAP definition and the call, which would
   * pass the wrong values). See Note [Staged PAP specialization].
   */
  private static boolean papShadowIntact(PapDef pap, Scope scope) {
    for (Map.Entry<String, Binder> en : pap.carriedBinders().entrySet()) {
      if (scope.binders.get(en.getKey()) != en.getValue()) {
        return false;
      }
    }
    return true;
  }

  /**
   * True when the box and every carried field still name their
   * definition-site binders at the use site, and no local binding
   * shadows a directly-referenced (top-level or external) field key.
   * See Note [Box actual specialization].
   */
  private static boolean boxShadowIntact(BoxDef box, Scope scope) {
    if (scope.binders.get(box.bind().binder().id().key()) != box.bind().binder()) {
      return false;
    }
    for (Map.Entry<String, Binder> en : box.carriedBinders().entrySet()) {
      if (scope.binders.get(en.getKey()) != en.getValue()) {
        return false;
      }
    }
    for (String key : box.directKeys()) {
      if (scope.binders.containsKey(key)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Synthesize one clone for {@code (hof, mapping)} and queue it in
   * {@code pending}. Returns the clone's top-level key, or null when the
   * rewrite cannot be performed soundly (substitution refused, oversized
   * body, uncaptured free variables, or no fresh identity).
   */
  private String makeClone(
      OptCtx ctx, TopFun hof, Map<Integer, FunSpec> mapping, List<BindGroup> pending) {
    Closure hc = hof.closure();
    if (countNodes(hc.body()) > MAX_HOF_BODY_NODES) {
      return null;
    }
    CloneShape shape = cloneShape(hof, mapping);
    if (shape == null) {
      return null;
    }
    Map<String, Arg> sub = new LinkedHashMap<>();
    Set<String> droppedFormals = new HashSet<>();
    for (int i = 0; i < hc.args().size(); i++) {
      FunSpec spec = mapping.get(i);
      if (spec instanceof FunSpec.Known k) {
        TopFun fun = tops.get(k.topKey());
        if (fun == null) {
          return null;
        }
        sub.put(hc.args().get(i).id().key(), new VarArg(fun.bind().binder().id()));
        droppedFormals.add(hc.args().get(i).id().key());
      } else if (spec instanceof FunSpec.Lam
          || spec instanceof FunSpec.Pap
          || spec instanceof FunSpec.Box) {
        droppedFormals.add(hc.args().get(i).id().key());
      }
    }
    if (droppedFormals.size() != mapping.size() || droppedFormals.isEmpty()) {
      return null;
    }
    Expr body = sub.isEmpty() ? hc.body() : Substitution.apply(sub, hc.body());
    if (body == null) {
      return null;
    }
    Set<String> carriedKeys = new HashSet<>();
    for (List<CloneShape.Carried> extras : shape.lamFormals().values()) {
      for (CloneShape.Carried c : extras) {
        carriedKeys.add(c.binder().id().key());
      }
    }
    Set<String> keptKeys = new HashSet<>();
    for (Binder fb : shape.formals()) {
      if (!carriedKeys.contains(fb.id().key())) {
        keptKeys.add(fb.id().key());
      }
    }
    // Mint the clone identity early so self-recursive HOF calls thread
    // directly to the clone (See Note [Self-recursive HOF specialization]).
    // A mint consumed by a later refusal only gaps the name sequence.
    Ident cloneId = freshCloneIdent(hof.bind().binder().id().name());
    if (cloneId == null) {
      return null;
    }
    body = rewriteSelfCalls(body, hof, mapping, shape, cloneId, droppedFormals);
    if (body == null) {
      return null;
    }
    for (int i = 0; i < hc.args().size(); i++) {
      FunSpec spec = mapping.get(i);
      if (spec instanceof FunSpec.Lam lam) {
        body = betaReplaceLam(body, hc.args().get(i).id().key(), lam.lam(), droppedFormals,
            carriedKeys, keptKeys, shape.formals());
        if (body == null) {
          return null;
        }
      } else if (spec instanceof FunSpec.Pap pap) {
        body = betaReplacePap(body, hc.args().get(i).id().key(), pap.pap(), droppedFormals,
            carriedKeys, keptKeys, shape.formals());
        if (body == null) {
          return null;
        }
      } else if (spec instanceof FunSpec.Box box) {
        body = betaReplaceBox(body, hc.args().get(i).id().key(), box.box(), droppedFormals,
            carriedKeys, shape.formals());
        if (body == null) {
          return null;
        }
      }
    }
    if (countNodes(body) > 2 * MAX_HOF_BODY_NODES) {
      return null;
    }
    Set<String> avoid = new HashSet<>(taken);
    collectLocalKeys(body, avoid);
    for (Binder k : shape.formals()) {
      avoid.add(k.id().key());
    }
    body = betaReduceWrappers(body, avoid);
    if (body == null) {
      return null;
    }
    // Drop staging bindings that beta completion orphaned inside the clone
    // itself (See Note [Clone-body dead-bind pruning]).
    body = deepPruneDeadBinds(body);
    // Compute exact nested free-variable closures for the finished clone
    // body, declining when an outer local is uncaptured at its let point
    // (See Note [Exact clone free-variable closures]).
    body = exactCloneFrees(body, shape.formals(), cloneId);
    if (body == null) {
      return null;
    }
    // Top-level closures may never carry free local variables; fail closed if
    // any specialization left an unbound local reference in the clone body.
    // See Note [Strict clone FV closedness]: the same gate now also refuses
    // any referenced key that is neither bound inside the clone, a known
    // top-level bind, an external, nor the clone itself -- exactly the
    // JstgVerify Rule 3 top-level closedness contract -- and the minted
    // clone's free list is scrubbed to entries still referenced in the
    // finished body (non-local entries resolve top-level and never capture).
    Map<String, Integer> formalBound = new HashMap<>((shape.formals().size() * 2) + 1);
    for (Binder fb : shape.formals()) {
      scopeAdd(formalBound, fb.id().key());
    }
    LinkedHashSet<String> unboundLocals = new LinkedHashSet<>();
    collectUsedKeys(body, formalBound, unboundLocals, new LinkedHashMap<>());
    if (!unboundLocals.isEmpty()) {
      return null;
    }
    Set<String> danglingRefs = new HashSet<>();
    collectDanglingRefs(body, new HashMap<>(formalBound), danglingRefs);
    for (String k : danglingRefs) {
      if (!k.equals(cloneId.key()) && !tops.containsKey(k) && !extKeys.contains(k)) {
        return null;
      }
    }
    List<Ident> cloneFree = new ArrayList<>(hc.free().size());
    for (Ident f : hc.free()) {
      if (f.isLocal() && danglingRefs.contains(f.key())) {
        cloneFree.add(f);
      }
    }
    boolean selfRec =
        PeepholeLicmPass.occursFree(body, cloneId.key(), new HashSet<>());
    Closure clone = new Closure(hc.update(), hc.ccs(), List.copyOf(cloneFree),
        shape.formals(), body, hc.typeReps(), hc.deadEnd());
    Bind cloneBind = new Bind(
        new Binder(cloneId, hof.bind().binder().reps(), false), clone);
    pending.add(new BindGroup(selfRec, List.of(cloneBind)));
    mintedClones.add(cloneId.key());
    tops.put(cloneId.key(), new TopFun(cloneBind, clone, !selfRec));
    taken.add(cloneId.key());
    totalClones++;
    bumpCloneCount(hof.bind());
    String mapKey = hof.bind().binder().id().key() + "|" + mapping;
    cloneForMapping.put(mapKey, cloneId.key());
    ctx.recordRewrite(NAME, "specialize-clone");
    return cloneId.key();
  }

  /*
   * Note [Self-recursive HOF specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A recursive higher-order loop threads its function parameter through
   * its own recursive calls (for example an accumulator loop applying a
   * step function each iteration). After the known/lambda/PAP/box
   * substitution the clone drops the specialized formal, so a recursive
   * site still naming it would dangle -- and the beta guards rightly veto
   * a formal occurring as a call argument. Instead {@link #rewriteSelfCalls}
   * runs first: every saturated self-call carrying the same mapping (known
   * positions already substituted to the target function, lambda/PAP/box
   * positions still naming the dropped formal) is rewritten to call the
   * freshly minted clone with the clone's own argument layout (specialized
   * positions carried or skipped exactly as at external call sites, kept
   * positions passed through). Self-calls carrying a different function
   * are left generic; a kept position naming a dropped formal fails the
   * clone (it would be unbound). Carried keys bound anywhere in the HOF
   * body fail the clone (capture, exactly like the beta guards). The clone
   * lands {@code rec} when it references itself, so wrapper inlining never
   * unrolls it and the next fixpoint round repairs its flags.
   */

  /*
   * Note [Clone-body dead-bind pruning]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Beta completion can orphan bindings inside the clone body itself: a
   * staging {@code let} the HOF body wrapped around a specialized use (for
   * example a case-unboxed accumulator box built once per iteration whose
   * uses all folded) is dead once its uses complete, exactly like the
   * call-site staging boxes of Note [Dead constructor-box pruning]. The
   * call-site {@link #dropDeadBinds} sweep never visits clone bodies (they
   * are synthesized, not rebuilt lets), so {@link #deepPruneDeadBinds}
   * applies the same unticked-closure/unticked-box rule bottom-up over the
   * finished clone body after wrapper reduction. Ticked bindings, recursive
   * groups, and referenced bindings are kept; stale {@code free} entries
   * are scrubbed so {@link JstgVerify} stays exact.
   */

  /**
   * Rewrite saturated self-recursive {@code App(hof, args)} sites in
   * {@code body} to {@code App(cloneId, cloneArgs)} when they carry the
   * same mapping the clone was built for. Returns null (fail closed) when
   * a kept position would dangle on a dropped formal, or when the
   * retarget argument count drifts from the clone layout. Sites with a
   * divergent function stay generic. See Note [Self-recursive HOF
   * specialization], See Note [Carried-kept coincidence].
   */
  private Expr rewriteSelfCalls(Expr body, TopFun hof, Map<Integer, FunSpec> mapping,
      CloneShape shape, Ident cloneId, Set<String> droppedFormals) {
    String hofKey = hof.bind().binder().id().key();
    Closure hc = hof.closure();
    // Pre-sized from the mapping count (see Note [B3 Opt Pass Throughput]).
    Map<Integer, String> formalKeys = new HashMap<>((mapping.size() * 2) + 1);
    Map<Integer, String> knownTargets = new HashMap<>((mapping.size() * 2) + 1);
    for (Map.Entry<Integer, FunSpec> en : mapping.entrySet()) {
      int i = en.getKey();
      if (en.getValue() instanceof FunSpec.Known k) {
        knownTargets.put(i, k.topKey());
      } else {
        formalKeys.put(i, hc.args().get(i).id().key());
      }
    }
    return selfCall(body, hofKey, hc.args().size(), formalKeys, knownTargets,
        shape, cloneId, droppedFormals, new HashSet<>());
  }

  /** One self-call rewrite traversal (null fails the clone). */
  private static Expr selfCall(Expr e, String hofKey, int arity,
      Map<Integer, String> formalKeys, Map<Integer, String> knownTargets,
      CloneShape shape, Ident cloneId, Set<String> dropped, Set<String> bound) {
    if (e instanceof App a) {
      // Hoisted callee key: one accessor call per site instead of one per
      // gate (see Note [B3 Opt Pass Throughput]).
      String funKey = a.fun().key();
      if (!bound.contains(funKey) && funKey.equals(hofKey)) {
        if (a.args().size() != arity) {
          return e;
        }
        List<Arg> cloneArgs = new ArrayList<>(a.args().size());
        for (int i = 0; i < a.args().size(); i++) {
          Arg arg = a.args().get(i);
          if (knownTargets.containsKey(i)) {
            if (!(arg instanceof VarArg v) || !v.id().key().equals(knownTargets.get(i))) {
              return e;
            }
            continue;
          }
          if (formalKeys.containsKey(i)) {
            if (!(arg instanceof VarArg v) || !v.id().key().equals(formalKeys.get(i))) {
              return e;
            }
            for (CloneShape.Carried c : shape.lamFormals().getOrDefault(i, List.of())) {
              if (c.owned()) {
                cloneArgs.add(new VarArg(c.binder().id()));
              }
            }
            continue;
          }
          if (arg instanceof VarArg v && dropped.contains(v.id().key())) {
            return null;
          }
          cloneArgs.add(arg);
        }
        // See Note [Carried-kept coincidence]: the retarget must match
        // the clone layout exactly. Any drift fails the clone instead of
        // synthesizing an arity-wrong call the batch driver must refuse.
        if (cloneArgs.size() != shape.formals().size()) {
          return null;
        }
        return new App(cloneId, List.copyOf(cloneArgs));
      }
      return e;
    }
    if (e instanceof ConE || e instanceof OpE || e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = selfCall(c.scrut(), hofKey, arity, formalKeys, knownTargets,
          shape, cloneId, dropped, bound);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = selfCall(a.rhs(), hofKey, arity, formalKeys, knownTargets,
            shape, cloneId, dropped, alt);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      Set<String> group = new HashSet<>();
      for (Bind b : l.binds()) {
        group.add(b.binder().id().key());
      }
      if (group.contains(hofKey) && !bound.contains(hofKey)) {
        return e;
      }
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        rhsScope.addAll(group);
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder fa : c.args()) {
            inner.add(fa.id().key());
          }
          Expr rhs = selfCall(c.body(), hofKey, arity, formalKeys, knownTargets,
              shape, cloneId, dropped, inner);
          if (rhs == null) {
            return null;
          }
          changed |= rhs != c.body();
          binds.add(rhs == c.body() ? b : new Bind(b.binder(), new Closure(c.update(),
              c.ccs(), c.free(), c.args(), rhs, c.typeReps(), c.deadEnd())));
        } else {
          binds.add(b);
        }
      }
      Expr be = selfCall(l.body(), hofKey, arity, formalKeys, knownTargets,
          shape, cloneId, dropped, union(bound, group));
      if (be == null) {
        return null;
      }
      changed |= be != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be) : e;
    }
    if (e instanceof TickE t) {
      Expr be = selfCall(t.body(), hofKey, arity, formalKeys, knownTargets,
          shape, cloneId, dropped, bound);
      return be == null ? null : (be == t.body() ? e : new TickE(t.tick(), be));
    }
    return e;
  }

  /**
   * Bottom-up dead-bind sweep over a finished clone body: every
   * non-recursive {@code let} is rebuilt children-first, then pruned with
   * the same unticked-closure/unticked-box rule as {@link #dropDeadBinds}.
   * See Note [Clone-body dead-bind pruning].
   */
  private static Expr deepPruneDeadBinds(Expr e) {
    if (e instanceof CaseE c) {
      Expr scrut = deepPruneDeadBinds(c.scrut());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = deepPruneDeadBinds(a.rhs());
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure c) {
          Expr rhs = deepPruneDeadBinds(c.body());
          if (rhs != c.body()) {
            nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), rhs, c.typeReps(), c.deadEnd()));
          }
        }
        binds.add(nb);
        changed |= nb != b;
      }
      Expr body = deepPruneDeadBinds(l.body());
      changed |= body != l.body();
      LetE rebuilt = changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
      if (!rebuilt.rec()) {
        return dropDeadBinds(rebuilt);
      }
      return rebuilt;
    }
    if (e instanceof TickE t) {
      Expr body = deepPruneDeadBinds(t.body());
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    return e;
  }

  /** Collect every binder key bound anywhere under {@code e}. */
  private static void collectBoundKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectBoundKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectBoundKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (Binder fa : c.args()) {
            out.add(fa.id().key());
          }
          collectBoundKeys(c.body(), out);
        }
      }
      collectBoundKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectBoundKeys(t.body(), out);
    }
  }

  /** True when {@code args} carry a free value use of {@code key}. */
  private static boolean argsUseKey(List<Arg> args, String key, Set<String> bound) {
    if (args == null) {
      return false;
    }
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !bound.contains(v.id().key())
          && v.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Collect the argument lists of every free {@code App(formalKey, args)}
   * site. Returns false when any free occurrence is not a saturated call:
   * value uses in any argument position (calls, constructors, primops,
   * constructor right-hand sides) or arity mismatches veto the rewrite.
   */
  private static boolean collectCallSites(Expr e, String key, int arity,
      List<List<Arg>> sites, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        if (a.args().size() != arity) {
          return false;
        }
        sites.add(a.args());
        return true;
      }
      return !argsUseKey(a.args(), key, bound);
    }
    if (e instanceof ConE c) {
      return !argsUseKey(c.args(), key, bound);
    }
    if (e instanceof OpE o) {
      return !argsUseKey(o.args(), key, bound);
    }
    if (e instanceof LitE) {
      return true;
    }
    if (e instanceof CaseE c) {
      if (!collectCallSites(c.scrut(), key, arity, sites, bound)) {
        return false;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (!collectCallSites(a.rhs(), key, arity, sites, alt)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder fa : cl.args()) {
            inner.add(fa.id().key());
          }
          if (!collectCallSites(cl.body(), key, arity, sites, inner)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsUseKey(cr.args(), key, rhsScope)) {
            return false;
          }
        }
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      return collectCallSites(l.body(), key, arity, sites, bodyScope);
    }
    if (e instanceof TickE t) {
      return collectCallSites(t.body(), key, arity, sites, bound);
    }
    return true;
  }

  /**
   * Beta-reduce every free call of the specialized formal {@code formalKey}
   * with the lambda body: {@code App(g, rest)} becomes the lambda body
   * with formals bound to {@code rest}. Returns null (fail closed, generic
   * call kept) on any value use of the formal, any arity mismatch, any
   * reference from the lambda body to a dropped or kept formal (which would
   * resolve to the wrong variable after insertion), too many call sites,
   * capture of a carried variable by an HOF binder, or any substitution
   * refusal. Nested {@code free} lists gain the carried variables and lose
   * stale dropped-formal entries (See Note [Local function
   * specialization]).
   */
  private Expr betaReplaceLam(Expr body, String formalKey, LamDef lam,
      Set<String> droppedFormals, Set<String> carriedKeys, Set<String> keptKeys,
      List<Binder> newFormals) {
    Closure lc = lam.closure();
    if (countNodes(lc.body()) > MAX_LAM_BODY_NODES) {
      return null;
    }
    Set<String> hofBound = new HashSet<>();
    collectBoundKeys(body, hofBound);
    for (String ck : carriedKeys) {
      if (hofBound.contains(ck)) {
        return null;
      }
    }
    for (String dropped : droppedFormals) {
      if (PeepholeLicmPass.occursFree(lc.body(), dropped, new HashSet<>())) {
        return null;
      }
    }
    for (String kept : keptKeys) {
      if (PeepholeLicmPass.occursFree(lc.body(), kept, new HashSet<>())) {
        return null;
      }
    }
    List<List<Arg>> siteArgs = new ArrayList<>();
    if (!collectCallSites(body, formalKey, lc.args().size(), siteArgs, new HashSet<>())) {
      return null;
    }
    if (siteArgs.size() > MAX_LAM_CALL_SITES) {
      return null;
    }
    Map<String, Ident> newIdents = new LinkedHashMap<>();
    for (Binder fb : newFormals) {
      newIdents.put(fb.id().key(), fb.id());
    }
    Expr out = betaAll(body, formalKey, lc, droppedFormals, new HashSet<>());
    if (out == null) {
      return null;
    }
    Set<String> skip = new HashSet<>(taken);
    skip.addAll(extKeys);
    return repairFree(out, newIdents, droppedFormals, skip, new HashSet<>());
  }

  /**
   * Complete every free call of the specialized formal {@code formalKey}
   * with a staged partial application: {@code App(g, rest)} becomes the
   * saturated direct call {@code App(F, carried ++ rest)}. Returns null
   * (fail closed, generic call kept) on any value use of the formal, any
   * rest-arity mismatch (the staged PAP must saturate exactly), any
   * reference from the PAP arguments to a dropped or kept formal (which
   * would resolve to the wrong variable after insertion), too many call
   * sites, or capture of a carried variable by an HOF binder. Nested
   * {@code free} lists gain the carried variables and lose stale
   * dropped-formal entries (See Note [Staged PAP specialization]).
   */
  private Expr betaReplacePap(Expr body, String formalKey, PapDef pap,
      Set<String> droppedFormals, Set<String> carriedKeys, Set<String> keptKeys,
      List<Binder> newFormals) {
    TopFun fun = tops.get(pap.funKey());
    if (fun == null || !isFunction(fun.closure())) {
      return null;
    }
    int missing = fun.closure().args().size() - pap.partialArgs().size();
    if (missing <= 0) {
      return null;
    }
    Set<String> hofBound = new HashSet<>();
    collectBoundKeys(body, hofBound);
    for (String ck : carriedKeys) {
      if (hofBound.contains(ck)) {
        return null;
      }
    }
    for (Arg parg : pap.partialArgs()) {
      if (parg instanceof VarArg v) {
        if (droppedFormals.contains(v.id().key()) || keptKeys.contains(v.id().key())) {
          return null;
        }
      }
    }
    List<List<Arg>> siteArgs = new ArrayList<>();
    if (!collectCallSites(body, formalKey, missing, siteArgs, new HashSet<>())) {
      return null;
    }
    if (siteArgs.size() > MAX_LAM_CALL_SITES) {
      return null;
    }
    Map<String, Ident> newIdents = new LinkedHashMap<>();
    for (Binder fb : newFormals) {
      newIdents.put(fb.id().key(), fb.id());
    }
    // Local PAP arguments resolve to the clone's carried formals (kept and
    // dropped references were vetoed above, and layout collisions fail
    // closed in cloneShape, so every surviving local key is carried).
    List<Arg> prefix = new ArrayList<>(pap.partialArgs().size());
    for (Arg parg : pap.partialArgs()) {
      if (parg instanceof VarArg v && v.id().isLocal()) {
        Ident carried = newIdents.get(v.id().key());
        if (carried == null) {
          return null;
        }
        prefix.add(new VarArg(carried));
      } else {
        prefix.add(parg);
      }
    }
    Expr out = betaAllPap(body, formalKey, fun.bind().binder().id(), prefix, droppedFormals,
        new HashSet<>());
    if (out == null) {
      return null;
    }
    Set<String> skip = new HashSet<>(taken);
    skip.addAll(extKeys);
    return repairFree(out, newIdents, droppedFormals, skip, new HashSet<>());
  }

  /**
   * Replace every free {@code App(formalKey, rest)} site with the saturated
   * direct call {@code App(fun, prefix ++ rest)}, in one traversal. Value
   * uses of the formal veto the rewrite (null); bound occurrences are left
   * for their shadower. Mirrors {@link #betaAll} for staged PAP arguments
   * (See Note [Staged PAP specialization]).
   */
  private static Expr betaAllPap(Expr e, String key, Ident fun, List<Arg> prefix,
      Set<String> dropped, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        for (Arg r : a.args()) {
          if (r instanceof VarArg v && dropped.contains(v.id().key())) {
            return null;
          }
        }
        List<Arg> full = new ArrayList<>(prefix.size() + a.args().size());
        full.addAll(prefix);
        full.addAll(a.args());
        return new App(fun, List.copyOf(full));
      }
      return argsUseKey(a.args(), key, bound) ? null : e;
    }
    if (e instanceof ConE c) {
      return argsUseKey(c.args(), key, bound) ? null : e;
    }
    if (e instanceof OpE o) {
      return argsUseKey(o.args(), key, bound) ? null : e;
    }
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = betaAllPap(c.scrut(), key, fun, prefix, dropped, bound);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = betaAllPap(a.rhs(), key, fun, prefix, dropped, alt);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      Set<String> group = new HashSet<>();
      for (Bind b : l.binds()) {
        group.add(b.binder().id().key());
      }
      // Binder keys are unique within one function, so a nested binder can
      // never shadow the HOF formal; the guard below is defense-in-depth
      // (fail closed on unexpected input).
      if (group.contains(key) && !bound.contains(key)) {
        return e;
      }
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        rhsScope.addAll(group);
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder fa : c.args()) {
            inner.add(fa.id().key());
          }
          Expr rhs = betaAllPap(c.body(), key, fun, prefix, dropped, inner);
          if (rhs == null) {
            return null;
          }
          changed |= rhs != c.body();
          binds.add(rhs == c.body() ? b : new Bind(b.binder(), new Closure(c.update(),
              c.ccs(), c.free(), c.args(), rhs, c.typeReps(), c.deadEnd())));
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsUseKey(cr.args(), key, rhsScope)) {
            return null;
          }
          binds.add(b);
        } else {
          binds.add(b);
        }
      }
      Expr be = betaAllPap(l.body(), key, fun, prefix, dropped, union(bound, group));
      if (be == null) {
        return null;
      }
      changed |= be != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be) : e;
    }
    if (e instanceof TickE t) {
      Expr be = betaAllPap(t.body(), key, fun, prefix, dropped, bound);
      return be == null ? null : (be == t.body() ? e : new TickE(t.tick(), be));
    }
    return e;
  }

  /**
   * Complete every free use of the specialized formal {@code formalKey}
   * with a constructor-allocated box argument: each {@code case} on the
   * formal folds against the known constructor, and a bare force of the
   * formal rebuilds the (already-evaluated) box. Any other value use of
   * the formal vetoes the rewrite (null), as does a use under a nested
   * closure (which could re-execute the allocation), a missing
   * constructor alternative, a use of the case binder in the folded
   * right-hand side, or a representation mismatch on a folded binder.
   * Nested {@code free} lists gain the carried fields and lose the
   * dropped formal (See Note [Box actual specialization]).
   */
  private Expr betaReplaceBox(Expr body, String formalKey, BoxDef box,
      Set<String> droppedFormals, Set<String> carriedKeys, List<Binder> newFormals) {
    Set<String> hofBound = new HashSet<>();
    collectBoundKeys(body, hofBound);
    for (String ck : carriedKeys) {
      if (hofBound.contains(ck)) {
        return null;
      }
    }
    for (Arg fa : box.fieldArgs()) {
      if (fa instanceof VarArg v && droppedFormals.contains(v.id().key())) {
        return null;
      }
    }
    Map<String, Ident> newIdents = new LinkedHashMap<>();
    for (Binder fb : newFormals) {
      newIdents.put(fb.id().key(), fb.id());
    }
    List<Arg> prefix = new ArrayList<>(box.fieldArgs().size());
    for (Arg fa : box.fieldArgs()) {
      if (fa instanceof VarArg v && v.id().isLocal()) {
        Ident carried = newIdents.get(v.id().key());
        if (carried == null) {
          return null;
        }
        prefix.add(new VarArg(carried));
      } else {
        prefix.add(fa);
      }
    }
    // uses[0] counts folded cases, uses[1] counts rebuilt forces; both are
    // bounded so one pathological body cannot bloat the clone.
    int[] uses = new int[2];
    Expr out = boxAll(
        body, formalKey, box.con(), prefix, box.carriedBinders(), new HashSet<>(), false, uses);
    if (out == null) {
      return null;
    }
    Set<String> skip = new HashSet<>(taken);
    skip.addAll(extKeys);
    return repairFree(out, newIdents, droppedFormals, skip, new HashSet<>());
  }

  /**
   * Replace every free use of the box formal {@code key} with the known
   * constructor, in one traversal: a {@code case} scrutinee (through any
   * profiling ticks) folds to the matching data alternative or the
   * default arm, and a nullary application (a strict force of the
   * already-evaluated box) rebuilds it. Any other occurrence vetoes the
   * rewrite (null), as does an occurrence under a nested closure, which
   * could re-execute the allocation once per entry. Bound occurrences
   * are left for their shadower. See Note [Box actual specialization].
   */
  private static Expr boxAll(Expr e, String key, Ident con, List<Arg> prefix,
      Map<String, Binder> carried, Set<String> bound, boolean underClosure, int[] uses) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        if (underClosure || !a.args().isEmpty()) {
          return null;
        }
        // A rebuilt force allocates once per execution; more than a couple
        // of them risks exceeding the one box this rewrite removes.
        if (++uses[1] > 2) {
          return null;
        }
        return new ConE(con, List.copyOf(prefix), List.of());
      }
      return argsUseKey(a.args(), key, bound) ? null : e;
    }
    if (e instanceof ConE c) {
      return argsUseKey(c.args(), key, bound) ? null : e;
    }
    if (e instanceof OpE o) {
      return argsUseKey(o.args(), key, bound) ? null : e;
    }
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = boxAll(c.scrut(), key, con, prefix, carried, bound, underClosure, uses);
      if (scrut == null) {
        return null;
      }
      Expr bare = scrut;
      List<String> ticks = new ArrayList<>();
      while (bare instanceof TickE t) {
        ticks.add(t.tick());
        bare = t.body();
      }
      if (bare instanceof ConE ce) {
        // Each fold consumes one case node, so the count bounds both the
        // added constructor nodes and any pathological fold chains.
        if (++uses[0] > 2 * MAX_LAM_CALL_SITES) {
          return null;
        }
        return foldBoxCase(c, ce, ticks, key, carried, bound, underClosure, uses, con, prefix);
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = boxAll(a.rhs(), key, con, prefix, carried, alt, underClosure, uses);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      Set<String> group = new HashSet<>();
      for (Bind b : l.binds()) {
        group.add(b.binder().id().key());
      }
      // Binder keys are unique within one function, so a nested binder can
      // never shadow the box formal; the guard below is defense-in-depth
      // (fail closed on unexpected input).
      if (group.contains(key) && !bound.contains(key)) {
        return e;
      }
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        rhsScope.addAll(group);
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder fa : c.args()) {
            inner.add(fa.id().key());
          }
          Expr rhs = boxAll(c.body(), key, con, prefix, carried, inner, true, uses);
          if (rhs == null) {
            return null;
          }
          changed |= rhs != c.body();
          binds.add(rhs == c.body() ? b : new Bind(b.binder(), new Closure(c.update(),
              c.ccs(), c.free(), c.args(), rhs, c.typeReps(), c.deadEnd())));
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsUseKey(cr.args(), key, rhsScope)) {
            return null;
          }
          binds.add(b);
        } else {
          binds.add(b);
        }
      }
      Expr be = boxAll(l.body(), key, con, prefix, carried, union(bound, group), underClosure, uses);
      if (be == null) {
        return null;
      }
      changed |= be != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be) : e;
    }
    if (e instanceof TickE t) {
      Expr be = boxAll(t.body(), key, con, prefix, carried, bound, underClosure, uses);
      return be == null ? null : (be == t.body() ? e : new TickE(t.tick(), be));
    }
    return e;
  }

  /**
   * Fold a {@code case} whose scrutinee is the known box constructor:
   * the matching data alternative substitutes its binders for the box
   * fields (representation-checked), and the default arm is taken only
   * when it binds nothing. A use of the case binder in the folded arm,
   * a missing alternative, a binder representation mismatch, or a
   * non-constructor field vetoes the rewrite (null). The folded arm is
   * re-driven through {@link #boxAll} for nested uses. Profiling ticks
   * around the scrutinee are preserved around the result.
   * See Note [Box actual specialization].
   */
  private static Expr foldBoxCase(CaseE c, ConE scrut, List<String> ticks, String key,
      Map<String, Binder> carried, Set<String> bound, boolean underClosure, int[] uses,
      Ident con, List<Arg> prefix) {
    Alt hit = null;
    Alt dflt = null;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null && a.con().key().equals(con.key())) {
        if (a.binders().size() == scrut.args().size()) {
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
    Expr rhs;
    if (hit != null) {
      Map<String, Arg> sub = new LinkedHashMap<>();
      for (int i = 0; i < chosen.binders().size(); i++) {
        Binder altBinder = chosen.binders().get(i);
        Arg field = scrut.args().get(i);
        if (!(field instanceof VarArg v) || !v.id().isLocal()) {
          return null;
        }
        Binder fieldBinder = carried.get(v.id().key());
        if (fieldBinder == null
            || fieldBinder.reps() == null
            || !fieldBinder.reps().equals(altBinder.reps())) {
          return null;
        }
        sub.put(altBinder.id().key(), field);
      }
      rhs = Substitution.apply(sub, chosen.rhs());
      if (rhs == null) {
        return null;
      }
    } else {
      if (!chosen.binders().isEmpty()) {
        return null;
      }
      rhs = chosen.rhs();
    }
    if (PeepholeLicmPass.occursFree(rhs, c.binder().id().key(), new HashSet<>())) {
      return null;
    }
    rhs = boxAll(rhs, key, con, prefix, carried, bound, underClosure, uses);
    if (rhs == null) {
      return null;
    }
    for (int i = ticks.size() - 1; i >= 0; i--) {
      rhs = new TickE(ticks.get(i), rhs);
    }
    return rhs;
  }

  /**
   * Replace every free {@code App(formalKey, args)} site with the lambda
   * body specialized to its arguments, in one traversal. Value uses of
   * the formal veto the rewrite (null), as do substitution refusals; bound
   * occurrences are left for their shadower.
   */
  private static Expr betaAll(Expr e, String key, Closure lam, Set<String> dropped,
      Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        Map<String, Arg> sub = new LinkedHashMap<>();
        for (int i = 0; i < lam.args().size(); i++) {
          Arg r = a.args().get(i);
          if (r instanceof VarArg v && dropped.contains(v.id().key())) {
            return null;
          }
          sub.put(lam.args().get(i).id().key(), r);
        }
        return Substitution.apply(sub, lam.body());
      }
      return argsUseKey(a.args(), key, bound) ? null : e;
    }
    if (e instanceof ConE c) {
      return argsUseKey(c.args(), key, bound) ? null : e;
    }
    if (e instanceof OpE o) {
      return argsUseKey(o.args(), key, bound) ? null : e;
    }
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = betaAll(c.scrut(), key, lam, dropped, bound);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = betaAll(a.rhs(), key, lam, dropped, alt);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      Set<String> group = new HashSet<>();
      for (Bind b : l.binds()) {
        group.add(b.binder().id().key());
      }
      // Binder keys are unique within one function, so a nested binder can
      // never shadow the HOF formal; the guard below is defense-in-depth
      // (fail closed on unexpected input).
      if (group.contains(key) && !bound.contains(key)) {
        return e;
      }
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        rhsScope.addAll(group);
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder fa : c.args()) {
            inner.add(fa.id().key());
          }
          Expr rhs = betaAll(c.body(), key, lam, dropped, inner);
          if (rhs == null) {
            return null;
          }
          changed |= rhs != c.body();
          binds.add(rhs == c.body() ? b : new Bind(b.binder(), new Closure(c.update(),
              c.ccs(), c.free(), c.args(), rhs, c.typeReps(), c.deadEnd())));
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsUseKey(cr.args(), key, rhsScope)) {
            return null;
          }
          binds.add(b);
        } else {
          binds.add(b);
        }
      }
      Expr be = betaAll(l.body(), key, lam, dropped, union(bound, group));
      if (be == null) {
        return null;
      }
      changed |= be != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be) : e;
    }
    if (e instanceof TickE t) {
      Expr be = betaAll(t.body(), key, lam, dropped, bound);
      return be == null ? null : (be == t.body() ? e : new TickE(t.tick(), be));
    }
    return e;
  }

  /** Union of a scope set with additional keys (fresh set). */
  private static Set<String> union(Set<String> base, Set<String> extra) {
    Set<String> out = new HashSet<>(base);
    out.addAll(extra);
    return out;
  }

  /**
   * Replace the first free {@code App(formalKey, rest)} site (matching
   * {@code rest} by identity) with {@code beta}. Value uses of the formal
   * in argument position veto the rewrite (null).
   */
  private static Expr replaceCallSite(Expr e, String key, List<Arg> rest, Expr beta) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        return beta;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return null;
        }
      }
      return e;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return null;
        }
      }
      return e;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return null;
        }
      }
      return e;
    }
    if (e instanceof CaseE c) {
      if (c.binder().id().key().equals(key)) {
        return e;
      }
      Expr scrut = replaceCallSite(c.scrut(), key, rest, beta);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        boolean shadowed = false;
        for (Binder b : a.binders()) {
          if (b.id().key().equals(key)) {
            shadowed = true;
          }
        }
        Expr rhs = shadowed ? a.rhs() : replaceCallSite(a.rhs(), key, rest, beta);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      boolean shadowed = false;
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(key)) {
          shadowed = true;
        }
      }
      if (shadowed) {
        return e;
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (!(b.rhs() instanceof Closure c)) {
          binds.add(b);
          continue;
        }
        boolean argShadow = false;
        for (Binder fa : c.args()) {
          if (fa.id().key().equals(key)) {
            argShadow = true;
          }
        }
        Expr rhs = argShadow ? c.body() : replaceCallSite(c.body(), key, rest, beta);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != c.body();
        binds.add(rhs == c.body() ? b : new Bind(b.binder(), new Closure(c.update(), c.ccs(),
            c.free(), c.args(), rhs, c.typeReps(), c.deadEnd())));
      }
      Expr be = replaceCallSite(l.body(), key, rest, beta);
      if (be == null) {
        return null;
      }
      changed |= be != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be) : e;
    }
    if (e instanceof TickE t) {
      Expr be = replaceCallSite(t.body(), key, rest, beta);
      return be == null ? null : (be == t.body() ? e : new TickE(t.tick(), be));
    }
    return e;
  }

  /**
   * Repair nested {@code free} lists after beta insertion: any closure
   * referencing an added formal key that is neither bound inside it nor
   * top-level/external must list it, per {@link JstgVerify} rule 3, and
   * stale dropped-formal entries are removed. The shadow set resets at
   * every closure to its own formals: enclosing lets and cases are outer
   * scope for the closure, never inner (See Note [Local function
   * specialization]).
   */
  private static Expr repairFree(Expr e, Map<String, Ident> newIdents,
      Set<String> dropped, Set<String> skip, Set<String> bound) {
    if (e instanceof App || e instanceof ConE || e instanceof OpE || e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = repairFree(c.scrut(), newIdents, dropped, skip, bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = repairFree(a.rhs(), newIdents, dropped, skip, alt);
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : e;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = b;
        if (b.rhs() instanceof Closure c) {
          Set<String> formals = new HashSet<>();
          for (Binder fa : c.args()) {
            formals.add(fa.id().key());
          }
          Expr body = repairFree(c.body(), newIdents, dropped, skip, formals);
          List<Ident> free = repairedFree(c, body, newIdents, dropped, skip, formals);
          if (body != c.body() || free != c.free()) {
            nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(), List.copyOf(free),
                c.args(), body, c.typeReps(), c.deadEnd()));
            changed = true;
          }
        }
        binds.add(nb);
      }
      Expr be = repairFree(l.body(), newIdents, dropped, skip, bound);
      changed |= be != l.body();
      return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be) : e;
    }
    if (e instanceof TickE t) {
      Expr be = repairFree(t.body(), newIdents, dropped, skip, bound);
      return be == t.body() ? e : new TickE(t.tick(), be);
    }
    return e;
  }

  /** The repaired {@code free} list for a closure after beta insertion. */
  private static List<Ident> repairedFree(Closure c, Expr body, Map<String, Ident> newIdents,
      Set<String> dropped, Set<String> skip, Set<String> formals) {
    List<Ident> free = new ArrayList<>();
    for (Ident f : c.free()) {
      if (!dropped.contains(f.key())) {
        free.add(f);
      }
    }
    Set<String> have = new HashSet<>();
    for (Ident f : free) {
      have.add(f.key());
    }
    for (Map.Entry<String, Ident> en : newIdents.entrySet()) {
      String key = en.getKey();
      if (have.contains(key) || skip.contains(key) || formals.contains(key)) {
        continue;
      }
      if (PeepholeLicmPass.occursFree(body, key, new HashSet<>(formals))) {
        free.add(en.getValue());
        have.add(key);
      }
    }
    return free.equals(c.free()) ? c.free() : List.copyOf(free);
  }

  /**
   * Beta-reduce small known wrappers in {@code body} to a fixpoint
   * (bounded by {@link #MAX_BETA_STEPS}). Each step inlines the first
   * eligible saturated call in pre-order; any failed substitution simply
   * ends the loop, leaving earlier steps in place.
   */
  private Expr betaReduceWrappers(Expr body, Set<String> avoid) {
    Expr cur = body;
    for (int i = 0; i < MAX_BETA_STEPS; i++) {
      Expr next = betaOnce(cur, avoid);
      if (next == null) {
        return cur;
      }
      cur = next;
    }
    return cur;
  }

  /** One beta-reduction step, or null when no eligible wrapper call exists. */
  private Expr betaOnce(Expr e, Set<String> avoid) {
    if (e instanceof App a) {
      Expr inlined = tryInlineWrapper(a, avoid);
      if (inlined != null) {
        return inlined;
      }
      return null;
    }
    if (e instanceof CaseE c) {
      // SDA-5 (Admission.emptyAltsDeadEnd): an empty-alternatives CaseE must
      // scrutinize a saturated top-level dead_end FUNCTION App directly.
      // Never inline a wrapper into an empty-alts scrutinee (replacing App
      // with LetE/CaseE/OpE would make Admission refuse the clone).
      if (!c.alts().isEmpty()) {
        Expr scrut = betaOnce(c.scrut(), avoid);
        if (scrut != null) {
          return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(c.alts()));
        }
      }
      for (int i = 0; i < c.alts().size(); i++) {
        Alt alt = c.alts().get(i);
        Expr rhs = betaOnce(alt.rhs(), avoid);
        if (rhs != null) {
          List<Alt> alts = new ArrayList<>(c.alts());
          alts.set(i, new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
          return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Expr rhs = betaOnce(c.body(), avoid);
          if (rhs != null) {
            List<Bind> binds = new ArrayList<>();
            for (Bind x : l.binds()) {
              binds.add(x == b ? new Bind(x.binder(), new Closure(c.update(), c.ccs(),
                  c.free(), c.args(), rhs, c.typeReps(), c.deadEnd())) : x);
            }
            return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), l.body());
          }
        }
      }
      Expr body = betaOnce(l.body(), avoid);
      if (body != null) {
        return new LetE(l.noEscape(), l.rec(), List.copyOf(l.binds()), body);
      }
      return null;
    }
    if (e instanceof TickE t) {
      Expr body = betaOnce(t.body(), avoid);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return null;
  }

  /**
   * Inline one saturated call to a small known wrapper. Returns the
   * inlined body, or null when the callee is not an eligible wrapper.
   */
  private Expr tryInlineWrapper(App a, Set<String> avoid) {
    TopFun g = tops.get(a.fun().key());
    if (g == null || !g.singleNonRec() || !isFunction(g.closure())) {
      return null;
    }
    if (a.args().size() != g.closure().args().size()) {
      return null;
    }
    Closure gc = g.closure();
    if (gc.deadEnd()) {
      return null;
    }
    if (countNodes(gc.body()) > MAX_WRAPPER_NODES) {
      return null;
    }
    if (PeepholeLicmPass.occursFree(gc.body(), g.bind().binder().id().key(), new HashSet<>())) {
      return null;
    }
    for (Ident f : gc.free()) {
      if (f.isLocal()) {
        return null;
      }
    }
    // Alpha-rename every bound local in the wrapper body (formals included)
    // to fresh hof_inl_ identities before substituting the actuals. Local
    // names reset per top-level function, so without this the inlined
    // binders would alias same-keyed clone locals sharing one Codegen slot.
    RenamedBody ren = alphaRenameLocals(gc, avoid);
    Map<String, Arg> sub = new LinkedHashMap<>();
    for (int i = 0; i < ren.args().size(); i++) {
      sub.put(ren.args().get(i).id().key(), a.args().get(i));
    }
    return Substitution.apply(sub, ren.body());
  }

  /** Wrapper body with all bound locals freshened, plus its renamed formals. */
  private record RenamedBody(List<Binder> args, Expr body) {}

  /**
   * Rename every bound local {@code Binder} in a wrapper closure (formals,
   * case binders, alt binders, let binders, nested closure formals) to a
   * fresh {@code hof_inl_} identity, rewriting all bound references and
   * nested {@code free} lists consistently. Shadowing is preserved exactly:
   * each binding occurrence mints its own fresh identity with scope-aware
   * reference resolution. Minted keys avoid {@code avoid} (clone body keys
   * plus previously minted names), so repeated inlinings stay pairwise
   * disjoint. Non-local binders are kept verbatim.
   */
  private RenamedBody alphaRenameLocals(Closure gc, Set<String> avoid) {
    Map<String, Ident> env = new LinkedHashMap<>();
    List<Binder> newArgs = new ArrayList<>(gc.args().size());
    for (Binder a : gc.args()) {
      if (a.id().isLocal()) {
        Ident fresh = freshInlIdent(avoid);
        env.put(a.id().key(), fresh);
        newArgs.add(new Binder(fresh, a.reps(), a.exported()));
      } else {
        newArgs.add(a);
      }
    }
    return new RenamedBody(List.copyOf(newArgs), renameExpr(gc.body(), env, avoid));
  }

  /** Fresh local identity disjoint from {@code avoid} (mutates the set). */
  private Ident freshInlIdent(Set<String> avoid) {
    for (int i = 0; ; i++) {
      String name = "hof_inl_" + (inlSeq + i);
      int ord = 3_000_000 + inlSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (avoid.add(id.key())) {
        inlSeq += i + 1;
        return id;
      }
    }
  }

  private static Ident renameIdent(Ident id, Map<String, Ident> env) {
    if (!id.isLocal()) {
      return id;
    }
    Ident fresh = env.get(id.key());
    return fresh != null ? fresh : id;
  }

  private static List<Arg> renameArgs(List<Arg> args, Map<String, Ident> env) {
    List<Arg> out = new ArrayList<>(args.size());
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        out.add(new VarArg(renameIdent(v.id(), env)));
      } else {
        out.add(arg);
      }
    }
    return List.copyOf(out);
  }

  private Expr renameExpr(Expr e, Map<String, Ident> env, Set<String> avoid) {
    if (e instanceof App a) {
      return new App(renameIdent(a.fun(), env), renameArgs(a.args(), env));
    }
    if (e instanceof ConE c) {
      return new ConE(c.con(), renameArgs(c.args(), env), c.argReps());
    }
    if (e instanceof OpE o) {
      return new OpE(o.op(), renameArgs(o.args(), env), o.resultReps(), o.resultTycon());
    }
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = renameExpr(c.scrut(), env, avoid);
      Map<String, Ident> inner = new LinkedHashMap<>(env);
      Binder binder = c.binder();
      if (binder.id().isLocal()) {
        Ident fresh = freshInlIdent(avoid);
        inner.put(binder.id().key(), fresh);
        binder = new Binder(fresh, binder.reps(), binder.exported());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Map<String, Ident> altEnv = new LinkedHashMap<>(inner);
        List<Binder> binders = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          if (b.id().isLocal()) {
            Ident fresh = freshInlIdent(avoid);
            altEnv.put(b.id().key(), fresh);
            binders.add(new Binder(fresh, b.reps(), b.exported()));
          } else {
            binders.add(b);
          }
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(binders),
            renameExpr(a.rhs(), altEnv, avoid)));
      }
      return new CaseE(scrut, binder, c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // See Note [Let freshening scope] in SmallWrapperInlinePass: every
      // group binder occurrence mints its own fresh identity
      // unconditionally (a binder shadowing an enclosing key must never
      // alias that enclosing identity, or nested shadowers collapse onto
      // one Codegen slot); recursive right-hand sides rename under the
      // group identities, non-recursive right-hand sides under the
      // enclosing environment only (sibling binders are invisible there,
      // exactly as JstgVerify scopes them), and the body under the group
      // identities.
      Map<String, Ident> bodyEnv = new LinkedHashMap<>(env);
      for (Bind b : l.binds()) {
        if (b.binder().id().isLocal()) {
          bodyEnv.put(b.binder().id().key(), freshInlIdent(avoid));
        }
      }
      Map<String, Ident> rhsEnv = l.rec() ? bodyEnv : env;
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        Rhs renamedRhs = renameRhs(b.rhs(), rhsEnv, avoid);
        Binder binder = b.binder();
        if (binder.id().isLocal()) {
          binder = new Binder(bodyEnv.get(binder.id().key()), binder.reps(),
              binder.exported());
        }
        binds.add(new Bind(binder, renamedRhs));
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          renameExpr(l.body(), bodyEnv, avoid));
    }
    if (e instanceof TickE t) {
      return new TickE(t.tick(), renameExpr(t.body(), env, avoid));
    }
    return e;
  }

  private Rhs renameRhs(Rhs rhs, Map<String, Ident> env, Set<String> avoid) {
    if (rhs instanceof Closure c) {
      Map<String, Ident> inner = new LinkedHashMap<>(env);
      List<Binder> args = new ArrayList<>(c.args().size());
      for (Binder a : c.args()) {
        if (a.id().isLocal()) {
          Ident fresh = freshInlIdent(avoid);
          inner.put(a.id().key(), fresh);
          args.add(new Binder(fresh, a.reps(), a.exported()));
        } else {
          args.add(a);
        }
      }
      List<Ident> free = new ArrayList<>(c.free().size());
      for (Ident f : c.free()) {
        free.add(renameIdent(f, env));
      }
      return new Closure(c.update(), c.ccs(), List.copyOf(free), List.copyOf(args),
          renameExpr(c.body(), inner, avoid), c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs c) {
      return new ConRhs(c.ccs(), c.con(), renameArgs(c.args(), env), c.ticks());
    }
    return rhs;
  }

  /** Every local {@code Ident} key occurring in {@code e} (binders and references). */
  private static void collectLocalKeys(Expr e, Set<String> out) {
    if (e instanceof App a) {
      if (a.fun().isLocal()) {
        out.add(a.fun().key());
      }
      collectLocalArgs(a.args(), out);
      return;
    }
    if (e instanceof ConE c) {
      collectLocalArgs(c.args(), out);
      return;
    }
    if (e instanceof OpE o) {
      collectLocalArgs(o.args(), out);
      return;
    }
    if (e instanceof CaseE c) {
      if (c.binder().id().isLocal()) {
        out.add(c.binder().id().key());
      }
      collectLocalKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          if (b.id().isLocal()) {
            out.add(b.id().key());
          }
        }
        collectLocalKeys(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().isLocal()) {
          out.add(b.binder().id().key());
        }
        if (b.rhs() instanceof Closure c) {
          for (Binder a : c.args()) {
            if (a.id().isLocal()) {
              out.add(a.id().key());
            }
          }
          for (Ident f : c.free()) {
            if (f.isLocal()) {
              out.add(f.key());
            }
          }
          collectLocalKeys(c.body(), out);
        } else if (b.rhs() instanceof ConRhs cr) {
          collectLocalArgs(cr.args(), out);
        }
      }
      collectLocalKeys(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectLocalKeys(t.body(), out);
    }
  }

  private static void collectLocalArgs(List<Arg> args, Set<String> out) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id().isLocal()) {
        out.add(v.id().key());
      }
    }
  }

  /** Fresh top-level identity for a clone, or null when exhausted. */
  private Ident freshCloneIdent(String base) {
    if (unit == null || module == null) {
      return null;
    }
    for (int i = 0; i < 1000; i++) {
      String name = base + "$hofspec" + (cloneSeq + i);
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("module", module);
      m.put("name", name);
      m.put("ns", "v");
      m.put("unit", unit);
      Ident id = new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
      if (!taken.contains(id.key())) {
        cloneSeq++;
        return id;
      }
    }
    return null;
  }

  /** Count AST nodes in an expression (bounds clone and wrapper size). */
  static int countNodes(Expr e) {
    if (e instanceof App) {
      return 1;
    }
    if (e instanceof ConE c) {
      return 1;
    }
    if (e instanceof OpE) {
      return 1;
    }
    if (e instanceof LitE) {
      return 1;
    }
    if (e instanceof CaseE c) {
      int n = 1 + countNodes(c.scrut());
      for (Alt a : c.alts()) {
        n += 1 + countNodes(a.rhs());
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 1 + countNodes(l.body());
      for (Bind b : l.binds()) {
        n += 1 + countRhs(b.rhs());
      }
      return n;
    }
    if (e instanceof TickE t) {
      return 1 + countNodes(t.body());
    }
    return 1;
  }

  private static int countRhs(Rhs rhs) {
    if (rhs instanceof Closure c) {
      return 1 + countNodes(c.body());
    }
    if (rhs instanceof ConRhs) {
      return 1;
    }
    return 1;
  }
}
