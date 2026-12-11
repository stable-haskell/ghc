// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.List;
import java.util.Optional;

/**
 * Iso-03 sub-toggle 1: non-updating {@code "single-entry"} thunk lowering.
 *
 * <p>Safety contract (ADR 0013 §§2–4): GHC's demand/cardinality analyser marks
 * some bindings {@code "single-entry"}, but that marker alone authorizes
 * nothing. Dropping the update frame, the {@code BLACKHOLE} claim CAS, and
 * the completion indirection is sound only for <em>local non-recursive</em>
 * {@code let} bindings whose binder is referenced <em>at most once along any
 * single control-flow path</em> and never escapes into heap {@link ConE
 * constructors} or multi-shot continuations ({@code control0#} capture would
 * let a resumed continuation re-enter the frame, duplicating work and
 * observing an unmemoized re-execution).
 *
 * <p>Eligibility (all must hold; fail closed):
 *
 * <ul>
 *   <li>the toggle {@code -Dghcjvm.codegen.singleEntryThunk} holds
 *   (Wave 22A: default true; {@code -D...=false} kills the feature);
 *   <li>the {@code let} is non-recursive and the right-hand side is a
 *   0-argument {@code "single-entry"} closure;
 *   <li>the binder's own body never names itself;
 *   <li>no sibling binding's body names the binder (otherwise the reference
 *   is captured into another heap closure that may be forced repeatedly);
 *   <li>the {@code let} body names the binder at most once in total (which
 *   implies at most once along any control-flow path), and that single use
 *   is a forcing scrutinee ({@code case <binder> of ...}, i.e. {@code
 *   App(binder, [])} as a {@link CaseE} scrutinee, or (w278-s3c) the
 *   first argument of a {@code seq#} primop, whose semantics is
 *   {@code case x of _ -> y}: the same in-place WHNF force strict
 *   record/tuple loops use to demand a field), never inside a {@link
 *   ConE} argument, a non-forcing call argument, or a nested closure
 *   body;
 *   <li>neither the thunk body nor the {@code let} scope captures or
 *   resumes a multi-shot continuation ({@code control0#} and stack-capture
 *   family primops).
 * </ul>
 *
 * <p>A dead binding (zero uses) is eligible: it never forces, so skipping
 * the update machinery is unobservable.
 */
final class SingleEntryThunkLowering {
  private SingleEntryThunkLowering() {}

  /** Compiler toggle (Wave 22A: default true; kill switch sets false). */
  static final String PROP = "ghcjvm.codegen.singleEntryThunk";

  static boolean enabled() {
    return Boolean.parseBoolean(System.getProperty(PROP, "true"));
  }

  // ------------------------------------------------------- force-inline budget

  /** HotSpot {@code FreqInlineSize}: hot methods up to this bytecode size inline. */
  static final int HOTSPOT_FREQ_INLINE_BYTES = 325;

  /** Force-inline budget: 80% of {@link #HOTSPOT_FREQ_INLINE_BYTES} (headroom for the call site). */
  static final int MAX_FORCE_INLINE_BYTES = 260;

  /** Fixed per-force overhead charged by {@link #estimateForceBytes}. */
  static final int FORCE_BASE_BYTES = 32;

  /** Bytes charged per AST node; deliberately pessimistic, matching SccSupermethodLowering. */
  static final int FORCE_BYTES_PER_NODE = 16;

  /**
   * Estimated bytecode of inlining {@code body} at its single forcing use:
   * {@code FORCE_BASE_BYTES + 16 * nodes}, capped fail-closed above the
   * budget when the node walk ({@link Wave9Region#countNodesFull}) exceeds
   * the node allowance or the input is null/malformed.
   */
  static long estimateForceBytes(Expr body) {
    if (body == null) {
      return (long) MAX_FORCE_INLINE_BYTES + 1;
    }
    int nodeBudget = (MAX_FORCE_INLINE_BYTES - FORCE_BASE_BYTES) / FORCE_BYTES_PER_NODE;
    int nodes = Wave9Region.countNodesFull(body, nodeBudget);
    if (nodes > nodeBudget) {
      return (long) MAX_FORCE_INLINE_BYTES + 1;
    }
    return FORCE_BASE_BYTES + (long) nodes * FORCE_BYTES_PER_NODE;
  }

  /**
   * True when {@code bind} is proven single-entry ({@link #isEligible}) and
   * its body is small enough that inlining the force at the sole forcing
   * use stays within {@link #MAX_FORCE_INLINE_BYTES}: no {@code SingleEntry}
   * allocation, no enter/indirection dispatch on the hot path. Fail-closed:
   * any ineligible, malformed, or over-budget shape keeps the legacy
   * allocating path.
   */
  static boolean canInlineForce(LetE let, Bind bind) {
    return eligibleForceBytes(let, bind) >= 0;
  }

  /**
   * W293: the one eligibility-plus-budget probe behind
   * {@link #canInlineForce}, {@link #planInlineForce}, and
   * {@link #planGraalInlineForce}. The old shapes each re-ran the full
   * {@link #isEligible} proof, re-checked the closure shape, and (for the
   * Graal plan) allocated an {@code Optional} plus plan record only to
   * discard them. One probe returns the estimated bytes, or -1 when the
   * bind is ineligible, malformed, or over budget; verdicts are identical
   * to the three separate shapes.
   */
  private static long eligibleForceBytes(LetE let, Bind bind) {
    if (!isEligible(let, bind)) {
      return -1;
    }
    // isEligible proved rhs is a 0-arg single-entry Closure; re-check the
    // shape before reading its body so a racing/malformed frame fails closed.
    if (!(bind.rhs() instanceof Closure cl) || cl.body() == null) {
      return -1;
    }
    long est = estimateForceBytes(cl.body());
    return est <= MAX_FORCE_INLINE_BYTES ? est : -1;
  }

  /**
   * Note [W287 inline-force skip plan]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * When {@link #planInlineForce} admits a bind,
   * the sole forcing use inlines the thunk body at the use site: there
   * is no {@code SingleEntry} allocation to claim, so the BLACKHOLE
   * compare-and-set on the thunk header never runs, no
   * {@code ThunkUpdate} frame is pushed for the completion indirection,
   * and no enter/indirection dispatch is paid on the forced path. The
   * plan is present only under the full {@link #isEligible} proof (local
   * non-recursive, at most one forcing use per path, no heap escape, no
   * multi-shot continuation capture) plus the
   * {@link #MAX_FORCE_INLINE_BYTES} budget, so skipping is unobservable:
   * the body runs exactly once, in place, exactly as the single force
   * would have driven it. Every accessor below is true by construction
   * for a present plan; the compact constructor refuses an
   * out-of-budget estimate so a plan can never name skipped work it did
   * not prove affordable.
   */
  record InlineForcePlan(long estimatedBytes) {
    InlineForcePlan {
      if (estimatedBytes < 0 || estimatedBytes > MAX_FORCE_INLINE_BYTES) {
        throw new IllegalArgumentException(
            "inline-force plan bytes out of budget: " + estimatedBytes);
      }
    }

    /** No thunk header exists at the use site, so no BLACKHOLE CAS runs. */
    boolean skipsBlackholeCas() {
      return true;
    }

    /** The body is evaluated in place once; no completion update frame. */
    boolean skipsUpdateFrame() {
      return true;
    }

    /** No enter/indirection dispatch on the forced path. */
    boolean skipsEnterIndirection() {
      return true;
    }

    /** Headroom left under the force-inline budget, in estimated bytes. */
    long budgetHeadroom() {
      return MAX_FORCE_INLINE_BYTES - estimatedBytes;
    }
  }

  /**
   * Plan an inline force for {@code bind} inside {@code let} (see Note
   * [W287 inline-force skip plan]): present exactly when
   * {@link #canInlineForce} holds, carrying the estimated inline size.
   * Fail closed: a null or malformed input, an ineligible bind, or an
   * over-budget body yields {@link Optional#empty()} (the caller keeps
   * the allocating single-entry or legacy updatable path).
   */
  static Optional<InlineForcePlan> planInlineForce(LetE let, Bind bind) {
    long est = eligibleForceBytes(let, bind);
    if (est < 0) {
      return Optional.empty();
    }
    return Optional.of(new InlineForcePlan(est));
  }

  /**
   * Note [W291 Graal-compact force budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The HotSpot tier above ({@link #MAX_FORCE_INLINE_BYTES}, 80% of
   * {@code FreqInlineSize=325}) admits forces GraalVM refuses to inline:
   * its default {@code MaxInlineSize} is 35 bytecode bytes, and the hot
   * primes/rb-tree forcing sites (sieve cell demands, tree-node field
   * forces) sit in {@code $direct}/{@code $pure} workers Graal must
   * inline whole or not at all. The Graal tier therefore charges only
   * shapes whose <em>emitted</em> form is provably tiny — a nullary or
   * atomic-argument application, a literal, a small constructor, or a
   * shallow case over such shapes — and refuses everything else
   * (primops, nested lets, wide applications, deep cases) fail-closed:
   * the caller keeps the allocating single-entry path at any size.
   * Charges are pessimistic emitted-byte estimates (loads, the enter
   * invoke, and the return), saturating at the over-budget sentinel.
   */
  static final int GRAAL_MAX_INLINE_BYTES = 35;

  /** Sentinel returned by {@link #graalForceBytes} for any over-budget or malformed shape. */
  static final int GRAAL_OVER_BUDGET = GRAAL_MAX_INLINE_BYTES + 1;

  /** Maximum case-nesting depth charged by {@link #graalForceBytes}. */
  static final int GRAAL_MAX_CASE_DEPTH = 3;

  /** True when {@code bytes} fits the Graal inline budget (negative refuses). */
  static boolean fitsGraalInline(int bytes) {
    return bytes >= 0 && bytes <= GRAAL_MAX_INLINE_BYTES;
  }

  /**
   * Estimated emitted bytes of forcing {@code body} inline at its sole
   * use, or {@link #GRAAL_OVER_BUDGET} for any shape outside the tiny
   * chargeable set (see the budget note above). Tick wrappers are free;
   * application arguments are {@link Arg} atoms by construction, so only
   * a null element or an argument count above three refuses.
   */
  static int graalForceBytes(Expr body) {
    return graalForceBytes(body, 0);
  }

  private static int graalForceBytes(Expr e, int depth) {
    if (e == null || depth > GRAAL_MAX_CASE_DEPTH) {
      return GRAAL_OVER_BUDGET;
    }
    return switch (e) {
      case TickE t -> graalForceBytes(t.body(), depth);
      case LitE ignored -> 4;
      case App a -> {
        // W293: plain loop (see hasNullArg): the old stream allocated a
        // spliterator plus lambda per node on this hot estimate path and
        // blocked C2/Graal inlining of the estimator itself.
        List<Arg> aArgs = a.args();
        if (a.fun() == null || aArgs == null || aArgs.size() > 3 || hasNullArg(aArgs)) {
          yield GRAAL_OVER_BUDGET;
        }
        yield 6 + 3 * aArgs.size();
      }
      case ConE c -> {
        List<Arg> cArgs = c.args();
        if (c.con() == null || cArgs == null || cArgs.size() > 3 || hasNullArg(cArgs)) {
          yield GRAAL_OVER_BUDGET;
        }
        yield 8 + 4 * cArgs.size();
      }
      case CaseE c -> {
        if (c.alts() == null || c.alts().isEmpty() || c.alts().size() > 2) {
          yield GRAAL_OVER_BUDGET;
        }
        int scrutBytes = graalForceBytes(c.scrut(), depth + 1);
        if (!fitsGraalInline(scrutBytes)) {
          yield GRAAL_OVER_BUDGET;
        }
        int worst = 0;
        for (Alt alt : c.alts()) {
          if (alt == null || alt.rhs() == null) {
            yield GRAAL_OVER_BUDGET;
          }
          worst = Math.max(worst, graalForceBytes(alt.rhs(), depth + 1));
        }
        int total = scrutBytes + 4 + worst;
        yield fitsGraalInline(total) ? total : GRAAL_OVER_BUDGET;
      }
      case OpE ignored -> GRAAL_OVER_BUDGET;
      case LetE ignored -> GRAAL_OVER_BUDGET;
    };
  }

  /** True when any element of {@code args} is null (W293 stream-free scan). */
  private static boolean hasNullArg(List<Arg> args) {
    for (int i = 0; i < args.size(); i++) {
      if (args.get(i) == null) {
        return true;
      }
    }
    return false;
  }

  /**
   * A Graal-compact inline-force plan (see the budget note above):
   * present only when the HotSpot-tier {@link InlineForcePlan} admits
   * the bind <em>and</em> the emitted force fits
   * {@link #GRAAL_MAX_INLINE_BYTES}. The compact constructor refuses an
   * out-of-budget estimate so a plan can never promise Graal inlining
   * it did not prove.
   */
  record GraalInlinePlan(int estimatedBytes) {
    GraalInlinePlan {
      if (!fitsGraalInline(estimatedBytes)) {
        throw new IllegalArgumentException(
            "Graal inline-force plan bytes out of budget: " + estimatedBytes);
      }
    }

    /** No thunk header exists at the use site, so no BLACKHOLE CAS runs. */
    boolean skipsBlackholeCas() {
      return true;
    }

    /** The body is evaluated in place once; no completion update frame. */
    boolean skipsUpdateFrame() {
      return true;
    }

    /** No enter/indirection dispatch on the forced path. */
    boolean skipsEnterIndirection() {
      return true;
    }

    /** Headroom left under the Graal force-inline budget, in estimated bytes. */
    int budgetHeadroom() {
      return GRAAL_MAX_INLINE_BYTES - estimatedBytes;
    }
  }

  /**
   * Plan a Graal-compact inline force for {@code bind} inside {@code let}:
   * present exactly when {@link #planInlineForce} admits the bind and
   * {@link #graalForceBytes} on its body fits the Graal budget. Fail
   * closed: a null or malformed input, an ineligible bind, or an
   * over-budget body yields {@link Optional#empty()}.
   */
  static Optional<GraalInlinePlan> planGraalInlineForce(LetE let, Bind bind) {
    // W293: one allocation-free probe (see eligibleForceBytes) instead of
    // building and discarding a HotSpot-tier Optional<InlineForcePlan>.
    if (eligibleForceBytes(let, bind) < 0) {
      return Optional.empty();
    }
    if (!(bind.rhs() instanceof Closure cl) || cl.body() == null) {
      return Optional.empty();
    }
    int est = graalForceBytes(cl.body());
    if (!fitsGraalInline(est)) {
      return Optional.empty();
    }
    return Optional.of(new GraalInlinePlan(est));
  }

  /**
   * True when {@code bind} inside {@code let} may lower to a non-updating
   * {@code Thunk.SingleEntry}. Fail-closed: any unrecognized shape returns
   * false and the caller keeps the legacy updatable path.
   */
  static boolean isEligible(LetE let, Bind bind) {
    if (!enabled()) {
      return false;
    }
    // Fail closed on null inputs and malformed groups: a missing group,
    // body, binding, binder, or closure is never eligible (previously raw
    // NullPointerExceptions out of the group/binding reads).
    if (let == null || let.binds() == null || let.body() == null) {
      return false;
    }
    if (bind == null
        || bind.binder() == null
        || bind.binder().id() == null
        || bind.binder().id().key() == null
        || bind.rhs() == null) {
      return false;
    }
    if (let.rec()) {
      return false;
    }
    // Closure.isSingleEntryThunk dereferences args: refuse a null argument
    // list before consulting the marker (previously a raw
    // NullPointerException).
    if (!(bind.rhs() instanceof Closure cl)
        || cl.args() == null
        || !cl.isSingleEntryThunk()) {
      return false;
    }
    // B3: each tree below used to be walked twice (one use-count pass plus
    // one continuation-capture pass). The checked walkers below compute
    // both in a single descent with identical verdicts (see Note [B3 fused
    // eligibility walk]).
    String key = bind.binder().id().key();
    // w280-s3c: a word-rep binder is already a value, so boxing it into
    // a constructor scrutinee the case immediately destructures is an
    // in-place force (see the CaseE arm of pathUses); a lifted binder
    // boxed that way is only captured, never forced.
    boolean wordBinder = bind.binder().reps() != null && bind.binder().reps().size() == 1
        && bind.binder().reps().get(0) != null && !bind.binder().reps().get(0).isRef()
        && !bind.binder().reps().get(0).isVoid();
    boolean[] suspicious = new boolean[1];
    // The thunk body must not name itself (non-recursive groups have no
    // knot, but refuse a forward self-reference loudly by staying lazy).
    // Multi-shot continuations anywhere in scope veto the lowering: a
    // resumed capture could re-enter the frame.
    if (pathUses(cl.body(), key, false, false, suspicious, wordBinder).maxCount() != 0 || suspicious[0]) {
      return false;
    }
    // Sibling bodies and constructor RHSs must not capture the binder into
    // another heap closure or constructor cell. A malformed sibling entry
    // vetoes the lowering: an unknown shape may capture the binder.
    for (Bind sib : let.binds()) {
      if (sib == bind) {
        continue;
      }
      if (sib == null || sib.rhs() == null) {
        return false;
      }
      suspicious[0] = false;
      if (rhsUses(sib.rhs(), key, suspicious, wordBinder).maxCount() != 0 || suspicious[0]) {
        return false;
      }
    }
    suspicious[0] = false;
    // Body uses: at most once along any single control-flow path (a
    // diamond whose mutually exclusive arms each force once is eligible),
    // and every use in a forcing position outside constructors and nested
    // closures. A dead binding (zero uses on every path) is eligible: it
    // never forces, so skipping the update machinery is unobservable.
    PathUses uses = pathUses(let.body(), key, false, false, suspicious, wordBinder);
    return !suspicious[0] && uses.maxCount() <= 1 && uses.allForcing();
  }

  private static Expr rhsExpr(Bind b) {
    if (b != null && b.rhs() instanceof Closure cl) {
      return cl.body();
    }
    return null;
  }

  /**
   * Uses of {@code key} in a {@link Bind} right-hand side ({@link Closure} or
   * {@link ConRhs}). Every occurrence inside a sibling or nested {@code Bind}
   * escapes into a heap closure or heap constructor field (never an in-place
   * force), so {@code allForcing} is always false when {@code maxCount > 0}.
   *
   * <p>B3: sets {@code suspicious[0]} when the right-hand side captures or
   * resumes a multi-shot continuation in the same descent (see Note [B3
   * fused eligibility walk]).
   */
  private static PathUses rhsUses(Rhs rhs, String key, boolean[] suspicious, boolean wordBinder) {
    // A null right-hand side or key is malformed: veto (never eligible).
    if (rhs == null || key == null) {
      return new PathUses(2, false);
    }
    if (rhs instanceof Closure cl) {
      PathUses acc = PathUses.NONE;
      if (cl.free() != null) {
        for (Ident f : cl.free()) {
          if (f != null && key.equals(f.key())) {
            acc = acc.then(mention(false));
          }
        }
      }
      if (cl.args() == null) {
        // Malformed closure frame: veto (previously a raw
        // NullPointerException out of the args read).
        return new PathUses(2, false);
      }
      // B3: linear membership scan (binder lists are tiny; no per-node set).
      if (!bindersContainKey(cl.args(), key)) {
        acc = acc.then(pathUses(cl.body(), key, false, true, suspicious, wordBinder));
      } else if (containsSuspiciousOp(cl.body())) {
        // Shadowed: uses stay empty, but the capture veto still applies.
        suspicious[0] = true;
      }
      return acc;
    }
    if (rhs instanceof ConRhs cr) {
      if (cr.args() == null) {
        // Malformed constructor frame: veto (previously a raw
        // NullPointerException out of the args read).
        return new PathUses(2, false);
      }
      PathUses acc =
          (cr.con() != null && key.equals(cr.con().key())) ? mention(false) : PathUses.NONE;
      for (Arg a : cr.args()) {
        acc = acc.then(argUses(a, key, true, false));
      }
      return acc;
    }
    return PathUses.NONE;
  }

  /**
   * Per-path use summary: {@code maxCount} is the maximum number of
   * mentions along any single control-flow path (capped at 2), and {@code
   * allForcing} is true when every mention sits in a forcing position
   * (bare demanded variable or case scrutinee) outside constructors and
   * nested closures.
   */
  record PathUses(int maxCount, boolean allForcing) {
    /**
     * Note [W293 interned path uses]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * {@code maxCount} saturates at 2 and {@code allForcing} is a boolean,
     * so only six distinct summaries exist. The eligibility walk composed
     * a fresh record per node (one allocation per {@code then} and per
     * {@code mention}); interning all six values makes composition
     * allocation-free and keeps the walkers small enough for C2/Graal to
     * inline into their hot callers. Values are equal by construction:
     * {@link #of} is the only internal producer, and the canonical
     * constructor remains for callers that build a summary directly.
     */
    static final PathUses NONE = new PathUses(0, true);
    static final PathUses NONE_NONFORCING = new PathUses(0, false);
    static final PathUses ONE_FORCING = new PathUses(1, true);
    static final PathUses ONE_NONFORCING = new PathUses(1, false);
    static final PathUses VETO = new PathUses(2, false);
    static final PathUses TWO_FORCING = new PathUses(2, true);

    /** The interned summary for {@code (count, forcing)}; count clamps to [0, 2]. */
    static PathUses of(int count, boolean forcing) {
      if (count <= 0) {
        return forcing ? NONE : NONE_NONFORCING;
      }
      if (count == 1) {
        return forcing ? ONE_FORCING : ONE_NONFORCING;
      }
      return forcing ? TWO_FORCING : VETO;
    }

    /** Sequential composition: counts add (capped), forcing conjoins. */
    PathUses then(PathUses next) {
      return of(Math.min(2, maxCount + next.maxCount), allForcing && next.allForcing);
    }
  }

  /** One mention: forcing exactly when it is demanded in place. */
  private static PathUses mention(boolean forcing) {
    return PathUses.of(1, forcing);
  }

  /**
   * Per-path use summary walker. A null expression contributes no use;
   * any other malformed frame (null callee, argument list, alternative
   * list, or binding group) vetoes with a saturated non-forcing count
   * (previously raw NullPointerExceptions out of the frame reads).
   *
   * <p>Note [B3 fused eligibility walk]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@code isEligible} used to walk every scope twice: one use-count pass
   * ({@code pathUses}/{@code rhsUses}) plus one continuation-capture pass
   * ({@code containsSuspiciousOp}). The walkers below compute both in a
   * single descent: every arm mirrors the old use-count logic exactly and
   * additionally sets {@code suspicious[0]} on a veto primop (the
   * capture pass visits the same nodes for the same shapes — {@code App}
   * and {@code ConE} arms never descend since call arguments are atomic,
   * so the only observable node is {@code OpE}). Paths the use-count
   * short-circuits (shadowed alternatives, shadowed recursive groups,
   * shadowed tails) still run the old capture walk for that subtree, so
   * the veto applies exactly as before. Verdicts are identical; only the
   * second full walk per scope is gone.
   */
  private static PathUses pathUses(Expr e, String key, boolean insideCon, boolean insideClosure,
      boolean[] suspicious, boolean wordBinder) {
    if (e == null || key == null) {
      return PathUses.NONE;
    }
    switch (e) {
      case App app -> {
        if (app.fun() == null || app.args() == null) {
          return new PathUses(2, false);
        }
        PathUses acc = key.equals(app.fun().key())
            // A bare variable in demand position is forced; applying it
            // (or naming it inside a constructor/closure) is not a plain
            // force and vetoes the lowering. (An applied use that is a
            // case scrutinee is forced in place; see the CaseE arm.)
            ? mention(app.args().isEmpty() && !insideCon && !insideClosure)
            : PathUses.NONE;
        for (Arg a : app.args()) {
          acc = acc.then(argUses(a, key, insideCon, insideClosure));
          // w279-s3c: saturated non-forcing counts can never become
          // eligible again, and atomic arguments set no capture veto.
          if (acc.maxCount() >= 2 && !acc.allForcing()) {
            break;
          }
        }
        return acc;
      }
      case LitE ignored -> {
        return PathUses.NONE;
      }
      case ConE con -> {
        if (con.args() == null) {
          return new PathUses(2, false);
        }
        PathUses acc =
            (con.con() != null && key.equals(con.con().key())) ? mention(false) : PathUses.NONE;
        for (Arg a : con.args()) {
          acc = acc.then(argUses(a, key, true, insideClosure));
          if (acc.maxCount() >= 2 && !acc.allForcing()) {
            break;
          }
        }
        return acc;
      }
      case OpE op -> {
        // B3: the veto primop is observed in the same descent (see Note
        // [B3 fused eligibility walk]).
        if (op.op() != null && isSuspiciousOpName(op.op().name())) {
          suspicious[0] = true;
        }
        if (op.args() == null) {
          return new PathUses(2, false);
        }
        // w278-s3c: seq# forces its FIRST argument to WHNF in place
        // (case x of _ -> y), so a sole seq# arg-0 mention outside a
        // constructor/closure is a forcing use exactly like a case
        // scrutinee. Every other primop argument (and seq# arg 1+)
        // stays a non-forcing capture: laziness on those paths is
        // unchanged. The op kind must be primop: a foreign/primcall
        // label spelled seq# does not force.
        boolean seqForcingHead = op.op() != null && "primop".equals(op.op().k())
            && "seq#".equals(op.op().name());
        PathUses acc = PathUses.NONE;
        for (int i = 0; i < op.args().size(); i++) {
          Arg a = op.args().get(i);
          if (seqForcingHead && i == 0 && a instanceof VarArg va && va.id() != null
              && key.equals(va.id().key())) {
            acc = acc.then(mention(!insideCon && !insideClosure));
          } else {
            acc = acc.then(argUses(a, key, insideCon, insideClosure));
          }
          if (acc.maxCount() >= 2 && !acc.allForcing()) {
            break;
          }
        }
        return acc;
      }
      case CaseE c -> {
        if (c.alts() == null) {
          return new PathUses(2, false);
        }
        // A scrutinee App(key, []) is the canonical forcing use.
        // w279-s3c: an applied scrutinee App(key, args) through leading
        // ticks (a tuple-projection chain head such as
        // `case snd x of ...` after inlining, or `case f x of ...`) is
        // the same in-place force: evaluating the scrutinee demands
        // the head's WHNF exactly once, outside any constructor or
        // nested closure. Argument mentions are still charged, so a
        // self-argument saturates the count and refuses.
        PathUses scrut;
        Expr scrutExpr = c.scrut();
        while (scrutExpr instanceof TickE tk) {
          scrutExpr = tk.body();
        }
        if (scrutExpr instanceof App sa
            && sa.fun() != null
            && key.equals(sa.fun().key())
            && sa.args() != null) {
          scrut = mention(!insideCon && !insideClosure);
          for (Arg a : sa.args()) {
            scrut = scrut.then(argUses(a, key, insideCon, insideClosure));
            if (scrut.maxCount() >= 2 && !scrut.allForcing()) {
              break;
            }
          }
        } else if (scrutineeChainDepth(scrutExpr, key) > 0) {
          // Note [W281 nested selector scrutinee]: a chained selector
          // scrutinee (`case (case x of P a b -> a) of ...`) forces x
          // exactly once at its base and otherwise only projects inner
          // binders, so the recursive walk of the whole chain collapses
          // to the single base mention (see nestedSelectorChainDepth for
          // the fail-closed shape gate; anything else keeps the walk).
          scrut = mention(!insideCon && !insideClosure);
        } else if (wordBinder && scrutExpr instanceof ConE ce && ce.args() != null) {
          // w280-s3c: a word-rep binder boxed into a constructor
          // scrutinee (I# x / (x, 1)) is consumed in place by the case
          // that immediately destructures it: an unboxed sum/tuple
          // projection, not a heap escape. Each direct VarArg mention
          // is a forcing use; a second mention saturates and refuses.
          scrut = (ce.con() != null && key.equals(ce.con().key())) ? mention(false) : PathUses.NONE;
          for (Arg a : ce.args()) {
            if (a instanceof VarArg va && va.id() != null && key.equals(va.id().key())) {
              scrut = scrut.then(mention(!insideCon && !insideClosure));
            } else {
              scrut = scrut.then(argUses(a, key, insideCon, insideClosure));
            }
            if (scrut.maxCount() >= 2 && !scrut.allForcing()) {
              break;
            }
          }
        } else {
          scrut = pathUses(c.scrut(), key, insideCon, insideClosure, suspicious, wordBinder);
        }
        // Mutually exclusive arms: the path count is the scrutinee plus
        // the worst arm; every arm must still force in place.
        int worst = 0;
        boolean forcing = true;
        for (Alt alt : c.alts()) {
          if (alt == null || alt.rhs() == null) {
            return new PathUses(2, false);
          }
          PathUses arm;
          // B3: linear membership scan (binder lists are tiny; no per-node set).
          if (altShadowsKey(alt, c.binder(), key)) {
            // Shadowed: uses stay empty, but the capture veto still applies.
            arm = PathUses.NONE;
            if (containsSuspiciousOp(alt.rhs())) {
              suspicious[0] = true;
            }
          } else {
            arm = pathUses(alt.rhs(), key, insideCon, insideClosure, suspicious, wordBinder);
          }
          worst = Math.max(worst, arm.maxCount());
          forcing = forcing && arm.allForcing();
        }
        PathUses arms = PathUses.of(Math.min(2, worst), forcing);
        return scrut.then(arms);
      }
      case LetE l -> {
        // Sequence (fail-closed: every binding is charged even though laziness
        // may skip some). Nested binding RHSs are heap closures or heap
        // ConRhs cells: capture in either counts as non-forcing heap escape!
        // B3: linear membership scans (groups are tiny; no per-node set).
        if (l.binds() == null) {
          return new PathUses(2, false);
        }
        if (l.rec() && bindsContainKey(l.binds(), key)) {
          // Shadowed: uses stay empty, but the capture veto still applies.
          if (containsSuspiciousOp(l)) {
            suspicious[0] = true;
          }
          return PathUses.NONE;
        }
        PathUses acc = PathUses.NONE;
        for (Bind b : l.binds()) {
          if (b == null) {
            return new PathUses(2, false);
          }
          acc = acc.then(rhsUses(b.rhs(), key, suspicious, wordBinder));
        }
        if (bindsContainKey(l.binds(), key)) {
          // Shadowed tail: uses stop here, but the capture veto still applies.
          if (containsSuspiciousOp(l.body())) {
            suspicious[0] = true;
          }
          return acc;
        }
        if (l.body() == null) {
          return new PathUses(2, false);
        }
        return acc.then(pathUses(l.body(), key, insideCon, insideClosure, suspicious, wordBinder));
      }
      case TickE t -> {
        if (t.body() == null) {
          return new PathUses(2, false);
        }
        return pathUses(t.body(), key, insideCon, insideClosure, suspicious, wordBinder);
      }
    }
  }

  /**
   * B3: set-free membership scans (binder lists and groups are tiny; the old
   * shape allocated one {@code HashSet} per closure, alternative, and group
   * visited). Null lists never contain the key; null entries never match
   * (previously raw NullPointerExceptions out of the id reads).
   */
  private static boolean bindersContainKey(List<Binder> binders, String key) {
    if (binders == null || key == null) {
      return false;
    }
    for (Binder b : binders) {
      if (b != null && b.id() != null && key.equals(b.id().key())) {
        return true;
      }
    }
    return false;
  }

  /** B3: set-free group membership scan (see {@link #bindersContainKey}). */
  private static boolean bindsContainKey(List<Bind> binds, String key) {
    if (binds == null || key == null) {
      return false;
    }
    for (Bind b : binds) {
      if (b != null && b.binder() != null && b.binder().id() != null
          && key.equals(b.binder().id().key())) {
        return true;
      }
    }
    return false;
  }

  /** B3: set-free alternative-scope membership scan (see {@link #bindersContainKey}). */
  private static boolean altShadowsKey(Alt alt, Binder caseBinder, String key) {
    if (alt == null || key == null) {
      return false;
    }
    if (caseBinder != null && caseBinder.id() != null && key.equals(caseBinder.id().key())) {
      return true;
    }
    return bindersContainKey(alt.binders(), key);
  }

  /**
   * Note [W281 nested selector scrutinee]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Depth of the nested-selector chain wrapping {@code key} as the
   * scrutinee of {@code e}: 0 for a plain {@code App(key, args)}
   * scrutinee, {@code n + 1} for a projecting case chain of depth
   * {@code n} over it, and -1 on any other shape. Every chain link must
   * be a case whose alternatives are all tick-peeled projections of an
   * alternative binder (or the case binder), no link binder may shadow
   * {@code key}, and the base/head applications may not carry {@code key}
   * as an argument: exactly the shapes whose recursive {@link #pathUses}
   * walk is one forcing mention and no continuation capture (there is
   * no {@code OpE} anywhere in a chain). See the fast path in the
   * {@code CaseE} arm of {@code pathUses}.
   */
  static int nestedSelectorChainDepth(Expr e, String key) {
    if (e instanceof CaseE c) {
      int d = scrutineeChainDepth(c.scrut(), key);
      return d < 0 ? -1 : d + 1;
    }
    return scrutineeChainDepth(e, key);
  }

  private static int scrutineeChainDepth(Expr e, String key) {
    if (e == null || key == null) {
      return -1;
    }
    while (e instanceof TickE t) {
      e = t.body();
      if (e == null) {
        return -1;
      }
    }
    if (e instanceof App a) {
      if (a.fun() == null || a.args() == null || !key.equals(a.fun().key())) {
        return -1;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg va && va.id() != null && key.equals(va.id().key())) {
          return -1;
        }
      }
      return 0;
    }
    if (e instanceof CaseE c) {
      if (c.alts() == null || c.alts().isEmpty()
          || (c.binder() != null && c.binder().id() != null
              && key.equals(c.binder().id().key()))) {
        return -1;
      }
      for (Alt alt : c.alts()) {
        if (alt == null || alt.rhs() == null || bindersContainKey(alt.binders(), key)) {
          return -1;
        }
        Expr rhs = alt.rhs();
        while (rhs instanceof TickE t) {
          rhs = t.body();
          if (rhs == null) {
            return -1;
          }
        }
        if (!(rhs instanceof App proj) || proj.args() == null || !proj.args().isEmpty()
            || proj.fun() == null || proj.fun().key() == null) {
          return -1;
        }
        String pk = proj.fun().key();
        boolean own = (c.binder() != null && c.binder().id() != null
            && pk.equals(c.binder().id().key())) || bindersContainKey(alt.binders(), pk);
        if (!own) {
          return -1;
        }
      }
      int d = scrutineeChainDepth(c.scrut(), key);
      return d < 0 ? -1 : d + 1;
    }
    return -1;
  }

  private static PathUses argUses(Arg a, String key, boolean insideCon, boolean insideClosure) {
    if (a instanceof VarArg va && va.id() != null && key != null && key.equals(va.id().key())) {
      // A variable carried as a call/constructor argument is captured,
      // not forced in place.
      return mention(false);
    }
    return PathUses.NONE;
  }

  /**
   * True when the tree captures or resumes a multi-shot continuation.
   * Fail-closed: unknown foreign/primcall shapes are not suspicious by
   * themselves; only the true continuation-capture primops veto. Malformed
   * frames (null operators, alternative lists, or binding groups) veto too:
   * an unknown shape may capture (previously raw NullPointerExceptions).
   */
  static boolean containsSuspiciousOp(Expr e) {
    if (e == null) {
      return false;
    }
    // B3: plain loops (the old shape allocated one stream plus one lambda
    // per node visited; ConE args never carry primops so the arm is false).
    // The switch stays exhaustive over the sealed hierarchy so a future
    // expression shape fails closed at compile time.
    return switch (e) {
      case App ignored -> false;
      case LitE ignored -> false;
      case ConE ignored -> false;
      case OpE op -> op.op() != null && isSuspiciousOpName(op.op().name());
      case CaseE c -> {
        if (c.alts() == null) {
          yield true;
        }
        if (containsSuspiciousOp(c.scrut())) {
          yield true;
        }
        for (Alt a : c.alts()) {
          if (a == null || containsSuspiciousOp(a.rhs())) {
            yield true;
          }
        }
        yield false;
      }
      case LetE l -> {
        if (l.binds() == null) {
          yield true;
        }
        for (Bind b : l.binds()) {
          if (b == null || containsSuspiciousOp(rhsExpr(b))) {
            yield true;
          }
        }
        yield containsSuspiciousOp(l.body());
      }
      case TickE t -> containsSuspiciousOp(t.body());
    };
  }

  /**
   * Wave 22C (ISO-03a): veto only the true continuation-capture primops
   * ({@code control0#}, {@code prompt#}). The old {@code "clone"}
   * substring veto wrongly rejected {@code cloneArray#} and {@code
   * cloneMutableByteArray#}, which allocate but never capture or resume a
   * continuation.
   *
   * <p>B3: the old shape lowercased every visited primop name (one {@code
   * String} allocation per {@code OpE} node). The new shape scans for the
   * two needles with inline ASCII case folding and allocates nothing. The
   * verdict is identical: both needles use only letters outside the
   * ROOT-locale special cases (no {@code k} that Kelvin {@code K} folds
   * to, no {@code s} that long {@code s} folds to, no {@code i} that
   * dotted {@code İ} expands), so a ROOT-lowercased name contains a
   * needle exactly when the case-insensitive scan hits.
   */
  private static boolean isSuspiciousOpName(String name) {
    if (name == null) {
      return false;
    }
    return containsFolded(name, "control0") || containsFolded(name, "prompt");
  }

  /** B3: allocation-free ASCII case-insensitive substring search (see above). */
  private static boolean containsFolded(String hay, String needle) {
    // W293: lengths hoisted once (the old shape re-read both lengths in
    // every inner-loop bound check on this per-primop scan).
    int hayLen = hay.length();
    int needleLen = needle.length();
    outer:
    for (int i = 0; i + needleLen <= hayLen; i++) {
      for (int j = 0; j < needleLen; j++) {
        if (foldAscii(hay.charAt(i + j)) != needle.charAt(j)) {
          continue outer;
        }
      }
      return true;
    }
    return false;
  }

  /** B3: ASCII upper-to-lower fold (see above; non-ASCII chars pass through). */
  private static char foldAscii(char c) {
    return (c >= 'A' && c <= 'Z') ? (char) (c + ('a' - 'A')) : c;
  }
}
