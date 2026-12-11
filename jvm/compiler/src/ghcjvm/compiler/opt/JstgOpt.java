// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.ImportDirectLowering;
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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28B: registry and pipeline driver for {@code opt :: MSTG -> MSTG}.
 *
 * <p>Specs: {@code "none"}/{@code ""} runs zero passes and returns the
 * document identically; {@code "default"} runs
 * {@code [char-builder-sink, peephole-licm, counted-array-loop,
 * stream-fold, peephole-licm, int-word-const-fold, result-wrapped-tmc,
 * constructor-specialize, known-hof-specialize, demand-thunk-elision,
 * staged-pap-complete, enum-fold-fusion, closure-env-slim,
 * lambda-lift]} plus
 * {@code grin-points-to-eval-devirt} (iso-w41-05, default-on since the
 * Round-2 promotion), the Wave 41 opt-in gate below when its system
 * property is set, {@code small-wrapper-inline}, and {@code
 * forwarder-call-through} (always last, so every shape-based pass above
 * sees the pre-collapse program unchanged); otherwise a comma-separated
 * pass list.
 * Unknown names fail closed with {@link IllegalArgumentException}. With
 * {@link OptCtx#lintEnabled()}, {@link JstgVerify} runs before pass 0 and
 * after every pass, attributing the exact offending pass.
 *
 * <p>Wave 41 gates:
 * <ul>
 *   <li>{@code "grin-points-to-eval-devirt"} (iso-w41-05, default {@code
 *       true}; explicit {@code -Dghcjvm.codegen.grinPointsToEvalDevirt=false}
 *       restores the twelve-pass legacy pipeline (eleven shape passes plus
 *       the always-last forwarder call-through)).</li>
 *   <li>{@code "demand-producer-clone"} (iso-w41-06, default {@code false})
 *       behind {@code -Dghcjvm.codegen.demandProducerCloning=true}.</li>
 *   <li>{@code "forwarder-call-through"} (rem-p2-perf-sub2x, always
 *       last): collapses saturated calls to module-local single-hop
 *       forwarders ({@code f x1..xn = g x1..xn} with an external {@code
 *       g}) into direct calls to {@code g}. Last so every shape-based
 *       pass above sees the pre-collapse program unchanged; only
 *       {@link ghcjvm.compiler.Codegen} observes the retargeted sites
 *       (its import call-site fast paths re-verify them fail-closed).
 *       No gate: like the other shape passes it carries no system
 *       property, so {@code -O0} ({@code "none"}) still runs zero
 *       passes.</li>
 *   <li>{@code "small-wrapper-inline"} (perf-parity-100pct, immediately
 *       before the always-last forwarder call-through): beta-reduces
 *       saturated calls to module-local small closed {@code reentrant}
 *       wrappers, so inlined bodies can expose new forwarder sites the
 *       final collapse retargets. No gate, same general-purpose terms as
 *       the forwarder collapse.</li>
 * </ul>
 *
 * <p>Per-binding 2.3-draft {@link OptFacts} are carried across passes on
 * the rewritten document (arity-sensitive {@code one_shot} /
 * {@code strictness} are dropped when a pass changes a closure's arity,
 * value-level {@code tag_sig} / {@code cpr} survive), so
 * {@link ghcjvm.compiler.Writer} round-trips optimized documents and
 * {@link ghcjvm.compiler.Admission} keeps its facts.
 *
 * <p>Note [Identity-stable no-op passes]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A pass that rewrites nothing must return its input document identically
 * ({@code out == in}). {@link #runPasses} skips the post-pass re-verify on
 * an identical reference, and {@link #carryFacts} files nothing for an
 * unchanged document, so a no-op pass costs one discovery walk instead of
 * a full rebuild plus two bookkeeping walks. Returning a structurally
 * equal copy instead forces all three on every document; on binder-heavy
 * {@code -O2} link closures that overhead dominates the per-test compile
 * budget, so the promise is load-bearing. Every pass in the default
 * pipeline upholds it (see the per-pass {@code See Note} sites).
 *
 * <p>Note [Facts-carry fast path]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Most rewritten documents filed no 2.3 facts (hand-built fixtures,
 * synthesized probes, and every pre-facts pipeline stage), so {@link
 * #carryFacts} probes the intake registry first and files the empty
 * intake directly when the input carries nothing. That skips the
 * old-document census (identity map, top binds, per-top-level-scope
 * maps, nested walks) and the rewritten-document walk entirely — two
 * full traversals saved per rewriting pass on facts-free documents —
 * while {@link #carryEmpty} reproduces the main path's version rule
 * exactly (empty carry never promotes to {@code 2.3-draft}).
 *
 * <p>Note [Outlined lint gates]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Pre/post-pass verification attribution (exception allocation plus
 * message concatenation) lives in the cold static gates {@link
 * #verifyBeforePasses} and {@link #verifyAfterPass}, never inline in
 * {@link #runPasses}. The loop therefore stays a small hot method that
 * shares the C2 inline budget with the pass dispatch itself, while
 * every refusal text stays byte-identical.
 */
public final class JstgOpt {
  private JstgOpt() {}

  /** Run the named passes over {@code doc}. */
  public static Doc run(Doc doc, String passSpec, OptCtx ctx) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    if (passSpec == null) {
      throw new IllegalArgumentException("passSpec is null");
    }
    return runPasses(doc, resolve(passSpec.trim()), ctx);
  }

  /**
   * Run an explicit pass list over {@code doc} (used by tooling and tests
   * to inject custom passes, e.g. fail-closed lint probes).
   */
  public static Doc runPasses(Doc doc, List<JstgPass> passes, OptCtx ctx) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    if (passes == null) {
      throw new IllegalArgumentException("passes is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    if (passes.isEmpty()) {
      return doc;
    }
    if (c.lintEnabled()) {
      verifyBeforePasses(passes, doc);
    }
    Doc out = doc;
    for (JstgPass p : passes) {
      Doc prev = out;
      out = p.apply(c, out);
      if (out == null) {
        throw new IllegalStateException("pass " + p.name() + " returned null");
      }
      // A pass that returns the identical reference changed no bytes: the
      // pre-pass verification (which covered this exact object) still
      // holds, so the post-pass re-verify is skipped. Any new object is
      // still verified below, exactly as before.
      // See Note [Identity-stable no-op passes].
      boolean same = (out == prev);
      if (!same) {
        carryFacts(prev, out);
      }
      doc = out;
      if (c.lintEnabled() && !same) {
        verifyAfterPass(p, out);
      }
    }
    return out;
  }

  static final int MAX_MODULE_SPEC_TOP_BINDS = 900;
  static final int MAX_MODULE_SPEC_AST_NODES = 60_000;

  /*
   * Note [Module-spec budget identity memo]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #exceedsModuleSpecBudget} is a pure function of an immutable
   * {@code Doc} (JSTG records; see Note [Identity-stable no-op passes]),
   * but the walk costs up to {@value #MAX_MODULE_SPEC_AST_NODES} node
   * visits, and every duplicating pass (constructor-specialize,
   * known-hof-specialize, small-wrapper-inline) pays it once per pipeline
   * run — re-walking the identical document object whenever an earlier
   * pass was a no-op or rewrote little. On near-limit modules (the
   * {@code T13704b} / {@code T15646} / {@code TooManyDeltas} shapes) that
   * repeated census dominates the compile budget without ever changing
   * its answer. The bounded per-thread identity memo below collapses
   * repeat sightings of the same {@code Doc} object to one walk: the key
   * is identity (no structural hash), the map is cleared wholesale past
   * {@link #SPEC_BUDGET_MEMO_CAP} entries so retention stays bounded, and
   * a miss or eviction only ever costs recomputation of the same boolean,
   * so results are deterministic regardless of sighting order.
   */

  /** Per-thread identity memo bound for the module-spec budget verdict. */
  private static final int SPEC_BUDGET_MEMO_CAP = 64;

  /** Per-thread {@code Doc}-identity → budget-verdict memo (see note above). */
  private static final ThreadLocal<IdentityHashMap<Doc, Boolean>> SPEC_BUDGET_MEMO =
      // Pre-sized to the memo cap (see Note [Module-spec budget identity
      // memo]): a default-sized table rehashes twice on the way to a
      // full 64-entry memo, on every thread's first sightings.
      ThreadLocal.withInitial(() -> new IdentityHashMap<>(SPEC_BUDGET_MEMO_CAP));

  /**
   * Fail-closed structural headroom gate for code-duplicating optimization
   * passes: modules already exceeding {@value #MAX_MODULE_SPEC_TOP_BINDS}
   * top-level bindings or {@value #MAX_MODULE_SPEC_AST_NODES} expression nodes
   * skip duplicating specialization so Stage-1 classes stay within {@code
   * ClassLimits.POOL_SAFE}. See Note [Module-spec budget identity memo].
   */
  public static boolean exceedsModuleSpecBudget(Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    IdentityHashMap<Doc, Boolean> memo = SPEC_BUDGET_MEMO.get();
    Boolean hit = memo.get(doc);
    if (hit != null) {
      return hit;
    }
    boolean result = exceedsModuleSpecBudgetUncached(doc);
    if (memo.size() > SPEC_BUDGET_MEMO_CAP) {
      memo.clear();
    }
    memo.put(doc, result);
    return result;
  }

  /** Uncached single-walk census behind {@link #exceedsModuleSpecBudget}. */
  private static boolean exceedsModuleSpecBudgetUncached(Doc doc) {
    int topBinds = 0;
    int[] count = {0};
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup bg) {
        topBinds += bg.binds().size();
        if (topBinds > MAX_MODULE_SPEC_TOP_BINDS) {
          return true;
        }
        for (Bind b : bg.binds()) {
          if (b.rhs() instanceof Closure cl
              && countNodesExceeded(cl.body(), count, MAX_MODULE_SPEC_AST_NODES + 1)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean countNodesExceeded(Expr e, int[] count, int limit) {
    if (e == null) {
      return false;
    }
    if (++count[0] >= limit) {
      return true;
    }
    return switch (e) {
      case App ignored -> false;
      case LitE ignored -> false;
      case ConE ignored -> false;
      case OpE ignored -> false;
      case TickE t -> countNodesExceeded(t.body(), count, limit);
      case CaseE c -> {
        if (countNodesExceeded(c.scrut(), count, limit)) {
          yield true;
        }
        for (Alt a : c.alts()) {
          if (countNodesExceeded(a.rhs(), count, limit)) {
            yield true;
          }
        }
        yield false;
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl && countNodesExceeded(cl.body(), count, limit)) {
            yield true;
          }
        }
        yield countNodesExceeded(l.body(), count, limit);
      }
    };
  }

  /**
   * Pre-pipeline lint gate: verifies before pass 0, attributing the
   * exact first pass on violation. Cold path (see Note [Outlined lint
   * gates]).
   */
  static void verifyBeforePasses(List<JstgPass> passes, Doc doc) {
    try {
      JstgVerify.verify(doc);
    } catch (JstgVerifyException e) {
      throw new JstgVerifyException(e.path(), "before pass " + passes.get(0).name()
          + ": " + e.getMessage());
    }
  }

  /**
   * Post-pass lint gate: verifies the rewritten document, attributing
   * the exact offending pass on violation. Cold path (see Note
   * [Outlined lint gates]).
   */
  static void verifyAfterPass(JstgPass pass, Doc out) {
    try {
      JstgVerify.verify(out);
    } catch (JstgVerifyException e) {
      throw new JstgVerifyException(e.path(), "after pass " + pass.name() + ": " + e.getMessage());
    }
  }

  private static List<JstgPass> resolve(String spec) {
    if (spec.isEmpty() || spec.equals("none")) {
      return List.of();
    }
    if (spec.equals("default")) {
      // Wave 34R: KnownHofSpecializePass runs in default to specialize
      // module-local HOF loops (e.g. downcalls c_transformUnsafe) before
      // LambdaLiftPass. Wave 34T-V2: ResultWrappedTmcPass
      // ("result-wrapped-tmc") runs in default AFTER StreamFoldFusionPass
      // (and the second PeepholeLicmPass that cleans fusion debris), so
      // list producers that fusion reduces to zero allocation are never
      // rewritten into slab accumulators; only genuinely materialized
      // survivor lists use TMC. Its slab accumulator cells lower to
      // Con.tmcSlabPrepend (plain Con.R2 under
      // -Dghcjvm.w34q.disable=true) and its terminator to materializeTmcSlab.
      // Wave 34Z-P2: ConstructorSpecializePass ("constructor-specialize")
      // runs in default AFTER ResultWrappedTmcPass and BEFORE
      // KnownHofSpecializePass, so TMC still sees the same list-producer
      // shapes as before (its pinned either-right-tuple-tmc site is
      // unaffected) while Either/Tuple2 case trees are floated and reduced
      // on TMC-settled input before HOF specialization and lambda lifting.
      // Wave 41: the gates below run AFTER LambdaLiftPass so they see
      // flat top-level producers; each pass re-checks its own system
      // property and returns the input identically when off, so explicit
      // =false restores the thirteen-pass legacy pipeline byte-identically
      // (twelve shape passes plus the always-last forwarder call-through).
      // Batch 81 slot 2: ClosureEnvSlimPass ("closure-env-slim") runs in
      // default AFTER DemandThunkElisionPass (elision leaves dead
      // captures behind) and BEFORE LambdaLiftPass, so the lift budget
      // (maxLambdaLiftFree) applies to live captures only and lift
      // capture repair works on minimal environments. Default-on with no
      // system-property gate (INV-QUAL-006: general-purpose, no
      // benchmark/module/symbol recognition); -O0 ("none") still runs
      // zero passes.
      // Batch 82 slot 2E: ForwarderCallThroughPass
      // ("forwarder-call-through") runs in default LAST, after the Wave 41
      // gates, so every shape-based pass above sees the pre-collapse
      // program unchanged and only Codegen observes the retargeted sites
      // (its import call-site fast paths re-verify them fail-closed).
      // Default-on with no system-property gate (INV-QUAL-006:
      // general-purpose, no benchmark/module/symbol recognition); -O0
      // ("none") still runs zero passes.
      // rem-p2-perf-sub2x: StagedPapCompletePass ("staged-pap-complete")
      // runs in default AFTER DemandThunkElisionPass and BEFORE
      // ClosureEnvSlimPass, so completed direct calls land before capture
      // slimming and lambda lifting (fewer lifted bindings, minimal
      // environments). Default-on with no system-property gate
      // (INV-QUAL-006: general-purpose, keyed only on binder keys, formal
      // counts, and expression shapes); -O0 ("none") still runs zero
      // passes.
      // perf-parity-100pct: PapForwardSplicePass ("pap-forward-splice")
      // runs in default immediately AFTER StagedPapCompletePass, so staged
      // chains through external callees (whose arity the document does not
      // prove) and forwarding uses inside nested closure bodies (which
      // staged-pap-complete fails closed) splice into direct-shaped
      // applications before enum-fold fusion, capture slimming, and lambda
      // lifting see them. Default-on with no system-property gate
      // (INV-QUAL-006: general-purpose, keyed only on binder keys, formal
      // counts, update markers, tick paths, and expression shapes); -O0
      // ("none") still runs zero passes.
      // rem-p2-perf-sub2x: EnumFoldFusionPass ("enum-fold-fusion") runs in
      // default AFTER StagedPapCompletePass and BEFORE ClosureEnvSlimPass,
      // so fused counting loops land before capture slimming and lambda
      // lifting. Default-on with no system-property gate (INV-QUAL-006:
      // general-purpose, keyed only on binder keys, formal counts,
      // representations, and expression shapes); -O0 ("none") still runs
      // zero passes.
      // perf-parity-100pct: IntWordConstFoldPass ("int-word-const-fold")
      // runs in default AFTER the second PeepholeLicmPass and BEFORE
      // ResultWrappedTmcPass, so manifest literal arithmetic settles
      // before TMC, constructor specialization, and HOF specialization
      // see it (folded literals only shrink the program, so later shape
      // passes observe a smaller input). Default-on with no
      // system-property gate (INV-QUAL-006: general-purpose, keyed only
      // on primop names, literal kinds, and expression shapes); -O0
      // ("none") still runs zero passes.
      List<JstgPass> passes = new ArrayList<>(List.of(new CharBuilderSinkPass(),
          new PeepholeLicmPass(), new CountedArrayLoopPass(), new StreamFoldFusionPass(),
          new PeepholeLicmPass(), new IntWordConstFoldPass(), new ResultWrappedTmcPass(),
          new ConstructorSpecializePass(), new KnownHofSpecializePass(),
          new DemandThunkElisionPass(), new StagedPapCompletePass(),
          new PapForwardSplicePass(),
          new EnumFoldFusionPass(), new ClosureEnvSlimPass(), new LambdaLiftPass()));
      if (GrinPointsToEvalDevirtPass.isEnabled()) {
        passes.add(new GrinPointsToEvalDevirtPass());
      }
      if (DemandProducerCloningPass.isEnabled()) {
        passes.add(new DemandProducerCloningPass());
      }
      // perf-parity-100pct: SmallWrapperInlinePass ("small-wrapper-inline")
      // runs in default immediately BEFORE ForwarderCallThroughPass, so
      // inlined wrapper bodies can expose new single-hop forwarder sites
      // that the always-last collapse then retargets. Default-on with no
      // system-property gate (INV-QUAL-006: general-purpose, keyed only on
      // binding shape, saturation, and node budgets); -O0 ("none") still
      // runs zero passes.
      // perf-parity-100pct (tail-loop-b2): FoldCasePass ("fold-case"),
      // LoopBodyNormalizePass ("loop-body-normalize"), TailLoopPass
      // ("tail-loop"), and SaturatedTailCallPass ("saturated-tail-call")
      // run in default immediately BEFORE SmallWrapperInlinePass, so case
      // dispatch, let nesting, case-of-case towers, and permuted tail-call
      // wrappers normalize before wrapper inlining exposes sites for the
      // final forwarder collapse. Default-on with no system-property gate
      // (INV-QUAL-006: general-purpose, keyed only on binder keys, formal
      // counts, update markers, cost centres, alternative kinds, literal
      // equality, and expression shapes); -O0 ("none") still runs zero
      // passes.
      passes.add(new FoldCasePass());
      passes.add(new LoopBodyNormalizePass());
      passes.add(new TailLoopPass());
      passes.add(new SaturatedTailCallPass());
      passes.add(new SmallWrapperInlinePass());
      passes.add(new ForwarderCallThroughPass());
      return List.copyOf(passes);
    }
    List<JstgPass> out = new ArrayList<>();
    for (String name : spec.split(",")) {
      String n = name.trim();
      if (n.isEmpty()) {
        continue;
      }
      out.add(forName(n));
    }
    return out;
  }

  /** Resolve one pass name; public for tooling and tests. */
  public static JstgPass forName(String name) {
    return switch (name) {
      case "result-wrapped-tmc" -> new ResultWrappedTmcPass();
      case "char-builder-sink" -> new CharBuilderSinkPass();
      case "peephole-licm" -> new PeepholeLicmPass();
      case "stream-fold" -> new StreamFoldFusionPass();
      case "counted-array-loop" -> new CountedArrayLoopPass();
      case "int-word-const-fold" -> new IntWordConstFoldPass();
      case "constructor-specialize" -> new ConstructorSpecializePass();
      case "known-hof-specialize" -> new KnownHofSpecializePass();
      case "demand-thunk-elision" -> new DemandThunkElisionPass();
      case "staged-pap-complete" -> new StagedPapCompletePass();
      case "pap-forward-splice" -> new PapForwardSplicePass();
      case "enum-fold-fusion" -> new EnumFoldFusionPass();
      case "closure-env-slim" -> new ClosureEnvSlimPass();
      case "lambda-lift" -> new LambdaLiftPass();
      case "grin-points-to-eval-devirt" -> new GrinPointsToEvalDevirtPass();
      case "demand-producer-clone" -> new DemandProducerCloningPass();
      case "small-wrapper-inline" -> new SmallWrapperInlinePass();
      case "forwarder-call-through" -> new ForwarderCallThroughPass();
      case "fold-case" -> new FoldCasePass();
      case "loop-body-normalize" -> new LoopBodyNormalizePass();
      case "tail-loop" -> new TailLoopPass();
      case "saturated-tail-call" -> new SaturatedTailCallPass();
      case StingySelectorPeekPass.NAME -> new StingySelectorPeekPass();
      default -> throw new IllegalArgumentException("unknown JSTG opt pass " + name);
    };
  }

  /**
   * Re-file the per-binder facts intake for a rewritten document so the
   * new identity stays consumable by {@code Admission} and
   * {@code Writer}. Arity-sensitive facts are dropped exactly when a pass
   * changed the closure arity or RHS kind.
   *
   * <p>Local binder ordinals reset per top-level closure, so equal keys
   * across sibling closures name distinct binders. Carried facts resolve by
   * {@code Bind} identity first (passes often leave a {@code Bind} reference
   * untouched), then by per-top-level-scope key (in-place rewrites keep
   * local binds inside the same top-level bind; {@code LambdaLiftPass} lifts
   * to fresh global names that simply carry no facts). Like {@link
   * ghcjvm.compiler.Reader}, collided keys are omitted from the key-level
   * map while every carried {@code Bind} keeps its own exact facts.
   */
  static void carryFacts(Doc from, Doc to) {
    // See Note [Identity-stable no-op passes]: an identical reference
    // changed no bytes, so there is nothing to file.
    if (to == null || from == to) {
      return;
    }
    // See Note [Facts-carry fast path]: no filed facts means nothing to
    // carry; skip both census walks.
    if (!ImportDirectLowering.hasAnyOptFacts(from)) {
      carryEmpty(from, to);
      return;
    }
    String version = ImportDirectLowering.docVersion(from);
    if (version == null) {
      version = Abi.JSTG_ABI.substring("jstg-".length());
    }
    // Untouched Bind references (identity) plus per-top-level-scope maps for
    // rebuilt binds. Identity covers passes that reuse Bind objects;
    // scope maps cover in-place nested rewrites. All five census maps
    // are pre-sized from the top-level bind count (one cheap item-list
    // scan): on binder-heavy modules the default-sized tables rehashed
    // repeatedly per rewriting pass while filing the same entries.
    int topBindCount = 0;
    for (Item item : from.bindings()) {
      if (item instanceof BindGroup g) {
        topBindCount += g.binds().size();
      }
    }
    int censusCap = (int) Math.min(1L << 17, Math.max(64L, (long) topBindCount * 2L + 1));
    int seenCap = (int) Math.min(1L << 17, Math.max(64L, (long) topBindCount * 4L + 1));
    IdentityHashMap<Bind, Bind> identityOld = new IdentityHashMap<>(censusCap);
    // Order-free lookup maps: only get/put are ever issued (never iterated),
    // so HashMap filing is observationally identical to the old ordered maps.
    Map<String, Bind> oldTopBinds = new HashMap<>(censusCap);
    Map<String, Map<String, Bind>> oldByTopScope = new HashMap<>(censusCap);
    for (Item item : from.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          identityOld.put(b, b);
          String topKey = b.binder().id().key();
          oldTopBinds.put(topKey, b);
          // The per-top scope map is created lazily by collectOldNested on
          // the first nested bind (see below): most top binds nest nothing,
          // and the old eager computeIfAbsent allocated an empty map per
          // top bind per rewriting pass on binder-heavy modules.
          collectOldNested(b, topKey, oldByTopScope, identityOld);
        }
      }
    }
    Map<String, OptFacts> carriedKeyFacts = new HashMap<>(censusCap);
    IdentityHashMap<Bind, OptFacts> carriedBindFacts = new IdentityHashMap<>(censusCap);
    Set<String> seenKeys = new HashSet<>(seenCap);
    Set<String> collidedKeys = new HashSet<>(censusCap);
    boolean any = false;
    for (Item item : to.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind cur : g.binds()) {
          String topKey = cur.binder().id().key();
          if (carryOne(from, cur, topKey, true, identityOld, oldTopBinds, oldByTopScope,
              carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys)) {
            any = true;
          }
          carryNested(from, cur, topKey, identityOld, oldTopBinds, oldByTopScope,
              carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
        }
      }
    }
    if ((any || !carriedBindFacts.isEmpty()) && !"2.3-draft".equals(version)) {
      version = "2.3-draft";
    }
    ImportDirectLowering.registerDoc(to, version, carriedKeyFacts, carriedBindFacts);
  }

  /**
   * File the empty facts intake for a rewrite whose input filed no
   * facts. Reproduces the main path's version rule exactly: an empty
   * carry never promotes to {@code 2.3-draft}. See Note [Facts-carry
   * fast path].
   */
  static void carryEmpty(Doc from, Doc to) {
    String version = ImportDirectLowering.docVersion(from);
    if (version == null) {
      version = Abi.JSTG_ABI.substring("jstg-".length());
    }
    ImportDirectLowering.registerDoc(to, version, Map.of(), Map.of());
  }

  /**
   * Resolve one rewritten {@code Bind} to its facts and record them.
   * Returns true when facts were carried for {@code cur}.
   */
  private static boolean carryOne(Doc from, Bind cur, String topKey, boolean isTop,
      IdentityHashMap<Bind, Bind> identityOld, Map<String, Bind> oldTopBinds,
      Map<String, Map<String, Bind>> oldByTopScope, Map<String, OptFacts> carriedKeyFacts,
      IdentityHashMap<Bind, OptFacts> carriedBindFacts, Set<String> seenKeys,
      Set<String> collidedKeys) {
    String key = cur.binder().id().key();
    if (!seenKeys.add(key)) {
      collidedKeys.add(key);
      carriedKeyFacts.remove(key);
    }
    Bind old = identityOld.get(cur);
    if (old == null) {
      if (isTop) {
        old = oldTopBinds.get(key);
      } else {
        Map<String, Bind> scope = oldByTopScope.get(topKey);
        if (scope != null) {
          old = scope.get(key);
        }
      }
    }
    OptFacts facts =
        old != null ? ImportDirectLowering.optFactsFor(from, old)
            : ImportDirectLowering.optFactsFor(from, key);
    if (facts == null) {
      return false;
    }
    OptFacts next = null;
    if (cur.rhs() instanceof Closure curCl) {
      if (old != null && old.rhs() instanceof Closure oldCl
          && oldCl.args().size() == curCl.args().size()) {
        next = facts;
      } else if (facts.tagSig() != null || facts.cpr() != null) {
        next = new OptFacts(facts.tagSig(), null, null, facts.cpr());
      }
    } else if (!(cur.rhs() instanceof Closure) && (facts.tagSig() != null || facts.cpr() != null)) {
      // Value-level facts survive a closure->constructor kind change;
      // arity facts cannot.
      next = new OptFacts(facts.tagSig(), null, null, facts.cpr());
    }
    if (next == null) {
      return false;
    }
    carriedBindFacts.put(cur, next);
    if (!collidedKeys.contains(key)) {
      carriedKeyFacts.put(key, next);
    }
    return true;
  }

  /** Recursively carry facts for the nested binds of one rewritten bind. */
  private static void carryNested(Doc from, Bind parent, String topKey,
      IdentityHashMap<Bind, Bind> identityOld, Map<String, Bind> oldTopBinds,
      Map<String, Map<String, Bind>> oldByTopScope, Map<String, OptFacts> carriedKeyFacts,
      IdentityHashMap<Bind, OptFacts> carriedBindFacts, Set<String> seenKeys,
      Set<String> collidedKeys) {
    if (parent.rhs() instanceof Closure c) {
      carryNestedExpr(from, c.body(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
    }
  }

  private static void carryNestedExpr(Doc from, Expr e, String topKey,
      IdentityHashMap<Bind, Bind> identityOld, Map<String, Bind> oldTopBinds,
      Map<String, Map<String, Bind>> oldByTopScope, Map<String, OptFacts> carriedKeyFacts,
      IdentityHashMap<Bind, OptFacts> carriedBindFacts, Set<String> seenKeys,
      Set<String> collidedKeys) {
    if (e instanceof CaseE c) {
      carryNestedExpr(from, c.scrut(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
      for (var a : c.alts()) {
        carryNestedExpr(from, a.rhs(), topKey, identityOld, oldTopBinds, oldByTopScope,
            carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        carryOne(from, b, topKey, false, identityOld, oldTopBinds, oldByTopScope,
            carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
        carryNested(from, b, topKey, identityOld, oldTopBinds, oldByTopScope, carriedKeyFacts,
            carriedBindFacts, seenKeys, collidedKeys);
      }
      carryNestedExpr(from, l.body(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
    } else if (e instanceof TickE t) {
      carryNestedExpr(from, t.body(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
    }
  }

  /**
   * File every nested bind of one old top-level bind into its scope map,
   * creating that scope map only when a nested bind is actually found (a
   * missing scope reads identically to an empty one in {@code carryOne}).
   */
  private static void collectOldNested(Bind b, String topKey,
      Map<String, Map<String, Bind>> oldByTopScope, IdentityHashMap<Bind, Bind> identityOld) {
    if (b.rhs() instanceof Closure c) {
      collectOldNestedExpr(c.body(), topKey, oldByTopScope, identityOld);
    }
  }

  private static void collectOldNestedExpr(Expr e, String topKey,
      Map<String, Map<String, Bind>> oldByTopScope, IdentityHashMap<Bind, Bind> identityOld) {
    if (e instanceof CaseE c) {
      collectOldNestedExpr(c.scrut(), topKey, oldByTopScope, identityOld);
      for (var a : c.alts()) {
        collectOldNestedExpr(a.rhs(), topKey, oldByTopScope, identityOld);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        identityOld.put(b, b);
        oldByTopScope.computeIfAbsent(topKey, k -> new HashMap<>())
            .put(b.binder().id().key(), b);
        collectOldNested(b, topKey, oldByTopScope, identityOld);
      }
      collectOldNestedExpr(l.body(), topKey, oldByTopScope, identityOld);
    } else if (e instanceof TickE t) {
      collectOldNestedExpr(t.body(), topKey, oldByTopScope, identityOld);
    }
  }

  /** Every {@link Bind} in the document, top-level and nested. */
  static Map<String, Bind> allBinds(Doc doc) {
    // Pre-sized from the item count (see the carryFacts census note):
    // nested binds only grow the map past this hint on let-heavy docs.
    int cap = (int) Math.min(1L << 17, Math.max(64L, (long) doc.bindings().size() * 16L + 1));
    Map<String, Bind> out = new LinkedHashMap<>(cap);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.put(b.binder().id().key(), b);
          collectBinds(b, out);
        }
      }
    }
    return out;
  }

  private static void collectBinds(Bind b, Map<String, Bind> out) {
    if (b.rhs() instanceof Closure c) {
      collectExpr(c.body(), out);
    }
  }

  private static void collectExpr(Expr e, Map<String, Bind> out) {
    if (e instanceof CaseE c) {
      collectExpr(c.scrut(), out);
      for (var a : c.alts()) {
        collectExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.put(b.binder().id().key(), b);
        collectBinds(b, out);
      }
      collectExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectExpr(t.body(), out);
    }
  }

  /**
   * Wave 41 (iso-w41-01) {@code "stingy-selector-peek"} pipeline entry: a
   * pure-analysis pass over selector-thunk {@code let} sites. It validates
   * every single-projection site with the same fail-closed rules the
   * emitter revalidates (see Note [Stingy Allocation-Site Selector
   * Peeking] in {@code Codegen}), records per-module A/B stats, and returns
   * the document unchanged: emission alone decides the peek behind the
   * per-compilation flag. Deliberately absent from {@code "default"} so the
   * default pipeline stays stats-identical until the A/B proves the pass
   * out. See Note [Stingy Allocation-Site Selector Peeking].
   */
  static final class StingySelectorPeekPass implements JstgPass {
    static final String NAME = "stingy-selector-peek";

    /** Wave 22A gates this mirror honors (same keys as SelectorThunkLowering). */
    private static final String PROP_CODEGEN = "ghcjvm.codegen.selectorThunk";
    private static final String PROP_RTS = "ghcjvm.rts.selectorThunk";

    @Override
    public String name() {
      return NAME;
    }

    @Override
    public Doc apply(OptCtx ctx, Doc doc) {
      List<Bind> binds = new ArrayList<>();
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            binds.add(b);
            collectAll(b, binds);
          }
        }
      }
      for (Bind b : binds) {
        String verdict = classify(doc, b);
        if (verdict != null) {
          ctx.recordMatch(NAME, verdict);
        }
      }
      return doc;
    }

    private static void collectAll(Bind b, List<Bind> out) {
      if (b.rhs() instanceof Closure c) {
        collectAllExpr(c.body(), out);
      }
    }

    private static void collectAllExpr(Expr e, List<Bind> out) {
      if (e instanceof CaseE c) {
        collectAllExpr(c.scrut(), out);
        for (var a : c.alts()) {
          collectAllExpr(a.rhs(), out);
        }
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          out.add(b);
          collectAll(b, out);
        }
        collectAllExpr(l.body(), out);
      } else if (e instanceof TickE t) {
        collectAllExpr(t.body(), out);
      }
    }

    /**
     * Mirror of the emitter classifier using only public JSTG API (the
     * {@code opt} package cannot see the package-private
     * {@code SelectorThunkLowering}). Returns {@code "single"} for
     * single-constructor tycons, {@code "multi"} for multi-constructor
     * sums, or null when the site declines the peek. A structural
     * inconsistency the emitter would decline (missing gates, bad lanes)
     * declines here too; a hard internal contradiction (a projection the
     * descriptor cannot supply) fails closed.
     */
    static String classify(Doc doc, Bind bind) {
      if (!Boolean.parseBoolean(System.getProperty(PROP_CODEGEN, "true"))
          || !Boolean.parseBoolean(System.getProperty(PROP_RTS, "true"))) {
        return null;
      }
      if (!(bind.rhs() instanceof Closure cl)) {
        return null;
      }
      if (!cl.args().isEmpty() || !"updatable".equals(cl.update())) {
        return null;
      }
      if (!(cl.body() instanceof CaseE c)) {
        return null;
      }
      if (!(c.scrut() instanceof App scrut) || !scrut.args().isEmpty()) {
        return null;
      }
      Ident target = scrut.fun();
      if (c.alts().size() != 1) {
        return null;
      }
      Alt alt = c.alts().get(0);
      if (!"data".equals(alt.c())) {
        return null;
      }
      if (!(alt.rhs() instanceof App proj) || !proj.args().isEmpty()) {
        return null;
      }
      List<Binder> binders = alt.binders();
      if (binders.isEmpty()) {
        return null;
      }
      int binderPos = -1;
      for (int i = 0; i < binders.size(); i++) {
        if (binders.get(i).id().key().equals(proj.fun().key())) {
          binderPos = i;
          break;
        }
      }
      if (binderPos < 0) {
        return null;
      }
      Binder projected = binders.get(binderPos);
      if (projected.reps().size() != 1 || !projected.reps().get(0).isRef()) {
        return null;
      }
      int refIndex = 0;
      for (int i = 0; i < binderPos; i++) {
        Binder b = binders.get(i);
        if (b.reps().size() == 1 && b.reps().get(0).isRef()) {
          refIndex++;
        } else if (b.reps().size() != 1 || b.reps().get(0).isVoid()) {
          // Zero-width lanes carry no value; skip without failing.
        } else {
          // A word lane: not counted in the reference numbering.
        }
      }
      String conKey = alt.con() == null ? null : alt.con().key();
      if (conKey == null || doc.constructors() == null) {
        return null;
      }
      Constructor desc = doc.constructors().get(conKey);
      if (desc == null || desc.fieldReps() == null) {
        return null;
      }
      if (desc.fieldReps().size() != binders.size()) {
        return null;
      }
      int words = 0;
      int refs = 0;
      for (Rep fr : desc.fieldReps()) {
        if (fr == null || fr.isVoid()) {
          return null;
        }
        if (fr.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
      if (Con.shape(words, refs) == Con.Shape.N) {
        return null;
      }
      if (refIndex < 0 || refIndex >= refs) {
        throw new IllegalStateException(
            "stingy-selector-peek: field lane out of range for " + conKey);
      }
      Set<String> free = new HashSet<>();
      collectFree(cl.body(), free);
      if (c.binder() != null) {
        free.remove(c.binder().id().key());
      }
      for (Binder b : binders) {
        free.remove(b.id().key());
      }
      if (!free.equals(Set.of(target.key()))) {
        return null;
      }
      if (desc.tycon() == null || doc.tycons() == null) {
        return null;
      }
      TyConEntry tycon = doc.tycons().get(desc.tycon().key());
      if (tycon == null || tycon.constructors() == null || tycon.constructors().isEmpty()) {
        return null;
      }
      return tycon.constructors().size() == 1 ? "single" : "multiple";
    }

    private static void collectFree(Expr e, Set<String> out) {
      if (e == null) {
        return;
      }
      switch (e) {
        case App app -> {
          out.add(app.fun().key());
          for (Arg a : app.args()) {
            if (a instanceof VarArg va) {
              out.add(va.id().key());
            }
          }
        }
        case LitE ignored -> {}
        case ConE con -> {
          out.add(con.con().key());
          for (Arg a : con.args()) {
            if (a instanceof VarArg va) {
              out.add(va.id().key());
            }
          }
        }
        case OpE op -> {
          for (Arg a : op.args()) {
            if (a instanceof VarArg va) {
              out.add(va.id().key());
            }
          }
        }
        case CaseE c -> {
          collectFree(c.scrut(), out);
          for (Alt a : c.alts()) {
            collectFree(a.rhs(), out);
          }
        }
        case LetE l -> {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure cl) {
              collectFree(cl.body(), out);
            }
          }
          collectFree(l.body(), out);
        }
        case TickE t -> collectFree(t.body(), out);
      }
    }
  }
}
