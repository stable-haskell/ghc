// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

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
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Predicate;

/**
 * Wave 26B cold-arm outlining: cure the {@code +28%} Graal compile cliff on
 * giant generated methods.
 *
 * <p>Root cause: {@code alg}/{@code prim} mega-cases (many arms or heavy arm
 * bodies, as in {@code puzzle}, {@code simple}, {@code rewrite},
 * {@code parstof}, {@code anna}) lower every arm inline into a single
 * {@code b<N>} / {@code b<N>$direct} method of {@code 2,500-8,000} bytecode
 * bytes, forcing JVMCI/libgraal to spend {@code +1.5s to +3.9s} per fork
 * compiling huge IR graphs on short CLI runs.
 *
 * <p>This pass runs once per compilation (from the {@link Codegen}
 * constructor, right after the source-location rewrite and before entry
 * labels, purity, and emission, so every downstream pass sees the lifted
 * document). When an {@code alg}/{@code prim} case has many arms
 * ({@value #MIN_ARMS} or more) or exceeds a clean inline weight budget
 * ({@value #CASE_WEIGHT_BUDGET} AST nodes), each heavy arm (at or above
 * {@value #ARM_OUTLINE_MIN_WEIGHT} nodes; w271-s2d tier 2 additionally
 * lifts medium arms down to {@link ClassLimits#ARM_LIFT_FLOOR_WEIGHT}
 * while the residual inline weight exceeds
 * {@link ClassLimits#INLINE_CASE_WEIGHT_MAX}; w278-s2d tier 3 additionally
 * always outlines the unshadowed default failure arm at or above the
 * floor; w289-e02 additionally outlines diverging ERROR arms (tail call
 * to a dead-end global) at any weight in multi-arm cases, gives tier 3 a
 * byte leg ({@link HotMethodOutliner#COLD_ARM_MIN_BYTES}) beside the
 * weight floor, and lifts cold arms before hot arms in tier 2, so cold
 * exception arms never inflate a hot worker frame; w290-e02 generalizes
 * the byte leg to tier 2 itself ({@link
 * HotMethodOutliner#isTier2Liftable}: weight floor OR cold byte leg, so
 * byte-heavy lit/data arms lift when they drive the residual over the
 * hot-inline comfort target), charges let-bound closure capture packs
 * and per-rep pattern-binder stores in the byte estimator, and tracks
 * the tier-2 residual with the rep-aware outlined call site ({@link
 * HotMethodOutliner#outlinedCallBytes}) instead of a flat per-arg rate;
 * w291-e01 additionally keeps arms calling the enclosing function or its
 * recursive group inline in every tier ({@link
 * HotMethodOutliner#shouldKeepInlineRecursive}: a {@code default} there
 * is the recursive continuation, not a failure arm) and restricts a
 * small case qualified only by a cold/error arm to lifting that cold arm
 * alone, so the w286/w289 byte legs no longer cascade lifts onto the
 * hot arms of recursive loops; w294-e04 additionally extends the
 * recursive guard to LOCAL enclosing functions (let-bound closures and
 * let-rec groups, via {@link #localFunKeys}: a local recursive loop's arm
 * tail-calling its own local function is the hot continuation exactly as
 * a top-level one is, and outlining it put a generic $arm call on every
 * local iteration), recognises a throw arm whose tail is a nested
 * all-error case as diverging (not only a bare dead-end App), and never
 * lets a recursive-kept default qualify a case as cold)
 * is lifted into a fresh
 * module-local function {@code <fun>$arm<case>_<arm>} taking the case
 * binder plus the pattern binders plus any enclosing value locals as
 * parameters, and the arm is replaced by a saturated call. The hot switch
 * dispatch keeps only the tag switch, field reads, and calls, so the
 * entry method stays compact (below C2 {@code HugeMethodLimit} and the
 * {@code <800B} dispatch budget the Wave 26B check pins), while each arm
 * compiles to its own ordinary {@code b<N>} / {@code b<N>$direct} methods.
 *
 * <p>Soundness: a lifted arm is an ordinary function call, so the existing
 * call/return machinery (explicit frames, {@code Abi} status returns,
 * {@code INV-STACK-001..005}, suspension and async-unwind paths) applies
 * unchanged; {@link ghcjvm.rts.Loader} accepts the emitted methods because
 * they are ordinary entry blocks. Lifting is fail-closed: an arm is kept
 * inline unless every free reference is a pattern binder, the case binder,
 * an enclosing plain value local, or a module-global/imported key; arms
 * referencing join points ({@code noEscape} local closures, which are
 * block labels rather than values), exceeding the register budget, or
 * tripping trial admission stay inline. Small arms stay inline so the
 * hot dispatch keeps direct-threaded shape.
 *
 * <p>Committed on (Wave 26B graduate; no kill switch).
 *
 * <p>Note [B3 Compiler Lowering Perf]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Batch-129 follow-up pass over the lowering/outliner hot paths (cold-arm
 * outlining, comprehension sums, hot-method outlining, worker/import
 * lowerings, optimistic eval, PAP coalescing, ref-slot nulling, region
 * escape, SCC supermethods, selector/single-entry thunks, speculative
 * IS loops, TMC, wide constructors, the worker bridge). One shared
 * discipline, 100% general-purpose (keyed only on shapes, arities, and
 * counts; zero workload, symbol, module, or constant recognition; zero
 * new flags, properties, or environment reads):
 *
 * <ul>
 *   <li>Presized collections: every per-expression/per-binding
 *   {@code ArrayList}/{@code HashMap}/{@code HashSet} is built with the
 *   exact capacity its fill site proves (argument counts, alternative
 *   counts, known put counts), so hot lowering never regrows or rehashes.
 *   <li>Hoisted invariant descriptors: repeated {@code ClassDesc}/
 *   {@code MethodTypeDesc} parses, array-type descriptors, hex formatters,
 *   and filename suffixes are {@code static final} constants, and
 *   per-shape method types are memoized per lane signature (identity
 *   across compilations).
 *   <li>Linear single-pass scans: per-arm weights are computed once and
 *   reused for the budget gate and the lift walk; successor lists sort
 *   one presized copy instead of a set-plus-list pair; fused hit counting
 *   replaces candidate-plus-hit lists; indexed loops replace per-node
 *   iterator allocations; order-unobserved sets are {@code HashSet}.
 *   <li>Unchanged outcomes: emission, verdicts, refusal texts, and
 *   determinism are byte-identical; every change is covered by
 *   {@code PerfCompilerLoweringB3Check} ({@code +} / {@code -} /
 *   regression).
 * </ul>
 */
public final class ColdArmOutlining {
  private ColdArmOutlining() {}

  /** Minimum alternatives for a case to qualify by arm count. */
  public static final int MIN_ARMS = 8;

  /** Case AST weight that qualifies regardless of arm count. */
  public static final int CASE_WEIGHT_BUDGET = ClassLimits.INLINE_CASE_WEIGHT_MAX;

  /** Arms at or above this weight are outlined from a qualifying case. */
  public static final int ARM_OUTLINE_MIN_WEIGHT = 24;

  /** Outcome of the rewrite: the (possibly unchanged) document plus added binds. */
  public record Result(Doc doc, List<Bind> added) {}

  /**
   * Rewrite {@code doc}, lifting heavy arms of mega-cases into fresh
   * top-level functions (committed on: Wave 26B graduate, no kill switch).
   * Returns the input document unchanged when nothing qualifies. Added
   * binds are trial-admitted and any refused lift is dropped (the arm stays
   * inline), iterating to a fixpoint; a persistent failure returns the
   * original document.
   */
  public static Result rewrite(Doc doc, Admission admission, Predicate<Ident> substituted) {
    Set<String> excluded = new LinkedHashSet<>();
    for (int round = 0; round < 4; round++) {
      Result attempt = rewriteOnce(doc, admission, substituted, excluded);
      if (attempt.added().isEmpty()) {
        return attempt;
      }
      Admission probe = admission.withOverlay(Map.of(doc.module(), attempt.doc()));
      // B3 misc: size the refusal list to the added binds (its max size).
      List<String> refused = new ArrayList<>(attempt.added().size());
      for (Bind b : attempt.added()) {
        Admission.Verdict v;
        try {
          v = probe.admitBind(attempt.doc(), b);
        } catch (RuntimeException e) {
          v = null;
        }
        if (v == null || v.refusal() != null) {
          refused.add(b.binder().id().name());
        }
      }
      if (refused.isEmpty()) {
        return attempt;
      }
      excluded.addAll(refused);
    }
    return new Result(doc, List.of());
  }

  /**
   * Admit the added binds and merge their verdicts into the base map (the
   * {@link Codegen} constructor pattern for synthetic bindings). Call only
   * with a {@link Result} whose binds trial-admitted cleanly.
   */
  public static Map<String, Admission.Verdict> extendVerdicts(
      Admission adm, Doc fixed, List<Bind> added, Map<String, Admission.Verdict> base) {
    Map<String, Admission.Verdict> out = new HashMap<>(base);
    for (Bind b : added) {
      out.put(b.binder().id().key(), adm.admitBind(fixed, b));
    }
    return out;
  }

  // ------------------------------------------------------------ one round

  private static final class Ctx {
    final Doc doc;
    final Admission admission;
    final Predicate<Ident> substituted;
    final Set<String> topKeys = new LinkedHashSet<>();
    final Set<String> ctorKeys = new LinkedHashSet<>();
    // w289-e02: keys of dead-end (never-returning) globals declared in
    // this document: top-level Closure binds carrying the deadEnd claim
    // and externals filed deadEnd. An arm tail-calling one of these is a
    // cold ERROR arm; see isErrorArm. Imported dead-end callees not
    // declared here are still recognised through the admission probe in
    // deadEndGlobal.
    final Set<String> deadEndKeys = new LinkedHashSet<>();
    final Set<String> excluded;
    final List<Bind> added = new ArrayList<>();
    final Set<String> addedKeys = new LinkedHashSet<>();
    String funName = "";
    // w291-e01: keys of the enclosing function (or its recursive group):
    // an arm referencing one is the recursive hot continuation and stays
    // inline in every tier; see HotMethodOutliner.shouldKeepInlineRecursive.
    // w294-e04: the set is extended on entry to every local closure body
    // (localFunKeys), so arms of a local let-rec loop calling the local
    // function are classified recursive too, not only top-level loops.
    Set<String> funKeys = Set.of();
    String funCcs = "none";
    int caseSeq;

    Ctx(Doc doc, Admission admission, Predicate<Ident> substituted, Set<String> excluded) {
      this.doc = doc;
      this.admission = admission;
      this.substituted = substituted;
      this.excluded = excluded;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            topKeys.add(b.binder().id().key());
            if (b.rhs() instanceof Closure cl && cl.deadEnd()) {
              deadEndKeys.add(b.binder().id().key());
            }
          }
        } else if (item instanceof Jstg.StringItem s) {
          topKeys.add(s.binder().id().key());
        }
      }
      if (doc.externals() != null) {
        for (Jstg.External ext : doc.externals().values()) {
          if (ext != null && ext.deadEnd() && ext.id() != null) {
            deadEndKeys.add(ext.id().key());
          }
        }
      }
      for (Map.Entry<String, Jstg.Constructor> e : doc.constructors().entrySet()) {
        ctorKeys.add(e.getKey());
        if (e.getValue() != null && e.getValue().id() != null) {
          ctorKeys.add(e.getValue().id().key());
        }
      }
    }

    boolean global(Ident id) {
      if (id == null) {
        return false;
      }
      // See Note [B3 Compiler Lowering Perf]: one key read for the three
      // membership probes (pure lookup hoist; same verdicts).
      String key = id.key();
      if (topKeys.contains(key) || addedKeys.contains(key)
          || ctorKeys.contains(key) || deadEndKeys.contains(key)) {
        return true;
      }
      try {
        return admission.top(id) != null;
      } catch (RuntimeException e) {
        return false;
      }
    }
  }

  private static Result rewriteOnce(
      Doc doc, Admission admission, Predicate<Ident> substituted, Set<String> excluded) {
    Ctx ctx = new Ctx(doc, admission, substituted, excluded);
    List<Item> items = new ArrayList<>(doc.bindings().size() + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>(g.binds().size());
        // w291-e01: recursive-group keys guard mutual recursion too
        // (nqueens-style queens/try pairs), not just direct self-calls.
        Set<String> groupKeys = Set.of();
        if (g.rec()) {
          groupKeys = new LinkedHashSet<>(g.binds().size() * 2 + 1);
          for (Bind gb : g.binds()) {
            groupKeys.add(gb.binder().id().key());
          }
        }
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && !substituted.test(b.binder().id())) {
            Ident bid = b.binder().id();
            ctx.funName = bid.ord() > 0 ? bid.name() + "$" + bid.ord() : bid.name();
            ctx.funKeys = g.rec() ? groupKeys : Set.of(bid.key());
            ctx.funCcs = cl.ccs();
            ctx.caseSeq = 0;
            // See Note [B3 Compiler Lowering Perf]: presized to the
            // proven formal count (no regrow on the hot rewrite path).
            Map<String, Binder> env = new LinkedHashMap<>(cl.args().size() * 2 + 1);
            for (Binder a : cl.args()) {
              env.put(a.id().key(), a);
            }
            Expr nb = rewriteExpr(cl.body(), env, Set.of(), ctx);
            if (nb != cl.body()) {
              binds.add(new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
                  cl.free(), cl.args(), nb, cl.typeReps(), cl.deadEnd())));
            } else {
              binds.add(b);
            }
          } else {
            binds.add(b);
          }
        }
        items.add(binds.equals(g.binds()) ? item
            : new BindGroup(g.rec(), List.copyOf(binds)));
      } else {
        items.add(item);
      }
    }
    if (ctx.added.isEmpty()) {
      return new Result(doc, List.of());
    }
    items.add(new BindGroup(false, List.copyOf(ctx.added)));
    return new Result(new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface()),
        List.copyOf(ctx.added));
  }

  // ------------------------------------------------------------ traversal

  private static Expr rewriteExpr(Expr e, Map<String, Binder> env, Set<String> joins, Ctx ctx) {
    switch (e) {
      case LitE ignored -> {
        return e;
      }
      case App ignored -> {
        return e;
      }
      case ConE ignored -> {
        return e;
      }
      case OpE ignored -> {
        return e;
      }
      case TickE t -> {
        Expr nb = rewriteExpr(t.body(), env, joins, ctx);
        return nb == t.body() ? e : new TickE(t.tick(), nb);
      }
      case LetE l -> {
        Map<String, Binder> inner = new LinkedHashMap<>(env);
        Set<String> innerJoins = joins;
        for (Bind b : l.binds()) {
          inner.put(b.binder().id().key(), b.binder());
          if (l.noEscape() && b.rhs() instanceof Closure) {
            if (innerJoins == joins) {
              innerJoins = new LinkedHashSet<>(joins);
            }
            innerJoins.add(b.binder().id().key());
          }
        }
        List<Bind> nbinds = new ArrayList<>(l.binds().size());
        boolean dirty = false;
        for (Bind b : l.binds()) {
          Rhs rhs = b.rhs();
          if (rhs instanceof Closure cl) {
            Map<String, Binder> cenv = new LinkedHashMap<>(inner);
            for (Binder a : cl.args()) {
              cenv.put(a.id().key(), a);
            }
            // w294-e04: entering this local function body extends the
            // enclosing-function set saved/restored around the recursion,
            // so case arms inside this closure that tail-call it (or a
            // let-rec sibling) classify as recursive hot continuations
            // via callsEnclosingFun, exactly like top-level loops.
            Set<String> savedFunKeys = ctx.funKeys;
            ctx.funKeys = localFunKeys(savedFunKeys, l, b.binder());
            Expr nb = rewriteExpr(cl.body(), cenv, innerJoins, ctx);
            ctx.funKeys = savedFunKeys;
            if (nb != cl.body()) {
              rhs = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
                  nb, cl.typeReps(), cl.deadEnd());
              dirty = true;
            }
          }
          nbinds.add(dirty && rhs != b.rhs() ? new Bind(b.binder(), rhs) : b);
        }
        Expr nb = rewriteExpr(l.body(), inner, innerJoins, ctx);
        if (nb != l.body()) {
          dirty = true;
        }
        if (!dirty) {
          return e;
        }
        return new LetE(l.noEscape(), l.rec(), List.copyOf(nbinds), nb);
      }
      case CaseE c -> {
        Expr ns = rewriteExpr(c.scrut(), env, joins, ctx);
        Map<String, Binder> armBase = new LinkedHashMap<>(env);
        armBase.put(c.binder().id().key(), c.binder());
        List<Alt> nalts = new ArrayList<>(c.alts().size());
        boolean dirty = ns != c.scrut();
        for (Alt a : c.alts()) {
          // B3 misc: one scope frame reused across arms instead of one
          // O(env) copy per arm (mega-cases carry 8+ arms). Each arm's
          // binders are installed over `armBase` with the previous values
          // saved and restored afterwards, so every lookup during the arm
          // resolves exactly as the per-arm copy did (`LinkedHashMap.put`
          // keeps position on overwrite and every saved value is restored).
          // Env values are never null (only `Binder`s are installed), so a
          // null `put` result means the key was absent.
          List<Binder> scope = a.binders();
          String[] keys = new String[scope.size()];
          Binder[] saved = new Binder[scope.size()];
          int claimed = 0;
          for (int i = 0, n = scope.size(); i < n; i++) {
            Binder b = scope.get(i);
            String k = b.id().key();
            boolean dup = false;
            for (int j = 0; j < claimed; j++) {
              if (keys[j].equals(k)) {
                dup = true;
                break;
              }
            }
            if (!dup) {
              keys[claimed] = k;
              saved[claimed] = armBase.put(k, b);
              claimed++;
            } else {
              armBase.put(k, b);
            }
          }
          Expr nr = rewriteExpr(a.rhs(), armBase, joins, ctx);
          for (int j = claimed - 1; j >= 0; j--) {
            if (saved[j] == null) {
              armBase.remove(keys[j]);
            } else {
              armBase.put(keys[j], saved[j]);
            }
          }
          if (nr != a.rhs()) {
            dirty = true;
          }
          nalts.add(nr == a.rhs() ? a
              : new Alt(a.c(), a.con(), a.lit(), a.binders(), nr));
        }
        CaseE nc = dirty || ns != c.scrut()
            ? new CaseE(ns, c.binder(), c.altType(), List.copyOf(nalts)) : c;
        return maybeLift(nc, env, joins, ctx);
      }
    }
  }

  // ------------------------------------------------------------ lifting

  private static Expr maybeLift(CaseE c, Map<String, Binder> enclosing, Set<String> joins, Ctx ctx) {
    String t = c.altType().t();
    if (!t.equals("alg") && !t.equals("prim")) {
      return c;
    }
    // See Note [B3 Compiler Lowering Perf]: one alternative list for the
    // gate and the walk, and one weight per arm. The budget gate and the
    // per-arm lift test used to walk every arm twice (the whole-case
    // weight plus one walk per arm); weights are pure, so computing each
    // arm once and reusing it keeps every verdict while the mega-case
    // path scans linearly.
    List<Alt> alts = c.alts();
    int n = alts.size();
    int[] armW = new int[n];
    // w283-s6c: per-arm byte estimates alongside weights. The weight
    // budget (400 nodes) is looser than the 325B hot-inline budget, so
    // the case gate and the tier-2 residual loop also key on bytes:
    // a sub-budget-weight case whose arms estimate over 325B keeps its
    // cold (failure/default and medium) arms out of the hot method.
    long[] armBytes = new long[n];
    for (int i = 0; i < n; i++) {
      armW[i] = weight(alts.get(i).rhs());
      armBytes[i] = HotMethodOutliner.estimatedExprBytes(alts.get(i).rhs());
    }
    // w274-s1c: an arm shadowed by an earlier default or an identical
    // earlier lit/data pattern can never be selected, so lifting it
    // would mint an unreachable top-level bind (pool/method growth and
    // a dead entry block) for zero dispatch saving. Shadowed arms stay
    // inline in both tiers; live arms keep the exact prior decision.
    boolean[] shadowed = shadowedArms(alts, ctx.doc.constructors());
    // w289-e02: cold ERROR arms (tail calls a dead-end global; never
    // return) are classified per arm before any tier runs. They are
    // cold whatever pattern selects them (default, lit, or data) and
    // whatever their weight.
    boolean[] errorArm = new boolean[n];
    for (int i = 0; i < n; i++) {
      errorArm[i] = !shadowed[i] && isErrorArm(ctx, alts.get(i).rhs());
    }
    // w291-e01: arms calling the enclosing function/recursive group are
    // the hot continuation (tak else-branch, nqueens recursion arm,
    // rb-tree Node arm), whatever pattern selects them. Outlining one
    // puts a generic $arm call on every recursive iteration and defeats
    // $direct/Graal inlining; they stay inline in every tier below.
    boolean[] recursive = new boolean[n];
    for (int i = 0; i < n; i++) {
      recursive[i] = !shadowed[i] && callsEnclosingFun(ctx, alts.get(i).rhs());
    }
    // w278-s2d tier 3 gate, widened in w289-e02: an unshadowed default
    // (failure/fallback) arm in a multi-way switch (n >= 3) qualifies
    // the case on its own, now on EITHER the weight floor OR the cold
    // byte floor (HotMethodOutliner.shouldOutlineColdDefault), so a
    // byte-heavy/weight-light failure arm (carrier packs, wide tails)
    // no longer slips under the weight-only gate. A diverging error arm
    // (shouldOutlineErrorArm, n >= 2) qualifies the case on its own at
    // any size. Single-arm default seqs (n == 1) and 2-arm binary
    // comparisons (n == 2, e.g. x <=# y with 1#/default) execute their
    // non-diverging default arm as a normal hot path and keep it inline.
    boolean coldDefault = false;
    for (int i = 0; i < n; i++) {
      if (shadowed[i]) {
        continue;
      }
      // w294-e04: a recursive-kept arm never qualifies the case as cold:
      // its default is the recursive continuation (see the recursive[]
      // classification above), and letting its size legs set coldDefault
      // spuriously armed the coldOnly path for a case whose only heavy
      // arm is the hot loop tail. Genuine diverging error arms still
      // qualify via the first leg (shouldKeepInlineRecursive is false
      // for them by construction).
      if (HotMethodOutliner.shouldOutlineErrorArm(n, errorArm[i])
          || ("default".equals(alts.get(i).c())
              && !HotMethodOutliner.shouldKeepInlineRecursive(recursive[i], errorArm[i])
              && HotMethodOutliner.shouldOutlineColdDefault(n, armW[i], armBytes[i]))) {
        coldDefault = true;
        break;
      }
    }
    // w291-e01: a small case that fits the inline budgets but qualified
    // only through its cold/error arm is coldOnly: tier 1 must then lift
    // ONLY diverging error arms. Before this guard the cold qualification
    // cascaded into the ordinary tier-1 weight lift, outlining the hot
    // arms beside the cold one (integer-divmod's divMod pack arm beside
    // its zero-divisor error arm) on every iteration.
    boolean coldOnly = false;
    if (n < MIN_ARMS) {
      long total = 1;
      for (int w : armW) {
        total += w;
      }
      // w286-e01: the byte gate keys on shouldColdSplit (260B comfortable
      // margin for n>=3; 1-2 arm hot branches never split on bytes).
      boolean fitsInline = total <= CASE_WEIGHT_BUDGET && weight(c) <= CASE_WEIGHT_BUDGET
          && !HotMethodOutliner.shouldColdSplit(n, HotMethodOutliner.estimatedExprBytes(c));
      if (fitsInline && !coldDefault) {
        return c;
      }
      coldOnly = fitsInline && coldDefault;
    }
    int seq = ctx.caseSeq++;
    Bind[] lifts = new Bind[n];
    // Tier 1 (unchanged): lift every heavy arm in arm order.
    for (int i = 0; i < n; i++) {
      // B3 misc: refused arms used to repay the O(arm) weight walk on every
      // fixpoint round before failing the excluded-set lookup. The set is
      // empty on the common single-round pass, so the guard keeps light-arm
      // cost identical there (no name is built) while later rounds skip the
      // walk for refused arms. Same decision (both predicates are pure).
      if (!ctx.excluded.isEmpty()
          && ctx.excluded.contains(liftName(ctx.funName, seq, i))) {
        continue;
      }
      // w289-e02: a diverging error arm lifts at ANY weight (its call
      // never executes on the hot path, so the cold call costs nothing
      // there); other arms keep the tier-1 weight threshold.
      if (shadowed[i]
          || HotMethodOutliner.shouldKeepInlineRecursive(recursive[i], errorArm[i])
          || (coldOnly && !errorArm[i])
          || (armW[i] < ARM_OUTLINE_MIN_WEIGHT
              && !HotMethodOutliner.shouldOutlineErrorArm(n, errorArm[i]))) {
        continue;
      }
      Bind lift = tryLift(ctx, seq, i, c.binder(), alts.get(i), enclosing, joins);
      if (lift != null) {
        lifts[i] = lift;
        ctx.added.add(lift);
        ctx.addedKeys.add(lift.binder().id().key());
      }
    }
    // Tier 2 (w271-s2d): a mega-case of many medium arms (each below the
    // tier-1 threshold, e.g. 100 arms of weight 20 in TH.Syntax-style
    // generated switches) previously lifted nothing and refused at
    // METHOD_CODE_MAX after emission. While the residual inline weight
    // exceeds the dispatch budget, lift the largest remaining liftable
    // arm at or above the floor; unliftable arms (joins, register
    // budget, unresolved free refs) are skipped once and stay inline.
    long residual = 1;
    long residualBytes = HotMethodOutliner.estimatedExprBytes(c);
    for (int i = 0; i < n; i++) {
      if (lifts[i] == null) {
        residual += armW[i];
      } else {
        // w283-s6c: a lifted arm leaves only its cold call site behind.
        // w290-e02: the call site is charged rep-aware (outlinedCallBytes
        // over the lift's formal lanes), not the flat per-arg rate, so
        // wide-parameter lifts do not overstate the residual saving.
        residualBytes -= armBytes[i] - HotMethodOutliner.outlinedCallBytes(formalReps(lifts[i]));
      }
    }
    // Tier-1 candidates (heavy arms, lifted or refused) are settled;
    // tier 2 only considers the medium band below the tier-1 threshold.
    boolean[] tried = new boolean[n];
    for (int i = 0; i < n; i++) {
      // w289-e02: error arms were settled in tier 1 at any weight.
      // w291-e01: recursive hot continuations are settled inline too, so
      // tier 2 never picks (or cold-prioritises) a recursive default arm.
      tried[i] = shadowed[i] || armW[i] >= ARM_OUTLINE_MIN_WEIGHT
          || HotMethodOutliner.shouldOutlineErrorArm(n, errorArm[i])
          || HotMethodOutliner.shouldKeepInlineRecursive(recursive[i], errorArm[i]);
    }
    // w283-s6c: the loop also runs while the residual byte estimate is
    // at/over the hot-inline budget, picking the largest remaining arm
    // by bytes (the binding constraint); each lift is marked tried
    // first, so a non-saving or refused lift still terminates.
    // w286-e01: bytes key on shouldColdSplit (260B comfortable margin;
    // n<3 never cold-splits on bytes, so the weight leg alone governs
    // 1-2 arm branches exactly as before).
    while (residual > ClassLimits.INLINE_CASE_WEIGHT_MAX
        || HotMethodOutliner.shouldColdSplit(n, Math.max(0L, residualBytes))) {
      int best = -1;
      int bestCold = -1;
      for (int i = 0; i < n; i++) {
        // w290-e02: tier-2 candidates clear EITHER leg (weight floor or
        // cold byte leg), so byte-heavy/weight-light lit/data arms lift
        // when they drive the residual over the comfort target instead
        // of leaving the case inline past FreqInlineSize with no
        // liftable candidate. Arms below both legs still stay inline.
        if (tried[i] || !HotMethodOutliner.isTier2Liftable(armW[i], armBytes[i])) {
          continue;
        }
        if (!ctx.excluded.isEmpty()
            && ctx.excluded.contains(liftName(ctx.funName, seq, i))) {
          tried[i] = true;
          continue;
        }
        if (best < 0 || armBytes[i] > armBytes[best]) {
          best = i;
        }
        // w289-e02: cold arms (the failure default; error arms are
        // already settled in tier 1) lift BEFORE hot arms of any size,
        // so a budget satisfied by the first lift never leaves a cold
        // exception arm inflating the hot frame.
        if (isColdArm(alts.get(i), errorArm[i])
            && (bestCold < 0 || armBytes[i] > armBytes[bestCold])) {
          bestCold = i;
        }
      }
      if (bestCold >= 0) {
        best = bestCold;
      }
      if (best < 0) {
        break;
      }
      tried[best] = true;
      Bind lift = tryLift(ctx, seq, best, c.binder(), alts.get(best), enclosing, joins);
      if (lift == null) {
        continue;
      }
      lifts[best] = lift;
      ctx.added.add(lift);
      ctx.addedKeys.add(lift.binder().id().key());
      residual -= armW[best];
      // w290-e02: rep-aware outlined call site (see the tier-1 residual
      // accounting above); the loop terminates regardless, since the
      // chosen arm was marked tried before the lift attempt.
      residualBytes -= armBytes[best] - HotMethodOutliner.outlinedCallBytes(formalReps(lift));
    }
    // Tier 3 (w278-s2d): strictly outline the cold default arm. Tier 2
    // stops once the residual fits the dispatch budget, which can leave
    // a medium failure default (floor <= weight < tier-1 threshold)
    // inline in the hot method. Lift it whenever it is unshadowed, at or
    // above the floor, and not already settled by tiers 1-2; unliftable
    // defaults (join refs, register budget, unresolved free refs) stay
    // inline fail-closed through tryLift. At most one default survives
    // shadowing, so this lifts at most one arm.
    for (int i = 0; i < n; i++) {
      // w289-e02: the byte leg joins the weight floor here too, so a
      // default below the weight floor but at/over COLD_ARM_MIN_BYTES
      // (carrier-pack/wide tails) still cold-splits out of the hot
      // method instead of riding tier 2's residual loop.
      // w291-e01: in a coldOnly case tier 1 deliberately settled heavy
      // arms inline, so `tried` must not block the tier-3 cold-default
      // lift there; outside coldOnly the tier-1/2 settlement stands.
      if (lifts[i] != null || shadowed[i] || !"default".equals(alts.get(i).c())
          || (tried[i] && !coldOnly)
          || HotMethodOutliner.shouldKeepInlineRecursive(recursive[i], errorArm[i])
          || !HotMethodOutliner.shouldOutlineColdDefault(n, armW[i], armBytes[i])) {
        continue;
      }
      Bind lift = tryLift(ctx, seq, i, c.binder(), alts.get(i), enclosing, joins);
      if (lift != null) {
        lifts[i] = lift;
        ctx.added.add(lift);
        ctx.addedKeys.add(lift.binder().id().key());
      }
    }
    boolean lifted = false;
    List<Alt> out = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      Alt a = alts.get(i);
      if (lifts[i] == null) {
        out.add(a);
      } else {
        lifted = true;
        out.add(new Alt(a.c(), a.con(), a.lit(), a.binders(),
            new App(lifts[i].binder().id(), callArgs(lifts[i]))));
      }
    }
    if (!lifted) {
      return c;
    }
    return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(out));
  }

  /**
   * w294-e04: enclosing-function keys inside the local closure {@code self}
   * of let {@code l}: the enclosing set plus {@code self}, plus every
   * binder of the let group when the let is a recursive group (mutual
   * local recursion, the local analogue of the top-level recursive-group
   * keys in {@code rewriteOnce}). Shape-only (binders of the enclosing
   * let itself); a non-rec closure cannot reference itself, so adding its
   * key is inert there and decisive exactly for rec groups.
   */
  private static Set<String> localFunKeys(Set<String> enclosing, LetE l, Binder self) {
    Set<String> out = new LinkedHashSet<>(enclosing.size() + l.binds().size() + 1);
    out.addAll(enclosing);
    if (self != null && self.id() != null) {
      out.add(self.id().key());
    }
    if (l.rec()) {
      for (Bind gb : l.binds()) {
        if (gb != null && gb.binder() != null && gb.binder().id() != null) {
          out.add(gb.binder().id().key());
        }
      }
    }
    return out;
  }

  /**
   * w291-e01: true when {@code rhs} freely references the enclosing
   * function or a member of its recursive group (tail or argument
   * position, through nested lets/cases/closures; occurrences bound
   * inside {@code rhs} itself do not count). Reuses {@link #freeIdents},
   * so the scan is lexical and terminates on every finite arm. No names
   * are recognised: the keys come from the enclosing bind's own group.
   * w294-e04: the enclosing set also carries local closure/let-rec keys
   * (see {@link #localFunKeys}), so local recursive loops guard alike.
   */
  private static boolean callsEnclosingFun(Ctx ctx, Expr rhs) {
    if (ctx.funKeys.isEmpty()) {
      return false;
    }
    // B3 misc: presized to the group size (its max distinct key count).
    Map<String, Ident> refs = new LinkedHashMap<>(ctx.funKeys.size() * 2 + 1);
    freeIdents(rhs, Set.of(), refs);
    for (String key : ctx.funKeys) {
      if (refs.containsKey(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * w289-e02: true when {@code alt} is a cold arm that must never ride
   * in a hot worker frame: a diverging error arm, or the failure
   * default of a multi-way switch. Shape/metadata only (pattern kind
   * plus the dead-end claim); zero symbol-name recognition.
   */
  private static boolean isColdArm(Alt a, boolean errorArm) {
    return errorArm || "default".equals(a.c());
  }

  /**
   * w289-e02: true when the arm body diverges in tail position: through
   * {@code TickE} wrappers and enclosing {@code LetE} bodies it ends in
   * an {@code App} to a dead-end global (error/throw/undefined-shaped
   * callee, which never returns). Structural descent only, so it
   * terminates on every finite arm; a non-App or locally-called tail is
   * never an error arm, so ordinary hot calls keep their inline shape.
   *
   * <p>w294-e04: the descent also follows a tail {@code CaseE} when EVERY
   * alternative diverges alike (a nested throw dispatch: the scrutinee
   * computation aside, no alternative produces a normal result, so the
   * arm never returns either). A mixed case tail — any non-diverging
   * alternative — is not an error arm. The recursion is structural over
   * the finite arm, so it terminates; an empty case never qualifies.
   */
  private static boolean isErrorArm(Ctx ctx, Expr rhs) {
    Expr cur = rhs;
    while (true) {
      if (cur instanceof TickE t) {
        cur = t.body();
      } else if (cur instanceof LetE l) {
        cur = l.body();
      } else if (cur instanceof CaseE c) {
        if (c.alts() == null || c.alts().isEmpty()) {
          return false;
        }
        for (Alt a : c.alts()) {
          if (a == null || !isErrorArm(ctx, a.rhs())) {
            return false;
          }
        }
        return true;
      } else {
        break;
      }
    }
    return cur instanceof App a && deadEndGlobal(ctx, a.fun());
  }

  /**
   * w289-e02: true when {@code id} names a dead-end global: declared in
   * this document ({@link Ctx#deadEndKeys}: deadEnd binds/externals) or
   * admitted as a top-level Closure carrying the deadEnd claim in its
   * own module. Fail-closed: a null/local/unresolvable ident (or an
   * admission probe that throws) is not dead-end, so the arm keeps the
   * legacy tier decisions below.
   */
  private static boolean deadEndGlobal(Ctx ctx, Ident id) {
    if (id == null || id.isLocal()) {
      return false;
    }
    if (ctx.deadEndKeys.contains(id.key())) {
      return true;
    }
    try {
      Admission.Top top = ctx.admission.top(id);
      return top != null && top.bind() != null
          && top.bind().rhs() instanceof Closure cl && cl.deadEnd();
    } catch (RuntimeException e) {
      return false;
    }
  }

  /**
   * Arms that can never be selected. w276-s1b: real JSTG puts the
   * {@code default} alternative FIRST (text and containers at -O0/-O2),
   * and {@code Codegen} partitions it out before dispatch, so a default
   * shadows nothing: only duplicate {@code lit} words / {@code data}
   * constructors-or-tags (dead by first-match, mirroring Codegen's
   * switch-key and tag equivalence) and every default but the last
   * (Codegen's partition keeps the last) are shadowed. A {@code data}
   * arm without a constructor is never treated as a duplicate.
   */
  private static boolean[] shadowedArms(List<Alt> alts,
      Map<String, Jstg.Constructor> ctors) {
    boolean[] shadowed = new boolean[alts.size()];
    int defaults = 0;
    for (Alt a : alts) {
      if ("default".equals(a.c())) {
        defaults++;
      }
    }
    Set<Object> litSeen = new LinkedHashSet<>();
    Set<String> conSeen = new LinkedHashSet<>();
    Set<Integer> tagSeen = new LinkedHashSet<>();
    int defaultSeen = 0;
    for (int i = 0; i < alts.size(); i++) {
      Alt a = alts.get(i);
      if ("default".equals(a.c())) {
        shadowed[i] = ++defaultSeen < defaults;
        continue;
      }
      if ("lit".equals(a.c()) && a.lit() != null) {
        shadowed[i] = !litSeen.add(litKey(a.lit()));
      } else if ("data".equals(a.c()) && a.con() != null) {
        Jstg.Constructor desc = ctors == null ? null : ctors.get(a.con().key());
        boolean dup = conSeen.contains(a.con().key())
            || (desc != null && tagSeen.contains(desc.tag()));
        shadowed[i] = dup;
        conSeen.add(a.con().key());
        if (desc != null) {
          tagSeen.add(desc.tag());
        }
      }
    }
    return shadowed;
  }

  /** Codegen-equivalent literal identity: word for number/char, value for float/double. */
  private static Object litKey(Lit l) {
    try {
      switch (l.kind()) {
        case "number" -> {
          // W281-s1b: key on the canonical signed 64-bit pattern via
          // JvmDirectWorkerLowering.litWordBits (Codegen.switchLitKey's
          // literal(l).word() semantics), so Int# -1 and Word# 2**64-1
          // tag lits are one dispatch key and the later arm is
          // shadowed; malformed lits fall back to the lit itself below.
          return "n:" + JvmDirectWorkerLowering.litWordBits(l);
        }
        case "char" -> {
          return "n:" + Long.parseLong(l.value());
        }
        case "double" -> {
          double v = Double.longBitsToDouble(Long.parseUnsignedLong(l.bits(), 16));
          return "d:" + Double.doubleToLongBits(v == 0.0 ? 0.0 : v);
        }
        case "float" -> {
          float v = Float.intBitsToFloat((int) Long.parseLong(l.bits(), 16));
          return "f:" + Float.floatToIntBits(v == 0f ? 0f : v);
        }
        default -> {
          return l;
        }
      }
    } catch (Exception e) {
      // W281-s1b: litWord's checked Failure (malformed number lit) and
      // any runtime parse failure both keep the fail-closed lit key.
      return l;
    }
  }

  private static String liftName(String fun, int seq, int arm) {
    return fun + "$arm" + seq + "_" + arm;
  }

  /**
   * w290-e02: flattened formal-lane reps of a lifted arm (the parameters
   * {@link #callArgs} passes at the outlined call site), for the
   * rep-aware residual charge in {@link
   * HotMethodOutliner#outlinedCallBytes}. Null binder reps contribute
   * one narrow-scalar lane, matching the estimator's null-rep default;
   * a lift whose rhs is not a closure (impossible from {@link #tryLift})
   * charges no lanes beyond the call tail.
   */
  private static List<Rep> formalReps(Bind lift) {
    if (!(lift.rhs() instanceof Closure cl)) {
      return List.of();
    }
    List<Rep> reps = new ArrayList<>(cl.args().size() * 2);
    for (Binder p : cl.args()) {
      if (p.reps() == null || p.reps().isEmpty()) {
        reps.add(Rep.INT);
      } else {
        reps.addAll(p.reps());
      }
    }
    return List.copyOf(reps);
  }

  private static List<Arg> callArgs(Bind lift) {
    // See Note [B3 Compiler Lowering Perf]: presized to the proven arity.
    List<Binder> formals = ((Closure) lift.rhs()).args();
    List<Arg> args = new ArrayList<>(formals.size());
    for (Binder p : formals) {
      args.add(new VarArg(p.id()));
    }
    return List.copyOf(args);
  }

  /**
   * w280-s2c: the allocation-tail constructor of an arm, following
   * {@code TickE} wrappers and enclosing {@code LetE} bodies in tail
   * position; {@code null} when the tail is not a bare {@code ConE}.
   * Structural descent only, so it terminates on every finite arm.
   */
  private static ConE peaTailCon(Expr e) {
    Expr cur = e;
    while (true) {
      if (cur instanceof TickE t) {
        cur = t.body();
      } else if (cur instanceof LetE l) {
        cur = l.body();
      } else {
        return cur instanceof ConE ce ? ce : null;
      }
    }
  }

  /**
   * Build the lifted function for one heavy arm, or {@code null} to keep
   * the arm inline. Parameters are the case binder, the pattern binders,
   * then any enclosing value locals the arm references (sorted by key).
   */
  private static Bind tryLift(Ctx ctx, int seq, int arm, Binder caseBinder, Alt a,
      Map<String, Binder> enclosing, Set<String> joins) {
    // w279-s2c PEA guard, tail-extended in w280-s2c: a Con/Tuple arm that
    // RegionEscapeLowering can scalarize stays inline, whether the
    // construction is the bare arm body or the cold allocation tail of
    // it (tick-transparent, then through enclosing let bodies). Outlining
    // either shape would put a call boundary between construction and
    // use, defeating Graal partial escape analysis in the hot method;
    // ineligible shapes (unknown descriptor, over-bound fields) keep the
    // legacy lift decision below.
    ConE tailCon = peaTailCon(a.rhs());
    if (tailCon != null) {
      Jstg.Constructor desc = ctx.doc.constructors().get(tailCon.con().key());
      if (RegionEscapeLowering.isPeaScalarizable(desc, tailCon.args())) {
        return null;
      }
    }
    // See Note [B3 Compiler Lowering Perf]: presized to the proven
    // binder counts (no regrow on the per-arm lift path).
    Set<String> armKeys = new LinkedHashSet<>(a.binders().size() * 2 + 2);
    armKeys.add(caseBinder.id().key());
    for (Binder b : a.binders()) {
      armKeys.add(b.id().key());
    }
    Map<String, Ident> refs = new LinkedHashMap<>();
    freeIdents(a.rhs(), Set.of(), refs);
    List<Binder> params = new ArrayList<>(a.binders().size() + 2);
    params.add(new Binder(caseBinder.id(), caseBinder.reps(), false));
    for (Binder b : a.binders()) {
      params.add(new Binder(b.id(), b.reps(), false));
    }
    List<String> extra = new ArrayList<>(refs.size());
    for (Map.Entry<String, Ident> ref : refs.entrySet()) {
      String key = ref.getKey();
      if (armKeys.contains(key)) {
        continue;
      }
      if (joins.contains(key)) {
        return null;
      }
      Binder outer = enclosing.get(key);
      if (outer == null) {
        if (!ctx.global(ref.getValue())) {
          return null;
        }
        continue;
      }
      extra.add(key);
    }
    extra.sort(String::compareTo);
    for (String key : extra) {
      Binder outer = enclosing.get(key);
      params.add(new Binder(outer.id(), outer.reps(), false));
    }
    // Register budget: the lifted entry must fit the register banks.
    int words = 0;
    int refsCount = 0;
    for (Binder p : params) {
      for (Rep r : p.reps()) {
        if (r.isRef()) {
          refsCount++;
        } else {
          words++;
        }
      }
    }
    if (words > Abi.REGISTER_CAPACITY || refsCount > Abi.REGISTER_CAPACITY) {
      return null;
    }
    String name = liftName(ctx.funName, seq, arm);
    if (ctx.excluded.contains(name)) {
      return null;
    }
    // See Note [B3 Compiler Lowering Perf]: presized to the five
    // proven ident fields.
    Map<String, Object> m = new LinkedHashMap<>(8);
    m.put("entity", "binding");
    m.put("module", ctx.doc.module());
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", ctx.doc.unit());
    Ident id = new Ident(Json.render(m), "binding", ctx.doc.unit(), ctx.doc.module(),
        "v", name, null, 0);
    if (ctx.addedKeys.contains(id.key()) || ctx.topKeys.contains(id.key())) {
      return null;
    }
    ctx.topKeys.add(id.key());
    return new Bind(new Binder(id, List.of(Rep.LIFTED), false),
        new Closure("reentrant", ctx.funCcs, List.of(), List.copyOf(params),
            a.rhs(), null, false));
  }

  // ------------------------------------------------------------ analysis

  /** Saturated AST node count for weight budgets. */
  static int weight(Expr e) {
    return weightExpr(e, 0);
  }

  private static int weightExpr(Expr e, int acc) {
    if (acc > CASE_WEIGHT_BUDGET * 4) {
      return acc;
    }
    switch (e) {
      case LitE ignored -> {
        return acc + 1;
      }
      case App a -> {
        return acc + 1 + a.args().size();
      }
      case ConE c -> {
        // w287-e01: weight counts declared field lanes, not fields: a
        // boxed tuple field is one lane, an unboxed-tuple field may be
        // several, and a zero-width State# lane is free. Without reps
        // the field count stands (the ConRhs rule below).
        return acc + 1 + conLanes(c);
      }
      case OpE o -> {
        // w287-e01: a multi-result primop's carrier pack is one weight
        // unit per non-void result lane, matching its byte ladder;
        // single-result primops keep the exact prior weight.
        return acc + 1 + o.args().size() + multiResultLanes(o);
      }
      case TickE t -> {
        return weightExpr(t.body(), acc + 1);
      }
      case LetE l -> {
        int n = acc + 1;
        for (Bind b : l.binds()) {
          n = weightRhs(b.rhs(), n);
        }
        return weightExpr(l.body(), n);
      }
      case CaseE c -> {
        int n = weightExpr(c.scrut(), acc + 1);
        for (Alt a : c.alts()) {
          n = weightExpr(a.rhs(), n + 1);
        }
        return n;
      }
    }
  }

  /** w287-e01: non-void {@code argReps} lane count of a constructor, or its field count when no reps are filed. */
  private static int conLanes(ConE c) {
    List<List<Rep>> argReps = c.argReps();
    if (argReps == null || argReps.isEmpty()) {
      return c.args().size();
    }
    int lanes = 0;
    for (List<Rep> field : argReps) {
      if (field == null) {
        lanes += 1;
        continue;
      }
      for (Rep r : field) {
        if (r != null && !r.isVoid()) {
          lanes++;
        }
      }
    }
    return lanes;
  }

  /** w287-e01: non-void result-lane count of a multi-result primop, else 0 (single-result weight unchanged). */
  private static int multiResultLanes(OpE o) {
    List<Rep> reps = o.resultReps();
    if (reps == null || reps.size() < 2) {
      return 0;
    }
    int lanes = 0;
    for (Rep r : reps) {
      if (r != null && !r.isVoid()) {
        lanes++;
      }
    }
    return lanes >= 2 ? lanes : 0;
  }

  private static int weightRhs(Rhs rhs, int acc) {
    if (rhs instanceof Closure cl) {
      return weightExpr(cl.body(), acc + 1);
    }
    if (rhs instanceof ConRhs con) {
      return acc + 1 + con.args().size();
    }
    return acc + 1;
  }

  /**
   * Free identifier references of {@code e} (keys bound within {@code e}
   * itself excluded; constructors, labels, and literals contribute
   * nothing). Bound occurrences inside nested lets/cases/closures are
   * tracked lexically, mirroring the scopes the emitter resolves.
   */
  static void freeIdents(Expr e, Set<String> bound, Map<String, Ident> refs) {
    switch (e) {
      case LitE ignored -> {
      }
      case App a -> {
        refId(a.fun(), bound, refs);
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg va) {
            refId(va.id(), bound, refs);
          }
        }
      }
      case ConE c -> {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg va) {
            refId(va.id(), bound, refs);
          }
        }
      }
      case OpE o -> {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg va) {
            refId(va.id(), bound, refs);
          }
        }
      }
      case TickE t -> freeIdents(t.body(), bound, refs);
      case CaseE c -> {
        freeIdents(c.scrut(), bound, refs);
        Set<String> inner = new LinkedHashSet<>(bound);
        inner.add(c.binder().id().key());
        for (Alt a : c.alts()) {
          Set<String> ab = new LinkedHashSet<>(inner);
          for (Binder b : a.binders()) {
            ab.add(b.id().key());
          }
          freeIdents(a.rhs(), ab, refs);
        }
      }
      case LetE l -> {
        if (l.rec()) {
          Set<String> inner = new LinkedHashSet<>(bound);
          for (Bind b : l.binds()) {
            inner.add(b.binder().id().key());
          }
          for (Bind b : l.binds()) {
            freeRhs(b.rhs(), inner, refs);
          }
          freeIdents(l.body(), inner, refs);
        } else {
          Set<String> inner = new LinkedHashSet<>(bound);
          for (Bind b : l.binds()) {
            freeRhs(b.rhs(), inner, refs);
            inner.add(b.binder().id().key());
          }
          freeIdents(l.body(), inner, refs);
        }
      }
    }
  }

  private static void freeRhs(Rhs rhs, Set<String> bound, Map<String, Ident> refs) {
    if (rhs instanceof Closure cl) {
      Set<String> inner = new LinkedHashSet<>(bound);
      for (Binder a : cl.args()) {
        inner.add(a.id().key());
      }
      freeIdents(cl.body(), inner, refs);
    } else if (rhs instanceof ConRhs con) {
      for (Arg arg : con.args()) {
        if (arg instanceof VarArg va) {
          refId(va.id(), bound, refs);
        }
      }
    }
  }

  private static void refId(Ident id, Set<String> bound, Map<String, Ident> refs) {
    if (id != null && !bound.contains(id.key())) {
      refs.putIfAbsent(id.key(), id);
    }
  }
}
