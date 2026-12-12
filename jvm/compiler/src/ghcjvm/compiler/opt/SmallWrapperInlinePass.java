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
import ghcjvm.compiler.ImportDirectLowering;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rhs;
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
 * General small-wrapper beta-reduction ({@code "small-wrapper-inline"}).
 *
 * <p>A saturated call {@code w a1..an} to a module-local small closed
 * wrapper collapses to the wrapper body with its formals bound to the
 * actuals. The wrapper binding itself is kept, so exported entry points
 * and interface references stay intact; only call sites are retargeted.
 * No benchmark, module, symbol, literal, or constant is recognized
 * anywhere: the rule is keyed only on binder keys, expression shapes, and
 * node budgets. See Note [Small wrapper inline].
 *
 * <p>Note [Small wrapper inline]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A wrapper is a top-level {@link Closure} with a non-empty formal list,
 * a {@code reentrant} update, a profiling-agnostic cost centre
 * ({@code "none"} or {@code "dont-care"}), no local captures, no filed
 * frontend {@code one_shot} mark, a live body of at most {@link
 * #MAX_BODY_NODES} expression nodes, no nested closures, and no
 * self-reference. Rewriting {@code w a1..an} (saturated, so exactly the
 * beta-redex registration proved) to the body with formals substituted
 * by the actuals computes exactly the same value: entering {@code w} binds
 * the formals and evaluates the body, which is already the inlined
 * expression. Actuals are always {@link Arg}s (variables or literals), so
 * no work duplicates; the dropped call removes one closure entry plus the
 * argument shuffle and return jump per site, and exposes the wrapper's
 * unbox/primop/rebox cascade to the downstream pipeline and
 * {@code Codegen} call-site fast paths. This is the general form of the
 * wrapper boxing tail: a lifted combinator such as a {@code Word#}-level
 * bit-manipulation wrapper that unboxes its argument, applies an unboxed
 * primop, and reboxes pays a full closure entry per iteration where the
 * direct primop cascade pays none. Multi-step narrow/widen-shaped
 * cascades and cost-centre-tick-wrapped variants of the same shape count
 * the same way: a three-stage roundtrip is ~20 nodes and a tick-wrapped
 * two-stage wrapper ~17, so the body budget admits them while the
 * adversarial 81-node cascade still fails closed. Thunks (zero formals)
 * never qualify: inlining {@code w = body} would duplicate the evaluation
 * the thunk memoizes. Updatable or single-entry closures never qualify
 * for the same sharing reason; only {@code reentrant} functions inline. A
 * filed frontend {@code one_shot} mark never qualifies either: the
 * frontend proved the closure runs at most once, and duplicating its body
 * across sites (or moving it under another evaluation context) would
 * break that contract, so such wrappers fail closed. Bodies with nested
 * closures qualify only under Note [Nested-closure monomorphic wrapper
 * inline]. Targets may name any callee
 * reachable from the wrapper body, including module-local helpers and
 * higher-order formals applied in function position; only the wrapper's
 * own key is forbidden (no self-reference), so inlining can neither loop
 * nor unroll recursion. Shadowing is scope-tracked: a nested binder that
 * reuses the wrapper key, or any key the wrapper body references free,
 * deactivates the wrapper for its subtree. Every bound local in the
 * inlined copy (formals included) is alpha-renamed to a fresh
 * {@code swi_} identity: frontend local names reset per top-level
 * function, so inlining without renaming would let wrapper binders alias
 * same-keyed caller locals that share one JVM local slot in
 * {@code Codegen}. Growth is budgeted: at most {@link
 * #MAX_SITES_PER_WRAPPER} inlined sites per wrapper and {@link
 * #MAX_SITES_PER_DOC} per document; sites beyond the budget keep the
 * call. See Note [Forwarder call-through] in {@code
 * ForwarderCallThroughPass} for the companion single-hop collapse, and
 * the wrapper beta-reduction inside {@code KnownHofSpecializePass} clones
 * for the same substitution discipline restricted to HOF clones.
 *
 * <p>Note [Trivial thunk bypass]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A top-level zero-formal thunk whose body is exactly one saturated
 * application {@code w = g a1..an} to a non-self target, with every
 * actual a non-local variable or a non-string literal, bypasses at each
 * expression-position use {@code App(w, [])}: the site becomes a copy of
 * {@code App(g, a1..an)} (re-driven through the rewriter under the
 * in-progress chain guard, so thunk-to-thunk and thunk-to-wrapper hops
 * collapse in the same sweep and cycles keep the call). Registration
 * mirrors the wrapper gates -- {@code reentrant} update, agnostic cost
 * centre, non-dead-end, no local captures, no filed {@code one_shot}
 * mark, uniquely bound key; anything else (an updatable thunk whose
 * memoised entry the copy would duplicate, a string-literal actual whose
 * static the copy would multiply, a local actual) fails closed. Sound
 * because a reentrant thunk re-evaluates per entry by contract: entering
 * {@code w} already computes the copied application with the same global
 * actuals, so the copy computes the same value with no closure entry --
 * the cross-module alias {@code w = G.g} and the saturated alias {@code
 * w = G.g a} both lower to one direct call. Sites under a binder that
 * shadows the thunk key keep the call, and copies charge the standing
 * per-wrapper/per-document site and node budgets. See Note [Small
 * wrapper inline] for the saturated-call discipline this complements
 * (thunks never beta-reduce; guarded alias copies are the whole rule).
 *
 * <p>Note [Evaluated constructor-thunk bypass]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A trivial thunk whose (tick-peeled) body is a direct constructor
 * application, {@code w = C a1..an}, bypasses exactly like the alias
 * of Note [Trivial thunk bypass]: registration admits the {@link ConE}
 * core under the identical gates (reentrant update, agnostic cost
 * centre, non-dead-end, no local captures, no filed {@code one_shot}
 * mark, uniquely bound key, the thunk key itself never named as the
 * constructor), and every actual must pass the same {@code
 * thunkArgsOk} gate as an application actual (non-local variable or
 * non-string literal). Sound because a reentrant thunk re-evaluates
 * per entry by contract: entering {@code w} allocates exactly that
 * constructor with the same global actuals, so copying the {@link
 * ConE} at the use site computes the same value with no closure entry
 * — the evaluated-binding counterpart of the alias bypass, and the
 * shape a saturated-thunk devirtualization in {@code
 * GrinPointsToEvalDevirtPass} materializes downstream. Copies charge
 * the constructor's argument count against the standing site/node
 * budgets exactly like application actuals. An updatable thunk (whose
 * memoised entry the copy would duplicate), a string-literal actual
 * (whose static the copy would multiply), or a local actual fails
 * closed and keeps the thunk entry. See Note [Trivial thunk bypass]
 * for the application form this complements.
 *
 * <p>Note [Tick-wrapped trivial thunk bypass]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A trivial thunk whose body is a bounded nest of cost-centre ticks
 * around one saturated application, {@code w = Tick(tk, g a1..an)},
 * bypasses exactly like the bare alias of Note [Trivial thunk bypass]:
 * registration peels at most {@link #MAX_THUNK_TICKS} tick layers to
 * validate the application (self-target, string-literal, and local
 * actual gates unchanged), stores the whole ticked body as the
 * template, and charges each copy its full template node count (ticks
 * plus application plus actuals) against the standing site/node
 * budgets. The copy keeps the tick nest intact at the use site, where
 * it fires at the same evaluation point entering {@code w} fired it,
 * re-driven through the rewriter under the chain guard so
 * ticked-thunk-to-wrapper hops collapse in the same sweep. Deeper
 * nests, null tick bodies, and non-application cores register nothing
 * (fail closed). See Note [Trivial thunk bypass] for the bare form.
 *
 * <p>Note [Wrapper inline preserves string literal actuals]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * An expression-level string literal materializes as a static
 * {@code Addr}: the manifest carries its bytes row and the linked
 * program its payload (H1). Beta-reduction substitutes actuals for
 * formals, so an actual whose formal is unused in the wrapper body is
 * deleted with the substitution. For variables and scalar literals that
 * deletion is unobservable, but a deleted string literal is a deleted
 * static: the manifest loses its bytes row and the payload count drops.
 * A site that would delete a string-literal actual therefore keeps the
 * call (fail closed); every other shape inlines exactly as before.
 * Usage is tested on the alpha-renamed copy, where each formal owns a
 * globally fresh key, so a nested binder can never masquerade as a
 * formal use. See Note [Small wrapper inline] for the substitution
 * discipline this gate guards.
 *
 * <p>Note [Let freshening scope]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Alpha-renaming a {@code let} mints a fresh identity for every group
 * binder occurrence unconditionally: a binder that shadows an enclosing
 * key (a formal or an outer let binder with the same key) must never
 * alias that enclosing identity, or nested shadowers collapse onto one
 * Codegen slot. Recursive right-hand sides rename under the group
 * identities; non-recursive right-hand sides rename under the enclosing
 * environment only, because sibling binders are invisible there exactly
 * as {@code JstgVerify} scopes them (progressively threading sibling
 * identities into later right-hand sides would capture outer references
 * to same-keyed siblings). The body always renames under the group
 * identities. The same discipline guards the beta-reduction renames in
 * {@code KnownHofSpecializePass} and the freshening walk in
 * {@code ConstructorSpecializePass} (See Note [Let freshening scope]
 * there for the non-recursive sibling rule).
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the key census and sweep lists are pre-sized,
 * per-group bind lists are lazy prefix-copies, the per-site callee key
 * is hoisted across the saturation/budget/delegation gates, and the
 * substitution map is pre-sized from the formal count. Every rewrite
 * decision is unchanged.
 *
 * <p>Note [Graal-35B wrapper budget and computed free keys]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The node budget alone admits a 48-node case body whose duplicated
 * alternatives bloat every caller past GraalVM's default 35-byte
 * {@code MaxInlineSize} (the budget {@code SingleEntryThunkLowering}
 * charges emitted force bytes against), so registration additionally
 * charges an emitted-byte estimate ({@link #graalBodyBytes}): loads and
 * the apply invoke for applications, allocation for constructors,
 * primop cascades for {@code OpE}, and the scrutinee plus <em>every</em>
 * alternative for a {@code CaseE} (an inlined copy duplicates all of
 * them, unlike a thunk force which runs one arm). A scrutinizing or
 * nested-closure body over the 35-byte budget registers nothing;
 * straight-line primop/application/constructor cascades keep the node
 * budget alone, because they emit flat code with no join to duplicate.
 * Successful inlines also charge their byte estimate against
 * per-wrapper/per-document byte budgets, so total duplicated bytecode
 * stays bounded independently of site and node counts. Chained hops
 * through the re-drive obey the same byte gate (the first hop is
 * unchanged, exactly as the scrutiny gate left it): a wide
 * scrutiny-free link may inline at its own call sites but does not
 * multiply into every outer expansion. Finally, the site capture veto
 * uses free keys <em>computed</em> from the body (scope-aware walk,
 * formals bound) unioned with the declared closure {@code free} list:
 * a stale free list that omits a body free key can no longer smuggle a
 * capture past the veto when a site binder rebinds that key.
 *
 * <p>Note [Tiered wrapper inline budgets w296]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The registration node cap tiers by body shape: a straight-line body
 * (no {@code CaseE} and no nested closure in the census) admits
 * {@link #MAX_BODY_NODES_STRAIGHTLINE} nodes, because a flat cascade
 * emits flat code with no join to duplicate at each inlined site;
 * scrutinizing or nested-closure bodies keep {@link #MAX_BODY_NODES}
 * and the Graal-35B byte gate exactly as before. Site budgets rise
 * proportionally ({@link #MAX_SITES_PER_WRAPPER} per wrapper,
 * {@link #MAX_SITES_PER_DOC} per document), and the node- and
 * byte-weighted budgets rescale automatically as products of the site
 * caps. Alpha-renaming, computed-free-key capture vetoes, delegation,
 * and chain guards are untouched, so {@code JstgVerify} capture safety
 * holds by construction; over-tier bodies keep the call fail-closed.
 *
 * <p>Note [Nested-closure monomorphic wrapper inline]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A wrapper body holding a nested closure used to refuse registration
 * wholesale for fear of staling the nested closure's recorded {@code
 * free} list. Both halves of the inliner now discharge that fear:
 * alpha-renaming renames the nested closure's free list through the
 * enclosing environment ({@code renameRhs}), and {@code Substitution}
 * rebuilds a nested closure's {@code free} list exactly when a
 * substituted formal is captured (dropping literal/top-level
 * replacements, keeping local actuals), failing closed on capture. So
 * a nested-closure body qualifies when every formal is monomorphic
 * (at most one representation lane; multi-lane formals keep the call),
 * no nested closure is dead-end, and all standing gates (reentrant,
 * agnostic ccs, no local captures at top level, node budget, no
 * self-reference, no one-shot mark) still hold. Growth stays bounded
 * twice over: the standing per-wrapper/per-document site caps plus the
 * node-weighted budgets {@link #MAX_INLINE_NODES_PER_WRAPPER} and
 * {@link #MAX_INLINE_NODES_PER_DOC}, charged per successful inline.
 */
public final class SmallWrapperInlinePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "small-wrapper-inline";

  /** Rule name for match/rewrite statistics. */
  public static final String WRAP_INLINE = "wrap-inline";

  /**
   * Maximum wrapper body size in expression nodes. A single-step
   * unbox/primop/rebox wrapper is ~12 nodes and a two-step one ~16, so the
   * old 16-node ceiling already admitted them; multi-step
   * narrow/widen-shaped cascades (~20 nodes for three stages) and
   * cost-centre-tick-wrapped variants (~17 nodes) need headroom. 48 admits
   * those general shapes with room to spare while the adversarial
   * 81-node cascade still fails closed; the per-wrapper and per-document
   * site budgets below keep total growth bounded. Bodies above the budget
   * stay calls (fail closed) rather than risk code growth.
   */
  static final int MAX_BODY_NODES = 48;

  /**
   * Body-node cap for a straight-line wrapper (no {@code CaseE} and no
   * nested closure anywhere in the body). A flat primop/application/
   * constructor/tick cascade emits flat code with no join to duplicate,
   * so it earns headroom over scrutinizing bodies, which keep
   * {@link #MAX_BODY_NODES} plus the Graal-35B byte gate. The
   * adversarial 81-node cascade still fails closed. See Note [Tiered
   * wrapper inline budgets w296].
   */
  static final int MAX_BODY_NODES_STRAIGHTLINE = 64;

  /**
   * Maximum tick layers peeled from a trivial-thunk body (see Note
   * [Tick-wrapped trivial thunk bypass]). SCC/tick wrappers carry one or
   * two layers in practice; deeper nests stay thunk calls (fail closed).
   */
  static final int MAX_THUNK_TICKS = 8;

  /** Maximum inlined sites per wrapper (code-growth budget). */
  static final int MAX_SITES_PER_WRAPPER = 80;

  /** Maximum inlined sites per document (code-growth budget). */
  static final int MAX_SITES_PER_DOC = 640;

  /**
   * Node-weighted inline budgets: site caps alone admit
   * {@code 64 x 48} nodes per wrapper, so charging each inline its body
   * node count makes the growth ceiling explicit and independent of the
   * site caps (see Note [Nested-closure monomorphic wrapper inline]).
   */
  static final int MAX_INLINE_NODES_PER_WRAPPER = MAX_SITES_PER_WRAPPER * MAX_BODY_NODES;

  /** Node-weighted per-document inline budget (see {@link #MAX_INLINE_NODES_PER_WRAPPER}). */
  static final int MAX_INLINE_NODES_PER_DOC = MAX_SITES_PER_DOC * MAX_BODY_NODES;

  /**
   * GraalVM default {@code MaxInlineSize} in emitted bytecode bytes,
   * matching {@code SingleEntryThunkLowering.GRAAL_MAX_INLINE_BYTES}.
   * See Note [Graal-35B wrapper budget and computed free keys].
   */
  static final int GRAAL_MAX_INLINE_BYTES = 35;

  /** Saturating sentinel for {@link #graalBodyBytes}: any over-budget shape. */
  private static final int GRAAL_OVER_BUDGET = GRAAL_MAX_INLINE_BYTES + 1;

  /** Maximum case/let nesting depth the byte estimator charges before saturating. */
  private static final int GRAAL_MAX_DEPTH = 6;

  /** Byte-weighted per-wrapper inline budget (see {@link #MAX_INLINE_NODES_PER_WRAPPER}). */
  static final int MAX_GRAAL_BYTES_PER_WRAPPER = MAX_SITES_PER_WRAPPER * GRAAL_MAX_INLINE_BYTES;

  /** Byte-weighted per-document inline budget (see {@link #MAX_GRAAL_BYTES_PER_WRAPPER}). */
  static final int MAX_GRAAL_BYTES_PER_DOC = MAX_SITES_PER_DOC * GRAAL_MAX_INLINE_BYTES;

  /** Profiling-agnostic cost centres a wrapper body may carry. */
  private static final Set<String> AGNOSTIC_CCS = Set.of("none", "dont-care");

  /** Update flag of an inlinable wrapper (sharing would duplicate evaluation). */
  private static final String UPDATE_REENTRANT = "reentrant";

  @Override
  public String name() {
    return NAME;
  }

  /**
   * Cold null-document diagnostic (kept out of the hot {@code apply} body
   * so the fast path stays within the C2 inline budget).
   */
  private static IllegalArgumentException nullDoc() {
    return new IllegalArgumentException("doc is null");
  }

  /** Lambda-free count bump (avoids a per-call {@code Integer::sum} capture). */
  private static void bumpCount(Map<String, Integer> counts, String key) {
    counts.put(key, counts.getOrDefault(key, 0) + 1);
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (doc == null) {
      throw nullDoc();
    }
    if (JstgOpt.exceedsModuleSpecBudget(doc)) {
      return doc;
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    // See Note [Small wrapper inline]: a key bound twice at top level
    // registers nowhere, however the sibling is shaped.
    Map<String, Integer> topCounts = new HashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          bumpCount(topCounts, b.binder().id().key());
        }
      }
    }
    Map<String, Wrapper> wrappers = new HashMap<>();
    // See Note [Trivial thunk bypass]: zero-formal alias templates, keyed
    // disjointly from the wrapper map (formals decide which map a key
    // could ever enter).
    Map<String, Expr> thunks = new HashMap<>();
    Set<String> ambiguous = new HashSet<>();
    // See Note [Small wrapper inline]: a filed frontend one_shot mark
    // fails closed, so collect the marked top-level keys up front. Keyed
    // lookups omit collided keys, and a key bound twice registers nowhere
    // anyway, so the gate is conservative by construction.
    Set<String> oneShotKeys = Set.of();
    if (ImportDirectLowering.hasAnyOptFacts(doc)) {
      Set<String> marked = new HashSet<>();
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            if (b.binder() == null || b.binder().id() == null) {
              continue;
            }
            OptFacts facts = ImportDirectLowering.optFactsFor(doc, b.binder().id().key());
            if (facts != null && facts.oneShot() != null
                && facts.oneShot().contains(Boolean.TRUE)) {
              marked.add(b.binder().id().key());
            }
          }
        }
      }
      oneShotKeys = Set.copyOf(marked);
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          register(b, topCounts, wrappers, thunks, ambiguous, oneShotKeys, c);
        }
      }
    }
    if (wrappers.isEmpty() && thunks.isEmpty()) {
      return doc;
    }
    // See Note [Small wrapper inline]: every bound key in the document is
    // avoided by freshening, so an inlined copy can never alias a caller
    // local that shares one Codegen slot. The deep key walk runs only when
    // at least one wrapper registered: wrapper-free documents (the common
    // case) skip it and return above.
    // Pre-sized from the top-level binding count; the sweep list is
    // pre-sized and per-group bind lists are lazy prefix-copies (see Note
    // [B3 Opt Pass Throughput]).
    Set<String> avoid = new HashSet<>((doc.bindings().size() * 2) + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          collectKeys(b, avoid);
        }
      }
    }
    State st = new State(c, wrappers, thunks, avoid);
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> src = g.binds();
        List<Bind> binds = null;
        boolean groupChanged = false;
        for (int i = 0, n = src.size(); i < n; i++) {
          Bind b = src.get(i);
          Bind nb = rewriteBind(st, b);
          groupChanged |= nb != b;
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(src.subList(0, i));
            binds.add(nb);
          }
        }
        items.add(groupChanged
            ? new BindGroup(g.rec(), binds == null ? src : List.copyOf(binds)) : item);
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

  /** Every binder key bound by one binding, including nested scopes. */
  private static void collectKeys(Bind b, Set<String> out) {
    out.add(b.binder().id().key());
    if (b.rhs() instanceof Closure cl) {
      List<Binder> formals = cl.args();
      for (int i = 0, n = formals.size(); i < n; i++) {
        out.add(formals.get(i).id().key());
      }
      collectExprKeys(cl.body(), out);
    }
  }

  private static void collectExprKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      if (c.binder() != null) {
        out.add(c.binder().id().key());
      }
      if (c.scrut() != null) {
        collectExprKeys(c.scrut(), out);
      }
      List<Alt> alts = c.alts();
      for (int i = 0, n = alts.size(); i < n; i++) {
        Alt a = alts.get(i);
        List<Binder> binders = a.binders();
        for (int j = 0, m = binders.size(); j < m; j++) {
          out.add(binders.get(j).id().key());
        }
        collectExprKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      List<Bind> binds = l.binds();
      for (int i = 0, n = binds.size(); i < n; i++) {
        collectKeys(binds.get(i), out);
      }
      collectExprKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectExprKeys(t.body(), out);
    }
  }

  /**
   * One inlinable wrapper: its formals, body, free keys (declared union
   * body-computed, see Note [Graal-35B wrapper budget and computed free
   * keys]), node count, and emitted-byte estimate.
   */
  private record Wrapper(List<Binder> formals, Expr body, Set<String> freeKeys, int bodyNodes,
      int graalBytes) {}

  /** True when every formal rides at most one representation lane. */
  private static boolean isMonomorphicFormal(Binder b) {
    return b.reps() == null || b.reps().size() <= 1;
  }

  /** True when no nested closure under {@code e} is dead-end (fail-closed census). */
  private static boolean nestedClosuresOk(Expr e) {
    if (e instanceof LetE l) {
      for (Bind bind : l.binds()) {
        if (bind.rhs() instanceof Closure c && (c.deadEnd() || !nestedClosuresOk(c.body()))) {
          return false;
        }
      }
      return nestedClosuresOk(l.body());
    }
    if (e instanceof CaseE c) {
      if (c.scrut() != null && !nestedClosuresOk(c.scrut())) {
        return false;
      }
      for (Alt alt : c.alts()) {
        if (!nestedClosuresOk(alt.rhs())) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof TickE t) {
      return nestedClosuresOk(t.body());
    }
    return true;
  }

  /*
   * Note [Chained wrapper collapse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * One wrapper body can itself call another registered wrapper (a
   * narrow/widen stage delegating to the next stage, or a ticked variant
   * delegating to the bare cascade). The single sweep used to leave the
   * inner call behind: the inlined copy was returned without revisiting,
   * so the chain collapsed one hop per theoretical pipeline round. The
   * inlined copy is instead re-driven through the same rewriter, so a
   * wrapper-to-wrapper chain collapses in one sweep. Every hop is the
   * same saturated beta-redex the registration proved, so strictness,
   * exceptions, ticks, and capture discipline are unchanged hop by hop.
   * Termination is structural, not heuristic: the in-progress chain is a
   * stack, and a call naming a wrapper already on it keeps the call (fail
   * closed), so mutual chains cannot ping-pong; on top of that every hop
   * consumes the existing per-wrapper and per-document site budgets, and
   * each body stays within the body-node budget, so total growth stays
   * within the same frequent-inline envelope the single-hop budgets
   * already observe.
   *
   * <p>The revisit follows static delegation only: a nested call collapses
   * when the wrapper body already named that callee. A callee arriving
   * through a call-site actual (higher-order flow, where substitution
   * places an actual into callee position) keeps the call, so
   * higher-order application sites keep their single-hop shape and the
   * inlined copy never chases data-flow callees.
   *
   * <p>Chained hops follow delegation-shaped bodies only: inside a
   * revisited copy a nested call collapses only when the nested callee's
   * own body is scrutiny-free (no {@link CaseE} at any depth): another
   * forwarding link (a bare or tick-wrapped application) or a
   * straight-line primop/constructor cascade. A nested saturated call to
   * a scrutinizing worker is the evaluation the chain exists to reach,
   * not another link: collapsing it would inline a control-flow join at
   * every downstream site, duplicating its alternatives multiplicatively
   * across pipeline rounds, and would erase the fused saturated-call
   * shape earlier pipeline passes deliberately produced (See Note
   * [Pap-forward splice] in {@code PapForwardSplicePass}: a staged
   * partial application fuses into exactly such a call, which
   * {@code Codegen} lowers through exact-arity direct-call paths). The
   * first hop is unchanged: a direct call-site inline of any registered
   * wrapper is the saturated beta-redex registration proved, scrutiny
   * or not, so single-hop shapes everywhere are exactly as before and
   * only transitive work-inlining through the re-drive fails closed.
   */

  /** Per-run mutable inline state (budgets plus freshening sequence). */
  private static final class State {
    final OptCtx ctx;
    final Map<String, Wrapper> wrappers;
    /** Trivial thunk templates by key (see Note [Trivial thunk bypass]). */
    final Map<String, Expr> thunks;
    final Set<String> avoid;
    final Map<String, Integer> perWrapper = new HashMap<>();
    /** Node-weighted charges per wrapper (see Note [Nested-closure monomorphic wrapper inline]). */
    final Map<String, Integer> nodesPerWrapper = new HashMap<>();
    int totalNodes;
    /** Byte-weighted charges per wrapper (see Note [Graal-35B wrapper budget and computed free keys]). */
    final Map<String, Integer> graalPerWrapper = new HashMap<>();
    int totalGraalBytes;
    final java.util.ArrayDeque<String> chain = new java.util.ArrayDeque<>();
    /**
     * Mirror of {@link #chain} for O(1) membership: the deque stays the
     * single source of order for push/pop, the set answers the per-site
     * cycle check without a linear scan.
     */
    final Set<String> chainSet = new HashSet<>();
    /** Static delegation allowlist, one entry per in-progress expansion. */
    final java.util.ArrayDeque<Set<String>> delegation = new java.util.ArrayDeque<>();
    int total = 0;
    int seq = 0;

    State(OptCtx ctx, Map<String, Wrapper> wrappers, Map<String, Expr> thunks, Set<String> avoid) {
      this.ctx = ctx;
      this.wrappers = wrappers;
      this.thunks = thunks;
      this.avoid = avoid;
    }
  }

  /**
   * Register one wrapper candidate. See Note [Small wrapper inline].
   * Anything that is not a small closed reentrant function registers
   * nothing. Only top-level bindings register: nested closures stay
   * untouched (fail closed).
   */
  private static void register(Bind b, Map<String, Integer> topCounts,
      Map<String, Wrapper> wrappers, Map<String, Expr> thunks, Set<String> ambiguous,
      Set<String> oneShotKeys, OptCtx ctx) {
    if (!(b.rhs() instanceof Closure cl)) {
      return;
    }
    if (cl.body() == null) {
      return;
    }
    if (cl.args().isEmpty()) {
      // See Note [Trivial thunk bypass]: zero-formal candidates take the
      // alias-template path, never the beta-reduction census below.
      registerThunk(b, cl, topCounts, thunks, ambiguous, oneShotKeys, ctx);
      return;
    }
    if (!UPDATE_REENTRANT.equals(cl.update())) {
      return;
    }
    if (cl.deadEnd()) {
      return;
    }
    if (!AGNOSTIC_CCS.contains(cl.ccs())) {
      return;
    }
    for (Ident f : cl.free()) {
      if (f.isLocal()) {
        return;
      }
    }
    BodyStats stats = bodyStats(cl.body());
    // See Note [Tiered wrapper inline budgets w296]: straight-line
    // bodies (no case, no nested closure) earn the wider node cap;
    // scrutinizing or closure-carrying bodies keep the flat cap and
    // the Graal-35B gate below unchanged.
    int bodyCap = (stats.hasCase() || stats.hasClosure())
        ? MAX_BODY_NODES : MAX_BODY_NODES_STRAIGHTLINE;
    if (stats.nodes() > bodyCap) {
      return;
    }
    // See Note [Graal-35B wrapper budget and computed free keys]: a
    // scrutinizing or nested-closure body over the 35-byte emitted
    // budget registers nothing (its copied join/allocation shape would
    // bloat every caller); straight-line cascades keep the node budget.
    int graalBytes = graalBodyBytes(cl.body());
    if ((stats.hasClosure() || containsScrutiny(cl.body()))
        && graalBytes > GRAAL_MAX_INLINE_BYTES) {
      return;
    }
    // See Note [Nested-closure monomorphic wrapper inline]: a body with
    // nested closures registers only for monomorphic formals over
    // non-dead-end nested closures; every other shape keeps the call.
    if (stats.hasClosure()) {
      if (!nestedClosuresOk(cl.body())) {
        return;
      }
      for (Binder formal : cl.args()) {
        if (!isMonomorphicFormal(formal)) {
          return;
        }
      }
    }
    String key = b.binder().id().key();
    if (PeepholeLicmPass.occursFree(cl.body(), key, new HashSet<>())) {
      return;
    }
    // See Note [Small wrapper inline]: a filed frontend one_shot mark
    // proves the closure runs at most once, so duplicating its body would
    // break that contract (fail closed).
    if (oneShotKeys.contains(key)) {
      return;
    }
    // See Note [Small wrapper inline]: a top-level key bound twice
    // registers nowhere, however the sibling is shaped.
    if (topCounts.getOrDefault(key, 0) > 1) {
      wrappers.remove(key);
      ambiguous.add(key);
      return;
    }
    if (ambiguous.contains(key) || wrappers.containsKey(key)) {
      wrappers.remove(key);
      ambiguous.add(key);
      return;
    }
    // See Note [Graal-35B wrapper budget and computed free keys]: the
    // site veto keys are the declared free list unioned with the free
    // keys computed from the body, so a stale free list cannot hide a
    // capturable reference from registration.
    Set<String> freeKeys = computedFreeKeys(cl);
    wrappers.put(key, new Wrapper(List.copyOf(cl.args()), cl.body(), Set.copyOf(freeKeys),
        stats.nodes(), graalBytes));
    ctx.recordMatch(NAME, WRAP_INLINE);
  }

  /**
   * Register one trivial-thunk candidate. See Note [Trivial thunk bypass]
   * and Note [Evaluated constructor-thunk bypass]. Anything that is not
   * exactly {@code w = g a1..an} or {@code w = C a1..an} over a reentrant,
   * agnostic-ccs, live, capture-free, non-one-shot, uniquely bound thunk
   * registers nothing; every actual must be a non-local variable or a
   * non-string literal, and the target must not be the thunk itself.
   */
  private static void registerThunk(Bind b, Closure cl, Map<String, Integer> topCounts,
      Map<String, Expr> thunks, Set<String> ambiguous, Set<String> oneShotKeys, OptCtx ctx) {
    if (!UPDATE_REENTRANT.equals(cl.update()) || cl.deadEnd() || !AGNOSTIC_CCS.contains(cl.ccs())) {
      return;
    }
    // See Note [Tick-wrapped trivial thunk bypass]: peel a bounded tick
    // nest to the application; the ticks stay on the stored template and
    // fire at the copied site exactly as entering the thunk fired them.
    Expr core = cl.body();
    int tickLayers = 0;
    while (core instanceof TickE tk) {
      if (++tickLayers > MAX_THUNK_TICKS) {
        return;
      }
      core = tk.body();
      if (core == null) {
        return;
      }
    }
    // See Note [Evaluated constructor-thunk bypass]: the peeled core is
    // either an application (the alias form) or a direct constructor
    // (the evaluated-binding form); both share the capture, self-name,
    // and actual gates below, and anything else registers nothing.
    String key = b.binder().id().key();
    List<Arg> coreArgs;
    if (core instanceof App app) {
      if (app.fun() == null || app.fun().key().equals(key)) {
        return;
      }
      coreArgs = app.args();
    } else if (core instanceof ConE ce) {
      if (ce.con() == null || ce.con().key().equals(key)) {
        return;
      }
      coreArgs = ce.args();
    } else {
      return;
    }
    for (Ident f : cl.free()) {
      if (f.isLocal()) {
        return;
      }
    }
    if (!thunkArgsOk(coreArgs)) {
      return;
    }
    if (oneShotKeys.contains(key) || topCounts.getOrDefault(key, 0) > 1) {
      thunks.remove(key);
      ambiguous.add(key);
      return;
    }
    if (ambiguous.contains(key) || thunks.containsKey(key)) {
      thunks.remove(key);
      ambiguous.add(key);
      return;
    }
    thunks.put(key, cl.body());
    ctx.recordMatch(NAME, WRAP_INLINE);
  }

  /**
   * Actual gate shared by the alias and evaluated-constructor thunk
   * forms (see Note [Evaluated constructor-thunk bypass]): every actual
   * is a non-local variable or a non-string literal. A copied string
   * literal would multiply its H1 static per site, and a local actual
   * would capture a caller local the copy cannot name; either fails
   * closed for the whole template.
   */
  private static boolean thunkArgsOk(List<Arg> args) {
    if (args == null) {
      return false;
    }
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        if (v.id() == null || v.id().isLocal()) {
          return false;
        }
      } else if (arg instanceof LitArg la) {
        if (la.lit() == null || "string".equals(la.lit().kind())) {
          return false;
        }
      } else {
        return false;
      }
    }
    return true;
  }

  /** One linear body census: node count plus nested-closure presence. */
  private record BodyStats(int nodes, boolean hasClosure, boolean hasCase) {}

  /*
   * Note [Single-walk wrapper body census]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Registration used to walk every wrapper body twice (a node count
   * plus a nested-closure scan) before the free-variable probe in {@link
   * PeepholeLicmPass#occursFree}. The count and the closure scan are
   * fused into one linear walk answering both questions together, so
   * registration pays one walk instead of two. Admission is unchanged:
   * the census counts exactly the nodes the old counter counted and
   * reports a closure exactly where the old scan did.
   */
  /**
   * Saturating add for the byte estimator: any sum past the budget
   * collapses to the over-budget sentinel (fail closed, no overflow).
   */
  private static int satAdd(int a, int b) {
    int r = a + b;
    return r < 0 || r > GRAAL_OVER_BUDGET ? GRAAL_OVER_BUDGET : r;
  }

  /**
   * Estimated emitted bytes of one inlined copy of {@code e}. Charges
   * mirror the {@code SingleEntryThunkLowering} force estimator
   * (application loads plus invoke, constructor allocation, literal
   * load), extended with primop cascades, {@code let} allocation
   * shells, and case joins charged over <em>all</em> alternatives
   * because a copy duplicates every arm. Ticks are free. Any malformed
   * or over-deep shape saturates to {@link #GRAAL_OVER_BUDGET}. See
   * Note [Graal-35B wrapper budget and computed free keys].
   */
  private static int graalBodyBytes(Expr e) {
    return graalBodyBytes(e, 0);
  }

  private static int graalBodyBytes(Expr e, int depth) {
    if (e == null || depth > GRAAL_MAX_DEPTH) {
      return GRAAL_OVER_BUDGET;
    }
    if (e instanceof TickE t) {
      return graalBodyBytes(t.body(), depth);
    }
    if (e instanceof LitE) {
      return 4;
    }
    if (e instanceof App a) {
      if (a.fun() == null || a.args() == null) {
        return GRAAL_OVER_BUDGET;
      }
      for (Arg arg : a.args()) {
        if (arg == null) {
          return GRAAL_OVER_BUDGET;
        }
      }
      return satAdd(6, satAdd(3 * a.args().size(), 0));
    }
    if (e instanceof ConE c) {
      if (c.con() == null || c.args() == null) {
        return GRAAL_OVER_BUDGET;
      }
      for (Arg arg : c.args()) {
        if (arg == null) {
          return GRAAL_OVER_BUDGET;
        }
      }
      return satAdd(8, 4 * c.args().size());
    }
    if (e instanceof OpE o) {
      if (o.op() == null || o.args() == null) {
        return GRAAL_OVER_BUDGET;
      }
      for (Arg arg : o.args()) {
        if (arg == null) {
          return GRAAL_OVER_BUDGET;
        }
      }
      return satAdd(5, 3 * o.args().size());
    }
    if (e instanceof CaseE c) {
      if (c.alts() == null || c.alts().isEmpty()) {
        return GRAAL_OVER_BUDGET;
      }
      int total = c.scrut() == null ? 4 : graalBodyBytes(c.scrut(), depth + 1);
      if (total > GRAAL_MAX_INLINE_BYTES) {
        return GRAAL_OVER_BUDGET;
      }
      total = satAdd(total, 4);
      for (Alt alt : c.alts()) {
        if (alt == null || alt.rhs() == null) {
          return GRAAL_OVER_BUDGET;
        }
        total = satAdd(total, satAdd(2, graalBodyBytes(alt.rhs(), depth + 1)));
        if (total > GRAAL_MAX_INLINE_BYTES) {
          return GRAAL_OVER_BUDGET;
        }
      }
      return total;
    }
    if (e instanceof LetE l) {
      if (l.binds() == null || l.body() == null) {
        return GRAAL_OVER_BUDGET;
      }
      // A let shell itself emits no bytecode beyond its binders'
      // allocation stores, already charged per bind below.
      int total = 2;
      for (Bind b : l.binds()) {
        if (b == null || b.rhs() == null) {
          return GRAAL_OVER_BUDGET;
        }
        total = satAdd(total, graalRhsBytes(b.rhs(), depth + 1));
        if (total > GRAAL_MAX_INLINE_BYTES) {
          return GRAAL_OVER_BUDGET;
        }
      }
      return satAdd(total, graalBodyBytes(l.body(), depth + 1));
    }
    return GRAAL_OVER_BUDGET;
  }

  /** Emitted-byte charge of one {@code let} right-hand side in a copy. */
  private static int graalRhsBytes(Rhs rhs, int depth) {
    if (rhs instanceof Closure c) {
      if (c.args() == null || c.body() == null) {
        return GRAAL_OVER_BUDGET;
      }
      return satAdd(satAdd(8, 2 * c.args().size()), graalBodyBytes(c.body(), depth));
    }
    if (rhs instanceof ConRhs cr) {
      if (cr.args() == null) {
        return GRAAL_OVER_BUDGET;
      }
      return satAdd(8, 4 * cr.args().size());
    }
    return GRAAL_OVER_BUDGET;
  }

  /**
   * Free keys the site capture veto must honor: the closure's declared
   * {@code free} list unioned with the scope-aware free keys computed
   * from the body with the formals bound. Registration-time only; the
   * walk allocates branch copies deliberately (correctness over
   * throughput on this cold census). See Note [Graal-35B wrapper
   * budget and computed free keys].
   */
  private static Set<String> computedFreeKeys(Closure cl) {
    Set<String> out = new HashSet<>();
    for (Ident f : cl.free()) {
      if (f != null) {
        out.add(f.key());
      }
    }
    Set<String> bound = new HashSet<>();
    for (Binder a : cl.args()) {
      bound.add(a.id().key());
    }
    collectFree(cl.body(), bound, out);
    return out;
  }

  /** Scope-aware free-key collection over one expression. */
  private static void collectFree(Expr e, Set<String> bound, Set<String> out) {
    if (e == null) {
      return;
    }
    if (e instanceof App a) {
      if (a.fun() != null && !bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      collectFreeArgs(a.args(), bound, out);
      return;
    }
    if (e instanceof ConE c) {
      collectFreeArgs(c.args(), bound, out);
      return;
    }
    if (e instanceof OpE o) {
      collectFreeArgs(o.args(), bound, out);
      return;
    }
    if (e instanceof CaseE c) {
      collectFree(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      if (c.binder() != null) {
        inner.add(c.binder().id().key());
      }
      for (Alt alt : c.alts()) {
        Set<String> altBound = new HashSet<>(inner);
        for (Binder b : alt.binders()) {
          altBound.add(b.id().key());
        }
        collectFree(alt.rhs(), altBound, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> groupKeys = new HashSet<>();
      for (Bind b : l.binds()) {
        groupKeys.add(b.binder().id().key());
      }
      Set<String> rhsBound = new HashSet<>(bound);
      if (l.rec()) {
        rhsBound.addAll(groupKeys);
      }
      for (Bind b : l.binds()) {
        collectFreeRhs(b.rhs(), rhsBound, out);
      }
      Set<String> bodyBound = new HashSet<>(bound);
      bodyBound.addAll(groupKeys);
      collectFree(l.body(), bodyBound, out);
      return;
    }
    if (e instanceof TickE t) {
      collectFree(t.body(), bound, out);
    }
  }

  /** Free-key collection over the variable arguments of one application. */
  private static void collectFreeArgs(List<Arg> args, Set<String> bound, Set<String> out) {
    if (args == null) {
      return;
    }
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id() != null && !bound.contains(v.id().key())) {
        out.add(v.id().key());
      }
    }
  }

  /** Free-key collection over one right-hand side (nested closure formals bound). */
  private static void collectFreeRhs(Rhs rhs, Set<String> bound, Set<String> out) {
    if (rhs instanceof Closure c) {
      for (Ident f : c.free()) {
        if (f != null && !bound.contains(f.key())) {
          out.add(f.key());
        }
      }
      Set<String> inner = new HashSet<>(bound);
      for (Binder a : c.args()) {
        inner.add(a.id().key());
      }
      collectFree(c.body(), inner, out);
      return;
    }
    if (rhs instanceof ConRhs cr) {
      collectFreeArgs(cr.args(), bound, out);
    }
  }

  /** Node count plus nested-closure/case presence in one walk. */
  private static BodyStats bodyStats(Expr e) {
    if (e instanceof App) {
      return new BodyStats(1, false, false);
    }
    if (e instanceof ConE || e instanceof OpE || e instanceof LitE) {
      return new BodyStats(1, false, false);
    }
    if (e instanceof CaseE c) {
      int n = 2;
      boolean closure = false;
      if (c.scrut() != null) {
        BodyStats s = bodyStats(c.scrut());
        n += s.nodes();
        closure |= s.hasClosure();
      }
      List<Alt> alts = c.alts();
      for (int i = 0, m = alts.size(); i < m; i++) {
        BodyStats s = bodyStats(alts.get(i).rhs());
        n += 1 + s.nodes();
        closure |= s.hasClosure();
      }
      return new BodyStats(n, closure, true);
    }
    if (e instanceof LetE l) {
      BodyStats body = bodyStats(l.body());
      int n = 1 + body.nodes();
      boolean closure = body.hasClosure();
      boolean hasCase = body.hasCase();
      List<Bind> binds = l.binds();
      for (int i = 0, m = binds.size(); i < m; i++) {
        Bind b = binds.get(i);
        n += 1;
        if (b.rhs() instanceof ConRhs) {
          n += 1;
        } else if (b.rhs() instanceof Closure c) {
          // A nested closure disqualifies the wrapper; the count keeps
          // the body's nodes exactly like the old counter did.
          BodyStats s = bodyStats(c.body());
          n += 1 + s.nodes();
          closure = true;
          hasCase |= s.hasCase();
        }
      }
      return new BodyStats(n, closure, hasCase);
    }
    if (e instanceof TickE t) {
      BodyStats s = bodyStats(t.body());
      return new BodyStats(1 + s.nodes(), s.hasClosure(), s.hasCase());
    }
    return new BodyStats(1, false, false);
  }

  /** Rewrite one binding's right-hand side with scope-tracked shadowing. */
  private static Bind rewriteBind(State st, Bind b) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    Scope scope = new Scope(st.wrappers);
    for (Binder a : cl.args()) {
      scope.shadow(a.id().key());
    }
    Expr body = rewriteExpr(st, cl.body(), scope);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Lexical scope: nested binders deactivate same-keyed wrappers and mark
   * their keys bound, so a wrapper whose free keys collide with a local
   * binder fails closed at that site.
   */
  private static final class Scope {
    private final Map<String, Wrapper> active = new HashMap<>();
    private final Map<String, Integer> bound = new HashMap<>();
    private final List<String> pushed = new ArrayList<>();
    private final List<Wrapper> saved = new ArrayList<>();

    Scope(Map<String, Wrapper> wrappers) {
      active.putAll(wrappers);
    }

    void shadow(String key) {
      pushed.add(key);
      saved.add(active.remove(key));
      bound.put(key, bound.getOrDefault(key, 0) + 1);
    }

    void restore(int mark) {
      while (pushed.size() > mark) {
        String key = pushed.remove(pushed.size() - 1);
        Wrapper prev = saved.remove(saved.size() - 1);
        if (prev != null) {
          active.put(key, prev);
        }
        int n = bound.getOrDefault(key, 0) - 1;
        if (n <= 0) {
          bound.remove(key);
        } else {
          bound.put(key, n);
        }
      }
    }

    int mark() {
      return pushed.size();
    }

    Wrapper lookup(String key) {
      return active.get(key);
    }

    boolean isBound(String key) {
      return bound.containsKey(key);
    }
  }

  private static Expr rewriteExpr(State st, Expr e, Scope scope) {
    if (e instanceof App a) {
      return rewriteApp(st, a, scope);
    }
    if (e instanceof CaseE c) {
      Expr scrut = c.scrut() == null ? null : rewriteExpr(st, c.scrut(), scope);
      int mark = scope.mark();
      if (c.binder() != null) {
        scope.shadow(c.binder().id().key());
      }
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt alt = c.alts().get(i);
        int altMark = scope.mark();
        for (Binder bd : alt.binders()) {
          scope.shadow(bd.id().key());
        }
        Expr rhs = rewriteExpr(st, alt.rhs(), scope);
        scope.restore(altMark);
        if (rhs != alt.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
        }
      }
      scope.restore(mark);
      if (scrut == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = null;
      int mark = scope.mark();
      // The bound names scope over the right-hand sides only in a
      // recursive group; shadowing the group up front is conservative (it
      // can only suppress a rewrite, never misfire), so one discipline
      // covers both.
      for (Bind b : l.binds()) {
        scope.shadow(b.binder().id().key());
      }
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Bind nb = rewriteBindIn(st, b, scope);
        if (nb != b) {
          if (binds == null) {
            binds = new ArrayList<>(l.binds());
          }
          binds.set(i, nb);
        }
      }
      Expr body = rewriteExpr(st, l.body(), scope);
      scope.restore(mark);
      if (binds == null && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr inner = rewriteExpr(st, t.body(), scope);
      if (inner == t.body()) {
        return e;
      }
      return new TickE(t.tick(), inner);
    }
    return e;
  }

  /** Rewrite a nested binding with the group's names already shadowed. */
  private static Bind rewriteBindIn(State st, Bind b, Scope scope) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    int mark = scope.mark();
    for (Binder a : cl.args()) {
      scope.shadow(a.id().key());
    }
    Expr body = rewriteExpr(st, cl.body(), scope);
    scope.restore(mark);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Node charge of one registered thunk template: tick layers plus the
   * application or constructor plus its actuals (see Note [Tick-wrapped
   * trivial thunk bypass] and Note [Evaluated constructor-thunk
   * bypass]). Registered templates always peel to an application or a
   * constructor; any other core charges the tick layers alone
   * (fail-closed accounting).
   */
  private static int templateNodes(Expr template) {
    int nodes = 1;
    Expr core = template;
    while (core instanceof TickE tk) {
      nodes++;
      core = tk.body();
      if (core == null) {
        return nodes;
      }
    }
    if (core instanceof App app && app.args() != null) {
      nodes += app.args().size();
    } else if (core instanceof ConE ce && ce.args() != null) {
      // See Note [Evaluated constructor-thunk bypass]: a constructor
      // copy charges its field actuals exactly like an application.
      nodes += ce.args().size();
    }
    return nodes;
  }

  /**
   * Beta-reduce one saturated call to a small wrapper. Returns the
   * original application when the site fails closed (unknown callee,
   * arity mismatch, shadowed free key, growth budget spent, or a capture
   * the substitution refuses).
   */
  private static Expr rewriteApp(State st, App a, Scope scope) {
    // Hoisted callee key: one accessor call per site instead of one per
    // gate below (see Note [B3 Opt Pass Throughput]).
    String funKey = a.fun().key();
    // See Note [Trivial thunk bypass]: a zero-arg use of a registered
    // alias thunk becomes a copy of its template application, re-driven
    // under the chain guard. Shadowed sites, sites with arguments, spent
    // budgets, and in-progress cycles keep the thunk entry (fail closed).
    Expr template = st.thunks.get(funKey);
    if (template != null && a.args().isEmpty() && !scope.isBound(funKey)
        && !st.chainSet.contains(funKey)) {
      int nodes = templateNodes(template);
      if (st.total >= MAX_SITES_PER_DOC
          || st.perWrapper.getOrDefault(funKey, 0) >= MAX_SITES_PER_WRAPPER
          || st.totalNodes + nodes > MAX_INLINE_NODES_PER_DOC
          || st.nodesPerWrapper.getOrDefault(funKey, 0) + nodes > MAX_INLINE_NODES_PER_WRAPPER) {
        return a;
      }
      st.chain.addLast(funKey);
      st.chainSet.add(funKey);
      try {
        st.total++;
        st.totalNodes += nodes;
        st.nodesPerWrapper.put(funKey, st.nodesPerWrapper.getOrDefault(funKey, 0) + nodes);
        bumpCount(st.perWrapper, funKey);
        st.ctx.recordRewrite(NAME, WRAP_INLINE);
        return rewriteExpr(st, template, scope);
      } finally {
        st.chain.removeLast();
        st.chainSet.remove(funKey);
      }
    }
    Wrapper w = st.wrappers.get(funKey);
    if (w == null || scope.lookup(funKey) == null) {
      return a;
    }
    // Saturation gate: only a call supplying exactly the wrapper's formal
    // count is the beta-redex the registration proved; under- or
    // over-saturated sites keep the local call (fail closed).
    if (a.args().size() != w.formals().size()) {
      return a;
    }
    // A wrapper free key rebound at this site would capture the inlined
    // reference: keep the call (fail closed).
    for (String freeKey : w.freeKeys()) {
      if (scope.isBound(freeKey)) {
        return a;
      }
    }
    if (st.total >= MAX_SITES_PER_DOC
        || st.perWrapper.getOrDefault(funKey, 0) >= MAX_SITES_PER_WRAPPER
        || st.totalNodes + w.bodyNodes() > MAX_INLINE_NODES_PER_DOC
        || st.nodesPerWrapper.getOrDefault(funKey, 0) + w.bodyNodes() > MAX_INLINE_NODES_PER_WRAPPER
        || st.totalGraalBytes + w.graalBytes() > MAX_GRAAL_BYTES_PER_DOC
        || st.graalPerWrapper.getOrDefault(funKey, 0) + w.graalBytes()
            > MAX_GRAAL_BYTES_PER_WRAPPER) {
      return a;
    }
    // See Note [Chained wrapper collapse]: a call naming a wrapper already
    // expanding above it keeps the call, so mutual chains terminate with
    // the back edge intact instead of ping-ponging until a budget trips.
    if (st.chainSet.contains(funKey)) {
      return a;
    }
    // See Note [Chained wrapper collapse]: inside a revisited copy only
    // statically delegated callees collapse; a callee that arrived
    // through a call-site actual keeps the call. The loop is a plain
    // indexed pass over the delegation stack: no stream pipeline is
    // allocated on this hot per-application path.
    if (!st.delegation.isEmpty()) {
      boolean delegated = false;
      for (Set<String> allowed : st.delegation) {
        if (allowed.contains(funKey)) {
          delegated = true;
          break;
        }
      }
      if (!delegated) {
        return a;
      }
    }
    // See Note [Chained wrapper collapse]: inside a revisited copy only
    // scrutiny-free nested bodies keep collapsing. A nested saturated
    // call to a scrutinizing worker keeps the call: the worker is the
    // evaluation the chain reaches, not another forwarding link, and
    // collapsing it would duplicate its control-flow join at every
    // downstream site (See Note [Pap-forward splice] in PapForwardSplicePass
    // for the fused-call shape this protects). A direct call-site inline
    // (empty delegation stack) is unchanged.
    if (!st.delegation.isEmpty() && containsScrutiny(w.body())) {
      return a;
    }
    // See Note [Graal-35B wrapper budget and computed free keys]: a
    // chained hop over the 35-byte budget keeps the call even when
    // scrutiny-free, so a wide link cannot multiply into every outer
    // expansion; its own call sites still inline on the first hop.
    if (!st.delegation.isEmpty() && w.graalBytes() > GRAAL_MAX_INLINE_BYTES) {
      return a;
    }
    // See Note [Small wrapper inline]: every bound local is freshened so
    // the copy can never alias a caller local sharing one Codegen slot.
    RenamedBody renamed = alphaRenameLocals(w, st);
    // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
    Map<String, Arg> sub = new LinkedHashMap<>((renamed.args().size() * 2) + 1);
    for (int i = 0; i < renamed.args().size(); i++) {
      sub.put(renamed.args().get(i).id().key(), a.args().get(i));
    }
    // See Note [Wrapper inline preserves string literal actuals]: a site
    // that would delete a string-literal actual keeps the call (fail
    // closed), so the H1 static Addr survives beta-reduction. The gate
    // runs before the chain push below: returning with the wrapper still
    // on the in-progress chain would suppress every later site of the
    // same wrapper for the rest of the sweep.
    if (dropsStringLiteral(renamed, a.args())) {
      return a;
    }
    st.chain.addLast(funKey);
    st.chainSet.add(funKey);
    // See Note [Chained wrapper collapse]: the allowlist is the wrapper
    // body's own static callees (minus its formals, which are call-site
    // placeholders, never static targets).
    Set<String> callees = new HashSet<>();
    collectStaticCallees(w.body(), callees);
    for (Binder formal : w.formals()) {
      callees.remove(formal.id().key());
    }
    st.delegation.addLast(callees);
    try {
      Expr inlined = Substitution.apply(sub, renamed.body());
      if (inlined == null) {
        return a;
      }
      st.total++;
      st.totalNodes += w.bodyNodes();
      st.totalGraalBytes += w.graalBytes();
      st.graalPerWrapper.put(funKey, st.graalPerWrapper.getOrDefault(funKey, 0) + w.graalBytes());
      st.nodesPerWrapper.put(funKey, st.nodesPerWrapper.getOrDefault(funKey, 0) + w.bodyNodes());
      bumpCount(st.perWrapper, funKey);
      st.ctx.recordRewrite(NAME, WRAP_INLINE);
      // See Note [Chained wrapper collapse]: re-drive the copy so a nested
      // wrapper-to-wrapper call collapses in the same sweep. The copy's
      // keys are freshened disjoint from the document, so the caller's
      // scope stays sound for the revisit.
      return rewriteExpr(st, inlined, scope);
    } finally {
      st.delegation.removeLast();
      st.chain.removeLast();
      st.chainSet.remove(funKey);
    }
  }

  /**
   * True when inlining the site would delete a string-literal actual:
   * some formal unused in the renamed body is supplied a {@code "string"}
   * literal. Usage runs on the alpha-renamed copy (see Note [Wrapper
   * inline preserves string literal actuals]), where fresh formal keys
   * cannot collide with nested binders.
   */
  private static boolean dropsStringLiteral(RenamedBody renamed, List<Arg> actuals) {
    List<Binder> formals = renamed.args();
    for (int i = 0; i < formals.size(); i++) {
      Arg actual = actuals.get(i);
      if (actual instanceof LitArg la && "string".equals(la.lit().kind())
          && !PeepholeLicmPass.occursFree(
              renamed.body(), formals.get(i).id().key(), new HashSet<>())) {
        return true;
      }
    }
    return false;
  }

  /** Every application callee named anywhere under {@code e}. */
  private static void collectStaticCallees(Expr e, Set<String> out) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      return;
    }
    if (e instanceof CaseE c) {
      if (c.scrut() != null) {
        collectStaticCallees(c.scrut(), out);
      }
      List<Alt> alts = c.alts();
      for (int i = 0, n = alts.size(); i < n; i++) {
        collectStaticCallees(alts.get(i).rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = l.binds();
      for (int i = 0, n = binds.size(); i < n; i++) {
        Bind b = binds.get(i);
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          collectStaticCallees(cl.body(), out);
        }
      }
      collectStaticCallees(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectStaticCallees(t.body(), out);
    }
  }

  /**
   * True when the expression scrutinizes anywhere (a {@link CaseE} at any
   * depth, under ticks and lets). See Note [Chained wrapper collapse]:
   * only scrutiny-free nested bodies keep collapsing through the
   * re-drive. The closure arm below covers nested closures admitted
   * under Note [Nested-closure monomorphic wrapper inline].
   */
  private static boolean containsScrutiny(Expr e) {
    if (e instanceof CaseE) {
      return true;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = l.binds();
      for (int i = 0, n = binds.size(); i < n; i++) {
        Bind b = binds.get(i);
        if (b.rhs() instanceof Closure cl && cl.body() != null
            && containsScrutiny(cl.body())) {
          return true;
        }
      }
      return containsScrutiny(l.body());
    }
    if (e instanceof TickE t) {
      return containsScrutiny(t.body());
    }
    return false;
  }

  /** Wrapper body with all bound locals freshened, plus its renamed formals. */
  private record RenamedBody(List<Binder> args, Expr body) {}

  /**
   * Rename every bound local {@code Binder} in a wrapper body (formals,
   * case binders, alt binders, let binders) to a fresh {@code swi_}
   * identity, rewriting all bound references consistently. Shadowing is
   * preserved exactly: each binding occurrence mints its own fresh
   * identity with scope-aware reference resolution. Minted keys avoid
   * every key in the document, so repeated inlinings stay pairwise
   * disjoint. Non-local binders are kept verbatim.
   */
  private static RenamedBody alphaRenameLocals(Wrapper w, State st) {
    Map<String, Ident> env = new LinkedHashMap<>();
    List<Binder> newArgs = new ArrayList<>(w.formals().size());
    for (Binder a : w.formals()) {
      if (a.id().isLocal()) {
        Ident fresh = freshSwiIdent(st);
        env.put(a.id().key(), fresh);
        newArgs.add(new Binder(fresh, a.reps(), a.exported()));
      } else {
        newArgs.add(a);
      }
    }
    return new RenamedBody(List.copyOf(newArgs), renameExpr(w.body(), env, st));
  }

  /** Fresh local identity disjoint from the document (mutates the set). */
  private static Ident freshSwiIdent(State st) {
    for (int i = 0; ; i++) {
      String name = "swi_" + (st.seq + i);
      int ord = 3_100_000 + st.seq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (st.avoid.add(id.key())) {
        st.seq += i + 1;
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

  private static Expr renameExpr(Expr e, Map<String, Ident> env, State st) {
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
      Expr scrut = c.scrut() == null ? null : renameExpr(c.scrut(), env, st);
      Map<String, Ident> inner = new LinkedHashMap<>(env);
      Binder binder = c.binder();
      if (binder != null && binder.id().isLocal()) {
        Ident fresh = freshSwiIdent(st);
        inner.put(binder.id().key(), fresh);
        binder = new Binder(fresh, binder.reps(), binder.exported());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Map<String, Ident> altEnv = new LinkedHashMap<>(inner);
        List<Binder> binders = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          if (b.id().isLocal()) {
            Ident fresh = freshSwiIdent(st);
            altEnv.put(b.id().key(), fresh);
            binders.add(new Binder(fresh, b.reps(), b.exported()));
          } else {
            binders.add(b);
          }
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(binders),
            renameExpr(a.rhs(), altEnv, st)));
      }
      return new CaseE(scrut, binder, c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // See Note [Let freshening scope]: every group binder occurrence
      // mints its own fresh identity unconditionally (a binder shadowing
      // an enclosing key must never alias the enclosing identity);
      // recursive right-hand sides rename under the group identities,
      // non-recursive right-hand sides under the enclosing environment
      // only (sibling binders are invisible there, exactly as
      // JstgVerify scopes them), and the body under the group identities.
      Map<String, Ident> bodyEnv = new LinkedHashMap<>(env);
      for (Bind b : l.binds()) {
        if (b.binder().id().isLocal()) {
          bodyEnv.put(b.binder().id().key(), freshSwiIdent(st));
        }
      }
      Map<String, Ident> rhsEnv = l.rec() ? bodyEnv : env;
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        Rhs renamedRhs = renameRhs(b.rhs(), rhsEnv, st);
        Binder binder = b.binder();
        if (binder.id().isLocal()) {
          binder = new Binder(bodyEnv.get(binder.id().key()), binder.reps(),
              binder.exported());
        }
        binds.add(new Bind(binder, renamedRhs));
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          renameExpr(l.body(), bodyEnv, st));
    }
    if (e instanceof TickE t) {
      return new TickE(t.tick(), renameExpr(t.body(), env, st));
    }
    return e;
  }

  private static Rhs renameRhs(Rhs rhs, Map<String, Ident> env, State st) {
    // See Note [Nested-closure monomorphic wrapper inline]: nested
    // closures rename through the enclosing environment, free list included.
    if (rhs instanceof Closure c) {
      Map<String, Ident> inner = new LinkedHashMap<>(env);
      List<Binder> args = new ArrayList<>(c.args().size());
      for (Binder a : c.args()) {
        if (a.id().isLocal()) {
          Ident fresh = freshSwiIdent(st);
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
      Expr body = renameExpr(c.body(), inner, st);
      return new Closure(c.update(), c.ccs(), List.copyOf(free), List.copyOf(args), body,
          c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs cr) {
      return new ConRhs(cr.ccs(), cr.con(), renameArgs(cr.args(), env), cr.ticks());
    }
    return rhs;
  }
}
