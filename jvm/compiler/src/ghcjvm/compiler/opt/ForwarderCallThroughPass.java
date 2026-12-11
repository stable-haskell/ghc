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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General saturated-forwarder call-through ({@code "forwarder-call-through"}).
 *
 * <p>Collapses local call hops out of saturated calls to module-local
 * forwarder closures: a binding {@code f x1..xn = g x1..xn} whose body is a
 * saturated application of its own formals, unchanged and in order, to a
 * target that is either <em>external</em> or itself a forwarder resolving
 * transitively to an external function, is a pure beta-redex at every
 * saturated call site. Rewriting {@code f a1..an} to {@code h a1..an}
 * (where {@code h} is the external terminus) removes every intermediate
 * local entry, argument shuffle, and return jump while computing exactly
 * the same value: entering {@code f} binds the formals and evaluates the
 * body, which is already the call to {@code g}, and so on down the chain.
 * No benchmark, module, symbol, literal, or constant is recognized
 * anywhere: the rule is keyed only on binder keys, formal counts, and
 * expression shapes. See Note [Forwarder call-through].
 *
 * <p>Note [Forwarder call-through]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Note [Progressive non-recursive shadowing]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A recursive group's names scope over every right-hand side, so the
 * whole group is shadowed before rewriting any of them. A
 * non-recursive group's right-hand sides instead see only the outer
 * scope plus earlier siblings (a later same-keyed bind is invisible to
 * them), so each name is shadowed exactly when its binding is entered
 * and the body is rewritten with the full group shadowed. Shadowing
 * early can only suppress a rewrite, never misfire, so the progressive
 * discipline admits every sound collapse while recursive groups keep
 * the conservative all-up-front treatment.
 *
 * <p>Note [Cross-binding terminus and tick-wrapped forwarder]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Two further trivial-stub shapes collapse without duplicating any body.
 * (1) Local terminus: a chain ending at a local non-forwarder still is the
 * beta-redex registration proved -- {@code f x = worker x} with {@code
 * worker} a uniquely bound top-level closure of the same arity rewrites
 * {@code f a} to the direct call {@code worker a} (the terminus {@link
 * Ident} is the one the forwarder body already named), removing the stub
 * entry exactly as the external terminus does. Arity-mismatched,
 * twice-bound, non-closure, or merely formal/local termini fail closed.
 * (2) Tick-wrapped body: {@code f x = <tick> g x} registers with its tick
 * list carried on the {@link Target}; a collapsed site re-wraps the direct
 * call in the same ticks, outermost first, composed hop by hop along a
 * chain (path compression backfills each hop's own suffix), so the tick
 * fires once per original call and no indirect entry survives. See Note
 * [Forwarder call-through] for the admission gates both shapes share.
 *
 * <p>A forwarder is a {@link Closure} with at least one formal, a
 * profiling-agnostic cost centre ({@code "none"} or {@code
 * "dont-care"}), and a body that is exactly {@code App(g, [x1..xn])} where
 * each argument is the matching formal passed as a plain variable, in
 * order. The body may sit under tick/let layers and the capture list may
 * be non-empty when every captured variable is unreferenced by that body
 * (see Note [Let-wrapped forwarder body]); a captured or formal callee
 * never registers.
 * Thunks (zero formals) never qualify: collapsing {@code f = g} would
 * duplicate the evaluation of {@code g} at every use and destroy the
 * sharing the thunk memoizes. The target may be external (no binder
 * anywhere in the document carries the target key) or a local forwarder
 * that itself resolves transitively to an external function with the same
 * formal count: every hop is the beta-redex the registration proved, so
 * the whole chain collapses to one direct call. Resolution runs once at
 * registration with a visited set, so a (mutually) recursive shape
 * ({@code f} through {@code g} back to {@code f}, or a self-loop, or a
 * chain ending at a local non-forwarder) resolves nowhere and its call
 * sites keep the local call -- collapsing can neither loop nor oscillate,
 * and imports are never rewritten. The forwarder bindings themselves are
 * kept, so exported entry points and interface references stay intact;
 * only call sites are retargeted. Shadowing is scope-tracked: a nested
 * binder that reuses a forwarder key deactivates it for its subtree, and
 * a forwarder whose key is bound twice at top level registers nowhere
 * (fail closed), however the sibling binding is shaped -- a top-level key
 * count above one vetoes registration up front, so a mixed-shape duplicate
 * cannot leave a stale entry behind (such documents are rejected by
 * verification, and the pass refuses them independently).
 *
 * <p>Note [Bounded forwarder chains]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Only {@code reentrant}, non-dead-end closures register (an updatable,
 * single-entry, or dead-end wrapper carries sharing/dispatch semantics a
 * bare call-through would silently drop; see Note [Saturated tail call] in
 * {@code SaturatedTailCallPass}). Chain resolution is bounded by
 * {@link #MAX_CHAIN_HOPS}: memoised termini carry their hop distance, so a
 * chain longer than the bound resolves nowhere however its links were
 * visited first, and adversarial documents cannot force unbounded walks.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: census and resolution maps are pre-sized from
 * the binding/key counts, single-hop chains resolve with no visited set
 * or path list, and one document-wide scope (restored to its entry mark
 * per binding) replaces a fresh scope copy per binding. Every rewrite
 * decision is unchanged.
 */
public final class ForwarderCallThroughPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "forwarder-call-through";

  /** Rule name for match/rewrite statistics. */
  public static final String FORWARD_CALL = "forward-call";

  /** Profiling-agnostic cost centres a forwarder body may carry. */
  private static final Set<String> AGNOSTIC_CCS = Set.of("none", "dont-care");

  /**
   * Maximum forwarder-chain length collapsed in one document. Real wrapper
   * chains are a few hops; anything longer fails closed (calls kept) rather
   * than walking an adversarial chain. See Note [Bounded forwarder chains].
   */
  static final int MAX_CHAIN_HOPS = 32;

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
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    // See Note [Single-pass forwarder census]: one sweep collects the
    // external-target veto set and the top-level multiplicities, and
    // reports whether any application exists at all.
    // See Note [B3 Opt Pass Throughput]: census maps are pre-sized from
    // the top-level binding count so the sweep never resizes.
    Set<String> bound = new HashSet<>((doc.bindings().size() * 2) + 1);
    Map<String, Integer> topCounts = new HashMap<>((doc.bindings().size() * 2) + 1);
    boolean[] hasApp = new boolean[1];
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          // See Note [Forwarder call-through]: a key bound twice at top
          // level registers nowhere, however the sibling binding is
          // shaped. The count is taken up front because registration
          // returns early for non-forwarder shapes, before the
          // duplicate-entry guard below.
          bumpCount(topCounts, b.binder().id().key());
          collectKeys(b, bound, hasApp);
        }
      }
    }
    if (!hasApp[0]) {
      // No application node exists anywhere: no forwarder body (which is
      // an application) could register and no call site could collapse,
      // so registration would record zero matches. Return identically.
      return doc;
    }
    // See Note [Cross-binding terminus and tick-wrapped forwarder]: the
    // arity census of uniquely bound top-level closures, the only local
    // termini a chain may end at. Twice-bound keys are absent by the
    // count gate, so no later duplicate can stale an entry.
    Map<String, Integer> topArity = new HashMap<>((topCounts.size() * 2) + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String topKey = b.binder().id().key();
          if (topCounts.getOrDefault(topKey, 0) == 1 && b.rhs() instanceof Closure tc) {
            topArity.put(topKey, tc.args().size());
          }
        }
      }
    }
    // Pre-sized from the distinct top-level key count (see Note [B3 Opt
    // Pass Throughput]); the ambiguous set stays lazy (usually empty).
    Map<String, Target> forwarders = new HashMap<>((topCounts.size() * 2) + 1);
    Set<String> ambiguous = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          register(b, topCounts, forwarders, ambiguous, c);
        }
      }
    }
    // See Note [Forwarder call-through]: resolve every registered forwarder
    // transitively to its external terminus once, up front. Chains ending
    // at a local non-forwarder, arity-mismatched links, and (mutually)
    // recursive shapes resolve nowhere and rewrite nothing. The memo
    // doubles as the path-compression table (see Note [Memoized forwarder
    // terminus]), so shared suffixes are walked once per document, not
    // once per key.
    Map<String, Target> resolved = new HashMap<>((forwarders.size() * 2) + 1);
    for (String key : forwarders.keySet()) {
      Target terminus = resolveChain(key, forwarders, bound, topArity, resolved);
      if (terminus != null) {
        resolved.put(key, terminus);
      }
    }
    forwarders = resolved;
    if (forwarders.isEmpty()) {
      return doc;
    }
    // See Note [B3 Opt Pass Throughput]: one scope per document (not per
    // binding) plus pre-sized sweep lists; each binding restores the
    // scope to its mark so every binding still starts from the same
    // all-active map a fresh scope would carry.
    Scope scope = new Scope(forwarders);
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> src = g.binds();
        List<Bind> binds = null;
        boolean groupChanged = false;
        for (int i = 0, n = src.size(); i < n; i++) {
          Bind b = src.get(i);
          Bind nb = rewriteBind(c, b, scope);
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

  /*
   * Note [Single-pass forwarder census]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Registration needs the top-level key multiplicities (a twice-bound key
   * registers nowhere) plus every binder key in the document (a target is
   * external only when no binder carries its key). The census fuses both
   * into one top-level sweep instead of re-walking the bindings per
   * concern, and records whether any application node exists at all: a
   * document without one holds neither a forwarder body (which is an
   * application) nor a collapsible call site, so registration would record
   * zero matches and the pass returns the input identically without
   * building the resolution maps. The fused walk answers exactly what the
   * separate walks it replaces answered, so admission is unchanged.
   */

  /** Every binder key bound by one binding, including nested scopes. */
  private static void collectKeys(Bind b, Set<String> out, boolean[] hasApp) {
    out.add(b.binder().id().key());
    if (b.rhs() instanceof Closure cl) {
      // Formals bind too: a target that resolves to any enclosing formal
      // is a local reference, never an external import.
      List<Binder> formals = cl.args();
      for (int i = 0, n = formals.size(); i < n; i++) {
        out.add(formals.get(i).id().key());
      }
      collectExprKeys(cl.body(), out, hasApp);
    }
  }

  private static void collectExprKeys(Expr e, Set<String> out, boolean[] hasApp) {
    if (e instanceof App) {
      // See Note [Single-pass forwarder census]: any application rules out
      // the application-free fast exit. Its arguments are atomic, so there
      // is nothing deeper to visit.
      hasApp[0] = true;
      return;
    }
    if (e instanceof CaseE c) {
      if (c.binder() != null) {
        out.add(c.binder().id().key());
      }
      collectExprKeys(c.scrut(), out, hasApp);
      List<Alt> alts = c.alts();
      for (int i = 0, n = alts.size(); i < n; i++) {
        Alt a = alts.get(i);
        List<Binder> binders = a.binders();
        for (int j = 0, m = binders.size(); j < m; j++) {
          out.add(binders.get(j).id().key());
        }
        collectExprKeys(a.rhs(), out, hasApp);
      }
    } else if (e instanceof LetE l) {
      List<Bind> binds = l.binds();
      for (int i = 0, n = binds.size(); i < n; i++) {
        collectKeys(binds.get(i), out, hasApp);
      }
      collectExprKeys(l.body(), out, hasApp);
    } else if (e instanceof TickE t) {
      collectExprKeys(t.body(), out, hasApp);
    }
  }

  /**
   * One collapsible forwarder: the external target, its formal count, and
   * (on memoised termini only) the hop distance to that terminus. See Note
   * [Bounded forwarder chains].
   */
  private record Target(Ident fun, int arity, int hops, List<String> ticks) {}

  /*
   * Note [Let-wrapped forwarder body]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Two registered shapes widened for hot recursive workers, whose
   * forwarding stubs routinely carry a lazy workspace let or a dead
   * capture from an earlier specialization:
   * (1) Tick/let peel: ticks and lets peel together (bounded at 32
   *     layers) to the saturated application. A peeled let's binds are
   *     lazy and, because registration fails closed whenever the callee
   *     or any formal key is let-bound, unreferenced by the body, so
   *     they are never forced on the forwarded path and dropping the
   *     stub entry at a call site preserves exact evaluation. Ticks
   *     keep their outer-to-inner order on the {@link Target} and
   *     re-wrap the direct call, exactly as tick-wrapped bodies did.
   * (2) Unused captures: a non-empty {@code free} list no longer vetoes
   *     registration when no captured key is the callee — the body's
   *     only other references are the formals themselves, so every
   *     capture is dead on this path and the caller's environment is
   *     unaffected by skipping the stub. A callee that is itself a
   *     formal or a captured variable fails closed: naming it at the
   *     call site could capture the wrong binding.
   * Both shapes keep every other gate (reentrant, live, agnostic cost
   * centre, saturated in-order formals, unique top-level key, bounded
   * chain resolution) unchanged.
   */
  /**
   * Register one forwarder candidate. See Note [Forwarder call-through].
   * Anything that is not exactly {@code f x1..xn = g x1..xn} with the
   * formals passed unchanged and in order registers nothing; the target
   * may be external or a local forwarder (resolved transitively by {@link
   * #resolveChain}). Only top-level bindings register: nested
   * forwarder-shaped closures stay untouched (fail closed).
   */
  private static void register(Bind b, Map<String, Integer> topCounts,
      Map<String, Target> forwarders, Set<String> ambiguous, OptCtx ctx) {
    if (!(b.rhs() instanceof Closure cl)) {
      return;
    }
    if (cl.body() == null || cl.args().isEmpty()) {
      return;
    }
    // See Note [Bounded forwarder chains]: only reentrant, live closures
    // inline; updatable/single-entry/dead-end wrappers keep their calls.
    if (!"reentrant".equals(cl.update()) || cl.deadEnd()) {
      return;
    }
    if (!AGNOSTIC_CCS.contains(cl.ccs())) {
      return;
    }
    // See Note [Cross-binding terminus and tick-wrapped forwarder]: peel
    // tick layers (outermost first) off the body; the remaining shape must
    // be the exact saturated forwarder application. The ticks ride the
    // Target and re-wrap the collapsed call site.
    // See Note [Let-wrapped forwarder body]: let layers peel alongside
    // the ticks; their binder keys ride along for the fail-closed
    // callee/formal checks below. The peel is bounded so adversarial
    // nesting cannot force an unbounded walk (an unpeeled tick/let head
    // simply fails the App check that follows).
    Expr body = cl.body();
    List<String> ticks = List.of();
    Set<String> letKeys = null;
    for (int peel = 0; peel < 32; peel++) {
      if (body instanceof TickE tick) {
        if (ticks.isEmpty()) {
          ticks = new ArrayList<>(2);
        }
        ticks.add(tick.tick());
        body = tick.body();
        continue;
      }
      if (body instanceof LetE let) {
        if (letKeys == null) {
          letKeys = new HashSet<>();
        }
        for (Bind lb : let.binds()) {
          letKeys.add(lb.binder().id().key());
        }
        body = let.body();
        continue;
      }
      break;
    }
    if (!(body instanceof App app)) {
      return;
    }
    List<Binder> formals = cl.args();
    List<Arg> args = app.args();
    if (args.size() != formals.size()) {
      return;
    }
    for (int i = 0, n = formals.size(); i < n; i++) {
      if (!(args.get(i) instanceof VarArg v)) {
        return;
      }
      if (!v.id().key().equals(formals.get(i).id().key())) {
        return;
      }
    }
    Ident target = app.fun();
    if (target == null) {
      return;
    }
    String key = b.binder().id().key();
    if (target.key().equals(key)) {
      return;
    }
    // See Note [Let-wrapped forwarder body]: fail closed when a peeled
    // let binds the callee or any formal (the name at the call site would
    // be the let binder, not the formal/terminus), when the callee is a
    // formal itself, or when the callee is captured free (naming the
    // captured identity at a call site could bind the wrong value).
    // Captures the body never references are dead on this path and do
    // not veto registration.
    String targetKey = target.key();
    boolean badTarget = letKeys != null && letKeys.contains(targetKey);
    for (int i = 0, n = formals.size(); !badTarget && i < n; i++) {
      String fk = formals.get(i).id().key();
      badTarget = fk.equals(targetKey) || (letKeys != null && letKeys.contains(fk));
    }
    for (int i = 0, n = cl.free().size(); !badTarget && i < n; i++) {
      Ident fr = cl.free().get(i);
      badTarget = fr != null && fr.key().equals(targetKey);
    }
    if (badTarget) {
      return;
    }
    // See Note [Forwarder call-through]: a top-level key bound twice
    // registers nowhere, however the sibling is shaped.
    if (topCounts.getOrDefault(key, 0) > 1) {
      forwarders.remove(key);
      ambiguous.add(key);
      return;
    }
    if (ambiguous.contains(key) || forwarders.containsKey(key)) {
      // A key bound twice as a forwarder (or re-registered) is ambiguous:
      // drop it so no call site can pick the wrong target.
      forwarders.remove(key);
      ambiguous.add(key);
      return;
    }
    forwarders.put(key, new Target(target, formals.size(), 0, List.copyOf(ticks)));
    ctx.recordMatch(NAME, FORWARD_CALL);
  }

  /*
   * Note [Memoized forwarder terminus]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Chain resolution used to re-walk every chain from scratch for each
   * registered key: O(keys x chain) with one fresh visited set per
   * query. The per-document {@code resolved} map now doubles as the
   * memo table with path compression: a walk that reaches a memoized
   * link (or the external terminus) backfills every hop it traversed,
   * so shared suffixes are walked once per document, not once per key.
   * Single-hop chains (the common case) allocate only the small visited
   * set; the backfill path list stays null until a second hop exists.
   */
  /**
   * Resolve one registered forwarder transitively to its terminus: the
   * external target, or (see Note [Cross-binding terminus and
   * tick-wrapped forwarder]) a uniquely bound local top-level closure of
   * the same arity. See Note [Forwarder call-through]. Follows local hops
   * while the target key is itself a registered forwarder with the same
   * formal count (every hop applies the target to exactly the hop's
   * formals, so the count threads through unchanged); answers {@code null}
   * (fail closed) on a cycle, an arity-mismatched link, or a chain ending
   * at anything else local (a formal, a shadowed name, a twice-bound or
   * non-closure binding -- none of which registers or censuses). Tick
   * lists compose along the walk: each hop's own ticks stay outermost
   * relative to the hops below it.
   */
  private static Target resolveChain(
      String key, Map<String, Target> forwarders, Set<String> bound,
      Map<String, Integer> topArity, Map<String, Target> memo) {
    Target first = forwarders.get(key);
    if (first == null) {
      return null;
    }
    int arity = first.arity();
    Target memoHit = memo.get(key);
    if (memoHit != null) {
      if (memoHit.arity() != arity) {
        return null;
      }
      return memoHit;
    }
    // Single-hop fast path (the common case): the target is already an
    // external terminus or a censused local terminus, so no visited set or
    // path list is allocated. See Note [B3 Opt Pass Throughput]. Matches
    // the loop below exactly (empty path backfill is a no-op there). A
    // bound non-forwarder target that is no local terminus resolves
    // nowhere here exactly as the loop's terminal check answers.
    String firstKey = first.fun().key();
    if (!forwarders.containsKey(firstKey)) {
      boolean external = !bound.contains(firstKey);
      boolean local = !external && topArity.getOrDefault(firstKey, -1) == arity;
      if (!external && !local) {
        return null;
      }
      Target term = new Target(first.fun(), arity, 1, first.ticks());
      memo.put(key, term);
      return term;
    }
    Set<String> seen = new HashSet<>(8);
    List<String> path = null;
    List<List<String>> pathTicks = null;
    String cur = key;
    while (true) {
      Target hit = memo.get(cur);
      if (hit != null) {
        if (hit.arity() != arity) {
          return null;
        }
        // See Note [Bounded forwarder chains]: the memoised hop distance
        // plus the hops walked here must stay within the bound.
        int total = (path == null ? 0 : path.size()) + hit.hops();
        if (total > MAX_CHAIN_HOPS) {
          return null;
        }
        backfillTerminus(memo, path, pathTicks, hit.fun(), hit.arity(), total, hit.ticks());
        return new Target(hit.fun(), hit.arity(), total, composeTicks(pathTicks, hit.ticks()));
      }
      // Bail out of an unmemoised over-long walk after the bound (the
      // terminal checks below still enforce the exact total).
      if (path != null && path.size() > MAX_CHAIN_HOPS) {
        return null;
      }
      if (!seen.add(cur)) {
        return null;
      }
      Target t = forwarders.get(cur);
      if (t == null || t.arity() != arity) {
        return null;
      }
      String targetKey = t.fun().key();
      if (!forwarders.containsKey(targetKey)) {
        boolean external = !bound.contains(targetKey);
        boolean local = !external && topArity.getOrDefault(targetKey, -1) == arity;
        if (!external && !local) {
          return null;
        }
        int total = (path == null ? 0 : path.size()) + 1;
        Target term = new Target(t.fun(), arity, 1, t.ticks());
        memo.put(cur, term);
        if (total > MAX_CHAIN_HOPS) {
          return null;
        }
        backfillTerminus(memo, path, pathTicks, t.fun(), arity, total, t.ticks());
        return new Target(t.fun(), arity, total, composeTicks(pathTicks, t.ticks()));
      }
      if (path == null) {
        path = new ArrayList<>(4);
        pathTicks = new ArrayList<>(4);
      }
      path.add(cur);
      pathTicks.add(t.ticks());
      cur = targetKey;
    }
  }

  /** Concatenate walked hop ticks (outermost first) before a suffix. */
  private static List<String> composeTicks(List<List<String>> walked, List<String> suffix) {
    if (walked == null || walked.isEmpty()) {
      return suffix;
    }
    List<String> out = new ArrayList<>();
    for (List<String> hop : walked) {
      out.addAll(hop);
    }
    out.addAll(suffix);
    return List.copyOf(out);
  }

  /** The tick suffix one backfilled hop at {@code from} still owes. */
  private static List<String> suffixTicks(
      List<List<String>> pathTicks, int from, List<String> terminalTicks) {
    List<String> out = new ArrayList<>(terminalTicks);
    for (int i = pathTicks.size() - 1; i >= from; i--) {
      out.addAll(0, pathTicks.get(i));
    }
    return List.copyOf(out);
  }

  /** Backfill one resolved terminus over the hops that led to it. */
  private static void backfillTerminus(
      Map<String, Target> memo, List<String> path, List<List<String>> pathTicks,
      Ident fun, int arity, int totalHops, List<String> terminalTicks) {
    if (path == null) {
      return;
    }
    for (int i = 0, n = path.size(); i < n; i++) {
      memo.putIfAbsent(path.get(i),
          new Target(fun, arity, totalHops - i, suffixTicks(pathTicks, i, terminalTicks)));
    }
  }

  /**
   * Rewrite one binding's right-hand side with scope-tracked shadowing.
   * The shared document scope is restored to its entry mark so the next
   * binding starts from the same all-active map (see Note [B3 Opt Pass
   * Throughput]).
   */
  private static Bind rewriteBind(OptCtx ctx, Bind b, Scope scope) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    int mark = scope.mark();
    List<Binder> formals = cl.args();
    for (int i = 0, n = formals.size(); i < n; i++) {
      scope.shadow(formals.get(i).id().key());
    }
    // The forwarder's own formals shadow its key only when they collide;
    // the binding itself stays visible to recursive positions, but a
    // forwarder body never references its own key (self-loops never
    // register, and longer cycles resolve nowhere), so no self-rewrite can
    // arise. See Note [Forwarder call-through].
    Expr body = rewriteExpr(ctx, cl.body(), scope);
    scope.restore(mark);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Lexical scope: nested binders deactivate same-keyed forwarders. The
   * active map is pre-sized (see Note [B3 Opt Pass Throughput]); the
   * shadow stacks stay lazy (empty on the common shallow path).
   */
  private static final class Scope {
    private final Map<String, Target> active;
    private final List<String> pushed = new ArrayList<>();
    private final List<Target> saved = new ArrayList<>();

    Scope(Map<String, Target> forwarders) {
      active = new HashMap<>((forwarders.size() * 2) + 1);
      active.putAll(forwarders);
    }

    void shadow(String key) {
      pushed.add(key);
      saved.add(active.remove(key));
    }

    void restore(int mark) {
      while (pushed.size() > mark) {
        String key = pushed.remove(pushed.size() - 1);
        Target prev = saved.remove(saved.size() - 1);
        if (prev != null) {
          active.put(key, prev);
        }
      }
    }

    int mark() {
      return pushed.size();
    }

    Target lookup(String key) {
      return active.get(key);
    }
  }

  private static Expr rewriteExpr(OptCtx ctx, Expr e, Scope scope) {
    if (e instanceof App a) {
      Target target = scope.lookup(a.fun().key());
      // Saturation gate: only a call supplying exactly the forwarder's
      // formal count is the beta-redex the registration proved; under- or
      // over-saturated sites keep the local call (fail closed).
      if (target != null && a.args().size() == target.arity()) {
        ctx.recordRewrite(NAME, FORWARD_CALL);
        // See Note [Cross-binding terminus and tick-wrapped forwarder]:
        // re-wrap the direct call in the composed ticks, outermost first
        // (list order), so each tick fires exactly as the stub hop did.
        Expr direct = new App(target.fun(), a.args());
        List<String> ticks = target.ticks();
        for (int i = ticks.size() - 1; i >= 0; i--) {
          direct = new TickE(ticks.get(i), direct);
        }
        return direct;
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), scope);
      int mark = scope.mark();
      if (c.binder() != null) {
        scope.shadow(c.binder().id().key());
      }
      List<Alt> alts = null;
      List<Alt> caseAlts = c.alts();
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt alt = caseAlts.get(i);
        int altMark = scope.mark();
        List<Binder> altBinders = alt.binders();
        for (int j = 0, m = altBinders.size(); j < m; j++) {
          scope.shadow(altBinders.get(j).id().key());
        }
        Expr rhs = rewriteExpr(ctx, alt.rhs(), scope);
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
      // See Note [Progressive non-recursive shadowing]: a recursive
      // group's names scope over every right-hand side, so the group is
      // shadowed up front; a non-recursive group's right-hand sides see
      // only the outer scope plus earlier siblings, so each name is
      // shadowed exactly when its binding is entered. Shadowing early can
      // only suppress a rewrite, never misfire, so the progressive
      // discipline admits every sound collapse -- including multi-hop
      // chains whose links stay visible across nested non-recursive lets
      // -- while recursive groups keep the conservative all-up-front
      // treatment.
      if (l.rec()) {
        for (Bind b : l.binds()) {
          scope.shadow(b.binder().id().key());
        }
      }
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Bind nb = rewriteBindIn(ctx, b, scope);
        if (nb != b) {
          if (binds == null) {
            binds = new ArrayList<>(l.binds());
          }
          binds.set(i, nb);
        }
        if (!l.rec()) {
          scope.shadow(b.binder().id().key());
        }
      }
      Expr body = rewriteExpr(ctx, l.body(), scope);
      scope.restore(mark);
      if (binds == null && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr inner = rewriteExpr(ctx, t.body(), scope);
      if (inner == t.body()) {
        return e;
      }
      return new TickE(t.tick(), inner);
    }
    return e;
  }

  /**
   * Rewrite a nested binding with the group's names already shadowed. The
   * nested forwarder rule registers the binding from the outer collection
   * walk, so this only retargets its call sites.
   */
  private static Bind rewriteBindIn(OptCtx ctx, Bind b, Scope scope) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    int mark = scope.mark();
    List<Binder> formals = cl.args();
    for (int i = 0, n = formals.size(); i < n; i++) {
      scope.shadow(formals.get(i).id().key());
    }
    Expr body = rewriteExpr(ctx, cl.body(), scope);
    scope.restore(mark);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }
}
