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
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General staged-PAP completion ({@code "staged-pap-complete"}).
 *
 * <p>Completes a let-staged partial application into saturated direct calls:
 * {@code let p = F a1..ak in E[p b1..bm ..]} with {@code k + m == arity(F)}
 * becomes {@code E[F a1..ak b1..bm ..]} and the staging binding disappears.
 * Every completed site drops one {@code Pap} allocation plus its thunk
 * update traffic, and replaces the generic {@code Fun}/{@code Pap} apply
 * dispatch with the direct saturated call {@code Codegen} already lowers for
 * known functions. No benchmark, module, symbol, literal, or constant is
 * recognized anywhere: the rule is keyed only on binder keys, formal counts,
 * and expression shapes. See Note [Staged PAP completion].
 *
 * <p>Note [Staged PAP completion]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A staging binding is a non-recursive, non-{@code noEscape} {@code LetE}
 * member {@code p} with a non-exported binder whose right-hand side is a
 * zero-argument closure (any pure-allocation update marker: {@code
 * reentrant}, {@code updatable}, or {@code single-entry}; never {@code
 * jumped-to}, which is control flow, not a value) with a non-attributing
 * cost centre ({@code "none"}, {@code "dont-care"}, or {@code "current"})
 * whose body is exactly {@code App(F, pargs)} with {@code 0 <=
 * pargs.size() < arity(F)} (w293: a zero prefix is a plain alias
 * staging {@code let p = F in p a..}, completed by the same
 * exact-saturation splice with an empty prefix, and a zero-argument
 * spine step {@code let q = p in} peels the same way in
 * {@code resolveChain}; a bare value use of {@code p} still fails
 * closed because its site size {@code 0} differs from the proved
 * {@code need = arity(F) >= 1}). {@code "current"} must be accepted because
 * the frontend emits it on every closure of real documents, so gating on
 * the profiling-agnostic pair alone would leave the pass dead on real
 * input. It is sound: the staging right-hand side runs only on enter,
 * and entering under {@code "current"} attributes to the entering
 * (use-site) scope already, so completing the saturation there moves no
 * allocation across profiling scopes; only the eliminated thunk shell's
 * allocation site disappears, as with any float or copy transform. Any
 * other (future or named) cost centre still fails closed. The
 * callee {@code F} must be a same-document top-level closure with at least
 * one formal and {@code deadEnd == false} (its formal count is the exact
 * arity, read off the compiled binding itself, so the completed call is
 * saturated by construction; external callees fail closed because their
 * arity is not proved by a same-document binding). A completion site is
 * {@code App(p, rest)} with {@code pargs.size() + rest.size() ==
 * arity(F)}: entering the staging thunk only allocates the intermediate
 * {@code Pap} (partial arguments are atomic variables or literals, so no
 * user code runs), hence completing the saturation is unobservable and
 * removes the sharing obligation along with the allocation. Covered sites
 * may sit anywhere the binding dominates except under a nested {@link
 * Closure} body (splicing partial arguments there would change capture
 * lists, so those uses fail closed, exactly like the constructor-pass
 * satellite rule); case scrutinees, alternatives, nested lets, and
 * multi-use fans all complete. Anything else fails the whole binding
 * closed: a value use of {@code p} (bare {@code App(p, [])}, an argument
 * or constructor-field occurrence, a free-list mention), an
 * under/over-saturated completion, a partial argument or {@code rest}
 * mentioning {@code p} itself, a use under a nested closure or at a
 * different tick path (profiling-tick names from the root; the use path
 * always extends the definition path, so this is exactly the no-ticks-
 * in-between rule in name-precise form), any binder on the path
 * reusing the {@code p},
 * {@code F}, or partial-argument keys (the completed call must resolve to
 * the same bindings), an exported staging binder, a sibling of a
 * multi-bind group mentioning {@code p} or reusing the {@code F} /
 * partial-argument keys, and a self-named callee ({@code F == p}) all keep
 * the program unchanged with zero rewrites. Dropping the binding repairs
 * no capture list: completed sites reference only variables already
 * referenced in the same enclosing body, and no nested closure ever
 * referenced {@code p} (any such use vetoed the binding).
 *
 * <p>Multi-step chains ({@code let p = F a in let q = p b in q c}, the
 * {@code higher-order-pap} shape) resolve through {@code resolveChain}:
 * single-bind nested stagings of the current target along the direct
 * body spine peel into one flat prefix against the proved root callee,
 * gated by the same update/cost-centre/dead-end/export checks, the
 * strict {@code prefix < arity} bound at every step, and a
 * free-variable bound (no prefix variable names the callee or any spine
 * key; no dropped spine key is mentioned in the final body or by a
 * sibling). A spine candidate failing any gate fails the whole binding
 * closed. Sites then complete exactly as the single-step rule.
 *
 * <p>Complementary to {@code PapCoalesce} in {@code Codegen}, which fuses
 * only single-use spine nests through <em>unknown</em> callees (known
 * functions are refused there because only exact-arity calls are sound for
 * them): this pass proves the exact saturation from the same-document
 * callee binding, so it covers known callees, multi-use fans, and
 * off-spine sites that emission never fuses.
 *
 * <p>Note [Shared working scopes in staged-pap-complete]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The bottom-up rewrite, the mention probes, and the use walk thread
 * one shared scope set down each descent and add/remove each binder
 * around its subtree (dropping exactly the keys each level added, so
 * shadowing restores key for key), instead of copying the scope per
 * alternative, per let group, per binding, and per probe frame. The
 * tick path extends in place with add/remove around {@code TickE}
 * bodies. Every accept/refuse decision agrees with the old copying
 * walk on every input while the hot descents allocate only small
 * per-level add/remove records instead of one set per node. The use
 * walk's tick list was already a working copy; the rewrite's tick
 * path joins it here.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the census maps and the sweep/scratch
 * lists/sets are pre-sized from their known bounds, and the sweep bind
 * lists are lazy prefix-copies. Completion sites are collected as
 * {@code App} node identities and spliced in one descent
 * ({@link #spliceAll}), so a multi-site fan copies each ancestor once
 * instead of once per site along a recorded child-index path. Every
 * rewrite decision is unchanged.
 */
public final class StagedPapCompletePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "staged-pap-complete";

  /** Rule name for match/rewrite statistics. */
  public static final String PAP_COMPLETE = "pap-complete";

  @Override
  public String name() {
    return NAME;
  }

  /** Add one shadowing key; returns true when newly added (caller must drop it). */
  static boolean scopeAdd(Set<String> scope, String key) {
    return scope.add(key);
  }

  /** Drop one key added by {@link #scopeAdd} (no-op when it pre-existed). */
  static void scopeDrop(Set<String> scope, String key, boolean added) {
    if (added) {
      scope.remove(key);
    }
  }

  /** Push every binder key of {@code binders}; returns per-key added flags. */
  static boolean[] scopePushBinderKeys(Set<String> scope, List<Binder> binders) {
    boolean[] added = new boolean[binders.size()];
    for (int i = 0; i < binders.size(); i++) {
      added[i] = scopeAdd(scope, binders.get(i).id().key());
    }
    return added;
  }

  /** Pop keys pushed by {@link #scopePushBinderKeys}, in reverse. */
  static void scopePopBinderKeys(Set<String> scope, List<Binder> binders, boolean[] added) {
    for (int i = binders.size() - 1; i >= 0; i--) {
      scopeDrop(scope, binders.get(i).id().key(), added[i]);
    }
  }

  /** Push every bind key of {@code binds}; returns per-key added flags. */
  static boolean[] scopePushBinds(Set<String> scope, List<Bind> binds) {
    boolean[] added = new boolean[binds.size()];
    for (int i = 0; i < binds.size(); i++) {
      added[i] = scopeAdd(scope, binds.get(i).binder().id().key());
    }
    return added;
  }

  /** Pop keys pushed by {@link #scopePushBinds}, in reverse. */
  static void scopePopBinds(Set<String> scope, List<Bind> binds, boolean[] added) {
    for (int i = binds.size() - 1; i >= 0; i--) {
      scopeDrop(scope, binds.get(i).binder().id().key(), added[i]);
    }
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    Map<String, Integer> arities = topArities(doc);
    if (arities.isEmpty()) {
      return doc;
    }
    // Pre-sized sweep list; per-group bind lists are lazy prefix-copies
    // (see Note [B3 Opt Pass Throughput]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> src = g.binds();
        List<Bind> binds = null;
        boolean groupChanged = false;
        for (int i = 0, n = src.size(); i < n; i++) {
          Bind b = src.get(i);
          Bind nb = rewriteTop(c, arities, b);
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

  /**
   * Exact arities of unambiguous same-document top-level function closures.
   * See Note [Staged PAP completion]: only a binding in the document proves
   * its own arity; duplicate keys register nowhere (fail closed).
   */
  private static Map<String, Integer> topArities(Doc doc) {
    // Pre-sized from the top-level binding/counts sizes (see Note [B3 Opt
    // Pass Throughput]).
    Map<String, Integer> counts = new HashMap<>((doc.bindings().size() * 2) + 1);
    Map<String, Bind> single = new HashMap<>((doc.bindings().size() * 2) + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String key = b.binder().id().key();
          counts.merge(key, 1, Integer::sum);
          single.put(key, b);
        }
      }
    }
    Map<String, Integer> out = new HashMap<>((counts.size() * 2) + 1);
    for (Map.Entry<String, Integer> e : counts.entrySet()) {
      if (e.getValue() != 1) {
        continue;
      }
      Bind b = single.get(e.getKey());
      if (b.rhs() instanceof Closure cl && !cl.args().isEmpty() && !cl.deadEnd()) {
        out.put(e.getKey(), cl.args().size());
      }
    }
    return out;
  }

  /** Rewrite one top-level binding's body bottom-up. */
  private static Bind rewriteTop(OptCtx ctx, Map<String, Integer> arities, Bind b) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
    Set<String> above = new HashSet<>((cl.args().size() * 2) + 1);
    for (Binder a : cl.args()) {
      above.add(a.id().key());
    }
    // Mutable working tick path: TickE bodies extend it in place (see
    // Note [Shared working scopes in staged-pap-complete]).
    Expr body = rewriteExpr(ctx, arities, cl.body(), new ArrayList<>(), above);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Bottom-up expression rewrite; profiling-tick names from the root are
   * tracked for the tick-path gate (see Note [Staged PAP completion]).
   */
  private static Expr rewriteExpr(OptCtx ctx, Map<String, Integer> arities, Expr e,
      List<String> ticks, Set<String> above) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, arities, c.scrut(), ticks, above);
      // See Note [Shared working scopes in staged-pap-complete]: one
      // shared scope for the whole case.
      boolean addedCb = scopeAdd(above, c.binder().id().key());
      List<Alt> alts = null;
      try {
        for (int i = 0; i < c.alts().size(); i++) {
          Alt alt = c.alts().get(i);
          boolean[] addedAlt = scopePushBinderKeys(above, alt.binders());
          Expr rhs;
          try {
            rhs = rewriteExpr(ctx, arities, alt.rhs(), ticks, above);
          } finally {
            scopePopBinderKeys(above, alt.binders(), addedAlt);
          }
          if (rhs != alt.rhs()) {
            if (alts == null) {
              alts = new ArrayList<>(c.alts());
            }
            alts.set(i, new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
          }
        }
      } finally {
        scopeDrop(above, c.binder().id().key(), addedCb);
      }
      if (scrut == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Recursive right-hand sides see the group keys; non-recursive
      // ones see the incoming set — the same split the old
      // rhsScope/scopeWithFormals copies described, without copying.
      boolean[] rhsAdded = l.rec() ? scopePushBinds(above, l.binds()) : null;
      List<Bind> binds = null;
      try {
        for (int i = 0; i < l.binds().size(); i++) {
          Bind b = l.binds().get(i);
          Bind nb = rewriteBind(ctx, arities, b, ticks, above);
          if (nb != b) {
            if (binds == null) {
              binds = new ArrayList<>(l.binds());
            }
            binds.set(i, nb);
          }
        }
      } finally {
        if (rhsAdded != null) {
          scopePopBinds(above, l.binds(), rhsAdded);
        }
      }
      List<Bind> cur = binds == null ? l.binds() : List.copyOf(binds);
      boolean[] bodyAdded = scopePushBinds(above, l.binds());
      Expr body;
      try {
        body = rewriteExpr(ctx, arities, l.body(), ticks, above);
      } finally {
        scopePopBinds(above, l.binds(), bodyAdded);
      }
      LetE rebuilt = (binds != null || body != l.body())
          ? new LetE(l.noEscape(), l.rec(), cur, body) : l;
      Expr out = tryCompleteGroup(ctx, arities, rebuilt, ticks, above);
      return out == null ? rebuilt : out;
    }
    if (e instanceof TickE t) {
      // The tick path extends in place; every exit restores the entry
      // content, so nested ticks cost no per-node list copies.
      ticks.add(t.tick());
      Expr inner;
      try {
        inner = rewriteExpr(ctx, arities, t.body(), ticks, above);
      } finally {
        ticks.remove(ticks.size() - 1);
      }
      if (inner == t.body()) {
        return e;
      }
      return new TickE(t.tick(), inner);
    }
    return e;
  }

  /** Rewrite one nested binding's right-hand side. */
  private static Bind rewriteBind(OptCtx ctx, Map<String, Integer> arities, Bind b,
      List<String> ticks, Set<String> above) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    if (cl.args().isEmpty()) {
      Expr body = rewriteExpr(ctx, arities, cl.body(), ticks, above);
      if (body == cl.body()) {
        return b;
      }
      return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
          cl.typeReps(), cl.deadEnd()));
    }
    // Formals push onto the shared scope for the body, then restore —
    // the same contents the old scopeWithFormals copy described.
    boolean[] added = scopePushBinderKeys(above, cl.args());
    Expr body;
    try {
      body = rewriteExpr(ctx, arities, cl.body(), ticks, above);
    } finally {
      scopePopBinderKeys(above, cl.args(), added);
    }
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Try every staging member of one (already bottom-up rewritten) let
   * group. See Note [Staged PAP completion]. Returns the replacement
   * expression (a {@link LetE} with members dropped, or the bare body when
   * the group dissolves), or null when no member completes.
   */
  private static Expr tryCompleteGroup(
      OptCtx ctx, Map<String, Integer> arities, LetE let, List<String> ticks,
      Set<String> above) {
    if (let.rec() || let.noEscape()) {
      return null;
    }
    Expr cur = let;
    for (Bind b : let.binds()) {
      if (!(cur instanceof LetE cl)) {
        break;
      }
      Expr next = tryCompleteOne(ctx, arities, cl, b, ticks, above);
      if (next != null) {
        cur = next;
      }
    }
    return cur == let ? null : cur;
  }

  /**
   * Complete one staging member across its whole group. Returns the
   * replacement expression (a {@link LetE} with the member dropped, or the
   * bare body when the group dissolves), or null when the member fails any
   * gate. See Note [Staged PAP completion].
   */
  private static Expr tryCompleteOne(
      OptCtx ctx, Map<String, Integer> arities, LetE let, Bind b, List<String> ticks,
      Set<String> above) {
    if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
      return null;
    }
    if (!("reentrant".equals(c.update()) || "updatable".equals(c.update())
        || "single-entry".equals(c.update()))) {
      return null;
    }
    // See Note [Staged PAP completion]: only non-attributing cost
    // centres; "current" is the production spelling on real documents.
    if (!("none".equals(c.ccs()) || "dont-care".equals(c.ccs())
        || "current".equals(c.ccs()))) {
      return null;
    }
    if (b.binder().exported()) {
      return null;
    }
    if (!(c.body() instanceof App inner)) {
      return null;
    }
    String target = b.binder().id().key();
    String funKey = inner.fun().key();
    if (funKey.equals(target)) {
      return null;
    }
    // An enclosing binder reusing the callee key would make the completed
    // call resolve to the wrong binding; the target key itself is harmless
    // (the staging let shadows it) and partial keys keep their binding
    // (they only move within the dominated region).
    if (above.contains(funKey)) {
      return null;
    }
    Integer arity = arities.get(funKey);
    if (arity == null || inner.args().size() >= arity) {
      return null;
    }
    int need = arity - inner.args().size();
    // Partial arguments are atomic by construction, but they must not stage
    // the target itself (dropping the binding would dangle the splice).
    for (Arg a : inner.args()) {
      if (a instanceof VarArg v && v.id().key().equals(target)) {
        return null;
      }
    }
    // Pre-sized from the partial-argument count (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> pargVars = new HashSet<>((inner.args().size() * 2) + 1);
    for (Arg a : inner.args()) {
      if (a instanceof VarArg v) {
        pargVars.add(v.id().key());
      }
    }
    // Sibling gate for multi-bind groups: no sibling may mention the
    // target, and no sibling key may collide with the callee or partial
    // keys (the body scope the splice lands in also binds the siblings).
    // Pre-sized from the group size (see Note [B3 Opt Pass Throughput]).
    Set<String> sibKeys = new HashSet<>((let.binds().size() * 2) + 1);
    for (Bind sib : let.binds()) {
      if (sib != b) {
        sibKeys.add(sib.binder().id().key());
      }
    }
    if (sibKeys.contains(target) || sibKeys.contains(funKey)) {
      return null;
    }
    for (String p : pargVars) {
      if (sibKeys.contains(p)) {
        return null;
      }
    }
    for (Bind sib : let.binds()) {
      if (sib != b && siblingMentions(sib, target)) {
        return null;
      }
    }
    // Multi-step chains: peel single-bind nested stagings of the current
    // target ({@code let q = p args in}) into one flat prefix against the
    // root callee. See Note [Staged PAP completion].
    ChainRes chain = resolveChain(let.body(), target, inner.args(), arity, funKey);
    if (chain == null) {
      return null;
    }
    String chainTarget = chain.target();
    List<Arg> chainPrefix = List.copyOf(chain.prefix());
    need = arity - chainPrefix.size();
    if (need < 1) {
      return null;
    }
    pargVars = new HashSet<>((chainPrefix.size() * 2) + 1);
    for (Arg a : chainPrefix) {
      if (a instanceof VarArg v) {
        pargVars.add(v.id().key());
      }
    }
    if (sibKeys.contains(chainTarget)) {
      return null;
    }
    for (String dropped : chain.dropped()) {
      if (sibKeys.contains(dropped) || mentions(chain.body(), dropped, new HashSet<>())) {
        return null;
      }
    }
    for (String p : pargVars) {
      if (sibKeys.contains(p)) {
        return null;
      }
    }
    target = chainTarget;
    ctx.recordMatch(NAME, PAP_COMPLETE);
    Occurs occ = collectUses(chain.body(), target, funKey, pargVars, need, ticks);
    if (occ == null || occ.sites().isEmpty()) {
      return null;
    }
    Map<App, App> replacements = new IdentityHashMap<>();
    for (App site : occ.sites()) {
      List<Arg> args = new ArrayList<>(chainPrefix.size() + site.args().size());
      args.addAll(chainPrefix);
      args.addAll(site.args());
      replacements.put(site, new App(inner.fun(), List.copyOf(args)));
    }
    Expr body = spliceAll(chain.body(), replacements);
    for (int i = 0; i < occ.sites().size(); i++) {
      ctx.recordRewrite(NAME, PAP_COMPLETE);
    }
    // Pre-sized: every sibling survives (see Note [B3 Opt Pass Throughput]).
    List<Bind> rest = new ArrayList<>(let.binds().size());
    for (Bind sib : let.binds()) {
      if (sib != b) {
        rest.add(sib);
      }
    }
    if (rest.isEmpty()) {
      return body;
    }
    return new LetE(let.noEscape(), let.rec(), List.copyOf(rest), body);
  }

  /** One resolved PAP chain: flat prefix, final staging key, dropped keys. */
  private record ChainRes(Expr body, String target, List<Arg> prefix, List<String> dropped) {}

  /**
   * Peel a multi-step staging spine directly under {@code body}:
   * {@code let q1 = p a.. in let q2 = q1 b.. in E} resolves to the flat
   * prefix {@code a.. ++ b..} against the root callee with final target
   * {@code q2} and body {@code E}. Only single-bind, non-recursive,
   * non-{@code noEscape} lets at the same tick path (no {@code TickE}
   * crossed: the spine is direct body nesting) whose bind passes the
   * staging gates of Note [Staged PAP completion] peel; a spine bind
   * naming the current target but failing any gate fails the whole
   * chain closed (null) rather than stopping, since its use would
   * otherwise dangle. Arity bound: the flat prefix stays strictly below
   * {@code arity} at every step (the completion site must still supply
   * at least one argument). Free-variable bound: no prefix variable may
   * name the root callee, any staging key on the spine, or its own step
   * key, so dropping every spine binding below rebinds nothing.
   */
  private static ChainRes resolveChain(Expr body, String target, List<Arg> prefix,
      int arity, String funKey) {
    List<Arg> flat = new ArrayList<>(prefix);
    List<String> dropped = new ArrayList<>();
    Set<String> spineKeys = new HashSet<>();
    spineKeys.add(funKey);
    spineKeys.add(target);
    String cur = target;
    Expr curBody = body;
    while (curBody instanceof LetE nl && !nl.rec() && !nl.noEscape()
        && nl.binds().size() == 1) {
      Bind nb = nl.binds().get(0);
      if (!(nb.rhs() instanceof Closure nc) || !nc.args().isEmpty()
          || !(nc.body() instanceof App ninner)
          || !ninner.fun().key().equals(cur)) {
        break;
      }
      // A spine candidate for the current target: every gate must hold.
      String qKey = nb.binder().id().key();
      if (nb.binder().exported() || nc.deadEnd() || spineKeys.contains(qKey)
          || flat.size() + ninner.args().size() >= arity
          || !("reentrant".equals(nc.update()) || "updatable".equals(nc.update())
              || "single-entry".equals(nc.update()))
          || !("none".equals(nc.ccs()) || "dont-care".equals(nc.ccs())
              || "current".equals(nc.ccs()))) {
        return null;
      }
      for (Arg a : ninner.args()) {
        if (a instanceof VarArg v && (spineKeys.contains(v.id().key())
            || v.id().key().equals(qKey))) {
          return null;
        }
      }
      dropped.add(cur);
      flat.addAll(ninner.args());
      spineKeys.add(qKey);
      cur = qKey;
      curBody = nl.body();
    }
    // Prefix variables from the first step must also clear later keys.
    for (Arg a : flat) {
      if (a instanceof VarArg v && spineKeys.contains(v.id().key())
          && !v.id().key().equals(funKey)) {
        return null;
      }
    }
    for (Arg a : flat) {
      if (a instanceof VarArg v && v.id().key().equals(funKey)) {
        return null;
      }
    }
    return new ChainRes(curBody, cur, List.copyOf(flat), List.copyOf(dropped));
  }

  /** True when the sibling's right-hand side or capture list names {@code key}. */

  private static boolean siblingMentions(Bind sib, String key) {
    Rhs rhs = sib.rhs();
    if (rhs instanceof Closure cl) {
      for (Ident f : cl.free()) {
        if (f != null && key.equals(f.key())) {
          return true;
        }
      }
      return mentions(cl.body(), key, new HashSet<>());
    }
    if (rhs instanceof ConRhs cr) {
      for (Arg a : cr.args()) {
        if (a instanceof VarArg v && v.id() != null && key.equals(v.id().key())) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when {@code key} occurs free in {@code e} (shadow-aware). */
  private static boolean mentions(Expr e, String key, Set<String> shadowed) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(key)) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof CaseE ce) {
      if (mentions(ce.scrut(), key, shadowed)) {
        return true;
      }
      // See Note [Shared working scopes in staged-pap-complete]: one
      // shared probe set for the whole case.
      boolean addedCb = scopeAdd(shadowed, ce.binder().id().key());
      try {
        for (Alt a : ce.alts()) {
          boolean[] addedAlt = scopePushBinderKeys(shadowed, a.binders());
          boolean hit;
          try {
            hit = mentions(a.rhs(), key, shadowed);
          } finally {
            scopePopBinderKeys(shadowed, a.binders(), addedAlt);
          }
          if (hit) {
            return true;
          }
        }
        return false;
      } finally {
        scopeDrop(shadowed, ce.binder().id().key(), addedCb);
      }
    }
    if (e instanceof LetE l) {
      boolean[] rhsAdded = l.rec() ? scopePushBinds(shadowed, l.binds()) : null;
      try {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            boolean[] argAdded = scopePushBinderKeys(shadowed, cl.args());
            boolean hit;
            try {
              hit = mentions(cl.body(), key, shadowed);
            } finally {
              scopePopBinderKeys(shadowed, cl.args(), argAdded);
            }
            if (hit) {
              return true;
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
                  && v.id().key().equals(key)) {
                return true;
              }
            }
          }
        }
      } finally {
        if (rhsAdded != null) {
          scopePopBinds(shadowed, l.binds(), rhsAdded);
        }
      }
      boolean[] bodyAdded = scopePushBinds(shadowed, l.binds());
      try {
        return mentions(l.body(), key, shadowed);
      } finally {
        scopePopBinds(shadowed, l.binds(), bodyAdded);
      }
    }
    if (e instanceof TickE t) {
      return mentions(t.body(), key, shadowed);
    }
    return false;
  }

  /** Completion sites as {@code App} node identities in the let body. */
  private record Occurs(List<App> sites) {}

  /**
   * Collect every completion site for {@code target} in the let body.
   * Returns null when any gate fails (value use, arity mismatch, capture
   * risk, tick crossing, shadowing). See Note [Staged PAP completion].
   */
  private static Occurs collectUses(Expr body, String target, String funKey,
      Set<String> pargVars, int need, List<String> letTicks) {
    List<App> sites = new ArrayList<>();
    // The working tick path starts as a copy of the definition path and is
    // extended in place (add/remove around TickE bodies), so nested ticks
    // cost no per-node list copies; every exit restores the entry content.
    if (!collectInto(body, target, funKey, pargVars, need, letTicks,
        new ArrayList<>(letTicks),
        new HashSet<>(), false, sites)) {
      return null;
    }
    return new Occurs(List.copyOf(sites));
  }

  /**
   * Depth-first use walk. Completion sites are recorded by node identity
   * for the single-descent splice ({@link #spliceAll}). Closure bodies
   * are never descended for rewriting (any target mention there, free
   * list included, fails closed); sibling and nested-closure
   * right-hand sides are scanned veto-only by the caller. The tick path
   * (profiling-tick names from the root) must match the definition path
   * exactly at every completion site, so tick-wrapped sites stay in
   * their own profiling scope.
   */
  private static boolean collectInto(Expr e, String target, String funKey, Set<String> pargVars,
      int need, List<String> defTicks, List<String> ticks, Set<String> shadowed,
      boolean underClosure, List<App> sites) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(target)) {
        // Exact saturation only: the splice concatenates the partial and
        // rest arguments, so any other arity fails closed.
        if (underClosure || !ticks.equals(defTicks) || shadowsAny(shadowed, funKey, pargVars)
            || a.args().size() != need) {
          return false;
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(target)) {
            return false;
          }
        }
        sites.add(a);
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(target)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(target)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(target)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof CaseE ce) {
      boolean ok = collectInto(ce.scrut(), target, funKey, pargVars, need, defTicks, ticks,
          shadowed, underClosure, sites);
      if (!ok) {
        return false;
      }
      if (shadowed.contains(ce.binder().id().key())) {
        // The binder key is already bound above: occurrences below denote
        // the shadowing binders, but a free target mention would still
        // denote the staging binding, so fail closed on any mention.
        if (mentions(ce.scrut(), target, shadowed)) {
          return false;
        }
        for (Alt a : ce.alts()) {
          // The copy below held the shadowed case binder plus the alt
          // binders; the shared set gains and drops the same keys.
          boolean addedCbInner = scopeAdd(shadowed, ce.binder().id().key());
          boolean[] addedAltInner = scopePushBinderKeys(shadowed, a.binders());
          boolean hit;
          try {
            hit = mentions(a.rhs(), target, shadowed);
          } finally {
            scopePopBinderKeys(shadowed, a.binders(), addedAltInner);
            scopeDrop(shadowed, ce.binder().id().key(), addedCbInner);
          }
          if (hit) {
            return false;
          }
        }
        return true;
      }
      boolean shadowHit = ce.binder().id().key().equals(target)
          || ce.binder().id().key().equals(funKey) || pargVars.contains(ce.binder().id().key());
      if (shadowHit) {
        // The case binder shadows a completion key: no site below can
        // complete, and any target mention below denotes the shadow.
        // Fail closed when the target is mentioned; otherwise skip.
        return !mentionsSubtree(ce, target, shadowed);
      }
      // The case binder is neither bound above nor sensitive: it pushes
      // once for the whole case (the old inner copy), alternatives push
      // their binders per alternative (the old altScope copies).
      boolean addedCbWalk = scopeAdd(shadowed, ce.binder().id().key());
      try {
        for (int i = 0; i < ce.alts().size(); i++) {
          Alt alt = ce.alts().get(i);
          boolean altShadow = false;
          for (Binder bd : alt.binders()) {
            if (bd.id().key().equals(target) || bd.id().key().equals(funKey)
                || pargVars.contains(bd.id().key())) {
              altShadow = true;
              break;
            }
          }
          boolean[] addedAltWalk = scopePushBinderKeys(shadowed, alt.binders());
          boolean altOk;
          try {
            if (altShadow) {
              altOk = !mentions(alt.rhs(), target, shadowed);
            } else {
              altOk = collectInto(alt.rhs(), target, funKey, pargVars, need, defTicks, ticks,
                  shadowed, underClosure, sites);
            }
          } finally {
            scopePopBinderKeys(shadowed, alt.binders(), addedAltWalk);
          }
          if (!altOk) {
            return false;
          }
        }
        return true;
      } finally {
        scopeDrop(shadowed, ce.binder().id().key(), addedCbWalk);
      }
    }
    if (e instanceof LetE l) {
      // Nested right-hand sides are veto-scanned (never rewritten here):
      // a target mention under a nested closure fails the binding closed.
      boolean[] rhsAdded = l.rec() ? scopePushBinds(shadowed, l.binds()) : null;
      try {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            for (Ident f : cl.free()) {
              if (f != null && !shadowed.contains(f.key()) && f.key().equals(target)) {
                return false;
              }
            }
            boolean[] argAdded = scopePushBinderKeys(shadowed, cl.args());
            boolean hit;
            try {
              hit = mentionsTargetAllowingSites(cl.body(), target, shadowed);
            } finally {
              scopePopBinderKeys(shadowed, cl.args(), argAdded);
            }
            if (hit) {
              return false;
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
                  && v.id().key().equals(target)) {
                return false;
              }
            }
          }
        }
      } finally {
        if (rhsAdded != null) {
          scopePopBinds(shadowed, l.binds(), rhsAdded);
        }
      }
      boolean[] bodyAdded = scopePushBinds(shadowed, l.binds());
      try {
        for (Bind b : l.binds()) {
          String k = b.binder().id().key();
          if (k.equals(target) || k.equals(funKey) || pargVars.contains(k)) {
            // A nested binder shadows a completion key over the body below:
            // fail closed when the target is still mentioned there.
            if (mentions(l.body(), target, shadowed)) {
              return false;
            }
            return true;
          }
        }
        return collectInto(l.body(), target, funKey, pargVars, need, defTicks, ticks,
            shadowed, underClosure, sites);
      } finally {
        scopePopBinds(shadowed, l.binds(), bodyAdded);
      }
    }
    if (e instanceof TickE t) {
      ticks.add(t.tick());
      boolean ok = collectInto(t.body(), target, funKey, pargVars, need, defTicks,
          ticks, shadowed, underClosure, sites);
      ticks.remove(ticks.size() - 1);
      return ok;
    }
    return true;
  }

  private static boolean shadowsAny(Set<String> shadowed, String funKey, Set<String> pargVars) {
    if (shadowed.contains(funKey)) {
      return true;
    }
    for (String p : pargVars) {
      if (shadowed.contains(p)) {
        return true;
      }
    }
    return false;
  }


  /**
   * True when the nested closure body mentions the target at all (sites
   * and value uses alike): anything under a nested closure fails closed,
   * so no distinction is needed here.
   */
  private static boolean mentionsTargetAllowingSites(Expr e, String target, Set<String> shadowed) {
    return mentions(e, target, shadowed);
  }

  /**
   * True when the case subtree mentions the target under the given
   * scope. The case binder and alt binders push onto the shared probe
   * set (the same contents the old inner/alt copies described) and
   * restore on exit.
   */
  private static boolean mentionsSubtree(CaseE ce, String target, Set<String> shadowed) {
    if (mentions(ce.scrut(), target, shadowed)) {
      return true;
    }
    boolean addedCb = scopeAdd(shadowed, ce.binder().id().key());
    try {
      for (Alt a : ce.alts()) {
        boolean[] addedAlt = scopePushBinderKeys(shadowed, a.binders());
        boolean hit;
        try {
          hit = mentions(a.rhs(), target, shadowed);
        } finally {
          scopePopBinderKeys(shadowed, a.binders(), addedAlt);
        }
        if (hit) {
          return true;
        }
      }
      return false;
    } finally {
      scopeDrop(shadowed, ce.binder().id().key(), addedCb);
    }
  }

  /**
   * Splice every completion site in one descent: each recorded {@code
   * App(target, rest)} node (by identity, see {@link #collectInto})
   * becomes its prebuilt {@code App(fun, prefix ++ rest)}. Sites are
   * never under a nested closure (collection fails closed there), so
   * no capture repair is needed; untouched subtrees keep their
   * references, and each ancestor is copied at most once however many
   * sites the fan contains.
   */
  private static Expr spliceAll(Expr e, Map<App, App> replacements) {
    if (e == null) {
      return null;
    }
    App replacement = replacements.get(e);
    if (replacement != null) {
      return replacement;
    }
    if (e instanceof CaseE c) {
      Expr scrut = spliceAll(c.scrut(), replacements);
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt alt = c.alts().get(i);
        Expr rhs = spliceAll(alt.rhs(), replacements);
        if (rhs != alt.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
        }
      }
      if (scrut == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = null;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          Expr body = spliceAll(cl.body(), replacements);
          if (body != cl.body()) {
            if (binds == null) {
              binds = new ArrayList<>(l.binds());
            }
            binds.set(i, new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
                cl.args(), body, cl.typeReps(), cl.deadEnd())));
          }
        }
      }
      Expr body = spliceAll(l.body(), replacements);
      if (binds == null && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr inner = spliceAll(t.body(), replacements);
      return inner == t.body() ? e : new TickE(t.tick(), inner);
    }
    return e;
  }
}
