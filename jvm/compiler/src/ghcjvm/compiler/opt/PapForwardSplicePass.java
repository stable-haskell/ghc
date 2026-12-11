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
 * General staged-PAP forward splice ({@code "pap-forward-splice"}).
 *
 * <p>A let-staged partial application whose only use forwards extra
 * arguments to it splices the staged arguments into the forwarding call:
 * {@code let f = F a1..ak in E[.. App(f, b1..bm) ..]} with {@code m >= 1}
 * becomes {@code E[.. App(F, a1..ak b1..bm) ..]} and the staging binding
 * disappears. Every spliced site drops one {@code Pap} allocation plus its
 * update traffic, and routes the application through the same entry points
 * {@link ghcjvm.compiler.Codegen} already lowers for the fused shape
 * (saturated import-direct calls for external callees, exact-arity direct
 * calls for proven-saturated local callees, combined unknown-apply entry
 * points otherwise) instead of the generic staging-thunk apply. No
 * benchmark, module, symbol, literal, or constant is recognized anywhere:
 * the rule is keyed only on binder keys, formal counts, update markers,
 * cost centres, tick paths, and expression shapes.
 * See Note [Pap-forward splice].
 *
 * <p>Note [Pap-forward splice]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A staging binding is a non-recursive, non-{@code noEscape} {@link LetE}
 * member {@code f} with a non-exported binder whose right-hand side is a
 * zero-argument closure (any pure-allocation update marker: {@code
 * reentrant}, {@code updatable}, or {@code single-entry}; never {@code
 * jumped-to}, which is control flow, not a value) with a non-attributing
 * cost centre ({@code "none"}, {@code "dont-care"}, or {@code "current"})
 * whose body is exactly {@code App(F, pargs)}. {@code "current"} must be
 * accepted because the frontend emits it on every closure of real
 * documents (boot-archive survey: it is the only cost centre in
 * production output; {@code "none"}/{@code "dont-care"} occur only in
 * synthesized fixtures), so gating on the profiling-agnostic pair alone
 * would leave the pass dead on real input. It is sound: the staging
 * right-hand side runs only on enter, and the single permitted forwarding
 * use is that sole enter at the same tick path, so the fused {@code Pap}
 * allocates in the identical dynamic profiling scope the staged enter
 * already ran in; only the eliminated thunk shell's allocation site
 * disappears, as with any float or copy transform. Any other (future or
 * named) cost centre still fails closed. The callee {@code F} may be any binding entity
 * (same-document function, enclosing formal, or external import): unlike
 * {@link StagedPapCompletePass} this pass never completes the call, so no
 * arity is proved and none is needed. Fusing {@code App(f, fargs)} into
 * {@code App(F, pargs ++ fargs)} preserves the exact evaluation order and
 * arity/thunk/oversaturation semantics of sequential application: both
 * applications are pure variable/literal applications (JSTG {@link Arg}s
 * are variables or literals by grammar, so entering the staging closure
 * only allocates the intermediate {@code Pap} and runs no user code), and
 * the fused call goes through the same apply entry points whose combined
 * semantics match sequential application exactly (the {@code PapCoalesce}
 * discipline in {@code Codegen}, which fuses the same pair on nested
 * {@code LetE} spines but never reaches uses inside nested closure
 * bodies). For a same-document known callee the fused argument count must
 * equal the proved formal count exactly (only exact-arity calls are sound
 * for known callees, whose lowering is unchecked); anything else fails the
 * whole binding closed. A same-document dead-end callee fails closed (a
 * completed bottom call diverges where the staging allocation terminates,
 * and only exact-arity reasoning could tell them apart); external callees
 * carry no dead-end proof, and the fused apply matches the staged apply
 * for them regardless.
 *
 * <p>A forwarding use is {@code App(f, fargs)} with {@code fargs} non-empty
 * (a bare {@code App(f, [])} or a bare variable occurrence is a value use:
 * entering the staging thunk, not forwarding through it, so splicing it
 * would only inline the allocation). Every forwarding use (one, or a
 * whole fan) must splice and zero value uses may exist in its whole dominated region
 * (sibling right-hand sides, nested lets, case scrutinees and alternatives,
 * and tick bodies are all counted uniformly). The use may sit anywhere an
 * expression may, including inside a nested closure body (the staged
 * predicate shape: the staging application lives in an enclosing loop
 * while its single forwarding use lives inside the wrapper passed to an
 * external consumer): unlike {@link
 * StagedPapCompletePass}, which fails uses under nested closures closed
 * because splicing would change capture lists, this pass repairs
 * <em>every</em> enclosing closure's {@code free} list on the
 * definition-to-use path exactly (drop the staging key, add the fused
 * call's staged-argument and callee keys that are local and neither that
 * closure's formals nor already present), so {@link JstgVerify} scope and
 * capture invariants hold by construction. Repairing only the innermost
 * closure leaves stale staging entries and missing new keys in
 * intermediate closures (two-level worker nests), which verification
 * rejects. Anything that would change capture,
 * strictness, or tick attribution fails the whole binding closed: a use at
 * a different tick path, any binder on the definition-to-use path reusing
 * the staging, callee, or staged-argument keys (including the enclosing
 * closure's own formals, subject to the transparency rule below), a
 * staged argument or the callee mentioning the staging key itself,
 * a forwarding argument mentioning the staging key
 * (which would dangle once the binding drops), an exported staging binder,
 * a recursive or {@code noEscape} group, a constructor callee, or a
 * known-callee arity mismatch. Multi-use fans splice every forwarding
 * site or nothing (each site fused in place with its own arguments, so a
 * fan over an external or top-level callee without a proved arity drops
 * the staging binding instead of keeping one intermediate {@code Pap}
 * alive for every site); a fan over a proved known callee still fails
 * closed here because {@link StagedPapCompletePass} owns
 * exact-saturation completion for known callees and runs immediately
 * before this pass. A fan over an enclosing formal callee splices
 * under the tighter bounded-fan budgets ({@link #fanWithinBudget}):
 * its fused call goes through the same checked apply entry points a
 * single use uses, and the staged arguments are atoms whose references
 * alone duplicate, so a small fan over a formal callee drops the Pap
 * exactly like a small external fan. A fan over a let-bound callee
 * (the previous chain link) still fails closed: its own level decides
 * saturation, as before, and an over-budget fan keeps the staging.
 * The one rebinding that stays transparent is a
 * trivial self-rebinding ({@code t = t}: a zero-argument non-bottom
 * non-attributing closure over a bare same-key reference) of a sensitive
 * key in a non-recursive group with no intervening shadow: it denotes
 * exactly the above-scope binding the staging already resolved to, so
 * the fused call resolves identically through it and the splice
 * proceeds; every other rebinding on the path still vetoes.
 *
 * <p>Each rewrite drops at least the staging binding, so iterating to a
 * fixpoint terminates; chained stagings ({@code f1 = F a}, {@code f2 = f1
 * b}) collapse one level per sweep. Rewrites never duplicate code (the
 * application node is replaced in place, never copied) and never move
 * evaluated code across tick boundaries (equal tick paths), so the pass is
 * allocation-neutral-or-better at every site: one fewer staging closure,
 * and one fewer generic apply hop per evaluation.
 *
 * <p>Note [Shared working scopes in pap-forward-splice]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The bottom-up rewrite, the use search, and the tick tracking thread
 * one shared scope set, one shared tick list, and one shared closure
 * stack down each descent and add/remove each binder around its
 * subtree (dropping exactly the keys each level added, so shadowing
 * restores key for key), instead of copying the scope per
 * alternative, per let group, per binding, and per search frame. The
 * tick path extends in place with add/remove around {@code TickE}
 * bodies. Every accept/refuse decision agrees with the old copying
 * walk on every input while the hot descents allocate only small
 * per-level add/remove records instead of one set or list per node.
 * The small hot walk methods stay well inside the C2 inline budget;
 * use-site validation failures and splice repairs live in cold
 * helpers ({@code trySpliceOne}, {@code repairedFree}).
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the arity/dead-end census is one fused walk
 * (pre-sized maps), the sweep lists are pre-sized or lazy prefix-copies,
 * and the per-call-site scratch sets are pre-sized from their known
 * bounds. Every rewrite decision is unchanged.
 */
public final class PapForwardSplicePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "pap-forward-splice";

  /** Rule name for match/rewrite statistics. */
  public static final String PAP_FORWARD_SPLICE = "pap-forward-splice";

  /** Minimum fixpoint sweeps over one document (rewrites are monotone). */
  private static final int MAX_ITERS = 8;

  /**
   * Bounded-fan budgets (see Note [Pap-forward splice]): a fan duplicates
   * the staged argument references at every site, so site count, staged
   * width, duplicated references, fused width, and newly captured keys
   * are all capped; anything past a cap keeps the staging binding.
   */
  static final int MAX_FAN_SITES_EXTERNAL = 8;
  static final int MAX_FAN_SITES_LOCAL = 4;
  static final int MAX_FAN_STAGED_ARGS = 8;
  static final int MAX_FAN_DUPLICATED_REFS = 32;
  static final int MAX_FAN_FUSED_ARGS = 16;
  static final int MAX_FAN_CAPTURE_KEYS = 8;

  /**
   * Fixpoint sweep bound for one document: every changing sweep drops at
   * least one staging binding, so {@code binds + 1} sweeps always reach
   * the fixpoint however long a staged PAP chain runs (the chainBound).
   * The constant floor keeps tiny documents on the historical budget.
   */
  static int maxSweeps(Doc doc) {
    return Math.max(MAX_ITERS, countBinds(doc) + 1);
  }

  /** Total binding count over the document (the chainBound census). */
  private static int countBinds(Doc doc) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          n += 1 + countBindsInRhs(b.rhs());
        }
      }
    }
    return n;
  }

  private static int countBindsInRhs(Rhs rhs) {
    return rhs instanceof Closure cl && cl.body() != null ? countBindsInExpr(cl.body()) : 0;
  }

  private static int countBindsInExpr(Expr e) {
    int n = 0;
    if (e instanceof CaseE c) {
      n += countBindsInExpr(c.scrut());
      for (Alt a : c.alts()) {
        n += countBindsInExpr(a.rhs());
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        n += 1 + countBindsInRhs(b.rhs());
      }
      n += countBindsInExpr(l.body());
    } else if (e instanceof TickE t) {
      n += countBindsInExpr(t.body());
    }
    return n;
  }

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

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    // Exact arities of unambiguous same-document top-level function
    // closures prove saturation for known callees (only exact-arity calls
    // are sound for them). See Note [Pap-forward splice]. One fused walk
    // collects arities and dead-end keys together (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> deadEnds = new HashSet<>();
    Map<String, Integer> arities = topArities(doc, deadEnds);
    Doc out = doc;
    for (int i = 0, max = maxSweeps(doc); i < max; i++) {
      Doc next = sweepOnce(c, out, arities, deadEnds);
      if (next == out) {
        return out;
      }
      out = next;
    }
    return out;
  }

  /** One bottom-up sweep; returns the identical document when nothing rewrites. */
  private static Doc sweepOnce(OptCtx ctx, Doc doc, Map<String, Integer> arities,
      Set<String> deadEnds) {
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
          Bind nb = rewriteTop(ctx, arities, deadEnds, b);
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
   * Exact arities of unambiguous same-document top-level function
   * closures, plus the dead-end closure keys. Only a binding in the
   * document proves its own arity; duplicate keys register nowhere (fail
   * closed). Mirrors the {@code StagedPapCompletePass} discipline,
   * restricted to non-dead-end closures.
   *
   * <p>One fused top-level census (see Note [B3 Opt Pass Throughput]):
   * the arity-multiplicity walk and the dead-end-key walk visit the same
   * bindings, so a single pass fills both. The dead-end set is filled
   * inline (every dead-end closure bind, duplicates included, which a
   * set collapses), exactly as the old standalone walk filled it.
   */
  private static Map<String, Integer> topArities(Doc doc, Set<String> deadEnds) {
    // Pre-sized from the top-level binding count (see Note [B3 Opt Pass
    // Throughput]).
    Map<String, Integer> counts = new HashMap<>((doc.bindings().size() * 2) + 1);
    Map<String, Bind> single = new HashMap<>((doc.bindings().size() * 2) + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String key = b.binder().id().key();
          counts.merge(key, 1, Integer::sum);
          single.put(key, b);
          if (b.rhs() instanceof Closure cl && cl.deadEnd()) {
            deadEnds.add(key);
          }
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
  private static Bind rewriteTop(OptCtx ctx, Map<String, Integer> arities,
      Set<String> deadEnds, Bind b) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
    Set<String> above = new HashSet<>((cl.args().size() * 2) + 1);
    for (Binder a : cl.args()) {
      above.add(a.id().key());
    }
    // Mutable working tick path: TickE bodies extend it in place (see
    // Note [Shared working scopes in pap-forward-splice]). The formal
    // set starts as the top-level formals and tracks closure formals
    // only (see fanWithinBudget callers): a let-bound callee is a chain
    // link, a formal callee is not.
    Expr body = rewriteExpr(ctx, arities, deadEnds, cl.body(), new ArrayList<>(), above,
        new HashSet<>(above));
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Bottom-up expression rewrite. Tick paths (profiling-tick names from the
   * root) are tracked so a splice never moves allocation across tick
   * boundaries; {@code above} holds every binder key in scope.
   */
  private static Expr rewriteExpr(OptCtx ctx, Map<String, Integer> arities,
      Set<String> deadEnds, Expr e, List<String> ticks, Set<String> above,
      Set<String> formals) {
    if (e instanceof CaseE c) {
      Expr scrut = c.scrut() == null ? null
          : rewriteExpr(ctx, arities, deadEnds, c.scrut(), ticks, above, formals);
      // See Note [Shared working scopes in pap-forward-splice]: one
      // shared scope for the whole case.
      boolean addedCb = c.binder() != null && scopeAdd(above, c.binder().id().key());
      List<Alt> alts = null;
      try {
        for (int i = 0; i < c.alts().size(); i++) {
          Alt alt = c.alts().get(i);
          boolean[] addedAlt = scopePushBinderKeys(above, alt.binders());
          Expr rhs;
          try {
            rhs = rewriteExpr(ctx, arities, deadEnds, alt.rhs(), ticks, above, formals);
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
        if (c.binder() != null) {
          scopeDrop(above, c.binder().id().key(), addedCb);
        }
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
          Bind nb = rewriteBind(ctx, arities, deadEnds, b, ticks, above, formals);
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
        body = rewriteExpr(ctx, arities, deadEnds, l.body(), ticks, above, formals);
      } finally {
        scopePopBinds(above, l.binds(), bodyAdded);
      }
      LetE rebuilt = (binds != null || body != l.body())
          ? new LetE(l.noEscape(), l.rec(), cur, body) : l;
      Expr out = trySpliceGroup(ctx, arities, deadEnds, rebuilt, ticks, above, formals);
      return out == null ? rebuilt : out;
    }
    if (e instanceof TickE t) {
      // The tick path extends in place; every exit restores the entry
      // content, so nested ticks cost no per-node list copies.
      ticks.add(t.tick());
      Expr body;
      try {
        body = rewriteExpr(ctx, arities, deadEnds, t.body(), ticks, above, formals);
      } finally {
        ticks.remove(ticks.size() - 1);
      }
      if (body == t.body()) {
        return e;
      }
      return new TickE(t.tick(), body);
    }
    return e;
  }

  /** Rewrite one nested binding's right-hand side. */
  private static Bind rewriteBind(OptCtx ctx, Map<String, Integer> arities,
      Set<String> deadEnds, Bind b, List<String> ticks, Set<String> above,
      Set<String> formals) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    if (cl.args().isEmpty()) {
      Expr body = rewriteExpr(ctx, arities, deadEnds, cl.body(), ticks, above, formals);
      if (body == cl.body()) {
        return b;
      }
      return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
          cl.typeReps(), cl.deadEnd()));
    }
    // Formals push onto the shared scope for the body, then restore —
    // the same contents the old scopeWithFormals copy described.
    boolean[] added = scopePushBinderKeys(above, cl.args());
    boolean[] formalAdded = scopePushBinderKeys(formals, cl.args());
    Expr body;
    try {
      body = rewriteExpr(ctx, arities, deadEnds, cl.body(), ticks, above, formals);
    } finally {
      scopePopBinderKeys(formals, cl.args(), formalAdded);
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
   * group, in order, threading the group so same-group chains collapse in
   * one sweep. See Note [Pap-forward splice]. Returns the replacement
   * expression (a {@link LetE} with members dropped, or the bare body when
   * the group dissolves), or null when no member splices.
   */
  private static Expr trySpliceGroup(OptCtx ctx, Map<String, Integer> arities,
      Set<String> deadEnds, LetE let, List<String> ticks, Set<String> above,
      Set<String> formals) {
    if (let.rec() || let.noEscape()) {
      return null;
    }
    Expr cur = let;
    for (Bind b : let.binds()) {
      if (!(cur instanceof LetE cl)) {
        break;
      }
      // Re-fetch the bind from the threaded group: an earlier splice in
      // this group may have rewritten this member's right-hand side
      // (chain step) or dropped it; the stale original would splice a
      // dangling staging shape and drop nothing by identity.
      Bind curBind = null;
      for (Bind cb : cl.binds()) {
        if (cb.binder().id().key().equals(b.binder().id().key())) {
          curBind = cb;
          break;
        }
      }
      if (curBind == null) {
        continue;
      }
      Expr next = trySpliceOne(ctx, arities, deadEnds, cl, curBind, ticks, above, formals);
      if (next != null) {
        cur = next;
      }
    }
    return cur == let ? null : cur;
  }

  /**
   * Splice one staging member across its whole group. Returns the
   * replacement expression, or null when the member fails any gate.
   * See Note [Pap-forward splice].
   */
  private static Expr trySpliceOne(OptCtx ctx, Map<String, Integer> arities,
      Set<String> deadEnds, LetE let, Bind b, List<String> ticks, Set<String> above,
      Set<String> formals) {
    if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
      return null;
    }
    if (!("reentrant".equals(c.update()) || "updatable".equals(c.update())
        || "single-entry".equals(c.update()))) {
      return null;
    }
    if (!("none".equals(c.ccs()) || "dont-care".equals(c.ccs())
        || "current".equals(c.ccs()))) {
      return null;
    }
    if (c.deadEnd()) {
      return null;
    }
    if (b.binder().exported()) {
      return null;
    }
    if (!(c.body() instanceof App inner) || inner.args().isEmpty()) {
      return null;
    }
    String target = b.binder().id().key();
    String funKey = inner.fun().key();
    if (funKey.equals(target)) {
      return null;
    }
    if (!"binding".equals(inner.fun().entity())) {
      return null;
    }
    if (argsMention(inner.args(), target)) {
      return null;
    }
    // A same-document known callee proves its arity: only an exact
    // saturation keeps the unchecked known-call lowering sound. Anything
    // else (under/over, or an unknown callee of any shape) goes through
    // checked apply entry points either way, so no proof is needed.
    // See Note [Pap-forward splice].
    Ident fun = inner.fun();
    // An enclosing binder reusing the callee key would make the spliced
    // call resolve to the wrong binding; sibling keys colliding with the
    // staging, callee, or staged-argument keys break resolution the same
    // way (the body scope the splice lands in also binds the siblings).
    // A callee that survives these gates and proves an arity is known;
    // anything else goes through checked apply entry points either way.
    // Pre-sized from the argument/group counts (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> pargVars = new HashSet<>((inner.args().size() * 2) + 1);
    for (Arg a : inner.args()) {
      if (a instanceof VarArg v) {
        pargVars.add(v.id().key());
      }
    }
    Set<String> sibKeys = new HashSet<>((let.binds().size() * 2) + 1);
    for (Bind sib : let.binds()) {
      if (sib != b) {
        sibKeys.add(sib.binder().id().key());
      }
    }
    // In a valid document a non-recursive group holds exactly one bind
    // (V6.5), so these sibling collisions only fire on malformed input;
    // they stay fatal regardless. Trivial re-bindings on the
    // definition-to-use *path* (nested shadowing lets) are handled
    // separately by the use search below: a same-named alias for the very
    // above-scope binding the staging already resolved to is transparent
    // there, while every real rebinding still vetoes.
    if (sibKeys.contains(target) || sibKeys.contains(funKey)) {
      return null;
    }
    // Loop, not a stream pipeline: one pass, no per-query allocations.
    for (String p : pargVars) {
      if (sibKeys.contains(p)) {
        return null;
      }
    }
    boolean shadowedAbove = above.contains(funKey);
    // A formal callee is a value bound outside the staging chain; a
    // let-bound callee is the previous chain link, whose own level
    // decides saturation (fans over it fail closed below).
    boolean formalFun = formals.contains(funKey);
    boolean knownFun = !shadowedAbove && arities.containsKey(funKey);
    if (!shadowedAbove && deadEnds.contains(funKey)) {
      return null;
    }
    ctx.recordMatch(NAME, PAP_FORWARD_SPLICE);
    // Every forwarding use in the dominated body (one, or a whole fan)
    // at the same tick path, with no shadowing of the staging, callee,
    // or staged-argument keys on any definition-to-use path. A fan over
    // a proved known callee fails closed here (see Note [Pap-forward
    // splice]): StagedPapCompletePass owns known-callee completion.
    List<UseSite> uses = findForwardingUses(let.body(), target, inner, ticks);
    // Fan-out splices only within the bounded-fan budgets below: a fan
    // over a proved known callee stays StagedPapComplete's domain, while
    // a fan over an external or enclosing-scope local callee splices
    // every site when the duplicated staged references stay small (the
    // staged arguments are atoms, so duplication copies references
    // only). See Note [Pap-forward splice].
    if (uses == null || (uses.size() > 1 && knownFun)
        || (uses.size() > 1 && shadowedAbove && !formalFun)
        || (uses.size() > 1 && !fanWithinBudget(inner, uses, shadowedAbove))) {
      return null;
    }
    Map<App, App> replacements = new IdentityHashMap<>();
    for (UseSite use : uses) {
      if (knownFun && inner.args().size() + use.node().args().size() != arities.get(funKey)) {
        return null;
      }
      List<Arg> fused = new ArrayList<>(inner.args().size() + use.node().args().size());
      fused.addAll(inner.args());
      fused.addAll(use.node().args());
      replacements.put(use.node(), new App(fun, List.copyOf(fused)));
    }
    // Keys the fused call newly references at the use site: a local callee
    // and local staged arguments. Every enclosing closure on the
    // definition-to-use path must capture them (unless bound as its own
    // formals); forwarding arguments need no repair (already referenced at
    // the use site before the rewrite, hence already captured).
    // A set alongside the list replaces the old quadratic
    // contains-scan (one stream pipeline per staged argument).
    List<Ident> needed = new ArrayList<>();
    Set<String> neededKeys = new HashSet<>();
    if (fun.isLocal()) {
      needed.add(fun);
      neededKeys.add(fun.key());
    }
    for (Arg a : inner.args()) {
      if (a instanceof VarArg v && v.id() != null && v.id().isLocal()
          && neededKeys.add(v.id().key())) {
        needed.add(v.id());
      }
    }
    // Bounded-fan capture cap: a fan that would grow every enclosing
    // closure's free list by more than the cap keeps the staging Pap
    // (free-list bloat at every site outweighs the saved allocation).
    // Single uses are uncapped: they replace one node in place. See
    // Note [Pap-forward splice].
    if (uses.size() > 1 && needed.size() > MAX_FAN_CAPTURE_KEYS) {
      return null;
    }
    Splicer splicer = new Splicer(replacements, target, List.copyOf(needed));
    Expr body = splicer.splice(let.body());
    if (!splicer.replaced) {
      return null;
    }
    List<Bind> rest = new ArrayList<>();
    for (Bind cur : let.binds()) {
      if (cur != b) {
        rest.add(cur);
      }
    }
    for (int i = 0; i < uses.size(); i++) {
      ctx.recordRewrite(NAME, PAP_FORWARD_SPLICE);
    }
    if (rest.isEmpty()) {
      return body;
    }
    return new LetE(let.noEscape(), let.rec(), List.copyOf(rest), body);
  }

  /**
   * True when a multi-use fan stays inside the duplication budgets:
   * site count (tighter over an enclosing-scope local callee, whose
   * fused call still goes through checked apply but whose staging may
   * itself be a chain link), staged width, total duplicated staged
   * references, and every fused width. Staged arguments are {@link Arg}
   * atoms, so duplication copies references only and never evaluates
   * anything twice; the caps bound caller-method growth instead. See
   * Note [Pap-forward splice].
   */
  private static boolean fanWithinBudget(App inner, List<UseSite> uses, boolean localCallee) {
    int sites = uses.size();
    int siteCap = localCallee ? MAX_FAN_SITES_LOCAL : MAX_FAN_SITES_EXTERNAL;
    if (sites > siteCap) {
      return false;
    }
    int staged = inner.args() == null ? Integer.MAX_VALUE : inner.args().size();
    if (staged > MAX_FAN_STAGED_ARGS) {
      return false;
    }
    if ((long) sites * staged > MAX_FAN_DUPLICATED_REFS) {
      return false;
    }
    for (UseSite use : uses) {
      if (use.node() == null || use.node().args() == null
          || staged + use.node().args().size() > MAX_FAN_FUSED_ARGS) {
        return false;
      }
    }
    return true;
  }

  /**
   * True when {@code b} is a trivial self-rebinding of a sensitive key: a
   * zero-argument, non-bottom, non-attributing closure whose body is a
   * bare reference to its own key ({@code t = t}). On the
   * definition-to-use path such a bind denotes exactly the above-scope
   * binding the staging already resolved to (the caller additionally
   * requires the key to be unshadowed above the bind), so uses below it
   * resolve identically through it and the splice proceeds; every other
   * rebinding still fails the whole binding closed. See Note [Pap-forward
   * splice].
   */
  private static boolean isTransparentSelfAliasBind(Bind b) {
    if (!(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
      return false;
    }
    if (!("reentrant".equals(c.update()) || "updatable".equals(c.update())
        || "single-entry".equals(c.update()))) {
      return false;
    }
    if (!("none".equals(c.ccs()) || "dont-care".equals(c.ccs())
        || "current".equals(c.ccs()))) {
      return false;
    }
    if (c.deadEnd()) {
      return false;
    }
    if (!(c.body() instanceof App a) || a.args() == null || !a.args().isEmpty()) {
      return false;
    }
    return a.fun() != null && b.binder().id().key().equals(a.fun().key());
  }

  /** One validated forwarding site plus its tick path from the root. */
  private record UseSite(App node, List<String> ticks) {}

  /**
   * Find every forwarding use of the staging key in the dominated body.
   * Fails closed (null) on zero forwarding uses, any value use, a use at
   * a different tick path, or any binder on a definition-to-use path
   * reusing the staging, callee, or staged-argument keys. Shadowing the
   * staging key prunes that subtree (occurrences there name the shadow,
   * never the staging binding).
   */
  private static List<UseSite> findForwardingUses(Expr body, String target, App staging,
      List<String> defTicks) {
    Set<String> sensitive = new HashSet<>();
    sensitive.add(staging.fun().key());
    for (Arg a : staging.args()) {
      if (a instanceof VarArg v) {
        sensitive.add(v.id().key());
      }
    }
    Search search = new Search();
    search.sensitive = sensitive;
    search.target = target;
    search.defTicks = defTicks;
    // The walk starts directly under the staging binding: its own key wins
    // over any enclosing same-key binder for the whole dominated region, so
    // the initial scope is empty and nested binders shadow from there. The
    // tick path and closure stack are mutable working collections (see
    // Note [Shared working scopes in pap-forward-splice]); the definition
    // path itself is never mutated, only copied here once.
    walkUse(body, search, new Frame(new HashSet<>(), new ArrayList<>(defTicks), new ArrayList<>()));
    if (search.veto || search.uses.isEmpty() || search.valueUses != 0) {
      return null;
    }
    for (UseSite use : search.uses) {
      if (!use.ticks().equals(defTicks)) {
        return null;
      }
    }
    return List.copyOf(search.uses);
  }

  /** Mutable use-search state (single-threaded per sweep). */
  private static final class Search {
    Set<String> sensitive = Set.of();
    String target = "";
    List<String> defTicks = List.of();
    int valueUses = 0;
    boolean veto = false;
    final List<UseSite> uses = new ArrayList<>();
  }

  /** Lexical frame for the use search: bound keys, tick path, closure stack. */
  private record Frame(Set<String> bound, List<String> ticks, List<Closure> closures) {}

  /** Record a candidate use at the current walk position. */
  private static void noteApp(Search search, App a, Frame frame) {
    // Argument positions are always value uses, whatever the callee is:
    // missing one would leave a dangling reference once the staging
    // binding drops. See Note [Pap-forward splice].
    for (Arg arg : a.args()) {
      if (arg instanceof VarArg v && !frame.bound().contains(v.id().key())
          && v.id().key().equals(search.target)) {
        search.valueUses++;
        return;
      }
    }
    String funKey = a.fun().key();
    if (frame.bound().contains(funKey)) {
      return;
    }
    if (!funKey.equals(search.target)) {
      return;
    }
    for (String key : search.sensitive) {
      if (frame.bound().contains(key)) {
        search.veto = true;
        return;
      }
    }
    if (a.args().isEmpty()) {
      search.valueUses++;
      return;
    }
    for (Arg arg : a.args()) {
      if (arg instanceof VarArg v && !frame.bound().contains(v.id().key())
          && v.id().key().equals(search.target)) {
        search.valueUses++;
        return;
      }
    }
    search.uses.add(new UseSite(a, List.copyOf(frame.ticks())));
  }

  /** Record a bare variable occurrence (value use unless shadowed). */
  private static void noteVar(Search search, Ident id, Frame frame) {
    if (id == null || frame.bound().contains(id.key())) {
      return;
    }
    if (id.key().equals(search.target)) {
      search.valueUses++;
    }
  }

  /**
   * Scope-aware use search over one expression. The frame's bound set,
   * tick list, and closure stack are shared working collections: each
   * level drops exactly what it added (see Note [Shared working scopes
   * in pap-forward-splice]).
   */
  private static void walkUse(Expr e, Search search, Frame frame) {
    if (e == null || search.veto) {
      return;
    }
    if (e instanceof App a) {
      noteApp(search, a, frame);
      return;
    }
    if (e instanceof CaseE c) {
      walkUse(c.scrut(), search, frame);
      boolean addedCb = c.binder() != null && scopeAdd(frame.bound(), c.binder().id().key());
      try {
        for (Alt alt : c.alts()) {
          boolean[] addedAlt = scopePushBinderKeys(frame.bound(), alt.binders());
          try {
            walkUse(alt.rhs(), search, frame);
          } finally {
            scopePopBinderKeys(frame.bound(), alt.binders(), addedAlt);
          }
        }
      } finally {
        if (c.binder() != null) {
          scopeDrop(frame.bound(), c.binder().id().key(), addedCb);
        }
      }
      return;
    }
    if (e instanceof LetE l) {
      // Every sibling right-hand side is in the staging binding's scope
      // (non-recursive groups scope siblings to their own right-hand
      // sides and the body alike), so the single forwarding use may sit
      // in any of them; the walk counts them all uniformly and the splice
      // repairs whichever closure hosts the site.
      for (Bind b : l.binds()) {
        Rhs rhs = b.rhs();
        if (rhs instanceof Closure cl && cl.body() != null) {
          boolean[] rhsAdded = l.rec() ? scopePushBinds(frame.bound(), l.binds()) : null;
          boolean[] argAdded = scopePushBinderKeys(frame.bound(), cl.args());
          frame.closures().add(cl);
          try {
            walkUse(cl.body(), search, frame);
          } finally {
            frame.closures().remove(frame.closures().size() - 1);
            scopePopBinderKeys(frame.bound(), cl.args(), argAdded);
            if (rhsAdded != null) {
              scopePopBinds(frame.bound(), l.binds(), rhsAdded);
            }
          }
          if (search.veto) {
            return;
          }
        } else if (rhs instanceof ConRhs cr) {
          for (Arg a : cr.args()) {
            if (a instanceof VarArg v) {
              noteVar(search, v.id(), frame);
            }
          }
        }
      }
      // Pre-sized from the group size (see Note [B3 Opt Pass Throughput]).
      List<String> bodyAdded = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        String k = b.binder().id().key();
        // A trivial self-rebinding of a sensitive key with no intervening
        // shadow denotes exactly the above-scope binding the staging
        // already resolved to, so uses below resolve identically through
        // it: it shadows nothing. Recursive groups keep the veto (sibling
        // right-hand sides could observe the alias itself). See Note
        // [Pap-forward splice].
        if (!l.rec() && search.sensitive.contains(k) && !frame.bound().contains(k)
            && isTransparentSelfAliasBind(b)) {
          continue;
        }
        if (scopeAdd(frame.bound(), k)) {
          bodyAdded.add(k);
        }
      }
      try {
        walkUse(l.body(), search, frame);
      } finally {
        for (int i = bodyAdded.size() - 1; i >= 0; i--) {
          frame.bound().remove(bodyAdded.get(i));
        }
      }
      return;
    }
    if (e instanceof ConE ce) {
      for (Arg a : ce.args()) {
        if (a instanceof VarArg v) {
          noteVar(search, v.id(), frame);
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg a : o.args()) {
        if (a instanceof VarArg v) {
          noteVar(search, v.id(), frame);
        }
      }
      return;
    }
    if (e instanceof TickE t) {
      // The shared tick path extends in place and restores on exit.
      frame.ticks().add(t.tick());
      try {
        walkUse(t.body(), search, frame);
      } finally {
        frame.ticks().remove(frame.ticks().size() - 1);
      }
    }
  }

  /**
  /**
   * Single-descent splicer: replaces the use application (by identity) with
   * the fused application and repairs the innermost enclosing closure's
   * {@code free} list in the same descent (drop the staging key, add
   * staged-argument and callee keys that are local and neither formals nor
   * already present). A {@code null} enclosing closure (use directly in the
   * let body) needs no repair. Identity-stable: untouched subtrees keep
   * their references.
   */
  private static final class Splicer {
    final Map<App, App> replacements;
    final String stagingKey;
    final List<Ident> needed;
    boolean replaced;

    Splicer(Map<App, App> replacements, String stagingKey, List<Ident> needed) {
      this.replacements = replacements;
      this.stagingKey = stagingKey;
      this.needed = needed;
    }

    Expr splice(Expr e) {
      App replacement = replacements.get(e);
      if (replacement != null) {
        replaced = true;
        return replacement;
      }
      if (e instanceof CaseE c) {
        Expr scrut = c.scrut() == null ? null : splice(c.scrut());
        List<Alt> alts = null;
        for (int i = 0; i < c.alts().size(); i++) {
          Alt alt = c.alts().get(i);
          Expr rhs = splice(alt.rhs());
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
          Bind nb = spliceBind(b);
          if (nb != b) {
            if (binds == null) {
              binds = new ArrayList<>(l.binds());
            }
            binds.set(i, nb);
          }
        }
        Expr body = splice(l.body());
        if (binds == null && body == l.body()) {
          return e;
        }
        List<Bind> cur = binds == null ? l.binds() : List.copyOf(binds);
        return new LetE(l.noEscape(), l.rec(), cur, body);
      }
      if (e instanceof TickE t) {
        Expr body = splice(t.body());
        if (body == t.body()) {
          return e;
        }
        return new TickE(t.tick(), body);
      }
      return e;
    }

    Bind spliceBind(Bind b) {
      if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
        return b;
      }
      Expr body = splice(cl.body());
      if (body == cl.body()) {
        return b;
      }
      // The rewritten subtree sits under this closure, so this closure is
      // an enclosing closure of the use: drop the staging key (the single
      // forwarding use is gone and value uses were vetoed, so no reference
      // remains) and capture the fused call's local keys (unless bound as
      // its own formals or already present). Every rebuilt closure on the
      // path needs this, not just the innermost one: an intermediate
      // closure keeps a stale staging entry and misses the new keys
      // otherwise (real shape: sum/product/maximum/minimum workers, where a
      // middle closure captures the staging over an inner worker).
      return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
          repairedFree(cl, stagingKey, needed), cl.args(),
          body, cl.typeReps(), cl.deadEnd()));
    }
  }

  /**
   * Compute the repaired {@code free} list for one enclosing closure on the
   * definition-to-use path: drop the staging key, add the fused call's
   * local keys that are neither its formals nor already present.
   */
  private static List<Ident> repairedFree(Closure cl, String target, List<Ident> needed) {
    // Pre-sized from the formal/free counts (see Note [B3 Opt Pass
    // Throughput]).
    Set<String> formals = new HashSet<>((cl.args().size() * 2) + 1);
    for (Binder a : cl.args()) {
      formals.add(a.id().key());
    }
    List<Ident> free = new ArrayList<>(cl.free().size());
    for (Ident f : cl.free()) {
      if (f != null && !f.key().equals(target)) {
        free.add(f);
      }
    }
    Set<String> have = new HashSet<>();
    for (Ident f : free) {
      have.add(f.key());
    }
    for (Ident n : needed) {
      if (n != null && !formals.contains(n.key()) && !have.contains(n.key())) {
        free.add(n);
        have.add(n.key());
      }
    }
    return List.copyOf(free);
  }

  /** True when any argument names {@code key} (unshadowed; args are atoms). */
  private static boolean argsMention(List<Arg> args, String key) {
    for (Arg a : args) {
      if (a instanceof VarArg v && v.id() != null && key.equals(v.id().key())) {
        return true;
      }
    }
    return false;
  }
}
