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
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General enumeration-fold fusion ({@code "enum-fold-fusion"}).
 *
 * <p>Fuses a same-document enumeration-producer loop with its consuming
 * strict-fold loop into a single counting loop, removing the intermediate
 * heap-allocated {@code (:)} spine (one {@code (:)} cell plus one element
 * box per element) and the generic list dispatch of the consumer. The
 * producer result is entered at most to first-cell weak-head normal form by
 * the surviving force sites and its tail is never demanded again, so the
 * per-element allocation disappears from the steady state while every
 * primop, every threaded value, and every exit runs exactly as before, in
 * the same order. A bare lazy combining let naming an arm-local thread
 * argument (e.g. {@code let s = acc +# h in C(t, s)}) has no manifest
 * evaluation order and fails the site closed, as does a literal thread
 * argument; loop-bound thread arguments (a threaded formal or the head
 * element) travel into the loop directly, and combining wrappers forced
 * by a seq case on the cons-arm spine travel with fresh binders (see
 * Note [Enum-fold fusion]).
 * No benchmark, module, symbol, literal, or constant is recognized
 * anywhere: the rule is keyed only on binder keys, formal counts,
 * representations, and expression shapes. See Note [Enum-fold fusion].
 *
 * <p>Note [Enum-fold fusion]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A producer is a closure with at least one formal whose body is {@code
 * let t = CASE in REST} where {@code CASE} cases a primop test on exactly
 * two alternatives (a {@code []} base arm and a step arm), the step arm
 * evaluates a single self tail call, and {@code REST} is a nest of plain
 * lets ending in a {@code (:)} construction of a head value over {@code t}.
 * The test, the step computation, and the head construction are carried
 * verbatim into the fused loop, so their evaluation order relative to the
 * combining step is unchanged (the test runs at loop top exactly where
 * forcing the next spine cell ran it; the step runs where forcing the tail
 * ran it). A consumer is a two-formal (list, accumulator) loop whose body
 * cases the list formal on exactly {@code []} and {@code (:)} arms, uses
 * the list formal nowhere else, calls itself exactly once (tail position
 * on the cons tail), and never mentions itself or the list formal anywhere
 * else. The tail call's thread arguments must be bound on the step path:
 * a threaded formal, the head variable, a peeled case binder, or a peeled
 * combining let forced by a single-default-alt case over it between its
 * let and the tail call (the {@code foldl'} seq shape, e.g. {@code let s
 * = acc +# h in case s of _ -> C(t, s)}). The forced wrappers splice
 * around the step-path tail turn with fresh binders (see {@link
 * #spliceSpine}), so the fused loop runs the source combining computation
 * once per element exactly as the source loop did; the base path replays
 * the original wrappers verbatim. A bare lazy combining let is never
 * forced on the spine and a literal has no expression form on the base
 * path, so both still fail the site closed. An entry
 * {@code C(v, acc)} whose list variable resolves through
 * let bindings and single-binder force cases to exactly one producer call
 * {@code P(pargs)} becomes {@code F(pargs, acc)} where {@code F} threads
 * the producer formals and the accumulator, decides with the producer
 * test, binds the producer head for the element variable, and completes
 * the consumer tail call with the producer step; on the base path it folds
 * the final head through the consumer cons arm over the empty tail (whose
 * recursive call is the consumer nil arm), because the producer emits a
 * head cell even when its test takes the base arm. Every other use of the
 * producer value outside the fused entries fails the site closed, as do
 * shadowed keys, tick crossings, void representations, dead-end closures,
 * multi-arm consumers, non-primop tests, effectful scrutinees on the
 * resolution path, and any second self-call. The fused loop is reentrant
 * and rec-bound in a non-escaping let at the entry site (both halves
 * recurse through it); the consumer binding drops away when its uses fuse.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the top-level map and the scratch
 * lists/maps are pre-sized from their known bounds, and the subtree
 * search shares the input lists on its miss path. Every rewrite decision
 * is unchanged.
 */
public final class EnumFoldFusionPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "enum-fold-fusion";

  /** Rule name for match/rewrite statistics. */
  public static final String FUSE_ENUM_FOLD = "fuse-enum-fold";

  /** Maximum resolution hops from an entry list variable to its producer call. */
  static final int MAX_RESOLVE_HOPS = 8;

  /** Maximum fused loops synthesized per document (code-size guard). */
  static final int MAX_FUSED_PER_DOC = 64;

  /** Ord base for minted fresh identities (above every frontend ord). */
  static final int FRESH_ORD_BASE = 2000000;

  private int freshSeq;
  private int fusedTotal;

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    freshSeq = 0;
    fusedTotal = 0;
    Map<String, ConstructorView> ctors = ctorViews(doc);
    // Top-level census first (see Note [Capped allocation-free
    // free-use counts] sibling throughput shapes): its bind count sizes
    // both the top-bind map and the fresh-key set built by the
    // cons/nil-presence walk below, so neither rehashes on big modules.
    int topCount = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        topCount += g.binds().size();
      }
    }
    // Pre-sized from the top-level binding count (see Note [B3 Opt Pass
    // Throughput]).
    Map<String, Bind> tops = new LinkedHashMap<>(Math.max(16, topCount * 2));
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          tops.putIfAbsent(b.binder().id().key(), b);
        }
      }
    }
    // Cons/nil presence is collected by the same walk that builds the
    // fresh-key set: every fusion below (consumer and producer alike)
    // needs both a `:`-named and a `[]`-named constructor ident at its
    // match site, so a document using neither skips the whole rewrite
    // phase instead of paying a matcher fan-out per application node.
    // The key set is pre-sized from the bind census (every binder and
    // variable occurrence lands in it; clamped so tiny documents pay
    // no oversized table and huge ones stay bounded).
    boolean[] sawList = {false, false};
    long wantedKeys = Math.max(64L, (long) topCount * 16L);
    int keyCapacity = (int) Math.min(1L << 17, wantedKeys);
    Set<String> taken = collectKeys(doc, sawList, keyCapacity);
    if (!sawList[0] || !sawList[1]) {
      return doc;
    }
    // Lazy per-group lists: unchanged groups share the input list instead
    // of paying one ArrayList plus one defensive copy per visited group.
    // See Note [Parent-pointer enum scope].
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = null;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind nb = rewriteTop(c, src.get(i), ctors, taken, tops);
          if (nb != src.get(i)) {
            if (binds == null) {
              binds = new ArrayList<>(src);
            }
            binds.set(i, nb);
            changed = true;
          }
        }
        items.add(binds == null ? item : new BindGroup(g.rec(), List.copyOf(binds)));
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

  /** Rewrite one top-level binding body bottom-up with fusion. */
  private Bind rewriteTop(OptCtx ctx, Bind b, Map<String, ConstructorView> ctors,
      Set<String> taken, Map<String, Bind> tops) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    Scope scope = new Scope(tops);
    droppedConsumers.clear();
    for (Binder a : cl.args()) {
      scope.bindFormal(a);
    }
    Expr body = fuseExpr(ctx, cl.body(), scope, ctors, taken, b);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  // ------------------------------------------------------------ scope

  /**
   * Lexical scope threaded through one top-level body: every visible
   * binding occurrence for producer resolution and shadow gating.
   * See Note [Enum-fold fusion] and Note [Parent-pointer enum scope].
   */
  private static final class Scope {
    /**
     * Note [Parent-pointer enum scope]
     * --------------------------------
     * A fusion traversal opens one child scope per {@code CaseE}
     * alternative, {@code LetE}, and nested closure. The previous
     * copy-on-fork design duplicated four maps per child, so a function
     * with {@code n} sequential lets paid O(n) map copying per nested
     * scope node (quadratic in function size on top of the AST walk).
     * Scopes now form a parent chain: each level holds only its own
     * additions plus tombstones hiding shadowed parent entries, and every
     * lookup walks the (shallow: nesting-depth) chain. Forking a child is
     * O(1) small-object allocation with zero copying.
     *
     * <p>Shadow gating is preserved exactly. The old design compared the
     * first and innermost occurrence ids per key ({@code first} vs
     * {@code cur}: equal means bound exactly once on this path). The chain
     * records the same fact directly: {@code bound} holds every key bound
     * at this level (removals never un-bind a key), and {@code rebound}
     * marks keys bound twice or more on the path. A key is shadowed
     * exactly when it is rebound, and unbound keys resolve exactly as
     * before.
     */
    final Scope parent;
    /** Binds added at this level (child additions shadow the chain). */
    final Map<String, Bind> lets = new LinkedHashMap<>();
    /** Case binders added at this level (child additions shadow the chain). */
    final Map<String, CaseE> caseBinders = new LinkedHashMap<>();
    /**
     * Every top-level binding in the document (shape lookup fallback).
     * Write-once per document and then shared by reference across every
     * nested scope: it is only read after construction (see
     * {@link #rewriteTop}), so copying it per {@code CaseE} alternative,
     * {@code LetE}, or nested closure would cost O(document size) per
     * scope node (tens of thousands of entries on big boot modules).
     */
    final Map<String, Bind> tops;
    /** Keys bound at this level (by any of the three bind operations). */
    final Set<String> bound = new HashSet<>();
    /** Keys bound twice or more on the path through this level. */
    final Set<String> rebound = new HashSet<>();
    /** Parent-chain lets entries hidden by a removal at this level. */
    final Set<String> unlet = new HashSet<>();
    /** Parent-chain case binders hidden by a removal at this level. */
    final Set<String> uncase = new HashSet<>();

    /** Fresh scope sharing the document's write-once top-level map. */
    Scope(Map<String, Bind> sharedTops) {
      parent = null;
      tops = sharedTops;
    }

    /** Child scope: shares the parent chain by reference (no copying). */
    Scope(Scope parent) {
      this.parent = parent;
      tops = parent.tops;
    }

    /** Nearest binding for a key: local lets first, then top-level shapes. */
    Bind shapeBind(String key) {
      for (Scope s = this; s != null; s = s.parent) {
        Bind b = s.lets.get(key);
        if (b != null) {
          return b;
        }
        if (s.unlet.contains(key)) {
          break;
        }
      }
      return tops.get(key);
    }

    /** Nearest case binder for a key, or null when rebound away. */
    CaseE caseBinder(String key) {
      for (Scope s = this; s != null; s = s.parent) {
        CaseE c = s.caseBinders.get(key);
        if (c != null) {
          return c;
        }
        if (s.uncase.contains(key)) {
          break;
        }
      }
      return null;
    }

    /** True when {@code key} was bound anywhere on the path to this level. */
    boolean boundOnPath(String key) {
      for (Scope s = this; s != null; s = s.parent) {
        if (s.bound.contains(key)) {
          return true;
        }
      }
      return false;
    }

    /** True when {@code key} was bound twice or more on this path. */
    boolean reboundOnPath(String key) {
      for (Scope s = this; s != null; s = s.parent) {
        if (s.rebound.contains(key)) {
          return true;
        }
      }
      return false;
    }

    /** Record one binding occurrence, marking a second occurrence rebound. */
    private void bindOcc(String key) {
      if (boundOnPath(key)) {
        rebound.add(key);
      }
      bound.add(key);
    }

    void bindLet(Bind b) {
      String k = b.binder().id().key();
      bindOcc(k);
      lets.put(k, b);
      unlet.remove(k);
      caseBinders.remove(k);
      uncase.add(k);
    }

    void bindCaseBinder(Binder binder, CaseE owner) {
      String k = binder.id().key();
      bindOcc(k);
      caseBinders.put(k, owner);
      uncase.remove(k);
      lets.remove(k);
      unlet.add(k);
    }

    void bindFormal(Binder a) {
      String k = a.id().key();
      bindOcc(k);
      lets.remove(k);
      caseBinders.remove(k);
      unlet.add(k);
      uncase.add(k);
    }

    /** Forget one key in this level (resolution helper, not an un-bind). */
    void removeKey(String key) {
      lets.remove(key);
      caseBinders.remove(key);
      unlet.add(key);
      uncase.add(key);
    }
  }

  /** Constructor shape lookup with writer-name fallback. */
  private record ConstructorView(Ident id, int repArity) {}

  private static Map<String, ConstructorView> ctorViews(Doc doc) {
    // Pre-sized from the constructor count (see Note [B3 Opt Pass
    // Throughput]): the view map is probed at every match site.
    Map<String, ConstructorView> out =
        new HashMap<>(doc.constructors() == null ? 16 : (doc.constructors().size() * 2) + 1);
    if (doc.constructors() != null) {
      for (Map.Entry<String, ?> e : doc.constructors().entrySet()) {
        Object v = e.getValue();
        if (v instanceof ghcjvm.compiler.Jstg.Constructor kc) {
          int arity = kc.fieldReps() != null ? kc.fieldReps().size() : kc.repArity();
          out.put(e.getKey(), new ConstructorView(kc.id(), arity));
        }
      }
    }
    return out;
  }

  private static boolean isNilKey(Ident con, Map<String, ConstructorView> ctors) {
    if (con == null) {
      return false;
    }
    ConstructorView v = ctors.get(con.key());
    if (v != null) {
      return v.repArity() == 0 && "[]".equals(con.name());
    }
    return "[]".equals(con.name());
  }

  private static boolean isConsKey(Ident con, Map<String, ConstructorView> ctors) {
    if (con == null) {
      return false;
    }
    ConstructorView v = ctors.get(con.key());
    if (v != null) {
      return v.repArity() == 2 && ":".equals(con.name());
    }
    return ":".equals(con.name());
  }

  /**
   * Every identity key in the document, for fresh-key avoidance.
   *
   * <p>{@code sawList} reports constructor-identifier use: index 0 is set
   * when a {@code :}-named constructor ident appears in value position
   * (constructed cell, thunk, or case alternative), index 1 for a
   * {@code []}-named one. Both must be present for any fusion to fire.
   */
  private static Set<String> collectKeys(Doc doc, boolean[] sawList, int capacity) {
    Set<String> out = new HashSet<>(capacity);
    if (doc.externals() != null) {
      out.addAll(doc.externals().keySet());
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          collectBindKeys(b, out, sawList);
        }
      }
    }
    return out;
  }

  private static void noteConName(Ident con, boolean[] sawList) {
    if (con == null || con.name() == null) {
      return;
    }
    if (":".equals(con.name())) {
      sawList[0] = true;
    } else if ("[]".equals(con.name())) {
      sawList[1] = true;
    }
  }

  private static void collectBindKeys(Bind b, Set<String> out, boolean[] sawList) {
    out.add(b.binder().id().key());
    if (b.rhs() instanceof Closure cl) {
      for (Binder a : cl.args()) {
        out.add(a.id().key());
      }
      for (Ident f : cl.free()) {
        if (f != null) {
          out.add(f.key());
        }
      }
      collectExprKeys(cl.body(), out, sawList);
    } else if (b.rhs() instanceof ConRhs cr) {
      out.add(cr.con().key());
      noteConName(cr.con(), sawList);
      for (Arg a : cr.args()) {
        if (a instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    }
  }

  private static void collectExprKeys(Expr e, Set<String> out, boolean[] sawList) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof ConE ce) {
      out.add(ce.con().key());
      noteConName(ce.con(), sawList);
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectExprKeys(c.scrut(), out, sawList);
      for (Alt a : c.alts()) {
        noteConName(a.con(), sawList);
        for (Binder bd : a.binders()) {
          out.add(bd.id().key());
        }
        collectExprKeys(a.rhs(), out, sawList);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        collectBindKeys(b, out, sawList);
      }
      collectExprKeys(l.body(), out, sawList);
    } else if (e instanceof TickE t) {
      collectExprKeys(t.body(), out, sawList);
    }
  }

  // ------------------------------------------------------------ traversal

  /**
   * Bottom-up fusion traversal. Children rewrite first so spliced
   * templates already carry downstream cleanups; entries fuse against the
   * final in-scope bindings. See Note [Enum-fold fusion].
   */
  private Expr fuseExpr(OptCtx ctx, Expr e, Scope scope,
      Map<String, ConstructorView> ctors, Set<String> taken, Bind topBind) {
    if (e instanceof CaseE c) {
      Expr scrut = fuseExpr(ctx, c.scrut(), scope, ctors, taken, topBind);
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt alt = c.alts().get(i);
        Scope inner = new Scope(scope);
        inner.bindCaseBinder(c.binder(), c);
        for (Binder bd : alt.binders()) {
          inner.bindFormal(bd);
        }
        Expr rhs = fuseExpr(ctx, alt.rhs(), inner, ctors, taken, topBind);
        if (rhs != alt.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
        }
      }
      if (scrut == c.scrut() && alts == null) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Scope inner = new Scope(scope);
      List<Bind> binds = null;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Bind nb = fuseBind(ctx, b, inner, ctors, taken, topBind);
        if (nb != b && binds == null) {
          binds = new ArrayList<>(l.binds());
        }
        if (binds != null) {
          binds.set(i, nb);
        }
        inner.bindLet(nb);
      }
      List<Bind> cur = binds == null ? l.binds() : List.copyOf(binds);
      Expr body = fuseExpr(ctx, l.body(), inner, ctors, taken, topBind);
      if (binds == null && body == l.body()) {
        return e;
      }
      LetE rebuilt = new LetE(l.noEscape(), l.rec(), cur, body);
      return maybeDropDead(ctx, rebuilt, inner, ctors, taken);
    }
    if (e instanceof App a) {
      Expr fused = tryFuseEntry(ctx, a, scope, ctors, taken);
      return fused == null ? e : fused;
    }
    if (e instanceof TickE) {
      return e;
    }
    return e;
  }

  /** Rewrite one nested binding right-hand side. */
  private Bind fuseBind(OptCtx ctx, Bind b, Scope scope,
      Map<String, ConstructorView> ctors, Set<String> taken, Bind topBind) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    Scope inner = new Scope(scope);
    for (Binder a : cl.args()) {
      inner.bindFormal(a);
    }
    Expr body = fuseExpr(ctx, cl.body(), inner, ctors, taken, topBind);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Drop fused consumer definitions whose every non-self use fused away.
   * Producer definitions stay: their call sites remain (evaluated once to
   * first-cell normal form and never traversed again). Only members fused
   * by this pass and now fully unused are removed; anything else,
   * including exported binders, is kept. See Note [Enum-fold fusion].
   */
  private Expr maybeDropDead(OptCtx ctx, LetE l, Scope scope,
      Map<String, ConstructorView> ctors, Set<String> taken) {
    if (l.binds().size() != 1) {
      return l;
    }
    Bind b = l.binds().get(0);
    if (b.binder().exported() || !(b.rhs() instanceof Closure)) {
      return l;
    }
    if (!droppedConsumers.contains(b.binder().id().key())) {
      return l;
    }
    if (countFreeUsesAtMost(l.body(), b.binder().id().key(), 0) != 0) {
      return l;
    }
    ctx.recordRewrite(NAME, FUSE_ENUM_FOLD + "-drop-consumer");
    return l.body();
  }

  /** Consumer keys fused away in the current top-level body. */
  private final Set<String> droppedConsumers = new HashSet<>();

  // ------------------------------------------------------------ resolution

  /** Maximum resolver depth (lets, cases, joins crossed). */
  static final int MAX_RESOLVE_DEPTH = 24;

  /** One producer-call site found while resolving. See Note [Enum-fold fusion]. */
  private static final class Hole {
    final String prodKey;
    final List<Arg> pargs;
    final App node;
    Producer producer;

    Hole(String prodKey, List<Arg> pargs, App node) {
      this.prodKey = prodKey;
      this.pargs = pargs;
      this.node = node;
    }
  }

  /** A resolved list-value template with producer holes. See Note [Enum-fold fusion]. */
  private static final class Frag {
    Expr root;
    final List<Hole> holes = new ArrayList<>();
    final List<ConE> nils = new ArrayList<>();
    final Set<String> outerRefs = new LinkedHashSet<>();
    /** Filled subtree identities exempt from the replay effect gate. */
    final Set<Expr> filled = new java.util.IdentityHashMap<Expr, Boolean>().keySet();
  }

  /**
   * Resolve a list variable to a value template. Follows let-bound thunks
   * and single-binder force cases outward; the defining computation is
   * resolved structurally below. Fail-closed on anything else.
   */
  private Frag resolveVar(String v, Scope scope, OptCtx ctx,
      Map<String, ConstructorView> ctors, String entryCKey, int depth) {
    if (depth > MAX_RESOLVE_DEPTH) {
      return null;
    }
    Bind b = scope.shapeBind(v);
    if (b != null) {
      if (b.rhs() instanceof Closure cl) {
        if (!cl.args().isEmpty() || cl.body() == null) {
          return null;
        }
        return resolveExpr(cl.body(), scope, ctx, ctors, entryCKey, depth + 1);
      }
      if (b.rhs() instanceof ConRhs cr) {
        if (isNilConRhs(cr)) {
          Frag f = new Frag();
          f.root = new ConE(cr.con(), List.of(), List.of());
          f.nils.add((ConE) f.root);
          return f;
        }
        return null;
      }
      return null;
    }
    CaseE c = scope.caseBinder(v);
    if (c != null) {
      // The binder denotes the scrutinee value; resolve it with the
      // binder excluded (a force of the same variable is not progress).
      Scope inner = new Scope(scope);
      inner.removeKey(v);
      return resolveExpr(c.scrut(), inner, ctx, ctors, entryCKey, depth + 1);
    }
    return null;
  }

  /** Resolve a value expression to a template. See Note [Enum-fold fusion]. */
  private Frag resolveExpr(Expr e, Scope scope, OptCtx ctx,
      Map<String, ConstructorView> ctors, String entryCKey, int depth) {
    if (depth > MAX_RESOLVE_DEPTH) {
      return null;
    }
    if (e instanceof App a) {
      if (a.args().isEmpty()) {
        return resolveVar(a.fun().key(), scope, ctx, ctors, entryCKey, depth + 1);
      }
      Bind pBind = scope.shapeBind(a.fun().key());
      if (pBind == null || !(pBind.rhs() instanceof Closure pCl) || pCl.body() == null) {
        return null;
      }
      if (a.fun().key().equals(entryCKey)) {
        return null;
      }
      Producer shape = matchProducer(ctx, pBind, pCl, ctors);
      if (shape != null) {
        Frag f = new Frag();
        f.root = a;
        f.holes.add(new Hole(a.fun().key(), List.copyOf(a.args()), a));
        return f;
      }
      // A local worker or join on the chain: inline its body once so the
      // template carries the decision structure. Fail-closed on capture,
      // ticks, or size (no unbounded unrolling).
      if (hasTick(pCl.body()) || nodeCountAtMost(pCl.body(), 500) > 500) {
        return null;
      }
      // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
      Map<String, Arg> formals = new LinkedHashMap<>((pCl.args().size() * 2) + 1);
      if (pCl.args().size() != a.args().size()) {
        return null;
      }
      for (int i = 0; i < pCl.args().size(); i++) {
        formals.put(pCl.args().get(i).id().key(), a.args().get(i));
      }
      Expr inlined = Substitution.apply(formals, pCl.body());
      if (inlined == null) {
        return null;
      }
      return resolveExpr(inlined, scope, ctx, ctors, entryCKey, depth + 1);
    }
    if (e instanceof ConE ce) {
      if (ce.args().isEmpty() && isNilKey(ce.con(), Map.of())) {
        Frag f = new Frag();
        f.root = ce;
        f.nils.add(ce);
        return f;
      }
      return null;
    }

    if (e instanceof LetE l) {
      Scope inner = new Scope(scope);
      for (Bind b : l.binds()) {
        inner.bindLet(b);
      }
      Frag body = resolveExpr(l.body(), inner, ctx, ctors, entryCKey, depth + 1);
      if (body == null) {
        return null;
      }
      body.root = new LetE(l.noEscape(), l.rec(), List.copyOf(l.binds()), body.root);
      return body;
    }
    if (e instanceof CaseE c) {
      Frag scrut = resolveScrutinee(c.scrut(), scope, depth + 1);
      if (scrut == null) {
        return null;
      }
      // Pre-sized from the arm count (see Note [B3 Opt Pass Throughput]).
      List<Alt> alts = new ArrayList<>(c.alts().size());
      Frag acc = null;
      for (Alt a : c.alts()) {
        Scope inner = new Scope(scope);
        for (Binder bd : a.binders()) {
          inner.bindFormal(bd);
        }
        Frag arm = resolveExpr(a.rhs(), inner, ctx, ctors, entryCKey, depth + 1);
        if (arm == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), arm.root));
        if (acc == null) {
          acc = arm;
        } else {
          acc.holes.addAll(arm.holes);
          acc.nils.addAll(arm.nils);
          acc.outerRefs.addAll(arm.outerRefs);
        }
      }
      if (acc == null) {
        return null;
      }
      acc.root = new CaseE(scrut.root, c.binder(), c.altType(), List.copyOf(alts));
      acc.holes.addAll(scrut.holes);
      acc.nils.addAll(scrut.nils);
      acc.outerRefs.addAll(scrut.outerRefs);
      return acc;
    }
    return null;
  }

  /**
   * Resolve a case scrutinee for replay. The scrutinee is re-evaluated by
   * the template after the chain evaluated it, so it must be effect-free
   * (checked later); anything else fails closed here.
   */
  private Frag resolveScrutinee(Expr scrut, Scope scope, int depth) {
    if (depth > MAX_RESOLVE_DEPTH) {
      return null;
    }
    if (scrut instanceof App a && a.args().isEmpty()) {
      Frag f = new Frag();
      f.root = scrut;
      // A bare-variable scrutinee is replayed at the entry, so its key must
      // join the shadow gate like every other template-outer reference;
      // otherwise a rebinding between origin and entry would replay the
      // wrong binder. See Note [Enum-fold fusion].
      collectOuterRefs(scrut, f.outerRefs);
      return f;
    }
    if (scrut instanceof LitE) {
      Frag f = new Frag();
      f.root = scrut;
      return f;
    }
    if (scrut instanceof App || scrut instanceof OpE || scrut instanceof ConE) {
      Frag f = new Frag();
      f.root = scrut;
      collectOuterRefs(scrut, f.outerRefs);
      return f;
    }
    return null;
  }

  private static boolean isNilConRhs(ConRhs cr) {
    return "[]".equals(cr.con().name()) && cr.args().isEmpty();
  }

  // ------------------------------------------------------------ entry

  /** Matched strict fold consumer loop. See Note [Enum-fold fusion]. */
  private record Consumer(Bind bind, Closure cl, int listPos, List<Integer> threadPoss,
      Binder listFormal, CaseE bodyCase, Alt nilAlt, Alt consAlt, Binder headBinder,
      Binder tailBinder, App tailCall) {}

  /** Matched enumeration producer loop. See Note [Enum-fold fusion]. */
  private record Producer(Bind bind, Closure cl, List<Binder> formals, CaseE testCase, Alt baseAlt,
      Alt stepAlt, App selfCall, List<Bind> restBinds, String headKey, ConRhs headRhs,
      ConE consCell, boolean direct) {}

  /**
   * Attempt fusion at one application node. Fail-closed: any unfamiliar
   * shape returns null and the tree is unchanged.
   */
  private Expr tryFuseEntry(OptCtx ctx, App entry, Scope scope,
      Map<String, ConstructorView> ctors, Set<String> taken) {
    if (fusedTotal >= MAX_FUSED_PER_DOC) {
      return null;
    }
    String cKey = entry.fun().key();
    Bind cBind = scope.shapeBind(cKey);
    if (cBind == null || cBind.binder().exported()) {
      return null;
    }
    if (!(cBind.rhs() instanceof Closure cCl)) {
      return null;
    }
    Consumer con = matchConsumer(ctx, cBind, cCl, entry, ctors);
    if (con == null) {
      return null;
    }
    if (entry.args().size() != cCl.args().size()) {
      return null;
    }
    Arg listArg = entry.args().get(con.listPos);
    // Pre-sized: one actual per threaded position (see Note [B3 Opt Pass
    // Throughput]).
    List<Arg> threadArgs = new ArrayList<>(con.threadPoss.size());
    for (int tp : con.threadPoss) {
      threadArgs.add(entry.args().get(tp));
    }
    if (!(listArg instanceof VarArg lv)) {
      return null;
    }
    Frag frag = resolveVar(lv.id().key(), scope, ctx, ctors, cKey, 0);
    if (frag == null || frag.holes.isEmpty()) {
      return null;
    }
    // Every hole must resolve to a matched producer in scope.
    Producer first = null;
    for (Hole h : frag.holes) {
      Bind pBind = scope.shapeBind(h.prodKey);
      if (pBind == null || pBind.binder().exported()) {
        return null;
      }
      if (!(pBind.rhs() instanceof Closure pCl)) {
        return null;
      }
      Producer p = matchProducer(ctx, pBind, pCl, ctors);
      if (p == null) {
        return null;
      }
      if (first == null) {
        first = p;
      } else if (!first.bind.binder().id().key().equals(p.bind.binder().id().key())) {
        return null;
      }
      h.producer = p;
    }
    if (first.bind.binder().id().key().equals(cKey)) {
      return null;
    }
    // Freshen template-internal binders so the splice cannot collide
    // with sibling binders (pipeline assumes per-function key control).
    Frag fresh = freshenFrag(frag, taken);
    if (fresh == null) {
      return null;
    }
    // Shadow gate: every template-outer reference must resolve at the
    // entry to the same binder as at its origin.
    if (!shadowClosed(fresh.outerRefs, scope)) {
      return null;
    }
    // Effect gate: replayed template code must be effect-free by the
    // house keyword heuristic (chain runs first, template replays).
    if (templateHasEffect(fresh.root, fresh.filled)) {
      return null;
    }
    // Thread actuals must not be captured inside the template.
    Set<String> templateBound = collectBoundKeys(fresh.root);
    for (Arg ta : threadArgs) {
      for (String k : argKeys(ta)) {
        if (templateBound.contains(k)) {
          return null;
        }
      }
    }
    Expr fused = buildFused(ctx, con, threadArgs, fresh, scope, taken);
    if (fused == null) {
      return null;
    }
    ctx.recordRewrite(NAME, FUSE_ENUM_FOLD);
    fusedTotal++;
    droppedConsumers.add(cKey);
    return fused;
  }

  // ------------------------------------------------------------ consumer

  /** Match a strict fold loop over an explicit list formal. See Note [Enum-fold fusion]. */
  private Consumer matchConsumer(OptCtx ctx, Bind b, Closure cl, App entry,
      Map<String, ConstructorView> ctors) {
    if (cl.deadEnd() || cl.body() == null || cl.args().size() < 2) {
      return null;
    }
    if (!("reentrant".equals(cl.update()) || "jumped-to".equals(cl.update()))) {
      return null;
    }
    for (Binder a : cl.args()) {
      if (a.reps() == null || a.reps().contains(ghcjvm.compiler.Jstg.Rep.VOID)) {
        return null;
      }
    }
    if (!(cl.body() instanceof CaseE body)) {
      return null;
    }
    if (body.alts().size() != 2) {
      return null;
    }
    // See Note [Tick-transparent enum spine]: ticks in the arms are
    // evaluation-neutral and every consumer walk below (free-use counts,
    // bound keys, tail-call search) already descends through them; the
    // step-path spine phases peel/splice them verbatim and the base/nil
    // paths replay the arms verbatim. Only a ticked scrutinee still
    // refuses: {@link #isListScrutinee} keys on the bare formal entry.
    if (hasTick(body.scrut())) {
      return null;
    }
    int listPos = -1;
    for (int i = 0; i < cl.args().size(); i++) {
      String fk = cl.args().get(i).id().key();
      if (isListScrutinee(body.scrut(), fk)) {
        listPos = i;
      }
    }
    if (listPos < 0) {
      return null;
    }
    // Pre-sized: every formal but the list formal threads (see Note [B3
    // Opt Pass Throughput]).
    List<Integer> threadPoss = new ArrayList<>(cl.args().size());
    for (int i = 0; i < cl.args().size(); i++) {
      if (i != listPos) {
        threadPoss.add(i);
      }
    }
    Binder listF = cl.args().get(listPos);
    if (!isLifted(listF)) {
      return null;
    }
    // List formal used exactly once (the scrutinee).
    if (countFreeUsesAtMost(cl.body(), listF.id().key(), 1) != 1) {
      return null;
    }
    // The case binder must not leak into the arms.
    String caseB = body.binder().id().key();
    if (countFreeUsesAtMost(body, caseB, 0) != 0) {
      return null;
    }
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : body.alts()) {
      if ("data".equals(a.c()) && isNilKey(a.con(), ctors) && a.binders().isEmpty()) {
        if (nilAlt != null) {
          return null;
        }
        nilAlt = a;
      } else if ("data".equals(a.c()) && isConsKey(a.con(), ctors) && a.binders().size() == 2) {
        if (consAlt != null) {
          return null;
        }
        consAlt = a;
      } else {
        return null;
      }
    }
    if (nilAlt == null || consAlt == null) {
      return null;
    }
    String cKey = b.binder().id().key();
    // Nil arm: no reference to the consumer itself.
    if (countFreeUsesAtMost(nilAlt.rhs(), cKey, 0) != 0) {
      return null;
    }
    // Cons arm: binders, single self tail call on the cons tail, no other
    // use of the list formal, no rebinding of the loop keys.
    Binder headB = consAlt.binders().get(0);
    Binder tailB = consAlt.binders().get(1);
    Set<String> rebound = collectBoundKeys(consAlt.rhs());
    String lKey = listF.id().key();
    String ysKey = tailB.id().key();
    if (rebound.contains(cKey) || rebound.contains(ysKey) || rebound.contains(lKey)) {
      return null;
    }
    for (int tp : threadPoss) {
      if (rebound.contains(cl.args().get(tp).id().key())) {
        return null;
      }
    }
    App tailCall = findUniqueCall(consAlt.rhs(), cKey);
    if (tailCall == null || tailCall.args().size() != cl.args().size()) {
      return null;
    }
    int callListPos = -1;
    for (int i = 0; i < tailCall.args().size(); i++) {
      if (tailCall.args().get(i) instanceof VarArg v && v.id().key().equals(ysKey)) {
        callListPos = i;
      }
    }
    if (callListPos != listPos) {
      return null;
    }
    if (countFreeUsesAtMost(consAlt.rhs(), ysKey, 1) != 1) {
      return null;
    }
    if (countFreeUsesAtMost(consAlt.rhs(), lKey, 0) != 0) {
      return null;
    }
    ctx.recordMatch(NAME, "fold-consumer");
    return new Consumer(b, cl, listPos, List.copyOf(threadPoss), listF, body, nilAlt, consAlt,
        headB, tailB, tailCall);
  }

  private static boolean isLifted(Binder b) {
    return b.reps() != null && b.reps().size() == 1
        && ghcjvm.compiler.Jstg.Rep.LIFTED.equals(b.reps().get(0));
  }

  private static boolean isListScrutinee(Expr scrut, String formalKey) {
    if (scrut instanceof App a) {
      return a.fun().key().equals(formalKey) && a.args().isEmpty();
    }
    return false;
  }

  /** The single self-call in the arm, or null. Shadowing-aware. */
  private static App findUniqueCall(Expr e, String key) {
    List<App> out = new ArrayList<>();
    collectCalls(e, key, new HashSet<>(), out);
    return out.size() == 1 ? out.get(0) : null;
  }

  // ------------------------------------------------------------ producer

  /** Match an enumeration producer loop. See Note [Enum-fold fusion]. */
  private Producer matchProducer(OptCtx ctx, Bind b, Closure cl,
      Map<String, ConstructorView> ctors) {
    if (cl.deadEnd() || cl.body() == null || cl.args().isEmpty()) {
      return null;
    }
    if (!"reentrant".equals(cl.update())) {
      return null;
    }
    for (Binder a : cl.args()) {
      if (a.reps() == null || a.reps().contains(ghcjvm.compiler.Jstg.Rep.VOID)) {
        return null;
      }
    }
    // Direct strict-enum shape (the body is the test case itself, cons in
    // the step arm) normalizes into the same Producer below.
    // See Note [Direct enum producer].
    if (cl.body() instanceof CaseE directTest) {
      return matchDirectProducer(ctx, b, cl, directTest, ctors);
    }
    if (!(cl.body() instanceof LetE tLet) || tLet.rec() || tLet.binds().size() != 1) {
      return null;
    }
    if (hasTick(cl.body())) {
      return null;
    }
    Bind tailBind = tLet.binds().get(0);
    String tailKey = tailBind.binder().id().key();
    if (!(tailBind.rhs() instanceof Closure tailCl) || !tailCl.args().isEmpty()
        || tailCl.body() == null) {
      return null;
    }
    if (!(tailCl.body() instanceof CaseE test)) {
      return null;
    }
    if (test.alts().size() != 2) {
      return null;
    }
    if (!(test.scrut() instanceof OpE op) || !"primop".equals(op.op().k())) {
      return null;
    }
    // The test must mention at least one producer formal (it decides on it).
    boolean mentionsFormal = false;
    for (Binder a : cl.args()) {
      if (usesKey(test.scrut(), a.id().key())) {
        mentionsFormal = true;
      }
    }
    if (!mentionsFormal) {
      return null;
    }
    // Base/step identified by content, independent of test type: the base
    // arm evaluates to exactly nil, the step arm holds the single
    // self-call. This covers prim comparisons (lit base, default step) and
    // boolean/algebraic tests (data arms) uniformly.
    String pKey = b.binder().id().key();
    Alt baseAlt = null;
    Alt stepAlt = null;
    for (Alt a : test.alts()) {
      boolean nilRhs = a.binders().isEmpty() && a.rhs() instanceof ConE ce
          && isNilKey(ce.con(), ctors) && ce.args().isEmpty();
      boolean hasSelf = countFreeUsesAtMost(a.rhs(), pKey, 0) != 0;
      if (nilRhs && !hasSelf) {
        if (baseAlt != null) {
          return null;
        }
        baseAlt = a;
      } else if (hasSelf && !nilRhs) {
        if (stepAlt != null) {
          return null;
        }
        stepAlt = a;
      } else {
        return null;
      }
    }
    if (baseAlt == null || stepAlt == null) {
      return null;
    }
    // Exactly one self-call in the whole producer body, located in the step.
    if (countFreeUsesAtMost(cl.body(), pKey, 1) != 1) {
      return null;
    }
    App selfCall = findUniqueCall(stepAlt.rhs(), pKey);
    if (selfCall == null) {
      return null;
    }
    // Step arm must be a single-alt case computing the next index around
    // the self call (fail closed on anything else).
    if (!(stepAlt.rhs() instanceof CaseE stepCase) || stepCase.alts().size() != 1) {
      return null;
    }
    // No-progress step: a literal zero increment (`x +# 0#` / `x -# 0#`)
    // never advances the enumeration state, so the fused counting loop
    // would spin on a state the source already cannot leave. Refuse
    // cleanly (no match recorded); a variable step is carried verbatim
    // by the self call, so its (non)termination is unchanged.
    if (stepCase.scrut() instanceof OpE stepOp && stepOp.op() != null
        && ("+#".equals(stepOp.op().name()) || "-#".equals(stepOp.op().name()))
        && stepOp.args() != null && stepOp.args().size() == 2) {
      for (Arg a : stepOp.args()) {
        if (a instanceof ghcjvm.compiler.Jstg.LitArg la && la.lit() != null
            && "0".equals(la.lit().value())) {
          return null;
        }
      }
    }
    if (hasTick(stepAlt.rhs())) {
      return null;
    }
    // Tail value must not leak anywhere else in the producer body.
    if (countFreeUsesAtMost(tLet.body(), tailKey, 1) != 1) {
      return null;
    }
    // REST: nest of plain lets ending in a cons of a head value over t.
    List<Bind> restBinds = new ArrayList<>();
    Expr rest = tLet.body();
    while (rest instanceof LetE rl && !rl.rec()) {
      if (hasTick(rl)) {
        return null;
      }
      restBinds.addAll(rl.binds());
      rest = rl.body();
    }
    if (!(rest instanceof ConE cons) || !isConsKey(cons.con(), ctors) || cons.args().size() != 2) {
      return null;
    }
    if (!(cons.args().get(1) instanceof VarArg tv) || !tv.id().key().equals(tailKey)) {
      return null;
    }
    Arg headArg = cons.args().get(0);
    if (!(headArg instanceof VarArg hv)) {
      return null;
    }
    String headKey = hv.id().key();
    if (headKey.equals(tailKey)) {
      return null;
    }
    // The head var must be bound to a constructor application, either in
    // the REST nest or in an enclosing scope carried into the loop.
    ConRhs headRhs = null;
    for (Bind rb : restBinds) {
      if (rb.binder().id().key().equals(headKey) && rb.rhs() instanceof ConRhs cr) {
        headRhs = cr;
      }
      if (rb.binder().id().key().equals(tailKey)) {
        return null;
      }
      // REST lets must not call the producer (no nested enumeration).
      if (rb.rhs() instanceof Closure rcl && rcl.body() != null
          && countFreeUsesAtMost(rcl.body(), pKey, 0) != 0) {
        return null;
      }
    }
    if (headRhs == null) {
      return null;
    }
    if (headRhs.ticks() != null && !headRhs.ticks().isEmpty()) {
      return null;
    }
    // No second producer call anywhere in the body.
    ctx.recordMatch(NAME, "enum-producer");
    return new Producer(b, cl, List.copyOf(cl.args()), test, baseAlt, stepAlt, selfCall,
        List.copyOf(restBinds), headKey, headRhs, cons, false);
  }

  /**
   * Note [Direct enum producer]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A strict {@code [lo..hi]} worker whose body is the primop test case
   * itself (base arm exactly {@code []}, step arm a nest of single-alt
   * primop-next / self-tail / head-box cases ending in one {@code (:)}
   * over the self tail) normalizes to the thunk Producer: the self-tail
   * and head-box layers drop away, the head box is re-synthesized as the
   * sole rest bind, kept primop layers must thread into the self call,
   * and a literal zero step refuses exactly as in the thunk shape. The
   * one semantic difference is the base arm: a direct producer emits no
   * head cell on base, so the fused base path runs the consumer nil arm
   * at the loop threads instead of folding a final head (see
   * {@link #buildFused}). A formal head variable may stand in for the
   * box layer when an {@code I#} constructor view exists; anything else
   * (extra primop layers, multi-use binders, inline heads) refuses.
   */
  private Producer matchDirectProducer(OptCtx ctx, Bind b, Closure cl, CaseE test,
      Map<String, ConstructorView> ctors) {
    if (test.alts().size() != 2 || hasTick(cl.body())) {
      return null;
    }
    if (!(test.scrut() instanceof OpE) || !"primop".equals(((OpE) test.scrut()).op().k())) {
      return null;
    }
    boolean mentionsFormal = false;
    for (Binder a : cl.args()) {
      if (usesKey(test.scrut(), a.id().key())) {
        mentionsFormal = true;
      }
    }
    if (!mentionsFormal) {
      return null;
    }
    String pKey = b.binder().id().key();
    Alt baseAlt = null;
    Alt stepAlt = null;
    for (Alt a : test.alts()) {
      boolean nilRhs = a.rhs() instanceof ConE ce
          && isNilKey(ce.con(), ctors) && ce.args().isEmpty();
      if (nilRhs) {
        for (Binder bd : a.binders()) {
          if (countFreeUsesAtMost(a.rhs(), bd.id().key(), 0) != 0) {
            nilRhs = false;
          }
        }
      }
      boolean hasSelf = countFreeUsesAtMost(a.rhs(), pKey, 0) != 0;
      if (nilRhs && !hasSelf) {
        if (baseAlt != null) {
          return null;
        }
        baseAlt = a;
      } else if (hasSelf && !nilRhs) {
        if (stepAlt != null) {
          return null;
        }
        stepAlt = a;
      } else {
        return null;
      }
    }
    if (baseAlt == null || stepAlt == null || countFreeUsesAtMost(cl.body(), pKey, 1) != 1) {
      return null;
    }
    for (Binder bd : stepAlt.binders()) {
      if (countFreeUsesAtMost(stepAlt.rhs(), bd.id().key(), 0) != 0) {
        return null;
      }
    }
    List<CaseE> kept = new ArrayList<>();
    App selfCall = null;
    String tailKey = null;
    String headKey = null;
    Binder headBinder = null;
    ConRhs headRhs = null;
    Expr e = stepAlt.rhs();
    while (e instanceof CaseE c && c.alts().size() == 1
        && ("default".equals(c.alts().get(0).c()) || "data".equals(c.alts().get(0).c()))) {
      Alt alt = c.alts().get(0);
      Expr scrut = c.scrut();
      if (scrut instanceof OpE opE && "primop".equals(opE.op().k())) {
        if (opE.op() != null && ("+#".equals(opE.op().name()) || "-#".equals(opE.op().name()))
            && opE.args() != null && opE.args().size() == 2) {
          for (Arg a : opE.args()) {
            if (a instanceof LitArg la && la.lit() != null && "0".equals(la.lit().value())) {
              return null;
            }
          }
        }
        kept.add(c);
      } else if (scrut instanceof App app && app.fun().key().equals(pKey)) {
        if (selfCall != null) {
          return null;
        }
        selfCall = app;
        tailKey = c.binder().id().key();
      } else if (scrut instanceof ConE ce && ce.con() != null && "I#".equals(ce.con().name())
          && ce.args().size() == 1 && ce.args().get(0) instanceof VarArg
          && "data".equals(alt.c()) && alt.binders().size() == 1) {
        if (headKey != null || countFreeUsesAtMost(alt.rhs(), alt.binders().get(0).id().key(), 0) != 0) {
          return null;
        }
        headKey = c.binder().id().key();
        headBinder = c.binder();
        headRhs = new ConRhs("current", ce.con(), List.of(ce.args().get(0)), List.of());
      } else {
        return null;
      }
      e = alt.rhs();
    }
    if (!(e instanceof ConE cons) || !isConsKey(cons.con(), ctors) || cons.args().size() != 2) {
      return null;
    }
    if (!(cons.args().get(0) instanceof VarArg hv)) {
      return null;
    }
    if (headKey == null) {
      Binder formal = null;
      for (Binder a : cl.args()) {
        if (a.id().key().equals(hv.id().key())) {
          formal = a;
        }
      }
      Ident boxCon = null;
      for (ConstructorView cv : ctors.values()) {
        if (cv != null && cv.id() != null && "I#".equals(cv.id().name())) {
          boxCon = cv.id();
        }
      }
      if (formal == null || boxCon == null || formal.reps() == null
          || formal.reps().size() != 1
          || !ghcjvm.compiler.Jstg.Rep.INT.equals(formal.reps().get(0))) {
        return null;
      }
      headKey = hv.id().key();
      headBinder = new Binder(hv.id(), List.of(ghcjvm.compiler.Jstg.Rep.LIFTED), false);
      headRhs = new ConRhs("current", boxCon, List.of(hv), List.of());
    } else if (!hv.id().key().equals(headKey)) {
      return null;
    }
    Expr inner;
    if (cons.args().get(1) instanceof VarArg tv && tailKey != null
        && tv.id().key().equals(tailKey)) {
      inner = selfCall;
    } else {
      return null;
    }
    if (selfCall == null || selfCall.args().size() != cl.args().size()
        || countVarOccurrences(stepAlt.rhs(), headKey) != 1
        || (tailKey != null && countVarOccurrences(stepAlt.rhs(), tailKey) != 1)) {
      return null;
    }
    Set<String> selfArgKeys = new HashSet<>();
    for (Arg a : selfCall.args()) {
      if (a instanceof VarArg va) {
        selfArgKeys.add(va.id().key());
      }
    }
    for (CaseE kc : kept) {
      if (!selfArgKeys.contains(kc.binder().id().key())) {
        return null;
      }
    }
    Expr skel = inner;
    for (int i = kept.size() - 1; i >= 0; i--) {
      CaseE kc = kept.get(i);
      Alt ka = kc.alts().get(0);
      skel = new CaseE(kc.scrut(), kc.binder(), kc.altType(),
          List.of(new Alt(ka.c(), ka.con(), ka.lit(), ka.binders(), skel)));
    }
    Alt synthStep = new Alt(stepAlt.c(), stepAlt.con(), stepAlt.lit(), stepAlt.binders(), skel);
    Bind headBind = new Bind(headBinder, headRhs);
    ctx.recordMatch(NAME, "enum-producer-direct");
    return new Producer(b, cl, List.copyOf(cl.args()), test, baseAlt, synthStep, selfCall,
        List.of(headBind), headKey, headRhs, cons, true);
  }

  private static void collectCalls(Expr e, String key, Set<String> shadowed, List<App> out) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key) && !shadowed.contains(key)) {
        out.add(a);
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg) {
          // arguments are variables or literals only.
        }
      }
    } else if (e instanceof ConE c) {
      // no nested expressions beyond args.
    } else if (e instanceof OpE) {
      // no nested expressions beyond args.
    } else if (e instanceof CaseE c) {
      collectCalls(c.scrut(), key, shadowed, out);
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          alt.add(bd.id().key());
        }
        collectCalls(a.rhs(), key, alt, out);
      }
      return;
    } else if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          Set<String> fn = new HashSet<>(rhsScope);
          for (Binder a : cl.args()) {
            fn.add(a.id().key());
          }
          collectCalls(cl.body(), key, fn, out);
        }
      }
      Set<String> body = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      collectCalls(l.body(), key, body, out);
      return;
    } else if (e instanceof TickE t) {
      collectCalls(t.body(), key, shadowed, out);
      return;
    }
    // Leaf or arg-only node: nothing more to descend into.
  }

  // ------------------------------------------------------------ utilities

  /*
   * Note [Capped allocation-free free-use counts]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every matcher gate compares a free-use count against {@code 0} or
   * {@code 1}, yet the old walk counted the whole subtree and copied a
   * fresh {@code HashSet} per case alternative, let, and closure to
   * track shadowing. Shadowing of the single counted key is one
   * boolean: entering a scope that binds {@code key} flips it, leaving
   * restores the caller's value, and no other key's membership is ever
   * consulted. The capped walk ({@link #countFreeUsesAtMost}) threads
   * the remaining budget and unwinds as soon as the count exceeds the
   * cap the caller actually tests, returning {@code cap + 1} saturated
   * on refusal paths. Counts at or below the cap are exact, so every
   * gate (including the uncapped {@link #countFreeUses} delegate)
   * answers identically while refusal-heavy matcher sweeps over large
   * producer/consumer bodies exit after the first excess use.
   */

  /** Shadowing-aware free-use count of one key (exact, uncapped). */
  private static int countFreeUses(Expr e, String key) {
    return countFreeUsesCapped(e, key, false, Integer.MAX_VALUE);
  }

  /**
   * Free-use count saturated at {@code cap + 1}: exact when the true
   * count is at most {@code cap}, {@code cap + 1} (early exit) above.
   */
  private static int countFreeUsesAtMost(Expr e, String key, int cap) {
    return countFreeUsesCapped(e, key, false, cap);
  }

  private static boolean bindersContain(List<Binder> binders, String key) {
    for (Binder b : binders) {
      if (b.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static boolean bindsContain(List<Bind> binds, String key) {
    for (Bind b : binds) {
      if (b.binder().id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static int countFreeUsesCapped(Expr e, String key, boolean shadowed, int cap) {
    if (cap < 0) {
      return 0;
    }
    if (e instanceof App a) {
      int n = (!shadowed && a.fun().key().equals(key)) ? 1 : 0;
      if (n > cap) {
        return n;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed && v.id().key().equals(key)) {
          if (++n > cap) {
            return n;
          }
        }
      }
      return n;
    }
    if (e instanceof ConE c) {
      int n = 0;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !shadowed && v.id().key().equals(key)) {
          if (++n > cap) {
            return n;
          }
        }
      }
      return n;
    }
    if (e instanceof OpE o) {
      int n = 0;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !shadowed && v.id().key().equals(key)) {
          if (++n > cap) {
            return n;
          }
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countFreeUsesCapped(c.scrut(), key, shadowed, cap);
      if (n > cap) {
        return n;
      }
      boolean inner = shadowed || c.binder().id().key().equals(key);
      for (Alt a : c.alts()) {
        boolean altShadowed = inner || bindersContain(a.binders(), key);
        n += countFreeUsesCapped(a.rhs(), key, altShadowed, cap - n);
        if (n > cap) {
          return n;
        }
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      boolean rhsShadowed = shadowed || (l.rec() && bindsContain(l.binds(), key));
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          boolean fnShadowed = rhsShadowed || bindersContain(cl.args(), key);
          n += countFreeUsesCapped(cl.body(), key, fnShadowed, cap - n);
          if (n > cap) {
            return n;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !rhsShadowed && v.id().key().equals(key)) {
              if (++n > cap) {
                return n;
              }
            }
          }
        }
      }
      boolean bodyShadowed = shadowed || bindsContain(l.binds(), key);
      return n + countFreeUsesCapped(l.body(), key, bodyShadowed, cap - n);
    }
    if (e instanceof TickE t) {
      return countFreeUsesCapped(t.body(), key, shadowed, cap);
    }
    return 0;
  }

  /**
   * Unscoped variable occurrences (function and argument positions,
   * ignoring binders). Used for direct-producer layer binders, whose
   * scoped use count is hidden by their own binding case; the peel
   * structure already fixes every other occurrence site. See Note
   * [Direct enum producer].
   */
  private static int countVarOccurrences(Expr e, String key) {
    int n = 0;
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        n++;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
    } else if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
    } else if (e instanceof CaseE c) {
      n += countVarOccurrences(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countVarOccurrences(a.rhs(), key);
      }
    } else if (e instanceof LetE l) {
      for (Bind bd : l.binds()) {
        if (bd.rhs() instanceof Closure cl && cl.body() != null) {
          n += countVarOccurrences(cl.body(), key);
        } else if (bd.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && v.id().key().equals(key)) {
              n++;
            }
          }
        }
      }
      n += countVarOccurrences(l.body(), key);
    } else if (e instanceof TickE t) {
      n += countVarOccurrences(t.body(), key);
    }
    return n;
  }

  /** Whether an expression mentions one key (shadowing-aware). */
  private static boolean usesKey(Expr e, String key) {
    return countFreeUsesAtMost(e, key, 0) != 0;
  }

  /** Every key bound within an expression (binders, not references). */
  private static Set<String> collectBoundKeys(Expr e) {
    Set<String> out = new HashSet<>();
    collectBoundKeys(e, out);
    return out;
  }

  private static void collectBoundKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectBoundKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          out.add(bd.id().key());
        }
        collectBoundKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            out.add(a.id().key());
          }
          if (cl.body() != null) {
            collectBoundKeys(cl.body(), out);
          }
        }
      }
      collectBoundKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectBoundKeys(t.body(), out);
    }
  }

  private static boolean hasTick(Expr e) {
    if (e instanceof TickE) {
      return true;
    }
    if (e instanceof CaseE c) {
      if (hasTick(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasTick(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null && hasTick(cl.body())) {
          return true;
        }
      }
      return hasTick(l.body());
    }
    return false;
  }

  private static Set<String> argKeys(Arg arg) {
    if (arg instanceof VarArg v) {
      return Set.of(v.id().key());
    }
    return Set.of();
  }

  /**
   * Rough node count for inline-size gating, saturating at
   * {@code limit + 1}: the walk unwinds as soon as the count exceeds the
   * limit, so a huge producer body is never fully counted to answer a
   * small threshold. Returns the exact count at or below the limit, and
   * any value above the limit otherwise, so every {@code > limit}
   * decision is unchanged. See Note [Parent-pointer enum scope].
   */
  private static int nodeCountAtMost(Expr e, int limit) {
    int[] n = {0};
    nodeCountInto(e, limit, n);
    return n[0];
  }

  /** Adds subtree nodes, saturating at {@code limit + 1}; true when saturated. */
  private static boolean nodeCountInto(Expr e, int limit, int[] n) {
    if (e instanceof App a) {
      return addNodes(1 + a.args().size(), limit, n);
    }
    if (e instanceof ConE c) {
      return addNodes(1 + c.args().size(), limit, n);
    }
    if (e instanceof OpE o) {
      return addNodes(1 + o.args().size(), limit, n);
    }
    if (e instanceof CaseE c) {
      if (addNodes(1, limit, n) || nodeCountInto(c.scrut(), limit, n)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (addNodes(1, limit, n) || nodeCountInto(a.rhs(), limit, n)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      if (nodeCountInto(l.body(), limit, n)) {
        return true;
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          if (addNodes(1 + cl.args().size(), limit, n)
              || nodeCountInto(cl.body(), limit, n)) {
            return true;
          }
        } else if (addNodes(2, limit, n)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof TickE t) {
      return addNodes(1, limit, n) || nodeCountInto(t.body(), limit, n);
    }
    return addNodes(1, limit, n);
  }

  private static boolean addNodes(int k, int limit, int[] n) {
    n[0] += k;
    if (n[0] > limit) {
      n[0] = limit + 1;
      return true;
    }
    return false;
  }

  // ------------------------------------------------------------ gates

  /**
   * Shadow gate: every template-outer reference must denote the same
   * binder at the entry as at its origin. The entry scope records the
   * first occurrence of every key on the path; a mismatch means the entry
   * path rebinds the key and the splice would capture the wrong binder.
   */
  private static boolean shadowClosed(Set<String> outerRefs, Scope entryScope) {
    for (String k : outerRefs) {
      // Unbound keys resolve exactly as at their origin; keys bound once
      // on the entry path denote the same binder; rebound keys would
      // capture the wrong binder. See Note [Parent-pointer enum scope].
      if (!entryScope.boundOnPath(k)) {
        continue;
      }
      if (entryScope.reboundOnPath(k)) {
        return false;
      }
    }
    return true;
  }

  /**
   * House-style effect heuristic for replayed template code, mirroring the
   * existing nested-fusion effect analysis: names mentioning IO, STM,
   * concurrency, or throwing primitives fail closed. Pure data traversal
   * (lookups, parsing, primops, deconstructions) passes.
   */
  private static boolean templateHasEffect(Expr e, Set<Expr> filled) {
    if (filled.contains(e)) {
      return false;
    }
    if (e instanceof App a) {
      String k = a.fun().key().toLowerCase();
      if (k.contains("io") || k.contains("stm") || k.contains("mvar") || k.contains("tvar")
          || k.contains("putstr") || k.contains("fork") || k.contains("throw")
          || k.contains("mask") || k.contains("unsafe")) {
        return true;
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (templateHasEffect(c.scrut(), filled)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (templateHasEffect(a.rhs(), filled)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null
            && templateHasEffect(cl.body(), filled)) {
          return true;
        }
      }
      return templateHasEffect(l.body(), filled);
    }
    if (e instanceof TickE t) {
      return templateHasEffect(t.body(), filled);
    }
    return false;
  }

  /** Free-variable references of an expression (unscoped walk). */
  private static void collectOuterRefs(Expr e, Set<String> out) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof ConE c) {
      out.add(c.con().key());
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof CaseE c) {
      collectOuterRefs(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectOuterRefs(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          collectOuterRefs(cl.body(), out);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v) {
              out.add(v.id().key());
            }
          }
        }
      }
      collectOuterRefs(l.body(), out);
    } else if (e instanceof TickE t) {
      collectOuterRefs(t.body(), out);
    }
  }

  // ------------------------------------------------------------ freshening

  /**
   * Alpha-rename every binder bound within the template to a fresh key,
   * leaving outer references intact. Returns null when any step fails.
   * See Note [Enum-fold fusion].
   */
  private Frag freshenFrag(Frag frag, Set<String> taken) {
    Map<String, Ident> internals = collectInternalBinders(frag.root);
    Map<String, String> renaming = new LinkedHashMap<>();
    Map<String, Ident> freshIdents = new LinkedHashMap<>();
    for (Map.Entry<String, Ident> e : internals.entrySet()) {
      Ident fresh = freshLocalId(e.getValue().name() + "_efl", taken);
      renaming.put(e.getKey(), fresh.key());
      freshIdents.put(e.getKey(), fresh);
    }
    Expr root = renameRefs(frag.root, renaming, freshIdents, new HashSet<>());
    if (root == null) {
      return null;
    }
    Frag out = new Frag();
    out.root = root;
    Set<String> allRefs = new LinkedHashSet<>();
    collectOuterRefs(root, allRefs);
    Set<String> boundNow = collectBoundKeys(root);
    for (String k : allRefs) {
      if (!boundNow.contains(k)) {
        out.outerRefs.add(k);
      }
    }
    // Holes are located by identity after freshening.
    Map<Expr, Expr> oldToNew = new java.util.IdentityHashMap<>();
    if (!alignHoles(frag.root, root, oldToNew)) {
      return null;
    }
    for (Hole h : frag.holes) {
      Expr nw = oldToNew.get(h.node);
      if (!(nw instanceof App na)) {
        return null;
      }
      // Hole arguments are renamed with exactly the binders on the path
      // from the template root to the hole: an argument denoting a
      // template-internal binder follows it to the fresh key, while an
      // argument denoting an outer binding keeps its key even when a
      // template-internal binder reuses that key.
      Set<String> boundAbove = new HashSet<>();
      if (!boundOnPath(frag.root, h.node, new HashSet<>(), boundAbove)) {
        return null;
      }
      List<Arg> pargs = new ArrayList<>();
      for (Arg a : h.pargs) {
        Arg r = renameHoleArg(a, boundAbove, renaming, freshIdents);
        if (r == null) {
          return null;
        }
        pargs.add(r);
      }
      String newProd = renaming.getOrDefault(h.prodKey, h.prodKey);
      Hole nh = new Hole(newProd, List.copyOf(pargs), na);
      nh.producer = h.producer;
      out.holes.add(nh);
    }
    for (ConE nil : frag.nils) {
      Expr nw = oldToNew.get(nil);
      if (!(nw instanceof ConE nc)) {
        return null;
      }
      out.nils.add(nc);
    }
    return out;
  }

  /** Collect every binder identity bound inside an expression (key to ident). */
  private Map<String, Ident> collectInternalBinders(Expr e) {
    Map<String, Ident> out = new LinkedHashMap<>();
    collectInternalBindersInto(e, out);
    return out;
  }

  private void collectInternalBindersInto(Expr e, Map<String, Ident> out) {
    if (e instanceof CaseE c) {
      out.putIfAbsent(c.binder().id().key(), c.binder().id());
      collectInternalBindersInto(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          out.putIfAbsent(bd.id().key(), bd.id());
        }
        collectInternalBindersInto(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.putIfAbsent(b.binder().id().key(), b.binder().id());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            out.putIfAbsent(a.id().key(), a.id());
          }
          if (cl.body() != null) {
            collectInternalBindersInto(cl.body(), out);
          }
        }
      }
      collectInternalBindersInto(l.body(), out);
    } else if (e instanceof TickE t) {
      collectInternalBindersInto(t.body(), out);
    }
  }

  /**
   * Rebuild an expression with renamed binders and references. {@code bound}
   * carries exactly the template-internal binder keys on the path from the
   * template root: a reference is renamed if and only if its key is both in
   * the renaming domain and bound above it, so references to outer bindings
   * keep their keys even under a colliding template-internal binder. Every
   * binder in the template is renamed (the renaming domain covers the whole
   * tree), so same-key nested binders merge onto one fresh key while
   * nearest-binder resolution is preserved.
   */
  private Expr renameRefs(Expr e, Map<String, String> renaming, Map<String, Ident> freshIdents,
      Set<String> bound) {
    if (e instanceof App a) {
      Ident fun = a.fun();
      if (renaming.containsKey(fun.key()) && bound.contains(fun.key())) {
        fun = freshIdents.get(fun.key());
      }
      List<Arg> args = new ArrayList<>();
      for (Arg arg : a.args()) {
        Arg r = renameArgInScope(arg, renaming, freshIdents, bound);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : c.args()) {
        Arg r = renameArgInScope(arg, renaming, freshIdents, bound);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : o.args()) {
        Arg r = renameArgInScope(arg, renaming, freshIdents, bound);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = renameRefs(c.scrut(), renaming, freshIdents, bound);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      Binder nb = renameBinder(c.binder(), renaming, freshIdents);
      if (nb == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        List<Binder> bds = new ArrayList<>();
        for (Binder bd : a.binders()) {
          Binder r = renameBinder(bd, renaming, freshIdents);
          if (r == null) {
            return null;
          }
          bds.add(r);
          alt.add(bd.id().key());
        }
        Expr rhs = renameRefs(a.rhs(), renaming, freshIdents, alt);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(bds), rhs));
      }
      return new CaseE(scrut, nb, c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        Binder nb = renameBinder(b.binder(), renaming, freshIdents);
        if (nb == null) {
          return null;
        }
        Rhs rhs = renameRhs(b.rhs(), renaming, freshIdents, rhsScope);
        if (rhs == null) {
          return null;
        }
        binds.add(new Bind(nb, rhs));
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      Expr be = renameRefs(l.body(), renaming, freshIdents, body);
      if (be == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = renameRefs(t.body(), renaming, freshIdents, bound);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return e;
  }

  private Binder renameBinder(Binder b, Map<String, String> renaming,
      Map<String, Ident> freshIdents) {
    Ident n = freshIdents.get(b.id().key());
    if (n == null) {
      return null;
    }
    return new Binder(n, b.reps(), b.exported());
  }

  private Rhs renameRhs(Rhs rhs, Map<String, String> renaming, Map<String, Ident> freshIdents,
      Set<String> bound) {
    if (rhs instanceof Closure c) {
      Set<String> inner = new HashSet<>(bound);
      List<Binder> args = new ArrayList<>();
      for (Binder a : c.args()) {
        Binder r = renameBinder(a, renaming, freshIdents);
        if (r == null) {
          return null;
        }
        args.add(r);
        inner.add(a.id().key());
      }
      List<Ident> free = new ArrayList<>();
      for (Ident f : c.free()) {
        // A free variable resolving to a template-internal binder above the
        // closure follows it to the fresh key; anything else stays.
        if (renaming.containsKey(f.key()) && bound.contains(f.key())) {
          free.add(freshIdents.get(f.key()));
        } else {
          free.add(f);
        }
      }
      Expr body = c.body() == null ? null : renameRefs(c.body(), renaming, freshIdents, inner);
      if (c.body() != null && body == null) {
        return null;
      }
      return new Closure(c.update(), c.ccs(), List.copyOf(free), List.copyOf(args), body,
          c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs c) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : c.args()) {
        Arg r = renameArgInScope(arg, renaming, freshIdents, bound);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new ConRhs(c.ccs(), c.con(), List.copyOf(args), c.ticks());
    }
    return rhs;
  }

  /**
   * Rename one hole argument with the template-internal binders on the path
   * from the template root to the hole. See {@link #renameRefs} for the
   * bound-set rule.
   */
  private Arg renameHoleArg(Arg arg, Set<String> boundAbove,
      Map<String, String> renaming, Map<String, Ident> freshIdents) {
    if (arg instanceof VarArg v) {
      String k = v.id().key();
      if (renaming.containsKey(k) && boundAbove.contains(k)) {
        return new VarArg(freshIdents.get(k));
      }
      return arg;
    }
    return arg;
  }

  /**
   * Binder keys bound on the path from {@code root} to (excluding) {@code
   * target}, or false when {@code target} is not under {@code root}.
   * Arguments carry no expressions, so a hole is always found by identity at
   * an application node, never strictly inside another application's
   * arguments. See Note [Enum-fold fusion].
   */
  private static boolean boundOnPath(Expr root, Expr target, Set<String> bound,
      Set<String> out) {
    if (root == target) {
      out.addAll(bound);
      return true;
    }
    if (root instanceof CaseE c) {
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      if (boundOnPath(c.scrut(), target, bound, out)) {
        return true;
      }
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          alt.add(bd.id().key());
        }
        if (boundOnPath(a.rhs(), target, alt, out)) {
          return true;
        }
      }
      return false;
    }
    if (root instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          Set<String> fn = new HashSet<>(rhsScope);
          for (Binder a : cl.args()) {
            fn.add(a.id().key());
          }
          if (boundOnPath(cl.body(), target, fn, out)) {
            return true;
          }
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      return boundOnPath(l.body(), target, body, out);
    }
    if (root instanceof TickE t) {
      return boundOnPath(t.body(), target, bound, out);
    }
    return false;
  }

  private Arg renameArgInScope(Arg arg, Map<String, String> renaming,
      Map<String, Ident> freshIdents, Set<String> bound) {
    if (arg instanceof VarArg v) {
      String k = v.id().key();
      if (renaming.containsKey(k) && bound.contains(k)) {
        return new VarArg(freshIdents.get(k));
      }
      return arg;
    }
    return arg;
  }

  /** Align template holes/nils with their freshened counterparts by structure. */
  private boolean alignHoles(Expr oldE, Expr newE, Map<Expr, Expr> oldToNew) {
    oldToNew.put(oldE, newE);
    if (oldE instanceof CaseE o && newE instanceof CaseE n
        && o.alts().size() == n.alts().size()) {
      if (!alignHoles(o.scrut(), n.scrut(), oldToNew)) {
        return false;
      }
      for (int i = 0; i < o.alts().size(); i++) {
        if (!alignHoles(o.alts().get(i).rhs(), n.alts().get(i).rhs(), oldToNew)) {
          return false;
        }
      }
      return true;
    }
    if (oldE instanceof LetE o && newE instanceof LetE n
        && o.binds().size() == n.binds().size()) {
      for (int i = 0; i < o.binds().size(); i++) {
        Rhs or_ = o.binds().get(i).rhs();
        Rhs nr = n.binds().get(i).rhs();
        if (or_ instanceof Closure oc && nr instanceof Closure nc && oc.body() != null
            && nc.body() != null) {
          if (!alignHoles(oc.body(), nc.body(), oldToNew)) {
            return false;
          }
        }
      }
      return alignHoles(o.body(), n.body(), oldToNew);
    }
    if (oldE instanceof TickE o && newE instanceof TickE n) {
      return alignHoles(o.body(), n.body(), oldToNew);
    }
    return true;
  }

  /** Mint a fresh local identity avoiding every taken key. */
  private Ident freshLocalId(String baseName, Set<String> taken) {
    for (int i = 0; i < 100000; i++) {
      int ord = FRESH_ORD_BASE + freshSeq++;
      String name = baseName + ord;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("ns", "v");
      m.put("name", name);
      m.put("ord", ord);
      String key = ghcjvm.rts.Json.render(m);
      if (!taken.contains(key)) {
        taken.add(key);
        return new Ident(key, "binding", null, null, "v", name, null, ord);
      }
    }
    throw new IllegalStateException("fresh key space exhausted for " + baseName);
  }

  // ------------------------------------------------------------ fused builder

  /**
   * True when every tail-call thread argument is loop-bound: a threaded
   * loop parameter or the producer head value. See Note [Enum-fold
   * fusion].
   */
  private static boolean loopBoundOnly(List<Arg> threadArgs, Set<String> loopThreadKeys,
      String headKey) {
    for (Arg na : threadArgs) {
      if (!(na instanceof VarArg nv) || (!loopThreadKeys.contains(nv.id().key())
          && !nv.id().key().equals(headKey))) {
        return false;
      }
    }
    return true;
  }

  /*
   * Note [Tick-transparent enum spine]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Profiled {@code foldl'} consumers tick the seq spine: {@code let s =
   * acc +# h in case tick[s] of _ -> tick[C(t, s)]}. The spine machinery
   * refused every tick on the step path (peel, cover, and splice alike),
   * and {@code matchConsumer} vetoed any tick in the consumer body
   * outright, so the canonical strict-fold shape fused only unticked.
   * Ticks are
   * evaluation-neutral annotations with no binders, effects, or demand,
   * so all three phases now treat them transparently: {@code peelSpine}
   * walks through them recording the wrapper, {@code spineCovers}
   * unwraps a ticked scrutinee when testing whether a combining let is
   * forced by its seq case, and {@code spliceSpine} rebuilds the tick
   * verbatim around the fused tail turn. The combining computation still
   * runs exactly once per element at the same program point; the tick
   * keeps its original scope and attribution. A bare lazy combining let
   * (no forcing case, ticked or not) and literal thread arguments still
   * fail closed, and every other peel refusal (recursive lets, multi-alt
   * or multi-binder cases, applications/constructors/primops on the
   * path) is unchanged.
   */
  /**
   * Peel the wrapper spine from a cons-arm root down to the tail call:
   * non-recursive lets and single-alt cases with at most one alt binder.
   * A single-alt case is either a seq-style default case or a
   * single-field constructor unboxing (such as the {@code Wrap} unbox a
   * boxed-element consumer needs before combining); both evaluate their
   * scrutinee before running the arm, so splicing them around the
   * step-path tail turn preserves order. Returns the wrappers
   * outer-to-inner, or null when the path to the tail call crosses any
   * other node (applications, constructors, primops, multi-alt or
   * multi-binder cases, recursive lets); ticks peel and splice verbatim
   * (see Note [Tick-transparent enum spine]). See Note [Enum-fold
   * fusion].
   */
  private static List<Expr> peelSpine(Expr root, App tail) {
    List<Expr> out = new ArrayList<>();
    Expr e = root;
    while (e != tail) {
      // See Note [Tick-transparent enum spine]: ticks on the step path are
      // evaluation-neutral wrappers; peel and splice them verbatim.
      if (e instanceof TickE t) {
        out.add(t);
        e = t.body();
      } else if (e instanceof LetE l && !l.rec()) {
        out.add(l);
        e = l.body();
      } else if (e instanceof CaseE c && c.alts().size() == 1) {
        Alt a = c.alts().get(0);
        boolean seq = "default".equals(a.c());
        boolean unbox = "data".equals(a.c()) && a.con() != null;
        if (a.binders().size() > 1 || (!seq && !unbox)) {
          return null;
        }
        out.add(c);
        e = a.rhs();
      } else {
        return null;
      }
    }
    return out;
  }

  /**
   * True when every tail-call thread argument is bound on the step path:
   * a threaded loop parameter, the producer head value, a peeled case
   * binder, or a peeled let binder forced by a single-alt case over it
   * between its let and the tail call (the `foldl'` seq shape, e.g.
   * `let s = acc +# h in case s of _ -> C(t, s)`; a single-field
   * unboxing case counts as a force for the value it scrutinizes).
   * A bare lazy combining let is never forced on the spine and stays
   * refused, as does any literal. See Note [Enum-fold fusion].
   */
  private static boolean spineCovers(List<Expr> spine, List<Arg> threadArgs,
      Set<String> loopThreadKeys, String headKey) {
    Set<String> letKeys = new HashSet<>();
    Set<String> caseKeys = new HashSet<>();
    Set<String> forcedKeys = new HashSet<>();
    for (Expr w : spine) {
      if (w instanceof LetE l) {
        for (Bind b : l.binds()) {
          letKeys.add(b.binder().id().key());
        }
      } else if (w instanceof CaseE c) {
        // See Note [Tick-transparent enum spine]: a ticked scrutinee
        // (`case tick[s] of _ -> ...`) forces the let binder identically.
        Expr scrut = c.scrut();
        while (scrut instanceof TickE t) {
          scrut = t.body();
        }
        if (scrut instanceof App s && s.args().isEmpty()
            && letKeys.contains(s.fun().key())) {
          forcedKeys.add(s.fun().key());
        }
        // The case binder denotes the forced scrutinee value, so it may
        // feed the tail call exactly like a forced let binder.
        caseKeys.add(c.binder().id().key());
        for (Binder bd : c.alts().get(0).binders()) {
          caseKeys.add(bd.id().key());
        }
      }
    }
    Set<String> allowed = new HashSet<>(loopThreadKeys);
    allowed.add(headKey);
    allowed.addAll(caseKeys);
    for (String k : letKeys) {
      if (forcedKeys.contains(k)) {
        allowed.add(k);
      }
    }
    for (Arg na : threadArgs) {
      if (!(na instanceof VarArg nv) || !allowed.contains(nv.id().key())) {
        return false;
      }
    }
    return true;
  }

  /**
   * Wrap the step-path tail turn in the peeled combining wrappers with
   * fresh binders. The wrappers evaluate the arm-local combining values
   * at the same point relative to the tail call as the source cons arm,
   * so the fused loop runs the source combining computation once per
   * element exactly as the source loop did. Fresh keys (drawn from the
   * document key supply) keep the spliced binders distinct from the base
   * path copies and from every producer key; references remap through
   * {@link #renameRefs}, which is shadowing-aware and rewrites closure
   * free lists consistently. Returns null when any wrapper fails to
   * freshen so the site fails closed. See Note [Enum-fold fusion].
   */
  private Expr spliceSpine(List<Expr> spine, Expr tailLoop, Set<String> taken) {
    Expr region = tailLoop;
    for (int i = spine.size() - 1; i >= 0; i--) {
      Expr w = spine.get(i);
      if (w instanceof LetE l) {
        region = new LetE(l.noEscape(), l.rec(), List.copyOf(l.binds()), region);
      } else if (w instanceof CaseE c) {
        Alt a = c.alts().get(0);
        region = new CaseE(c.scrut(), c.binder(), c.altType(),
            List.of(new Alt(a.c(), a.con(), a.lit(), List.copyOf(a.binders()), region)));
      } else if (w instanceof TickE t) {
        // See Note [Tick-transparent enum spine].
        region = new TickE(t.tick(), region);
      } else {
        return null;
      }
    }
    Map<String, Ident> internal = collectInternalBinders(region);
    if (internal.isEmpty()) {
      return null;
    }
    Map<String, String> renaming = new LinkedHashMap<>();
    Map<String, Ident> freshIdents = new LinkedHashMap<>();
    for (Map.Entry<String, Ident> e : internal.entrySet()) {
      Ident f = freshLocalId(e.getValue().name() + "_cmb", taken);
      renaming.put(e.getKey(), f.key());
      freshIdents.put(e.getKey(), f);
    }
    return renameRefs(region, renaming, freshIdents, new HashSet<>());
  }

  /**
   * Build the fused counting loop for one consumer call site.
   *
   * <p>The fused loop threads the producer formals plus the consumer
   * accumulator as parameters. Its body is the producer test with the step's
   * self-call replaced by the consumer tail turn (which recurs with the
   * producer's next state and the consumer's next accumulator) and the base
   * arm replaced by the final-element fold: the producer emits a head cell
   * even when its test takes the base arm, so the base path replays the
   * consumer cons arm over the final head with the empty tail (whose
   * recursive call is the consumer nil arm at the loop accumulator).
   * The single template hole (the producer seed call) becomes the loop
   * entry call; template nils become the consumer nil arm at the entry
   * accumulator. Every splice is keyed only on binder keys, formal counts,
   * representations, and expression shapes. See Note [Enum-fold fusion].
   */
  private Expr buildFused(OptCtx ctx, Consumer con, List<Arg> threadArgs, Frag fresh,
      Scope scope, Set<String> taken) {
    // Single-enumeration templates only: exactly one producer seed call.
    // Multiple holes (independent enumerations sharing one consumer) keep
    // the original shape; duplicating the consumer across enumerations
    // would replay its effects and is refused here.
    if (fresh.holes.size() != 1) {
      return null;
    }
    Hole hole = fresh.holes.get(0);
    if (hole.producer == null) {
      return null;
    }
    Producer prod = hole.producer;
    if (hole.pargs.size() != prod.formals.size()) {
      return null;
    }
    if (nodeCountAtMost(fresh.root, 1000) > 1000
        || nodeCountAtMost(con.consAlt.rhs(), 1000) > 1000
        || nodeCountAtMost(con.nilAlt.rhs(), 500) > 500
        || nodeCountAtMost(prod.testCase, 1500) > 1500) {
      return null;
    }
    String cKey = con.bind.binder().id().key();
    String lKey = con.listFormal.id().key();
    String headConsKey = con.consAlt.binders().get(0).id().key();
    String tailConsKey = con.consAlt.binders().get(1).id().key();
    List<String> threadKeys = new ArrayList<>();
    for (int tp : con.threadPoss) {
      threadKeys.add(con.cl.args().get(tp).id().key());
    }
    // The nil arm runs with no list in scope: it must not reference the
    // list formal or the cons pattern variables.
    if (usesKey(con.nilAlt.rhs(), lKey) || usesKey(con.nilAlt.rhs(), headConsKey)
        || usesKey(con.nilAlt.rhs(), tailConsKey)) {
      return null;
    }
    // Disjointness: consumer-arm free references must not collide with any
    // producer key (formals or internal binders). Splicing merges two
    // functions' trees and textual substitution cannot tell same-key
    // different variables apart, so any overlap fails the site closed.
    Set<String> prodKeys = new HashSet<>();
    for (Binder f : prod.formals) {
      prodKeys.add(f.id().key());
    }
    prodKeys.addAll(collectBoundKeys(prod.testCase));
    collectBindKeysFromBinds(prod.restBinds, prodKeys);
    Set<String> conFree = new HashSet<>();
    collectFreeKeys(con.consAlt.rhs(), conFree);
    collectFreeKeys(con.nilAlt.rhs(), conFree);
    conFree.removeAll(threadKeys);
    conFree.remove(headConsKey);
    conFree.remove(tailConsKey);
    conFree.remove(cKey);
    if (!Collections.disjoint(conFree, prodKeys)) {
      return null;
    }
    // Mint loop identity and parameters. Representations mirror the
    // sources so the loop keeps the producer state and accumulator shapes.
    Ident loopId = freshLocalId("efl_loop", taken);
    List<Binder> params = new ArrayList<>();
    Map<String, Arg> subF = new LinkedHashMap<>();
    for (Binder f : prod.formals) {
      Ident pf = freshLocalId(f.id().name() + "_efl", taken);
      params.add(new Binder(pf, f.reps(), false));
      subF.put(f.id().key(), new VarArg(pf));
    }
    List<Ident> threadFresh = new ArrayList<>();
    for (int tp : con.threadPoss) {
      Binder tf = con.cl.args().get(tp);
      Ident pf = freshLocalId(tf.id().name() + "_efl", taken);
      threadFresh.add(pf);
      params.add(new Binder(pf, tf.reps(), false));
    }
    // The consumer head variable denotes the producer head value.
    Ident headKeyIdent = null;
    for (Bind rb : prod.restBinds) {
      if (rb.binder().id().key().equals(prod.headKey)) {
        headKeyIdent = rb.binder().id();
      }
    }
    if (headKeyIdent == null) {
      return null;
    }
    // Consumer cons arm with accumulator and head instantiated; the single
    // self tail call on the cons tail is located for rewriting.
    Map<String, Arg> sub1 = new LinkedHashMap<>();
    for (int i = 0; i < con.threadPoss.size(); i++) {
      sub1.put(threadKeys.get(i), new VarArg(threadFresh.get(i)));
    }
    sub1.put(headConsKey, new VarArg(headKeyIdent));
    Expr consArm = substAll(sub1, con.consAlt.rhs());
    if (consArm == null) {
      return null;
    }
    App tailCall = findUniqueCall(consArm, cKey);
    // Any threaded width fuses (a strict fold may carry extra scalars,
    // e.g. a zip accumulator, beside the list): the tail call must be
    // saturated at the consumer arity, whatever that arity is.
    if (tailCall == null || tailCall.args().size() != con.cl.args().size()) {
      return null;
    }
    Arg tailListArg = tailCall.args().get(con.listPos);
    if (!(tailListArg instanceof VarArg tv) || !tv.id().key().equals(tailConsKey)) {
      return null;
    }
    List<Arg> newThreadArgs = new ArrayList<>();
    for (int tp : con.threadPoss) {
      newThreadArgs.add(tailCall.args().get(tp));
    }
    // Loop-bound thread arguments, or arm-local combining values forced by
    // a seq case on the cons-arm spine (see Note [Enum-fold fusion]):
    // a bare lazy combining let (e.g. `let s = acc +# h in C(t, s)`)
    // has no manifest evaluation order and a literal has no expression
    // form the base path could splice, so both still fail the site
    // closed. A combining let forced by a single-default-alt case on
    // the spine (e.g. `let s = acc +# h in case s of _ -> C(t, s)`,
    // the shape GHC emits for `foldl'`/`sum` over `enumFromTo`) runs at
    // the same point relative to the tail call in the fused loop, so its
    // wrappers travel into the step path with fresh binders (see
    // spliceSpine) instead of dangling.
    Set<String> loopThreadKeys = new HashSet<>();
    for (Ident tf : threadFresh) {
      loopThreadKeys.add(tf.key());
    }
    List<Expr> spine = null;
    if (!loopBoundOnly(newThreadArgs, loopThreadKeys, prod.headKey)) {
      spine = peelSpine(consArm, tailCall);
      if (spine == null || !spineCovers(spine, newThreadArgs, loopThreadKeys, prod.headKey)) {
        return null;
      }
    }
    // Thread values for the base path: the producer emits a head cell even
    // when its test takes the base arm, so the base path replays the
    // consumer cons arm over the final head with the empty tail (whose
    // recursive call is the consumer nil arm at the loop accumulator).
    // Only accepted thread arguments survive here, as refused above: the
    // base path carries the original combining wrappers verbatim, so the
    // arm-local keys stay bound there exactly as in the source loop.
    Map<String, Arg> subNx = new LinkedHashMap<>();
    for (int i = 0; i < con.threadPoss.size(); i++) {
      subNx.put(threadKeys.get(i), newThreadArgs.get(i));
    }
    Expr nilNext = substAll(subNx, con.nilAlt.rhs());
    if (nilNext == null) {
      return null;
    }
    Map<String, Arg> subT = new LinkedHashMap<>();
    for (int i = 0; i < con.threadPoss.size(); i++) {
      subT.put(threadKeys.get(i), threadArgs.get(i));
    }
    Expr nilTpl = substAll(subT, con.nilAlt.rhs());
    if (nilTpl == null) {
      return null;
    }
    // Direct producer base: no head cell exists, so the loop threads run
    // straight into the consumer nil arm. See Note [Direct enum producer].
    Expr nilLoop = prod.direct ? substAll(sub1, con.nilAlt.rhs()) : null;
    if (prod.direct && nilLoop == null) {
      return null;
    }
    // Producer step with the self-call replaced by the consumer tail turn:
    // recur with the producer's next state and the consumer's next acc.
    // With a combining spine the tail turn is wrapped in the freshened
    // combining wrappers so the arm-local thread arguments stay bound.
    List<Arg> tailArgs = new ArrayList<>(prod.selfCall.args());
    tailArgs.addAll(newThreadArgs);
    Expr tailLoop = new App(loopId, List.copyOf(tailArgs));
    Expr stepTurn = tailLoop;
    if (spine != null) {
      stepTurn = spliceSpine(spine, tailLoop, taken);
      if (stepTurn == null) {
        return null;
      }
    }
    Expr stepWithCons = replaceNode(prod.stepAlt.rhs(), prod.selfCall, stepTurn);
    if (stepWithCons == null) {
      return null;
    }
    // The head computation scopes over the step; freshen every internal
    // binder so spliced producer code cannot capture sibling binders.
    Expr stepFull = new LetE(false, false, List.copyOf(prod.restBinds), stepWithCons);
    // The head computation scopes over the base path exactly as over the
    // step path: the final element is folded, never dropped.
    Expr consBase = replaceNode(consArm, tailCall, nilNext);
    if (consBase == null) {
      return null;
    }
    Expr baseFull = prod.direct ? nilLoop
        : new LetE(false, false, List.copyOf(prod.restBinds), consBase);
    Alt baseAlt = new Alt(prod.baseAlt.c(), prod.baseAlt.con(), prod.baseAlt.lit(),
        List.of(), baseFull);
    Alt stepAlt = new Alt(prod.stepAlt.c(), prod.stepAlt.con(), prod.stepAlt.lit(),
        prod.stepAlt.binders(), stepFull);
    Expr testFull = new CaseE(prod.testCase.scrut(), prod.testCase.binder(),
        prod.testCase.altType(), List.of(baseAlt, stepAlt));
    Map<String, Ident> ibinders = collectInternalBinders(testFull);
    if (!ibinders.containsKey(prod.headKey)) {
      return null;
    }
    Map<String, String> renaming = new LinkedHashMap<>();
    Map<String, Ident> freshIdents = new LinkedHashMap<>();
    for (Map.Entry<String, Ident> e : ibinders.entrySet()) {
      Ident f = freshLocalId(e.getValue().name() + "_efl", taken);
      renaming.put(e.getKey(), f.key());
      freshIdents.put(e.getKey(), f);
    }
    Expr testFresh = renameRefs(testFull, renaming, freshIdents, new HashSet<>());
    if (testFresh == null) {
      return null;
    }
    // Thread the loop parameters through the producer state references.
    Expr loopBody = substAll(subF, testFresh);
    if (loopBody == null) {
      return null;
    }
    // Exact free list for the synthesized closure: every referenced ident
    // that is neither bound inside nor a loop parameter. The loop names
    // itself in free (house convention for synthesized rec loops: Rule 3 in
    // JstgVerify requires the self reference to be captured). Anything
    // outside the document key space fails closed.
    Set<String> boundAbove = new HashSet<>();
    for (Binder p : params) {
      boundAbove.add(p.id().key());
    }
    Map<String, Ident> refIdents = new LinkedHashMap<>();
    collectRefIdents(loopBody, refIdents, new HashSet<>());
    List<Ident> free = new ArrayList<>();
    Set<String> freeKeys = new HashSet<>();
    for (Map.Entry<String, Ident> e : refIdents.entrySet()) {
      String k = e.getKey();
      if (boundAbove.contains(k)) {
        continue;
      }
      if (!taken.contains(k)) {
        return null;
      }
      free.add(e.getValue());
      freeKeys.add(k);
    }
    // Shadow gate: every spliced free reference must denote the same binder
    // at the entry as at its origin. Dangling gates: loop code sits outside
    // the template lets, template nil fills sit inside them.
    Set<String> spliceKeys = new HashSet<>(freeKeys);
    spliceKeys.addAll(conFree);
    Set<String> nilFree = new HashSet<>();
    collectFreeKeys(nilTpl, nilFree);
    spliceKeys.addAll(nilFree);
    if (!shadowClosed(spliceKeys, scope)) {
      return null;
    }
    Set<String> tplBound = collectBoundKeys(fresh.root);
    if (!Collections.disjoint(freeKeys, tplBound)
        || !Collections.disjoint(nilFree, tplBound)) {
      return null;
    }
    Closure loopCl = new Closure("reentrant", con.cl.ccs(), List.copyOf(free),
        List.copyOf(params), loopBody, con.cl.typeReps(), false);
    Bind loopBind = new Bind(
        new Binder(loopId, List.of(ghcjvm.compiler.Jstg.Rep.LIFTED), false), loopCl);
    List<Arg> initArgs = new ArrayList<>(hole.pargs);
    initArgs.addAll(threadArgs);
    Expr initCall = new App(loopId, List.copyOf(initArgs));
    Expr filled = replaceNode(fresh.root, hole.node, initCall);
    if (filled == null) {
      return null;
    }
    for (ConE nil : fresh.nils) {
      filled = replaceNode(filled, nil, nilTpl);
      if (filled == null) {
        return null;
      }
    }
    if (nodeCountAtMost(filled, 8000) + nodeCountAtMost(loopBody, 8000) > 8000) {
      return null;
    }
    return new LetE(true, true, List.of(loopBind), filled);
  }

  /** Binder keys bound by a bind list (binders, closure args, nested bodies). */
  private static void collectBindKeysFromBinds(List<Bind> binds, Set<String> out) {
    for (Bind b : binds) {
      out.add(b.binder().id().key());
      if (b.rhs() instanceof Closure cl) {
        for (Binder a : cl.args()) {
          out.add(a.id().key());
        }
        if (cl.body() != null) {
          collectBoundKeys(cl.body(), out);
        }
      }
    }
  }

  /** Scoped free-variable keys of an expression. See Note [Enum-fold fusion]. */
  private static void collectFreeKeys(Expr e, Set<String> out) {
    collectFreeKeysInto(e, out, new HashSet<>());
  }

  private static void collectFreeKeysInto(Expr e, Set<String> out, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof CaseE c) {
      collectFreeKeysInto(c.scrut(), out, bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          alt.add(bd.id().key());
        }
        collectFreeKeysInto(a.rhs(), out, alt);
      }
    } else if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          Set<String> fn = new HashSet<>(rhsScope);
          for (Binder a : cl.args()) {
            fn.add(a.id().key());
          }
          collectFreeKeysInto(cl.body(), out, fn);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !rhsScope.contains(v.id().key())) {
              out.add(v.id().key());
            }
          }
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      collectFreeKeysInto(l.body(), out, body);
    } else if (e instanceof TickE t) {
      collectFreeKeysInto(t.body(), out, bound);
    }
  }

  /** Scoped free-variable idents of an expression (first occurrence wins). */
  private static void collectRefIdents(Expr e, Map<String, Ident> out, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key())) {
        out.putIfAbsent(a.fun().key(), a.fun());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.putIfAbsent(v.id().key(), v.id());
        }
      }
    } else if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.putIfAbsent(v.id().key(), v.id());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.putIfAbsent(v.id().key(), v.id());
        }
      }
    } else if (e instanceof CaseE c) {
      collectRefIdents(c.scrut(), out, bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          alt.add(bd.id().key());
        }
        collectRefIdents(a.rhs(), out, alt);
      }
    } else if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          Set<String> fn = new HashSet<>(rhsScope);
          for (Binder aa : cl.args()) {
            fn.add(aa.id().key());
          }
          collectRefIdents(cl.body(), out, fn);
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      collectRefIdents(l.body(), out, body);
    } else if (e instanceof TickE t) {
      collectRefIdents(t.body(), out, bound);
    }
  }

  /**
   * Substitute, then repair the positions {@link Substitution} leaves alone.
   *
   * <p>{@code Substitution.apply} does not substitute bare variables in
   * expression positions (case scrutinees, let bodies, arm right-hand
   * sides); the fixup pass rewrites exactly those, and the completeness
   * check fails closed when any unshadowed reference to a substituted key
   * remains. Literal replacements in expression positions also fail closed.
   */
  private static Expr substAll(Map<String, Arg> sub, Expr e) {
    Expr out = Substitution.apply(sub, e);
    if (out == null) {
      return null;
    }
    out = substBareVars(out, sub, new HashSet<>());
    if (out == null || !substComplete(out, sub.keySet())) {
      return null;
    }
    return out;
  }

  /** Rewrite bare-variable expression positions left over by substitution. */
  private static Expr substBareVars(Expr e, Map<String, Arg> sub, Set<String> shadowed) {
    if (e instanceof App a && a.args().isEmpty()) {
      if (!shadowed.contains(a.fun().key()) && sub.containsKey(a.fun().key())) {
        Arg r = sub.get(a.fun().key());
        if (!(r instanceof VarArg nv)) {
          return null;
        }
        return new App(nv.id(), List.of());
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = substBareVars(c.scrut(), sub, shadowed);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      boolean changed = scrut != c.scrut();
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          alt.add(bd.id().key());
        }
        Expr rhs = substBareVars(a.rhs(), sub, alt);
        if (rhs == null) {
          return null;
        }
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      boolean changed = false;
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        Rhs rhs = b.rhs();
        if (rhs instanceof Closure cl && cl.body() != null) {
          Set<String> fn = new HashSet<>(rhsScope);
          for (Binder a : cl.args()) {
            fn.add(a.id().key());
          }
          Expr body = substBareVars(cl.body(), sub, fn);
          if (body == null) {
            return null;
          }
          if (body != cl.body()) {
            changed = true;
            rhs = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
                cl.typeReps(), cl.deadEnd());
          }
        }
        binds.add(changed && rhs != b.rhs() ? new Bind(b.binder(), rhs) : b);
      }
      Set<String> bodyScope = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      Expr body = substBareVars(l.body(), sub, bodyScope);
      if (body == null) {
        return null;
      }
      changed |= body != l.body();
      if (!changed) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = substBareVars(t.body(), sub, shadowed);
      if (body == null) {
        return null;
      }
      return body == t.body() ? e : new TickE(t.tick(), body);
    }
    return e;
  }

  /** True when no unshadowed reference to any substituted key remains. */
  private static boolean substComplete(Expr e, Set<String> keys) {
    return substCompleteInto(e, keys, new HashSet<>());
  }

  private static boolean substCompleteInto(Expr e, Set<String> keys, Set<String> bound) {
    if (e instanceof App a) {
      if (keys.contains(a.fun().key()) && !bound.contains(a.fun().key())) {
        return false;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())
            && !bound.contains(v.id().key())) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())
            && !bound.contains(v.id().key())) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())
            && !bound.contains(v.id().key())) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof CaseE c) {
      if (!substCompleteInto(c.scrut(), keys, bound)) {
        return false;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder bd : a.binders()) {
          alt.add(bd.id().key());
        }
        if (!substCompleteInto(a.rhs(), keys, alt)) {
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
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          Set<String> fn = new HashSet<>(rhsScope);
          for (Binder a : cl.args()) {
            fn.add(a.id().key());
          }
          if (!substCompleteInto(cl.body(), keys, fn)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && keys.contains(v.id().key())
                && !rhsScope.contains(v.id().key())) {
              return false;
            }
          }
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      return substCompleteInto(l.body(), keys, body);
    }
    if (e instanceof TickE t) {
      return substCompleteInto(t.body(), keys, bound);
    }
    return true;
  }

  /**
   * Functional identity-based subtree replacement. Rebuilds only the spine
   * from the root to the target; returns null when the target is absent so
   * callers fail closed instead of emitting an unfused spine.
   */
  private static Expr replaceNode(Expr root, Expr target, Expr replacement) {
    boolean[] found = {false};
    Expr out = replaceNodeInto(root, target, replacement, found);
    return found[0] ? out : null;
  }

  private static Expr replaceNodeInto(Expr root, Expr target, Expr replacement,
      boolean[] found) {
    if (root == target) {
      found[0] = true;
      return replacement;
    }
    if (root instanceof CaseE c) {
      Expr scrut = replaceNodeInto(c.scrut(), target, replacement, found);
      boolean changed = scrut != c.scrut();
      // Lazy alt list: the search shares the input list on the miss path
      // (see Note [B3 Opt Pass Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt a = caseAlts.get(i);
        Expr rhs = replaceNodeInto(a.rhs(), target, replacement, found);
        boolean rhsChanged = rhs != a.rhs();
        changed |= rhsChanged;
        if (alts != null) {
          alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
        } else if (rhsChanged) {
          alts = new ArrayList<>(caseAlts.subList(0, i));
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (!changed) {
        return root;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (root instanceof LetE l) {
      boolean changed = false;
      // Lazy bind list: the search shares the input list on the miss path
      // (see Note [B3 Opt Pass Throughput]).
      List<Bind> src = l.binds();
      List<Bind> binds = null;
      for (int i = 0, n = src.size(); i < n; i++) {
        Bind b = src.get(i);
        Bind use = b;
        Rhs rhs = b.rhs();
        if (rhs instanceof Closure cl && cl.body() != null) {
          Expr body = replaceNodeInto(cl.body(), target, replacement, found);
          if (body != cl.body()) {
            changed = true;
            use = new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
                body, cl.typeReps(), cl.deadEnd()));
          }
        }
        if (binds != null) {
          binds.add(use);
        } else if (use != b) {
          binds = new ArrayList<>(src.subList(0, i));
          binds.add(use);
        }
      }
      Expr body = replaceNodeInto(l.body(), target, replacement, found);
      changed |= body != l.body();
      if (!changed) {
        return root;
      }
      return new LetE(l.noEscape(), l.rec(), binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (root instanceof TickE t) {
      Expr body = replaceNodeInto(t.body(), target, replacement, found);
      if (body == t.body()) {
        return root;
      }
      return new TickE(t.tick(), body);
    }
    return root;
  }
}
