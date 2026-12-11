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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 41 (iso-w41-05): summary-guided GRIN {@code eval} devirtualization
 * ({@code "grin-points-to-eval-devirt"}).
 *
 * <p>JVM counterpart of the {@code MstgOptGeneral.grinEvalDevirt} analysis
 * (commit {@code c206f6b28}): a whole-module points-to closure over
 * {@link Doc} bindings resolves {@code CaseE} scrutinee (eval-target)
 * variables to known single WHNF constructors and materializes the
 * scrutinee as a direct {@link ConE}. Entering a constructor value is a
 * no-op, so replacing {@code case t of ...} (where {@code t} is a
 * constructor-allocated value) with {@code case (Con ...) of ...} preserves
 * exact strict/lazy Haskell evaluation semantics by construction: no thunk
 * is forced earlier, no sharing is duplicated, and constructor allocation
 * is already WHNF.
 *
 * <p>Fail-closed rules (any doubt leaves the site unrewritten):
 * <ul>
 *   <li>The points-to chain is followed only through 0-argument
 *       {@link Closure} indirections ({@code App(u, [])} bodies) and
 *       {@link ConRhs} / direct {@link ConE} values, with a visited-set
 *       cycle guard plus a bounded depth, so mutually-recursive and
 *       self-cyclic thunk loops terminate with {@code UNKNOWN} instead of
 *       diverging ({@code cbf0689d3} discipline).</li>
 *   <li>Polymorphic, unknown (externals, formals, case binders), and
 *       non-constructor flows resolve to {@code UNKNOWN} and are never
 *       rewritten.</li>
 *   <li>A rewrite fires only when the constructor descriptor is present,
 *       field arity matches, and every constructor argument variable is
 *       bound at the use site (top-level, external, or in lexical scope).
 *       Splicing a definition-site local into the use site can still widen
 *       the capture set, so every rewritten binding passes through a
 *       capture-repair sweep that recomputes nested {@code free} lists
 *       exactly, keeping {@link JstgVerify} scope and capture invariants
 *       exact (see {@link #repairCapture}).</li>
 * </ul>
 *
 * <p>Opt-in behind {@code -Dghcjvm.codegen.grinPointsToEvalDevirt=true}
 * (default {@code false}); when disabled {@link #apply} returns the input
 * document identically, so the default pipeline stays byte-identical.
 * See Note [Split f$cpr and f$strictFields Producer Cloning] in
 * {@code MstgOptGeneral} for the companion Wave 41 producer-side pass.
 *
 * <p>See Note [GrinPointsToEvalDevirt Direct-Loop Guard] for why
 * {@code $jvmDirect} / tight scalar worker loops are skipped.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the case/let rewrite lists and the
 * capture-repair sweep lists are lazy prefix-copies (unchanged nodes and
 * groups share the input lists), and the capture-repair maps/sets are
 * pre-sized from the formal/free counts. Every rewrite decision is
 * unchanged.
 */
public final class GrinPointsToEvalDevirtPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "grin-points-to-eval-devirt";

  /** System property gating this pass; default {@code true} since the Round-2 promotion. */
  public static final String PROPERTY = "ghcjvm.codegen.grinPointsToEvalDevirt";

  /** Rule name for a devirtualized case scrutinee. */
  public static final String CASE_KNOWN_CON = "case-known-con";

  /** Maximum points-to chain links followed (cycle/depth guard). */
  private static final int MAX_RESOLVE_DEPTH = 64;

  /** Per-document devirtualization budget: sites past it keep their eval call. */
  static final int MAX_DEVIRT_SITES = 512;

  /*
   * Note [Bounded saturated-app chain for hot workers]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The singleton-target chain bound was 4: a scrutinee fed through a
   * worker/wrapper cascade ({@code w0 x = w1 x}, {@code w1 x = w2 x}, ...)
   * longer than four saturated hops kept its eval call even though every
   * link is the beta-substitution {@link #resolveAppCon} already proves,
   * which is exactly the hot recursive-worker shape (wrapper entry,
   * dictionary/workspace unpacking stubs, then the real worker) that
   * pays the indirect entry on every iteration. The bound is now 16.
   * Termination never rested on this depth cap alone: every hop adds
   * its effective callee key to the shared {@code visiting} set and
   * never removes it, so cyclic chains fail closed on the repeat and
   * the depth counter only caps the substitution maps built per
   * scrutinee. Sixteen hops bounds that per-site work while admitting
   * every realistic wrapper cascade; chains past it keep their call.
   */
  /** Maximum saturated singleton-target wrapper hops followed per scrutinee. */
  private static final int MAX_APP_CHAIN = 16;

  /** Suffix of compiler-generated direct worker loops (see the direct-loop guard Note). */
  private static final String JVM_DIRECT_SUFFIX = "$jvmDirect";

  /** Case-alternative kinds compared on the hot scrutinee path. */
  private static final String ALT_DATA = "data";

  /** Case-alternative kinds compared on the hot scrutinee path. */
  private static final String ALT_DEFAULT = "default";

  /** True when the gate is on: default-on since the Round-2 promotion, explicit {@code =false} opts out. */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty(PROPERTY, "true"));
  }

  @Override
  public String name() {
    return NAME;
  }

  /*
   * Note [GrinPointsToEvalDevirt Direct-Loop Guard]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Wave 41 iso-w41-05 showed GRIN eval devirtualization regressing tight
   * scalar loops (NoFib real/parser, bytestring-builder): materializing a
   * direct ConE scrutinee inside a $jvmDirect / strict unboxed worker loop
   * perturbs the exact scrutinee/value-lane and case-tree footprint that
   * $jvmDirect admission and emission rely on, so the loop falls off the
   * direct path even though strict/lazy Haskell semantics are preserved.
   *
   * Guard (fail-closed, 100% general structural check with zero
   * benchmark-name special-casing per INV-QUAL-006): a binding is left
   * byte-identical when either clause holds:
   * (1) its binder name ends with "$jvmDirect" (a compiler-generated
   *     direct worker, e.g. jd<N>$jvmDirect methods), regardless of shape;
   * (2) it is a tight scalar worker loop: a function closure whose
   *     non-void formals are all strictly unboxed scalar lanes (INT/WORD
   *     families, FLOAT, DOUBLE; never LIFTED/UNLIFTED/BOXED/ADDR/VEC/VOID)
   *     and whose body calls itself (or, inside a recursive group, a group
   *     sibling). This covers GHC $w workers ($wgo, $wlimb, ...) and any
   *     future scalar loop by structure alone, never by module or benchmark
   *     name. Lazy heap-constructor / thunk bindings (lifted formals, ConRhs
   *     values, non-recursive bodies) never match, so normal GRIN
   *     devirtualization on real/parser-style lazy traversals is unaffected.
   */
  /*
   * Note [Materialized constructors carry empty arg_reps]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The devirtualization value is the constructor itself (a direct
   * {@code ConE} scrutinee where a thunk call stood); the per-field
   * representation rows are not. {@link Reader} refuses non-empty
   * {@code arg_reps} on the wire (V6.2, FE-5: the frontend files them
   * empty), and {@link JstgOpt} promises {@link Writer} round-trips
   * optimized documents, so a default-on pass must emit wire-representable
   * output. {@link Codegen} never reads {@code ConE.argReps} for decisions
   * (it propagates them and resolves descriptors from the document), and
   * {@link PureWorkerLowering#isVoidTupleArg} treats empty reps as
   * conservatively false, so filing empty is behavior-preserving and keeps
   * every post-default document re-ingestible.
   */
  /*
   * Note [Single-walk direct-loop callee census]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The direct-loop guard used to re-walk the whole closure body once per
   * group sibling (one {@code containsCall} walk for the binding itself
   * plus one per sibling key): O(siblings x body) per binding with one
   * fresh walk per query. The guard now takes a single linear census of
   * every application callee key under the body and answers each
   * membership from that set, so one bind costs one walk however large
   * its group is. Admission is unchanged: the census visits exactly the
   * positions the per-key walks visited (application callees under cases,
   * lets, and ticks).
   */
  private static boolean isDirectLoopBind(Bind b, Set<String> groupKeys, boolean groupRec) {
    String name = b.binder().id().name();
    if (name != null && name.endsWith(JVM_DIRECT_SUFFIX)) {
      return true;
    }
    if (!(b.rhs() instanceof Closure c) || c.args().isEmpty()) {
      return false;
    }
    if (!hasStrictUnboxedScalarFormals(c)) {
      return false;
    }
    String self = b.binder().id().key();
    Set<String> callees = new HashSet<>(32);
    collectCalleeKeys(c.body(), callees);
    if (callees.contains(self)) {
      return true;
    }
    if (groupRec && groupKeys != null) {
      for (String k : groupKeys) {
        if (!k.equals(self) && callees.contains(k)) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when every non-void formal rides one strictly unboxed scalar lane. */
  private static boolean hasStrictUnboxedScalarFormals(Closure c) {
    boolean seen = false;
    for (Binder a : c.args()) {
      if (isVoidFormal(a)) {
        continue;
      }
      if (a.reps() == null || a.reps().size() != 1
          || !isUnboxedScalarRep(a.reps().get(0))) {
        return false;
      }
      seen = true;
    }
    return seen;
  }

  private static boolean isVoidFormal(Binder b) {
    return b.reps() == null || b.reps().isEmpty()
        || (b.reps().size() == 1 && b.reps().get(0) != null && b.reps().get(0).isVoid());
  }

  /**
   * Strictly unboxed scalar lanes: JVM primitive-carried value lanes. ADDR
   * rides the Object lane (like UNLIFTED) and LIFTED/UNLIFTED/BOXED/VEC are
   * reference lanes, so none of them counts as scalar here.
   */
  private static boolean isUnboxedScalarRep(Rep r) {
    if (r == null || r.isVoid()) {
      return false;
    }
    return switch (r.kind()) {
      case INT, INT8, INT16, INT32, INT64,
          WORD, WORD8, WORD16, WORD32, WORD64,
          FLOAT, DOUBLE -> true;
      default -> false;
    };
  }

  /** True when any case scrutinizes a (possibly tick-wrapped) application. */
  private static boolean hasDevirtCandidate(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && c.body() != null
              && exprHasCaseApp(c.body())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  /** True when {@code e} holds a case over a (possibly ticked) application. */
  private static boolean exprHasCaseApp(Expr e) {
    if (e instanceof CaseE c) {
      Expr s = c.scrut();
      if (s != null) {
        // See Note [Evaluated-binding devirtualization peel]: tick and
        // pass-through let layers peel together for candidate detection,
        // exactly as tryDevirtScrutinee peels them for the rewrite.
        Expr core = peelKnownBody(s);
        if (core instanceof App) {
          return true;
        }
        if (exprHasCaseApp(s)) {
          return true;
        }
      }
      for (Alt a : c.alts()) {
        if (exprHasCaseApp(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && c.body() != null
            && exprHasCaseApp(c.body())) {
          return true;
        }
      }
      return exprHasCaseApp(l.body());
    }
    if (e instanceof TickE t) {
      return exprHasCaseApp(t.body());
    }
    return false;
  }

  /**
   * Collect every application callee key under {@code e} in one linear
   * walk. See Note [Single-walk direct-loop callee census]: application
   * arguments are atomic, so only the callee is recorded; {@code let}
   * right-hand sides contribute their closure bodies exactly like the
   * per-key walks did.
   */
  private static void collectCalleeKeys(Expr e, Set<String> out) {
    if (e instanceof App a) {
      if (a.fun() != null) {
        out.add(a.fun().key());
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectCalleeKeys(c.scrut(), out);
      List<Alt> alts = c.alts();
      for (int i = 0, n = alts.size(); i < n; i++) {
        collectCalleeKeys(alts.get(i).rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = l.binds();
      for (int i = 0, n = binds.size(); i < n; i++) {
        Bind b = binds.get(i);
        if (b.rhs() instanceof Closure c) {
          collectCalleeKeys(c.body(), out);
        }
      }
      collectCalleeKeys(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectCalleeKeys(t.body(), out);
    }
  }

  /*
   * Note [Devirt candidate fast exit]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A devirtualization fires only at a case over a nullary application
   * (the variable scrutinee that points-to resolution follows), possibly
   * under cost-centre ticks. The rewriter walk threads shadowing-aware
   * scope sets with per-binder undo records, so running it over a
   * document with no such case pays binder-set bookkeeping for zero
   * possible rewrites. A single cheap pre-scan answers whether any
   * candidate case exists; without one the pass returns the input
   * identically, recording zero matches exactly as the full walk would.
   */
  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (!isEnabled()) {
      return doc;
    }
    if (!hasDevirtCandidate(doc)) {
      return doc;
    }
    Rewriter rw = new Rewriter(ctx, doc);
    List<Item> topItems = doc.bindings();
    List<Item> items = new ArrayList<>(topItems.size());
    boolean changed = false;
    for (int ti = 0, tn = topItems.size(); ti < tn; ti++) {
      Item item = topItems.get(ti);
      if (item instanceof BindGroup g) {
        // See Note [GrinPointsToEvalDevirt Direct-Loop Guard].
        List<Bind> groupBinds = g.binds();
        Set<String> groupKeys = new HashSet<>(groupBinds.size() * 2 + 1);
        for (int i = 0, n = groupBinds.size(); i < n; i++) {
          groupKeys.add(groupBinds.get(i).binder().id().key());
        }
        List<Bind> binds = new ArrayList<>(groupBinds.size());
        boolean groupChanged = false;
        for (int i = 0, n = groupBinds.size(); i < n; i++) {
          Bind b = groupBinds.get(i);
          if (isDirectLoopBind(b, groupKeys, g.rec())) {
            binds.add(b);
            continue;
          }
          Bind nb = rw.rewriteTopBind(b);
          binds.add(nb);
          groupChanged |= nb != b;
        }
        changed |= groupChanged;
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
      } else {
        items.add(item);
      }
    }
    if (!changed) {
      return doc;
    }
    items = repairCapture(ctx, items);
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** Rule name for a capture-list repair after devirtualization. */
  private static final String CAPTURE_REPAIR = "capture-repair";

  /**
   * Cold rewrite-accounting path for capture repair (kept out of the hot
   * recapture body so the fast path stays within the C2 inline budget).
   */
  private static void noteCaptureRepair(OptCtx ctx) {
    ctx.recordMatch(NAME, CAPTURE_REPAIR);
    ctx.recordRewrite(NAME, CAPTURE_REPAIR);
  }

  /**
   * Recompute nested {@code free} lists in rewritten bindings exactly.
   *
   * <p>Materializing a definition-site constructor at a use site splices
   * the definition-site argument variables into the use-site body. A
   * spliced local (for example a case binder shared by the definition
   * and the use, such as the two same-named {@code g_sat} uniques of a
   * HOF-specialized float printer) is lexically in scope at the use site
   * but is not yet captured by the closures between the binder and the
   * splice: the rebuilt ancestors keep their old {@code free} lists, so
   * {@link JstgVerify} fails the capture check (and the closure layout
   * would silently drop the variable with lint off).
   *
   * <p>The sweep recomputes each closure's {@code free} as exactly the set
   * of referenced outer locals: entries still referenced keep their order
   * and identity, newly referenced locals are appended in first-use order,
   * and unreferenced entries are dropped. The walk is purely structural
   * (binding shape and saturation only, never names or modules), runs to
   * a fixpoint-free single pass because capture sets compose, and returns
   * the input list unchanged when every list is already exact, so
   * unaffected documents stay byte-identical. Mirrors
   * {@code KnownHofSpecializePass.repairLocalCapture}.
   */
  private List<Item> repairCapture(OptCtx ctx, List<Item> items) {
    // Lazy per-group lists: unchanged groups share the input list instead
    // of paying one backing array per visit (see Note [B3 Opt Pass
    // Throughput]).
    List<Item> out = null;
    for (int gi = 0; gi < items.size(); gi++) {
      Item item = items.get(gi);
      Item use = item;
      if (item instanceof BindGroup g) {
        List<Bind> binds = null;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind b = src.get(i);
          Bind nb = recaptureBind(ctx, b);
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(src.subList(0, i));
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
        out = new ArrayList<>(items.subList(0, gi));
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
    // Pre-sized from the formal count so the initial fill never resizes
    // (see Note [B3 Opt Pass Throughput]).
    Map<String, Ident> idents = new LinkedHashMap<>((c.args().size() * 2) + 1);
    Map<String, Integer> bound = new HashMap<>((c.args().size() * 2) + 1);
    for (Binder fa : c.args()) {
      capScopeAdd(bound, fa.id().key());
      idents.putIfAbsent(fa.id().key(), fa.id());
    }
    collectUsedKeys(body, bound, used, idents);
    List<Ident> free = new ArrayList<>(c.free().size() + used.size());
    Set<String> have = new HashSet<>((c.free().size() + used.size()) * 2 + 1);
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
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = recaptureExpr(ctx, a.rhs());
        changed |= rhs != a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = recaptureLocalBind(ctx, b);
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

  /** Recompute one local binding's nested capture lists, or return it unchanged. */
  private Bind recaptureLocalBind(OptCtx ctx, Bind b) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Expr body = recaptureExpr(ctx, c.body());
    LinkedHashSet<String> used = new LinkedHashSet<>();
    // Pre-sized from the formal count so the initial fill never resizes
    // (see Note [B3 Opt Pass Throughput]).
    Map<String, Ident> idents = new LinkedHashMap<>((c.args().size() * 2) + 1);
    Map<String, Integer> bound = new HashMap<>((c.args().size() * 2) + 1);
    for (Binder fa : c.args()) {
      capScopeAdd(bound, fa.id().key());
      idents.putIfAbsent(fa.id().key(), fa.id());
    }
    collectUsedKeys(body, bound, used, idents);
    List<Ident> free = new ArrayList<>(c.free().size() + used.size());
    Set<String> have = new HashSet<>((c.free().size() + used.size()) * 2 + 1);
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
      capScopeAdd(bound, c.binder().id().key());
      idents.putIfAbsent(c.binder().id().key(), c.binder().id());
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          capScopeAdd(bound, bd.id().key());
          idents.putIfAbsent(bd.id().key(), bd.id());
        }
        collectUsedKeys(a.rhs(), bound, used, idents);
        for (Binder bd : a.binders()) {
          capScopeRemove(bound, bd.id().key());
        }
      }
      capScopeRemove(bound, c.binder().id().key());
      return;
    }
    if (e instanceof LetE l) {
      if (l.rec()) {
        for (Bind b : l.binds()) {
          capScopeAdd(bound, b.binder().id().key());
          idents.putIfAbsent(b.binder().id().key(), b.binder().id());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (Binder fa : cl.args()) {
            capScopeAdd(bound, fa.id().key());
            idents.putIfAbsent(fa.id().key(), fa.id());
          }
          collectUsedKeys(cl.body(), bound, used, idents);
          for (Binder fa : cl.args()) {
            capScopeRemove(bound, fa.id().key());
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v) {
              noteUsed(v.id(), bound, used, idents);
            }
          }
        }
        if (!l.rec()) {
          capScopeAdd(bound, b.binder().id().key());
          idents.putIfAbsent(b.binder().id().key(), b.binder().id());
        }
      }
      collectUsedKeys(l.body(), bound, used, idents);
      for (Bind b : l.binds()) {
        capScopeRemove(bound, b.binder().id().key());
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

  /** Depth-counted scope push for the capture walk (shadowing restores exactly). */
  private static void capScopeAdd(Map<String, Integer> scope, String key) {
    scope.put(key, scope.getOrDefault(key, 0) + 1);
  }

  /** Depth-counted scope pop for the capture walk. */
  private static void capScopeRemove(Map<String, Integer> scope, String key) {
    int n = scope.getOrDefault(key, 0);
    if (n <= 1) {
      scope.remove(key);
    } else {
      scope.put(key, n - 1);
    }
  }

  /*
   * Note [Let-wrapped known bodies]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Entering a 0-arg thunk or a saturated callee whose body is a chain of
   * ticks and {@code let}s ending in a direct {@code ConE} (or a nullary /
   * saturated application) builds exactly that constructor: the let binds
   * are lazy and unforced on this path, ticks fire at the same evaluation
   * point, and no work is duplicated. {@link #peelKnownBody} therefore
   * peels tick/let layers (bounded by {@link #MAX_RESOLVE_DEPTH} total,
   * never diverging) before the {@code ConE}/application verdicts in
   * {@code resolveVar} and {@code resolveAppCon}, and in
   * {@code scrutineeKnownCon} (whose nullary-application branch also now
   * uses the peeled core, so ticked nullary scrutinees propagate too).
   * Fail closed: constructor arguments naming let-bound locals are
   * rejected by {@code argsBound} at the use site, and applications whose
   * callee only resolves through a peeled let binder miss the local/top
   * maps and stay {@code UNKNOWN}.
   */
  /** Peel tick/let layers to the innermost body, bounded; see the Note above. */
  private static Expr peelKnownBody(Expr e) {
    Expr core = e;
    for (int i = 0; i < MAX_RESOLVE_DEPTH; i++) {
      if (core instanceof TickE t) {
        core = t.body();
        continue;
      }
      if (core instanceof LetE l) {
        core = l.body();
        continue;
      }
      break;
    }
    return core;
  }

  /**
   * Resolved points-to value of one variable. Resolution misses carry no
   * data, so every {@code UNKNOWN} verdict returns the shared {@link
   * Unknown#INSTANCE} instead of allocating a fresh record per query.
   */
  private sealed interface Target permits Target.KnownCon, Target.Unknown {
    record KnownCon(Ident con, List<Arg> args) implements Target {}
    record Unknown() implements Target {
      /** Shared miss value: resolution failure carries no data. */
      static final Unknown INSTANCE = new Unknown();
    }
  }

  private final class Rewriter {
    private final OptCtx ctx;
    private final Doc doc;
    private final Map<String, Bind> topBinds = new LinkedHashMap<>();
    private final Set<String> topKeys = new HashSet<>();
    private final Set<String> extKeys = new HashSet<>();
    /** Innermost shadowing-aware local environment (see scope helpers below). */
    private final Map<String, Bind> local = new HashMap<>();
    /** Successful devirtualizations so far (see {@link #MAX_DEVIRT_SITES}). */
    private int devirtSites;

    Rewriter(OptCtx ctx, Doc doc) {
      this.ctx = ctx;
      this.doc = doc;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            topBinds.put(b.binder().id().key(), b);
            topKeys.add(b.binder().id().key());
          }
        }
      }
      if (doc.externals() != null) {
        extKeys.addAll(doc.externals().keySet());
      }
    }

    Bind rewriteTopBind(Bind b) {
      if (b.rhs() instanceof Closure c) {
        int mark = markScope();
        enterValueBinders(c.args());
        Expr body = rewriteExpr(c.body());
        rollbackScope(mark);
        if (body != c.body()) {
          return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
        }
      }
      return b;
    }

    /*
     * Note [Case-binder known-value propagation]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * When a case scrutinee is a statically known constructor -- either
     * already a direct {@code ConE} or devirtualized to one above -- the
     * case binder names that exact constructor value inside every arm
     * consistent with it (the matching data arm, where the fields unpack
     * to the constructor's own arguments, and the default arm, which is
     * dead but harmless). A nested {@code case b of ...} over the binder
     * therefore devirtualizes without forcing anything earlier: entering
     * the binder is entering the already-WHNF constructor. Mismatched
     * data arms are dead code and stay opaque (fail closed).
     *
     * <p>Field binders of the matching data arm alias the constructor's
     * argument variables ({@code case (Con p q) of _ { C x y -> ... x ...
     * }} binds {@code x} to {@code p}'s value), so a nested case over a
     * field resolves transitively through the same points-to query. This
     * is the worker/wrapper unpacking and projection-forwarding direction:
     * the wrapper re-wraps, the worker unpacks, and uses of the unpacked
     * fields see the constructor the wrapper built. Mappings live on the
     * same mark/rollback discipline as the scope sets, so shadowing
     * restores precisely and resolution can never see a stale entry.
     */
    private Expr rewriteExpr(Expr e) {
      if (e instanceof CaseE c) {
        Expr scrut = rewriteExpr(c.scrut());
        // tryDevirtScrutinee runs in the scope OUTSIDE the case binders:
        // the scrutinee is evaluated before they are bound.
        Expr devirt = tryDevirtScrutinee(c, scrut);
        if (devirt != null) {
          scrut = devirt;
        }
        Target.KnownCon known = scrutineeKnownCon(scrut);
        int mark = markScope();
        enterValueBinder(c.binder());
        List<Alt> caseAlts = c.alts();
        // Lazy alt list: unchanged nodes share the input list instead of
        // paying one backing array per visit (see Note [B3 Opt Pass
        // Throughput]).
        List<Alt> alts = null;
        boolean altsChanged = scrut != c.scrut();
        for (int i = 0, n = caseAlts.size(); i < n; i++) {
          Alt a = caseAlts.get(i);
          int altMark = markScope();
          enterValueBinders(a.binders());
          if (known != null && armConsistentWith(a, known)) {
            enterBinderKnown(c.binder().id().key(), known);
            enterFieldAliases(a, known);
          }
          Expr rhs = rewriteExpr(a.rhs());
          rollbackScope(altMark);
          boolean rhsChanged = rhs != a.rhs();
          altsChanged |= rhsChanged;
          if (alts != null) {
            alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
          } else if (rhsChanged) {
            alts = new ArrayList<>(caseAlts.subList(0, i));
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          }
        }
        rollbackScope(mark);
        if (!altsChanged && scrut == c.scrut()) {
          return c;
        }
        return new CaseE(scrut, c.binder(), c.altType(),
            alts == null ? c.alts() : List.copyOf(alts));
      }
      if (e instanceof LetE l) {
        // Lazy bind list: unchanged nodes share the input list instead of
        // paying one backing array per visit (see Note [B3 Opt Pass
        // Throughput]).
        List<Bind> binds = null;
        boolean changed = false;
        int mark = markScope();
        if (l.rec()) {
          // See Note [GrinPointsToEvalDevirt Direct-Loop Guard].
          List<Bind> letBinds = l.binds();
          Set<String> letKeys = new HashSet<>(letBinds.size() * 2 + 1);
          for (int i = 0, n = letBinds.size(); i < n; i++) {
            letKeys.add(letBinds.get(i).binder().id().key());
          }
          enterBindValues(letBinds);
          for (int i = 0, n = letBinds.size(); i < n; i++) {
            Bind b = letBinds.get(i);
            Bind use = b;
            if (!isDirectLoopBind(b, letKeys, true)) {
              Bind nb = rewriteLocalBind(b);
              changed |= nb != b;
              use = nb;
            }
            if (binds != null) {
              binds.add(use);
            } else if (use != b) {
              binds = new ArrayList<>(letBinds.subList(0, i));
              binds.add(use);
            }
          }
          Expr body = rewriteExpr(l.body());
          changed |= body != l.body();
          rollbackScope(mark);
          return changed
              ? new LetE(l.noEscape(), l.rec(),
                  binds == null ? l.binds() : List.copyOf(binds), body) : l;
        }
        List<Bind> srcBinds = l.binds();
        for (int i = 0, n = srcBinds.size(); i < n; i++) {
          Bind b = srcBinds.get(i);
          Bind nb = rewriteLocalBind(b);
          changed |= nb != b;
          enterBindValue(nb);
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(srcBinds.subList(0, i));
            binds.add(nb);
          }
        }
        Expr body = rewriteExpr(l.body());
        changed |= body != l.body();
        rollbackScope(mark);
        return changed
            ? new LetE(l.noEscape(), l.rec(),
                binds == null ? l.binds() : List.copyOf(binds), body) : l;
      }
      if (e instanceof TickE t) {
        Expr body = rewriteExpr(t.body());
        return body == t.body() ? t : new TickE(t.tick(), body);
      }
      return e;
    }

    private Bind rewriteLocalBind(Bind b) {
      Rhs rhs = b.rhs();
      if (rhs instanceof Closure c) {
        int mark = markScope();
        enterValueBinders(c.args());
        // The closure body sees the bind itself only in a rec group
        // (entered by the caller); non-rec right-hand sides resolve the
        // name to the outer binding.
        Expr body = rewriteExpr(c.body());
        rollbackScope(mark);
        if (body != c.body()) {
          return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
        }
      }
      return b;
    }

    /**
     * Attempt scrutinee devirtualization: {@code case t of ...} where
     * {@code t} points to a known single WHNF constructor becomes
     * {@code case (Con ...) of ...}. Returns the replacement scrutinee,
     * or null when the site must be left alone (fail closed).
     */
    /*
     * Note [Tick-transparent scrutinee devirtualization]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * A cost-centre tick around a variable scrutinee fires exactly when
     * the scrutinee is evaluated -- before the case dispatches -- so
     * peeling the ticks, devirtualizing the variable to its known
     * constructor, and re-emitting the same ticks in order around the
     * direct constructor preserves exact strictness, exceptions, and tick
     * scope: the ticks fire at the same evaluation point in the same
     * order, and entering a constructor value stays a no-op. A ticked
     * unknown scrutinee still resolves to UNKNOWN and stays untouched
     * (fail closed).
     */
    /*
     * Note [Saturated singleton-target eval devirtualization]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * A saturated scrutinee {@code case (mk a1..an) of ...} whose single
     * target {@code mk} is a known closure whose (tick-peeled) body is a
     * direct {@code ConE} devirtualizes by substituting the actuals for
     * the formals in that constructor: entering {@code mk} binds the
     * formals and builds exactly that {@code ConE}, actuals are atomic
     * {@code Arg}s so no work duplicates, and constructor fields stay
     * lazy either way. Chains through saturated app bodies follow the
     * same substitution, bounded by {@link #MAX_APP_CHAIN} hops and a
     * visited set. Fail closed: callee shadowed/aliased/known-con,
     * arity mismatch, dead-end or {@code $jvmDirect} callee, a formal in
     * callee position, a non-atomic constructor argument after
     * substitution, or a substituted field unbound at the use site
     * ({@link #argsBound}). Total rewrites per document are capped by
     * {@link #MAX_DEVIRT_SITES}; sites past the budget keep the call.
     */
    /*
     * Note [Evaluated-binding devirtualization peel]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * Three evaluated-binding shapes discharged here (all fail closed,
     * all structural: keys, saturation, and deadEnd only, never names
     * or modules):
     * (1) a dead-end 0-arg thunk never materializes in
     *     {@link #resolveVar}: {@code deadEnd} is the frontend claim
     *     that the body never returns, so its constructor body is
     *     unreachable code — the saturated callee gate in
     *     {@link #resolveAppCon} refuses {@code deadEnd} the same way;
     * (2) a tick/let-wrapped scrutinee peels both layers (bounded by
     *     {@link #MAX_RESOLVE_DEPTH}) before the application verdicts:
     *     the let binds are lazy and unforced when the peeled body is
     *     already a known constructor whose arguments are bound at
     *     the use site ({@link #argsBound} runs in the scope outside
     *     the peeled lets, whose entries were rolled back with the
     *     scrutinee rewrite), so dropping the lets preserves exact
     *     strictness; a callee whose effective (alias-unwrapped) key
     *     names a peeled let binder fails closed, because resolution
     *     outside the lets would see the wrong (outer) binding;
     * (3) a saturated callee arriving through an unpacked field alias
     *     ({@link #binderAlias}) resolves to the aliased identity —
     *     the exact value the field binder holds — under the shared
     *     visited set, with known-constructor, shadowed, malformed,
     *     cyclic-alias, and {@code $jvmDirect} effective targets all
     *     refused. See Note [Case-binder known-value propagation] for
     *     how field aliases are entered.
     */
    private Expr tryDevirtScrutinee(CaseE c, Expr scrut) {
      Expr core = scrut;
      List<String> ticks = null;
      Set<String> letKeys = null;
      // See Note [Evaluated-binding devirtualization peel]: ticks and
      // pass-through lets peel together; peeled let binder keys are
      // collected for the shadowed-callee refusal below.
      for (int peel = 0; peel < MAX_RESOLVE_DEPTH; peel++) {
        if (core instanceof TickE tk) {
          if (ticks == null) {
            ticks = new ArrayList<>();
          }
          ticks.add(tk.tick());
          core = tk.body();
        } else if (core instanceof LetE le) {
          if (letKeys == null) {
            letKeys = new HashSet<>();
          }
          for (Bind b : le.binds()) {
            letKeys.add(b.binder().id().key());
          }
          core = le.body();
        } else {
          break;
        }
      }
      if (!(core instanceof App s) || s.fun() == null) {
        return null;
      }
      if (letKeys != null) {
        Ident eff = unwrapAliasIdent(s.fun());
        if (eff == null || letKeys.contains(s.fun().key()) || letKeys.contains(eff.key())) {
          return null;
        }
      }
      Target.KnownCon kc;
      if (s.args().isEmpty()) {
        Target t = resolveVar(s.fun().key());
        if (!(t instanceof Target.KnownCon k0)) {
          return null;
        }
        kc = k0;
      } else {
        kc = resolveAppCon(s, new HashSet<>(32), 0);
        if (kc == null) {
          return null;
        }
      }
      if (devirtSites >= MAX_DEVIRT_SITES) {
        return null;
      }
      ctx.recordMatch(NAME, CASE_KNOWN_CON);
      ConE con = materialize(kc);
      if (con == null) {
        return null;
      }
      devirtSites++;
      ctx.recordRewrite(NAME, CASE_KNOWN_CON);
      if (ticks == null) {
        return con;
      }
      Expr out = con;
      for (int i = ticks.size() - 1; i >= 0; i--) {
        out = new TickE(ticks.get(i), out);
      }
      return out;
    }

    /**
     * Follow field-unpack aliases from {@code id} to the ultimate aliased
     * identity, or null on a null/malformed/cyclic alias chain (fail
     * closed). See Note [Evaluated-binding devirtualization peel].
     */
    private Ident unwrapAliasIdent(Ident id) {
      if (id == null) {
        return null;
      }
      Ident cur = id;
      Set<String> seen = null;
      while (binderAlias.get(cur.key()) instanceof VarArg v) {
        Ident tgt = v.id();
        if (tgt == null) {
          return null;
        }
        if (seen == null) {
          seen = new HashSet<>(8);
        }
        if (!seen.add(cur.key()) || seen.contains(tgt.key())) {
          return null;
        }
        cur = tgt;
      }
      return cur;
    }

    /** Substitute formals by actuals in one constructor/app argument, or null. */
    private static Arg substFormal(Arg arg, Map<String, Arg> sub) {
      if (arg instanceof VarArg v) {
        Arg r = sub.get(v.id().key());
        return r != null ? r : arg;
      }
      return arg instanceof LitArg ? arg : null;
    }

    /**
     * Resolve a saturated application to its known constructor by beta
     * substitution (see Note [Saturated singleton-target eval
     * devirtualization]), or null when any fail-closed condition trips.
     */
    /*
     * Note [Saturated thunk-body points-to]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * A 0-arg thunk whose (peeled) body is a saturated application
     * {@code t = mk a1..an} evaluates exactly the saturated call, so
     * points-to resolution of {@code t} follows the same beta-substitution
     * as a direct {@code case (mk a1..an) of ...} scrutinee (see Note
     * [Saturated singleton-target eval devirtualization]); likewise a
     * saturated callee whose body is a nullary application to a known
     * thunk {@code mk p = t} / {@code mk p = tc} (a {@code ConRhs} or
     * 0-arg closure thunk) resolves through that thunk. Both hops share
     * the one {@code visiting} set with {@link #resolveVar}: every hop
     * adds its callee/thunk key before descending and never removes it,
     * so a saturated cycle ({@code t = mk av}, {@code mk p = t}) revisits
     * a key and fails closed with UNKNOWN/null instead of ping-ponging
     * between the two resolvers (termination is the shared visited set,
     * not either depth counter). Fail closed unchanged: {@code $jvmDirect}
     * callees, shadowed/aliased saturated callees, arity mismatch,
     * dead-end saturated callees, non-atomic substituted fields, and
     * fields unbound at the use site ({@link #argsBound} in
     * {@link #materialize}) all keep the call.
     */
    private Target.KnownCon resolveAppCon(App a, Set<String> visiting, int depth) {
      if (depth > MAX_APP_CHAIN || a.fun() == null) {
        return null;
      }
      String funKey = a.fun().key();
      String funName = a.fun().name();
      if (funName != null && funName.endsWith(JVM_DIRECT_SUFFIX)) {
        return null;
      }
      // See Note [Saturated thunk-body points-to]: a nullary hop resolves
      // through points-to (case-binder known values, aliases, ConRhs and
      // 0-arg closure thunks), sharing the visited set so cycles fail
      // closed instead of diverging between the two resolvers.
      if (a.args().isEmpty()) {
        Target t = resolveVar(funKey, visiting, 0);
        return t instanceof Target.KnownCon kc ? kc : null;
      }
      // See Note [Evaluated-binding devirtualization peel]: a known-con
      // callee fails closed outright; an alias callee resolves to its
      // effective identity, and a shadowed, cyclic, or $jvmDirect
      // effective target fails closed under the shared visited set.
      if (binderKnown.containsKey(funKey)) {
        return null;
      }
      Ident effId = unwrapAliasIdent(a.fun());
      if (effId == null) {
        return null;
      }
      String effKey = effId.key();
      String effName = effId.name();
      if ((effName != null && effName.endsWith(JVM_DIRECT_SUFFIX))
          || binderKnown.containsKey(effKey) || shadow.containsKey(effKey)
          || !visiting.add(effKey)) {
        return null;
      }
      Bind b = local.containsKey(effKey) ? local.get(effKey) : topBinds.get(effKey);
      if (b == null || !(b.rhs() instanceof Closure cl) || cl.body() == null
          || cl.deadEnd() || cl.args().size() != a.args().size()) {
        return null;
      }
      Map<String, Arg> sub = new HashMap<>((cl.args().size() * 2) + 1);
      for (int i = 0; i < cl.args().size(); i++) {
        sub.put(cl.args().get(i).id().key(), a.args().get(i));
      }
      // See Note [Let-wrapped known bodies].
      Expr body = peelKnownBody(cl.body());
      if (body instanceof ConE ce) {
        List<Arg> args = new ArrayList<>(ce.args().size());
        for (Arg arg : ce.args()) {
          Arg sArg = substFormal(arg, sub);
          if (sArg == null) {
            return null;
          }
          args.add(sArg);
        }
        return new Target.KnownCon(ce.con(), List.copyOf(args));
      }
      if (body instanceof App inner && inner.fun() != null && !sub.containsKey(inner.fun().key())) {
        List<Arg> args = new ArrayList<>(inner.args().size());
        for (Arg arg : inner.args()) {
          Arg sArg = substFormal(arg, sub);
          if (sArg == null) {
            return null;
          }
          args.add(sArg);
        }
        return resolveAppCon(new App(inner.fun(), List.copyOf(args)), visiting, depth + 1);
      }
      return null;
    }

    /**
     * Build the direct {@link ConE} for a resolved constructor flow, or
     * null when any fail-closed condition trips (missing descriptor,
     * arity mismatch, or an argument unbound at the use site).
     *
     * <p>See Note [Materialized constructors carry empty arg_reps].
     */
    private ConE materialize(Target.KnownCon kc) {
      if (!argsBound(kc)) {
        return null;
      }
      // See Note [Materialized constructors carry empty arg_reps].
      return new ConE(kc.con(), kc.args(), List.of());
    }

    /**
     * The known constructor of a scrutinee already in direct form, or null.
     * A {@link ConE} scrutinee validates like a materialization (descriptor
     * present, field arity matches, arguments wire-safe); an entering
     * {@code App(u, [])} reuses the points-to verdict. Anything else is
     * unknown. See Note [Case-binder known-value propagation].
     */
    private Target.KnownCon scrutineeKnownCon(Expr scrut) {
      // See Note [Tick-transparent scrutinee devirtualization]: a ticked
      // constructor scrutinee names the same known value for propagation;
      // the ticks already fired with the outer scrutinee, so the nested
      // devirtualization carries no ticks of its own. Let layers peel the
      // same way (see Note [Let-wrapped known bodies]).
      Expr core = peelKnownBody(scrut);
      if (core instanceof ConE ce) {
        Target.KnownCon kc = new Target.KnownCon(ce.con(), ce.args());
        return argsBound(kc) ? kc : null;
      }
      if (core instanceof App s && s.fun() != null && !s.args().isEmpty()) {
        // See Note [Saturated singleton-target eval devirtualization].
        Target.KnownCon kc = resolveAppCon(s, new HashSet<>(32), 0);
        return kc != null && argsBound(kc) ? kc : null;
      }
      if (core instanceof App s && s.args().isEmpty() && s.fun() != null) {
        Target t = resolveVar(s.fun().key());
        return t instanceof Target.KnownCon kc ? kc : null;
      }
      return null;
    }

    /** True when every constructor argument is bound at the use site. */
    private boolean argsBound(Target.KnownCon kc) {
      if (doc.constructors() == null) {
        return false;
      }
      Constructor desc = doc.constructors().get(kc.con().key());
      if (desc == null || desc.fieldReps() == null
          || desc.fieldReps().size() != kc.args().size()) {
        return false;
      }
      for (Arg a : kc.args()) {
        if (a instanceof VarArg v) {
          String key = v.id().key();
          if (!topKeys.contains(key) && !extKeys.contains(key) && !scope.containsKey(key)) {
            return false;
          }
        } else if (!(a instanceof LitArg)) {
          return false;
        }
      }
      for (Rep r : desc.fieldReps()) {
        if (r == null) {
          return false;
        }
      }
      return true;
    }

    /**
     * True when the arm is consistent with the known scrutinee value: the
     * data arm naming the same constructor with matching arity, or the
     * default arm. Mismatched data arms are dead and stay opaque. Literal
     * arms never match a constructor scrutinee.
     */
    private static boolean armConsistentWith(Alt a, Target.KnownCon kc) {
      if (ALT_DEFAULT.equals(a.c())) {
        return true;
      }
      if (ALT_DATA.equals(a.c()) && a.con() != null
          && a.con().key().equals(kc.con().key())
          && a.binders().size() == kc.args().size()) {
        return true;
      }
      return false;
    }

    /** Map one case binder to its known constructor value (scope-precise). */
    private void enterBinderKnown(String key, Target.KnownCon kc) {
      boolean had = binderKnown.containsKey(key);
      Target.KnownCon prev = binderKnown.get(key);
      binderKnown.put(key, kc);
      undo.addLast(() -> {
        if (had) {
          binderKnown.put(key, prev);
        } else {
          binderKnown.remove(key);
        }
      });
    }

    /**
     * Alias the matching data arm's field binders to the constructor's
     * argument variables, so nested cases over unpacked fields resolve
     * transitively. Only variable arguments alias (literals have no
     * points-to target); consistent arity is established by {@link
     * #armConsistentWith}.
     */
    private void enterFieldAliases(Alt a, Target.KnownCon kc) {
      if (!"data".equals(a.c()) || a.con() == null
          || !a.con().key().equals(kc.con().key())
          || a.binders().size() != kc.args().size()) {
        return;
      }
      for (int i = 0; i < a.binders().size(); i++) {
        Arg arg = kc.args().get(i);
        if (arg instanceof VarArg v) {
          String key = a.binders().get(i).id().key();
          boolean had = binderAlias.containsKey(key);
          Arg prev = binderAlias.get(key);
          binderAlias.put(key, v);
          undo.addLast(() -> {
            if (had) {
              binderAlias.put(key, prev);
            } else {
              binderAlias.remove(key);
            }
          });
        }
      }
    }

    /**
     * Whole-module points-to resolution with a visited-set cycle guard
     * and a bounded depth: thunk indirections ({@code App(u, [])} bodies)
     * are followed to constructor values; anything else (functions with
     * formals, unresolvable, recursive loops past the bound) is
     * {@code UNKNOWN}. Terminates on cyclic graphs by construction.
     */
    private Target resolveVar(String key) {
      return resolveVar(key, new HashSet<>(32), 0);
    }

    private Target resolveVar(String key, Set<String> visiting, int depth) {
      if (depth > MAX_RESOLVE_DEPTH || !visiting.add(key)) {
        return Target.Unknown.INSTANCE;
      }
      // See Note [Case-binder known-value propagation]: a case binder (or
      // an unpacked field) mapped in an enclosing consistent arm names a
      // known constructor value even though the key is shadowed.
      Target.KnownCon kc = binderKnown.get(key);
      if (kc != null) {
        return kc;
      }
      Arg alias = binderAlias.get(key);
      if (alias instanceof VarArg v) {
        return resolveVar(v.id().key(), visiting, depth + 1);
      }
      if (alias != null || shadow.containsKey(key)) {
        // A formal, case binder, or alternative binder shadows any binding:
        // values of unknown shape never devirtualize.
        return Target.Unknown.INSTANCE;
      }
      Bind b = local.containsKey(key) ? local.get(key) : topBinds.get(key);
      if (b == null) {
        return Target.Unknown.INSTANCE;
      }
      Rhs rhs = b.rhs();
      if (rhs instanceof ConRhs cr) {
        return new Target.KnownCon(cr.con(), cr.args());
      }
      if (rhs instanceof Closure c) {
        if (!c.args().isEmpty()) {
          // Known function target: already a direct call, nothing to devirtualize.
          return Target.Unknown.INSTANCE;
        }
        if (c.deadEnd()) {
          // See Note [Evaluated-binding devirtualization peel]: a dead-end
          // thunk never returns its body value, so its constructor body is
          // unreachable code; materializing it would invent a value nobody
          // evaluates. The saturated path gates deadEnd identically.
          return Target.Unknown.INSTANCE;
        }
        // See Note [Let-wrapped known bodies].
        Expr body = peelKnownBody(c.body());
        if (body instanceof ConE ce) {
          return new Target.KnownCon(ce.con(), ce.args());
        }
        if (body instanceof App a && a.fun() != null) {
          if (a.args().isEmpty()) {
            return resolveVar(a.fun().key(), visiting, depth + 1);
          }
          // See Note [Saturated thunk-body points-to]: a saturated thunk
          // body resolves by the same beta-substitution as a direct
          // saturated scrutinee, sharing the visited set (cycle fail-closed).
          Target.KnownCon resolved = resolveAppCon(a, visiting, 0);
          return resolved != null ? resolved : Target.Unknown.INSTANCE;
        }
      }
      return Target.Unknown.INSTANCE;
    }

    // --------------------------------------------- scope threading helpers
    //
    // Strictly-nested mark/rollback discipline: every enter appends exact
    // undo records, so shadowing restores precisely and resolution can
    // never see a stale mapping (unsound direction). Over-scoping would
    // only skip rewrites (fail closed).

    /** Undo stack for scope entries; {@link #markScope} snapshots it. */
    private final java.util.ArrayDeque<Runnable> undo = new java.util.ArrayDeque<>();

    /** Lexical names bound at the current point (multi-set for shadowing). */
    private final Map<String, Integer> scope = new HashMap<>();

    /** Non-bind value names (formals, case/alt binders) shadowing resolution. */
    private final Map<String, Integer> shadow = new HashMap<>();

    /** Case binders mapped to known constructor values (see the Note above). */
    private final Map<String, Target.KnownCon> binderKnown = new HashMap<>();

    /** Unpacked field binders aliased to constructor argument variables. */
    private final Map<String, Arg> binderAlias = new HashMap<>();

    private int markScope() {
      return undo.size();
    }

    private void rollbackScope(int mark) {
      while (undo.size() > mark) {
        undo.removeLast().run();
      }
    }

    private void countUp(Map<String, Integer> counts, String key) {
      counts.put(key, counts.getOrDefault(key, 0) + 1);
      undo.addLast(() -> {
        int n = counts.getOrDefault(key, 0);
        if (n <= 1) {
          counts.remove(key);
        } else {
          counts.put(key, n - 1);
        }
      });
    }

    /** Enter formals/case/alt binders: in scope, but opaque to resolution. */
    private void enterValueBinders(List<Binder> binders) {
      for (Binder b : binders) {
        enterValueBinder(b);
      }
    }

    private void enterValueBinder(Binder b) {
      String key = b.id().key();
      countUp(scope, key);
      countUp(shadow, key);
    }

    /** Enter let-bound names with exact shadowing restore. */
    private void enterBindValues(List<Bind> binds) {
      for (Bind b : binds) {
        enterBindValue(b);
      }
    }

    private void enterBindValue(Bind b) {
      String key = b.binder().id().key();
      countUp(scope, key);
      boolean had = local.containsKey(key);
      Bind prev = local.get(key);
      local.put(key, b);
      undo.addLast(() -> {
        if (had) {
          local.put(key, prev);
        } else {
          local.remove(key);
        }
      });
    }
  }
}
