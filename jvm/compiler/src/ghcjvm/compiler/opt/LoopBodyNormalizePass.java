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
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * General loop-body normalization ({@code "loop-body-normalize"}).
 *
 * <p>Two scope-safe structural normalizations, keyed only on binding
 * shapes and expression shapes. No workload, module, symbol, literal, or
 * constant is recognized anywhere. See Note [Loop body normalize].
 *
 * <p>Note [Loop body normalize]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A plain (non-escaping, non-recursive) {@code let} directly nested in
 * the body of another plain {@code let} with the same escaping marker
 * floats into a sibling single-bind nest when the binder keys are
 * disjoint, no inner right-hand side mentions an outer binder key, and
 * no stored capture list inside the inner group names an outer binder
 * key: the wire format allows exactly one bind per non-recursive let
 * (Reader V6.5), so no multi-bind group is ever built. Both groups
 * are lazy in the same order, every right-hand side keeps its scope
 * (inner right-hand sides never saw the outer binders as siblings, and
 * the disjointness gate keeps that true), and the body keeps the union
 * scope. Stored capture lists can over-approximate (an earlier pass
 * may drop a use without slimming the list), and {@code JstgVerify}
 * trusts them, so the merge fails closed on those too rather than
 * orphan a stored free. Transparent profiling ticks around the inner
 * group peel off and re-wrap the merged body in order: ticks bind
 * nothing and still evaluate exactly once. Join-point ({@code
 * no-escape}) and recursive groups never
 * merge (fail closed): their scoping and entry discipline differs. A
 * {@code case} over a directly nested plain {@code let} body floats the
 * case inside: {@code case (let bs in e) of { q -> b }} becomes {@code
 * let bs in case e of { q -> b }} when no outer-binder key collides
 * with the case binder, an alternative binder, or a name the
 * alternatives read. Ticks around the {@code let} scrutinee move with
 * it, so {@code case (tick t (let bs in e))} becomes {@code let bs in
 * case (tick t e)} with the same single tick evaluation. Allocation,
 * forcing, and order are unchanged (the
 * bindings are still allocated before the scrutinee runs, and the
 * alternatives still run after), while the scrutinee no longer hides
 * behind the bindings. Both rules only regroup existing bindings, so
 * they never grow the program, mint no binder, and repair no capture
 * list.
 *
 * <p>Note [Loop-invariant projection hoist]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A single-bind immediately-entered {@code rec} tail loop whose body
 * (under profiling ticks) opens with a single-constructor {@code alg}
 * case on a bare variable that is neither the loop binder, a formal,
 * nor an alt binder floats that projection above the loop:
 * {@code let rec go = \as -> case v of C fs -> e} with the let body a
 * saturated entry call to {@code go} becomes {@code case v of C fs ->
 * let rec go = \as -> e}. The entry call evaluates the loop
 * unconditionally, so forcing {@code v} at the hoisted case is the
 * first-iteration forcing made once, exactly as
 * {@code licm-header-case} in {@code PeepholeLicmPass} (which also
 * handles tick-wrapped headers there; this late structural copy
 * catches header projections normalized into shape by
 * {@code FoldCasePass} between the two {@code peephole-licm} runs).
 * No binder is freshened or minted: the case and alt binders keep
 * their identity and keep shadowing exactly the loop body they bound
 * before, so the rewrite fails closed when an entry argument (now
 * inside their scope), a formal, the loop binder, or a stored capture
 * of the loop closure names one of those keys or the scrutinee key.
 * The loop closure's stored free list gains exactly the moved binders
 * its new body reads, so {@code JstgVerify} capture completeness holds.
 * Ticks peel for the match and re-wrap the new loop body, keeping
 * per-iteration tick multiplicity. The companion
 * {@code redundant-prim-guard} collapse in {@code PeepholeLicmPass}
 * removes inner prim guards re-dispatching a variable an enclosing
 * default arm already dispatched.
 *
 * <p>Note [Loop prim guard hoist]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The same hoist applies to a header {@code prim} case with one
 * {@code default} alternative and one to three {@code lit}
 * alternatives (a literal comparison dispatch) on a bare
 * loop-invariant variable; duplicate literal arms fail closed:
 * {@code let rec go = \as -> case v of { lit L -> e1; default -> e2 }}
 * with entry call {@code go args'} becomes {@code case v of { lit L ->
 * let rec go = \as -> e1 in go args'; default -> let rec go = \as -> e2
 * in go args' }}. The entry call evaluates the loop unconditionally, so
 * forcing {@code v} at the hoisted comparison is the first-iteration
 * forcing made once, and the invariant scrutinee selects the same arm
 * on every iteration. Only the closure/entry skeleton duplicates (one
 * copy per arm); the arm bodies move unsplit, ticks re-wrap per arm so
 * per-iteration multiplicity is kept, and every gate of Note
 * [Loop-invariant projection hoist] applies across both alternatives:
 * the scrutinee is neither the loop binder, a formal, nor any
 * alternative binder, no moved binder collides with the loop binder or
 * a formal, no entry variable argument names a moved binder, and no
 * stored loop capture names one. Each arm's closure stored free list
 * gains exactly the moved binders its own body reads. Any other header
 * keeps its shape.
 *
 * <p>Note [Multi-arm projection hoist]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The projection hoist generalizes the same way to a header {@code alg}
 * case with two to four {@code data} alternatives on a bare
 * loop-invariant variable: one loop clone per constructor arm floats
 * above the loop ({@code let rec go = \as -> case v of { C1 fs -> e1;
 * C2 gs -> e2 }} becomes {@code case v of { C1 fs -> let rec go =
 * \as -> e1 in go args'; C2 gs -> let rec go = \as -> e2 in go args'
 * }}). The entry call evaluates the loop unconditionally, so forcing
 * {@code v} at the hoisted projection is the first-iteration forcing
 * made once, and the invariant scrutinee selects the same arm on every
 * iteration. Every gate of Note [Loop-invariant projection hoist]
 * applies across all alternatives at once (fail closed if any arm would
 * collide, any entry argument or stored loop capture names a moved
 * binder, or the scrutinee is the loop binder, a formal, or an
 * alternative binder); each duplicated closure gains exactly the moved
 * binders its own body reads, ticks re-wrap per arm, and only the
 * closure/entry skeleton duplicates.
 *
 * <p>Note [Invariant let hoist]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A plain (non-recursive, non-join-point) single-bind {@code let} in
 * the tick/let prefix of the same tail-loop body whose right-hand side
 * never mentions a loop formal or the loop binder (recomputed reads
 * and stored captures alike) is loop-invariant: its thunk allocation
 * evaluates identically on every iteration, so the let floats above
 * the {@code rec} loop and the inner body keeps no per-iteration
 * allocation for it. The peel stops at the first variant let -- a
 * plain unboxed accumulator update over the formals
 * (``let acc1 = acc +# x in ...``) stays in the header, directly
 * wrapping the core, so TailLoopPass arm-wrapper float still sees the
 * scalar lane (and when that accumulator feeds the header dispatch
 * scrutinee directly, the primop substitutes into the scrutinee and
 * the thunk let drops out entirely -- {@code loop-acc-subst}).
 * Entry arguments and stored loop captures naming the
 * hoisted binder would re-resolve outside the loop (fail closed), as
 * do a binder colliding with a formal, the loop binder, an earlier
 * hoisted binder, or a header case/alt binder. Ticks peeled before
 * the core stay inside the loop body, keeping per-iteration tick
 * multiplicity. The stripped loop recurses into the projection/guard
 * hoists above, and every duplicated loop closure gains exactly the
 * hoisted binders its new body reads as stored captures. The peel
 * also continues below the first variant header let (typically the
 * accumulator update the rule must leave in place): a plain
 * single-bind unboxed read/computation thunk there whose recomputed
 * reads and stored captures name no formal, the loop binder, or a
 * variant binder -- and whose binder no variant right-hand side
 * mentions -- floats above the loop while the variant lets keep
 * their order directly around the stripped core. The invariant
 * read therefore happens once instead of per iteration, below the
 * accumulator it does not depend on.
 */
public final class LoopBodyNormalizePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "loop-body-normalize";

  /** Rule name for let-flatten match statistics. */
  public static final String LET_FLATTEN = "let-flatten";

  /** Rule name for case-of-let match statistics. */
  public static final String CASE_OF_LET = "case-of-let";

  /** Rule name for loop-projection-hoist match statistics. */
  public static final String LOOP_PROJECTION_HOIST = "loop-projection-hoist";

  /** Rule name for prim lit/default guard hoist match statistics. */
  public static final String LOOP_PRIM_GUARD_HOIST = "loop-prim-guard-hoist";

  /** Rule name for invariant header-let hoist match statistics. */
  public static final String LOOP_INVARIANT_LET_HOIST = "loop-invariant-let-hoist";

  /** Rule name for header accumulator substitution match statistics. */
  public static final String LOOP_ACC_SUBST = "loop-acc-subst";

  /**
   * Maximum alternatives of one hoisted header case (prim guard or
   * multi-arm projection): the loop skeleton duplicates once per arm,
   * so the fan-out is bounded however many arms the header dispatch
   * distinguishes.
   */
  private static final int MAX_GUARD_ARMS = 4;

  /**
   * Total primops allowed as a below-variant guard scrutinee (W292):
   * scalar compares, bitwise/shift/mask arithmetic, width conversions,
   * and {@code sizeof} length reads. {@code quot}/{@code rem}/{@code div}/
   * {@code mod} lanes are deliberately absent: they can bottom, so a
   * guard dispatching on them never qualifies as a hoistable read.
   */
  private static final Set<String> LOOP_TOTAL_PRIMOPS = Set.of(
      "+#", "-#", "*#", "negateInt#", "andI#", "orI#", "xorI#", "notI#",
      "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
      "==#", "/=#", "<#", "<=#", ">#", ">=#",
      "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#", "not#",
      "uncheckedShiftL#", "uncheckedShiftRL#",
      "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#",
      "int2Word#", "word2Int#", "intToInt64#", "int64ToWord64#",
      "word32ToWord#", "wordToWord32#", "word8ToWord#", "wordToWord8#",
      "sizeofArray#", "sizeofMutableArray#", "sizeofSmallArray#",
      "sizeofSmallMutableArray#", "sizeofByteArray#", "sizeofMutableByteArray#");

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
    // Lazy per-group lists (see Note [Lazy loop-body rebuild]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = null;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind nb = rewriteBind(c, src.get(i));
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

  private static Bind rewriteBind(OptCtx ctx, Bind b) {
    if (b.rhs() instanceof Closure cl) {
      if (cl.body() == null) {
        return b;
      }
      Expr body = rewriteExpr(ctx, cl.body());
      if (body == cl.body()) {
        return b;
      }
      return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
          cl.typeReps(), cl.deadEnd()));
    }
    return b;
  }

  /**
   * Note [Lazy loop-body rebuild]
   * -----------------------------
   * Unchanged case and let nodes share their input alt/bind lists instead
   * of paying one {@code ArrayList} plus one defensive copy per visited
   * node: the copy is built only on the first changed child. Tick prefixes
   * are collected lazily (no list when the scrutinee has no ticks), and
   * the re-wrap loop is shared cold code ({@link #coldWrapTicks}) so both
   * float rules keep the hot matcher under the C2 inline budget. All gates
   * still fail closed on exactly the same shapes.
   *
   * <p>Note [B3 Opt Pass Throughput]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Throughput-only shapes: the per-alt scope sets are pre-sized from the
   * alternative binder counts and the case-binder key is hoisted out of
   * the per-alt loops. Every rewrite decision is unchanged.
   */
  private static Expr rewriteExpr(OptCtx ctx, Expr e) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut());
      List<Alt> alts = null;
      boolean altChanged = scrut != c.scrut();
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Expr rhs = rewriteExpr(ctx, a.rhs());
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          altChanged = true;
        }
      }
      CaseE cur = altChanged
          ? new CaseE(scrut, c.binder(), c.altType(),
              alts == null ? c.alts() : List.copyOf(alts))
          : c;
      return floatCaseOfLet(ctx, cur);
    } else if (e instanceof LetE l) {
      List<Bind> binds = null;
      boolean bindChanged = false;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Bind nb = rewriteBind(ctx, b);
        if (nb != b) {
          if (binds == null) {
            binds = new ArrayList<>(l.binds());
          }
          binds.set(i, nb);
          bindChanged = true;
        }
      }
      Expr body = rewriteExpr(ctx, l.body());
      LetE cur = (!bindChanged && body == l.body()) ? l
          : new LetE(l.noEscape(), l.rec(),
              binds == null ? l.binds() : List.copyOf(binds), body);
      // See Note [Loop-invariant projection hoist].
      return hoistLoopProjection(ctx, flattenLet(ctx, cur));
    } else if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body());
      if (body == t.body()) {
        return t;
      }
      return new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Hoist a tick-wrapped single-constructor header projection out of a
   * single-bind immediately-entered {@code rec} tail loop. See Note
   * [Loop-invariant projection hoist]: every gate fails closed on the
   * shape left untouched.
   */
  private static Expr hoistLoopProjection(OptCtx ctx, Expr e) {
    if (!(e instanceof LetE l) || !l.rec() || l.noEscape() || l.binds().size() != 1) {
      return e;
    }
    Bind b = l.binds().get(0);
    if (!(b.rhs() instanceof Closure cl) || cl.args().isEmpty()
        || (!"reentrant".equals(cl.update()) && !"jumped-to".equals(cl.update()))) {
      return e;
    }
    if (!(l.body() instanceof App entry)
        || !entry.fun().key().equals(b.binder().id().key())
        || entry.args().size() != cl.args().size()) {
      return e;
    }
    // See Note [Invariant let hoist]: peel ticks and invariant plain
    // lets, continuing below the first variant (accumulator) let for
    // invariant unboxed reads; with no invariant let the shapes below
    // run unchanged.
    {
      String gPre = b.binder().id().key();
      Set<String> preFormals = new HashSet<>((cl.args().size() * 2) + 1);
      for (Binder f : cl.args()) {
        preFormals.add(f.id().key());
      }
      List<LetE> invLets = null;
      List<LetE> variantLets = null;
      List<String> preTicks = null;
      Expr peeled = cl.body();
      while (true) {
        if (peeled instanceof TickE t) {
          if (preTicks == null) {
            preTicks = new ArrayList<>();
          }
          preTicks.add(t.tick());
          peeled = t.body();
        } else if (peeled instanceof LetE le && variantLets == null
            && isHoistableInvariantLet(le, gPre, preFormals, cl, entry, invLets)) {
          if (invLets == null) {
            invLets = new ArrayList<>();
          }
          invLets.add(le);
          peeled = le.body();
        } else if (peeled instanceof LetE le && variantLets == null
            && isPlainSingleLet(le)) {
          // First variant header let: look below it for invariant reads.
          variantLets = new ArrayList<>();
          variantLets.add(le);
          peeled = le.body();
        } else if (peeled instanceof LetE le && variantLets != null
            && isHoistableBelowVariantLet(le, gPre, preFormals, cl, entry, invLets,
                variantLets)) {
          if (invLets == null) {
            invLets = new ArrayList<>();
          }
          invLets.add(le);
          peeled = le.body();
        } else if (peeled instanceof LetE le && variantLets != null
            && isPlainSingleLet(le)) {
          // W292 induction normalization: a second (or later) variant
          // header let -- e.g. a masked induction update
          // ``m1 = andI#(a1, 255)`` below the accumulator update -- joins
          // the variant chain in its original order instead of stopping
          // the peel, so an invariant read below the whole chain still
          // floats above the loop. Variant RHS mentions are re-gated by
          // isHoistableBelowVariantLet against every chained key below.
          variantLets.add(le);
          peeled = le.body();
        } else {
          break;
        }
      }
      if (invLets != null) {
        return finishInvariantLetHoist(ctx, l, b, cl, entry, invLets, variantLets, preTicks,
            peeled, gPre, preFormals);
      }
      Expr substCore = variantLets != null ? variantLets.get(0) : peeled;
      Expr accSubst = trySubstHeaderAccumulator(ctx, l, b, cl, entry, substCore, preTicks);
      if (accSubst != null) {
        return accSubst;
      }
    }
    List<String> ticks = null;
    Expr body = cl.body();
    while (body instanceof TickE t) {
      if (ticks == null) {
        ticks = new ArrayList<>();
      }
      ticks.add(t.tick());
      body = t.body();
    }
    if (!(body instanceof CaseE hc)) {
      return e;
    }
    // See Note [Loop prim guard hoist].
    if (hc.altType() != null && "prim".equals(hc.altType().t())) {
      return hoistPrimGuard(ctx, l, b, cl, entry, hc, ticks);
    }
    // See Note [Multi-arm projection hoist].
    if (hc.altType() != null && "alg".equals(hc.altType().t()) && hc.alts() != null
        && hc.alts().size() >= 2 && hc.alts().size() <= MAX_GUARD_ARMS) {
      return hoistMultiArmProjection(ctx, l, b, cl, entry, hc, ticks);
    }
    if (hc.altType() == null || !"alg".equals(hc.altType().t()) || hc.alts().size() != 1) {
      return e;
    }
    Alt alt = hc.alts().get(0);
    if (!"data".equals(alt.c()) || alt.con() == null
        || !(hc.scrut() instanceof App scrutApp) || !scrutApp.args().isEmpty()) {
      return e;
    }
    String gKey = b.binder().id().key();
    String vKey = scrutApp.fun().key();
    String cbKey = hc.binder().id().key();
    Set<String> formalKeys = new HashSet<>((cl.args().size() * 2) + 1);
    for (Binder f : cl.args()) {
      formalKeys.add(f.id().key());
    }
    Set<String> altKeys = new HashSet<>((alt.binders().size() * 2) + 1);
    for (Binder f : alt.binders()) {
      altKeys.add(f.id().key());
    }
    if (vKey.equals(gKey) || formalKeys.contains(vKey) || altKeys.contains(vKey)
        || cbKey.equals(gKey) || altKeys.contains(cbKey)) {
      return e;
    }
    for (String k : altKeys) {
      if (k.equals(gKey) || formalKeys.contains(k)) {
        return e;
      }
    }
    // Entry arguments move inside the case/alt scope; a stored loop
    // capture naming a moved binder would re-resolve to it. Both fail
    // closed (see Note [Loop-invariant projection hoist]).
    for (Arg arg : entry.args()) {
      if (arg instanceof VarArg v
          && (v.id().key().equals(cbKey) || altKeys.contains(v.id().key()))) {
        return e;
      }
    }
    for (Ident f : cl.free()) {
      if (f != null && (cbKey.equals(f.key()) || altKeys.contains(f.key()))) {
        return e;
      }
    }
    ctx.recordMatch(NAME, LOOP_PROJECTION_HOIST);
    Expr newBody = coldWrapTicks(ticks, alt.rhs());
    Set<String> refs = new HashSet<>();
    collectFree(newBody, formalKeys, refs);
    // The moved case/alt binders are now captures of the loop closure:
    // its stored free list gains exactly those it reads (the gate above
    // already refused a stored free naming one of them for an enclosing
    // binder, so no moved key is listed twice).
    List<Ident> newFree = new ArrayList<>(cl.free());
    if (refs.contains(cbKey)) {
      newFree.add(hc.binder().id());
    }
    for (Binder f : alt.binders()) {
      if (refs.contains(f.id().key())) {
        newFree.add(f.id());
      }
    }
    Closure newCl = new Closure(cl.update(), cl.ccs(), List.copyOf(newFree), cl.args(), newBody,
        cl.typeReps(), cl.deadEnd());
    LetE newLet = new LetE(l.noEscape(), refs.contains(gKey),
        List.of(new Bind(b.binder(), newCl)), l.body());
    ctx.recordRewrite(NAME, LOOP_PROJECTION_HOIST);
    return new CaseE(hc.scrut(), hc.binder(), hc.altType(),
        List.of(new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), newLet)));
  }

  /**
   * Hoist a {@code prim} header case with one {@code default} and one to
   * three distinct {@code lit} alternatives on a bare loop-invariant variable above
   * its tail loop. See Note [Loop prim guard hoist]: every gate fails
   * closed on the shape left untouched.
   */
  private static Expr hoistPrimGuard(OptCtx ctx, LetE l, Bind b, Closure cl,
      App entry, CaseE hc, List<String> ticks) {
    if (hc.alts() == null || hc.alts().size() < 2 || hc.alts().size() > MAX_GUARD_ARMS
        || !(hc.scrut() instanceof App scrutApp) || scrutApp.args() == null
        || !scrutApp.args().isEmpty()) {
      return l;
    }
    // See Note [Loop prim guard hoist]: one default plus one to three
    // distinct lit arms; duplicate literals or a second default fail
    // closed (the dispatch would be ambiguous outside the loop too).
    int litCount = 0;
    int defCount = 0;
    Set<String> seenLits = new HashSet<>((hc.alts().size() * 2) + 1);
    for (Alt a : hc.alts()) {
      if (a == null) {
        return l;
      }
      if ("lit".equals(a.c())) {
        if (a.lit() == null
            || !seenLits.add(String.valueOf(a.lit().kind()) + "|"
                + String.valueOf(a.lit().type()) + "|" + String.valueOf(a.lit().value()))) {
          return l;
        }
        litCount++;
      } else if ("default".equals(a.c())) {
        defCount++;
      } else {
        return l;
      }
    }
    if (litCount == 0 || defCount != 1) {
      return l;
    }
    String gKey = b.binder().id().key();
    String vKey = scrutApp.fun().key();
    String cbKey = hc.binder().id().key();
    Set<String> formalKeys = new HashSet<>((cl.args().size() * 2) + 1);
    for (Binder f : cl.args()) {
      formalKeys.add(f.id().key());
    }
    Set<String> altKeys = new HashSet<>(4);
    for (Alt a : hc.alts()) {
      for (Binder f : a.binders()) {
        altKeys.add(f.id().key());
      }
    }
    if (vKey.equals(gKey) || formalKeys.contains(vKey) || altKeys.contains(vKey)
        || cbKey.equals(gKey) || formalKeys.contains(cbKey) || altKeys.contains(cbKey)) {
      return l;
    }
    for (String k : altKeys) {
      if (k.equals(gKey) || formalKeys.contains(k)) {
        return l;
      }
    }
    // Entry arguments and stored loop captures move inside the case
    // scope; naming a moved binder would re-resolve to it (fail closed,
    // see Note [Loop prim guard hoist]).
    for (Arg arg : entry.args()) {
      if (arg instanceof VarArg v
          && (v.id().key().equals(cbKey) || altKeys.contains(v.id().key()))) {
        return l;
      }
    }
    for (Ident f : cl.free()) {
      if (f != null && (cbKey.equals(f.key()) || altKeys.contains(f.key()))) {
        return l;
      }
    }
    ctx.recordMatch(NAME, LOOP_PRIM_GUARD_HOIST);
    List<Alt> moved = new ArrayList<>(hc.alts().size());
    for (Alt a : hc.alts()) {
      Expr newBody = coldWrapTicks(ticks, a.rhs());
      Set<String> refs = new HashSet<>();
      collectFree(newBody, formalKeys, refs);
      // The moved case/alt binders are now captures of this arm's loop
      // closure: its stored free list gains exactly those it reads.
      List<Ident> newFree = new ArrayList<>(cl.free());
      if (refs.contains(cbKey)) {
        newFree.add(hc.binder().id());
      }
      for (Binder f : a.binders()) {
        if (refs.contains(f.id().key())) {
          newFree.add(f.id());
        }
      }
      Closure newCl = new Closure(cl.update(), cl.ccs(), List.copyOf(newFree), cl.args(),
          newBody, cl.typeReps(), cl.deadEnd());
      // Keep the original rec discipline on both arms: an exit arm whose
      // body never tail-calls still enters through the same rec let.
      LetE newLet = new LetE(l.noEscape(), l.rec(),
          List.of(new Bind(b.binder(), newCl)), entry);
      moved.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), newLet));
    }
    ctx.recordRewrite(NAME, LOOP_PRIM_GUARD_HOIST);
    return new CaseE(hc.scrut(), hc.binder(), hc.altType(), List.copyOf(moved));
  }

  /**
   * Hoist a multi-arm {@code alg} header projection (two to four
   * {@code data} alternatives) on a bare loop-invariant variable above
   * its tail loop, one loop clone per arm. See Note [Multi-arm
   * projection hoist]: every gate fails closed on the shape left
   * untouched.
   */
  private static Expr hoistMultiArmProjection(OptCtx ctx, LetE l, Bind b, Closure cl,
      App entry, CaseE hc, List<String> ticks) {
    if (!(hc.scrut() instanceof App scrutApp) || scrutApp.args() == null
        || !scrutApp.args().isEmpty() || scrutApp.fun() == null
        || scrutApp.fun().key() == null || hc.binder() == null
        || hc.binder().id() == null || hc.binder().id().key() == null) {
      return l;
    }
    for (Alt a : hc.alts()) {
      if (a == null || !"data".equals(a.c()) || a.con() == null || a.binders() == null) {
        return l;
      }
      for (Binder f : a.binders()) {
        if (f == null || f.id() == null || f.id().key() == null) {
          return l;
        }
      }
    }
    String gKey = b.binder().id().key();
    String vKey = scrutApp.fun().key();
    String cbKey = hc.binder().id().key();
    Set<String> formalKeys = new HashSet<>((cl.args().size() * 2) + 1);
    for (Binder f : cl.args()) {
      formalKeys.add(f.id().key());
    }
    Set<String> altKeys = new HashSet<>((hc.alts().size() * 2) + 1);
    for (Alt a : hc.alts()) {
      for (Binder f : a.binders()) {
        altKeys.add(f.id().key());
      }
    }
    if (vKey.equals(gKey) || formalKeys.contains(vKey) || altKeys.contains(vKey)
        || cbKey.equals(gKey) || formalKeys.contains(cbKey) || altKeys.contains(cbKey)) {
      return l;
    }
    for (String k : altKeys) {
      if (k.equals(gKey) || formalKeys.contains(k)) {
        return l;
      }
    }
    // Entry arguments and stored loop captures move inside every arm's
    // case scope; naming a moved binder would re-resolve to it in any
    // arm (fail closed, see Note [Multi-arm projection hoist]).
    for (Arg arg : entry.args()) {
      if (arg instanceof VarArg v
          && (v.id().key().equals(cbKey) || altKeys.contains(v.id().key()))) {
        return l;
      }
    }
    for (Ident f : cl.free()) {
      if (f != null && (cbKey.equals(f.key()) || altKeys.contains(f.key()))) {
        return l;
      }
    }
    ctx.recordMatch(NAME, LOOP_PROJECTION_HOIST);
    List<Alt> moved = new ArrayList<>(hc.alts().size());
    for (Alt a : hc.alts()) {
      Expr newBody = coldWrapTicks(ticks, a.rhs());
      Set<String> refs = new HashSet<>();
      collectFree(newBody, formalKeys, refs);
      // The moved case/alt binders are now captures of this arm's loop
      // closure: its stored free list gains exactly those it reads.
      List<Ident> newFree = new ArrayList<>(cl.free());
      if (refs.contains(cbKey)) {
        newFree.add(hc.binder().id());
      }
      for (Binder f : a.binders()) {
        if (refs.contains(f.id().key())) {
          newFree.add(f.id());
        }
      }
      Closure newCl = new Closure(cl.update(), cl.ccs(), List.copyOf(newFree), cl.args(),
          newBody, cl.typeReps(), cl.deadEnd());
      // Keep the original rec discipline on every arm (see the prim
      // guard hoist): an exit arm still enters through the same rec let.
      LetE newLet = new LetE(l.noEscape(), l.rec(),
          List.of(new Bind(b.binder(), newCl)), entry);
      moved.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), newLet));
    }
    ctx.recordRewrite(NAME, LOOP_PROJECTION_HOIST);
    return new CaseE(hc.scrut(), hc.binder(), hc.altType(), List.copyOf(moved));
  }

  /**
   * Substitute a header accumulator primop into the dispatch
   * scrutinee. See Note [Invariant let hoist]: after peeled ticks the
   * body is a plain single-bind let binding a thunk whose body is an
   * {@code OpE} with the binder's representations, its body is a case
   * scrutinizing the bare binder, and nothing else in the substituted
   * case reads the binder -- the let drops out and the primop becomes
   * the scrutinee, still evaluated exactly once per iteration with no
   * thunk allocation. Returns null (shape left untouched) on any
   * other shape.
   */
  private static Expr trySubstHeaderAccumulator(OptCtx ctx, LetE l, Bind b, Closure cl,
      App entry, Expr peeled, List<String> ticks) {
    if (!(peeled instanceof LetE accLet) || accLet.rec() || accLet.noEscape()
        || accLet.binds().size() != 1) {
      return null;
    }
    Bind bind = accLet.binds().get(0);
    if (!(bind.rhs() instanceof Closure th) || !th.args().isEmpty()
        || !(th.body() instanceof OpE opE) || opE.resultReps() == null
        || !opE.resultReps().equals(bind.binder().reps())) {
      return null;
    }
    if (!(accLet.body() instanceof CaseE hc)
        || !(hc.scrut() instanceof App scrutApp) || !scrutApp.args().isEmpty()
        || !scrutApp.fun().key().equals(bind.binder().id().key())) {
      return null;
    }
    CaseE moved = new CaseE(opE, hc.binder(), hc.altType(), hc.alts());
    Set<String> refs = new HashSet<>();
    collectFree(moved, Set.of(), refs);
    if (refs.contains(bind.binder().id().key())) {
      return null;
    }
    Expr newBody = coldWrapTicks(ticks, moved);
    if (orphansStoredFree(cl.body(), newBody)) {
      return null;
    }
    ctx.recordMatch(NAME, LOOP_ACC_SUBST);
    Closure newCl = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), newBody,
        cl.typeReps(), cl.deadEnd());
    ctx.recordRewrite(NAME, LOOP_ACC_SUBST);
    return new LetE(l.noEscape(), l.rec(), List.of(new Bind(b.binder(), newCl)), entry);
  }

  /**
   * True when {@code le} is a plain single-bind let whose right-hand
   * side is loop-invariant. See Note [Invariant let hoist]: every gate
   * fails closed -- recursive/join-point/multi-bind groups, rhs reads
   * or stored captures of a formal or the loop binder, a binder
   * colliding with a formal, the loop binder, an entry argument, a
   * stored loop capture, or an earlier hoisted binder.
   */
  private static boolean isHoistableInvariantLet(LetE le, String gKey,
      Set<String> formalKeys, Closure cl, App entry, List<LetE> soFar) {
    if (le.rec() || le.noEscape() || le.binds().size() != 1) {
      return false;
    }
    String k = le.binds().get(0).binder().id().key();
    if (k.equals(gKey) || formalKeys.contains(k)) {
      return false;
    }
    for (Ident f : cl.free()) {
      if (f != null && k.equals(f.key())) {
        return false;
      }
    }
    for (Arg arg : entry.args()) {
      if (arg instanceof VarArg v && k.equals(v.id().key())) {
        return false;
      }
    }
    if (soFar != null) {
      for (LetE p : soFar) {
        if (k.equals(p.binds().get(0).binder().id().key())) {
          return false;
        }
      }
    }
    Set<String> refs = new HashSet<>();
    collectFreeRhs(le.binds().get(0).rhs(), Set.of(), refs);
    if (refs.contains(gKey)) {
      return false;
    }
    for (String f : formalKeys) {
      if (refs.contains(f)) {
        return false;
      }
    }
    Set<String> stored = new HashSet<>();
    collectStoredFree(le.binds().get(0).rhs(), stored);
    if (stored.contains(gKey)) {
      return false;
    }
    for (String f : formalKeys) {
      if (stored.contains(f)) {
        return false;
      }
    }
    return true;
  }

  /** True for a plain (non-recursive, non-join-point) single-bind let. */
  private static boolean isPlainSingleLet(LetE le) {
    return le != null && !le.rec() && !le.noEscape() && le.binds() != null
        && le.binds().size() == 1 && le.binds().get(0) != null
        && le.binds().get(0).binder() != null && le.binds().get(0).binder().id() != null
        && le.binds().get(0).binder().id().key() != null;
  }

  /**
   * True when a tick-unwrapped body is an unboxed computation/read: one
   * primop over atomic operands, or a single-arm case returning a bare
   * variable. See Note [Invariant let hoist].
   */
  private static boolean isUnboxedReadShape(Expr body) {
    Expr b = body;
    while (b instanceof TickE t) {
      b = t.body();
    }
    if (b instanceof OpE o) {
      if (o.op() == null || !"primop".equals(o.op().k()) || o.args() == null) {
        return false;
      }
      for (Arg a : o.args()) {
        if (!(a instanceof VarArg) && !(a instanceof LitArg)) {
          return false;
        }
      }
      return true;
    }
    if (b instanceof CaseE c) {
      if (c.alts() == null || c.alts().size() != 1) {
        return isPrimGuardReadShape(c);
      }
      Alt a = c.alts().get(0);
      return a != null && a.rhs() instanceof App app && app.fun() != null
          && app.args() != null && app.args().isEmpty();
    }
    return false;
  }

  /**
   * W292 prim-guard read shape: a {@code prim} case with one {@code
   * default} and up to three distinct {@code lit} arms over a single
   * total-primop ({@link #LOOP_TOTAL_PRIMOPS}) scrutinee -- a shift-mask
   * guard, a scalar compare dispatch, or a {@code sizeof} length check --
   * every arm returning a bare variable force or a literal. The
   * scrutinee primop cannot bottom and an invariant scrutinee selects
   * the same arm every iteration; operand invariance itself is proven by
   * {@link #isHoistableBelowVariantLet}. Duplicate literals, a missing
   * default, a non-total scrutinee primop, and non-trivial arm bodies
   * all fail closed. See Note [Invariant let hoist].
   */
  private static boolean isPrimGuardReadShape(CaseE c) {
    if (c.altType() == null || !"prim".equals(c.altType().t())
        || c.alts() == null || c.alts().size() < 2 || c.alts().size() > MAX_GUARD_ARMS
        || !(c.scrut() instanceof OpE o) || o.op() == null || !"primop".equals(o.op().k())
        || o.op().name() == null || !LOOP_TOTAL_PRIMOPS.contains(o.op().name())
        || o.args() == null) {
      return false;
    }
    for (Arg a : o.args()) {
      if (!(a instanceof VarArg) && !(a instanceof LitArg)) {
        return false;
      }
    }
    int defaults = 0;
    Set<String> litKeys = new HashSet<>();
    for (Alt alt : c.alts()) {
      if (alt == null || alt.rhs() == null) {
        return false;
      }
      if ("default".equals(alt.c())) {
        defaults++;
      } else if ("lit".equals(alt.c()) && alt.lit() != null
          && alt.lit().kind() != null && alt.lit().value() != null) {
        if (!litKeys.add(alt.lit().kind() + "#" + alt.lit().value())) {
          return false;
        }
      } else {
        return false;
      }
      Expr rhs = alt.rhs();
      while (rhs instanceof TickE t) {
        rhs = t.body();
      }
      boolean bareForce = rhs instanceof App app && app.fun() != null
          && app.args() != null && app.args().isEmpty();
      if (!bareForce && !(rhs instanceof LitE)) {
        return false;
      }
    }
    return defaults == 1;
  }

  /**
   * True when {@code le} below a variant header let may float above the
   * loop. See Note [Invariant let hoist]: every gate of
   * {@link #isHoistableInvariantLet} applies, plus the read must not
   * mention a formal, the loop binder, or any variant binder (recomputed
   * reads and stored captures alike), no variant right-hand side may
   * mention the candidate binder (its mention would re-resolve to the
   * hoisted binder), and the candidate must be an unboxed read/computation
   * thunk. All failures keep the shape.
   */
  private static boolean isHoistableBelowVariantLet(LetE le, String gKey,
      Set<String> formalKeys, Closure cl, App entry, List<LetE> soFar,
      List<LetE> variantLets) {
    if (!isPlainSingleLet(le)) {
      return false;
    }
    Bind bind = le.binds().get(0);
    if (!(bind.rhs() instanceof Closure rc) || rc.args() == null || !rc.args().isEmpty()
        || "jumped-to".equals(rc.update()) || "single-entry".equals(rc.update())
        || !isUnboxedReadShape(rc.body())) {
      return false;
    }
    String k = bind.binder().id().key();
    if (k.equals(gKey) || formalKeys.contains(k)) {
      return false;
    }
    Set<String> variantKeys = new HashSet<>((variantLets.size() * 2) + 1);
    for (LetE vle : variantLets) {
      String vk = vle.binds().get(0).binder().id().key();
      variantKeys.add(vk);
      if (k.equals(vk)) {
        return false;
      }
    }
    if (soFar != null) {
      for (LetE p : soFar) {
        if (k.equals(p.binds().get(0).binder().id().key())) {
          return false;
        }
      }
    }
    for (Ident f : cl.free()) {
      if (f != null && k.equals(f.key())) {
        return false;
      }
    }
    for (Arg arg : entry.args()) {
      if (arg instanceof VarArg v && k.equals(v.id().key())) {
        return false;
      }
    }
    Set<String> refs = new HashSet<>();
    collectFreeRhs(bind.rhs(), Set.of(), refs);
    Set<String> stored = new HashSet<>();
    collectStoredFree(bind.rhs(), stored);
    for (String key : refs) {
      if (key.equals(gKey) || formalKeys.contains(key) || variantKeys.contains(key)) {
        return false;
      }
    }
    for (String key : stored) {
      if (key.equals(gKey) || formalKeys.contains(key) || variantKeys.contains(key)) {
        return false;
      }
    }
    for (LetE vle : variantLets) {
      for (Bind vb : vle.binds()) {
        Set<String> vrefs = new HashSet<>();
        collectFreeRhs(vb.rhs(), Set.of(), vrefs);
        Set<String> vstored = new HashSet<>();
        collectStoredFree(vb.rhs(), vstored);
        if (vrefs.contains(k) || vstored.contains(k)) {
          return false;
        }
      }
    }
    return true;
  }

  /**
   * Hoist the peeled invariant lets above the tail loop. See Note
   * [Invariant let hoist]: the stripped loop (ticks re-wrapped inside)
   * recurses into the projection/guard hoists; on any header-case
   * binder collision or a refused recursion the stripped loop stands
   * alone. Every surviving loop closure gains exactly the hoisted
   * binders its body reads.
   */
  private static Expr finishInvariantLetHoist(OptCtx ctx, LetE l, Bind b, Closure cl,
      App entry, List<LetE> invLets, List<LetE> variantLets, List<String> ticks, Expr core,
      String gKey, Set<String> formalKeys) {
    ctx.recordMatch(NAME, LOOP_INVARIANT_LET_HOIST);
    Expr strippedBody = coldWrapTicks(ticks, core);
    // Variant header lets peeled on the way to a below-variant invariant
    // read stay in the loop, in their original relative order, directly
    // around the stripped core (see Note [Invariant let hoist]).
    if (variantLets != null) {
      for (int i = variantLets.size() - 1; i >= 0; i--) {
        LetE vle = variantLets.get(i);
        strippedBody = new LetE(vle.noEscape(), vle.rec(), vle.binds(), strippedBody);
      }
    }
    Closure strippedCl = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), strippedBody,
        cl.typeReps(), cl.deadEnd());
    LetE strippedLet = new LetE(l.noEscape(), l.rec(),
        List.of(new Bind(b.binder(), strippedCl)), entry);
    Expr result = strippedLet;
    if (core instanceof CaseE hc && !invHeaderCollides(invLets, hc)) {
      Expr hoisted = hoistLoopProjection(ctx, strippedLet);
      if (hoisted != strippedLet) {
        result = addInvCaptures(hoisted, invLets, gKey);
      }
    }
    if (result == strippedLet) {
      Set<String> refs = new HashSet<>();
      collectFree(strippedBody, formalKeys, refs);
      List<Ident> newFree = new ArrayList<>(cl.free());
      addInvFree(newFree, invLets, refs);
      Closure newCl = new Closure(cl.update(), cl.ccs(), List.copyOf(newFree), cl.args(),
          strippedBody, cl.typeReps(), cl.deadEnd());
      result = new LetE(l.noEscape(), l.rec(), List.of(new Bind(b.binder(), newCl)), entry);
    }
    ctx.recordRewrite(NAME, LOOP_INVARIANT_LET_HOIST);
    return coldWrapLets(invLets, result);
  }

  /** True when a hoisted binder collides with a header case/alt binder. */
  private static boolean invHeaderCollides(List<LetE> invLets, CaseE hc) {
    String cbKey = hc.binder().id().key();
    for (LetE le : invLets) {
      String k = le.binds().get(0).binder().id().key();
      if (k.equals(cbKey)) {
        return true;
      }
      for (Alt a : hc.alts()) {
        for (Binder f : a.binders()) {
          if (k.equals(f.id().key())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  /** Append hoisted binder idents referenced by {@code refs} (no dups). */
  private static void addInvFree(List<Ident> newFree, List<LetE> invLets, Set<String> refs) {
    for (LetE le : invLets) {
      Binder binder = le.binds().get(0).binder();
      String k = binder.id().key();
      if (!refs.contains(k)) {
        continue;
      }
      boolean present = false;
      for (Ident f : newFree) {
        if (f != null && k.equals(f.key())) {
          present = true;
          break;
        }
      }
      if (!present) {
        newFree.add(binder.id());
      }
    }
  }

  /** Re-wrap {@code out} in hoisted lets, innermost (last peeled) first. */
  private static Expr coldWrapLets(List<LetE> invLets, Expr out) {
    Expr result = out;
    for (int i = invLets.size() - 1; i >= 0; i--) {
      LetE le = invLets.get(i);
      result = new LetE(le.noEscape(), le.rec(), le.binds(), result);
    }
    return result;
  }

  /**
   * Add the hoisted binders each surviving {@code gKey} loop closure
   * in {@code e} reads to its stored free list (bottom-up rebuild;
   * unchanged subtrees share identity).
   */
  private static Expr addInvCaptures(Expr e, List<LetE> invLets, String gKey) {
    if (e instanceof CaseE c) {
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Expr rhs = addInvCaptures(a.rhs(), invLets, gKey);
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      return alts == null ? e
          : new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Expr body = addInvCaptures(l.body(), invLets, gKey);
      if (l.rec() && l.binds().size() == 1
          && l.binds().get(0).binder().id().key().equals(gKey)
          && l.binds().get(0).rhs() instanceof Closure cl && cl.body() != null) {
        Set<String> formals = new HashSet<>();
        for (Binder f : cl.args()) {
          formals.add(f.id().key());
        }
        Set<String> refs = new HashSet<>();
        collectFree(cl.body(), formals, refs);
        List<Ident> newFree = new ArrayList<>(cl.free());
        addInvFree(newFree, invLets, refs);
        Closure newCl = newFree.size() == cl.free().size() ? cl
            : new Closure(cl.update(), cl.ccs(), List.copyOf(newFree), cl.args(), cl.body(),
                cl.typeReps(), cl.deadEnd());
        Expr outBody = body;
        Bind nb = newCl == cl && outBody == l.body() ? l.binds().get(0)
            : new Bind(l.binds().get(0).binder(), newCl);
        return nb == l.binds().get(0) && outBody == l.body() ? l
            : new LetE(l.noEscape(), l.rec(), List.of(nb), outBody);
      }
      return body == l.body() ? l : new LetE(l.noEscape(), l.rec(), l.binds(), body);
    }
    if (e instanceof TickE t) {
      Expr body = addInvCaptures(t.body(), invLets, gKey);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Float a directly nested plain {@code let} into a sibling single-bind
   * nest under its plain parent. Transparent profiling ticks around the
   * inner group peel off and re-wrap the floated nest. See Note [Loop
   * body normalize]: join-point, recursive, mixed-marker,
   * key-colliding, and scope-dependent nests keep their shape, as do
   * groups that are not already single binds (Reader V6.5).
   */
  private static Expr flattenLet(OptCtx ctx, LetE outer) {
    List<String> ticks = null;
    Expr innerBody = outer.body();
    while (innerBody instanceof TickE t) {
      if (ticks == null) {
        ticks = new ArrayList<>();
      }
      ticks.add(t.tick());
      innerBody = t.body();
    }
    if (!(innerBody instanceof LetE inner)) {
      return outer;
    }
    ctx.recordMatch(NAME, LET_FLATTEN);
    if (outer.rec() || inner.rec() || outer.noEscape() || inner.noEscape()) {
      return outer;
    }
    // Single-bind fast gate first (the wire format allows exactly one bind
    // per non-recursive let): two single keys compare directly with no set
    // allocation on the common path. Anything else keeps its nest.
    if (outer.binds().size() != 1 || inner.binds().size() != 1) {
      return outer;
    }
    String outerKey = outer.binds().get(0).binder().id().key();
    String innerKey = inner.binds().get(0).binder().id().key();
    if (outerKey.equals(innerKey)) {
      return outer;
    }
    // See Note [Loop body normalize]: merged non-recursive siblings are
    // invisible to one another, so an inner right-hand side that reads
    // an outer binder keeps its nest.
    Set<String> scope = new HashSet<>();
    Set<String> innerRefs = new HashSet<>();
    for (Bind b : inner.binds()) {
      collectFreeRhs(b.rhs(), scope, innerRefs);
    }
    for (String key : innerRefs) {
      if (outerKey.equals(key)) {
        return outer;
      }
    }
    // See Note [Loop body normalize]: stored capture lists can
    // over-approximate a dropped use, and JstgVerify trusts them, so an
    // inner stored free naming an outer binder also keeps its nest even
    // when no recomputed read mentions it.
    Set<String> storedRefs = new HashSet<>();
    for (Bind b : inner.binds()) {
      collectStoredFree(b.rhs(), storedRefs);
    }
    for (String key : storedRefs) {
      if (outerKey.equals(key)) {
        return outer;
      }
    }
    // Both groups already carry exactly one bind each (checked above), so
    // the merged group is emitted as nested single-bind lets rather than
    // one multi-bind group (see Note [Loop body normalize]: Reader V6.5).
    ctx.recordRewrite(NAME, LET_FLATTEN);
    Expr out = new LetE(inner.noEscape(), false, inner.binds(), inner.body());
    out = new LetE(outer.noEscape(), false, outer.binds(), out);
    return coldWrapTicks(ticks, out);
  }

  /**
   * Re-wrap a floated body in its peeled tick prefix (outermost tick
   * first). The prefix list is null when the scrutinee had no ticks, so
   * the common path allocates nothing. Outlined cold so both float rules
   * stay under the C2 inline budget.
   */
  private static Expr coldWrapTicks(List<String> ticks, Expr out) {
    if (ticks == null) {
      return out;
    }
    for (int i = ticks.size() - 1; i >= 0; i--) {
      out = new TickE(ticks.get(i), out);
    }
    return out;
  }

  /**
   * Float a {@code case} inside a directly nested plain {@code let} body.
   * Transparent profiling ticks around the {@code let} scrutinee move
   * with it and re-wrap the moved scrutinee. See Note [Loop body
   * normalize]: any collision between the moved bindings and the names
   * the case binds or reads keeps the shape.
   */
  private static Expr floatCaseOfLet(OptCtx ctx, CaseE c) {
    List<String> ticks = null;
    Expr scrutBody = c.scrut();
    while (scrutBody instanceof TickE t) {
      if (ticks == null) {
        ticks = new ArrayList<>();
      }
      ticks.add(t.tick());
      scrutBody = t.body();
    }
    if (!(scrutBody instanceof LetE l)) {
      return c;
    }
    ctx.recordMatch(NAME, CASE_OF_LET);
    if (l.rec() || l.noEscape()) {
      return c;
    }
    // Single-bind fast path: one let key compares directly against the
    // case binder, every alternative binder, and the alternative reads,
    // with no set allocation for the key side. Multi-bind groups take
    // the set path below; anything else keeps its shape.
    if (l.binds().size() == 1) {
      return floatCaseOfSingleLet(ctx, c, l, ticks,
          l.binds().get(0).binder().id().key());
    }
    // Pre-sized from the group/arm counts; the case-binder key is hoisted
    // out of the per-alt loop (see Note [B3 Opt Pass Throughput]).
    Set<String> letKeys = new HashSet<>((l.binds().size() * 2) + 1);
    for (Bind b : l.binds()) {
      if (!letKeys.add(b.binder().id().key())) {
        return c;
      }
    }
    String caseKey = c.binder().id().key();
    if (letKeys.contains(caseKey)) {
      return c;
    }
    Set<String> altBinderKeys = new HashSet<>((c.alts().size() * 2) + 1);
    for (Alt a : c.alts()) {
      for (Binder b : a.binders()) {
        altBinderKeys.add(b.id().key());
      }
    }
    for (String key : letKeys) {
      if (altBinderKeys.contains(key)) {
        return c;
      }
    }
    Set<String> outerRefs = new HashSet<>();
    for (Alt a : c.alts()) {
      Set<String> bound = new HashSet<>(4 + a.binders().size());
      bound.add(caseKey);
      for (Binder b : a.binders()) {
        bound.add(b.id().key());
      }
      collectFree(a.rhs(), bound, outerRefs);
    }
    for (String key : outerRefs) {
      if (letKeys.contains(key)) {
        return c;
      }
    }
    ctx.recordRewrite(NAME, CASE_OF_LET);
    CaseE moved = new CaseE(coldWrapTicks(ticks, l.body()), c.binder(), c.altType(), c.alts());
    return new LetE(l.noEscape(), false, l.binds(), moved);
  }

  /**
   * Single-bind {@code case}-of-let float: the one let key must collide
   * with nothing the case binds or reads (see Note [Loop body normalize]).
   */
  private static Expr floatCaseOfSingleLet(OptCtx ctx, CaseE c, LetE l,
      List<String> ticks, String letKey) {
    // Hoisted out of the per-alt walk below (see Note [B3 Opt Pass
    // Throughput]).
    String caseKey = c.binder().id().key();
    if (letKey.equals(caseKey)) {
      return c;
    }
    for (Alt a : c.alts()) {
      for (Binder b : a.binders()) {
        if (letKey.equals(b.id().key())) {
          return c;
        }
      }
    }
    Set<String> outerRefs = new HashSet<>();
    for (Alt a : c.alts()) {
      Set<String> bound = new HashSet<>(4 + a.binders().size());
      bound.add(caseKey);
      for (Binder b : a.binders()) {
        bound.add(b.id().key());
      }
      collectFree(a.rhs(), bound, outerRefs);
    }
    if (outerRefs.contains(letKey)) {
      return c;
    }
    ctx.recordRewrite(NAME, CASE_OF_LET);
    CaseE moved = new CaseE(coldWrapTicks(ticks, l.body()), c.binder(), c.altType(), c.alts());
    return new LetE(l.noEscape(), false, l.binds(), moved);
  }

  /** Collect keys referenced by {@code e} outside {@code bound}. */
  private static void collectFree(Expr e, Set<String> bound, Set<String> out) {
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
    } else if (e instanceof LitE) {
      // No references.
    } else if (e instanceof CaseE c) {
      collectFree(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        collectFree(a.rhs(), alt, out);
      }
    } else if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        collectFreeRhs(b.rhs(), rhsScope, out);
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      collectFree(l.body(), bodyScope, out);
    } else if (e instanceof TickE t) {
      collectFree(t.body(), bound, out);
    }
  }

  /**
   * Collect every stored capture-list key in a right-hand side subtree.
   * Stored lists can name binders nothing references anymore; merging
   * must fail closed on those exactly like on recomputed reads because
   * {@code JstgVerify} trusts them. Package-visible: arm-deleting
   * rewrites in sibling optimizer passes share this walker so every
   * orphan check sees the same capture lists.
   */
  static void collectStoredFree(Rhs rhs, Set<String> out) {
    if (rhs instanceof Closure c) {
      for (Ident id : c.free()) {
        if (id != null && id.key() != null) {
          out.add(id.key());
        }
      }
      if (c.body() != null) {
        collectStoredFreeExpr(c.body(), out);
      }
    }
  }

  static void collectStoredFreeExpr(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      collectStoredFreeExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectStoredFreeExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        collectStoredFree(b.rhs(), out);
      }
      collectStoredFreeExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectStoredFreeExpr(t.body(), out);
    }
  }

  /**
   * Collect every binder key bound anywhere in an expression subtree:
   * case binders, alternative binders, let binders, and closure formals.
   * Package-visible: shared with the arm-deleting rewrites in sibling
   * optimizer passes. See Note [Loop body normalize]: stored capture
   * lists can over-approximate, so a rewrite that deletes binders must
   * fail closed when a surviving stored free names a deleted key.
   */
  static void collectBinderKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      if (c.binder() != null) {
        out.add(c.binder().id().key());
      }
      collectBinderKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectBinderKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        collectBinderKeysRhs(b.rhs(), out);
      }
      collectBinderKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectBinderKeys(t.body(), out);
    }
  }

  /** Collect binder keys bound inside one right-hand side. */
  static void collectBinderKeysRhs(Rhs rhs, Set<String> out) {
    if (rhs instanceof Closure c) {
      for (Binder a : c.args()) {
        out.add(a.id().key());
      }
      if (c.body() != null) {
        collectBinderKeys(c.body(), out);
      }
    }
  }

  /**
   * True when replacing {@code original} with {@code surviving} would
   * orphan a stored capture: a nested closure in the surviving tree
   * names a binder key bound in the original tree but no longer bound
   * in the surviving tree. The backend scope check requires every
   * stored free to resolve, so arm-deleting rewrites (dropped case
   * arms, eliminated dispatches) must fail closed here. Conservative:
   * a key rebound outside the rewritten subtree still counts as lost,
   * which only skips the rewrite, never miscompiles.
   */
  static boolean orphansStoredFree(Expr original, Expr surviving) {
    Set<String> before = new HashSet<>();
    collectBinderKeys(original, before);
    Set<String> after = new HashSet<>();
    collectBinderKeys(surviving, after);
    before.removeAll(after);
    if (before.isEmpty()) {
      return false;
    }
    Set<String> live = new HashSet<>();
    collectStoredFreeExpr(surviving, live);
    live.retainAll(before);
    return !live.isEmpty();
  }

  private static void collectFreeRhs(Rhs rhs, Set<String> bound, Set<String> out) {
    if (rhs instanceof Closure c) {
      Set<String> inner = new HashSet<>(bound);
      for (Binder a : c.args()) {
        inner.add(a.id().key());
      }
      if (c.body() != null) {
        collectFree(c.body(), inner, out);
      }
    } else if (rhs instanceof ConRhs c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
    }
  }
}
