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
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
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
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General tail-loop dispatch floating ({@code "tail-loop"}).
 *
 * <p>Floats a directly nested {@code case} scrutinee out of an enclosing
 * {@code case}: {@code case (case s of { p_i -> e_i }) of { q_j -> b_j }}
 * becomes {@code case s of { p_i -> case e_i of { q_j -> b_j } }}. The
 * inner scrutinee is still evaluated exactly once, each arm body is still
 * evaluated exactly when its arm is taken, and the outer dispatch still
 * scrutinizes the same value, so forcing, values, and order are unchanged
 * while a loop body with layered dispatch collapses into a single
 * dispatch with direct tail positions. When a floated arm carries a
 * manifest literal under a {@code prim} outer dispatch, the moved case
 * settles immediately to its taken arm instead of duplicating a dispatch
 * on a known value. No workload, module, symbol, literal, or constant is
 * recognized anywhere: the rules are keyed only on expression shapes,
 * the copy budget, and node budgets. See Note [Tail loop].
 *
 * <p>Note [Tail loop]
 * ~~~~~~~~~~~~~~~~~~~
 * The float duplicates the outer case once per inner arm, so the copy
 * count (inner arms times outer arms, at most {@link #MAX_COPIES}) is
 * budgeted, and the duplicated part of the outer case (the case node and
 * its alternative subtrees, excluding the shared inner scrutinee, which
 * is evaluated exactly once and never copied) is capped at {@link
 * #MAX_OUTER_NODES} nodes; larger nests keep their shape (fail closed)
 * rather than risk code growth. The copy budget matches the one {@code
 * ConstructorSpecializePass} uses for its own case float, so prim-typed
 * towers (which that pass never examines) settle under the same growth
 * discipline as boxed ones. The duplicated outer dispatch moves under
 * the inner alternative binders, so the float is refused whenever any
 * key the outer case binds or reads (its case binder plus every free key
 * of its alternative right-hand sides) collides with an inner
 * alternative binder key: the moved dispatch must resolve every name
 * exactly as before (fail closed on any capture). No binder is minted
 * and no binding crosses a scope, so
 * capture lists need no repair. Each site floats at most once per
 * traversal, so one application cannot loop or compound growth.
 * Transparent tick and plain (non-recursive, non-join-point) {@code let}
 * wrappers between the two cases peel for the float and re-wrap the
 * floated dispatch in their original order, so a layered loop body with
 * accumulator thunks between its dispatches still collapses: the wrappers
 * evaluate and allocate exactly once, before the inner scrutinee, in
 * both shapes. A wrapper {@code let} binder colliding with the inner
 * case binder, an inner alternative binder, the outer case binder, an
 * outer alternative binder, or a name the outer alternatives read keeps
 * the nest (fail closed on any capture). The same peel applies inside
 * each inner arm (see Note [Arm wrapper float]).
 *
 * <p>Every floated arm must keep a well-typed moved dispatch: the moved
 * case re-scrutinizes the arm's value with the outer binder, so the
 * value's representations must match the binder's. A nested-case arm
 * reassociates the same dispatch class the backend already compiles; a
 * primop arm proves its result representations on the node; a manifest
 * literal arm proves them by kind under a {@code prim} outer; a
 * constructor arm settles away under a non-{@code prim} outer. Any other
 * arm shape — notably a variable of unverifiable representations (a
 * lifted thunk under a {@code prim}/unboxed outer binds the reference
 * with an unboxed store, refused at emission as {@code Operand stack
 * underflow}), a constructor under a {@code prim} outer, a literal
 * under a non-{@code prim} outer, or a primop/let/tick/application of
 * unknown or mismatching representations — fails the whole float
 * closed. The check is purely structural (no benchmark, module, symbol,
 * or literal recognition); un-floated nests keep their exact semantics,
 * only less collapsed.
 *
 * <p>Settling a floated literal arm selects the taken arm exactly as
 * the {@code prim} case-over-literal fold does (first matching {@code
 * lit} arm, else the {@code default} arm; a stuck dispatch with neither
 * keeps the moved case). A taken arm that binds nothing and never
 * mentions the case binder replaces the moved case outright; otherwise
 * the manifest literal is substituted for the binder and the dispatch
 * disappears with it. The moved dispatch scrutinizes a manifest value,
 * so settling computes exactly the same value with one fewer dispatch
 * per evaluation. Only manifest-literal arms under a {@code prim} outer
 * settle; every other arm keeps the moved outer case unchanged. The
 * dual constructor settle resolves a floated arm carrying a manifest
 * constructor value under a non-{@code prim} outer the same way: the
 * first {@code data} arm for the same constructor key, else the {@code
 * default} arm, with the taken fields substituted for the arm binders
 * and the same bare-arm and single-arm fallbacks. A substituted arm
 * that still reads the moved case binder narrows to the single taken
 * arm instead (the binder disappears with the dispatch). Every
 * dropping settle path fails closed when a surviving nested closure's
 * stored capture list names a binder key the settle deletes (stored
 * lists can over-approximate a dropped use, and the backend scope check
 * requires every stored free to resolve), exactly like the merge gate
 * in Note [Loop body normalize].
 *
 * <p>Note [Arm wrapper float]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * An inner arm whose right-hand side is a tick or plain-let prefix over
 * a floatable core floats the same way: the prefix re-wraps the moved
 * dispatch (after any literal/constructor settle of the core), so a
 * scalar accumulator thunk in an arm (``let acc1 = acc +# x in acc1``)
 * forwards outside the moved dispatch under its own binder and the
 * back-edge carries the scalar lane. A bare core variable naming a
 * peeled let binder proves the moved representations exactly like the
 * bare prim-field arm in Note [Tail loop]. Recursive or join-point arm
 * lets never peel, and a peeled binder colliding with any key the moved
 * dispatch binds or reads fails the whole float closed.
 */
public final class TailLoopPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "tail-loop";

  /** Rule name for match/rewrite statistics. */
  public static final String CASE_OF_CASE = "case-of-case";

  /** Rule name for floated literal-arm settling statistics. */
  public static final String CASE_LIT_SETTLE = "case-of-case-lit";

  /** Rule name for floated constructor-arm settling statistics. */
  public static final String CASE_CON_SETTLE = "case-of-case-con";

  /**
   * Maximum outer-by-inner copies per float (code-growth budget). The
   * same bound {@code ConstructorSpecializePass} uses for its case float.
   */
  static final int MAX_COPIES = 8;

  /**
   * Maximum expression nodes in the duplicated part of the copied outer
   * case (growth budget): the case node plus its alternative subtrees,
   * excluding the shared inner scrutinee, which is never copied.
   */
  static final int MAX_OUTER_NODES = 128;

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
    // Lazy per-group lists (see Note [Lazy tail-loop rebuild]).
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
   * Note [Lazy tail-loop rebuild]
   * -----------------------------
   * Unchanged case and let nodes share their input alt/bind lists instead
   * of paying one {@code ArrayList} plus one defensive copy per visited
   * node: the copy is built only on the first changed child. The floated
   * literal/constructor settle paths share the outlined cold narrowing
   * ({@link #coldNarrowToTaken}) so the hot float matcher stays under the
   * C2 inline budget. All budgets and capture gates still fail closed on
   * exactly the same shapes.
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
      Expr floated = floatCaseOfCase(ctx, cur);
      return floated;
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
      if (!bindChanged && body == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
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
   * Float one directly nested case scrutinee out of its enclosing case.
   * Returns the input case when any Note [Tail loop] budget, capture, or
   * moved-scrutinee representation gate fails. Floated arms carrying a
   * manifest literal under a {@code prim} outer settle to their taken
   * arm (see Note [Tail loop]).
   */
  private static Expr floatCaseOfCase(OptCtx ctx, CaseE outer) {
    // See Note [Tail loop]: tick/plain-let wrappers between the cases peel
    // for the float and re-wrap the floated dispatch below.
    List<Expr> scrutWrappers = new ArrayList<>();
    Expr core = peelWrappers(outer.scrut(), scrutWrappers);
    if (!(core instanceof CaseE inner)) {
      return outer;
    }
    ctx.recordMatch(NAME, CASE_OF_CASE);
    if (inner.alts().isEmpty() || outer.alts().isEmpty()) {
      return outer;
    }
    if ((long) inner.alts().size() * (long) outer.alts().size() > MAX_COPIES) {
      return outer;
    }
    if (duplicatedNodes(outer) > MAX_OUTER_NODES) {
      return outer;
    }
    Set<String> innerBinderKeys = new HashSet<>();
    for (Alt a : inner.alts()) {
      for (Binder b : a.binders()) {
        innerBinderKeys.add(b.id().key());
      }
    }
    // See Note [Tail loop]: the moved dispatch must resolve every name
    // exactly as before.
    if (innerBinderKeys.contains(outer.binder().id().key())) {
      return outer;
    }
    Set<String> outerAltBinderKeys = new HashSet<>();
    Set<String> outerRefs = new HashSet<>();
    for (Alt a : outer.alts()) {
      Set<String> bound = new HashSet<>();
      bound.add(outer.binder().id().key());
      for (Binder b : a.binders()) {
        bound.add(b.id().key());
        outerAltBinderKeys.add(b.id().key());
      }
      collectFree(a.rhs(), bound, outerRefs);
    }
    for (String key : outerRefs) {
      if (innerBinderKeys.contains(key)) {
        return outer;
      }
    }
    // See Note [Tail loop] / Note [Arm wrapper float]: a peeled wrapper
    // binder must collide with nothing the moved dispatch binds or reads.
    Set<String> forbidden = new HashSet<>(innerBinderKeys);
    forbidden.add(outer.binder().id().key());
    forbidden.addAll(outerAltBinderKeys);
    forbidden.addAll(outerRefs);
    if (wrapperLetKeys(scrutWrappers, forbidden)) {
      return outer;
    }
    // See Note [Tail loop]: the moved dispatch re-scrutinizes each arm's
    // value with the outer binder, so every arm must prove its value
    // carries the binder's representations first.
    List<List<Expr>> armWrappers = new ArrayList<>(inner.alts().size());
    List<Expr> armCores = new ArrayList<>(inner.alts().size());
    for (Alt a : inner.alts()) {
      List<Expr> peel = new ArrayList<>();
      Expr armCore = peelWrappers(a.rhs(), peel);
      List<Binder> letBinders = new ArrayList<>();
      for (Expr w : peel) {
        if (w instanceof LetE l) {
          for (Bind b : l.binds()) {
            letBinders.add(b.binder());
          }
        }
      }
      if (wrapperLetKeys(peel, forbidden)
          || !floatableArmRhs(armCore, outer, a, letBinders)) {
        return outer;
      }
      armWrappers.add(peel);
      armCores.add(armCore);
    }
    List<Alt> floated = new ArrayList<>();
    for (int i = 0; i < inner.alts().size(); i++) {
      Alt a = inner.alts().get(i);
      CaseE moved = new CaseE(armCores.get(i), outer.binder(), outer.altType(), outer.alts());
      // Settle matching reads the arm's manifest core, not its prefix.
      Alt coreAlt = new Alt(a.c(), a.con(), a.lit(), a.binders(), armCores.get(i));
      Expr settled = settleLitArm(ctx, moved, coreAlt);
      if (settled == moved) {
        settled = settleConArm(ctx, moved, coreAlt);
      }
      settled = wrapPeeled(armWrappers.get(i), settled);
      floated.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), settled));
    }
    ctx.recordRewrite(NAME, CASE_OF_CASE);
    Expr result = new CaseE(inner.scrut(), inner.binder(), inner.altType(), List.copyOf(floated));
    return wrapPeeled(scrutWrappers, result);
  }

  /**
   * Peel tick and plain-let layers off {@code e}, appending each peeled
   * node (outermost first) to {@code out} and returning the core. See
   * Note [Tail loop] / Note [Arm wrapper float]: recursive or join-point
   * lets stop the peel, so their cores fail the caller's shape gates and
   * the whole float keeps its nest.
   */
  private static Expr peelWrappers(Expr e, List<Expr> out) {
    Expr cur = e;
    while (true) {
      if (cur instanceof TickE) {
        out.add(cur);
        cur = ((TickE) cur).body();
      } else if (cur instanceof LetE l && !l.rec() && !l.noEscape()) {
        out.add(cur);
        cur = l.body();
      } else {
        return cur;
      }
    }
  }

  /** Re-wrap {@code out} in peeled nodes, innermost wrapper first. */
  private static Expr wrapPeeled(List<Expr> peel, Expr out) {
    Expr result = out;
    for (int i = peel.size() - 1; i >= 0; i--) {
      Expr w = peel.get(i);
      if (w instanceof TickE t) {
        result = new TickE(t.tick(), result);
      } else if (w instanceof LetE l) {
        result = new LetE(l.noEscape(), l.rec(), l.binds(), result);
      }
    }
    return result;
  }

  /** True when any peeled let binder key is in {@code forbidden}. */
  private static boolean wrapperLetKeys(List<Expr> peel, Set<String> forbidden) {
    for (Expr w : peel) {
      if (w instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (forbidden.contains(b.binder().id().key())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  /**
   * True when floating the outer dispatch under an arm returning {@code
   * rhs} keeps a well-typed moved dispatch. See Note [Tail loop]: the
   * moved case re-scrutinizes the arm's value with the outer binder. A
   * nested case reassociates the same dispatch class; a primop proves
   * its result representations on the node; a manifest literal proves
   * them by kind under a {@code prim} outer; a constructor floats
   * under a {@code prim} outer only as a proven unboxed-tuple
   * construction (see Note [Prim tuple-constructor tail]) and under
   * any other outer for the settle path; a bare variable
   * naming this alt's own INT#/WORD# field (or a peeled arm-let binder,
   * see Note [Arm wrapper float]) under a {@code prim} outer is
   * the same proof by binder (see Note [Bare prim-field tail]).
   * Anything else —
   * variables and applications of unverifiable representations, lets,
   * ticks, primops or literals of unknown or mismatching
   * representations — fails the whole float closed.
   */
  private static boolean floatableArmRhs(Expr rhs, CaseE outer, Alt innerArm,
      List<Binder> letBinders) {
    if (rhs instanceof CaseE) {
      return true;
    }
    List<Rep> binderReps = outer.binder().reps();
    // Note [Bare prim-field tail]: a bare variable arm naming this inner
    // alt's own field binder floats exactly like a primop arm when the
    // outer binder reps are all non-reference lanes and equal the
    // field's reps exactly (single INT#/WORD# lane, or the whole
    // multi-lane unboxed-tuple field): the field reps are known on the
    // alt, the moved dispatch scrutinizes the same already-evaluated
    // scalar lanes, and the capture gates above keep it resolving to
    // that field. This collapses the box/unbox tower a primitive tail
    // accumulator leaves behind (`case box of { I# x -> case x of ... }`)
    // so the back-edge carries the scalar lanes, never a re-boxed
    // I#/W#. A variable that is not this alt's field of exactly those
    // reps (an outer thunk of unverifiable reps) still refuses below.
    if (rhs instanceof App app && app.args().isEmpty()
        && outer.altType() != null && "prim".equals(outer.altType().t())
        && isUnboxedLanes(binderReps)) {
      for (Binder b : innerArm.binders()) {
        if (b.id().key().equals(app.fun().key()) && b.reps().equals(binderReps)) {
          return true;
        }
      }
      // Note [Arm wrapper float]: a bare core variable naming a peeled
      // arm-let binder of the same representations is the scalar
      // accumulator forwarded outside the moved dispatch.
      for (Binder b : letBinders) {
        if (b.id().key().equals(app.fun().key()) && b.reps().equals(binderReps)) {
          return true;
        }
      }
      return false;
    }
    if (rhs instanceof OpE op) {
      if (op.resultReps() != null) {
        return op.resultReps().equals(binderReps);
      }
      // Note [Strided step tail]: a primop arm with no result reps still
      // proves its lane when it is a positive constant-stride step over
      // this alt's own scalar field (or a peeled arm-let binder of the
      // same lane): `+# x S` / `plusWord# x S` with S in [2, 16] under a
      // prim INT/WORD outer of the same lane. The moved dispatch then
      // scrutinizes the stepped scalar directly, so the back-edge
      // carries the scalar slot with no re-boxing. A zero/negative or
      // oversized stride, a non-field operand, or an explicit reps
      // mismatch above fails the whole float closed.
      return isStridedStepArm(op, outer, innerArm, letBinders, binderReps);
    }
    if (rhs instanceof LitE lit) {
      List<Rep> litReps = literalReps(lit.lit());
      return litReps != null && litReps.equals(binderReps)
          && outer.altType() != null && "prim".equals(outer.altType().t());
    }
    if (rhs instanceof ConE con) {
      if (outer.altType() == null) {
        return false;
      }
      if (!"prim".equals(outer.altType().t())) {
        return true;
      }
      // Note [Prim tuple-constructor tail]: a manifest unboxed-tuple
      // construction under a prim outer floats when its flattened
      // arg reps equal the binder reps lane-for-lane and every field
      // is this alt's own scalar field (or a peeled arm-let binder of
      // the same lane) or a literal of that lane: the moved dispatch
      // then scrutinizes the manifest tuple of already-evaluated
      // scalars, so the back-edge carries the unboxed lanes with no
      // heap tuple. Unknown arg reps (empty list over non-empty args)
      // and any other field shape fail closed.
      return isPrimTupleConArm(con, binderReps, innerArm, letBinders);
    }
    return false;
  }

  /**
   * True when every lane of {@code reps} is a non-reference lane (the
   * prim-outer proof shape; an empty list proves nothing).
   */
  private static boolean isUnboxedLanes(List<Rep> reps) {
    if (reps == null || reps.isEmpty()) {
      return false;
    }
    for (Rep r : reps) {
      if (r == null || r.isRef()) {
        return false;
      }
    }
    return true;
  }

  /**
   * See Note [Prim tuple-constructor tail]: true when {@code con}'s
   * flattened arg reps equal {@code binderReps} and each field is this
   * alt's own binder (or a peeled arm-let binder) of exactly the
   * field's reps, or a manifest literal of exactly those reps.
   */
  private static boolean isPrimTupleConArm(ConE con, List<Rep> binderReps, Alt innerArm,
      List<Binder> letBinders) {
    if (con.args() == null || con.argReps() == null
        || con.argReps().size() != con.args().size() || !isUnboxedLanes(binderReps)) {
      return false;
    }
    List<Rep> flat = new ArrayList<>();
    for (List<Rep> field : con.argReps()) {
      if (field == null || field.isEmpty()) {
        return false;
      }
      flat.addAll(field);
    }
    if (!flat.equals(binderReps)) {
      return false;
    }
    for (int i = 0; i < con.args().size(); i++) {
      Arg arg = con.args().get(i);
      List<Rep> fieldReps = con.argReps().get(i);
      if (arg instanceof VarArg v) {
        boolean ok = false;
        for (Binder b : innerArm.binders()) {
          if (b.id().key().equals(v.id().key()) && b.reps().equals(fieldReps)) {
            ok = true;
            break;
          }
        }
        if (!ok) {
          for (Binder b : letBinders) {
            if (b.id().key().equals(v.id().key()) && b.reps().equals(fieldReps)) {
              ok = true;
              break;
            }
          }
        }
        if (!ok) {
          return false;
        }
      } else if (arg instanceof LitArg l) {
        List<Rep> litReps = literalReps(l.lit());
        if (litReps == null || !litReps.equals(fieldReps)) {
          return false;
        }
      } else {
        return false;
      }
    }
    return true;
  }

  /**
   * See Note [Strided step tail]: true for a null-reps {@code +#} /
   * {@code plusWord#} arm stepping this alt's own scalar field (or a
   * peeled arm-let binder) by a literal stride in {@code [2, 16]} under
   * a prim outer binder of the same single INT/WORD lane. Either operand
   * order; every other shape fails closed.
   */
  private static boolean isStridedStepArm(OpE op, CaseE outer, Alt innerArm,
      List<Binder> letBinders, List<Rep> binderReps) {
    if (outer.altType() == null || !"prim".equals(outer.altType().t())
        || binderReps == null || binderReps.size() != 1) {
      return false;
    }
    Rep lane = binderReps.get(0);
    boolean intLane = lane.equals(Rep.INT);
    if (!intLane && !lane.equals(Rep.WORD)) {
      return false;
    }
    String wantOp = intLane ? "+#" : "plusWord#";
    if (op.args() == null || op.args().size() != 2 || op.op() == null
        || !wantOp.equals(op.op().name())) {
      return false;
    }
    Arg a0 = op.args().get(0);
    Arg a1 = op.args().get(1);
    Arg varSide = a0 instanceof VarArg ? a0 : a1;
    Arg litSide = varSide == a0 ? a1 : a0;
    if (!(varSide instanceof VarArg v) || !(litSide instanceof LitArg l)
        || l.lit() == null || !"number".equals(l.lit().kind())
        || l.lit().value() == null) {
      return false;
    }
    String litType = l.lit().type();
    boolean typeOk = intLane
        ? "int".equals(litType)
        : "word".equals(litType) || "word64".equals(litType);
    if (!typeOk) {
      return false;
    }
    long stride;
    try {
      stride = Long.parseLong(l.lit().value());
    } catch (NumberFormatException e) {
      return false;
    }
    if (stride < 2 || stride > 16) {
      return false;
    }
    String key = v.id().key();
    for (Binder b : innerArm.binders()) {
      if (b.id().key().equals(key) && b.reps().equals(binderReps)) {
        return true;
      }
    }
    for (Binder b : letBinders) {
      if (b.id().key().equals(key) && b.reps().equals(binderReps)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Representation list of a manifest literal by kind, mirroring the
   * admission number-literal mapping; null when the kind is unknown, so
   * the float fails closed rather than guessing.
   */
  private static List<Rep> literalReps(Lit lit) {
    if (lit == null || lit.kind() == null) {
      return null;
    }
    return switch (lit.kind()) {
      case "number" -> switch (lit.type()) {
        case "int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32",
            "word64" ->
            List.of(Rep.scalarNamed(lit.type()));
        default -> null;
      };
      case "char" -> List.of(Rep.WORD);
      case "float" -> List.of(Rep.FLOAT);
      case "double" -> List.of(Rep.DOUBLE);
      case "string", "null-addr", "label" -> List.of(Rep.ADDR);
      default -> null;
    };
  }

  /**
   * Settle one floated arm whose right-hand side is a manifest literal.
   * See Note [Tail loop]: the taken arm is selected exactly as in the
   * {@code prim} case-over-literal fold (first matching {@code lit} arm,
   * else the {@code default} arm; a stuck dispatch with neither keeps
   * the moved case). A taken arm that binds nothing and never mentions
   * the case binder replaces the moved case outright; otherwise the
   * manifest literal is substituted for the binder via {@link
   * Substitution} (a literal duplicates no work and raises no effect,
   * and capture lists are repaired, exactly as in the const-fold use)
   * and the dispatch disappears. A substitution refusal keeps the moved
   * single taken arm, mirroring the fold. Only manifest-literal arms
   * under a {@code prim} outer settle; anything else keeps the moved
   * outer case unchanged. Every dropping path additionally fails closed
   * when a surviving nested closure's stored capture list names a
   * binder key the settle deletes (see {@link
   * LoopBodyNormalizePass#orphansStoredFree}).
   */
  private static Expr settleLitArm(OptCtx ctx, CaseE moved, Alt innerArm) {
    if (!(innerArm.rhs() instanceof LitE lit)
        || moved.altType() == null
        || !"prim".equals(moved.altType().t())) {
      return moved;
    }
    ctx.recordMatch(NAME, CASE_LIT_SETTLE);
    Alt hit = null;
    Alt def = null;
    for (Alt a : moved.alts()) {
      if ("lit".equals(a.c()) && a.lit() != null && a.lit().equals(lit.lit())) {
        if (hit == null) {
          hit = a;
        }
      } else if ("default".equals(a.c())) {
        if (def == null) {
          def = a;
        }
      }
    }
    Alt taken = hit != null ? hit : def;
    if (taken == null) {
      return moved;
    }
    String binderKey = moved.binder().id().key();
    if (taken.binders().isEmpty() && !mentions(taken.rhs(), binderKey)) {
      if (LoopBodyNormalizePass.orphansStoredFree(moved, taken.rhs())) {
        return moved;
      }
      ctx.recordRewrite(NAME, CASE_LIT_SETTLE);
      return taken.rhs();
    }
    if (taken.binders().isEmpty()) {
      Expr sub = Substitution.apply(Map.of(binderKey, new LitArg(lit.lit())), taken.rhs());
      if (sub != null) {
        if (LoopBodyNormalizePass.orphansStoredFree(moved, sub)) {
          return moved;
        }
        ctx.recordRewrite(NAME, CASE_LIT_SETTLE);
        return sub;
      }
    }
    return coldNarrowToTaken(ctx, moved, taken, CASE_LIT_SETTLE);
  }

  /**
   * Settle one floated arm whose right-hand side is a manifest
   * constructor value. See Note [Tail loop]: the taken arm is selected
   * exactly as in the constructor case fold (first matching {@code
   * data} arm by constructor key, else the {@code default} arm; a stuck
   * dispatch with neither keeps the moved case). A taken arm that binds
   * nothing and never mentions the case binder replaces the moved case
   * outright; otherwise the taken fields substitute for the arm binders
   * (arguments duplicate no work, and capture is refused by {@link
   * Substitution}) and the dispatch disappears. A substitution refusal
   * keeps the moved single taken arm, mirroring the fold. Only
   * manifest-constructor arms settle (non-{@code prim} outers, plus
   * proven unboxed-tuple constructions under a {@code prim} outer);
   * anything else keeps the moved outer case unchanged. Every dropping
   * path additionally fails closed on an orphaned stored free, exactly
   * like the literal settle.
   */
  private static Expr settleConArm(OptCtx ctx, CaseE moved, Alt innerArm) {
    // See Note [Prim tuple-constructor tail]: a prim outer reaches
    // here only for a proven unboxed-tuple construction (the floatable
    // gate above), whose manifest fields settle exactly like the
    // non-prim constructor fields below.
    if (!(innerArm.rhs() instanceof ConE con) || moved.altType() == null) {
      return moved;
    }
    ctx.recordMatch(NAME, CASE_CON_SETTLE);
    Alt hit = null;
    Alt def = null;
    for (Alt a : moved.alts()) {
      if ("data".equals(a.c()) && a.con() != null
          && a.con().key().equals(con.con().key())) {
        if (hit == null) {
          hit = a;
        }
      } else if ("default".equals(a.c())) {
        if (def == null) {
          def = a;
        }
      }
    }
    Alt taken = hit != null ? hit : def;
    if (taken == null) {
      return moved;
    }
    String binderKey = moved.binder().id().key();
    if (taken.binders().isEmpty() && !mentions(taken.rhs(), binderKey)) {
      if (LoopBodyNormalizePass.orphansStoredFree(moved, taken.rhs())) {
        return moved;
      }
      ctx.recordRewrite(NAME, CASE_CON_SETTLE);
      return taken.rhs();
    }
    if (taken == hit && !taken.binders().isEmpty()) {
      Expr sub = substConArgs(con, taken);
      // The moved dispatch (and its binder) disappears with the settle:
      // a substituted arm that still reads the binder would dangle, so
      // that shape narrows to the single taken arm instead, keeping the
      // binder. See Note [Tail loop].
      if (sub != null && !mentions(sub, binderKey)) {
        if (LoopBodyNormalizePass.orphansStoredFree(moved, sub)) {
          return moved;
        }
        ctx.recordRewrite(NAME, CASE_CON_SETTLE);
        return sub;
      }
    }
    return coldNarrowToTaken(ctx, moved, taken, CASE_CON_SETTLE);
  }

  /**
   * Outlined cold narrowing for a settled floated arm: a taken arm that is
   * already the whole dispatch keeps the moved case, otherwise the dispatch
   * narrows to the single taken arm unless that would orphan a stored free
   * (see Note [Tail loop]). Shared by both settle paths so the hot float
   * matcher stays under the C2 inline budget.
   */
  private static Expr coldNarrowToTaken(OptCtx ctx, CaseE moved, Alt taken, String rule) {
    if (moved.alts().size() == 1 && moved.alts().get(0) == taken) {
      return moved;
    }
    CaseE single =
        new CaseE(moved.scrut(), moved.binder(), moved.altType(), List.of(taken));
    if (LoopBodyNormalizePass.orphansStoredFree(moved, single)) {
      return moved;
    }
    ctx.recordRewrite(NAME, rule);
    return single;
  }

  /**
   * Substitute a manifest constructor's fields for a taken {@code data}
   * arm's binders. Returns null when the arity disagrees (malformed) or
   * the substitution refuses capture, in which case the caller narrows
   * to the single taken arm instead. A {@code prim} outer settles the
   * same way for a proven unboxed-tuple construction (see Note
   * [Prim tuple-constructor tail]).
   */
  private static Expr substConArgs(ConE con, Alt taken) {
    if (taken.binders().size() != con.args().size()) {
      return null;
    }
    Map<String, Arg> sub = new HashMap<>();
    for (int i = 0; i < taken.binders().size(); i++) {
      sub.put(taken.binders().get(i).id().key(), con.args().get(i));
    }
    return Substitution.apply(sub, taken.rhs());
  }

  /** True when {@code e} references {@code key} outside shadowing binders. */
  private static boolean mentions(Expr e, String key) {
    Set<String> out = new HashSet<>();
    collectFree(e, Set.of(), out);
    return out.contains(key);
  }

  /**
   * Count the expression nodes the float duplicates: the outer case node
   * plus its alternative subtrees, excluding the shared inner scrutinee
   * subtree, which the floated case still evaluates exactly once.
   */
  private static int duplicatedNodes(CaseE outer) {
    int[] n = {0};
    n[0]++;
    for (Alt a : outer.alts()) {
      countInto(a.rhs(), n);
    }
    return n[0];
  }

  /** Count expression nodes (growth budget for the copied outer case). */
  private static int countNodes(Expr e) {
    int[] n = {0};
    countInto(e, n);
    return n[0];
  }

  private static void countInto(Expr e, int[] n) {
    if (e == null || n[0] > MAX_OUTER_NODES) {
      return;
    }
    n[0]++;
    if (e instanceof CaseE c) {
      countInto(c.scrut(), n);
      for (Alt a : c.alts()) {
        countInto(a.rhs(), n);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          countInto(cl.body(), n);
        } else {
          n[0]++;
        }
      }
      countInto(l.body(), n);
    } else if (e instanceof TickE t) {
      countInto(t.body(), n);
    }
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
