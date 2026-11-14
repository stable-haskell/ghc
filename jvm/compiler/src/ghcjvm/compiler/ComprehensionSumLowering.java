// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 21-5: strict accumulator list-comprehension {@code sum} fusion
 * (TODO line 140: {@code nqueens} / {@code cryptarithm1} search frontiers).
 *
 * <p>A pure JSTG-to-JSTG rewrite (no bytecode here): a local non-escaping
 * recursive list producer whose spine is consumed solely by a strict
 * {@code foldl' (+#)} accumulator loop in the same {@code let} scope fuses
 * into one direct unboxed {@code long} accumulator tail loop with zero
 * intermediate {@code (:)} / {@code I#} allocations.
 *
 * <p><b>Admitted V1 shape (all fail-closed).</b> One {@code let noEscape rec}
 * group with exactly two closures (either order):
 * <ul>
 *   <li>Producer {@code prod xs}: one {@code LIFTED} formal, {@code LIFTED}
 *   result, empty free list, body {@code case xs of [] -> []; (:) y ys ->
 *   arm} with exactly two {@code alg} data alternatives. The {@code (:)}
 *   arm threads only strict, spine-preserving holes: a tail skip
 *   ({@code prod ys} or a bare tail variable or {@code []}), a strict build
 *   ({@code case prod ys of t -> (:) h t}), and arbitrary guard/unboxing
 *   scaffolding ({@code case}/{@code let}-{@code I#}/{@code tick}) copied
 *   verbatim. The head {@code h} is either the pattern variable (filter
 *   shape) or a variable let-bound to {@code I# w} for a total word
 *   {@code w} (map shape, see below).</li>
 *   <li>Consumer {@code sum acc zs}: {@code (INT, LIFTED)} formals,
 *   {@code INT} result, empty free list, body {@code case zs of [] -> acc;
 *   (:) w ws -> case w of I# v -> case +# acc v of acc' -> sum acc' ws}
 *   with exactly two outer {@code alg} alternatives, a single {@code I#}
 *   element alternative, and an optional element-level default copied
 *   verbatim (filter shape only).</li>
 *   <li>Scope body: {@code case prod xs0 of l -> case sum 0 l of r -> r}
 *   (literal int {@code 0} accumulator seed), each bound value used exactly
 *   once.</li>
 * </ul>
 *
 * <p><b>What is refused.</b> Escaping groups ({@code noEscape == false}),
 * non-recursive groups, any other arity, non-empty free lists, nested
 * closures inside either body (lazy spines stay lazy), unknown constructors
 * (every {@code []} / {@code (:)} / {@code I#} key must resolve in the
 * constructor manifest with shape {@code []} / {@code [ref, ref]} /
 * {@code [INT]}), any other element form (this is the non-total-element
 * gate: partial, diverging, or otherwise unanalyzable element computations
 * never enter the unboxed loop), a mapped head whose word is not a literal
 * or a total-primop-derived word ({@code +# -# *# ==# /=# <# <=# ># >=#}),
 * any extra reference to the producer/consumer or their bound lists, and
 * any binder shadowing the rewrite's name supply.
 *
 * <p><b>Why the rewrite preserves semantics.</b> Every piece except the
 * spine holes and the accumulator update is copied verbatim with the same
 * bound values in the same order: guards, unboxings, and helper calls run
 * head-first in both the producer descent and the fused loop, and the
 * strict consumer already forced every element head-first, so effect order
 * (including exceptions) is unchanged. The fused loop binds the same
 * pattern variables to the same input-list objects (filter shape) or the
 * same total words (map shape, {@code v = unbox (I# w) = w} by
 * construction). Allocation behavior changes intentionally (zero
 * intermediate spine/element boxes); value behavior does not.
 * INV-STACK-001..005 hold because the output is ordinary JSTG: the fused
 * loop is a normal recursive closure lowered with full frame support, and
 * no virtual state crosses a safe point. INV-COMP-001..006 are untouched
 * (same frontend, same codegen, Haskell/C/JVM only).
 */
public final class ComprehensionSumLowering {
  private ComprehensionSumLowering() {}

  /**
   * Master switch, on by default: {@code -Dghcjvm.comprehensionSumFusion=false}
   * keeps producer and consumer separate (legacy spine allocation). Read
   * dynamically on every hook so harnesses can A/B both modes in one JVM.
   */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty("ghcjvm.comprehensionSumFusion", "true"));
  }

  /** Per-hook rewrite counters (drained by tests via {@link #drainStats}). */
  public record Stats(long fusedLoops) {
    static Stats zero() {
      return new Stats(0);
    }
  }

  private static final Object STATS_LOCK = new Object();
  private static Stats accumulated = Stats.zero();
  private static String lastRefusal = "";

  /** Atomically take and reset the accumulated rewrite counters. */
  public static Stats drainStats() {
    synchronized (STATS_LOCK) {
      Stats out = accumulated;
      accumulated = Stats.zero();
      return out;
    }
  }

  /**
   * Atomically take and clear the most recent refusal reason (empty when
   * the last hook call fused). Lets tests pin exact fail-closed reasons.
   */
  public static String drainRefusal() {
    synchronized (STATS_LOCK) {
      String out = lastRefusal;
      lastRefusal = "";
      return out;
    }
  }

  private static void addStats(long fusedLoops) {
    synchronized (STATS_LOCK) {
      accumulated = new Stats(accumulated.fusedLoops() + fusedLoops);
    }
  }

  private static void noteRefusal(String why) {
    synchronized (STATS_LOCK) {
      lastRefusal = why;
    }
  }

  /** Fail-closed bailout: any refusal returns the input unchanged. */
  private static final class Bail extends RuntimeException {
    private static final long serialVersionUID = 1L;

    Bail(String message) {
      super(message);
    }
  }

  /**
   * The single {@code Codegen} hook: total JSTG-to-JSTG fusion of one
   * {@code let} group. Returns the input unchanged when disabled, on any
   * refusal, or on any internal inconsistency (never throws).
   */
  public static LetE rewriteLet(
      LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    if (!isEnabled()) {
      return let;
    }
    try {
      LetE out = fuse(let, ctors, avoid);
      if (out != null) {
        addStats(1);
        return out;
      }
      return let;
    } catch (Bail b) {
      noteRefusal(b.getMessage());
      return let;
    } catch (RuntimeException e) {
      noteRefusal("internal: " + e);
      return let;
    }
  }

  /** Total INT primops admitted for mapped element words and their guards. */
  private static final Set<String> TOTAL_INT_PRIMOPS = Set.of(
      "+#", "-#", "*#", "==#", "/=#", "<#", "<=#", ">#", ">=#");

  /** One matched producer closure. */
  private record Prod(Ident prod, Binder xsFormal, String nilKey, String consKey,
      Binder caseBinder, AltType altType, Alt nilAlt, Alt consAlt, Expr consArm) {}

  /** One matched consumer closure. */
  private record Sum(Ident sum, Binder accFormal, Binder zsFormal, String nilKey, String consKey,
      String boxKey, Binder caseBinder, AltType altType, Binder elemBinder, AltType elemAltType,
      Binder fieldBinder, Expr defaultRhs, AltType accAltType, Binder accBinder,
      Binder wBinder, Binder wsBinder) {}

  private static Bail refuse(String why) {
    return new Bail(why);
  }

  // ------------------------------------------------------------ entry point

  private static LetE fuse(LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    if (!let.noEscape() || !let.rec() || let.binds().size() != 2) {
      throw refuse("not a 2-member noEscape rec group");
    }
    Bind b0 = let.binds().get(0);
    Bind b1 = let.binds().get(1);
    if (!(b0.rhs() instanceof Closure c0) || !(b1.rhs() instanceof Closure c1)) {
      throw refuse("members are not closures");
    }
    Prod prod = null;
    Sum sum = null;
    Closure prodCl = null;
    Closure sumCl = null;
    if (isProducerShape(c0) && isConsumerShape(c1)) {
      prodCl = c0;
      sumCl = c1;
      prod = matchProducer(b0.binder().id(), c0, ctors);
      sum = matchConsumer(b1.binder().id(), c1, ctors);
    } else if (isProducerShape(c1) && isConsumerShape(c0)) {
      prodCl = c1;
      sumCl = c0;
      prod = matchProducer(b1.binder().id(), c1, ctors);
      sum = matchConsumer(b0.binder().id(), c0, ctors);
    } else {
      throw refuse("members are not a producer/consumer pair");
    }
    if (!prod.nilKey().equals(sum.nilKey()) || !prod.consKey().equals(sum.consKey())) {
      throw refuse("producer/consumer list constructors differ");
    }
    BodyMatch body = matchBody(let.body(), prod, sum);
    // Cross-shape occurrence gates: the producer's list formal must not
    // occur inside its own (:) arm (the outer scrutinee is replaced by the
    // fused formal), and the consumer's list formal must not occur inside
    // its element case.
    if (countVarUses(prod.consArm(), prod.xsFormal().id().key()) != 0
        || countFunUses(prod.consArm(), prod.xsFormal().id().key()) != 0) {
      throw refuse("producer arm reuses its list formal");
    }
    // The fused loop: fresh binders for the accumulator, the list, the
    // worker itself, and the spliced update temporaries.
    Set<String> taken = new LinkedHashSet<>(avoid);
    collectKeys(let, taken);
    String fusedBase = "csum";
    String accBase = "csa";
    String xsBase = "csx";
    String accNextBase = "csaN";
    String elemBase = "csw";
    String fusedName = freshName(fusedBase, taken);
    taken.add(fusedName);
    String accName = freshName(accBase, taken);
    taken.add(accName);
    String xsName = freshName(xsBase, taken);
    taken.add(xsName);
    String accNextName = freshName(accNextBase, taken);
    taken.add(accNextName);
    String elemName = freshName(elemBase, taken);
    taken.add(elemName);
    Ident fusedId = freshIdent(fusedName);
    Ident accId = freshIdent(accName);
    Ident xsId = freshIdent(xsName);
    Ident accNextId = freshIdent(accNextName);
    Ident elemId = freshIdent(elemName);
    Binder accFormal = new Binder(accId, List.of(Rep.INT), false);
    Binder xsFormal = new Binder(xsId, List.of(Rep.LIFTED), false);
    Ctx ctx = new Ctx(prod, sum, prodCl, sumCl, fusedId, accFormal, xsFormal,
        accNextId, elemId, ctors);
    Expr fusedArm = fuseArm(prod.consArm(), ctx, Set.of());
    Alt fusedNil = new Alt("data", identOf(ctors, prod.nilKey()), null, List.of(),
        new App(accId, List.of()));
    Alt fusedCons = new Alt("data", identOf(ctors, prod.consKey()), null,
        List.of(prodConsHead(ctx), prodConsTail(ctx)), fusedArm);
    Expr fusedBody = new CaseE(new App(xsId, List.of()), prod.caseBinder(), prod.altType(),
        List.of(fusedNil, fusedCons));
    Closure fusedCl = new Closure(sumCl.update(), sumCl.ccs(), List.of(),
        List.of(accFormal, xsFormal), fusedBody, List.of(Rep.INT), sumCl.deadEnd());
    Bind fusedBind = new Bind(new Binder(fusedId, List.of(Rep.INT), false), fusedCl);
    Expr fusedCall = new CaseE(
        new App(fusedId, List.of(body.initArg(), body.xsArg())), body.retBinder(), body.innerType(),
        List.of(new Alt("default", null, null, List.of(),
            new App(body.retBinder().id(), List.of()))));
    return new LetE(let.noEscape(), true, List.of(fusedBind), fusedCall);
  }

  /** Pre-match on arity/lanes only (cheap gate before the full descent). */
  private static boolean isProducerShape(Closure cl) {
    return cl.args().size() == 1
        && singleRep(cl.args().get(0)) != null
        && singleRep(cl.args().get(0)).equals(Rep.LIFTED)
        && singleResult(cl) != null
        && singleResult(cl).equals(Rep.LIFTED);
  }

  /** Pre-match on arity/lanes only (cheap gate before the full descent). */
  private static boolean isConsumerShape(Closure cl) {
    return cl.args().size() == 2
        && singleRep(cl.args().get(0)) != null
        && singleRep(cl.args().get(0)).equals(Rep.INT)
        && singleRep(cl.args().get(1)) != null
        && singleRep(cl.args().get(1)).equals(Rep.LIFTED)
        && singleResult(cl) != null
        && singleResult(cl).equals(Rep.INT);
  }

  private static Rep singleRep(Binder b) {
    if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
      return null;
    }
    return b.reps().get(0);
  }

  private static Rep singleResult(Closure cl) {
    if (cl.typeReps() == null) {
      return null;
    }
    List<Rep> out = new ArrayList<>();
    for (Rep r : cl.typeReps()) {
      if (!r.isVoid()) {
        out.add(r);
      }
    }
    return out.size() == 1 ? out.get(0) : null;
  }

  // ------------------------------------------------------ shape matching

  private static Prod matchProducer(Ident prodId, Closure cl, Map<String, Constructor> ctors) {
    if (!cl.free().isEmpty()) {
      throw refuse("producer captures free variables");
    }
    noNestedClosures(cl.body());
    if (!(cl.body() instanceof CaseE c)) {
      throw refuse("producer body is not a case");
    }
    if (!"alg".equals(c.altType() == null ? null : c.altType().t())) {
      throw refuse("producer case is not algebraic");
    }
    if (!(c.scrut() instanceof App s) || !s.fun().key().equals(cl.args().get(0).id().key())
        || !s.args().isEmpty()) {
      throw refuse("producer does not scrutinize its list formal");
    }
    deadBinder(c.binder(), cl.body());
    if (c.alts().size() != 2) {
      throw refuse("producer case needs exactly two alternatives");
    }
    Alt nilAlt = null;
    Alt consAlt = null;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        throw refuse("producer alternative is not a data alternative");
      }
      Constructor kc = ctors.get(a.con().key());
      if (kc == null) {
        throw refuse("unknown producer constructor");
      }
      if (kc.fieldReps() != null && kc.fieldReps().isEmpty()
          && a.binders() != null && a.binders().isEmpty()) {
        if (nilAlt != null) {
          throw refuse("two nil alternatives");
        }
        if (!(a.rhs() instanceof ConE n) || !n.con().key().equals(a.con().key())
            || !n.args().isEmpty()) {
          throw refuse("nil arm does not return []");
        }
        nilAlt = a;
      } else if (kc.fieldReps() != null && kc.fieldReps().size() == 2
          && kc.fieldReps().get(0).isRef() && kc.fieldReps().get(1).isRef()
          && a.binders() != null && a.binders().size() == 2
          && singleRep(a.binders().get(0)) != null
          && singleRep(a.binders().get(0)).equals(Rep.LIFTED)
          && singleRep(a.binders().get(1)) != null
          && singleRep(a.binders().get(1)).equals(Rep.LIFTED)) {
        if (consAlt != null) {
          throw refuse("two cons alternatives");
        }
        consAlt = a;
      } else {
        throw refuse("producer alternative has an unsupported shape");
      }
    }
    if (nilAlt == null || consAlt == null) {
      throw refuse("producer case needs nil and cons alternatives");
    }
    return new Prod(prodId, cl.args().get(0), nilAlt.con().key(), consAlt.con().key(),
        c.binder(), c.altType(), nilAlt, consAlt, consAlt.rhs());
  }

  private static Sum matchConsumer(Ident sumId, Closure cl, Map<String, Constructor> ctors) {
    if (!cl.free().isEmpty()) {
      throw refuse("consumer captures free variables");
    }
    noNestedClosures(cl.body());
    if (!(cl.body() instanceof CaseE c)) {
      throw refuse("consumer body is not a case");
    }
    if (!"alg".equals(c.altType() == null ? null : c.altType().t())) {
      throw refuse("consumer case is not algebraic");
    }
    Binder accFormal = cl.args().get(0);
    Binder zsFormal = cl.args().get(1);
    if (!(c.scrut() instanceof App s) || !s.fun().key().equals(zsFormal.id().key())
        || !s.args().isEmpty()) {
      throw refuse("consumer does not scrutinize its list formal");
    }
    deadBinder(c.binder(), cl.body());
    if (c.alts().size() != 2) {
      throw refuse("consumer case needs exactly two alternatives");
    }
    String nilKey = null;
    String consKey = null;
    Binder wBinder = null;
    Binder wsBinder = null;
    Expr consRhs = null;
    for (Alt a : c.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        throw refuse("consumer alternative is not a data alternative");
      }
      Constructor kc = ctors.get(a.con().key());
      if (kc == null) {
        throw refuse("unknown consumer constructor");
      }
      if (kc.fieldReps() != null && kc.fieldReps().isEmpty()
          && a.binders() != null && a.binders().isEmpty()) {
        if (nilKey != null) {
          throw refuse("two consumer nil alternatives");
        }
        if (!(a.rhs() instanceof App n) || !n.fun().key().equals(accFormal.id().key())
            || !n.args().isEmpty()) {
          throw refuse("consumer nil arm does not return the accumulator");
        }
        nilKey = a.con().key();
      } else if (kc.fieldReps() != null && kc.fieldReps().size() == 2
          && kc.fieldReps().get(0).isRef() && kc.fieldReps().get(1).isRef()
          && a.binders() != null && a.binders().size() == 2
          && singleRep(a.binders().get(0)) != null
          && singleRep(a.binders().get(0)).equals(Rep.LIFTED)
          && singleRep(a.binders().get(1)) != null
          && singleRep(a.binders().get(1)).equals(Rep.LIFTED)) {
        if (consKey != null) {
          throw refuse("two consumer cons alternatives");
        }
        consKey = a.con().key();
        wBinder = a.binders().get(0);
        wsBinder = a.binders().get(1);
        consRhs = a.rhs();
      } else {
        throw refuse("consumer alternative has an unsupported shape");
      }
    }
    if (nilKey == null || consKey == null) {
      throw refuse("consumer case needs nil and cons alternatives");
    }
    if (!(consRhs instanceof CaseE e)) {
      throw refuse("consumer cons arm is not an element case");
    }
    if (!"alg".equals(e.altType() == null ? null : e.altType().t())) {
      throw refuse("consumer element case is not algebraic");
    }
    if (!(e.scrut() instanceof App es) || !es.fun().key().equals(wBinder.id().key())
        || !es.args().isEmpty()) {
      throw refuse("consumer element case does not scrutinize the head");
    }
    if (e.alts().size() != 1 && e.alts().size() != 2) {
      throw refuse("consumer element case needs one data alternative");
    }
    Alt dataArm = null;
    Expr defaultRhs = null;
    for (Alt a : e.alts()) {
      if ("default".equals(a.c())) {
        if (defaultRhs != null) {
          throw refuse("two consumer element defaults");
        }
        defaultRhs = a.rhs();
      } else if ("data".equals(a.c()) && a.con() != null) {
        if (dataArm != null) {
          throw refuse("two consumer element data alternatives");
        }
        dataArm = a;
      } else {
        throw refuse("consumer element alternative has an unsupported shape");
      }
    }
    if (dataArm == null) {
      throw refuse("consumer element case has no data alternative");
    }
    Constructor box = ctors.get(dataArm.con().key());
    if (box == null) {
      throw refuse("unknown consumer element constructor");
    }
    if (box.fieldReps() == null || box.fieldReps().size() != 1
        || box.fieldReps().get(0).isRef() || box.fieldReps().get(0).isVoid()
        || !box.fieldReps().get(0).kind().equals(Rep.Kind.INT)) {
      throw refuse("consumer element is not an Int box");
    }
    if (dataArm.binders() == null || dataArm.binders().size() != 1
        || singleRep(dataArm.binders().get(0)) == null
        || !singleRep(dataArm.binders().get(0)).equals(Rep.INT)) {
      throw refuse("consumer element field binder is not an Int");
    }
    Binder fieldBinder = dataArm.binders().get(0);
    if (!(dataArm.rhs() instanceof CaseE step)) {
      throw refuse("consumer element arm is not an accumulator step");
    }
    if (!"prim".equals(step.altType() == null ? null : step.altType().t())) {
      throw refuse("accumulator step is not a primitive case");
    }
    if (!(step.scrut() instanceof OpE op) || !"primop".equals(op.op().k())
        || !"+#".equals(op.op().name()) || op.args() == null || op.args().size() != 2
        || !(op.args().get(0) instanceof VarArg accUse)
        || !accUse.id().key().equals(accFormal.id().key())
        || !(op.args().get(1) instanceof VarArg fieldUse)
        || !fieldUse.id().key().equals(fieldBinder.id().key())) {
      throw refuse("accumulator step is not acc +# field");
    }
    if (step.alts().size() != 1 || !"default".equals(step.alts().get(0).c())) {
      throw refuse("accumulator step needs exactly a default arm");
    }
    Expr stepRhs = step.alts().get(0).rhs();
    if (!(stepRhs instanceof App rec) || !rec.fun().key().equals(sumId.key())
        || rec.args().size() != 2 || !(rec.args().get(0) instanceof VarArg nextAcc)
        || !(rec.args().get(1) instanceof VarArg nextZs)) {
      throw refuse("accumulator step does not tail-call the consumer");
    }
    // The step must thread its own bound accumulator and the cons tail;
    // anything else is rebuilt differently, so refuse.
    if (step.binder() == null
        || !nextAcc.id().key().equals(step.binder().id().key())
        || !nextZs.id().key().equals(wsBinder.id().key())) {
      throw refuse("accumulator step threads unexpected values");
    }
    return new Sum(sumId, accFormal, zsFormal, nilKey, consKey, dataArm.con().key(),
        c.binder(), c.altType(), e.binder(), e.altType(), fieldBinder, defaultRhs,
        step.altType(), step.binder(), wBinder, wsBinder);
  }

  /** The scope body: {@code case prod xs0 of l -> case sum 0 l of r -> r}. */
  private record BodyMatch(Arg initArg, Arg xsArg, Binder retBinder, AltType innerType) {}

  private static BodyMatch matchBody(Expr body, Prod prod, Sum sum) {
    if (!(body instanceof CaseE outer)) {
      throw refuse("scope body is not a case");
    }
    if (!"alg".equals(outer.altType() == null ? null : outer.altType().t())) {
      throw refuse("scope body outer case is not algebraic");
    }
    if (!(outer.scrut() instanceof App prodCall) || !prodCall.fun().key().equals(prod.prod().key())
        || prodCall.args().size() != 1 || !(prodCall.args().get(0) instanceof VarArg)) {
      throw refuse("scope body does not apply the producer");
    }
    if (outer.alts().size() != 1 || !"default".equals(outer.alts().get(0).c())) {
      throw refuse("scope body outer case needs exactly a default arm");
    }
    Binder listBinder = outer.binder();
    if (listBinder == null) {
      throw refuse("scope body outer case has no binder");
    }
    Expr inner = outer.alts().get(0).rhs();
    if (!(inner instanceof CaseE innerCase)) {
      throw refuse("scope body inner is not a case");
    }
    if (!"prim".equals(innerCase.altType() == null ? null : innerCase.altType().t())) {
      throw refuse("scope body inner case is not a primitive case");
    }
    if (!(innerCase.scrut() instanceof App sumCall)
        || !sumCall.fun().key().equals(sum.sum().key()) || sumCall.args().size() != 2
        || !(sumCall.args().get(0) instanceof LitArg seed) || !isIntZero(seed)
        || !(sumCall.args().get(1) instanceof VarArg listUse)
        || !listUse.id().key().equals(listBinder.id().key())) {
      throw refuse("scope body does not apply the consumer to 0 and the list");
    }
    if (innerCase.alts().size() != 1 || !"default".equals(innerCase.alts().get(0).c())) {
      throw refuse("scope body inner case needs exactly a default arm");
    }
    if (innerCase.binder() == null) {
      throw refuse("scope body inner case has no binder");
    }
    Expr tail = innerCase.alts().get(0).rhs();
    if (!(tail instanceof App ret) || !ret.fun().key().equals(innerCase.binder().id().key())
        || !ret.args().isEmpty()) {
      throw refuse("scope body does not return the result");
    }
    if (countUses(body, listBinder.id().key()) != 1) {
      throw refuse("producer result is not used exactly once");
    }
    if (countUses(body, innerCase.binder().id().key()) != 1) {
      throw refuse("consumer result is not used exactly once");
    }
    Arg xsArg = prodCall.args().get(0);
    if (xsArg instanceof VarArg xa
        && (xa.id().key().equals(prod.prod().key()) || xa.id().key().equals(sum.sum().key()))) {
      throw refuse("input list aliases the workers");
    }
    return new BodyMatch(sumCall.args().get(0), xsArg, innerCase.binder(), innerCase.altType());
  }

  private static boolean isIntZero(LitArg a) {
    Lit l = a.lit();
    return "number".equals(l.kind()) && "int".equals(l.type()) && "0".equals(l.value());
  }

  /** A case binder must be dead (never referenced) to be reused verbatim. */
  private static void deadBinder(Binder b, Expr body) {
    if (b == null) {
      return;
    }
    if (countVarUses(body, b.id().key()) != 0 || countFunUses(body, b.id().key()) != 0) {
      throw refuse("live case binder");
    }
  }

  // ------------------------------------------------------------ arm fusion

  /** Rewrite context for one producer (:) arm. */
  private record Ctx(Prod prod, Sum sum, Closure prodCl, Closure sumCl,
      Ident fused, Binder accFormal, Binder xsFormal, Ident accNext, Ident elemBinder,
      Map<String, Constructor> ctors) {
    String prodKey() {
      return prod.prod().key();
    }

    String sumKey() {
      return sum.sum().key();
    }

    String yKey() {
      return prod.consAlt().binders().get(0).id().key();
    }

    String ysKey() {
      return prod.consAlt().binders().get(1).id().key();
    }

    String wKey() {
      return sum.wBinder().id().key();
    }

    String wsKey() {
      return sum.wsBinder().id().key();
    }
  }

  private static Binder prodConsHead(Ctx ctx) {
    return ctx.prod.consAlt().binders().get(0);
  }

  private static Binder prodConsTail(Ctx ctx) {
    return ctx.prod.consAlt().binders().get(1);
  }

  /**
   * Fuse one producer (:) arm body. Holes become fused tail calls or the
   * spliced accumulator step; every other node is copied verbatim. {@code
   * wordVars} holds INT-lane variables proven to name evaluated words on
   * the current spine (total-primop results, int literals, unboxed
   * fields); {@code boxWords} maps eliminated {@code I#} box variables to
   * their word argument.
   */
  private static Expr fuseArm(Expr e, Ctx ctx, Set<String> wordVars) {
    String prodKey = ctx.prodKey();
    String sumKey = ctx.sumKey();
    if (e instanceof App app) {
      if (app.fun().key().equals(prodKey)) {
        if (app.args().size() != 1 || !(app.args().get(0) instanceof VarArg)) {
          throw refuse("producer skip has an unsupported shape");
        }
        return new App(ctx.fused(),
            List.of(new VarArg(ctx.accFormal().id()), app.args().get(0)));
      }
      if (app.fun().key().equals(sumKey)) {
        throw refuse("producer arm calls the consumer");
      }
      if (app.args().isEmpty()) {
        // A nullary application is either a bare variable or a nullary
        // call, which are syntactically identical. Only the known cons
        // tail may pass through (tail skip); anything else refuses.
        if (app.fun().key().equals(ctx.ysKey())) {
          return new App(ctx.fused(),
              List.of(new VarArg(ctx.accFormal().id()), new VarArg(app.fun())));
        }
        throw refuse("producer arm has a nullary application");
      }
      return e;
    }
    if (e instanceof ConE c) {
      if (c.con().key().equals(ctx.prod.nilKey()) && c.args().isEmpty()) {
        return new App(ctx.accFormal().id(), List.of());
      }
      throw refuse("producer arm materializes a constructor");
    }
    if (e instanceof LitE || e instanceof OpE) {
      throw refuse("producer arm has a non-list shape");
    }
    if (e instanceof TickE t) {
      return new TickE(t.tick(), fuseArm(t.body(), ctx, wordVars));
    }
    if (e instanceof LetE l) {
      return fuseArmLet(l, ctx, wordVars);
    }
    if (e instanceof CaseE c) {
      // Strict build hole: case prod ys of t -> (:) h t.
      if (c.scrut() instanceof App s && s.fun().key().equals(prodKey)
          && s.args().size() == 1 && s.args().get(0) instanceof VarArg tail) {
        return fuseBuild(c, tail, ctx);
      }
      return fuseArmCase(c, ctx, wordVars);
    }
    throw refuse("unsupported producer arm node");
  }

  /** Eliminate an {@code I#} box let or refuse any other let shape. */
  private static Expr fuseArmLet(LetE l, Ctx ctx, Set<String> wordVars) {
    if (l.rec() || l.binds().size() != 1) {
      throw refuse("producer arm let has an unsupported shape");
    }
    Bind b = l.binds().get(0);
    if (!(b.rhs() instanceof ConRhs cr) || !cr.con().key().equals(ctx.sum.boxKey())
        || cr.args().size() != 1) {
      throw refuse("producer arm let is not an Int box");
    }
    checkBoxWord(cr.args().get(0), wordVars);
    if (!Rep.LIFTED.equals(singleRep(b.binder()))) {
      throw refuse("box binder is not lifted");
    }
    if (countUses(l.body(), b.binder().id().key()) != 1) {
      throw refuse("box variable is not used exactly once");
    }
    Map<String, Arg> boxWords = Map.of(b.binder().id().key(), cr.args().get(0));
    return fuseArmBox(l.body(), ctx, wordVars, boxWords);
  }

  /**
   * Like {@link #fuseArm} but carrying eliminated box variables to their
   * word. Only the build hole consults the map; every other hole refuses a
   * boxed head it cannot place.
   */
  private static Expr fuseArmBox(
      Expr e, Ctx ctx, Set<String> wordVars, Map<String, Arg> boxWords) {
    String prodKey = ctx.prodKey();
    String sumKey = ctx.sumKey();
    if (e instanceof App app) {
      if (app.fun().key().equals(prodKey)) {
        if (app.args().size() != 1 || !(app.args().get(0) instanceof VarArg)) {
          throw refuse("producer skip has an unsupported shape");
        }
        return new App(ctx.fused(),
            List.of(new VarArg(ctx.accFormal().id()), app.args().get(0)));
      }
      if (app.fun().key().equals(sumKey)) {
        throw refuse("producer arm calls the consumer");
      }
      if (app.args().isEmpty()) {
        if (app.fun().key().equals(ctx.ysKey())) {
          return new App(ctx.fused(),
              List.of(new VarArg(ctx.accFormal().id()), new VarArg(app.fun())));
        }
        throw refuse("producer arm has a nullary application");
      }
      return e;
    }
    if (e instanceof ConE c) {
      if (c.con().key().equals(ctx.prod.nilKey()) && c.args().isEmpty()) {
        return new App(ctx.accFormal().id(), List.of());
      }
      throw refuse("producer arm materializes a constructor");
    }
    if (e instanceof LitE || e instanceof OpE) {
      throw refuse("producer arm has a non-list shape");
    }
    if (e instanceof TickE t) {
      return new TickE(t.tick(), fuseArmBox(t.body(), ctx, wordVars, boxWords));
    }
    if (e instanceof LetE l) {
      if (l.rec() || l.binds().size() != 1) {
        throw refuse("producer arm let has an unsupported shape");
      }
      Bind b = l.binds().get(0);
      if (!(b.rhs() instanceof ConRhs cr) || !cr.con().key().equals(ctx.sum.boxKey())
          || cr.args().size() != 1) {
        throw refuse("producer arm let is not an Int box");
      }
      checkBoxWord(cr.args().get(0), wordVars);
      if (!Rep.LIFTED.equals(singleRep(b.binder()))) {
        throw refuse("box binder is not lifted");
      }
      if (countUses(l.body(), b.binder().id().key()) != 1) {
        throw refuse("box variable is not used exactly once");
      }
      Map<String, Arg> more = new LinkedHashMap<>(boxWords);
      more.put(b.binder().id().key(), cr.args().get(0));
      return fuseArmBox(l.body(), ctx, wordVars, Map.copyOf(more));
    }
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App s && s.fun().key().equals(prodKey)
          && s.args().size() == 1 && s.args().get(0) instanceof VarArg tail) {
        return fuseBuildBox(c, tail, ctx, boxWords);
      }
      return fuseArmCase(c, ctx, wordVars, boxWords);
    }
    throw refuse("unsupported producer arm node");
  }

  /** Generic case copy with word-variable tracking. */
  private static Expr fuseArmCase(CaseE c, Ctx ctx, Set<String> wordVars) {
    return fuseArmCase(c, ctx, wordVars, Map.of());
  }

  private static Expr fuseArmCase(CaseE c, Ctx ctx, Set<String> wordVars, Map<String, Arg> boxWords) {
    Set<String> words = new LinkedHashSet<>(wordVars);
    // The case binder of a total word scrutinee names an evaluated word.
    if (c.binder() != null && c.scrut() instanceof OpE op && "primop".equals(op.op().k())
        && TOTAL_INT_PRIMOPS.contains(op.op().name()) && op.args() != null
        && op.resultReps() != null && op.resultReps().size() == 1
        && op.resultReps().get(0).equals(Rep.INT)
        && argsAreWords(op.args(), words)) {
      words.add(c.binder().id().key());
    }
    if (c.binder() != null && c.scrut() instanceof LitE le
        && "number".equals(le.lit().kind())
        && ("int".equals(le.lit().type()) || "word".equals(le.lit().type()))) {
      words.add(c.binder().id().key());
    }
    List<Alt> alts = new ArrayList<>();
    for (Alt a : c.alts()) {
      Set<String> branch = new LinkedHashSet<>(words);
      if (a.binders() != null) {
        for (Binder bb : a.binders()) {
          branch.remove(bb.id().key());
        }
      }
      // An I# field binder names an evaluated word on its own arm. This is
      // per-arm (not per-case): the field is bound only under this
      // alternative, and sibling arms must not see it. The case itself is
      // copied verbatim so any other outcome behaves identically.
      if (c.scrut() instanceof App && "data".equals(a.c()) && a.con() != null
          && a.con().key().equals(boxKeyOf(ctx)) && a.binders() != null
          && a.binders().size() == 1
          && Rep.INT.equals(singleRep(a.binders().get(0)))) {
        branch.add(a.binders().get(0).id().key());
      }
      Expr rhs;
      if (boxWords.isEmpty()) {
        rhs = fuseArm(a.rhs(), ctx, branch);
      } else {
        rhs = fuseArmBox(a.rhs(), ctx, branch, boxWords);
      }
      alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
    }
    return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
  }

  private static String boxKeyOf(Ctx ctx) {
    return ctx.sum.boxKey();
  }

  /**
   * The non-total-element gate: a mapped box word must be an integer
   * literal or a variable proven to name an evaluated total word on the
   * current spine. Anything else (function results, unanalyzable values)
   * refuses, so partial or diverging element computations never enter the
   * unboxed loop.
   */
  private static void checkBoxWord(Arg w, Set<String> words) {
    if (w instanceof LitArg la) {
      if (!"number".equals(la.lit().kind())
          || (!"int".equals(la.lit().type()) && !"word".equals(la.lit().type()))) {
        throw refuse("box word is not an integer literal");
      }
      return;
    }
    if (w instanceof VarArg va) {
      if (!words.contains(va.id().key())) {
        throw refuse("box word is not a proven total word: " + va.id().key()
            + " not in " + words);
      }
      return;
    }
    throw refuse("box word has an unsupported shape");
  }

  private static boolean argsAreWords(List<Arg> args, Set<String> words) {
    for (Arg a : args) {
      if (a instanceof LitArg la) {
        if (!"number".equals(la.lit().kind())
            || (!"int".equals(la.lit().type()) && !"word".equals(la.lit().type()))) {
          return false;
        }
      } else if (a instanceof VarArg va) {
        if (!words.contains(va.id().key())) {
          return false;
        }
      } else {
        return false;
      }
    }
    return true;
  }

  /** Strict build hole: {@code case prod ys of t -> (:) h t}. */
  private static Expr fuseBuild(CaseE c, VarArg tail, Ctx ctx) {
    return fuseBuildBox(c, tail, ctx, Map.of());
  }

  private static Expr fuseBuildBox(CaseE c, VarArg tail, Ctx ctx, Map<String, Arg> boxWords) {
    if (c.alts().size() != 1 || !"default".equals(c.alts().get(0).c())) {
      throw refuse("build case needs exactly a default arm");
    }
    Expr rhs = c.alts().get(0).rhs();
    if (!(rhs instanceof ConE cons) || !cons.con().key().equals(ctx.prod.consKey())
        || cons.args().size() != 2 || !(cons.args().get(0) instanceof VarArg head)
        || !(cons.args().get(1) instanceof VarArg consTail)
        || !consTail.id().key().equals(c.binder().id().key())) {
      throw refuse("build arm does not construct a cons cell");
    }
    if (head.id().key().equals(ctx.yKey())) {
      return filterElem(head, tail, ctx);
    }
    Arg w = boxWords.get(head.id().key());
    if (w != null) {
      return mapElem(w, tail, ctx);
    }
    throw refuse("build head is neither the element nor an eliminated box");
  }

  /** Filter shape: the head flows through; mirror the element case. */
  private static Expr filterElem(VarArg head, VarArg tail, Ctx ctx) {
    Sum sum = ctx.sum;
    Binder elemBinder = new Binder(ctx.elemBinder(), List.of(Rep.LIFTED), false);
    CaseE step = accStep(ctx, new VarArg(sum.fieldBinder().id()), tail);
    Alt dataAlt = new Alt("data", identOf(ctx.ctors(), sum.boxKey()), null,
        List.of(sum.fieldBinder()), step);
    List<Alt> alts = new ArrayList<>();
    alts.add(dataAlt);
    if (sum.defaultRhs() != null) {
      alts.add(new Alt("default", null, null, List.of(),
          spliceDefault(sum.defaultRhs(), head, tail, ctx)));
    }
    return new CaseE(new App(head.id(), List.of()), elemBinder, sum.elemAltType(),
        List.copyOf(alts));
  }

  /** Map shape: the head is a proven total word; no box is allocated. */
  private static Expr mapElem(Arg w, VarArg tail, Ctx ctx) {
    if (ctx.sum.defaultRhs() != null) {
      throw refuse("mapped shape with an element default");
    }
    return accStep(ctx, w, tail);
  }

  /** Rebuild the strict accumulator update with fused values. */
  private static CaseE accStep(Ctx ctx, Arg value, VarArg tail) {
    Binder next = new Binder(ctx.accNext(), List.of(Rep.INT), false);
    Op stepOp = new Op("primop", "+#", null, null, null, null, null);
    Expr recurse = new App(ctx.fused(), List.of(new VarArg(next.id()), tail));
    return new CaseE(new OpE(stepOp, List.of(new VarArg(ctx.accFormal().id()), value),
        List.of(Rep.INT), null), next, ctx.sum.accAltType(),
        List.of(new Alt("default", null, null, List.of(), recurse)));
  }

  /**
   * Splice a copied element default: the consumer head and accumulator
   * resolve to the fused values, the consumer self-call resolves to the
   * fused loop, and anything else list-valued refuses. In particular a
   * default that uses the consumer tail refuses: it names the producer
   * output tail while the fused loop only threads the input tail, so no
   * substitution is sound there. Unmapped free references that would
   * resolve to a producer-chain binder in the fused position refuse as
   * well (capture hazard), as do nested binders shadowing any renamed or
   * in-scope name.
   */
  private static Expr spliceDefault(Expr e, VarArg headNode, VarArg tailNode, Ctx ctx) {
    Sum sum = ctx.sum;
    Map<String, Arg> varSub = new LinkedHashMap<>();
    if (sum.elemBinder() != null) {
      varSub.put(sum.elemBinder().id().key(), new VarArg(ctx.elemBinder()));
    }
    varSub.put(sum.accFormal().id().key(), new VarArg(ctx.accFormal().id()));
    varSub.put(ctx.wKey(), headNode);
    // The I# field keeps its meaning under the mirrored data alternative.
    varSub.put(sum.fieldBinder().id().key(), new VarArg(sum.fieldBinder().id()));
    Map<String, Ident> funSub = Map.of(ctx.sumKey(), ctx.fused());
    Set<String> bailVars = Set.of(sum.zsFormal().id().key(), ctx.wsKey(), ctx.prodKey());
    Set<String> bailFuns = Set.of(ctx.prodKey());
    Set<String> prodKeys = new LinkedHashSet<>();
    collectBinderKeys(ctx.prod.consArm(), prodKeys);
    for (String k : freeRefs(e)) {
      if (varSub.containsKey(k) || funSub.containsKey(k)) {
        continue;
      }
      if (prodKeys.contains(k)) {
        throw refuse("default would capture a producer variable");
      }
    }
    return subst(e, varSub, funSub, bailVars, bailFuns, prodKeys);
  }

  // ------------------------------------------------------ substitution

  /** Fail-closed renaming used only for copied element defaults. */
  private static Expr subst(Expr e, Map<String, Arg> varSub, Map<String, Ident> funSub,
      Set<String> bailVars, Set<String> bailFuns, Set<String> scope) {
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof App a) {
      if (a.args().isEmpty()) {
        if (bailFuns.contains(a.fun().key()) || funSub.containsKey(a.fun().key())) {
          // A nullary use of a worker is never a variable reference.
          throw refuse("default uses a worker as a value");
        }
        // A nullary application is a variable reference: rename the value.
        if (bailVars.contains(a.fun().key())) {
          throw refuse("default uses an unmapped value");
        }
        Arg r = varSub.get(a.fun().key());
        if (r instanceof VarArg rv) {
          return new App(rv.id(), List.of());
        }
        if (r != null) {
          throw refuse("default renames to a non-variable");
        }
        return e;
      }
      if (bailFuns.contains(a.fun().key()) && !funSub.containsKey(a.fun().key())) {
        throw refuse("default calls a refused worker");
      }
      Ident fun = funSub.getOrDefault(a.fun().key(), a.fun());
      List<Arg> args = new ArrayList<>(a.args().size());
      for (Arg x : a.args()) {
        args.add(substArg(x, varSub, bailVars, bailFuns));
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = new ArrayList<>(c.args().size());
      for (Arg x : c.args()) {
        args.add(substArg(x, varSub, bailVars, bailFuns));
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>(o.args().size());
      for (Arg x : o.args()) {
        args.add(substArg(x, varSub, bailVars, bailFuns));
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof TickE t) {
      return new TickE(t.tick(), subst(t.body(), varSub, funSub, bailVars, bailFuns, scope));
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        shadowCheck(b.binder(), varSub, funSub, scope);
        if (b.rhs() instanceof Closure) {
          throw refuse("default binds a closure");
        }
      }
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (!(b.rhs() instanceof ConRhs cr)) {
          throw refuse("default binds a non-constructor");
        }
        List<Arg> args = new ArrayList<>(cr.args().size());
        for (Arg x : cr.args()) {
          args.add(substArg(x, varSub, bailVars, bailFuns));
        }
        binds.add(new Bind(b.binder(), new ConRhs(cr.ccs(), cr.con(), List.copyOf(args),
            cr.ticks())));
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          subst(l.body(), varSub, funSub, bailVars, bailFuns, scope));
    }
    if (e instanceof CaseE c) {
      if (c.binder() != null) {
        shadowCheck(c.binder(), varSub, funSub, scope);
      }
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        if (a.binders() != null) {
          for (Binder bb : a.binders()) {
            shadowCheck(bb, varSub, funSub, scope);
          }
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(),
            subst(a.rhs(), varSub, funSub, bailVars, bailFuns, scope)));
      }
      return new CaseE(subst(c.scrut(), varSub, funSub, bailVars, bailFuns, scope), c.binder(),
          c.altType(), List.copyOf(alts));
    }
    throw refuse("unsupported default node");
  }

  private static Arg substArg(Arg a, Map<String, Arg> varSub, Set<String> bailVars,
      Set<String> bailFuns) {
    if (a instanceof VarArg v) {
      if (bailVars.contains(v.id().key()) || bailFuns.contains(v.id().key())) {
        throw refuse("default uses an unmapped value");
      }
      Arg r = varSub.get(v.id().key());
      return r != null ? r : a;
    }
    return a;
  }

  private static void shadowCheck(
      Binder b, Map<String, Arg> varSub, Map<String, Ident> funSub, Set<String> scope) {
    if (varSub.containsKey(b.id().key()) || funSub.containsKey(b.id().key())
        || scope.contains(b.id().key())) {
      throw refuse("default binder shadows the rename");
    }
  }

  /** Every variable key a default subtree may reference. */
  private static Set<String> freeRefs(Expr e) {
    Set<String> out = new LinkedHashSet<>();
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.args().isEmpty()) {
          out.add(a.fun().key());
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof ConE c) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v) {
                out.add(v.id().key());
              }
            }
          }
        }
        work.push(l.body());
      } else if (x instanceof CaseE c) {
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          work.push(a.rhs());
        }
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
    return out;
  }

  /** Every binder key bound inside an expression subtree. */
  private static void collectBinderKeys(Expr e, Set<String> out) {
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          out.add(b.binder().id().key());
        }
        work.push(l.body());
      } else if (x instanceof CaseE c) {
        if (c.binder() != null) {
          out.add(c.binder().id().key());
        }
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          if (a.binders() != null) {
            for (Binder bb : a.binders()) {
              out.add(bb.id().key());
            }
          }
          work.push(a.rhs());
        }
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
  }

  // ------------------------------------------------------------ utilities

  /**
   * All references to {@code key}: argument occurrences plus nullary
   * applications (a bare variable is {@code App(x, [])}, which carries no
   * argument for {@link #countVarUses} to see).
   */
  private static int countUses(Expr e, String key) {
    return countVarUses(e, key) + countFunUses(e, key);
  }

  private static int countVarUses(Expr e, String key) {
    int n = 0;
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            n++;
          }
        }
      } else if (x instanceof ConE c) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            n++;
          }
        }
      } else if (x instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            n++;
          }
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v && v.id().key().equals(key)) {
                n++;
              }
            }
          } else if (b.rhs() instanceof Closure cl) {
            work.push(cl.body());
          }
        }
        work.push(l.body());
      } else if (x instanceof CaseE c) {
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          work.push(a.rhs());
        }
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
    return n;
  }

  private static int countFunUses(Expr e, String key) {
    int n = 0;
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.fun().key().equals(key)) {
          n++;
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            work.push(cl.body());
          }
        }
        work.push(l.body());
      } else if (x instanceof CaseE c) {
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          work.push(a.rhs());
        }
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
    return n;
  }

  /** Refuse any nested closure RHS (lazy spines and helpers stay unfused). */
  private static void noNestedClosures(Expr e) {
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure) {
            throw refuse("nested closure");
          }
        }
        work.push(l.body());
      } else if (x instanceof CaseE c) {
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          work.push(a.rhs());
        }
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
  }

  /** Every binder and variable key in a {@code let} subtree. */
  private static void collectKeys(LetE let, Set<String> out) {
    for (Bind b : let.binds()) {
      out.add(b.binder().id().key());
      if (b.rhs() instanceof Closure cl) {
        for (Ident v : cl.free()) {
          out.add(v.key());
        }
        for (Binder a : cl.args()) {
          out.add(a.id().key());
        }
        collectKeys(cl.body(), out);
      } else if (b.rhs() instanceof ConRhs cr) {
        for (Arg a : cr.args()) {
          if (a instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      }
    }
    collectKeys(let.body(), out);
  }

  private static void collectKeys(Expr e, Set<String> out) {
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        out.add(a.fun().key());
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof ConE c) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof ConRhs cr) {
            for (Arg arg : cr.args()) {
              if (arg instanceof VarArg v) {
                out.add(v.id().key());
              }
            }
          }
        }
        work.push(l.body());
      } else if (x instanceof CaseE c) {
        if (c.binder() != null) {
          out.add(c.binder().id().key());
        }
        if (c.scrut() instanceof App s) {
          out.add(s.fun().key());
        }
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          if (a.binders() != null) {
            for (Binder bb : a.binders()) {
              out.add(bb.id().key());
            }
          }
          work.push(a.rhs());
        }
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
  }

  /** Fresh name absent from {@code taken}, derived deterministically. */
  private static String freshName(String base, Set<String> taken) {
    if (!taken.contains(base)) {
      return base;
    }
    for (int i = 0; i < 1000; i++) {
      String cand = base + "$v" + i;
      if (!taken.contains(cand)) {
        return cand;
      }
    }
    throw refuse("fresh-name exhaustion for " + base);
  }

  /** A fresh local identity in the canonical binding shape. */
  static Ident freshIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident identOf(Map<String, Constructor> ctors, String key) {
    Constructor kc = ctors.get(key);
    if (kc == null || kc.id() == null) {
      throw refuse("constructor has no identity");
    }
    return kc.id();
  }
}
