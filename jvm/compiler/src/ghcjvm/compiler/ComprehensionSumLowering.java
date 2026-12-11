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
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 21-5: strict accumulator list-comprehension {@code sum} fusion
 * (TODO line 140: {@code nqueens} / {@code cryptarithm1} search frontiers);
 * Wave 26A generalizes the lane to {@code Double} and the producer to
 * 2-level nested generators.
 *
 * <p>A pure JSTG-to-JSTG rewrite (no bytecode here): a local non-escaping
 * recursive list producer whose spine is consumed solely by a strict
 * accumulator loop in the same {@code let} scope fuses into one direct
 * unboxed accumulator tail loop with zero intermediate {@code (:)} /
 * element-box allocations.
 *
 * <p><b>Admitted shape (all fail-closed).</b> One {@code let noEscape rec}
 * group with exactly two closures (either order):
 * <ul>
 *   <li>Producer {@code prod xs}: one {@code LIFTED} formal, {@code LIFTED}
 *   result, empty free list, body {@code case xs of [] -> []; (:) y ys ->
 *   arm} with exactly two {@code alg} data alternatives. The {@code (:)}
 *   arm threads only strict, spine-preserving holes: a tail skip
 *   ({@code prod ys} or a bare tail variable or {@code []}), a strict build
 *   ({@code case prod ys of t -> (:) h t}), and arbitrary guard/unboxing
 *   scaffolding ({@code case}/{@code let}-box/{@code tick}) copied
 *   verbatim. The head {@code h} is either the pattern variable (filter
 *   shape) or a variable let-bound to a box of a total word {@code w} (map
 *   shape, see below). Wave 26A nested form {@code prod xs ys ys0}: three
 *   {@code LIFTED} formals (outer cursor, inner cursor, inner restart);
 *   the outer {@code (:)} arm is an inner {@code alg} case over the inner
 *   cursor with nil and 2-ref cons alternatives, each fused the same way;
 *   hole next-states are positional over the three formals, so the fused
 *   loop threads {@code (acc, xs, ys, ys0)}.</li>
 *   <li>Consumer {@code sum acc zs}: {@code (lane, LIFTED)} formals,
 *   {@code lane} result (B3: {@code lane} is {@code INT}, {@code DOUBLE},
 *   or {@code FLOAT}), empty free list, body {@code case zs of [] -> acc;
 *   (:) w ws -> case w of box v -> case plus acc v of acc' -> sum acc' ws}
 *   with exactly two outer {@code alg} alternatives, a single box element
 *   alternative ({@code I#} / {@code D#}), and an optional element-level
 *   default copied verbatim (filter shape only).</li>
 *   <li>Scope body: {@code case prod xs0 of l -> case sum seed l of r -> r}
 *   (any literal accumulator seed of the consumer lane, threaded verbatim
 *   as the fused loop's initial accumulator; see Note [W278-s3d
 *   lane-literal seed]), each bound value used exactly once. Nested form applies
 *   the producer to {@code (xs0, ys0, ys0)}-shaped triplets positionally.
 *   </li>
 * </ul>
 *
 * <p><b>What is refused.</b> Escaping groups ({@code noEscape == false}),
 * non-recursive groups, any other arity, non-empty free lists, nested
 * closures inside either body (lazy spines stay lazy), unknown constructors
 * (every {@code []} / {@code (:)} / box key must resolve in the
 * constructor manifest with shape {@code []} / {@code [ref, ref]} /
 * {@code [lane]}), any other element form (this is the non-total-element
 * gate: partial, diverging, or otherwise unanalyzable element computations
 * never enter the unboxed loop), a mapped head whose word is not a lane
 * literal or a total-primop-derived word (INT: {@code +# -# *# ==# /=#
 * <# <=# ># >=#}; DOUBLE: the {@code ##} counterparts), any list-formal
 * occurrence outside fused holes (or the nested inner scrutinee), and any
 * binder shadowing the rewrite's name supply.
 *
 * <p><b>Why the rewrite preserves semantics.</b> Every piece except the
 * spine holes and the accumulator update is copied verbatim with the same
 * bound values in the same order: guards, unboxings, and helper calls run
 * head-first in both the producer descent and the fused loop, and the
 * strict consumer already forced every element head-first, so effect order
 * (including exceptions) is unchanged. The fused loop binds the same
 * pattern variables to the same input-list objects (filter shape) or the
 * same total words (map shape, {@code v = unbox (box w) = w} by
 * construction). Nested loops visit the same (outer, inner) pairs in the
 * same order the lazy comprehension would force. Allocation behavior
 * changes intentionally (zero intermediate spine/element boxes); value
 * behavior does not.
 * INV-STACK-001..005 hold because the output is ordinary JSTG: the fused
 * loop is a normal recursive closure lowered with full frame support, and
 * no virtual state crosses a safe point. INV-COMP-001..006 are untouched
 * (same frontend, same codegen, Haskell/C/JVM only).
 *
 * <p>Note [B3 comprehension FLOAT lane]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Wave 26A generalized the accumulator lane from {@code INT} to {@code
 * DOUBLE}; this note generalizes it once more to {@code FLOAT}. Every lane
 * decision already flows through three lane-indexed tables
 * ({@link #totalPrimops}, {@link #plusPrimop}, {@link #isSeedLit}) plus
 * the lane-indexed {@link #isWordLit} gate, so FLOAT support is one new
 * row in each: the total FLOAT primops ({@code plusFloat#}/{@code
 * minusFloat#}/{@code timesFloat#} plus the six ordered comparisons, still
 * excluding division exactly like the INT and DOUBLE rows), the {@code
 * plusFloat#} step, and the all-zero-bits {@code 0.0f} seed. The element
 * box, the guard tracking, and the spliced accumulator step stay fully
 * lane-generic (a single-field box of the lane rep, checked structurally),
 * so the fused FLOAT loop is the same single-rounding {@code plusFloat#}
 * accumulation the consumer spelled: bit-identical to the unfused sum,
 * zero intermediate boxes. Shapes outside the admitted lane set still
 * refuse exactly as before; no new flags, no workload naming.
 */
public final class ComprehensionSumLowering {
  private ComprehensionSumLowering() {}

  /**
   * Committed on (Wave 21 graduate; no kill switch): strict accumulator
   * list-comprehension sum fusion always rewrites when the shape matches.
   */
  public static boolean isEnabled() {
    return true;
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
   * {@code let} group. Returns the input unchanged on any refusal or on
   * any internal inconsistency (never throws).
   */
  public static LetE rewriteLet(
      LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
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

  /** Total DOUBLE primops admitted for mapped element words and their guards. */
  private static final Set<String> TOTAL_DOUBLE_PRIMOPS = Set.of(
      "+##", "-##", "*##", "==##", "/=##", "<##", "<=##", ">##", ">=##");

  /**
   * Total FLOAT primops admitted for mapped element words and their
   * guards (See Note [B3 comprehension FLOAT lane]). Arithmetic mirrors
   * the INT and DOUBLE rows ({@code plusFloat#}, {@code minusFloat#},
   * {@code timesFloat#} plus the six ordered comparisons); division stays
   * excluded exactly like {@code /##} so the total-element gate keeps the
   * same strictness on every lane.
   */
  private static final Set<String> TOTAL_FLOAT_PRIMOPS = Set.of(
      "plusFloat#", "minusFloat#", "timesFloat#", "eqFloat#", "neFloat#",
      "ltFloat#", "leFloat#", "gtFloat#", "geFloat#");

  /** Total primops for one accumulator lane (B3: INT, DOUBLE, or FLOAT). */
  private static Set<String> totalPrimops(Rep lane) {
    if (Rep.DOUBLE.equals(lane)) {
      return TOTAL_DOUBLE_PRIMOPS;
    }
    if (Rep.FLOAT.equals(lane)) {
      return TOTAL_FLOAT_PRIMOPS;
    }
    return TOTAL_INT_PRIMOPS;
  }

  /** Plus primop for one accumulator lane (B3: {@code +#}, {@code +##}, or {@code plusFloat#}). */
  private static String plusPrimop(Rep lane) {
    if (Rep.DOUBLE.equals(lane)) {
      return "+##";
    }
    if (Rep.FLOAT.equals(lane)) {
      return "plusFloat#";
    }
    return "+#";
  }

  /**
   * One matched producer closure. Single-level producers scrutinize one
   * list formal; nested producers (Wave 26A: {@code [e | x <- xs, y <- ys]})
   * scrutinize three — the outer cursor, the inner cursor, and the inner
   * restart — with the inner traversal inline in the outer cons arm.
   * {@code nest} is null for single-level shapes.
   */
  private record Prod(Ident prod, List<Binder> formals, String nilKey, String consKey,
      Binder caseBinder, AltType altType, Alt nilAlt, Alt consAlt, Expr consArm, Nest nest) {
    Binder xsFormal() {
      return formals.get(0);
    }
  }

  /**
   * The nested inner traversal (Wave 26A): the inner case over the inner
   * cursor formal, with the inner cons binders in source order (head, tail).
   */
  private record Nest(Ident ysFormal, Ident ys0Formal, Binder innerBinder, AltType innerAltType,
      Alt innerNil, Alt innerCons) {}

  /**
   * w279-s3c: one matched unboxed enum producer ({@code enumFromTo} on
   * {@code Int#}, the {@code $wefdtInt}-style worker): two {@code INT}
   * word formals ({@code lo}, {@code hi}), a primitive ordered-comparison
   * guard case, a nil arm returning {@code []}, and a cons arm stepping
   * {@code lo +# 1} into the unique self-call under an {@code I# lo} head.
   */
  private record EnumProd(Ident prod, String opName, String consLit, String boxKey,
      String nilKey, String consKey, Binder caseBinder, AltType altType, List<Alt> alts,
      String loKey, OpE filterGuard, Binder filterBinder, AltType filterAltType,
      List<Alt> filterAlts, String filterConsLit) {}

  /**
   * w280-s3c: validated enum cons arm. {@code filterGuard} is null for
   * the plain producer; for a filtered enum it is the total-primop
   * guard over {@code lo} whose lit alternative {@code filterConsLit}
   * keeps the element and whose other alternative returns the bare
   * tail (see Note [W280-s3c filtered enum producer]).
   */
  private record EnumCons(String consKey, String boxKey, OpE filterGuard, Binder filterBinder,
      AltType filterAltType, List<Alt> filterAlts, String filterConsLit) {}

  /** One matched consumer closure (B3: INT, DOUBLE, or FLOAT accumulator lane). */
  private record Sum(Ident sum, Binder accFormal, Binder zsFormal, String nilKey, String consKey,
      String boxKey, Binder caseBinder, AltType altType, Binder elemBinder, AltType elemAltType,
      Binder fieldBinder, Expr defaultRhs, AltType accAltType, Binder accBinder,
      Binder wBinder, Binder wsBinder, Rep lane) {
    String plusOp() {
      return plusPrimop(lane);
    }
  }

  private static Bail refuse(String why) {
    return new Bail(why);
  }

  /**
   * Note [W281 tick-transparent lazy matching]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Lazy spine pipelines from STG routinely arrive tick-wrapped
   * ({@code scc} cost-centre ticks around the producer/consumer bodies
   * and their scrutinees, casts around the calls): ticks carry
   * attribution, never values, and every piece the fused loop copies is
   * copied from the peeled shape's arms verbatim, so matching through
   * leading non-{@code prof} ticks is the same match. One exception
   * keeps it fail closed: peeling stops at a {@code prof} tick (the
   * wrapper stays, the {@code instanceof} match fails, and the legacy
   * lazy path keeps its profiling attribution), mirroring
   * {@code SelectorThunkLowering}. Matching only: stored alternatives
   * are the originals, so copied scaffolding keeps its inner ticks.
   */
  private static Expr peelTick(Expr e) {
    while (e instanceof TickE t && !"prof".equals(t.tick())) {
      e = t.body();
    }
    return e;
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
    // w279-s3c: unboxed enum producer paired with an INT consumer
    // (`sum [lo..hi]` on the $wefdtInt worker shape) fuses into a direct
    // word loop; the list producer shapes below are unchanged.
    if ((isEnumShape(c0) && isConsumerShape(c1)) || (isEnumShape(c1) && isConsumerShape(c0))) {
      boolean enumFirst = isEnumShape(c0);
      prodCl = enumFirst ? c0 : c1;
      sumCl = enumFirst ? c1 : c0;
      EnumProd ep = matchEnumProducer(enumFirst ? b0.binder().id() : b1.binder().id(), prodCl, ctors);
      sum = matchConsumer(enumFirst ? b1.binder().id() : b0.binder().id(), sumCl, ctors);
      if (!Rep.INT.equals(sum.lane())) {
        throw refuse("enum producer needs an INT consumer");
      }
      if (!ep.nilKey().equals(sum.nilKey()) || !ep.consKey().equals(sum.consKey())
          || !ep.boxKey().equals(sum.boxKey())) {
        throw refuse("enum producer/consumer constructors differ");
      }
      return fuseEnum(let, ep, sum, sumCl, avoid);
    }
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
    // The fused loop: fresh binders for the accumulator, the lists, the
    // worker itself, and the spliced update temporaries. Wave 26A: nested
    // shapes thread the inner cursor and restart lists as well.
    Set<String> taken = new LinkedHashSet<>(avoid);
    collectKeys(let, taken);
    String fusedName = freshAdd("csum", taken);
    String accName = freshAdd("csa", taken);
    String xsName = freshAdd("csx", taken);
    String ysName = null;
    String ys0Name = null;
    boolean nested = prod.nest() != null;
    if (nested) {
      ysName = freshAdd("csy", taken);
      ys0Name = freshAdd("csy0", taken);
    }
    String accNextName = freshAdd("csaN", taken);
    String elemName = freshAdd("csw", taken);
    Ident fusedId = freshIdent(fusedName);
    Ident accId = freshIdent(accName);
    Ident xsId = freshIdent(xsName);
    Ident accNextId = freshIdent(accNextName);
    Ident elemId = freshIdent(elemName);
    Binder accFormal = new Binder(accId, List.of(sum.lane()), false);
    // See Note [B3 Compiler Lowering Perf]: presized to the proven
    // formal/substitution counts (two plain formals, up to two nested).
    List<Binder> fusedForms = new ArrayList<>(4);
    fusedForms.add(accFormal);
    fusedForms.add(new Binder(xsId, List.of(Rep.LIFTED), false));
    Map<String, Ident> formalSub = new LinkedHashMap<>(8);
    formalSub.put(prod.formals().get(0).id().key(), xsId);
    Ident ysId = null;
    Ident ys0Id = null;
    if (nested) {
      ysId = freshIdent(ysName);
      ys0Id = freshIdent(ys0Name);
      fusedForms.add(new Binder(ysId, List.of(Rep.LIFTED), false));
      fusedForms.add(new Binder(ys0Id, List.of(Rep.LIFTED), false));
      formalSub.put(prod.formals().get(1).id().key(), ysId);
      formalSub.put(prod.formals().get(2).id().key(), ys0Id);
    }
    String outerHeadKey = nested ? prod.consAlt().binders().get(0).id().key() : null;
    Ctx ctx = new Ctx(prod, sum, prodCl, sumCl, fusedId, accFormal,
        accNextId, elemId, ctors, formalSub, new LinkedHashMap<>(), new LinkedHashMap<>(),
        outerHeadKey);
    Alt fusedNil = new Alt("data", identOf(ctors, prod.nilKey()), null, List.of(),
        new App(accId, List.of()));
    List<Alt> fusedAlts = new ArrayList<>(2);
    fusedAlts.add(fusedNil);
    if (!nested) {
      Expr fusedArm = fuseArm(prod.consArm(), ctx, Set.of());
      fusedAlts.add(new Alt("data", identOf(ctors, prod.consKey()), null,
          List.of(prodConsHead(ctx), prodConsTail(ctx)), fusedArm));
    } else {
      // Nested: the outer cons arm replays the inner case over the fused
      // inner formal with both arms fused.
      Nest nest = prod.nest();
      Expr nilArm = fuseArm(nest.innerNil().rhs(), ctx, Set.of());
      Expr consArm = fuseArm(nest.innerCons().rhs(), ctx, Set.of());
      List<Alt> innerAlts = new ArrayList<>(2);
      innerAlts.add(new Alt(nest.innerNil().c(), nest.innerNil().con(), nest.innerNil().lit(),
          nest.innerNil().binders(), nilArm));
      innerAlts.add(new Alt(nest.innerCons().c(), nest.innerCons().con(),
          nest.innerCons().lit(), nest.innerCons().binders(), consArm));
      CaseE replayInner = new CaseE(new App(ysId, List.of()), nest.innerBinder(),
          nest.innerAltType(), List.copyOf(innerAlts));
      fusedAlts.add(new Alt("data", identOf(ctors, prod.consKey()), null,
          List.of(prodConsHead(ctx), prodConsTail(ctx)), replayInner));
    }
    // Cross-shape occurrence gates: every producer-formal occurrence inside
    // the (:) arm must be a fused-hole next-state argument (counted during
    // fusion above) or the nested inner scrutinee (replayed over the fused
    // inner formal); anything else is rebuilt differently, so refuse.
    for (Binder f : prod.formals()) {
      int total = countUses(prod.consArm(), f.id().key());
      int scrut = (nested && f.id().key().equals(prod.nest().ysFormal().key())) ? 1 : 0;
      int holed = ctx.holeUses().getOrDefault(f.id().key(), 0);
      if (total != scrut + holed) {
        throw refuse("producer arm reuses a list formal outside fused holes");
      }
    }
    Expr fusedBody = new CaseE(new App(xsId, List.of()), prod.caseBinder(), prod.altType(),
        List.copyOf(fusedAlts));
    Closure fusedCl = new Closure(sumCl.update(), sumCl.ccs(), List.of(),
        List.copyOf(fusedForms), fusedBody, List.of(sum.lane()), sumCl.deadEnd());
    Bind fusedBind = new Bind(new Binder(fusedId, List.of(sum.lane()), false), fusedCl);
    // See Note [B3 Compiler Lowering Perf]: presized to the proven
    // argument count (no regrow on the fused-call path).
    List<Arg> callArgs = new ArrayList<>(1 + body.prodArgs().size());
    callArgs.add(body.initArg());
    callArgs.addAll(body.prodArgs());
    Expr fusedCall = new CaseE(
        new App(fusedId, List.copyOf(callArgs)), body.retBinder(), body.innerType(),
        List.of(new Alt("default", null, null, List.of(),
            new App(body.retBinder().id(), List.of()))));
    return new LetE(let.noEscape(), true, List.of(fusedBind), fusedCall);
  }

  /** Fresh name above {@code taken}, recording the claim. */
  private static String freshAdd(String base, Set<String> taken) {
    String name = freshName(base, taken);
    taken.add(name);
    return name;
  }

  /**
   * Pre-match on arity/lanes only (cheap gate before the full descent).
   * Wave 26A: one list formal (single level) or three (nested outer
   * cursor, inner cursor, inner restart), all single lifted references.
   */
  private static boolean isProducerShape(Closure cl) {
    if (singleResult(cl) == null || !singleResult(cl).equals(Rep.LIFTED)) {
      return false;
    }
    if (cl.args().size() != 1 && cl.args().size() != 3) {
      return false;
    }
    for (Binder b : cl.args()) {
      if (singleRep(b) == null || !singleRep(b).equals(Rep.LIFTED)) {
        return false;
      }
    }
    return true;
  }

  /**
   * w279-s3c: pre-match for the unboxed enum producer (two INT word
   * formals, one LIFTED list result) before the full guard descent.
   */
  private static boolean isEnumShape(Closure cl) {
    if (cl.args() == null || cl.args().size() != 2) {
      return false;
    }
    if (singleResult(cl) == null || !singleResult(cl).equals(Rep.LIFTED)) {
      return false;
    }
    for (Binder b : cl.args()) {
      if (singleRep(b) == null || !singleRep(b).equals(Rep.INT)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Pre-match on arity/lanes only (cheap gate before the full descent).
   * B3: the accumulator lane is INT, DOUBLE, or FLOAT (result included).
   */
  private static boolean isConsumerShape(Closure cl) {
    Rep lane = consumerLane(cl);
    return lane != null;
  }

  /** The accumulator lane, or null when the closure is not a sum consumer. */
  private static Rep consumerLane(Closure cl) {
    if (cl.args().size() != 2) {
      return null;
    }
    Rep acc = singleRep(cl.args().get(0));
    if (acc == null
        || (!Rep.INT.equals(acc) && !Rep.DOUBLE.equals(acc) && !Rep.FLOAT.equals(acc))) {
      return null;
    }
    if (singleRep(cl.args().get(1)) == null || !singleRep(cl.args().get(1)).equals(Rep.LIFTED)) {
      return null;
    }
    if (singleResult(cl) == null || !singleResult(cl).equals(acc)) {
      return null;
    }
    return acc;
  }

  private static Rep singleRep(Binder b) {
    if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
      return null;
    }
    return b.reps().get(0);
  }

  /*
   * Note [B3 misc single-pass occurrence gates]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `rewriteLet` runs on every `let` group in the document, so its
   * pre-match gates must not allocate: `singleResult` used to collect the
   * non-void result reps into a fresh `ArrayList` per closure (called up to
   * three times per candidate group), and every occurrence gate walked its
   * subtree twice (once per `countVarUses` deque plus once per
   * `countFunUses` deque). Both are single indexed passes now with
   * identical answers: the lane gate returns the unique non-void rep or
   * null, and `countUses` counts argument and function-position
   * occurrences in one deque walk. Pinned by `PerfCodegenMiscB3Check`
   * (`regression-single-result`, `regression-count-uses`).
   */
  private static Rep singleResult(Closure cl) {
    if (cl.typeReps() == null) {
      return null;
    }
    List<Rep> reps = cl.typeReps();
    Rep found = null;
    for (int i = 0, n = reps.size(); i < n; i++) {
      Rep r = reps.get(i);
      if (r.isVoid()) {
        continue;
      }
      if (found != null) {
        return null;
      }
      found = r;
    }
    return found;
  }

  // ------------------------------------------------------ shape matching

  private static Prod matchProducer(Ident prodId, Closure cl, Map<String, Constructor> ctors) {
    if (!cl.free().isEmpty()) {
      throw refuse("producer captures free variables");
    }
    noNestedClosures(cl.body());
    if (!(peelTick(cl.body()) instanceof CaseE c)) {
      throw refuse("producer body is not a case");
    }
    if (!"alg".equals(c.altType() == null ? null : c.altType().t())) {
      throw refuse("producer case is not algebraic");
    }
    if (!(peelTick(c.scrut()) instanceof App s) || !s.fun().key().equals(cl.args().get(0).id().key())
        || !s.args().isEmpty()) {
      throw refuse("producer does not scrutinize its list formal");
    }
    for (int i = 1; i < cl.args().size(); i++) {
      if (singleRep(cl.args().get(i)) == null || !singleRep(cl.args().get(i)).equals(Rep.LIFTED)) {
        throw refuse("producer formal is not a single lifted reference");
      }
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
        if (!(peelTick(a.rhs()) instanceof ConE n) || !n.con().key().equals(a.con().key())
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
    Nest nest = null;
    if (cl.args().size() == 3) {
      nest = matchNestedInner(cl, consAlt, ctors);
    }
    List<Binder> formals = List.copyOf(cl.args());
    return new Prod(prodId, formals, nilAlt.con().key(), consAlt.con().key(),
        c.binder(), c.altType(), nilAlt, consAlt, consAlt.rhs(), nest);
  }

  /**
   * Wave 26A: match the nested inner traversal of a 3-formal producer. The
   * outer cons arm must scrutinize the inner cursor formal (the second
   * formal) with an algebraic case of exactly a nil and a 2-ref cons
   * alternative; both arms are fused (the nil arm usually skips to the next
   * outer element, the cons arm yields). The third formal is the inner
   * restart list, threaded positionally like any other next-state.
   */
  private static Nest matchNestedInner(Closure cl, Alt consAlt, Map<String, Constructor> ctors) {
    Expr innerRhs = consAlt.rhs();
    while (innerRhs instanceof TickE tick) {
      innerRhs = tick.body();
    }
    if (!(innerRhs instanceof CaseE ic)) {
      throw refuse("nested producer arm is not an inner case");
    }
    if (!"alg".equals(ic.altType() == null ? null : ic.altType().t())) {
      throw refuse("nested inner case is not algebraic");
    }
    Ident ysFormal = cl.args().get(1).id();
    if (!(peelTick(ic.scrut()) instanceof App s) || !s.fun().key().equals(ysFormal.key())
        || !s.args().isEmpty()) {
      throw refuse("nested inner case does not scrutinize the inner cursor");
    }
    deadBinder(ic.binder(), cl.body());
    if (ic.alts().size() != 2) {
      throw refuse("nested inner case needs exactly two alternatives");
    }
    Alt innerNil = null;
    Alt innerCons = null;
    for (Alt a : ic.alts()) {
      if (!"data".equals(a.c()) || a.con() == null) {
        throw refuse("nested inner alternative is not a data alternative");
      }
      Constructor kc = ctors.get(a.con().key());
      if (kc == null) {
        throw refuse("unknown nested inner constructor");
      }
      if (kc.fieldReps() != null && kc.fieldReps().isEmpty()
          && a.binders() != null && a.binders().isEmpty()) {
        if (innerNil != null) {
          throw refuse("two nested inner nil alternatives");
        }
        innerNil = a;
      } else if (kc.fieldReps() != null && kc.fieldReps().size() == 2
          && kc.fieldReps().get(0).isRef() && kc.fieldReps().get(1).isRef()
          && a.binders() != null && a.binders().size() == 2
          && singleRep(a.binders().get(0)) != null
          && singleRep(a.binders().get(0)).equals(Rep.LIFTED)
          && singleRep(a.binders().get(1)) != null
          && singleRep(a.binders().get(1)).equals(Rep.LIFTED)) {
        if (innerCons != null) {
          throw refuse("two nested inner cons alternatives");
        }
        innerCons = a;
      } else {
        throw refuse("nested inner alternative has an unsupported shape");
      }
    }
    if (innerNil == null || innerCons == null) {
      throw refuse("nested inner case needs nil and cons alternatives");
    }
    return new Nest(ysFormal, cl.args().get(2).id(), ic.binder(), ic.altType(), innerNil, innerCons);
  }

  private static Sum matchConsumer(Ident sumId, Closure cl, Map<String, Constructor> ctors) {
    if (!cl.free().isEmpty()) {
      throw refuse("consumer captures free variables");
    }
    noNestedClosures(cl.body());
    if (!(peelTick(cl.body()) instanceof CaseE c)) {
      throw refuse("consumer body is not a case");
    }
    if (!"alg".equals(c.altType() == null ? null : c.altType().t())) {
      throw refuse("consumer case is not algebraic");
    }
    Binder accFormal = cl.args().get(0);
    Binder zsFormal = cl.args().get(1);
    Rep lane = singleRep(accFormal);
    if (lane == null
        || (!Rep.INT.equals(lane) && !Rep.DOUBLE.equals(lane) && !Rep.FLOAT.equals(lane))) {
      throw refuse("consumer accumulator is not an Int, Double, or Float word");
    }
    if (!(peelTick(c.scrut()) instanceof App s) || !s.fun().key().equals(zsFormal.id().key())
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
        if (!(peelTick(a.rhs()) instanceof App n) || !n.fun().key().equals(accFormal.id().key())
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
    if (!(peelTick(consRhs) instanceof CaseE e)) {
      throw refuse("consumer cons arm is not an element case");
    }
    if (!"alg".equals(e.altType() == null ? null : e.altType().t())) {
      throw refuse("consumer element case is not algebraic");
    }
    if (!(peelTick(e.scrut()) instanceof App es) || !es.fun().key().equals(wBinder.id().key())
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
        || !box.fieldReps().get(0).equals(lane)) {
      throw refuse("consumer element is not a lane box");
    }
    if (dataArm.binders() == null || dataArm.binders().size() != 1
        || singleRep(dataArm.binders().get(0)) == null
        || !singleRep(dataArm.binders().get(0)).equals(lane)) {
      throw refuse("consumer element field binder is not the lane word");
    }
    Binder fieldBinder = dataArm.binders().get(0);
    if (!(dataArm.rhs() instanceof CaseE step)) {
      throw refuse("consumer element arm is not an accumulator step");
    }
    if (!"prim".equals(step.altType() == null ? null : step.altType().t())) {
      throw refuse("accumulator step is not a primitive case");
    }
    if (!(peelTick(step.scrut()) instanceof OpE op) || !"primop".equals(op.op().k())
        || !plusPrimop(lane).equals(op.op().name()) || op.args() == null || op.args().size() != 2
        || !(op.args().get(0) instanceof VarArg accUse)
        || !accUse.id().key().equals(accFormal.id().key())
        || !(op.args().get(1) instanceof VarArg fieldUse)
        || !fieldUse.id().key().equals(fieldBinder.id().key())) {
      throw refuse("accumulator step is not acc plus field");
    }
    if (step.alts().size() != 1 || !"default".equals(step.alts().get(0).c())) {
      throw refuse("accumulator step needs exactly a default arm");
    }
    Expr stepRhs = peelTick(step.alts().get(0).rhs());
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
        step.altType(), step.binder(), wBinder, wsBinder, lane);
  }

  /**
   * The scope body: {@code case prod xs0 of l -> case sum 0 l of r -> r},
   * or the nested {@code case prod xs0 ys0 ys0 of l -> ...} form (Wave 26A).
   */
  private record BodyMatch(Arg initArg, List<Arg> prodArgs, Binder retBinder, AltType innerType) {}

  private static BodyMatch matchBody(Expr body, Prod prod, Sum sum) {
    if (!(body instanceof CaseE outer)) {
      throw refuse("scope body is not a case");
    }
    if (!"alg".equals(outer.altType() == null ? null : outer.altType().t())) {
      throw refuse("scope body outer case is not algebraic");
    }
    if (!(peelTick(outer.scrut()) instanceof App prodCall) || !prodCall.fun().key().equals(prod.prod().key())
        || prodCall.args().size() != prod.formals().size()) {
      throw refuse("scope body does not apply the producer");
    }
    for (Arg a : prodCall.args()) {
      if (!(a instanceof VarArg)) {
        throw refuse("scope body producer argument is not a variable");
      }
    }
    if (outer.alts().size() != 1 || !"default".equals(outer.alts().get(0).c())) {
      throw refuse("scope body outer case needs exactly a default arm");
    }
    Binder listBinder = outer.binder();
    if (listBinder == null) {
      throw refuse("scope body outer case has no binder");
    }
    Expr inner = peelTick(outer.alts().get(0).rhs());
    if (!(inner instanceof CaseE innerCase)) {
      throw refuse("scope body inner is not a case");
    }
    if (!"prim".equals(innerCase.altType() == null ? null : innerCase.altType().t())) {
      throw refuse("scope body inner case is not a primitive case");
    }
    if (!(peelTick(innerCase.scrut()) instanceof App sumCall)
        || !sumCall.fun().key().equals(sum.sum().key()) || sumCall.args().size() != 2
        || !(sumCall.args().get(0) instanceof LitArg seed) || !isSeedLit(seed, sum.lane())
        || !(sumCall.args().get(1) instanceof VarArg listUse)
        || !listUse.id().key().equals(listBinder.id().key())) {
      throw refuse("scope body does not apply the consumer to the seed and the list");
    }
    if (innerCase.alts().size() != 1 || !"default".equals(innerCase.alts().get(0).c())) {
      throw refuse("scope body inner case needs exactly a default arm");
    }
    if (innerCase.binder() == null) {
      throw refuse("scope body inner case has no binder");
    }
    Expr tail = peelTick(innerCase.alts().get(0).rhs());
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
    List<Arg> prodArgs = List.copyOf(prodCall.args());
    for (Arg a : prodArgs) {
      if (a instanceof VarArg xa
          && (xa.id().key().equals(prod.prod().key()) || xa.id().key().equals(sum.sum().key()))) {
        throw refuse("input list aliases the workers");
      }
    }
    return new BodyMatch(sumCall.args().get(0), prodArgs, innerCase.binder(), innerCase.altType());
  }

  /*
   * Note [W279-s3c unboxed enum producer]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `sum [lo..hi]` on the $wefdtInt worker shape was refused by the
   * list-producer matcher (the producer scrutinizes no list formal),
   * so the range materialized as boxed I# cells. The admitted shape
   * is exact and fail-closed: INT word formals (lo, hi), a prim guard
   * `lo <=# hi` (or `<#`, `>#`, `>=#`) with lit 0/1 alternatives, a nil
   * arm returning [], and a cons arm nesting exactly
   * `case lo+#1 of n -> case prod n hi of ds -> case I# lo of h ->
   * (:) h ds`. The fused loop replays the producer's own guard, step,
   * and +# wraparound verbatim (including at maxInt), so value and
   * effect order are the unfused enumeration's, with zero cells.
   */
  /*
   * Note [W280-s3c filtered enum producer]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `sum [x | x <- [lo..hi], p x]` on a filtered enum worker was
   * refused: the cons arm ends in a prim guard case over lo instead
   * of constructing (:) directly. The admitted filtered shape is
   * exact and fail-closed: the guard is a total INT primop on
   * (lo, lo|int-lit) (division stays excluded, like every lane row),
   * with lit 0/1 alternatives whose cons-lit arm constructs
   * (:) h ds and whose other arm returns the bare tail ds. The fused
   * loop replays that guard verbatim on the cursor: keep-steps add
   * lo to the accumulator, skip-steps only advance lo, in the same
   * order and with the same wraparound the unfused enumeration
   * forced, with zero cells. A foreign guard argument, a non-total
   * primop, a skip arm returning anything but ds, or a second cons
   * arm keeps the legacy spine.
   */
  private static EnumProd matchEnumProducer(Ident prodId, Closure cl, Map<String, Constructor> ctors) {
    if (cl.free() == null || !cl.free().isEmpty()) {
      throw refuse("enum producer captures free variables");
    }
    noNestedClosures(cl.body());
    if (!(cl.body() instanceof CaseE c)) {
      throw refuse("enum producer body is not a case");
    }
    if (!"prim".equals(c.altType() == null ? null : c.altType().t())) {
      throw refuse("enum producer guard is not a primitive case");
    }
    String loKey = cl.args().get(0).id().key();
    String hiKey = cl.args().get(1).id().key();
    if (!(c.scrut() instanceof OpE guard) || guard.op() == null || !"primop".equals(guard.op().k())
        || guard.args() == null || guard.args().size() != 2
        || !(guard.args().get(0) instanceof VarArg glo) || !glo.id().key().equals(loKey)
        || !(guard.args().get(1) instanceof VarArg ghi) || !ghi.id().key().equals(hiKey)) {
      throw refuse("enum guard does not compare lo and hi");
    }
    String op = guard.op().name();
    String consLit;
    if ("<=#".equals(op) || "<#".equals(op)) {
      consLit = "1";
    } else if (">#".equals(op) || ">=#".equals(op)) {
      consLit = "0";
    } else {
      throw refuse("enum guard is not an ordered comparison");
    }
    deadBinder(c.binder(), cl.body());
    if (c.alts() == null || c.alts().size() != 2) {
      throw refuse("enum guard needs exactly two alternatives");
    }
    Alt consAlt = null;
    Alt nilAlt = null;
    boolean seen0 = false;
    boolean seen1 = false;
    for (Alt a : c.alts()) {
      if (a == null || !"lit".equals(a.c()) || a.lit() == null
          || !"number".equals(a.lit().kind()) || !"int".equals(a.lit().type())) {
        throw refuse("enum guard alternative is not an int literal");
      }
      String v = a.lit().value();
      if ("0".equals(v)) {
        if (seen0) {
          throw refuse("two enum guard zero alternatives");
        }
        seen0 = true;
      } else if ("1".equals(v)) {
        if (seen1) {
          throw refuse("two enum guard one alternatives");
        }
        seen1 = true;
      } else {
        throw refuse("enum guard literal is not 0 or 1");
      }
      if (v.equals(consLit)) {
        consAlt = a;
      } else {
        nilAlt = a;
      }
    }
    if (consAlt == null || nilAlt == null) {
      throw refuse("enum guard needs 0 and 1 alternatives");
    }
    if (!(nilAlt.rhs() instanceof ConE nil) || nil.con() == null || nil.args() == null
        || !nil.args().isEmpty()) {
      throw refuse("enum nil arm does not return []");
    }
    Constructor nilC = ctors.get(nil.con().key());
    if (nilC == null || nilC.fieldReps() == null || !nilC.fieldReps().isEmpty()) {
      throw refuse("enum nil constructor is not []");
    }
    EnumCons ec = matchEnumConsArm(consAlt.rhs(), prodId, loKey, hiKey, ctors);
    if (countUses(cl.body(), prodId.key()) != 1) {
      throw refuse("enum producer self-call is not unique");
    }
    return new EnumProd(prodId, op, consLit, ec.boxKey(), nil.con().key(), ec.consKey(),
        c.binder(), c.altType(), List.copyOf(c.alts()), loKey, ec.filterGuard(),
        ec.filterBinder(), ec.filterAltType(), ec.filterAlts(), ec.filterConsLit());
  }

  /** Validate the exact enum cons-arm nest (w280-s3c: optionally filtered). */
  private static EnumCons matchEnumConsArm(Expr rhs, Ident prodId, String loKey, String hiKey,
      Map<String, Constructor> ctors) {
    if (!(rhs instanceof CaseE step) || !"prim".equals(step.altType() == null ? null : step.altType().t())
        || !(step.scrut() instanceof OpE plus) || plus.op() == null || !"primop".equals(plus.op().k())
        || !"+#".equals(plus.op().name()) || plus.args() == null || plus.args().size() != 2
        || !(plus.args().get(0) instanceof VarArg plo) || !plo.id().key().equals(loKey)
        || !(plus.args().get(1) instanceof LitArg one) || one.lit() == null
        || !"number".equals(one.lit().kind()) || !"int".equals(one.lit().type())
        || !"1".equals(one.lit().value())
        || step.alts() == null || step.alts().size() != 1 || !"default".equals(step.alts().get(0).c())
        || step.binder() == null || step.binder().id() == null) {
      throw refuse("enum cons arm is not the lo+#1 step");
    }
    Binder nB = step.binder();
    if (!(step.alts().get(0).rhs() instanceof CaseE tail)
        || !"alg".equals(tail.altType() == null ? null : tail.altType().t())
        || !(tail.scrut() instanceof App self) || self.fun() == null
        || !self.fun().key().equals(prodId.key()) || self.args() == null || self.args().size() != 2
        || !(self.args().get(0) instanceof VarArg na) || na.id() == null
        || !na.id().key().equals(nB.id().key())
        || !(self.args().get(1) instanceof VarArg nh) || nh.id() == null
        || !nh.id().key().equals(hiKey)
        || tail.alts() == null || tail.alts().size() != 1 || !"default".equals(tail.alts().get(0).c())
        || tail.binder() == null || tail.binder().id() == null) {
      throw refuse("enum cons arm does not tail-call prod (lo+#1) hi");
    }
    Binder dsB = tail.binder();
    if (!(tail.alts().get(0).rhs() instanceof CaseE head)
        || !"alg".equals(head.altType() == null ? null : head.altType().t())
        || !(head.scrut() instanceof ConE box) || box.con() == null
        || box.args() == null || box.args().size() != 1
        || !(box.args().get(0) instanceof VarArg hv0) || hv0.id() == null
        || !hv0.id().key().equals(loKey)
        || head.alts() == null || head.alts().size() != 1 || !"default".equals(head.alts().get(0).c())
        || head.binder() == null || head.binder().id() == null) {
      throw refuse("enum cons arm head is not the I# lo box");
    }
    Constructor boxC = ctors.get(box.con().key());
    if (boxC == null || boxC.fieldReps() == null || boxC.fieldReps().size() != 1
        || boxC.fieldReps().get(0) == null || boxC.fieldReps().get(0).isRef()
        || boxC.fieldReps().get(0).isVoid() || !boxC.fieldReps().get(0).equals(Rep.INT)) {
      throw refuse("enum head constructor is not I#");
    }
    Binder hB = head.binder();
    if (head.alts() == null || head.alts().size() != 1 || head.alts().get(0) == null
        || !"default".equals(head.alts().get(0).c()) || head.alts().get(0).rhs() == null) {
      throw refuse("enum cons arm head rhs is not a default arm");
    }
    // w280-s3c: the head result is the cons cell directly (plain enum)
    // or a filtered enum guard case over lo (see Note [W280-s3c
    // filtered enum producer]): a total INT primop on (lo, lo|lit)
    // with lit 0/1 alternatives, the cons-lit arm constructing
    // (:) h ds and the other returning the bare tail ds.
    Expr consExpr = head.alts().get(0).rhs();
    OpE filterGuard = null;
    Binder filterBinder = null;
    AltType filterAltType = null;
    List<Alt> filterAlts = null;
    String filterConsLit = null;
    int dsUsesWanted = 1;
    if (consExpr instanceof CaseE fc) {
      if (!"prim".equals(fc.altType() == null ? null : fc.altType().t())
          || !(fc.scrut() instanceof OpE fg) || fg.op() == null || !"primop".equals(fg.op().k())
          || fg.op().name() == null || !TOTAL_INT_PRIMOPS.contains(fg.op().name())
          || fg.args() == null || fg.args().size() != 2
          || !(fg.args().get(0) instanceof VarArg flo) || flo.id() == null
          || !flo.id().key().equals(loKey)
          || !(fg.args().get(1) instanceof VarArg fo1) && !(fg.args().get(1) instanceof LitArg)
          || (fg.args().get(1) instanceof VarArg fv && (fv.id() == null
              || !fv.id().key().equals(loKey)))
          || (fg.args().get(1) instanceof LitArg fl && (fl.lit() == null
              || !"number".equals(fl.lit().kind()) || !"int".equals(fl.lit().type())
              || fl.lit().value() == null))
          || fc.binder() == null || fc.binder().id() == null
          || fc.alts() == null || fc.alts().size() != 2) {
        throw refuse("filtered enum guard is not a total lo primop");
      }
      deadBinder(fc.binder(), fc);
      boolean seenF0 = false;
      boolean seenF1 = false;
      for (Alt fa : fc.alts()) {
        if (fa == null || !"lit".equals(fa.c()) || fa.lit() == null
            || !"number".equals(fa.lit().kind()) || !"int".equals(fa.lit().type())) {
          throw refuse("filtered enum guard alternative is not an int literal");
        }
        String v = fa.lit().value();
        if ("0".equals(v)) {
          if (seenF0) {
            throw refuse("two filtered enum guard zero alternatives");
          }
          seenF0 = true;
        } else if ("1".equals(v)) {
          if (seenF1) {
            throw refuse("two filtered enum guard one alternatives");
          }
          seenF1 = true;
        } else {
          throw refuse("filtered enum guard literal is not 0 or 1");
        }
        if (fa.rhs() instanceof ConE) {
          if (filterConsLit != null) {
            throw refuse("two filtered enum cons alternatives");
          }
          filterConsLit = v;
          consExpr = fa.rhs();
        } else if (!(fa.rhs() instanceof App skip) || skip.fun() == null
            || !skip.fun().key().equals(dsB.id().key()) || skip.args() == null
            || !skip.args().isEmpty()) {
          throw refuse("filtered enum skip arm is not the bare tail");
        }
      }
      if (!seenF0 || !seenF1 || filterConsLit == null) {
        throw refuse("filtered enum guard needs 0 and 1 alternatives");
      }
      filterGuard = fg;
      filterBinder = fc.binder();
      filterAltType = fc.altType();
      filterAlts = List.copyOf(fc.alts());
      dsUsesWanted = 2;
    }
    if (!(consExpr instanceof ConE cons) || cons.con() == null
        || cons.args() == null || cons.args().size() != 2
        || !(cons.args().get(0) instanceof VarArg hv) || hv.id() == null
        || !hv.id().key().equals(hB.id().key())
        || !(cons.args().get(1) instanceof VarArg tv) || tv.id() == null
        || !tv.id().key().equals(dsB.id().key())) {
      throw refuse("enum cons arm does not construct (:) h ds");
    }
    Constructor consC = ctors.get(cons.con().key());
    if (consC == null || consC.fieldReps() == null || consC.fieldReps().size() != 2
        || consC.fieldReps().get(0) == null || consC.fieldReps().get(1) == null
        || !consC.fieldReps().get(0).isRef() || !consC.fieldReps().get(1).isRef()) {
      throw refuse("enum cons constructor is not (:)");
    }
    if (countUses(rhs, nB.id().key()) != 1 || countUses(rhs, dsB.id().key()) != dsUsesWanted
        || countUses(rhs, hB.id().key()) != 1) {
      throw refuse("enum cons arm binder is not used exactly once");
    }
    return new EnumCons(cons.con().key(), box.con().key(), filterGuard, filterBinder,
        filterAltType, filterAlts, filterConsLit);
  }

  /** Enum scope body: {@code case prod lo0 hi0 of l -> case sum seed l of r -> r}. */
  private static BodyMatch matchEnumBody(Expr body, EnumProd ep, Sum sum) {
    if (!(body instanceof CaseE outer)) {
      throw refuse("scope body is not a case");
    }
    if (!"alg".equals(outer.altType() == null ? null : outer.altType().t())) {
      throw refuse("scope body outer case is not algebraic");
    }
    if (!(outer.scrut() instanceof App prodCall) || !prodCall.fun().key().equals(ep.prod().key())
        || prodCall.args().size() != 2) {
      throw refuse("scope body does not apply the enum producer");
    }
    for (Arg a : prodCall.args()) {
      if (!(a instanceof VarArg)) {
        throw refuse("scope body enum producer argument is not a variable");
      }
    }
    if (outer.alts().size() != 1 || !"default".equals(outer.alts().get(0).c())) {
      throw refuse("scope body outer case needs exactly a default arm");
    }
    Binder listBinder = outer.binder();
    if (listBinder == null) {
      throw refuse("scope body outer case has no binder");
    }
    Expr inner = peelTick(outer.alts().get(0).rhs());
    if (!(inner instanceof CaseE innerCase)) {
      throw refuse("scope body inner is not a case");
    }
    if (!"prim".equals(innerCase.altType() == null ? null : innerCase.altType().t())) {
      throw refuse("scope body inner case is not a primitive case");
    }
    if (!(peelTick(innerCase.scrut()) instanceof App sumCall)
        || !sumCall.fun().key().equals(sum.sum().key()) || sumCall.args().size() != 2
        || !(sumCall.args().get(0) instanceof LitArg seed) || !isSeedLit(seed, sum.lane())
        || !(sumCall.args().get(1) instanceof VarArg listUse)
        || !listUse.id().key().equals(listBinder.id().key())) {
      throw refuse("scope body does not apply the consumer to the seed and the list");
    }
    if (innerCase.alts().size() != 1 || !"default".equals(innerCase.alts().get(0).c())) {
      throw refuse("scope body inner case needs exactly a default arm");
    }
    if (innerCase.binder() == null) {
      throw refuse("scope body inner case has no binder");
    }
    Expr tail = peelTick(innerCase.alts().get(0).rhs());
    if (!(tail instanceof App ret) || !ret.fun().key().equals(innerCase.binder().id().key())
        || !ret.args().isEmpty()) {
      throw refuse("scope body does not return the result");
    }
    if (countUses(body, listBinder.id().key()) != 1) {
      throw refuse("enum producer result is not used exactly once");
    }
    if (countUses(body, innerCase.binder().id().key()) != 1) {
      throw refuse("consumer result is not used exactly once");
    }
    List<Arg> prodArgs = List.copyOf(prodCall.args());
    for (Arg a : prodArgs) {
      if (a instanceof VarArg xa
          && (xa.id().key().equals(ep.prod().key()) || xa.id().key().equals(sum.sum().key()))) {
        throw refuse("enum bound aliases the workers");
      }
    }
    return new BodyMatch(sumCall.args().get(0), prodArgs, innerCase.binder(), innerCase.altType());
  }

  /** w279-s3c: emit the direct unboxed enum loop (see Note [W279-s3c unboxed enum producer]). */
  private static LetE fuseEnum(LetE let, EnumProd ep, Sum sum, Closure sumCl, Set<String> avoid) {
    BodyMatch body = matchEnumBody(let.body(), ep, sum);
    Set<String> taken = new LinkedHashSet<>(avoid);
    collectKeys(let, taken);
    Ident fusedId = freshIdent(freshAdd("csum", taken));
    Ident accId = freshIdent(freshAdd("csa", taken));
    Ident loId = freshIdent(freshAdd("cslo", taken));
    Ident hiId = freshIdent(freshAdd("cshi", taken));
    Ident accNextId = freshIdent(freshAdd("csaN", taken));
    Ident nextId = freshIdent(freshAdd("csn", taken));
    Binder accFormal = new Binder(accId, List.of(Rep.INT), false);
    Binder loFormal = new Binder(loId, List.of(Rep.INT), false);
    Binder hiFormal = new Binder(hiId, List.of(Rep.INT), false);
    Expr recurse = new App(fusedId, List.of(new VarArg(accNextId), new VarArg(nextId), new VarArg(hiId)));
    Expr stepNext = new CaseE(new OpE(new Op("primop", "+#", null, null, null, null, null),
        List.of(new VarArg(loId), new LitArg(new Lit("number", "int", "1", null, null, null, null, null))),
        List.of(Rep.INT), null),
        new Binder(nextId, List.of(Rep.INT), false), sum.accAltType(),
        List.of(new Alt("default", null, null, List.of(), recurse)));
    Expr consRhs = new CaseE(new OpE(new Op("primop", "+#", null, null, null, null, null),
        List.of(new VarArg(accId), new VarArg(loId)), List.of(Rep.INT), null),
        new Binder(accNextId, List.of(Rep.INT), false), sum.accAltType(),
        List.of(new Alt("default", null, null, List.of(), stepNext)));
    // w280-s3c: filtered enum (see Note [W280-s3c filtered enum
    // producer]): replay the producer guard verbatim (lo renamed to
    // the fused cursor); the cons-lit arm adds lo, the other arm
    // steps lo without touching the accumulator.
    if (ep.filterGuard() != null) {
      Expr guardExpr = subst(ep.filterGuard(), Map.of(ep.loKey(), new VarArg(loId)),
          Map.of(), Set.of(), Set.of(), Set.of());
      Expr skipStep = new CaseE(new OpE(new Op("primop", "+#", null, null, null, null, null),
          List.of(new VarArg(loId), new LitArg(new Lit("number", "int", "1", null, null, null, null, null))),
          List.of(Rep.INT), null),
          new Binder(nextId, List.of(Rep.INT), false), sum.accAltType(),
          List.of(new Alt("default", null, null, List.of(),
              new App(fusedId, List.of(new VarArg(accId), new VarArg(nextId), new VarArg(hiId))))));
      List<Alt> fAlts = new ArrayList<>(ep.filterAlts().size());
      for (Alt a : ep.filterAlts()) {
        Expr rhs = ep.filterConsLit().equals(a.lit().value()) ? consRhs : skipStep;
        fAlts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      consRhs = new CaseE(guardExpr, ep.filterBinder(), ep.filterAltType(), List.copyOf(fAlts));
    }
    List<Alt> alts = new ArrayList<>(2);
    for (Alt a : ep.alts()) {
      Expr rhs = ep.consLit().equals(a.lit().value()) ? consRhs : new App(accId, List.of());
      alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
    }
    Expr fusedBody = new CaseE(new OpE(new Op("primop", ep.opName(), null, null, null, null, null),
        List.of(new VarArg(loId), new VarArg(hiId)), List.of(Rep.INT), null),
        ep.caseBinder(), ep.altType(), List.copyOf(alts));
    Closure fusedCl = new Closure(sumCl.update(), sumCl.ccs(), List.of(),
        List.of(accFormal, loFormal, hiFormal), fusedBody, List.of(Rep.INT), sumCl.deadEnd());
    Bind fusedBind = new Bind(new Binder(fusedId, List.of(Rep.INT), false), fusedCl);
    List<Arg> callArgs = new ArrayList<>(3);
    callArgs.add(body.initArg());
    callArgs.addAll(body.prodArgs());
    Expr fusedCall = new CaseE(new App(fusedId, List.copyOf(callArgs)), body.retBinder(),
        body.innerType(),
        List.of(new Alt("default", null, null, List.of(), new App(body.retBinder().id(), List.of()))));
    return new LetE(let.noEscape(), true, List.of(fusedBind), fusedCall);
  }

  /**
   * The zero literal of one accumulator lane (B3: {@code 0}, {@code 0.0},
   * or {@code 0.0f} as exactly eight zero hex digits, matching the
   * {@code Reader}'s fixed-width float encoding).
   */
  private static boolean isZeroSeed(LitArg a, Rep lane) {
    Lit l = a.lit();
    if (Rep.DOUBLE.equals(lane)) {
      return "double".equals(l.kind()) && "0000000000000000".equals(l.bits());
    }
    if (Rep.FLOAT.equals(lane)) {
      return "float".equals(l.kind()) && "00000000".equals(l.bits());
    }
    return "number".equals(l.kind()) && "int".equals(l.type()) && "0".equals(l.value());
  }

  private static boolean isIntZero(LitArg a) {
    return isZeroSeed(a, Rep.INT);
  }

  /*
   * Note [W278-s3d lane-literal seed]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The scope-body seed gate used to admit only the lane-zero literal, so
   * `sum 7 [x | x <- xs]` (and every non-zero DOUBLE/FLOAT seed) kept the
   * intermediate spine even though the fused loop threads the seed
   * verbatim as its initial accumulator (`body.initArg()`), zero or not.
   * The gate now admits any literal of the consumer lane kind (INT:
   * number/int with a value; DOUBLE/FLOAT: bits present). A literal is a
   * value: nothing to force, no effects to duplicate, used exactly once
   * in both shapes, so value/effect order is unchanged. Non-literal
   * seeds (variables whose rep/strictness this hook cannot see) and
   * lane-mismatched literals (char/string at an INT lane) keep the exact
   * fail-closed refusal. See Note [W278-s3d lane-literal seed] at the gate.
   */
  private static boolean isSeedLit(LitArg a, Rep lane) {
    Lit l = a == null ? null : a.lit();
    if (l == null) {
      return false;
    }
    if (Rep.DOUBLE.equals(lane)) {
      return "double".equals(l.kind()) && l.bits() != null && !l.bits().isEmpty();
    }
    if (Rep.FLOAT.equals(lane)) {
      return "float".equals(l.kind()) && l.bits() != null && !l.bits().isEmpty();
    }
    return "number".equals(l.kind()) && "int".equals(l.type())
        && l.value() != null && !l.value().isEmpty();
  }

  /** A case binder must be dead (never referenced) to be reused verbatim. */
  private static void deadBinder(Binder b, Expr body) {
    if (b == null) {
      return;
    }
    if (countUses(body, b.id().key()) != 0) {
      throw refuse("live case binder");
    }
  }

  // ------------------------------------------------------------ arm fusion

  /**
   * Rewrite context for one producer (:) arm. Wave 26A: {@code yKey} and
   * {@code ysKey} are the innermost cons binders (the outer cons for single
   * level, the inner cons for nested); {@code outerHeadKey} is the outer
   * cons head for nested shapes (null for single level), which a nested
   * filter may also yield. {@code formalSub} renames producer-formal keys
   * to the fused loop formals; {@code holeUses} counts formal-keyed hole
   * next-state arguments during fusion for the occurrence gate.
   * {@code headField} (w288-e12, mutable spine state) maps a cons-head
   * variable key to the lane-word field binder of the box case currently
   * destructuring it on the fusion spine, so the filter shape splices the
   * accumulator step over that field directly instead of re-casing the
   * head box per element. Entries are dropped whenever a binder shadows
   * the head or the field (see {@link #shadowHeadField}) and restored
   * around sibling alternatives.
   */
  private record Ctx(Prod prod, Sum sum, Closure prodCl, Closure sumCl,
      Ident fused, Binder accFormal, Ident accNext, Ident elemBinder,
      Map<String, Constructor> ctors, Map<String, Ident> formalSub,
      Map<String, Integer> holeUses, Map<String, Ident> headField, String outerHeadKey) {
    String prodKey() {
      return prod.prod().key();
    }

    String sumKey() {
      return sum.sum().key();
    }

    private List<Binder> innerBinders() {
      if (prod.nest() != null) {
        return prod.nest().innerCons().binders();
      }
      return prod.consAlt().binders();
    }

    String yKey() {
      return innerBinders().get(0).id().key();
    }

    String ysKey() {
      return innerBinders().get(1).id().key();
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
   * Rename producer-hole next-state arguments to the fused loop formals,
   * counting formal-keyed arguments for the occurrence gate. Every hole
   * argument must be a variable; computed next-states keep the legacy
   * lowering.
   */
  private static List<Arg> renamedHoleArgs(List<Arg> args, Ctx ctx) {
    if (args.size() != ctx.prod.formals().size()) {
      throw refuse("producer hole arity differs from the producer arity");
    }
    List<Arg> out = new ArrayList<>(args.size());
    for (Arg a : args) {
      if (!(a instanceof VarArg v)) {
        throw refuse("producer hole argument is not a variable");
      }
      Ident sub = ctx.formalSub().get(v.id().key());
      if (sub != null) {
        ctx.holeUses().merge(v.id().key(), 1, Integer::sum);
        out.add(new VarArg(sub));
      } else {
        out.add(a);
      }
    }
    return List.copyOf(out);
  }

  /**
   * Fuse one producer (:) arm body. Holes become fused tail calls or the
   * spliced accumulator step; every other node is copied verbatim. {@code
   * wordVars} holds lane-word variables proven to name evaluated words on
   * the current spine (total-primop results, lane literals, unboxed
   * fields); {@code boxWords} maps eliminated box variables to their word
   * argument. Wave 26A: holes are positional over the producer formals, so
   * nested shapes thread the inner cursors through the same machinery.
   */
  private static Expr fuseArm(Expr e, Ctx ctx, Set<String> wordVars) {
    String prodKey = ctx.prodKey();
    String sumKey = ctx.sumKey();
    if (e instanceof App app) {
      if (app.fun().key().equals(prodKey)) {
        List<Arg> next = renamedHoleArgs(app.args(), ctx);
        List<Arg> call = new ArrayList<>(next.size() + 1);
        call.add(new VarArg(ctx.accFormal().id()));
        call.addAll(next);
        return new App(ctx.fused(), List.copyOf(call));
      }
      if (app.fun().key().equals(sumKey)) {
        throw refuse("producer arm calls the consumer");
      }
      if (app.args().isEmpty()) {
        // A nullary application is either a bare variable or a nullary
        // call, which are syntactically identical. Only the known cons
        // tail may pass through (tail skip); anything else refuses. Wave
        // 26A: nested inner tails are input tails, not produced tails, so
        // a bare inner tail can never thread the fused state and refuses.
        if (ctx.prod.nest() == null && app.fun().key().equals(ctx.ysKey())) {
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
      // Strict build hole: case prod <next> of t -> (:) h t (Wave 26A:
      // the next state is positional over the producer formals).
      if (c.scrut() instanceof App s && s.fun().key().equals(prodKey)) {
        return fuseBuild(c, renamedHoleArgs(s.args(), ctx), ctx);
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
      throw refuse("producer arm let is not a lane box");
    }
    checkBoxWord(cr.args().get(0), wordVars, ctx.sum.lane());
    if (!Rep.LIFTED.equals(singleRep(b.binder()))) {
      throw refuse("box binder is not lifted");
    }
    if (countUses(l.body(), b.binder().id().key()) != 1) {
      throw refuse("box variable is not used exactly once");
    }
    Map<String, Arg> boxWords = Map.of(b.binder().id().key(), cr.args().get(0));
    // w288-e12: the box binder shadows head-field entries inside the let body.
    Map<String, Ident> savedLet = saveHeadField(ctx);
    shadowHeadField(ctx, b.binder().id().key());
    Expr fusedLet = fuseArmBox(l.body(), ctx, wordVars, boxWords);
    restoreHeadField(ctx, savedLet);
    return fusedLet;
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
        List<Arg> next = renamedHoleArgs(app.args(), ctx);
        List<Arg> call = new ArrayList<>(next.size() + 1);
        call.add(new VarArg(ctx.accFormal().id()));
        call.addAll(next);
        return new App(ctx.fused(), List.copyOf(call));
      }
      if (app.fun().key().equals(sumKey)) {
        throw refuse("producer arm calls the consumer");
      }
      if (app.args().isEmpty()) {
        if (ctx.prod.nest() == null && app.fun().key().equals(ctx.ysKey())) {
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
        throw refuse("producer arm let is not a lane box");
      }
      checkBoxWord(cr.args().get(0), wordVars, ctx.sum.lane());
      if (!Rep.LIFTED.equals(singleRep(b.binder()))) {
        throw refuse("box binder is not lifted");
      }
      if (countUses(l.body(), b.binder().id().key()) != 1) {
        throw refuse("box variable is not used exactly once");
      }
      Map<String, Arg> more = new LinkedHashMap<>(boxWords);
      more.put(b.binder().id().key(), cr.args().get(0));
      // w288-e12: the box binder shadows head-field entries inside the let body.
      Map<String, Ident> savedLet = saveHeadField(ctx);
      shadowHeadField(ctx, b.binder().id().key());
      Expr fusedLet = fuseArmBox(l.body(), ctx, wordVars, Map.copyOf(more));
      restoreHeadField(ctx, savedLet);
      return fusedLet;
    }
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App s && s.fun().key().equals(prodKey)) {
        return fuseBuildBox(c, renamedHoleArgs(s.args(), ctx), ctx, boxWords);
      }
      return fuseArmCase(c, ctx, wordVars, boxWords);
    }
    throw refuse("unsupported producer arm node");
  }

  /** Generic case copy with word-variable tracking. */
  private static Expr fuseArmCase(CaseE c, Ctx ctx, Set<String> wordVars) {
    return fuseArmCase(c, ctx, wordVars, Map.of());
  }

  /** Drop head-field entries shadowed by binder {@code key} (head or field). */
  private static void shadowHeadField(Ctx ctx, String key) {
    ctx.headField().entrySet().removeIf(
        e -> e.getKey().equals(key) || e.getValue().key().equals(key));
  }

  /** Snapshot/restore the mutable head-field spine state around a subtree. */
  private static Map<String, Ident> saveHeadField(Ctx ctx) {
    return new LinkedHashMap<>(ctx.headField());
  }

  private static void restoreHeadField(Ctx ctx, Map<String, Ident> saved) {
    ctx.headField().clear();
    ctx.headField().putAll(saved);
  }

  private static Expr fuseArmCase(CaseE c, Ctx ctx, Set<String> wordVars, Map<String, Arg> boxWords) {
    // w288-e12: the case binder shadows any head-field entry for its key
    // inside this case; sibling alternatives restore via per-alt snapshots.
    Map<String, Ident> savedCase = saveHeadField(ctx);
    if (c.binder() != null && c.binder().id() != null) {
      shadowHeadField(ctx, c.binder().id().key());
    }
    Set<String> words = new LinkedHashSet<>(wordVars);
    Rep lane = ctx.sum.lane();
    // The case binder of a total word scrutinee names an evaluated word.
    if (c.binder() != null && c.scrut() instanceof OpE op && "primop".equals(op.op().k())
        && totalPrimops(lane).contains(op.op().name()) && op.args() != null
        && op.resultReps() != null && op.resultReps().size() == 1
        && op.resultReps().get(0).equals(lane)
        && argsAreWords(op.args(), words, lane)) {
      words.add(c.binder().id().key());
    }
    if (c.binder() != null && c.scrut() instanceof LitE le && isWordLit(le.lit(), lane)) {
      words.add(c.binder().id().key());
    }
    // B3 misc: the box key, the lane, and the scrutinee shape are loop
    // invariants; the old code re-resolved them per alternative.
    String boxKey = boxKeyOf(ctx);
    Rep laneOf = ctx.sum.lane();
    boolean scrutIsApp = c.scrut() instanceof App;
    // w288-e12: a box case directly over a cons-head variable proves the
    // head is that box on this arm; remember its lane field binder so the
    // build hole below skips the consumer's per-element re-case.
    String headVar = null;
    if (c.scrut() instanceof App sa && sa.fun() != null && sa.args() != null
        && sa.args().isEmpty()) {
      String k = sa.fun().key();
      if (k.equals(ctx.yKey()) || k.equals(ctx.outerHeadKey())) {
        headVar = k;
      }
    }
    List<Alt> alts = new ArrayList<>(c.alts().size());
    for (int i = 0, n = c.alts().size(); i < n; i++) {
      Alt a = c.alts().get(i);
      Map<String, Ident> savedAlt = saveHeadField(ctx);
      Set<String> branch = new LinkedHashSet<>(words);
      if (a.binders() != null) {
        for (Binder bb : a.binders()) {
          branch.remove(bb.id().key());
          shadowHeadField(ctx, bb.id().key());
        }
      }
      // An I# field binder names an evaluated word on its own arm. This is
      // per-arm (not per-case): the field is bound only under this
      // alternative, and sibling arms must not see it. The case itself is
      // copied verbatim so any other outcome behaves identically.
      if (scrutIsApp && "data".equals(a.c()) && a.con() != null
          && a.con().key().equals(boxKey) && a.binders() != null
          && a.binders().size() == 1
          && laneOf.equals(singleRep(a.binders().get(0)))) {
        branch.add(a.binders().get(0).id().key());
        if (headVar != null) {
          ctx.headField().put(headVar, a.binders().get(0).id());
        }
      }
      Expr rhs;
      if (boxWords.isEmpty()) {
        rhs = fuseArm(a.rhs(), ctx, branch);
      } else {
        rhs = fuseArmBox(a.rhs(), ctx, branch, boxWords);
      }
      alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      restoreHeadField(ctx, savedAlt);
    }
    restoreHeadField(ctx, savedCase);
    return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
  }

  private static String boxKeyOf(Ctx ctx) {
    return ctx.sum.boxKey();
  }

  /**
   * A lane word literal: an integer/word number for INT, a double for
   * DOUBLE (Wave 26A: any 64-bit pattern is a valid double), a float for
   * FLOAT (B3: any 32-bit pattern is a valid float literal).
   */
  private static boolean isWordLit(Lit lit, Rep lane) {
    if (Rep.DOUBLE.equals(lane)) {
      return "double".equals(lit.kind());
    }
    if (Rep.FLOAT.equals(lane)) {
      return "float".equals(lit.kind());
    }
    return "number".equals(lit.kind())
        && ("int".equals(lit.type()) || "word".equals(lit.type()));
  }

  /**
   * The non-total-element gate: a mapped box word must be a lane literal
   * or a variable proven to name an evaluated total word on the current
   * spine. Anything else (function results, unanalyzable values) refuses,
   * so partial or diverging element computations never enter the unboxed
   * loop.
   */
  private static void checkBoxWord(Arg w, Set<String> words, Rep lane) {
    if (w instanceof LitArg la) {
      if (!isWordLit(la.lit(), lane)) {
        throw refuse("box word is not a lane literal");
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

  private static boolean argsAreWords(List<Arg> args, Set<String> words, Rep lane) {
    for (Arg a : args) {
      if (a instanceof LitArg la) {
        if (!isWordLit(la.lit(), lane)) {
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

  /**
   * Strict build hole: {@code case prod &lt;next&gt; of t -> (:) h t}. The
   * next state is positional over the producer formals (Wave 26A).
   */
  private static Expr fuseBuild(CaseE c, List<Arg> tail, Ctx ctx) {
    return fuseBuildBox(c, tail, ctx, Map.of());
  }

  private static Expr fuseBuildBox(CaseE c, List<Arg> tail, Ctx ctx, Map<String, Arg> boxWords) {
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
    if (head.id().key().equals(ctx.yKey())
        || (ctx.outerHeadKey != null && head.id().key().equals(ctx.outerHeadKey))) {
      return filterElem(head, tail, ctx);
    }
    Arg w = boxWords.get(head.id().key());
    if (w != null) {
      return mapElem(w, tail, ctx);
    }
    throw refuse("build head is neither the element nor an eliminated box");
  }

  /** Filter shape: the head flows through; mirror the element case. */
  private static Expr filterElem(VarArg head, List<Arg> tail, Ctx ctx) {
    // w288-e12: on a spine where the arm already destructured this head
    // box (`case y of I# v -> ... build ...`), the head provably is the
    // consumer's box constructor here, so the element case (and its
    // default, unreachable on this arm) collapses to the accumulator
    // step over the destructured field: one data case per element saved.
    Ident headField = ctx.headField().get(head.id().key());
    if (headField != null) {
      return accStep(ctx, new VarArg(headField), tail);
    }
    Sum sum = ctx.sum;
    Binder elemBinder = new Binder(ctx.elemBinder(), List.of(Rep.LIFTED), false);
    CaseE step = accStep(ctx, new VarArg(sum.fieldBinder().id()), tail);
    Alt dataAlt = new Alt("data", identOf(ctx.ctors(), sum.boxKey()), null,
        List.of(sum.fieldBinder()), step);
    // See Note [B3 Compiler Lowering Perf]: at most the data plus the
    // default alternative (no regrow on the element path).
    List<Alt> alts = new ArrayList<>(2);
    alts.add(dataAlt);
    if (sum.defaultRhs() != null) {
      alts.add(new Alt("default", null, null, List.of(),
          spliceDefault(sum.defaultRhs(), head, ctx)));
    }
    return new CaseE(new App(head.id(), List.of()), elemBinder, sum.elemAltType(),
        List.copyOf(alts));
  }

  /** Map shape: the head is a proven total word; no box is allocated. */
  private static Expr mapElem(Arg w, List<Arg> tail, Ctx ctx) {
    if (ctx.sum.defaultRhs() != null) {
      throw refuse("mapped shape with an element default");
    }
    return accStep(ctx, w, tail);
  }

  /** Rebuild the strict accumulator update with fused values (B3: any of the three lanes). */
  private static CaseE accStep(Ctx ctx, Arg value, List<Arg> tail) {
    Rep lane = ctx.sum.lane();
    Binder next = new Binder(ctx.accNext(), List.of(lane), false);
    Op stepOp = new Op("primop", ctx.sum.plusOp(), null, null, null, null, null);
    List<Arg> call = new ArrayList<>(tail.size() + 1);
    call.add(new VarArg(next.id()));
    call.addAll(tail);
    Expr recurse = new App(ctx.fused(), List.copyOf(call));
    return new CaseE(new OpE(stepOp, List.of(new VarArg(ctx.accFormal().id()), value),
        List.of(lane), null), next, ctx.sum.accAltType(),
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
  private static Expr spliceDefault(Expr e, VarArg headNode, Ctx ctx) {
    Sum sum = ctx.sum;
    // See Note [B3 Compiler Lowering Perf]: exactly the three or four
    // proven rename entries below (no regrow on the default path).
    Map<String, Arg> varSub = new LinkedHashMap<>(8);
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
      // See Note [B3 Compiler Lowering Perf]: presized to the proven
      // binding count (no regrow on the substitution path).
      List<Bind> binds = new ArrayList<>(l.binds().size());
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
      List<Alt> alts = new ArrayList<>(c.alts().size());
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
    // See Note [B3 Compiler Lowering Perf]: the sole caller only probes
    // membership, so the order-keeping linked set is a plain hash set
    // (no link maintenance; same elements, same refusals).
    Set<String> out = new HashSet<>();
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.args().isEmpty()) {
          out.add(a.fun().key());
        }
        List<Arg> args = a.args();
        for (int i = 0, n = args.size(); i < n; i++) {
          if (args.get(i) instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof ConE c) {
        List<Arg> args = c.args();
        for (int i = 0, n = args.size(); i < n; i++) {
          if (args.get(i) instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof OpE o) {
        List<Arg> args = o.args();
        for (int i = 0, n = args.size(); i < n; i++) {
          if (args.get(i) instanceof VarArg v) {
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
   * argument to scan). Single deque walk with indexed arg loops (see Note
   * [B3 misc single-pass occurrence gates]).
   */
  private static int countUses(Expr e, String key) {
    int n = 0;
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.fun().key().equals(key)) {
          n++;
        }
        n += countArgUses(a.args(), key);
      } else if (x instanceof ConE c) {
        n += countArgUses(c.args(), key);
      } else if (x instanceof OpE o) {
        n += countArgUses(o.args(), key);
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs cr) {
            n += countArgUses(cr.args(), key);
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

  /** Argument-position occurrences of {@code key} in one arg list. */
  private static int countArgUses(List<Arg> args, String key) {
    int n = 0;
    for (int i = 0, s = args.size(); i < s; i++) {
      Arg arg = args.get(i);
      if (arg instanceof VarArg v && v.id().key().equals(key)) {
        n++;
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
    // See Note [B3 Compiler Lowering Perf]: presized to the four proven
    // ident fields (fresh names allocate on every fused loop).
    Map<String, Object> m = new LinkedHashMap<>(8);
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
