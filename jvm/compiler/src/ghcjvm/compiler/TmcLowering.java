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
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/**
 * ISO-06 Tail Modulo Cons (TMC) destination-passing analysis (ADR 0013 §1).
 *
 * <p>Recognizes self-recursive {@code $direct} closures whose every
 * recursive self-call sits in evaluated tail-modulo-cons position:
 * {@code case self(args') of t -> Con(tag2ref, [headVal, t])} where
 * {@code headVal} is already bound before the call. Only this evaluated
 * shape is sound to loop: a lazy {@code let ys = self(...) in (:) y ys}
 * (the shape real GHC emits for {@code map}/{@code filter}, verified
 * against {@code .build/boot-archive/docs/GHC.Internal.List.jstg.json})
 * must keep its thunk, or termination on infinite streams
 * ({@code take 5 (map (+1) [1..])}) would change. The analyzed plan feeds
 * the {@code Codegen} loop emitter, which threads thread-local
 * {@code tmcHead}/{@code tmcPrev} {@code Con.TmcR2} links through ordinary
 * block transfers (zero explicit-stack frames per element) and seals the
 * spine with a single {@code VarHandle.storeStoreFence()} before return.
 *
 * <p>Wave 26A covers two evaluated families. The LIST family is the
 * strict-spine {@code (++)}/{@code append} shape (outer {@code alg} case
 * over a list formal, one 2-ref cons arm) plus strict {@code map} (head
 * bound by a {@code let} or a nested case before the call) and strict
 * {@code filter} (a guard case with a skip arm that tail-calls and a cons
 * arm that links). The COUNTER family is the strict {@code replicate}
 * shape (an {@code alg} outer case over a counter-derived scrutinee with
 * one spine arm; base cases may sit at the outer level or nested inside
 * the spine as EXIT leaves). Guard trees of self-call-free cases and
 * non-recursive lets may surround the evaluated call in either family;
 *
 * <p>Note [B3 TMC single-pass census]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The outer-arm self-call census runs once per alternative and is reused
 * for both the spine-arm election and the single-recursion audit below,
 * instead of re-walking the (largest) spine arm a second time. The walk
 * itself is unchanged ({@link #countSelfCalls}), so every claim/refusal is
 * bit-identical to the two-pass census; only the number of subtree walks
 * drops (one per outer alternative, observable via
 * {@link #drainAnalysisWalks}). Wide outer cases (dozens of base arms)
 * therefore analyze in linear time with no repeated spine re-walk.
 * every leaf is either a LINK leaf (evaluated call wrapped in the same
 * 2-ref cons), a SKIP leaf (bare self tail call, which takes the loop
 * backedge without linking), or an EXIT leaf (a recursion-free value
 * replayed verbatim to the seal). Next-state arguments are variables;
 * arm-scoped link parameters may be single references or single words
 * (word slots carry unboxed counters).
 *
 * <p>The rewrite is gated by {@code -Dghcjvm.codegen.tmc=false} (read
 * dynamically on every hook so harnesses can A/B both modes in one JVM)
 * and defaults to {@code true} (enabled at every backend opt level; the
 * driver default is {@code -O1}). When the gate is off, or when analysis
 * refuses, the legacy recursive lowering runs untouched. A {@code public
 * final} field is never mutated after publication: fresh cells link
 * through the package-owned non-final TMC tail slot and publish once via
 * {@link ghcjvm.rts.Con#tmcSeal}.
 */
public final class TmcLowering {
  private TmcLowering() {}

  /**
   * Master switch, on by default: {@code -Dghcjvm.codegen.tmc=false}
   * disables TMC loop lowering for claimed closures (clean A/B
   * diagnostics, including manual {@code -O0} runs). Read dynamically on
   * every hook so tests can toggle both modes in one JVM.
   */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty("ghcjvm.codegen.tmc", "true"));
  }

  /** Loop family: LIST scrutinizes a list formal; COUNTER iterates a counter. */
  public enum Kind {
    LIST,
    COUNTER
  }

  /**
   * Classified spine template: the spine arm with every leaf resolved to a
   * LINK leaf (evaluated self-call wrapped in the same 2-ref cons, lowered
   * to the link-block jump), a SKIP leaf (bare self tail call, lowered to
   * the loop-backedge jump without linking), or an EXIT leaf (a
   * recursion-free value replayed verbatim to the seal block). Interior
   * nodes are replayed verbatim: {@link SLet} binds are non-recursive and
   * self-call-free, and {@link SCase} scrutinees are self-call-free, so
   * replay preserves evaluation order and laziness exactly (lets stay
   * lazy, guard cases still force their scrutinee on the same path).
   */
  public sealed interface Spine permits Spine.SLet, Spine.SCase, Spine.SLink, Spine.SSkip,
      Spine.SExit {
    /** Non-recursive let prefix; binds are self-call-free and replayed lazily. */
    record SLet(List<Bind> binds, Spine body) implements Spine {}
    /** Guard case with a self-call-free scrutinee; alternatives replayed. */
    record SCase(Expr scrut, Binder binder, AltType altType, List<SAlt> alts) implements Spine {}
    /** Evaluated-call cons leaf: the emitter jumps to the link block. */
    record SLink() implements Spine {}
    /** Bare tail-call leaf: the emitter jumps to the loop block.
     * {@code carriedNext} is the next state for the carried (non-void)
     * formals, in carried order. */
    record SSkip(List<Arg> carriedNext) implements Spine {}
    /** Recursion-free exit leaf (e.g. a counter base case nested inside the
     * spine): replayed verbatim, the value flows to the seal block through
     * the ordinary arm continuation. Never a bare closure. */
    record SExit(Expr value) implements Spine {}
  }

  /** One classified guard-case alternative (not itself a spine node). */
  public record SAlt(String c, Ident con, Lit lit, List<Binder> binders, Spine body) {}

  /**
   * A vetted tail-modulo-cons loop plan. All JSTG fragments are borrowed
   * from the analyzed closure (no synthesis except the loop plumbing the
   * emitter owns): {@code headBinds} are the spine-path let bindings in
   * order, {@code nextArgs} select the next loop state for LINK leaves,
   * {@code outerAlts} are the outer alternatives with the single spine
   * arm at {@code spineIndex} (replayed with {@code spine} substituted),
   * and the remaining arms are the untouched recursion-free base cases.
   */
  public record Plan(
      /* Key of the recursive closure (self-call target). */
      String selfKey,
      /* Formals of the recursive closure, in order. */
      List<Binder> formals,
      /* Index into {@link #formals} of the scrutinized list formal (-1 for COUNTER). */
      int listFormalIndex,
      /* Loop family (LIST or COUNTER). */
      Kind kind,
      /* Identity of the 0-word 2-ref constructor (e.g. {@code (:)}). */
      Ident consId,
      /* Key of the 0-word 2-ref constructor (e.g. {@code (:)}). */
      String consKey,
      /* Binders of the spine arm (cons-alt binders for LIST). */
      List<Binder> consBinders,
      /* Case binder of the outer case. */
      Binder outerBinder,
      /* Alternative type of the outer case. */
      AltType outerAltType,
      /* Original outer alternatives, in source order (spine arm included). */
      List<Alt> outerAlts,
      /* Index into {@link #outerAlts} of the single spine arm. */
      int spineIndex,
      /* Non-recursive outer alternatives (base cases), in source order. */
      List<Alt> baseAlts,
      /* Spine-path let bindings, outermost first. */
      List<Bind> headBinds,
      /* Key of the already-bound head variable stored into {@code r0}. */
      String headVarKey,
      /* Key of the tail binder receiving the evaluated recursive result. */
      String tailVarKey,
      /* Formal-aligned next-state arguments shared by every LINK leaf. */
      List<Arg> nextArgs,
      /* Arm-scoped variables the link block must carry (ordered, unique). */
      List<Ident> slotVars,
      /* Classified spine template of the spine arm. */
      Spine spine,
      /* Every binder bound inside {@link #spine} (lets, guard binders). */
      List<Binder> treeBinders,
      /* Scrutinee replayed at the loop head (tick-stripped). */
      Expr outerScrut) {}

  /** Analysis outcome: claimed plan or fail-closed refusal reason. */
  public record Decision(boolean claimed, String reason, Plan plan) {}

  /**
   * Note [W278 TMC cons shapes & explicit-stack safe points]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Builder constructors classify by non-void lanes: a list cons is
   * exactly zero words and two references ({@code (:)}); a tree-style
   * builder cons carries three or more references and zero words.
   * Only the list shape is claimed today ({@link #isSupportedCons}):
   * the loop emitter seals a 2-ref link, so multi-ref tree conses
   * fail closed to the legacy lowering until a multi-ref seal exists
   * -- classification never widens a claim. Every LINK leaf (cons
   * link backedge) and SKIP leaf (bare tail-call backedge) is an
   * explicit-stack safe point (INV-STACK-004): control may bounce to
   * the explicit Haskell stack there, so a claimed spine must count
   * them ({@link SafePointAudit}) and a LINK implies the single
   * {@code storeStoreFence} seal before return. EXIT leaves and base
   * alternatives are the only ways out of the loop; a spine with
   * neither a LINK nor an exit/base cannot seal.
   */
  public enum ConsShape {
    /** Zero words, exactly two refs: the supported list cons. */
    LIST_2REF,
    /** Zero words, three or more refs: a tree-style builder cons. */
    TREE_MULTIREF,
    /** Any word lane, fewer refs, or a missing/malformed constructor. */
    OTHER
  }

  /** Classify a constructor's field lanes (void fields occupy no lane). */
  public static ConsShape consShape(Constructor kc) {
    if (kc == null || kc.fieldReps() == null) {
      return ConsShape.OTHER;
    }
    int words = 0;
    int refs = 0;
    for (Rep r : kc.fieldReps()) {
      if (r.isVoid()) {
        continue;
      }
      if (r.isRef()) {
        refs++;
      } else {
        words++;
      }
    }
    if (words != 0) {
      return ConsShape.OTHER;
    }
    if (refs == 2) {
      return ConsShape.LIST_2REF;
    }
    return refs >= 3 ? ConsShape.TREE_MULTIREF : ConsShape.OTHER;
  }

  /** True only for the list cons the loop emitter can seal today. */
  public static boolean isSupportedCons(Constructor kc) {
    return consShape(kc) == ConsShape.LIST_2REF;
  }

  /**
   * Note [W279 binary-constructor wraps]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A tail-modulo-wrap leaf is a constructor application carrying the
   * evaluated recursive result in exactly one field (the hole); every
   * other field is a variable bound before the call. The list cons
   * {@code (x : _)} is the 2-ref case (hole at index 1, head sibling
   * first); {@code Node} (binary-trees) and ref-only {@code Bin}
   * (rb-tree-map) are the multi-ref cases (hole in either subtree
   * field). Recognition is emitter-independent: {@link #isBinaryWrap}
   * marks the recognized {@code Node}/{@code Bin}/cons family, while
   * {@link #isEmitterSupportedWrap} stays exactly the 2-ref seal the
   * loop emitter can lay out. A word-lane sibling (e.g. a {@code Bin}
   * size field) classifies the wrap but is neither binary nor
   * emitter-supported. Missing manifests, field-count mismatches,
   * literal siblings, duplicate siblings, and zero/multiple holes
   * refuse: {@code decide} claims only emitter-supported wraps and
   * refuses recognized tree wraps at the claim boundary until a
   * multi-ref seal exists.
   */
  public record WrapShape(
      String conKey, int fieldCount, int holeIndex, ConsShape shape,
      int wordSiblings, List<String> siblingKeys) {}

  /**
   * Note [Unboxed wrap classification]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #classifyWrapOrNull} is the hot core of {@link #classifyWrap}:
   * it runs on every LINK leaf of every candidate spine, so it allocates
   * no field-rep copy, no sibling hash set (sibling counts are the
   * constructor arity, so a linear {@code contains} scan is exact), and
   * no {@code Optional} box on refusal -- {@code null} is the refusal
   * sentinel and every malformed shape returns it at exactly the check
   * that previously returned {@code Optional.empty()}, so claim/refusal
   * decisions (and their ordering) are bit-identical. The public
   * {@link #classifyWrap} keeps its {@code Optional} contract for
   * analysis-only callers by delegating; internal decision code uses
   * the unboxed core directly.
   */
  public static WrapShape classifyWrapOrNull(ConE ce, String tailKey, Constructor kc) {
    if (ce == null || ce.con() == null || ce.args() == null || kc == null
        || kc.fieldReps() == null || tailKey == null || tailKey.isEmpty()) {
      return null;
    }
    int fieldCount = 0;
    for (Rep r : kc.fieldReps()) {
      if (r != null && !r.isVoid()) {
        fieldCount++;
      }
    }
    if (fieldCount == 0 || fieldCount != ce.args().size()) {
      return null;
    }
    int hole = -1;
    int wordSiblings = 0;
    int repPos = 0;
    List<String> siblings = new ArrayList<>(fieldCount);
    for (int i = 0; i < ce.args().size(); i++) {
      if (!(ce.args().get(i) instanceof VarArg v) || v.id() == null) {
        return null;
      }
      // Advance to the i-th non-void field lane without copying the table.
      Rep field = null;
      while (repPos < kc.fieldReps().size()) {
        Rep r = kc.fieldReps().get(repPos++);
        if (r != null && !r.isVoid()) {
          field = r;
          break;
        }
      }
      String key = v.id().key();
      if (key.equals(tailKey)) {
        if (hole >= 0) {
          return null;
        }
        hole = i;
        continue;
      }
      if (siblings.contains(key)) {
        return null;
      }
      siblings.add(key);
      if (!field.isRef()) {
        wordSiblings++;
      }
    }
    if (hole < 0) {
      return null;
    }
    return new WrapShape(ce.con().key(), ce.args().size(), hole,
        consShape(kc), wordSiblings, List.copyOf(siblings));
  }

  /** Classify one modulo-wrap application; empty on every malformed shape. */
  public static Optional<WrapShape> classifyWrap(ConE ce, String tailKey, Constructor kc) {
    return Optional.ofNullable(classifyWrapOrNull(ce, tailKey, kc));
  }

  /** True for a recognized cons/Node/Bin wrap (no word-lane siblings). */
  public static boolean isBinaryWrap(WrapShape w) {
    return w != null && w.shape() != ConsShape.OTHER && w.fieldCount() >= 2
        && w.wordSiblings() == 0;
  }

  /** True only for the 2-ref cons seal the loop emitter can emit today. */
  public static boolean isEmitterSupportedWrap(WrapShape w) {
    return w != null && w.shape() == ConsShape.LIST_2REF && w.holeIndex() == 1
        && w.wordSiblings() == 0;
  }

  /**
   * Note [W280 balanced-tree accumulation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A balanced-tree accumulator ({@code binary-trees} {@code Node},
   * {@code rb-tree-map} ref-only {@code Bin}) is a zero-word wrap with
   * three or more reference fields, no word-lane sibling (a word size
   * field computed from the recursive result is not bound before the
   * call and refuses), and exactly one subtree hole. {@link
   * #analyzeAccumulation} runs the full spine classification in
   * tree-allowing mode -- uniform wrap constructor, hole index, and
   * sibling variables across every LINK leaf, every sibling bound
   * before the evaluated self-call, single recursion, sealable base or
   * EXIT leaf -- and reports the vetted plan plus its {@link WrapShape}.
   * {@code emitterSealable} stays exactly {@link #isEmitterSupportedWrap}:
   * {@code Codegen} emits only the 2-ref {@code TmcR2} seal today, so
   * {@link #decide} still refuses tree wraps at the claim boundary and
   * tree accumulations keep the legacy lowering until a multi-ref seal
   * exists. Recognition is nevertheless Pap-relevant downstream: a
   * saturated chained application over a recognized accumulation needs
   * no temporary heap {@code Pap} (see {@code PapSpecializer}'s chained
   * opaque-Pap verdict).
   */
  public static boolean isBalancedTreeWrap(WrapShape w) {
    return w != null && w.shape() == ConsShape.TREE_MULTIREF && w.wordSiblings() == 0
        && w.fieldCount() >= 3;
  }

  /** A vetted accumulation plan, its wrap shape, and the emitter-seal verdict. */
  public record Accumulation(Plan plan, WrapShape wrap, boolean emitterSealable) {}

  /**
   * Tree-allowing accumulation analysis (see Note [W280 balanced-tree
   * accumulation]): empty on every refusal {@link #decide} would make,
   * plus word-sibling wraps and cross-leaf sibling disagreement.
   * Fail-closed on null coordinates.
   */
  public static Optional<Accumulation> analyzeAccumulation(
      Ident self, Closure cl, Map<String, Constructor> constructors) {
    if (self == null || cl == null || constructors == null) {
      return Optional.empty();
    }
    InnerResult in = decideInner(self, cl, constructors, true);
    noteAnalysis(in.decision().claimed());
    if (!in.decision().claimed()) {
      return Optional.empty();
    }
    return Optional.of(new Accumulation(in.decision().plan(), in.wrap(),
        isEmitterSupportedWrap(in.wrap())));
  }

  /**
   * Note [W281 nested TMC constructors]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A nested wrap binds the inner constructor cell in a let after the
   * evaluated self-call and stores it in one field of the outer
   * constructor: {@code let cell = Inner(sibs, res) in Outer(sibs, cell)}
   * -- the {@code (:)}-pair unroll {@code (:) h2 ((:) h res)}, a
   * {@code Map} {@code Bin} whose subtree is a cons cell, or a
   * {@code Bin}-in-{@code Bin} subtree. JSTG constructor fields are
   * atoms, so the let is the only IR-representable nesting; a
   * pre-bound inner cell cannot carry the hole. {@link
   * #classifyNestedWrap} is emitter-independent recognition (exactly
   * one let bind, hole inside the inner cell only, every other leaf a
   * variable, no duplicate siblings, manifests for both constructors);
   * {@link #analyzeNestedAccumulation} additionally requires every
   * sibling bound before the evaluated call and one uniform
   * outer/inner/hole-path/sibling shape across all LINK leaves.
   * {@code Codegen} seals only a single 2-ref link today, so nested
   * accumulations stay analysis-only ({@code emitterSealable} false)
   * and {@link #decide} still refuses them at the claim boundary;
   * recognition is Pap-relevant downstream: a saturated unrolled
   * application over a nested accumulation needs no intermediate heap
   * {@code Pap}. A word-lane leaf sibling (e.g. a {@code Bin} size
   * field) classifies but is neither nested-binary nor supported.
   */
  public record NestedWrap(
      String outerKey, String innerKey, int outerFieldCount, int innerFieldCount,
      List<Integer> holePath, ConsShape outerShape, ConsShape innerShape,
      int wordSiblings, List<String> siblingKeys) {}

  /** Recognized nested wraps only: both constructors binary, no word siblings. */
  public static boolean isNestedBinaryWrap(NestedWrap w) {
    return w != null && w.outerShape() != ConsShape.OTHER && w.innerShape() != ConsShape.OTHER
        && w.outerFieldCount() >= 2 && w.innerFieldCount() >= 2 && w.wordSiblings() == 0;
  }

  /** True only for the {@code (:)} pair unroll: 2-ref outer hole@1, 2-ref inner hole@1. */
  public static boolean isNestedEmitterSupportedWrap(NestedWrap w) {
    return w != null && w.outerShape() == ConsShape.LIST_2REF && w.innerShape() == ConsShape.LIST_2REF
        && w.holePath().equals(List.of(1, 1)) && w.wordSiblings() == 0;
  }

  private static List<Rep> nonVoidReps(Constructor kc) {
    if (kc == null || kc.fieldReps() == null) {
      return null;
    }
    List<Rep> fields = new ArrayList<>();
    for (Rep r : kc.fieldReps()) {
      if (r != null && !r.isVoid()) {
        fields.add(r);
      }
    }
    return fields;
  }

  /** Classify one let-nested wrap expression; empty on every malformed shape. */
  public static Optional<NestedWrap> classifyNestedWrap(
      Expr wrapped, String tailKey, Map<String, Constructor> constructors) {
    if (wrapped == null || tailKey == null || tailKey.isEmpty() || constructors == null) {
      return Optional.empty();
    }
    Expr u = unwrapTicks(wrapped);
    if (!(u instanceof LetE let) || let.rec() || let.binds() == null || let.binds().size() != 1) {
      return Optional.empty();
    }
    Bind bind = let.binds().get(0);
    if (bind.binder() == null || bind.binder().id() == null
        || !(bind.rhs() instanceof ConRhs inner) || inner.con() == null
        || inner.args() == null || inner.args().isEmpty()) {
      return Optional.empty();
    }
    if (!(unwrapTicks(let.body()) instanceof ConE outer) || outer.con() == null
        || outer.args() == null || outer.args().isEmpty()) {
      return Optional.empty();
    }
    Constructor outerKc = constructors.get(outer.con().key());
    Constructor innerKc = constructors.get(inner.con().key());
    List<Rep> outerReps = nonVoidReps(outerKc);
    List<Rep> innerReps = nonVoidReps(innerKc);
    if (outerReps == null || innerReps == null || outerReps.isEmpty() || innerReps.isEmpty()
        || outerReps.size() != outer.args().size() || innerReps.size() != inner.args().size()) {
      return Optional.empty();
    }
    String cellKey = bind.binder().id().key();
    int outerHoleField = -1;
    int holeInner = -1;
    int wordSiblings = 0;
    List<String> siblings = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    for (int i = 0; i < outer.args().size(); i++) {
      if (!(outer.args().get(i) instanceof VarArg ov) || ov.id() == null) {
        return Optional.empty();
      }
      String key = ov.id().key();
      if (key.equals(cellKey)) {
        if (outerHoleField >= 0) {
          return Optional.empty();
        }
        outerHoleField = i;
        if (!outerReps.get(i).isRef()) {
          wordSiblings++;
        }
        for (int j = 0; j < inner.args().size(); j++) {
          if (!(inner.args().get(j) instanceof VarArg iv) || iv.id() == null) {
            return Optional.empty();
          }
          String ikey = iv.id().key();
          if (ikey.equals(tailKey)) {
            if (holeInner >= 0) {
              return Optional.empty();
            }
            holeInner = j;
            continue;
          }
          if (ikey.equals(cellKey) || !seen.add(ikey)) {
            return Optional.empty();
          }
          siblings.add(ikey);
          if (!innerReps.get(j).isRef()) {
            wordSiblings++;
          }
        }
        continue;
      }
      if (key.equals(tailKey) || key.equals(cellKey) || !seen.add(key)) {
        return Optional.empty();
      }
      siblings.add(key);
      if (!outerReps.get(i).isRef()) {
        wordSiblings++;
      }
    }
    if (outerHoleField < 0 || holeInner < 0) {
      return Optional.empty();
    }
    return Optional.of(new NestedWrap(outer.con().key(), inner.con().key(), outer.args().size(),
        inner.args().size(), List.of(outerHoleField, holeInner), consShape(outerKc),
        consShape(innerKc), wordSiblings, List.copyOf(siblings)));
  }

  /**
   * Note [W282 chained TMC wraps]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #classifyNestedWrap} stops at depth two. A chained wrap
   * nests any number of constructor cells through successive
   * single-bind lets -- {@code let c1 = Inner(sibs, res) in let c2 =
   * Mid(sibs, c1) in Outer(sibs, c2)} -- the {@code (:)} triple
   * unroll or {@code Bin}-over-{@code (:)}-over-{@code Bin} shape.
   * {@link #classifyChainedWrap} walks the let chain innermost-first
   * and reports outer-first constructor keys, hole path, and shapes:
   * the tail variable occurs exactly once, in the innermost cell
   * only; each intermediate cell occurs exactly once, in the next
   * level out; every other leaf is a distinct variable sibling.
   * Recognition is analysis-only like the depth-2 case ({@code
   * Codegen} seals one 2-ref link today), and Pap-relevant
   * downstream: a lane-exact saturated chain-application over a
   * chained accumulation needs no intermediate heap {@code Pap} (see
   * {@code PapSpecializer}'s lane-chain verdict). A word-lane sibling
   * classifies but is neither chained-binary nor supported.
   */
  public record ChainedWrap(
      List<String> conKeys, List<Integer> holePath, List<ConsShape> shapes,
      int wordSiblings, List<String> siblingKeys) {}

  /** Recognized chained wraps only: every level binary-shaped, no word siblings. */
  public static boolean isChainedBinaryWrap(ChainedWrap w) {
    if (w == null || w.wordSiblings() != 0 || w.conKeys().size() < 2) {
      return false;
    }
    for (ConsShape s : w.shapes()) {
      if (s == ConsShape.OTHER) {
        return false;
      }
    }
    return true;
  }

  /** True only for the all-{@code (:)} unroll: every level 2-ref with hole@1. */
  public static boolean isChainedEmitterSupportedWrap(ChainedWrap w) {
    if (!isChainedBinaryWrap(w)) {
      return false;
    }
    for (int i = 0; i < w.shapes().size(); i++) {
      if (w.shapes().get(i) != ConsShape.LIST_2REF || w.holePath().get(i) != 1) {
        return false;
      }
    }
    return true;
  }

  /** Classify one let-chained wrap expression; empty on every malformed shape. */
  public static Optional<ChainedWrap> classifyChainedWrap(
      Expr wrapped, String tailKey, Map<String, Constructor> constructors) {
    if (wrapped == null || tailKey == null || tailKey.isEmpty() || constructors == null) {
      return Optional.empty();
    }
    // levels innermost-first: each let bind, then the final constructor
    List<ConE> conses = new ArrayList<>();
    List<String> cells = new ArrayList<>();
    Expr cur = unwrapTicks(wrapped);
    while (cur instanceof LetE let) {
      if (let.rec() || let.binds() == null || let.binds().size() != 1) {
        return Optional.empty();
      }
      Bind bind = let.binds().get(0);
      if (bind.binder() == null || bind.binder().id() == null
          || !(bind.rhs() instanceof ConRhs rhs) || rhs.con() == null || rhs.args() == null) {
        return Optional.empty();
      }
      cells.add(bind.binder().id().key());
      conses.add(new ConE(rhs.con(), rhs.args(), null));
      cur = unwrapTicks(let.body());
    }
    if (!(cur instanceof ConE outer) || outer.con() == null || cells.isEmpty()) {
      return Optional.empty();
    }
    conses.add(outer);
    int levels = conses.size();
    List<List<String>> keys = new ArrayList<>();
    List<List<Rep>> reps = new ArrayList<>();
    for (ConE ce : conses) {
      List<Rep> fields = nonVoidReps(constructors.get(ce.con().key()));
      if (fields == null || fields.isEmpty() || ce.args() == null
          || fields.size() != ce.args().size()) {
        return Optional.empty();
      }
      List<String> ks = new ArrayList<>();
      for (Arg arg : ce.args()) {
        if (!(arg instanceof VarArg v) || v.id() == null) {
          return Optional.empty();
        }
        ks.add(v.id().key());
      }
      keys.add(ks);
      reps.add(fields);
    }
    // hole path innermost-first: tail in level 0, cell i in level i+1
    List<Integer> holeInnerFirst = new ArrayList<>();
    int wordSiblings = 0;
    Set<String> seen = new HashSet<>();
    for (int lvl = 0; lvl < levels; lvl++) {
      String holeKey = lvl == 0 ? tailKey : cells.get(lvl - 1);
      int hole = -1;
      for (int i = 0; i < keys.get(lvl).size(); i++) {
        String key = keys.get(lvl).get(i);
        if (key.equals(holeKey)) {
          if (hole >= 0) {
            return Optional.empty();
          }
          hole = i;
          if (!reps.get(lvl).get(i).isRef()) {
            wordSiblings++;
          }
          continue;
        }
        if (key.equals(tailKey) || cells.contains(key)) {
          return Optional.empty();
        }
        if (!seen.add(key)) {
          return Optional.empty();
        }
        if (!reps.get(lvl).get(i).isRef()) {
          wordSiblings++;
        }
      }
      if (hole < 0) {
        return Optional.empty();
      }
      holeInnerFirst.add(hole);
    }
    List<String> conKeys = new ArrayList<>();
    List<ConsShape> shapes = new ArrayList<>();
    List<Integer> holePath = new ArrayList<>();
    for (int lvl = levels - 1; lvl >= 0; lvl--) {
      conKeys.add(conses.get(lvl).con().key());
      shapes.add(consShape(constructors.get(conses.get(lvl).con().key())));
      holePath.add(holeInnerFirst.get(lvl));
    }
    // siblings collected innermost-first; report outer-first field order
    List<String> outerSiblings = new ArrayList<>();
    for (int lvl = levels - 1; lvl >= 0; lvl--) {
      String holeKey = lvl == 0 ? tailKey : cells.get(lvl - 1);
      for (String key : keys.get(lvl)) {
        if (!key.equals(holeKey)) {
          outerSiblings.add(key);
        }
      }
    }
    return Optional.of(new ChainedWrap(List.copyOf(conKeys), List.copyOf(holePath),
        List.copyOf(shapes), wordSiblings, List.copyOf(outerSiblings)));
  }

  /**
   * Note [W287 strict-frames TMC]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A framed wrap reaches the emitter-supported cons through one or
   * more strict single-field wrapper frames on either side of the
   * cons cell: {@code let c = (:) h t in F c} (outer frames),
   * {@code let w = F t in (:) h w} (inner frame around the hole), or
   * both. A frame is strict and linear by construction: its manifest
   * has exactly one non-void field, its sole argument is the next cell
   * (or the tail, innermost), and every cell binder is distinct from
   * the tail, every sibling, and every other cell (aliasing guard --
   * a frame binder named after the tail or a sibling refuses, as does
   * a duplicated cell bind or a sibling that is itself a cell).
   * {@link #classifyFramedWrap} peels outer frames through the let
   * cell table, then resolves the core cons fields (hole direct or
   * through one inner frame chain ending at the tail). Recognition
   * is analysis-only like nested/chained wraps: {@code Codegen} seals
   * one bare 2-ref link today, so {@link #decide} still refuses framed
   * wraps at the claim boundary and {@code emitterSealable} is false;
   * downstream Pap-free verdicts may use the uniform framed shape
   * from {@link #analyzeFramedAccumulation}. A word-lane frame field
   * or cons sibling classifies but is neither framed-binary nor
   * supported. Plain (frameless) wraps refuse here: they belong to
   * {@link #classifyWrap}.
   */
  public record FramedWrap(
      String consKey, List<String> frameKeys, int holeIndex, boolean holeThroughFrame,
      ConsShape consShape, int wordSiblings, List<String> siblingKeys) {}

  /** Recognized framed wraps only: binary cons, at least one frame, no word lanes. */
  public static boolean isFramedBinaryWrap(FramedWrap w) {
    return w != null && w.consShape() != ConsShape.OTHER && !w.frameKeys().isEmpty()
        && w.wordSiblings() == 0;
  }

  /** True only for frames around the 2-ref cons hole@1 with no word lanes. */
  public static boolean isFramedEmitterSupportedWrap(FramedWrap w) {
    return isFramedBinaryWrap(w) && w.consShape() == ConsShape.LIST_2REF
        && w.holeIndex() == 1;
  }

  /** Classify one strict-framed wrap expression; empty on every malformed shape. */
  public static Optional<FramedWrap> classifyFramedWrap(
      Expr wrapped, String tailKey, Map<String, Constructor> constructors) {
    if (wrapped == null || tailKey == null || tailKey.isEmpty() || constructors == null) {
      return Optional.empty();
    }
    // Cell table from the non-recursive ConRhs let prefix. Duplicate
    // cell keys (aliasing) and a cell named after the tail refuse.
    Map<String, ConRhs> cells = new LinkedHashMap<>();
    Expr cur = unwrapTicks(wrapped);
    while (cur instanceof LetE let) {
      if (let.rec() || let.binds() == null || let.binds().isEmpty()) {
        return Optional.empty();
      }
      for (Bind bnd : let.binds()) {
        if (bnd.binder() == null || bnd.binder().id() == null
            || !(bnd.rhs() instanceof ConRhs rhs) || rhs.con() == null || rhs.args() == null) {
          return Optional.empty();
        }
        String ck = bnd.binder().id().key();
        if (ck.equals(tailKey) || cells.putIfAbsent(ck, rhs) != null) {
          return Optional.empty();
        }
      }
      cur = unwrapTicks(let.body());
    }
    if (!(cur instanceof ConE top) || top.con() == null || top.args() == null
        || top.args().isEmpty()) {
      return Optional.empty();
    }
    // Peel outer frames (outermost first): a 1-field constructor whose
    // sole argument is a let cell. The peel stops at the core cons.
    List<String> frames = new ArrayList<>();
    int wordSiblings = 0;
    ConE core = top;
    while (true) {
      List<Rep> reps = nonVoidReps(constructors.get(core.con().key()));
      if (reps == null || reps.isEmpty()) {
        return Optional.empty();
      }
      if (reps.size() == 1 && core.args().size() == 1
          && core.args().get(0) instanceof VarArg only && only.id() != null
          && cells.containsKey(only.id().key())) {
        ConRhs cellRhs = cells.get(only.id().key());
        frames.add(core.con().key());
        if (!reps.get(0).isRef()) {
          wordSiblings++;
        }
        core = new ConE(cellRhs.con(), cellRhs.args(), null);
        continue;
      }
      break;
    }
    List<Rep> coreReps = nonVoidReps(constructors.get(core.con().key()));
    if (coreReps == null || coreReps.size() != core.args().size()) {
      return Optional.empty();
    }
    int hole = -1;
    boolean holeThrough = false;
    List<String> siblings = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    for (int i = 0; i < core.args().size(); i++) {
      if (!(core.args().get(i) instanceof VarArg v) || v.id() == null) {
        return Optional.empty();
      }
      String key = v.id().key();
      if (key.equals(tailKey)) {
        if (hole >= 0) {
          return Optional.empty();
        }
        hole = i;
        continue;
      }
      // Inner frame chain: cell(s) of 1-field wrappers around the tail.
      String resolved = key;
      List<String> innerFrames = new ArrayList<>();
      Set<String> innerSeen = new HashSet<>();
      boolean viaFrame = false;
      while (cells.containsKey(resolved)) {
        if (!innerSeen.add(resolved)) {
          return Optional.empty();
        }
        ConRhs cellRhs = cells.get(resolved);
        List<Rep> fr = nonVoidReps(constructors.get(cellRhs.con().key()));
        if (fr == null || fr.size() != 1 || cellRhs.args().size() != 1
            || !(cellRhs.args().get(0) instanceof VarArg fv) || fv.id() == null) {
          return Optional.empty();
        }
        innerFrames.add(cellRhs.con().key());
        if (!fr.get(0).isRef()) {
          wordSiblings++;
        }
        viaFrame = true;
        resolved = fv.id().key();
      }
      if (viaFrame && resolved.equals(tailKey)) {
        if (hole >= 0) {
          return Optional.empty();
        }
        hole = i;
        holeThrough = true;
        frames.addAll(innerFrames);
        continue;
      }
      if (viaFrame || cells.containsKey(key) || key.equals(tailKey) || !seen.add(key)) {
        return Optional.empty();
      }
      siblings.add(key);
      if (!coreReps.get(i).isRef()) {
        wordSiblings++;
      }
    }
    if (hole < 0 || frames.isEmpty()) {
      return Optional.empty();
    }
    return Optional.of(new FramedWrap(core.con().key(), List.copyOf(frames), hole,
        holeThrough, consShape(constructors.get(core.con().key())), wordSiblings,
        List.copyOf(siblings)));
  }

  /** A vetted framed accumulation: uniform framed wrap, leaf census, seal verdict. */
  public record FramedAccumulation(
      String selfKey, FramedWrap wrap, int links, int skips, int exits,
      String headVarKey, boolean emitterSealable) {}

  /** Mutable framed-accumulation census (see {@link #analyzeFramedAccumulation}). */
  private static final class FramedCtx {
    FramedWrap wrap;
    int links;
    int skips;
    int exits;
    boolean failed;
  }

  /**
   * Framed-accumulation analysis (see Note [W287 strict-frames TMC]):
   * empty on every refusal {@link #decide} would make, plus non-uniform
   * framed wraps, unbound siblings, word-lane frames, and
   * multi-recursion spines. Fail-closed on nulls.
   */
  public static Optional<FramedAccumulation> analyzeFramedAccumulation(
      Ident self, Closure cl, Map<String, Constructor> constructors) {
    if (self == null || cl == null || constructors == null || cl.args() == null
        || cl.args().isEmpty()) {
      return Optional.empty();
    }
    String selfKey = self.key();
    Expr body = unwrapTicks(cl.body());
    if (!(body instanceof CaseE outer) || !"alg".equals(outer.altType().t())
        || outer.alts() == null || outer.alts().isEmpty()) {
      return Optional.empty();
    }
    int spineIndex = -1;
    int totalCalls = 0;
    for (int i = 0; i < outer.alts().size(); i++) {
      int n = countSelfCalls(outer.alts().get(i).rhs(), selfKey);
      totalCalls += n;
      if (n > 0) {
        if (spineIndex >= 0) {
          return Optional.empty();
        }
        spineIndex = i;
      }
    }
    if (spineIndex < 0) {
      return Optional.empty();
    }
    Alt spineArm = outer.alts().get(spineIndex);
    Set<String> bound = new HashSet<>();
    for (Binder b : cl.args()) {
      bound.add(b.id().key());
    }
    if (spineArm.binders() != null) {
      for (Binder b : spineArm.binders()) {
        if (!bound.add(b.id().key())) {
          return Optional.empty();
        }
      }
    }
    if (outer.binder() != null && !bound.add(outer.binder().id().key())) {
      return Optional.empty();
    }
    FramedCtx ctx = new FramedCtx();
    classifyFramedSpine(spineArm.rhs(), selfKey, cl.args(), bound, constructors, ctx);
    if (ctx.failed || ctx.links < 1 || totalCalls != ctx.links + ctx.skips
        || (outer.alts().size() < 2 && ctx.exits == 0) || ctx.wrap == null
        || !isFramedBinaryWrap(ctx.wrap)) {
      return Optional.empty();
    }
    String head = ctx.wrap.siblingKeys().isEmpty() ? null : ctx.wrap.siblingKeys().get(0);
    noteAnalysis(false);
    return Optional.of(new FramedAccumulation(selfKey, ctx.wrap, ctx.links, ctx.skips,
        ctx.exits, head, false));
  }

  private static void classifyFramedSpine(
      Expr e, String selfKey, List<Binder> formals, Set<String> bound,
      Map<String, Constructor> constructors, FramedCtx ctx) {
    if (ctx.failed) {
      return;
    }
    Expr u = unwrapTicks(e);
    if (u instanceof LetE let) {
      if (let.rec() || let.binds() == null) {
        ctx.failed = true;
        return;
      }
      for (Bind b : let.binds()) {
        if (countBindSelfCalls(b, selfKey) != 0 || !bound.add(b.binder().id().key())) {
          ctx.failed = true;
          return;
        }
      }
      classifyFramedSpine(let.body(), selfKey, formals, bound, constructors, ctx);
      return;
    }
    if (u instanceof CaseE c) {
      Expr s = unwrapTicks(c.scrut());
      if (s instanceof App app && !app.args().isEmpty() && app.fun().key().equals(selfKey)) {
        classifyFramedLink(c, app, selfKey, formals, bound, constructors, ctx);
        return;
      }
      if (countSelfCalls(s, selfKey) != 0 || c.alts() == null || c.alts().isEmpty()) {
        ctx.failed = true;
        return;
      }
      for (Alt a : c.alts()) {
        Set<String> inner = new HashSet<>(bound);
        if (a.binders() != null) {
          for (Binder b : a.binders()) {
            if (!inner.add(b.id().key())) {
              ctx.failed = true;
              return;
            }
          }
        }
        if (c.binder() != null && !inner.add(c.binder().id().key())) {
          ctx.failed = true;
          return;
        }
        classifyFramedSpine(a.rhs(), selfKey, formals, inner, constructors, ctx);
        if (ctx.failed) {
          return;
        }
      }
      return;
    }
    if (u instanceof App app && app.fun() != null && app.fun().key().equals(selfKey)) {
      if (app.args() == null || app.args().size() != formals.size()) {
        ctx.failed = true;
        return;
      }
      for (int i = 0; i < app.args().size(); i++) {
        Binder f = formals.get(i);
        if (!f.reps().isEmpty() && !(f.reps().size() == 1 && f.reps().get(0).isVoid())) {
          if (!(app.args().get(i) instanceof VarArg v) || !bound.contains(v.id().key())) {
            ctx.failed = true;
            return;
          }
        }
      }
      ctx.skips++;
      return;
    }
    if (countSelfCalls(u, selfKey) == 0) {
      ctx.exits++;
      return;
    }
    ctx.failed = true;
  }

  private static void classifyFramedLink(
      CaseE c, App app, String selfKey, List<Binder> formals, Set<String> bound,
      Map<String, Constructor> constructors, FramedCtx ctx) {
    if (app.args().size() != formals.size() || c.alts() == null || c.alts().size() != 1
        || !"default".equals(c.alts().get(0).c())) {
      ctx.failed = true;
      return;
    }
    for (int i = 0; i < app.args().size(); i++) {
      Binder f = formals.get(i);
      if (!f.reps().isEmpty() && !(f.reps().size() == 1 && f.reps().get(0).isVoid())) {
        if (!(app.args().get(i) instanceof VarArg v) || !bound.contains(v.id().key())) {
          ctx.failed = true;
          return;
        }
      }
    }
    Alt recAlt = c.alts().get(0);
    String tailKey = recAlt.binders() != null && recAlt.binders().size() == 1
        ? recAlt.binders().get(0).id().key()
        : c.binder() == null ? null : c.binder().id().key();
    if (tailKey == null) {
      ctx.failed = true;
      return;
    }
    Optional<FramedWrap> classified =
        classifyFramedWrap(recAlt.rhs(), tailKey, constructors);
    if (classified.isEmpty() || !isFramedBinaryWrap(classified.get())) {
      ctx.failed = true;
      return;
    }
    FramedWrap wrap = classified.get();
    for (String sibling : wrap.siblingKeys()) {
      if (!bound.contains(sibling)) {
        ctx.failed = true;
        return;
      }
    }
    if (ctx.wrap == null) {
      ctx.wrap = wrap;
    } else if (!ctx.wrap.consKey().equals(wrap.consKey())
        || !ctx.wrap.frameKeys().equals(wrap.frameKeys())
        || ctx.wrap.holeIndex() != wrap.holeIndex()
        || ctx.wrap.holeThroughFrame() != wrap.holeThroughFrame()
        || !ctx.wrap.siblingKeys().equals(wrap.siblingKeys())) {
      ctx.failed = true;
      return;
    }
    ctx.links++;
  }

  /** A vetted nested accumulation: uniform nested wrap, leaf census, seal verdict. */
  public record NestedAccumulation(
      String selfKey, NestedWrap wrap, int links, int skips, int exits,
      String headVarKey, boolean emitterSealable) {}

  /** Mutable nested-accumulation census (see {@link #analyzeNestedAccumulation}). */
  private static final class NestedCtx {
    NestedWrap wrap;
    int links;
    int skips;
    int exits;
    boolean failed;
  }

  /**
   * Nested-accumulation analysis (see Note [W281 nested TMC
   * constructors]): empty on every refusal {@link #decide} would make,
   * plus non-uniform nested wraps, unbound siblings, word-sibling
   * leaves, and multi-recursion spines. Fail-closed on nulls.
   */
  public static Optional<NestedAccumulation> analyzeNestedAccumulation(
      Ident self, Closure cl, Map<String, Constructor> constructors) {
    if (self == null || cl == null || constructors == null || cl.args() == null
        || cl.args().isEmpty()) {
      return Optional.empty();
    }
    String selfKey = self.key();
    Expr body = unwrapTicks(cl.body());
    if (!(body instanceof CaseE outer) || !"alg".equals(outer.altType().t())
        || outer.alts() == null || outer.alts().isEmpty()) {
      return Optional.empty();
    }
    int spineIndex = -1;
    int totalCalls = 0;
    for (int i = 0; i < outer.alts().size(); i++) {
      int n = countSelfCalls(outer.alts().get(i).rhs(), selfKey);
      totalCalls += n;
      if (n > 0) {
        if (spineIndex >= 0) {
          return Optional.empty();
        }
        spineIndex = i;
      }
    }
    if (spineIndex < 0) {
      return Optional.empty();
    }
    Alt spineArm = outer.alts().get(spineIndex);
    Set<String> bound = new HashSet<>();
    for (Binder b : cl.args()) {
      bound.add(b.id().key());
    }
    if (spineArm.binders() != null) {
      for (Binder b : spineArm.binders()) {
        if (!bound.add(b.id().key())) {
          return Optional.empty();
        }
      }
    }
    if (outer.binder() != null && !bound.add(outer.binder().id().key())) {
      return Optional.empty();
    }
    NestedCtx ctx = new NestedCtx();
    classifyNestedSpine(spineArm.rhs(), selfKey, cl.args(), bound, constructors, ctx);
    if (ctx.failed || ctx.links < 1 || totalCalls != ctx.links + ctx.skips
        || (outer.alts().size() < 2 && ctx.exits == 0) || ctx.wrap == null
        || !isNestedBinaryWrap(ctx.wrap)) {
      return Optional.empty();
    }
    String head = ctx.wrap.siblingKeys().isEmpty() ? null : ctx.wrap.siblingKeys().get(0);
    noteAnalysis(false);
    return Optional.of(new NestedAccumulation(selfKey, ctx.wrap, ctx.links, ctx.skips,
        ctx.exits, head, false));
  }

  private static void classifyNestedSpine(
      Expr e, String selfKey, List<Binder> formals, Set<String> bound,
      Map<String, Constructor> constructors, NestedCtx ctx) {
    if (ctx.failed) {
      return;
    }
    Expr u = unwrapTicks(e);
    if (u instanceof LetE let) {
      if (let.rec() || let.binds() == null) {
        ctx.failed = true;
        return;
      }
      for (Bind b : let.binds()) {
        if (countBindSelfCalls(b, selfKey) != 0 || !bound.add(b.binder().id().key())) {
          ctx.failed = true;
          return;
        }
      }
      classifyNestedSpine(let.body(), selfKey, formals, bound, constructors, ctx);
      return;
    }
    if (u instanceof CaseE c) {
      Expr s = unwrapTicks(c.scrut());
      if (s instanceof App app && !app.args().isEmpty() && app.fun().key().equals(selfKey)) {
        classifyNestedLink(c, app, selfKey, formals, bound, constructors, ctx);
        return;
      }
      if (countSelfCalls(s, selfKey) != 0 || c.alts() == null || c.alts().isEmpty()) {
        ctx.failed = true;
        return;
      }
      for (Alt a : c.alts()) {
        Set<String> inner = new HashSet<>(bound);
        if (a.binders() != null) {
          for (Binder b : a.binders()) {
            if (!inner.add(b.id().key())) {
              ctx.failed = true;
              return;
            }
          }
        }
        if (c.binder() != null && !inner.add(c.binder().id().key())) {
          ctx.failed = true;
          return;
        }
        classifyNestedSpine(a.rhs(), selfKey, formals, inner, constructors, ctx);
        if (ctx.failed) {
          return;
        }
      }
      return;
    }
    if (u instanceof App app && app.fun() != null && app.fun().key().equals(selfKey)) {
      if (app.args() == null || app.args().size() != formals.size()) {
        ctx.failed = true;
        return;
      }
      for (int i = 0; i < app.args().size(); i++) {
        Binder f = formals.get(i);
        if (!f.reps().isEmpty() && !(f.reps().size() == 1 && f.reps().get(0).isVoid())) {
          if (!(app.args().get(i) instanceof VarArg v) || !bound.contains(v.id().key())) {
            ctx.failed = true;
            return;
          }
        }
      }
      ctx.skips++;
      return;
    }
    if (countSelfCalls(u, selfKey) == 0) {
      ctx.exits++;
      return;
    }
    ctx.failed = true;
  }

  private static void classifyNestedLink(
      CaseE c, App app, String selfKey, List<Binder> formals, Set<String> bound,
      Map<String, Constructor> constructors, NestedCtx ctx) {
    if (app.args().size() != formals.size() || c.alts() == null || c.alts().size() != 1
        || !"default".equals(c.alts().get(0).c())) {
      ctx.failed = true;
      return;
    }
    for (int i = 0; i < app.args().size(); i++) {
      Binder f = formals.get(i);
      if (!f.reps().isEmpty() && !(f.reps().size() == 1 && f.reps().get(0).isVoid())) {
        if (!(app.args().get(i) instanceof VarArg v) || !bound.contains(v.id().key())) {
          ctx.failed = true;
          return;
        }
      }
    }
    Alt recAlt = c.alts().get(0);
    String tailKey = recAlt.binders() != null && recAlt.binders().size() == 1
        ? recAlt.binders().get(0).id().key()
        : c.binder() == null ? null : c.binder().id().key();
    if (tailKey == null) {
      ctx.failed = true;
      return;
    }
    Optional<NestedWrap> classified =
        classifyNestedWrap(recAlt.rhs(), tailKey, constructors);
    if (classified.isEmpty() || !isNestedBinaryWrap(classified.get())) {
      ctx.failed = true;
      return;
    }
    NestedWrap wrap = classified.get();
    for (String sibling : wrap.siblingKeys()) {
      if (!bound.contains(sibling)) {
        ctx.failed = true;
        return;
      }
    }
    if (ctx.wrap == null) {
      ctx.wrap = wrap;
    } else if (!ctx.wrap.outerKey().equals(wrap.outerKey())
        || !ctx.wrap.innerKey().equals(wrap.innerKey())
        || !ctx.wrap.holePath().equals(wrap.holePath())
        || !ctx.wrap.siblingKeys().equals(wrap.siblingKeys())) {
      ctx.failed = true;
      return;
    }
    ctx.links++;
  }

  /**
   * Leaf census of a spine: {@code safePoints} counts LINK+SKIP
   * backedges, {@code sealFenceRequired} marks a needed seal fence,
   * and {@code sealable} holds when a LINK exists (plan-level audit
   * additionally requires a base alternative or an EXIT leaf).
   */
  public record SafePointAudit(
      int links, int skips, int exits, int safePoints,
      boolean sealFenceRequired, boolean sealable) {}

  /** Audit one spine template; a null spine audits as all-zero, unsealable. */
  public static SafePointAudit auditSafePoints(Spine spine) {
    int[] c = new int[3];
    countSpineLeaves(spine, c);
    return new SafePointAudit(c[0], c[1], c[2], c[0] + c[1], c[0] > 0, c[0] > 0);
  }

  /** Audit a claimed plan: sealable only with a LINK and an exit or base arm. */
  public static SafePointAudit auditSafePoints(Plan plan) {
    if (plan == null) {
      return new SafePointAudit(0, 0, 0, 0, false, false);
    }
    SafePointAudit a = auditSafePoints(plan.spine());
    boolean hasExit = a.exits() > 0
        || (plan.baseAlts() != null && !plan.baseAlts().isEmpty());
    return new SafePointAudit(a.links(), a.skips(), a.exits(), a.safePoints(),
        a.sealFenceRequired(), a.sealable() && hasExit);
  }

  /** True when the plan loops through an explicit-stack safe point. */
  public static boolean needsExplicitStackSafePoint(Plan plan) {
    return plan != null && auditSafePoints(plan.spine()).safePoints() > 0;
  }

  private static void countSpineLeaves(Spine s, int[] c) {
    if (s instanceof Spine.SLet l) {
      countSpineLeaves(l.body(), c);
    } else if (s instanceof Spine.SCase sc) {
      if (sc.alts() != null) {
        for (SAlt a : sc.alts()) {
          countSpineLeaves(a.body(), c);
        }
      }
    } else if (s instanceof Spine.SLink) {
      c[0]++;
    } else if (s instanceof Spine.SSkip) {
      c[1]++;
    } else if (s instanceof Spine.SExit) {
      c[2]++;
    }
  }

  private static final Object STATS_LOCK = new Object();
  private static long analyses;
  private static long claims;

  private static long emissions;

  /**
   * Subtree walks spent inside {@link #countSelfCalls} since the last
   * drain. See Note [B3 TMC single-pass census].
   */
  private static long analysisWalks;

  /**
   * Atomically take and reset the analysis-walk counter (one unit per
   * {@link #countSelfCalls} invocation, including the per-arm census).
   */
  public static long drainAnalysisWalks() {
    synchronized (STATS_LOCK) {
      long out = analysisWalks;
      analysisWalks = 0;
      return out;
    }
  }

  /** Record one loop emission (observed by tests via {@link #drainStats}). */
  public static void noteEmission() {
    synchronized (STATS_LOCK) {
      emissions++;
    }
  }

  /** Atomically take and reset the counters: analyses, claims, emissions. */
  public static long[] drainStatsFull() {
    synchronized (STATS_LOCK) {
      long[] out = new long[] {analyses, claims, emissions};
      analyses = 0;
      claims = 0;
      emissions = 0;
      return out;
    }
  }

  /** Atomically take and reset the analysis counters. */
  public static long[] drainStats() {
    synchronized (STATS_LOCK) {
      long[] out = new long[] {analyses, claims};
      analyses = 0;
      claims = 0;
      return out;
    }
  }

  private static void noteAnalysis(boolean claimed) {
    synchronized (STATS_LOCK) {
      analyses++;
      if (claimed) {
        claims++;
      }
    }
  }

  /** Vetted plan, or empty when the closure is not a TMC candidate. */
  public static Optional<Plan> analyze(
      Ident self, Closure cl, Map<String, Constructor> constructors) {
    Decision d = decide(self, cl, constructors);
    return d.claimed() ? Optional.of(d.plan()) : Optional.empty();
  }

  /** Analysis with a machine-readable refusal reason for tests. */
  public static Decision decide(
      Ident self, Closure cl, Map<String, Constructor> constructors) {
    Decision d = decideInner(self, cl, constructors, false).decision();
    noteAnalysis(d.claimed());
    return d;
  }

  /** Inner outcome: the claim verdict plus the first LINK wrap, when claimed. */
  private record InnerResult(Decision decision, WrapShape wrap) {}

  private static InnerResult refuse(String reason) {
    return new InnerResult(new Decision(false, reason, null), null);
  }

  /** True when the named formal carries no runtime lane. */
  private static boolean isVoidRep(Map<String, Integer> formalIndex, List<Binder> formals, String key) {
    Integer i = formalIndex.get(key);
    if (i == null) {
      return false;
    }
    List<Rep> reps = formals.get(i).reps();
    return reps.isEmpty() || (reps.size() == 1 && reps.get(0).isVoid());
  }

  /** A variable use: a zero-argument application. */
  static boolean isVarUse(Expr e) {
    return e instanceof App a && a.args().isEmpty();
  }

  /** One census entry: the self-call count of a single outer alternative. */
  private record ArmCensus(int[] perAlt, int total) {}

  static String varKey(Expr e) {
    return ((App) e).fun().key();
  }

  static Expr unwrapTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /**
   * Note [B3 counter-free self-call census]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The old shape allocated one {@code Counter} box per {@link
   * #countSelfCalls} invocation and walked call/constructor/primop argument
   * lists through a no-op {@code touchVar} hook (variable references need
   * no counting: only {@code App} callees can be self-calls). The walk
   * below returns the count directly and visits only positions where a
   * self-call can hide ({@code App} callees, {@code CaseE} scrutinies and
   * arms, {@code Closure} bodies and {@code let} tails, through {@code
   * TickE}); every claim/refusal is identical, only the per-invocation box
   * and the dead argument-list scans are gone.
   */
  static int countSelfCalls(Expr e, String selfKey) {
    int n = countIn(e, selfKey);
    // See Note [B3 TMC single-pass census].
    synchronized (STATS_LOCK) {
      analysisWalks++;
    }
    return n;
  }

  /**
   * Walk each outer alternative once and reuse the counts for both the
   * spine-arm election and the single-recursion audit (See Note [B3 TMC
   * single-pass census]). Pure: identical inputs give identical counts.
   */
  private static ArmCensus censusOuterArms(List<Alt> alts, String selfKey) {
    int[] perAlt = new int[alts.size()];
    int total = 0;
    for (int i = 0; i < alts.size(); i++) {
      perAlt[i] = countSelfCalls(alts.get(i).rhs(), selfKey);
      total += perAlt[i];
    }
    return new ArmCensus(perAlt, total);
  }

  /**
   * B3: counter-free census recursion (see Note [B3 counter-free self-call
   * census]). Sums exactly the {@code walk} arithmetic: saturated self
   * applications count, everything else recurses structurally.
   */
  private static int countIn(Expr e, String selfKey) {
    if (e instanceof App a) {
      return !a.args().isEmpty() && a.fun().key().equals(selfKey) ? 1 : 0;
    } else if (e instanceof CaseE ce) {
      int n = countIn(ce.scrut(), selfKey);
      for (Alt a : ce.alts()) {
        n += countIn(a.rhs(), selfKey);
      }
      return n;
    } else if (e instanceof LetE le) {
      int n = 0;
      for (Bind b : le.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countIn(cl.body(), selfKey);
        }
      }
      return n + countIn(le.body(), selfKey);
    } else if (e instanceof TickE t) {
      return countIn(t.body(), selfKey);
    }
    return 0;
  }

  /** Keys of variables referenced anywhere in a subtree. */
  static Set<String> freeVarKeys(Expr e) {
    Set<String> out = new HashSet<>();
    collectVars(e, out);
    return out;
  }

  private static void collectVars(Expr e, Set<String> out) {
    if (e instanceof App a) {
      if (a.args().isEmpty()) {
        out.add(a.fun().key());
      } else {
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      }
    } else if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof OpE op) {
      for (Arg arg : op.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof CaseE ce) {
      collectVars(ce.scrut(), out);
      for (Alt a : ce.alts()) {
        collectVars(a.rhs(), out);
      }
    } else if (e instanceof LetE le) {
      for (Bind b : le.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectVars(cl.body(), out);
        }
      }
      collectVars(le.body(), out);
    } else if (e instanceof TickE t) {
      collectVars(t.body(), out);
    }
  }

  private static InnerResult decideInner(
      Ident self, Closure cl, Map<String, Constructor> constructors, boolean allowTree) {
    String selfKey = self.key();
    List<Binder> formals = cl.args();
    if (formals.isEmpty()) {
      return refuse("not-tmc: no formals");
    }
    Map<String, Integer> formalIndex = new LinkedHashMap<>();
    for (int i = 0; i < formals.size(); i++) {
      formalIndex.put(formals.get(i).id().key(), i);
    }
    Expr body = unwrapTicks(cl.body());
    if (!(body instanceof CaseE outer)) {
      return refuse("not-tmc: body is not a case");
    }
    if (!outer.altType().t().equals("alg")) {
      return refuse("not-tmc: outer case is not algebraic");
    }
    // LIST family: an algebraic case over a single-reference formal with a
    // 0-word 2-ref cons alternative. Anything else falls through to the
    // unified spine-arm match below (the COUNTER family).
    boolean isList = false;
    int listIdx = -1;
    Alt consAlt = null;
    if ("alg".equals(outer.altType().t())) {
      Expr scrutinee = unwrapTicks(outer.scrut());
      if (isVarUse(scrutinee)) {
        Integer li = formalIndex.get(varKey(scrutinee));
        if (li != null) {
          Binder listFormal = formals.get(li);
          if (listFormal.reps().size() == 1 && listFormal.reps().get(0).isRef()) {
            for (Alt alt : outer.alts()) {
              if (alt.c().equals("data") && consAlt == null && isTwoRefCons(alt, constructors)) {
                consAlt = alt;
              }
            }
            if (consAlt != null) {
              isList = true;
              listIdx = li;
              if (consAlt.binders().size() != 2) {
                return refuse("not-tmc: cons alternative does not bind two fields");
              }
            }
          }
        }
      }
    }
    // The single spine arm: the only outer alternative whose subtree
    // contains a self-call. Every other arm is a base case and is
    // recursion-free by construction, or the loop could not seal with one
    // evaluated tail. See Note [B3 TMC single-pass census]: one walk per
    // arm, reused by the single-recursion audit below.
    ArmCensus census = censusOuterArms(outer.alts(), selfKey);
    int spineIndex = -1;
    for (int i = 0; i < outer.alts().size(); i++) {
      if (census.perAlt()[i] != 0) {
        if (spineIndex != -1) {
          return refuse("not-tmc: more than one spine arm");
        }
        spineIndex = i;
      }
    }
    if (spineIndex == -1) {
      return refuse("not-tmc: no spine arm");
    }
    List<Alt> baseAlts = new ArrayList<>();
    for (int i = 0; i < outer.alts().size(); i++) {
      if (i != spineIndex) {
        baseAlts.add(outer.alts().get(i));
      }
    }
    // The sealability check (an outer base arm, or an EXIT leaf nested in
    // the spine) runs after classification: exits are counted while the
    // template is built.
    Alt spineArm = outer.alts().get(spineIndex);
    if (isList && spineArm != consAlt) {
      // The recursive LIST arm must be the cons arm: only it builds the
      // spine the loop links.
      return refuse("not-tmc: spine arm is not the cons alternative");
    }
    List<Binder> spineBinders =
        spineArm.binders() == null ? List.of() : spineArm.binders();
    // Unique scope: every binder the spine path can observe (formals,
    // spine-arm binders, the outer case binder) starts the path scope.
    // Shadowing on the spine path is refused so link/slot resolution stays
    // unambiguous; interior binders join the scope as the classifier
    // descends (see classifySpine).
    Set<String> taken = new HashSet<>(formalIndex.keySet());
    for (Binder b : spineBinders) {
      if (!taken.add(b.id().key())) {
        return refuse("not-tmc: spine binder shadows an in-scope variable");
      }
    }
    if (outer.binder() != null && !taken.add(outer.binder().id().key())) {
      return refuse("not-tmc: outer binder shadows an in-scope variable");
    }
    SpineCtx ctx = new SpineCtx(selfKey, formalIndex, formals, allowTree);
    if (isList) {
      ctx.consKey = consAlt.con().key();
      ctx.consId = consAlt.con();
    }
    Set<String> bound = new HashSet<>(taken);
    Spine spine = classifySpine(spineArm.rhs(), ctx, bound, constructors);
    if (spine == null) {
      return refuse(
          ctx.refusal != null ? ctx.refusal : "not-tmc: spine arm is not tail-modulo-cons");
    }
    if (ctx.links < 1) {
      return refuse("not-tmc: spine arm has no cons leaf");
    }
    // Every self-call in the spine arm is accounted for by exactly one
    // leaf: the LINK scrutinees plus the SKIP tail calls. EXIT leaves are
    // recursion-free by construction. Anything else (a lazy thunk tail, a
    // second call, a nested closure capturing the group) keeps the legacy
    // lowering. See Note [B3 TMC single-pass census]: the census entry is
    // reused instead of re-walking the spine arm.
    if (census.perAlt()[spineIndex] != ctx.links + ctx.skips) {
      return refuse("not-tmc: spine arm is not single-recursion");
    }
    // The loop must be able to seal: an outer base arm, or an EXIT leaf
    // nested in the spine (a counter base case inside the template).
    if (baseAlts.isEmpty() && ctx.exits == 0) {
      return refuse("not-tmc: no base alternative");
    }
    // See Note [W278 TMC cons shapes & explicit-stack safe points]: the
    // template audit must recount exactly the classifier's leaves; any
    // drift (a leaf the classifier counted but the template lost, or
    // vice versa) fails closed instead of emitting an unsealable loop.
    SafePointAudit audit = auditSafePoints(spine);
    if (audit.links() != ctx.links || audit.skips() != ctx.skips
        || audit.exits() != ctx.exits || !audit.sealFenceRequired()) {
      return refuse("not-tmc: spine safe-point audit disagrees with classifier");
    }
    // EXIT leaves sit inside the template but their values must not
    // capture a LINK tail (bound only at its own cons leaf): fail closed.
    if (!exitsAvoidTails(spine, ctx.linkTailKeys)) {
      return refuse("not-tmc: exit value captures the tail");
    }
    // Carried formals keep exactly one lane each (zero-width formals are
    // not carried at all; anything wider is refused).
    for (Binder b : formals) {
      if (b.reps().isEmpty() || (b.reps().size() == 1 && b.reps().get(0).isVoid())) {
        continue;
      }
      if (b.reps().size() != 1) {
        return refuse("not-tmc: formal has more than one representation");
      }
    }
    // Spine-path binders: lets (pre-order) plus every binder bound inside
    // the template. Keys must be globally unique across formals,
    // spine-arm binders, the outer binder and the template, or shadowing
    // could conflate link/slot lanes.
    List<Bind> headBinds = new ArrayList<>();
    List<Binder> treeBinders = new ArrayList<>();
    collectSpineBinders(spine, headBinds, treeBinders);
    Set<String> uniq = new HashSet<>(taken);
    for (Binder b : treeBinders) {
      if (!uniq.add(b.id().key())) {
        return refuse("not-tmc: spine binding shadows an in-scope variable");
      }
    }
    // LINK-leaf shape checks and cross-leaf uniformity live in
    // classifyLink (see below); head/next-state come from the first leaf.
    String headKey = ctx.headVarKey;
    // Occurs checks: no LINK next-state argument may capture a link tail,
    // and head bindings must not reference one either. B3: each head body
    // is walked once (the old shape re-walked every body per tail key).
    for (Bind b : headBinds) {
      if (b.rhs() instanceof Closure bh) {
        Set<String> free = freeVarKeys(bh.body());
        for (String tailKey : ctx.linkTailKeys) {
          if (free.contains(tailKey)) {
            return refuse("not-tmc: head binding captures the tail");
          }
        }
      }
    }
    for (String tailKey : ctx.linkTailKeys) {
      for (Arg a : ctx.nextArgs) {
        if (a instanceof VarArg v && v.id().key().equals(tailKey)) {
          return refuse("not-tmc: recursive argument captures the tail");
        }
      }
    }
    // Base arms must not observe spine-path binders (they are out of scope
    // in the loop seal): fail closed on ill-scoped input. A base arm that
    // binds its own same-named variable shadows a spine key and is refused
    // too. The outer binder stays visible: the replayed case rebinds it in
    // every arm.
    Set<String> armScoped = new HashSet<>();
    for (Binder b : spineBinders) {
      armScoped.add(b.id().key());
    }
    for (Bind b : headBinds) {
      armScoped.add(b.binder().id().key());
    }
    for (Binder b : treeBinders) {
      armScoped.add(b.id().key());
    }
    armScoped.addAll(ctx.linkTailKeys);
    for (Alt base : baseAlts) {
      Set<String> refs = freeVarKeys(base.rhs());
      if (base.binders() != null) {
        for (Binder b : base.binders()) {
          refs.add(b.id().key());
        }
      }
      refs.retainAll(armScoped);
      if (!refs.isEmpty()) {
        return refuse("not-tmc: base alternative observes arm binders");
      }
    }
    // Backedge slots: arm-scoped variables the LINK next-state needs
    // carried (formals ride the loop state). Slots may be single lifted
    // references or single words (unboxed counters ride the word lane);
    // anything else keeps the legacy lowering.
    Map<String, Binder> armBinders = new LinkedHashMap<>();
    for (Binder b : spineBinders) {
      armBinders.put(b.id().key(), b);
    }
    for (Bind b : headBinds) {
      armBinders.put(b.binder().id().key(), b.binder());
    }
    for (Binder b : treeBinders) {
      armBinders.putIfAbsent(b.id().key(), b);
    }
    if (outer.binder() != null) {
      armBinders.putIfAbsent(outer.binder().id().key(), outer.binder());
    }
    List<Ident> slotVars = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    for (Arg a : ctx.nextArgs) {
      if (a instanceof VarArg v
          && !formalIndex.containsKey(v.id().key())
          && seen.add(v.id().key())) {
        Binder sb = armBinders.get(v.id().key());
        if (sb == null || sb.reps().size() != 1 || sb.reps().get(0).isVoid()) {
          return refuse("not-tmc: backedge slot has no single lane");
        }
        slotVars.add(v.id());
      }
    }
    Kind kind = isList ? Kind.LIST : Kind.COUNTER;
    return new InnerResult(new Decision(true, "tmc",
        new Plan(selfKey, List.copyOf(formals), listIdx, kind, ctx.consId, ctx.consKey,
            List.copyOf(spineBinders), outer.binder(), outer.altType(),
            List.copyOf(outer.alts()), spineIndex, List.copyOf(baseAlts),
            List.copyOf(headBinds), headKey, ctx.tailVarKey,
            List.copyOf(ctx.nextArgs), List.copyOf(slotVars), spine,
            List.copyOf(treeBinders), unwrapTicks(outer.scrut()))), ctx.wrap);
  }

  private static boolean isTwoRefCons(Alt alt, Map<String, Constructor> constructors) {
    if (alt.con() == null) {
      return false;
    }
    return isTwoRefCon(constructors.get(alt.con().key()));
  }

  /** True for a manifest constructor with zero word and two reference fields. */
  private static boolean isTwoRefCon(Constructor kc) {
    // See Note [W278 TMC cons shapes & explicit-stack safe points].
    return isSupportedCons(kc);
  }

  /** Mutable classification state for one spine arm. */
  private static final class SpineCtx {
    final String selfKey;
    final Map<String, Integer> formalIndex;
    final List<Binder> formals;
    /** Wrap constructor (preset for LIST, discovered from the first LINK leaf for COUNTER). */
    String consKey;
    Ident consId;
    /** First LINK leaf's wrap shape (see Note [W279 binary-constructor wraps]). */
    WrapShape wrap;
    /** Tree-allowing mode (see Note [W280 balanced-tree accumulation]). */
    final boolean allowTree;
    int links;
    int skips;
    int exits;
    String headVarKey;
    /** First LINK leaf's tail binder (diagnostic; each leaf binds its own). */
    String tailVarKey;
    List<Arg> nextArgs;
    final Set<String> linkTailKeys = new HashSet<>();
    String refusal;

    SpineCtx(String selfKey, Map<String, Integer> formalIndex, List<Binder> formals,
        boolean allowTree) {
      this.selfKey = selfKey;
      this.formalIndex = formalIndex;
      this.formals = formals;
      this.allowTree = allowTree;
    }
  }

  /** Self-calls in one let binding RHS (closures only; constructor RHS has no calls). */
  private static int countBindSelfCalls(Bind b, String selfKey) {
    if (b.rhs() instanceof Closure cl) {
      return countSelfCalls(cl.body(), selfKey);
    }
    return 0;
  }

  /**
   * Classify one spine-arm subtree. {@code bound} holds every variable in
   * scope on this path (formals, spine-arm binders, outer binder, plus
   * lets and guard binders bound above this node). Returns the template,
   * or null with {@code ctx.refusal} set.
   */
  private static Spine classifySpine(
      Expr e, SpineCtx ctx, Set<String> bound, Map<String, Constructor> constructors) {
    Expr u = unwrapTicks(e);
    if (u instanceof LetE let) {
      if (let.rec()) {
        ctx.refusal = "not-tmc: recursive head binding";
        return null;
      }
      if (let.binds() == null) {
        ctx.refusal = "not-tmc: spine let has no bindings";
        return null;
      }
      for (Bind b : let.binds()) {
        if (countBindSelfCalls(b, ctx.selfKey) != 0) {
          ctx.refusal =
              "not-tmc: cons arm binds a recursive call (lazy tail keeps the legacy lowering)";
          return null;
        }
        if (!bound.add(b.binder().id().key())) {
          ctx.refusal = "not-tmc: spine binding shadows an in-scope variable";
          return null;
        }
      }
      Spine body = classifySpine(let.body(), ctx, bound, constructors);
      if (body == null) {
        return null;
      }
      return new Spine.SLet(let.binds(), body);
    }
    if (u instanceof CaseE c) {
      Expr s = unwrapTicks(c.scrut());
      if (s instanceof App app && !app.args().isEmpty() && app.fun().key().equals(ctx.selfKey)) {
        return classifyLink(c, ctx, bound, constructors);
      }
      if (countSelfCalls(s, ctx.selfKey) != 0) {
        ctx.refusal = "not-tmc: guard scrutinee recurses";
        return null;
      }
      if (c.alts() == null || c.alts().isEmpty()) {
        ctx.refusal = "not-tmc: guard case has no alternatives";
        return null;
      }
      List<SAlt> saltes = new ArrayList<>();
      for (Alt a : c.alts()) {
        Set<String> inner = new HashSet<>(bound);
        List<Binder> binders = a.binders() == null ? List.of() : a.binders();
        for (Binder b : binders) {
          if (!inner.add(b.id().key())) {
            ctx.refusal = "not-tmc: guard binder shadows an in-scope variable";
            return null;
          }
        }
        if (c.binder() != null && !inner.add(c.binder().id().key())) {
          ctx.refusal = "not-tmc: guard case binder shadows an in-scope variable";
          return null;
        }
        Spine bs = classifySpine(a.rhs(), ctx, inner, constructors);
        if (bs == null) {
          return null;
        }
        saltes.add(new SAlt(a.c(), a.con(), a.lit(), binders, bs));
      }
      return new Spine.SCase(c.scrut(), c.binder(), c.altType(), saltes);
    }
    if (u instanceof App app && app.fun().key().equals(ctx.selfKey)) {
      return classifySkip(app, ctx, bound);
    }
    // EXIT leaf: a recursion-free value (a nested base case, e.g. the
    // replicate counter hitting zero). Replayed verbatim; the loop and the
    // source evaluate it in exactly the same state, so semantics match.
    // A bare closure can never appear here (Closure is Rhs, not Expr).
    if (countSelfCalls(u, ctx.selfKey) == 0) {
      ctx.exits++;
      return new Spine.SExit(u);
    }
    ctx.refusal = "not-tmc: spine arm has an unsupported node";
    return null;
  }

  /**
   * Classify one evaluated self-call case: {@code case self(args') of t ->
   * Con(tag2ref, [headVal, t])}. Validates the LINK shape and enforces
   * cross-leaf uniformity (same wrap constructor, head and next-state).
   */
  private static Spine classifyLink(
      CaseE c, SpineCtx ctx, Set<String> bound, Map<String, Constructor> constructors) {
    Expr s = unwrapTicks(c.scrut());
    if (!(s instanceof App app) || app.args().isEmpty() || !app.fun().key().equals(ctx.selfKey)) {
      ctx.refusal = "not-tmc: no evaluated self-call in case position";
      return null;
    }
    if ("prim".equals(c.altType().t())) {
      ctx.refusal = "not-tmc: recursive case is primitive";
      return null;
    }
    List<Arg> nextArgs = app.args();
    if (nextArgs.size() != ctx.formals.size()) {
      ctx.refusal = "not-tmc: recursive call arity differs from the closure arity";
      return null;
    }
    for (int i = 0; i < nextArgs.size(); i++) {
      Binder f = ctx.formals.get(i);
      if (f.reps().isEmpty() || (f.reps().size() == 1 && f.reps().get(0).isVoid())) {
        continue;
      }
      Arg a = nextArgs.get(i);
      if (!(a instanceof VarArg v)) {
        // Computed next-state (unboxed counters, literal updates) must be
        // let-bound first so the loop carries a variable per lane.
        ctx.refusal = "not-tmc: recursive argument is not a variable";
        return null;
      }
      if (!bound.contains(v.id().key())) {
        ctx.refusal = "not-tmc: recursive argument is not bound before the call";
        return null;
      }
    }
    if (c.alts().size() != 1) {
      ctx.refusal = "not-tmc: recursive case has more than one alternative";
      return null;
    }
    Alt recAlt = c.alts().get(0);
    if (!recAlt.c().equals("default")) {
      // A data alternative would deconstruct the result: not cons-shaped.
      ctx.refusal = "not-tmc: recursive case deconstructs its result";
      return null;
    }
    Expr tail = unwrapTicks(recAlt.rhs());
    if (!(tail instanceof ConE ce) || ce.con() == null || ce.args() == null
        || ce.args().isEmpty()) {
      ctx.refusal = "not-tmc: recursive result is not wrapped in a constructor";
      return null;
    }
    // The hole must be the case-bound result variable: either the link
    // case binder (empty alt binders) or the single alt binder (B3: the
    // two-element candidate set is a direct comparison, no allocation).
    // Exactly one field may carry it (see Note [W279 binary-constructor
    // wraps]); every sibling is an all-variable field.
    String tailKey = null;
    int holeCount = 0;
    for (Arg a : ce.args()) {
      if (!(a instanceof VarArg v)) {
        ctx.refusal = "not-tmc: recursive result is not wrapped in an all-variable constructor";
        return null;
      }
      if (isLinkTailCandidate(c, recAlt, v.id().key())) {
        tailKey = v.id().key();
        holeCount++;
      }
    }
    if (holeCount == 0) {
      ctx.refusal = "not-tmc: cons tail is not the evaluated result";
      return null;
    }
    if (holeCount > 1) {
      ctx.refusal = "not-tmc: cons has multiple evaluated-result fields";
      return null;
    }
    WrapShape wrap = classifyWrapOrNull(ce, tailKey, constructors.get(ce.con().key()));
    if (wrap == null) {
      ctx.refusal = constructors.get(ce.con().key()) == null
          ? "not-tmc: cons wrap has no manifest constructor"
          : "not-tmc: cons wrap fields disagree with its manifest constructor";
      return null;
    }
    // The wrap constructor: preset for LIST, discovered (and
    // manifest-checked) for COUNTER. Only the emitter-supported seal
    // claims today; a recognized multi-ref tree wrap refuses here, at
    // the claim boundary, until a multi-ref seal exists -- except in
    // tree-allowing accumulation analysis (see Note [W280
    // balanced-tree accumulation]), which records the binary wrap for
    // downstream Pap-free verdicts without claiming an emission.
    if (!isEmitterSupportedWrap(wrap) && !(ctx.allowTree && isBinaryWrap(wrap))) {
      ctx.refusal = wrap.shape() == ConsShape.TREE_MULTIREF && wrap.wordSiblings() == 0
          ? "not-tmc: multi-ref tree wrap recognized but no multi-ref seal yet"
          : "not-tmc: cons wrap is not a 0-word 2-ref constructor";
      return null;
    }
    if (ctx.consKey == null) {
      ctx.consKey = ce.con().key();
      ctx.consId = ce.con();
      ctx.wrap = wrap;
    } else if (!ctx.consKey.equals(ce.con().key())) {
      ctx.refusal = "not-tmc: cons wrap uses a different constructor";
      return null;
    } else if (ctx.wrap != null
        && (ctx.wrap.holeIndex() != wrap.holeIndex()
            || ctx.wrap.fieldCount() != wrap.fieldCount()
            || (ctx.allowTree && !ctx.wrap.siblingKeys().equals(wrap.siblingKeys())))) {
      // Tree accumulation also requires identical sibling variables in
      // order across leaves: the sealed siblings are state, not rebuildable.
      ctx.refusal = "not-tmc: cons leaves disagree on wrap shape";
      return null;
    } else if (ctx.wrap == null) {
      ctx.wrap = wrap;
    }
    String headKey = wrap.siblingKeys().isEmpty() ? null : wrap.siblingKeys().get(0);
    if (headKey == null || headKey.equals(tailKey)) {
      ctx.refusal = "not-tmc: cons head is the evaluated result";
      return null;
    }
    for (String sibling : wrap.siblingKeys()) {
      if (!bound.contains(sibling)) {
        ctx.refusal = "not-tmc: cons sibling is not bound before the call";
        return null;
      }
    }
    if (ctx.links == 0) {
      ctx.headVarKey = headKey;
      ctx.tailVarKey = tailKey;
      ctx.nextArgs = nextArgs;
    } else if (!ctx.headVarKey.equals(headKey)
        || !sameNextArgs(ctx.nextArgs, nextArgs, ctx.formals)) {
      ctx.refusal = "not-tmc: cons leaves disagree on head or next state";
      return null;
    }
    ctx.links++;
    ctx.linkTailKeys.add(tailKey);
    return new Spine.SLink();
  }

  /**
   * Classify one bare self tail call (a SKIP leaf): the loop backedge
   * without linking. Next-state variables must be bound on this path;
   * void formals ride no lane and accept any argument.
   */
  private static Spine classifySkip(App app, SpineCtx ctx, Set<String> bound) {
    if (app.args().isEmpty()) {
      ctx.refusal = "not-tmc: spine arm references the closure without calling it";
      return null;
    }
    if (app.args().size() != ctx.formals.size()) {
      ctx.refusal = "not-tmc: skip call arity differs from the closure arity";
      return null;
    }
    List<Arg> carriedNext = new ArrayList<>();
    for (int i = 0; i < app.args().size(); i++) {
      Binder f = ctx.formals.get(i);
      if (f.reps().isEmpty() || (f.reps().size() == 1 && f.reps().get(0).isVoid())) {
        continue;
      }
      Arg a = app.args().get(i);
      if (!(a instanceof VarArg v)) {
        ctx.refusal = "not-tmc: skip argument is not a variable";
        return null;
      }
      if (!bound.contains(v.id().key())) {
        ctx.refusal = "not-tmc: skip argument is not bound on this path";
        return null;
      }
      carriedNext.add(a);
    }
    ctx.skips++;
    return new Spine.SSkip(carriedNext);
  }

  /** Formal-aligned next-state equality, ignoring void positions. */
  private static boolean sameNextArgs(List<Arg> a, List<Arg> b, List<Binder> formals) {
    if (a.size() != b.size()) {
      return false;
    }
    for (int i = 0; i < a.size(); i++) {
      Binder f = formals.get(i);
      if (f.reps().isEmpty() || (f.reps().size() == 1 && f.reps().get(0).isVoid())) {
        continue;
      }
      if (!(a.get(i) instanceof VarArg va) || !(b.get(i) instanceof VarArg vb)) {
        return false;
      }
      if (!va.id().key().equals(vb.id().key())) {
        return false;
      }
    }
    return true;
  }

  /** Pre-order spine-path binders: lets in order plus template-bound binders. */
  private static void collectSpineBinders(Spine s, List<Bind> headBinds, List<Binder> treeBinders) {
    if (s instanceof Spine.SLet l) {
      headBinds.addAll(l.binds());
      for (Bind b : l.binds()) {
        treeBinders.add(b.binder());
      }
      collectSpineBinders(l.body(), headBinds, treeBinders);
    } else if (s instanceof Spine.SCase c) {
      if (c.binder() != null) {
        treeBinders.add(c.binder());
      }
      for (SAlt a : c.alts()) {
        treeBinders.addAll(a.binders());
        collectSpineBinders(a.body(), headBinds, treeBinders);
      }
    } else if (s instanceof Spine.SExit x) {
      collectExprBinders(x.value(), treeBinders);
    }
  }

  /** Every binder bound inside an arbitrary expression (exits replay verbatim). */
  private static void collectExprBinders(Expr e, List<Binder> out) {
    Expr u = unwrapTicks(e);
    if (u instanceof LetE let) {
      if (let.binds() != null) {
        for (Bind b : let.binds()) {
          out.add(b.binder());
          if (b.rhs() instanceof Closure cl) {
            collectExprBinders(cl.body(), out);
          }
        }
      }
      collectExprBinders(let.body(), out);
    } else if (u instanceof CaseE c) {
      if (c.binder() != null) {
        out.add(c.binder());
      }
      collectExprBinders(c.scrut(), out);
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          if (a.binders() != null) {
            out.addAll(a.binders());
          }
          collectExprBinders(a.rhs(), out);
        }
      }
    }
  }

  /**
   * B3: the two-element tail-candidate check behind {@link #classifyLink}
   * (direct comparison, no set allocation).
   */
  private static boolean isLinkTailCandidate(CaseE c, Alt recAlt, String tailKey) {
    if (c.binder() != null && tailKey.equals(c.binder().id().key())) {
      return true;
    }
    if (recAlt.binders() != null) {
      for (Binder b : recAlt.binders()) {
        if (tailKey.equals(b.id().key())) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when no EXIT value in the template references a LINK tail. */
  private static boolean exitsAvoidTails(Spine s, Set<String> linkTailKeys) {
    if (linkTailKeys.isEmpty()) {
      return true;
    }
    if (s instanceof Spine.SExit x) {
      // B3: fail on the first captured tail (the old shape collected the
      // whole key set before intersecting).
      return !exitHitsTail(x.value(), linkTailKeys);
    }
    if (s instanceof Spine.SLet l) {
      return exitsAvoidTails(l.body(), linkTailKeys);
    }
    if (s instanceof Spine.SCase c) {
      for (SAlt a : c.alts()) {
        if (!exitsAvoidTails(a.body(), linkTailKeys)) {
          return false;
        }
      }
    }
    return true;
  }

  /**
   * B3: early-exit twin of {@link #collectExitKeys}: true on the first
   * observed variable that names a LINK tail (identical coverage, no set
   * allocation, no post-pass intersection).
   */
  private static boolean exitHitsTail(Expr e, Set<String> linkTailKeys) {
    Expr u = unwrapTicks(e);
    if (u instanceof App app) {
      if (linkTailKeys.contains(app.fun().key())) {
        return true;
      }
      for (Arg a : app.args()) {
        if (a instanceof VarArg v && linkTailKeys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    } else if (u instanceof ConE ce) {
      for (Arg a : ce.args()) {
        if (a instanceof VarArg v && linkTailKeys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    } else if (u instanceof OpE op) {
      for (Arg a : op.args()) {
        if (a instanceof VarArg v && linkTailKeys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    } else if (u instanceof LetE let) {
      if (let.binds() != null) {
        for (Bind b : let.binds()) {
          if (b.rhs() instanceof Closure cl && exitHitsTail(cl.body(), linkTailKeys)) {
            return true;
          }
        }
      }
      return exitHitsTail(let.body(), linkTailKeys);
    } else if (u instanceof CaseE c) {
      if (exitHitsTail(c.scrut(), linkTailKeys)) {
        return true;
      }
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          if (exitHitsTail(a.rhs(), linkTailKeys)) {
            return true;
          }
        }
      }
      return false;
    }
    return false;
  }

  /** Every variable an exit value can observe: var args plus all applied fun keys. */
  private static void collectExitKeys(Expr e, Set<String> out) {
    Expr u = unwrapTicks(e);
    if (u instanceof App app) {
      out.add(app.fun().key());
      for (Arg a : app.args()) {
        if (a instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (u instanceof ConE ce) {
      for (Arg a : ce.args()) {
        if (a instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (u instanceof OpE op) {
      for (Arg a : op.args()) {
        if (a instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (u instanceof LetE let) {
      if (let.binds() != null) {
        for (Bind b : let.binds()) {
          if (b.rhs() instanceof Closure cl) {
            collectExitKeys(cl.body(), out);
          }
        }
      }
      collectExitKeys(let.body(), out);
    } else if (u instanceof CaseE c) {
      collectExitKeys(c.scrut(), out);
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          collectExitKeys(a.rhs(), out);
        }
      }
    }
  }
}
