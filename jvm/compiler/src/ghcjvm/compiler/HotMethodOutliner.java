// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import ghcjvm.rts.Abi;

/**
 * Wave 19 Track 4: hot-method bytecode budgeting.
 *
 * <p>On AArch64 Temurin 25, HotSpot C2's default {@code FreqInlineSize} is
 * {@value #FREQ_INLINE_SIZE} bytes: a {@code b<N>$direct} method at or above
 * that size fails hot inlining ({@code callee is too large}) unless outlined.
 * This class mints compact synthetic {@code private static} helpers on the
 * generated {@code Code} class ({@code slowPushRet$...} /
 * {@code slowBounce$...}) that carry the cold slow-path tails — suspend/bounce
 * frame materialization, the {@code Enter} non-WHNF setup, and the
 * {@code reserveFailed} fallbacks — so the hot WHNF/register {@code $direct}
 * body stays comfortably below the budget.
 *
 * <p>Helpers are shared per {@code (words, refs)} shape across every call site
 * in the class (the ledger below), so repeated cold lanes collapse to one
 * helper plus a call each. Semantics are byte-identical to the inline
 * sequences they replace (same push/store order, same {@code Info} values,
 * same return codes); only the Java-stack shape differs, and every helper is
 * bounded straight-line code with no suspension point
 * ({@code INV-STACK-001..005}: no unique live Haskell state ever lives only
 * in a helper's Java locals — the explicit frame is materialized first,
 * exactly as on the inline path).
 *
 * <p>Codegen delegates at three sites (all gated to {@code $direct} bodies):
 * {@code enterThenCase} continuation materialization, the {@code directCall}
 * bounce lane, and the {@code shadowLeafCall} slow lanes.
 */
public final class HotMethodOutliner {
  /**
   * AArch64 Temurin 25 default {@code FreqInlineSize}: {@code $direct}
   * methods must stay below this many {@code code_length} bytes for hot C2
   * inlining.
   */
  public static final int FREQ_INLINE_SIZE = 325;

  /**
   * Tier-2 huge-method budget (w278-s2d): at or above 8000 {@code
   * code_length} bytes HotSpot C2 stops compiling a method normally
   * ({@code HugeMethodLimit}) and Graal likewise refuses the oversized
   * graph, so outlined helpers and hot dispatch bodies must stay strictly
   * below it. The conservative shared hot-inline budget applied to every
   * Tier-2 engine is {@link #FREQ_INLINE_SIZE}.
   */
  public static final int TIER2_HUGE_METHOD_LIMIT = 8000;

  /** True when a method of {@code codeBytes} fits hot Tier-2 inlining. */
  public static boolean fitsHotInline(int codeBytes) {
    return codeBytes > 0 && codeBytes < FREQ_INLINE_SIZE;
  }

  /**
   * Comfortable hot-inline target (w286-e01): 80% of {@link
   * #FREQ_INLINE_SIZE}, the same headroom fraction as {@code
   * SccSupermethodLowering.MAX_INLINE_EST_BYTES} and {@code
   * SingleEntryThunkLowering}. A $pure/$jvmDirect loop method whose
   * byte estimate sits in [260, 325) may still miss hot inlining once
   * the call-site forwarder frame and estimator error are charged, so
   * cold-split selection for &gt;=3-arm cases keys on this margin
   * instead of the exact C2 cliff.
   */
  public static final int HOT_INLINE_TARGET_BYTES = 260;

  /** True when {@code codeBytes} fits hot inlining with the 80% margin. */
  public static boolean fitsHotInlineComfortably(int codeBytes) {
    return codeBytes > 0 && codeBytes < HOT_INLINE_TARGET_BYTES;
  }

  /**
   * Cold-split policy (w286-e01): split when the residual hot-method
   * estimate has consumed the comfortable margin, but only for &gt;=3-arm
   * cases. 1-2 arm branches (seqs, binary comparisons) execute on
   * every hot iteration, so a cold call there costs more than the
   * inline miss (w285); they stay inline at any estimate.
   *
   * @throws IllegalArgumentException on negative arm count or bytes
   */
  public static boolean shouldColdSplit(int nAlts, long residualBytes) {
    if (nAlts < 0 || residualBytes < 0) {
      throw new IllegalArgumentException(
          "shouldColdSplit requires nAlts >= 0 and residualBytes >= 0: "
              + nAlts + ", " + residualBytes);
    }
    return nAlts >= 3 && residualBytes >= HOT_INLINE_TARGET_BYTES;
  }

  /**
   * Cold-arm byte leg (w289-e02): a failure/default arm whose byte
   * estimate reaches this floor is cold-split out of the hot method even
   * when its AST weight sits below {@code
   * ClassLimits.ARM_LIFT_FLOOR_WEIGHT}. Byte-heavy/weight-light arms
   * (multi-result primop carrier packs, wide-lane constructor tails,
   * long string-literal error payloads) previously slipped the
   * weight-only tier-3 gate and inflated the hot worker frame. The floor
   * is ~15% of {@link #HOT_INLINE_TARGET_BYTES} and above the worst
   * outlined cold-call site ({@code coldCallBytes(8) = 32}), so an arm
   * at the floor always nets a smaller hot method when lifted.
   */
  public static final int COLD_ARM_MIN_BYTES = 48;

  /**
   * True when one arm's byte estimate clears {@link #COLD_ARM_MIN_BYTES}.
   *
   * @throws IllegalArgumentException on negative bytes
   */
  public static boolean isColdArmBytes(long armBytes) {
    if (armBytes < 0) {
      throw new IllegalArgumentException(
          "isColdArmBytes requires armBytes >= 0: " + armBytes);
    }
    return armBytes >= COLD_ARM_MIN_BYTES;
  }

  /**
   * Diverging-arm policy (w289-e02): an arm whose tail calls a dead-end
   * global (error/throw/undefined-shaped: it never returns) is always
   * cold-split out of a multi-arm case, at any weight or byte size, so
   * exception arms never inflate hot worker frames. Single-arm cases
   * (sequencing) keep their sole arm inline: there the arm IS the body
   * and outlining only adds a hop. Non-diverging arms never qualify
   * here; they follow the weight/byte tiers.
   *
   * @throws IllegalArgumentException on negative arm count
   */
  public static boolean shouldOutlineErrorArm(int nAlts, boolean diverging) {
    if (nAlts < 0) {
      throw new IllegalArgumentException(
          "shouldOutlineErrorArm requires nAlts >= 0: " + nAlts);
    }
    return diverging && nAlts >= 2;
  }

  /**
   * Cold-default policy (w289-e02): in a >=3-arm switch the unshadowed
   * default is the failure arm, so it cold-splits on EITHER leg reaching
   * its floor (AST weight {@code ClassLimits.ARM_LIFT_FLOOR_WEIGHT} or
   * {@link #COLD_ARM_MIN_BYTES} estimated bytes). 1-2 arm cases keep
   * their default inline at any size: there it is the hot binary branch
   * (e.g. a comparison's false side), not a failure arm, and a cold call
   * on every iteration costs more than the inline bytes (w285/w286).
   *
   * @throws IllegalArgumentException on negative arm count, weight, or bytes
   */
  public static boolean shouldOutlineColdDefault(int nAlts, int armWeight, long armBytes) {
    if (nAlts < 0 || armWeight < 0 || armBytes < 0) {
      throw new IllegalArgumentException(
          "shouldOutlineColdDefault requires nAlts >= 0, armWeight >= 0, armBytes >= 0: "
              + nAlts + ", " + armWeight + ", " + armBytes);
    }
    return nAlts >= 3
        && (armWeight >= ClassLimits.ARM_LIFT_FLOOR_WEIGHT || isColdArmBytes(armBytes));
  }

  /**
   * Tier-2 candidate policy (w290-e02): an arm may be lifted by the
   * residual-budget loop when it clears EITHER the AST weight floor
   * ({@code ClassLimits.ARM_LIFT_FLOOR_WEIGHT}) OR the cold byte leg
   * ({@link #COLD_ARM_MIN_BYTES}). Before w290 the loop keyed on weight
   * alone, so a case driven over {@link #HOT_INLINE_TARGET_BYTES} by
   * byte-heavy/weight-light lit or data arms (multi-result primop packs
   * at weight 5, wide-lane constructors, capture-heavy let ladders) had
   * no liftable candidate and stayed inline past {@link
   * #FREQ_INLINE_SIZE}. The byte leg is the same floor tier 3 applies to
   * the failure default, generalized to every arm: at or above it an
   * outlined call always nets a smaller hot method (worst outlined call
   * site {@code outlinedCallBytes} of a full register bank aside, the
   * typical 2-4 parameter lift costs well under the floor). Arms below
   * both legs stay inline even when the case is over budget by switch
   * head alone, so light-arm dispatch never pays gratuitous cold calls.
   *
   * @throws IllegalArgumentException on negative weight or bytes
   */
  public static boolean isTier2Liftable(int armWeight, long armBytes) {
    if (armWeight < 0 || armBytes < 0) {
      throw new IllegalArgumentException(
          "isTier2Liftable requires armWeight >= 0 and armBytes >= 0: "
              + armWeight + ", " + armBytes);
    }
    return armWeight >= ClassLimits.ARM_LIFT_FLOOR_WEIGHT || isColdArmBytes(armBytes);
  }

  /**
   * Recursive hot-path policy (w291-e01): an arm that (transitively, in
   * tail or argument position) calls the enclosing function or a member
   * of its recursive group is the hot continuation of a recursive loop
   * (tak's else branch, nqueens' cons/recursion arm, rb-tree insert's
   * Node arm), whatever pattern selects it: a {@code default} there is
   * the remaining-constructors continuation, not a failure arm. Outlining
   * it replaces the $direct/$pure self-tail with a generic call through
   * the lifted {@code $arm} entry on every iteration, defeating Graal/C2
   * inlining, loop peeling, and tail-call threading (the w291 Graal
   * regressions: nqueens 1.04x-&gt;11.2x, integer-divmod 3.1x-&gt;10.4x,
   * rb-tree-map 3.9x-&gt;8.0x, tak 4.2x-&gt;6.5x after w286-e01/w289-e02
   * widened the byte legs and the cold-qualification gate). Such arms
   * therefore stay inline in every tier, even when the case is over
   * budget; the size legs keep lifting the genuinely cold arms around
   * them. The one exception is a diverging cold arm (dead-end tail,
   * {@link #shouldOutlineErrorArm}): it never returns, so it cannot be
   * the recursive continuation and still lifts at any weight. w294-e04:
   * the enclosing-function set the classifier scans ({@code funKeys} in
   * {@code ColdArmOutlining}) now includes local closure and let-rec-group
   * binders, not only the top-level function, so a local recursive loop's
   * hot arm is kept inline by this same predicate; and the inline backedge
   * it preserves is the shape that fits Graal's 35B budget
   * ({@link #GRAAL_MAX_INLINE_BYTES}).
   */
  public static boolean shouldKeepInlineRecursive(boolean selfRecursive, boolean diverging) {
    return selfRecursive && !diverging;
  }

  /**
   * Graal inline budget (w294-e04): GraalVM's default {@code MaxInlineSize}
   * is {@value #GRAAL_MAX_INLINE_BYTES} bytecode bytes (the same budget
   * {@code SingleEntryThunkLowering.GRAAL_MAX_INLINE_BYTES} charges for
   * single-entry forces, see Note [W291 Graal-compact force budget] there).
   * The C2 {@link #FREQ_INLINE_SIZE} cliff (325B) is therefore not the only
   * hot-method budget: a $direct/$pure loop body Graal refuses to inline
   * loses loop peeling and tail-call threading even when C2 accepts it.
   * The inline recursive shape is the one form that fits the Graal budget
   * loop-side: argument loads plus a {@code goto} backedge (and its fuel
   * poll), with no generic entry dispatch, no frame materialization, and
   * no outlined-helper call between the arm and the loop head.
   */
  public static final int GRAAL_MAX_INLINE_BYTES = 35;

  /**
   * True when {@code bytes} fits Graal's {@code MaxInlineSize} inline
   * budget ({@link #GRAAL_MAX_INLINE_BYTES}). Total on every non-negative
   * estimate, saturating estimates included.
   *
   * @throws IllegalArgumentException on negative bytes
   */
  public static boolean fitsGraalInlineBudget(long bytes) {
    if (bytes < 0) {
      throw new IllegalArgumentException(
          "fitsGraalInlineBudget requires bytes >= 0: " + bytes);
    }
    return bytes <= GRAAL_MAX_INLINE_BYTES;
  }

  /**
   * Bounce-tail outlining policy (w294-e04): the slow bounce materialization
   * of a tail call delegates to the shared per-shape helper only on a
   * $direct lane whose tail is NOT the recursive-group backedge. The
   * backedge is the hot loop tail: its legacy lane (register writes,
   * {@code next} install, fuel poll, {@code goto} loop head) is the inline
   * sequence that keeps the recursive body inside Graal's 35B budget
   * ({@link #fitsGraalInlineBudget}) and C2's hot-inline budget alike,
   * whereas the outlined bounce call adds a generic helper invocation on
   * every iteration of the recursive loop (the w291 lesson, applied at
   * the Codegen emission site rather than only in the arm classifier).
   * Non-recursive slow tails are cold by construction (reached only after
   * the direct-entry speculation failed), so they keep the shared helper.
   *
   * @return {@code directLane && !recursiveBackedge}
   */
  public static boolean shouldOutlineBounceTail(boolean directLane, boolean recursiveBackedge) {
    return directLane && !recursiveBackedge;
  }

  /** Saturation cap for {@link #estimatedExprBytes} (overflow-proof). */
  private static final long BYTE_EST_CAP = 1L << 22;

  /**
   * w283-s6c: conservative upper-bound {@code code_length} estimate of an
   * expression as lowered into one hot {@code $direct} method. Refined in
   * w286-e01 against the emitted $pure/$jvmDirect shapes: argument loads
   * and result stores carry wide-index forms (~4-6B/lane), a primop lane
   * is its operand loads plus a branchy/select tail (e.g. {@code
   * mulIntMayOflo#} emits ~35-45B for two operands, not ~14B), a case is
   * the switch head plus per-arm compare/branch and pattern-binder
   * stores (~9B/alternative before binder lanes), and lets/constructors
   * pay their allocation sequences. Refined in w287-e01 for tuple and
   * unboxed-return ladders: constructor fields charge by {@code argReps}
   * lane (void lanes free, wide lanes widest; {@code ConRhs} without reps
   * pays the boxed allocation rate per field) and a multi-result primop
   * ({@code resultReps} with &gt;=2 non-void lanes) pays its carrier-pack
   * stores, so a boxed-tuple or divMod#-style arm no longer estimates
   * under the comfort target while staying inline in the hot method.
   * Refined in w290-e02 for let-bound closure captures and case pattern
   * binders: a closure allocation pays its capture pack (allocation tail
   * plus the boxed rate per captured free variable, via {@link
   * #closureCaptureBytes}) instead of a flat charge, and each pattern
   * binder pays per-rep field-read plus store bytes (void lanes free,
   * wide lanes widest, via {@link #binderStoreBytes}) instead of a flat
   * per-binder charge, so an 8-capture let ladder or a wide-tuple
   * destructure no longer estimates under the comfort target while its
   * emitted Env/field sequence sits in the hot method.
   * Saturates at {@link #BYTE_EST_CAP}.
   * This is the byte-side companion to {@code ColdArmOutlining}'s
   * AST-weight budget: 400 weight nodes can still exceed the 325B
   * hot-inline budget, so outlining decisions key on bytes. Pure and
   * shape-only (zero symbol recognition; primop cost keys on arity and
   * result lanes only).
   *
   * @throws IllegalArgumentException when {@code e} is null
   */
  public static long estimatedExprBytes(Jstg.Expr e) {
    if (e == null) {
      throw new IllegalArgumentException("estimatedExprBytes requires an expression");
    }
    return est(e, 0);
  }

  private static long satAdd(long a, long b) {
    long s = a + b;
    return s >= BYTE_EST_CAP ? BYTE_EST_CAP : s;
  }

  /** w287-e01: shared constructor allocation tail (new/dup/invokespecial). */
  private static final long CON_ALLOC_BYTES = 14;

  /**
   * w290-e02: field-read plus store charge of one pattern-binder lane.
   * An {@code alg} arm reads each field from the scrutinee constructor
   * ({@code getfield}) and stores it into the binder slot: reference
   * lanes pay the boxed rate, wide lanes (int64/word64/double) the wide
   * store form, narrow scalars one slot, and zero-width (State# token)
   * lanes nothing. A null rep charges the narrow-scalar rate (the
   * binder still occupies a slot unless every lane is void).
   */
  private static long binderStoreBytes(Jstg.Rep r) {
    if (r == null) {
      return 5;
    }
    return switch (r.kind()) {
      case VOID -> 0;
      case INT64, WORD64, DOUBLE -> 9;
      case LIFTED, UNLIFTED, BOXED, ADDR, VEC -> 7;
      default -> 5;
    };
  }

  /**
   * w290-e02: capture-pack charge of one let-bound closure allocation:
   * the shared allocation tail plus the boxed field rate per captured
   * free variable (Env/Thunk/Pap stores each captured lane). A null
   * free list charges the bare allocation tail only.
   */
  private static long closureCaptureBytes(Jstg.Closure cl) {
    long n = cl.free() == null ? 0 : cl.free().size();
    return satAdd(CON_ALLOC_BYTES, 8L * n);
  }

  /**
   * w287-e01: load+store charge of one constructor field lane. Wide lanes
   * (int64/word64/double) load and store in their wide forms; reference
   * lanes are a slot load plus a putfield; narrow scalars the same at
   * one slot; zero-width (State# token) lanes cost nothing. A missing
   * rep charges the reference rate, the boxed-tuple default.
   */
  private static long laneStoreBytes(Jstg.Rep r) {
    if (r == null) {
      return 8;
    }
    return switch (r.kind()) {
      case VOID -> 0;
      case INT64, WORD64, DOUBLE -> 11;
      case LIFTED, UNLIFTED, BOXED, ADDR, VEC -> 8;
      default -> 7;
    };
  }

  /** w287-e01: carrier-pack store charge of one multi-result lane. */
  private static long lanePackBytes(Jstg.Rep r) {
    if (r == null) {
      return 5;
    }
    return switch (r.kind()) {
      case VOID -> 0;
      case INT64, WORD64, DOUBLE -> 8;
      default -> 5;
    };
  }

  /**
   * w287-e01: boxed/unboxed constructor estimate. With {@code argReps}
   * the charge is the allocation tail plus one {@link #laneStoreBytes}
   * per declared lane (a multi-lane field pays every lane); without
   * reps ({@code ConRhs} carries none) each field pays the boxed rate.
   */
  private static long conBytes(int nargs, List<List<Jstg.Rep>> argReps) {
    long n = CON_ALLOC_BYTES;
    if (argReps == null || argReps.isEmpty()) {
      return satAdd(n, 8L * nargs);
    }
    for (List<Jstg.Rep> field : argReps) {
      if (field == null) {
        n = satAdd(n, 8);
        continue;
      }
      for (Jstg.Rep r : field) {
        n = satAdd(n, laneStoreBytes(r));
      }
    }
    return n;
  }

  private static long est(Jstg.Expr e, long acc) {
    if (acc >= BYTE_EST_CAP) {
      return BYTE_EST_CAP;
    }
    switch (e) {
      case Jstg.LitE lit -> {
        // Wide constants (ldc2_w + wide store) cost more than sipush/iconst.
        long wide = lit.lit() != null && ("float".equals(lit.lit().kind())
            || "double".equals(lit.lit().kind()) || "string".equals(lit.lit().kind())) ? 4 : 0;
        return satAdd(acc, 5 + wide);
      }
      case Jstg.App a -> {
        // Function load + wide invoke tail + per-arg loads.
        return satAdd(acc, 10 + 4L * a.args().size());
      }
      case Jstg.ConE c -> {
        // w287-e01: allocation tail plus per-lane field stores (boxed
        // tuple fields and unboxed-tuple carrier fields alike).
        return satAdd(acc, conBytes(c.args().size(), c.argReps()));
      }
      case Jstg.OpE o -> {
        // Operand loads + primop tail + result stores; branchy primops
        // (overflow probes, truncating div/rem) dominate the simple lane.
        // w287-e01: a multi-result primop additionally packs its lanes
        // into the unboxed-return carrier (allocation plus per-lane
        // stores); void lanes neither count nor charge.
        long reps = o.resultReps() == null ? 0 : o.resultReps().size();
        long pack = 0;
        if (reps >= 2) {
          long lanes = 0;
          long charge = CON_ALLOC_BYTES;
          for (Jstg.Rep r : o.resultReps()) {
            if (r != null && !r.isVoid()) {
              lanes++;
              charge = satAdd(charge, lanePackBytes(r));
            }
          }
          pack = lanes >= 2 ? charge : 0;
        }
        return satAdd(acc, 20 + 6L * o.args().size() + 3L * reps + pack);
      }
      case Jstg.TickE t -> {
        return est(t.body(), satAdd(acc, 4));
      }
      case Jstg.LetE l -> {
        long n = satAdd(acc, 12L * l.binds().size());
        for (Jstg.Bind b : l.binds()) {
          // w290-e02: a closure bind pays its capture pack (per captured
          // free variable), not a flat 12B, so capture-heavy lets charge
          // their emitted Env allocation.
          n = b.rhs() instanceof Jstg.Closure cl ? est(cl.body(), satAdd(n, closureCaptureBytes(cl)))
              : satAdd(n, b.rhs() instanceof Jstg.ConRhs cr ? conBytes(cr.args().size(), null) : 6);
        }
        return est(l.body(), n);
      }
      case Jstg.CaseE c -> {
        // Switch head + per-arm compare/branch + pattern-binder stores.
        // w290-e02: each binder pays per-rep field-read/store bytes
        // (binderStoreBytes) instead of a flat 4B, so wide/multi-lane
        // destructures charge their emitted getfield+store sequence; a
        // rep-less binder keeps the prior flat charge.
        long head = 18 + 9L * c.alts().size();
        for (Jstg.Alt a : c.alts()) {
          for (Jstg.Binder binder : a.binders()) {
            if (binder.reps() == null || binder.reps().isEmpty()) {
              head += 4;
            } else {
              for (Jstg.Rep r : binder.reps()) {
                head += binderStoreBytes(r);
              }
            }
          }
        }
        long n = est(c.scrut(), satAdd(acc, head));
        for (Jstg.Alt a : c.alts()) {
          n = est(a.rhs(), n);
        }
        return n;
      }
    }
  }

  /** Byte estimate of one outlined cold call with {@code nargs} arguments. */
  public static long coldCallBytes(int nargs) {
    if (nargs < 0) {
      throw new IllegalArgumentException("coldCallBytes requires nargs >= 0: " + nargs);
    }
    return 8 + 3L * nargs;
  }

  /**
   * w290-e02: rep-aware byte estimate of the cold call site an outlined
   * arm leaves in the hot method. The flat {@link #coldCallBytes} rate
   * (8 + 3/arg) undercharges wide parameters, whose loads take the wide
   * form past slot 3, so tier-2 residualBytes stopped lifting while the
   * true residual was still over {@link #HOT_INLINE_TARGET_BYTES}. This
   * charges the function load plus invoke/result tail (10B, matching the
   * {@code App} estimator lane) plus one load per formal lane: wide
   * lanes (int64/word64/double) 6B, reference lanes 5B, narrow scalars
   * 4B (equal to the flat App per-arg rate, so a narrow-only call site
   * tracks its re-estimate exactly), and zero-width lanes 2B (the slot
   * is still passed as the lifted token). A null rep element charges
   * the narrow-scalar rate, keeping the estimator total on unfiled
   * reps. Saturates at {@link #BYTE_EST_CAP}.
   *
   * @throws IllegalArgumentException when {@code paramReps} is null
   */
  public static long outlinedCallBytes(List<Jstg.Rep> paramReps) {
    if (paramReps == null) {
      throw new IllegalArgumentException("outlinedCallBytes requires parameter reps");
    }
    long n = 10;
    for (Jstg.Rep r : paramReps) {
      if (r == null) {
        n = satAdd(n, 4);
        continue;
      }
      n = satAdd(n, switch (r.kind()) {
        case VOID -> 2;
        case INT64, WORD64, DOUBLE -> 6;
        case LIFTED, UNLIFTED, BOXED, ADDR, VEC -> 5;
        default -> 4;
      });
    }
    return n;
  }

  /** True when {@code e}'s byte estimate fits the hot-inline budget. */
  public static boolean fitsHotInlineExpr(Jstg.Expr e) {
    return fitsHotInline((int) Math.min(Integer.MAX_VALUE, estimatedExprBytes(e)));
  }

  /** True when {@code e}'s byte estimate fits with the 80% margin. */
  public static boolean fitsHotInlineComfortablyExpr(Jstg.Expr e) {
    return fitsHotInlineComfortably((int) Math.min(Integer.MAX_VALUE, estimatedExprBytes(e)));
  }

  /**
   * Total fields a Graal-PEA-friendly constructor shape may carry
   * (w279-s2c): the widened {@code RegionEscapeLowering} bounds
   * ({@code <= 8} words + {@code <= 8} refs). Larger shapes keep the
   * legacy allocation and their existing outlined-helper lanes.
   */
  public static final int MAX_PEA_FIELDS = RegionEscapeLowering.MAX_PEA_TOTAL_FIELDS;

  /**
   * w279-s2c PEA shape gate, threshold-aligned in w280-s2c: true when a
   * {@code (words, refs)} constructor shape scalarizes (see {@code
   * RegionEscapeLowering.isPeaScalarizable}) and any minted helper for
   * the shape stays hot-inlinable, so Graal/C2 partial escape analysis
   * sees constructor and uses in one inline graph. The per-lane bounds
   * are {@code RegionEscapeLowering.MAX_WORD_FIELDS} /
   * {@code MAX_REF_FIELDS} (8 each): the old gate admitted one-lane
   * shapes up to {@link #MAX_PEA_FIELDS} fields ((9,0), (0,16)) that
   * this pass never scalarizes, minting hot helpers for Tier-2 escape
   * analysis that could never fire. Fail-closed: negative, empty, or
   * over-bound shapes refuse.
   */
  public static boolean isPeaFriendlyShape(int words, int refs) {
    if (words < 0 || refs < 0 || words > RegionEscapeLowering.MAX_WORD_FIELDS
        || refs > RegionEscapeLowering.MAX_REF_FIELDS) {
      return false;
    }
    int total = words + refs;
    return total >= 1 && total <= MAX_PEA_FIELDS
        && fitsHotInline((int) estimatedHelperBytes(words, refs, false));
  }

  /**
   * Worst-case {@code code_length} of one minted helper: every lane costs
   * at most 12 bytes (wide load/store forms and {@code ldc_w} included)
   * plus a 16-byte tail. Pure upper bound; valid shapes never exceed the
   * Tier-2 budget (256 lanes/shape is about 6.2 KiB of bounce code).
   */
  public static long estimatedHelperBytes(int words, int refs, boolean bounce) {
    if (words < 0 || refs < 0) {
      return Long.MAX_VALUE;
    }
    return 12L * ((long) words + refs) + 16;
  }

  /** True when a helper of this shape compiles cleanly at Tier 2. */
  public static boolean fitsTier2Compile(int words, int refs, boolean bounce) {
    return estimatedHelperBytes(words, refs, bounce) < TIER2_HUGE_METHOD_LIMIT;
  }

  /**
   * Fail-closed shape gate (w278-s2d): lanes are register-bank counts, so
   * a negative or over-capacity shape (or one whose helper would cross
   * the Tier-2 huge-method budget) refuses deterministically instead of
   * minting an uncallable helper or dying on a cryptic array error.
   */
  private static void requireShape(int words, int refs, boolean bounce) {
    if (words < 0 || refs < 0 || words > Abi.REGISTER_CAPACITY
        || refs > Abi.REGISTER_CAPACITY || !fitsTier2Compile(words, refs, bounce)) {
      throw new IllegalArgumentException(
          "invalid outlined helper shape: " + words + "w" + refs + "r bounce=" + bounce);
    }
  }

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  /**
   * See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
   * the lane array descriptors below are class-load constants. {@code
   * ClassDesc.arrayType()} allocates a fresh descriptor per call, so the
   * per-helper bounce bodies used to rebuild both on every outlined
   * method; the emitted bytes are identical.
   */
  private static final ClassDesc CD_LONG_ARRAY = ConstantDescs.CD_long.arrayType();
  private static final ClassDesc CD_OBJECT_ARRAY = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_OBJECT = ConstantDescs.CD_Object;
  private static final ClassDesc CD_INT = ConstantDescs.CD_int;
  private static final ClassDesc CD_LONG = ConstantDescs.CD_long;
  private static final ClassDesc CD_VOID = ConstantDescs.CD_void;
  private static final MethodTypeDesc MT_PUSH_W =
      MethodTypeDesc.of(CD_VOID, CD_LONG);
  private static final MethodTypeDesc MT_PUSH_R =
      MethodTypeDesc.of(CD_VOID, CD_OBJECT);
  private static final MethodTypeDesc MT_PUSH_INFO =
      MethodTypeDesc.of(CD_VOID, CD_INFO);

  /** Minted helpers in first-use order: helper name to (words, refs, bounce). */
  private final Map<String, int[]> helpers = new LinkedHashMap<>();

  /** Mint (or reuse) the frame-materialization helper for a shape. */
  public String pushRetHelper(int words, int refs) {
    return helper(false, words, refs);
  }

  /** Mint (or reuse) the bounce-materialization helper for a shape. */
  public String bounceHelper(int words, int refs) {
    return helper(true, words, refs);
  }

  private String helper(boolean bounce, int words, int refs) {
    requireShape(words, refs, bounce);
    String name =
        (bounce ? "slowBounce$" : "slowPushRet$") + words + "w" + refs + "r";
    // B3 V2: probe before minting so repeat call sites for one shape reuse
    // the ledger entry with no per-call int[] allocation (misses still mint
    // exactly once; verdicts and names are unchanged).
    if (!helpers.containsKey(name)) {
      helpers.put(name, new int[] {words, refs, bounce ? 1 : 0});
    }
    return name;
  }

  /**
   * B3 V2: memoized helper descriptors by shape. {@link #helperMt} runs per
   * minted helper; repeated shapes across classes rebuild the identical
   * immutable {@code MethodTypeDesc}. General: keyed by lane counts only.
   */
  private static final ConcurrentHashMap<Long, MethodTypeDesc> HELPER_MT_CACHE =
      new ConcurrentHashMap<>();

  /** Method type of a minted helper: {@code (Fiber, Info, longs.., Objects..)}. */
  public static MethodTypeDesc helperMt(int words, int refs, boolean returnsInt) {
    requireShape(words, refs, returnsInt);
    long key = ((long) words << 33) | ((long) refs << 1) | (returnsInt ? 1L : 0L);
    MethodTypeDesc hit = HELPER_MT_CACHE.get(key);
    if (hit != null) {
      return hit;
    }
    ClassDesc[] params = new ClassDesc[2 + words + refs];
    params[0] = CD_FIBER;
    params[1] = CD_INFO;
    for (int i = 0; i < words; i++) {
      params[2 + i] = CD_LONG;
    }
    for (int i = 0; i < refs; i++) {
      params[2 + words + i] = CD_OBJECT;
    }
    MethodTypeDesc mt = MethodTypeDesc.of(returnsInt ? CD_INT : CD_VOID, params);
    HELPER_MT_CACHE.put(key, mt);
    return mt;
  }

  /**
   * Emit every minted helper into the class under construction. Call once
   * from {@code buildClass}, after the {@code $direct} fixpoint, so helper
   * bodies never disturb block sweeping.
   */
  public void emitHelpers(ClassBuilder clb) {
    for (Map.Entry<String, int[]> e : helpers.entrySet()) {
      String name = e.getKey();
      // See Note [B3 Compiler Lowering Perf]: one ledger read per helper
      // (the triple index used to probe the entry three times).
      int[] shape = e.getValue();
      int words = shape[0];
      int refs = shape[1];
      boolean bounce = shape[2] == 1;
      MethodTypeDesc mt = helperMt(words, refs, bounce);
      clb.withMethodBody(name, mt,
          ClassFile.ACC_PRIVATE | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL,
          cb -> {
            if (bounce) {
              emitBounceBody(cb, words, refs);
            } else {
              emitPushRetBody(cb, words, refs);
            }
          });
    }
  }

  /**
   * Frame-materialization body: {@code pushW*} then {@code pushR*} then
   * {@code pushContinuation}, in the exact order of the inline sites. Slots:
   * 0 = fiber, 1 = return {@code Info}, words from 2 (two slots each), then
   * refs.
   */
  private static void emitPushRetBody(CodeBuilder cb, int words, int refs) {
    int s = 2;
    for (int i = 0; i < words; i++) {
      cb.aload(0);
      cb.lload(s);
      cb.invokevirtual(CD_FIBER, "pushW", MT_PUSH_W);
      s += 2;
    }
    for (int i = 0; i < refs; i++) {
      cb.aload(0);
      cb.aload(s);
      cb.invokevirtual(CD_FIBER, "pushR", MT_PUSH_R);
      s += 1;
    }
    cb.aload(0);
    cb.aload(1);
    cb.invokevirtual(CD_FIBER, "pushContinuation", MT_PUSH_INFO);
    cb.return_();
  }

  /**
   * Bounce body: write the call arguments into the register banks, install
   * {@code next}, and return {@code CONTINUE} — the exact inline bounce
   * sequence. Slots mirror {@link #emitPushRetBody}.
   */
  private static void emitBounceBody(CodeBuilder cb, int words, int refs) {
    int s = 2;
    for (int i = 0; i < words; i++) {
      cb.aload(0);
      cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
      cb.ldc(i);
      cb.lload(s);
      cb.lastore();
      s += 2;
    }
    for (int i = 0; i < refs; i++) {
      cb.aload(0);
      cb.getfield(CD_FIBER, "r", CD_OBJECT_ARRAY);
      cb.ldc(i);
      cb.aload(s);
      cb.aastore();
      s += 1;
    }
    cb.aload(0);
    cb.aload(1);
    cb.putfield(CD_FIBER, "next", CD_INFO);
    // Folded at compile time (the Codegen precedent: ldc of the constant, so
    // generated code names no new class and the Loader allowlist is untouched).
    cb.ldc(ghcjvm.rts.Abi.CONTINUE);
    cb.ireturn();
  }

  /**
   * Measured {@code code_length} bytes of one method in built class bytes
   * (the same {@code CodeAttribute.codeLength()} the post-build assertion
   * uses).
   *
   * @throws IllegalArgumentException when the method has no code
   */
  public static int codeBytes(byte[] classBytes, String methodName) {
    ClassModel cm = ClassFile.of().parse(classBytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalArgumentException("no measurable code: " + methodName);
      }
      return attr.codeLength();
    }
    throw new IllegalArgumentException("no such method: " + methodName);
  }
}
