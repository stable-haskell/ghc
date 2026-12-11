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

  /** Saturation cap for {@link #estimatedExprBytes} (overflow-proof). */
  private static final long BYTE_EST_CAP = 1L << 22;

  /**
   * w283-s6c: conservative upper-bound {@code code_length} estimate of an
   * expression as lowered into one hot {@code $direct} method: loads cost
   * ~3B/arg, calls/allocations a wide-invoke tail, a case a switch tail
   * plus ~5B/alternative, lets their thunk allocations. Saturates at
   * {@link #BYTE_EST_CAP}. This is the byte-side companion to
   * {@code ColdArmOutlining}'s AST-weight budget: 400 weight nodes can
   * still exceed the 325B hot-inline budget, so outlining decisions key
   * on bytes. Pure and shape-only (zero symbol recognition).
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

  private static long est(Jstg.Expr e, long acc) {
    if (acc >= BYTE_EST_CAP) {
      return BYTE_EST_CAP;
    }
    switch (e) {
      case Jstg.LitE ignored -> {
        return satAdd(acc, 5);
      }
      case Jstg.App a -> {
        return satAdd(acc, 8 + 3L * a.args().size());
      }
      case Jstg.ConE c -> {
        return satAdd(acc, 10 + 3L * c.args().size());
      }
      case Jstg.OpE o -> {
        return satAdd(acc, 8 + 3L * o.args().size());
      }
      case Jstg.TickE t -> {
        return est(t.body(), satAdd(acc, 4));
      }
      case Jstg.LetE l -> {
        long n = satAdd(acc, 10L * l.binds().size());
        for (Jstg.Bind b : l.binds()) {
          n = b.rhs() instanceof Jstg.Closure cl ? est(cl.body(), satAdd(n, 6))
              : satAdd(n, b.rhs() instanceof Jstg.ConRhs cr ? 10 + 3L * cr.args().size() : 6);
        }
        return est(l.body(), n);
      }
      case Jstg.CaseE c -> {
        long n = est(c.scrut(), satAdd(acc, 10 + 5L * c.alts().size()));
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

  /** True when {@code e}'s byte estimate fits the hot-inline budget. */
  public static boolean fitsHotInlineExpr(Jstg.Expr e) {
    return fitsHotInline((int) Math.min(Integer.MAX_VALUE, estimatedExprBytes(e)));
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
