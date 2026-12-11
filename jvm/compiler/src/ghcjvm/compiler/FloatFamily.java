// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_float;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code float} family (SPEC-GEN S2b, R2): {@code Float#} arithmetic,
 * comparisons (NaN compares false except under {@code /=}), conversions and
 * bit casts. Emitters moved from {@code Primops}; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/float.json}.
 */
public final class FloatFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "float";
  }

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();
  private static final MethodTypeDesc FFF_F =
      MethodTypeDesc.of(CD_float, CD_float, CD_float, CD_float);

  /**
   * B3: cold arity-refusal builder shared by all float lanes (no per-name
   * duplication). The {@code checked} guard keeps only the length tests
   * plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "float " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Float#. NaN compares false except under /=.
    out.put("plusFloat#", checked("plusFloat#", 2, 1, EmitterSupport.floatBinary(CodeBuilder::fadd)));
    out.put("minusFloat#", checked("minusFloat#", 2, 1, EmitterSupport.floatBinary(CodeBuilder::fsub)));
    out.put("timesFloat#", checked("timesFloat#", 2, 1, EmitterSupport.floatBinary(CodeBuilder::fmul)));
    out.put("divideFloat#", checked("divideFloat#", 2, 1, EmitterSupport.floatBinary(CodeBuilder::fdiv)));
    out.put("fmaddFloat#", checked("fmaddFloat#", 3, 1, fusedMultiplyAdd(false, false)));
    out.put("fmsubFloat#", checked("fmsubFloat#", 3, 1, fusedMultiplyAdd(true, false)));
    out.put("fnmaddFloat#", checked("fnmaddFloat#", 3, 1, fusedMultiplyAdd(false, true)));
    out.put("fnmsubFloat#", checked("fnmsubFloat#", 3, 1, fusedMultiplyAdd(true, true)));
    out.put("eqFloat#", checked("eqFloat#", 2, 1, EmitterSupport.floatCompare(false, CodeBuilder::ifeq)));
    out.put("neFloat#", checked("neFloat#", 2, 1, EmitterSupport.floatCompare(false, CodeBuilder::ifne)));
    out.put("ltFloat#", checked("ltFloat#", 2, 1, EmitterSupport.floatCompare(true, CodeBuilder::iflt)));
    out.put("leFloat#", checked("leFloat#", 2, 1, EmitterSupport.floatCompare(true, CodeBuilder::ifle)));
    out.put("gtFloat#", checked("gtFloat#", 2, 1, EmitterSupport.floatCompare(false, CodeBuilder::ifgt)));
    out.put("geFloat#", checked("geFloat#", 2, 1, EmitterSupport.floatCompare(false, CodeBuilder::ifge)));
    // Sign-bit flip on the long carrier: bit-exact negation (NaN payloads
    // preserved, -0.0 interchanges with +0.0) with no conversion calls, so
    // small float workers stay well under the C2 inline budget. The carrier
    // is zero-extended, so only float bit 31 moves. Mirrors fabsFloat#.
    out.put("negateFloat#", checked("negateFloat#", 1, 1, EmitterSupport.unary(cb -> {
      cb.ldc(0x80000000L);
      cb.lxor();
    })));
    out.put("fabsFloat#", checked("fabsFloat#", 1, 1, EmitterSupport.unary(cb -> {
      cb.ldc(0x7FFF_FFFFL);
      cb.land();
    })));
    out.put("castFloatToWord32#", checked("castFloatToWord32#", 1, 1, EmitterSupport.unary(cb -> {})));
    out.put("castWord32ToFloat#", checked("castWord32ToFloat#", 1, 1, EmitterSupport.unary(cb -> {})));
    // Double-intermediate sqrt via f2d/Math.sqrt/d2f (see directMathFloat).
    out.put("sqrtFloat#", directMathFloat("sqrtFloat#", "sqrt"));
    // JVM f2l: NaN to zero, out of range saturates. Native float2Int# is
    // undefined there (x86 yields integer-indefinite); ARM64 saturates like
    // f2l. The defined finite domain [-2^63,2^63) truncates toward zero.
    out.put("float2Int#", checked("float2Int#", 1, 1, (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      cb.f2l();
      cb.lstore(r[0]);
    }));
    // B3 shared long-swap helper: decode swaps go through
    // EmitterSupport.swapTopLongs (see Note [B3 Arith Descriptor and
    // Constant Sharing]); emission is unchanged.
    // Widening is exact: every binary32 value is representable in binary64.
    out.put("float2Double#", checked("float2Double#", 1, 1, (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      cb.f2d();
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    }));
    // Bit-exact decode (Goal 0024 FP-decode slice, C1 section (a)): pure
    // integer decomposition of the raw binary32 bits, verbatim from pinned
    // StgPrimFloat.c (__decodeFloat_Int 215-257). No FP op, no Math call.
    // Both results are held on the stack and stored r[0..1] in forward
    // table order; result slots are never read, and every lload(a[0])
    // precedes the first lstore, so arg/result aliasing is safe.
    out.put("decodeFloat_Int#", checked("decodeFloat_Int#", 1, 2, (cb, a, r) -> {
      var zero = cb.newLabel();
      var stores = cb.newLabel();
      // Zero test on the low 32 bits (input is zero-extended binary32).
      cb.lload(a[0]);
      cb.dup2();
      cb.ldc(0x7FFFFFFFL);
      cb.land();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(zero);
      // Nonzero [w]: I = ((w>>>23) & 0xFF) + MY_FMINEXP; M = w & 0x7FFFFF.
      cb.dup2();
      cb.bipush(23);
      cb.lushr();
      cb.ldc(0xFFL);
      cb.land();
      cb.ldc(150L);
      cb.lsub();
      EmitterSupport.swapTopLongs(cb);
      cb.ldc(0x7FFFFFL);
      cb.land();
      // Normal (I != MY_FMINEXP): add the hidden bit; else normalize (<=23).
      var denorm = cb.newLabel();
      var join = cb.newLabel();
      EmitterSupport.swapTopLongs(cb);
      cb.dup2();
      cb.ldc(F_MINEXP);
      cb.lcmp();
      cb.ifeq(denorm);
      EmitterSupport.swapTopLongs(cb);
      cb.ldc(F_HIDDEN_BIT);
      cb.lor();
      cb.goto_(join);
      cb.labelBinding(denorm);
      EmitterSupport.swapTopLongs(cb);
      EmitterSupport.swapTopLongs(cb);
      cb.lconst_1();
      cb.ladd();
      EmitterSupport.swapTopLongs(cb);
      var head = cb.newLabel();
      cb.labelBinding(head);
      cb.dup2();
      cb.ldc(F_HIDDEN_BIT);
      cb.land();
      cb.lconst_0();
      cb.lcmp();
      cb.ifne(join);
      cb.iconst_1();
      cb.lshl();
      EmitterSupport.swapTopLongs(cb);
      cb.lconst_1();
      cb.lsub();
      EmitterSupport.swapTopLongs(cb);
      cb.goto_(head);
      cb.labelBinding(join);
      // Negate the mantissa iff the raw sign bit is set.
      var pos = cb.newLabel();
      cb.lload(a[0]);
      cb.ldc(0x80000000L);
      cb.land();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(pos);
      cb.lneg();
      cb.labelBinding(pos);
      cb.goto_(stores);
      // Zero [w]: C writes both outputs (StgPrimFloat.c:228-230): (0, 0).
      cb.labelBinding(zero);
      cb.pop2();
      cb.lconst_0();
      cb.lconst_0();
      cb.labelBinding(stores);
      cb.lstore(r[0]);
      cb.lstore(r[1]);
    }));
    return Map.copyOf(out);
  }

  /** MY_FMINEXP (StgPrimFloat.c:36): FLT_MIN_EXP - FLT_MANT_DIG - 1. */
  private static final long F_MINEXP = -150L;
  /** FHIGHBIT (StgPrimFloat.c:37). */
  private static final long F_HIDDEN_BIT = 0x800000L;

  /**
   * Direct {@code java.lang.Math} unary lane on the double carrier:
   * widen with {@code f2d} (exact), call {@code Math.<method>}, narrow
   * with {@code d2f}, and store through the zero-extending float lane.
   * The double intermediate is the {@code sqrt} lane's proven shape: a C
   * sweep was reported over 2139095040 non-negative finite patterns incl
   * +0 with zero observed divergences; no retained run record exists, so
   * no universal {@code sqrtf} equivalence is claimed. {@code Math} calls
   * are strict and intrinsic-eligible, with no RTS/native stub on the
   * path. Mirrors {@code DoubleFamily.directMathDouble} and the direct
   * lanes of {@code NativeMathFamily} (Note [W288 Direct Math
   * Transcendentals]).
   */
  private static Primops.Emitter directMathFloat(String op, String method) {
    return checked(op, 1, 1, (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      cb.f2d();
      cb.invokestatic(EmitterSupport.CD_MATH, method, EmitterSupport.D_D);
      cb.d2f();
      EmitterSupport.storeFloat(cb, r[0]);
    });
  }

  /*
   * Note [W290 FP Scalar Lane Conversion Elimination]
   *
   * <p>The plain and negated fused bodies previously duplicated the whole
   * three-operand {@code loadFloat}/{@code storeFloat} conversion sequence.
   * One parameterized {@link #fusedMultiplyAdd} body now serves all four
   * fused lanes, emitting each operand conversion exactly once in the
   * former order; {@code Math.fma} rounds once and negating {@code z} for
   * fmsub adds no rounding step. Emission is byte-identical to the two
   * former bodies. Mirrors {@code DoubleFamily} (same Note title).
   */
  /**
   * Match GHC's scalar FNMAdd/FNMSub fallback by negating an operand before
   * the single-rounding {@code fma} when {@code negateSecond} holds. The
   * negated operand is the second one ({@code fma(x,-y,z)} /
   * {@code fma(x,-y,-z)}), exactly the operand bits {@link FloatLaneLowering}
   * feeds the same {@code Math.fma} call, so the two lowerings of one
   * primop agree bit-for-bit on every input: finite values share one real,
   * and NaN payload propagation (left to the implementation by IEEE 754)
   * sees identical inputs. Negating the first operand instead would flip
   * which NaN payload survives whenever {@code x} or {@code y} is NaN
   * (w190-08). See Note [W290 FP Scalar Lane Conversion Elimination].
   */
  private static Primops.Emitter fusedMultiplyAdd(boolean subtract, boolean negateSecond) {
    return (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      EmitterSupport.loadFloat(cb, a[1]);
      if (negateSecond) {
        cb.fneg();
      }
      EmitterSupport.loadFloat(cb, a[2]);
      if (subtract) {
        cb.fneg();
      }
      cb.invokestatic(EmitterSupport.CD_MATH, "fma", FFF_F);
      EmitterSupport.storeFloat(cb, r[0]);
    };
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
