// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_double;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code double} family (SPEC-GEN S2b, R2): {@code Double#} arithmetic,
 * comparisons (NaN compares false except under {@code /=}), conversions and
 * bit casts. Emitters moved from {@code Primops}; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/double.json}.
 */
public final class DoubleFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "double";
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
  private static final MethodTypeDesc DDD_D =
      MethodTypeDesc.of(CD_double, CD_double, CD_double, CD_double);

  /**
   * B3: cold arity-refusal builder shared by all double lanes (no per-name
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
        "double " + op + " emitter physical slot arity: saw ("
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
    // Double#. NaN compares false except under /=.
    out.put("+##", checked("+##", 2, 1, EmitterSupport.doubleBinary(CodeBuilder::dadd)));
    out.put("-##", checked("-##", 2, 1, EmitterSupport.doubleBinary(CodeBuilder::dsub)));
    out.put("*##", checked("*##", 2, 1, EmitterSupport.doubleBinary(CodeBuilder::dmul)));
    out.put("/##", checked("/##", 2, 1, EmitterSupport.doubleBinary(CodeBuilder::ddiv)));
    out.put("fmaddDouble#", checked("fmaddDouble#", 3, 1, fusedMultiplyAdd(false, false)));
    out.put("fmsubDouble#", checked("fmsubDouble#", 3, 1, fusedMultiplyAdd(true, false)));
    out.put("fnmaddDouble#", checked("fnmaddDouble#", 3, 1, fusedMultiplyAdd(false, true)));
    out.put("fnmsubDouble#", checked("fnmsubDouble#", 3, 1, fusedMultiplyAdd(true, true)));
    out.put("==##", checked("==##", 2, 1, EmitterSupport.doubleCompare(false, CodeBuilder::ifeq)));
    out.put("/=##", checked("/=##", 2, 1, EmitterSupport.doubleCompare(false, CodeBuilder::ifne)));
    out.put("<##", checked("<##", 2, 1, EmitterSupport.doubleCompare(true, CodeBuilder::iflt)));
    out.put("<=##", checked("<=##", 2, 1, EmitterSupport.doubleCompare(true, CodeBuilder::ifle)));
    out.put(">##", checked(">##", 2, 1, EmitterSupport.doubleCompare(false, CodeBuilder::ifgt)));
    out.put(">=##", checked(">=##", 2, 1, EmitterSupport.doubleCompare(false, CodeBuilder::ifge)));
    // Sign-bit flip on the long carrier: bit-exact negation (NaN payloads
    // preserved, -0.0 interchanges with +0.0) with no conversion calls, so
    // small double workers stay well under the C2 inline budget.
    // Mirrors fabsDouble#.
    out.put("negateDouble#", checked("negateDouble#", 1, 1, EmitterSupport.unary(cb -> {
      cb.ldc(Long.MIN_VALUE);
      cb.lxor();
    })));
    out.put("double2Int#", checked("double2Int#", 1, 1, (cb, a, r) -> {
      loadDouble(cb, a[0]);
      cb.d2l();
      cb.lstore(r[0]);
    }));
    // Math.sqrt is correctly rounded (its specification); fabs clears the sign bit, as C fabs does.
    out.put("sqrtDouble#", directMathDouble("sqrtDouble#", "sqrt"));
    out.put("fabsDouble#", checked("fabsDouble#", 1, 1, EmitterSupport.unary(cb -> {
      cb.ldc(Long.MAX_VALUE);
      cb.land();
    })));
    out.put("castDoubleToWord64#", checked("castDoubleToWord64#", 1, 1, EmitterSupport.unary(cb -> {})));
    out.put("castWord64ToDouble#", checked("castWord64ToDouble#", 1, 1, EmitterSupport.unary(cb -> {})));
    // B3 shared long-swap helper: decode swaps go through
    // EmitterSupport.swapTopLongs (see Note [B3 Arith Descriptor and
    // Constant Sharing]); emission is unchanged.
    // Narrowing rounds to nearest, ties to even (JVM d2f), matching native
    // cvtsd2ss/FCVT on the measured ties, subnormal and overflow edges.
    out.put("double2Float#", checked("double2Float#", 1, 1, (cb, a, r) -> {
      loadDouble(cb, a[0]);
      cb.d2f();
      EmitterSupport.storeFloat(cb, r[0]);
    }));
    // Bit-exact decodes (Goal 0024 FP-decode slice, C1 section (a)): pure
    // integer decomposition of the raw binary64 bits, verbatim from pinned
    // StgPrimFloat.c (__decodeDouble_2Int 139-181, __decodeDouble_Int64
    // 185-207). No FP op, no Math call. All result values are held on the
    // stack and stored r[0..n] in forward table order; result slots are
    // never read, and every lload(a[0]) precedes the first lstore, so
    // arg/result aliasing is safe by construction.
    out.put("decodeDouble_2Int#", checked("decodeDouble_2Int#", 1, 4, (cb, a, r) -> {
      var zero = cb.newLabel();
      var stores = cb.newLabel();
      emitDecodeDouble(cb, a[0], zero);
      // Nonzero [I, M]: unpack to [exp, lo, hi], then push the raw sign.
      cb.dup2();
      cb.ldc(0xFFFFFFFFL);
      cb.land();
      EmitterSupport.swapTopLongs(cb);
      cb.bipush(32);
      cb.lushr();
      var neg = cb.newLabel();
      cb.lload(a[0]);
      cb.lconst_0();
      cb.lcmp();
      cb.iflt(neg);
      cb.lconst_1();
      cb.goto_(stores);
      cb.labelBinding(neg);
      cb.ldc(-1L);
      cb.goto_(stores);
      // Zero [bits]: FPEXACT-001 raw sign, (1,0,0,0) / (-1,0,0,0).
      cb.labelBinding(zero);
      cb.lconst_0();
      cb.lcmp();
      var zneg = cb.newLabel();
      cb.iflt(zneg);
      cb.lconst_0();
      cb.lconst_0();
      cb.lconst_0();
      cb.lconst_1();
      cb.goto_(stores);
      cb.labelBinding(zneg);
      cb.lconst_0();
      cb.lconst_0();
      cb.lconst_0();
      cb.ldc(-1L);
      cb.labelBinding(stores);
      cb.lstore(r[0]);
      cb.lstore(r[1]);
      cb.lstore(r[2]);
      cb.lstore(r[3]);
    }));
    out.put("decodeDouble_Int64#", checked("decodeDouble_Int64#", 1, 2, (cb, a, r) -> {
      var zero = cb.newLabel();
      var stores = cb.newLabel();
      emitDecodeDouble(cb, a[0], zero);
      // Nonzero [I, M]: signed mantissa from the raw sign bit.
      var neg = cb.newLabel();
      cb.lload(a[0]);
      cb.lconst_0();
      cb.lcmp();
      cb.iflt(neg);
      cb.goto_(stores);
      cb.labelBinding(neg);
      cb.lneg();
      cb.goto_(stores);
      // Zero [bits]: explicit (0, 0), never routed through man_sign.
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

  /** MY_DMINEXP (StgPrimFloat.c:31): DBL_MIN_EXP - DBL_MANT_DIG - 1. */
  private static final long D_MINEXP = -1075L;
  /** DHIGHBIT (StgPrimFloat.c:33) shifted into the packed mantissa lane. */
  private static final long D_HIDDEN_BIT = 1L << 52;

  /**
   * Shared binary64 decomposition (C {@code __decodeDouble_2Int} 154-179, long
   * domain; packed mantissa {@code M = (man_high<<32)|man_low} bisimulates the
   * C high/low pair bit-for-bit, including carry across the lane boundary).
   * Emits the zero test branching to {@code zero} with {@code [bits]} on the
   * stack; the fallthrough leaves {@code [I, M]} (exponent, mantissa).
   */
  private static void emitDecodeDouble(CodeBuilder cb, int arg, Label zero) {
    cb.lload(arg);
    cb.dup2();
    cb.ldc(0x7FFFFFFFFFFFFFFFL);
    cb.land();
    cb.lconst_0();
    cb.lcmp();
    cb.ifeq(zero);
    // Nonzero [bits]: M = ((high & 0xFFFFF)<<32) | low.
    cb.dup2();
    cb.ldc(0xFFFFFFFFL);
    cb.land();
    EmitterSupport.swapTopLongs(cb);
    cb.bipush(32);
    cb.lushr();
    cb.ldc(0xFFFFFL);
    cb.land();
    cb.bipush(32);
    cb.lshl();
    EmitterSupport.swapTopLongs(cb);
    cb.lor();
    // I = ((high>>>20) & 0x7FF) + MY_DMINEXP.
    cb.lload(arg);
    cb.bipush(32);
    cb.lushr();
    cb.bipush(20);
    cb.lushr();
    cb.ldc(0x7FFL);
    cb.land();
    cb.ldc(1075L);
    cb.lsub();
    EmitterSupport.swapTopLongs(cb);
    // Normal (I != MY_DMINEXP): add the hidden bit; else normalize (<=52).
    var denorm = cb.newLabel();
    var join = cb.newLabel();
    EmitterSupport.swapTopLongs(cb);
    cb.dup2();
    cb.ldc(D_MINEXP);
    cb.lcmp();
    cb.ifeq(denorm);
    EmitterSupport.swapTopLongs(cb);
    cb.ldc(D_HIDDEN_BIT);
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
    cb.ldc(D_HIDDEN_BIT);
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
  }

  /*
   * Note [W290 FP Scalar Lane Conversion Elimination]
   *
   * <p>Every {@code Double#} lane previously spelled out the same
   * {@code lload}/{@code longBitsToDouble} load conversion and
   * {@code doubleToRawLongBits}/{@code lstore} store conversion inline
   * (seven source sites), and the plain and negated fused bodies duplicated
   * the whole three-operand conversion sequence. {@link #loadDouble} and
   * {@link #storeDouble} are now the single emission site for each
   * conversion, and one parameterized {@link #fusedMultiplyAdd} body serves
   * all four fused lanes. Emission is byte-identical: the helpers expand
   * to exactly the former instruction sequences in the former order.
   */
  /** Sole emission site for the raw-bits carrier load conversion. */
  private static void loadDouble(CodeBuilder cb, int slot) {
    cb.lload(slot);
    cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
  }

  /** Sole emission site for the raw-bits carrier store conversion. */
  private static void storeDouble(CodeBuilder cb, int slot) {
    cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
    cb.lstore(slot);
  }

  /**
   * Direct {@code java.lang.Math} unary lane on the raw-bits carrier:
   * {@code longBitsToDouble}, {@code Math.<method>}, then
   * {@code doubleToRawLongBits}. {@code Math.sqrt} is correctly rounded
   * per its specification, as C {@code sqrt} is. {@code Math} calls are
   * strict and intrinsic-eligible, with no RTS/native stub on the path.
   * Mirrors {@code FloatFamily.directMathFloat} and the direct lanes of
   * {@code NativeMathFamily} (Note [W288 Direct Math Transcendentals]).
   */
  private static Primops.Emitter directMathDouble(String op, String method) {
    return checked(op, 1, 1, (cb, a, r) -> {
      loadDouble(cb, a[0]);
      cb.invokestatic(EmitterSupport.CD_MATH, method, EmitterSupport.D_D);
      storeDouble(cb, r[0]);
    });
  }

  /**
   * One fused body for all four lanes. The pinned GHC scalar fallback
   * implements fmsub as {@code fma(x,y,-z)}; the negated forms match GHC's
   * scalar FNMAdd/FNMSub fallback by negating the second operand before the
   * single-rounding {@code fma} ({@code fma(x,-y,z)} / {@code fma(x,-y,-z)}),
   * exactly the operand bits {@link FloatLaneLowering} feeds the same
   * {@code Math.fma} call, so the two lowerings of one primop agree
   * bit-for-bit on every input: finite values share one real, and NaN
   * payload propagation (left to the implementation by IEEE 754) sees
   * identical inputs. Negating the first operand instead would flip which
   * NaN payload survives whenever {@code x} or {@code y} is NaN (w190-08).
   * See Note [W290 FP Scalar Lane Conversion Elimination].
   */
  private static Primops.Emitter fusedMultiplyAdd(boolean subtract, boolean negateSecond) {
    return (cb, a, r) -> {
      loadDouble(cb, a[0]);
      loadDouble(cb, a[1]);
      if (negateSecond) {
        cb.dneg();
      }
      loadDouble(cb, a[2]);
      if (subtract) {
        cb.dneg();
      }
      cb.invokestatic(EmitterSupport.CD_MATH, "fma", DDD_D);
      storeDouble(cb, r[0]);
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
