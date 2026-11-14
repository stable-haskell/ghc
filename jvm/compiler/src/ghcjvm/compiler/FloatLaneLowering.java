// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_Float;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Optional;
import java.util.OptionalLong;

/**
 * W19-1: native JVM {@code double}/{@code float} lanes and FP peepholes.
 *
 * <p>Two independent pieces live here so {@code Codegen} stays small:
 *
 * <ul>
 *   <li>Lane helpers: the JVM descriptor and local-slot width of each
 *   {@link Rep} lane, plus the raw-bits &lt;-&gt; native conversions used
 *   exactly once at ABI/spill boundaries. Inside {@code $pure}/{@code
 *   $pureRec} workers (private methods whose descriptors are built by the
 *   same helpers on both sides) {@code Double#}/{@code Float#} ride native
 *   {@code double}/{@code float} locals and operand-stack slots
 *   ({@code dload}/{@code dstore}, {@code DADD}, ...), with zero
 *   {@code longBitsToDouble}/{@code doubleToRawLongBits} traffic. The
 *   cross-module {@code $direct} ABI is untouched (every word lane stays a
 *   {@code long}, FP values as raw bits), so no caller can hit
 *   {@code NoSuchMethodError}: conversions happen once at the call-site
 *   shim, never per arithmetic op.</li>
 *   <li>JSTG peepholes: {@code /##}/{@code divideFloat#} by an exact
 *   positive binary power ({@code 0.5}, {@code 2.0}, {@code 4.0}, ...)
 *   rewrites to multiplication by the exact reciprocal. Both spell the same
 *   real number (the reciprocal of a normal binary power is exact), each is
 *   a single correctly-rounded operation, and a single NaN input propagates
 *   identically through either opcode, so the rewrite is bit-identical for
 *   every input including {@code -0.0}, infinities, NaNs (any payload) and
 *   subnormals; the committed check verifies this bit-for-bit. Deliberately
 *   <em>not</em> done: fusing {@code (a *## b) +## c} into {@code Math.fma}
 *   (single rounding differs observably from the two roundings the program
 *   spells; native GHC on AArch64 does not fuse either, and differential
 *   checks pin exact bits), and rewriting {@code *## 2.0} to {@code x + x}
 *   (IEEE 754-2008 §6.2 only says a NaN result <em>should</em> be the input
 *   NaN, so mul-vs-add payload propagation may differ across JVM/CPU; the
 *   div-by-pow2 case is safe because both spellings propagate the same
 *   single NaN input through the same binary-op rule). Only the explicit
 *   {@code fmaDouble#}/{@code fmsubDouble#}/{@code fnmaddDouble#}/
 *   {@code fnmsubDouble#} (and float twins) lower to {@code Math.fma}.</li>
 * </ul>
 *
 * <p>NaN bit-preservation note: lane transport inside workers is native, so
 * no canonicalization happens there. The boundary conversions use the
 * {@code Raw} forms ({@code doubleToRawLongBits}/{@code floatToRawIntBits})
 * so {@code castDoubleToWord64#}-style bit inspection (where it exists)
 * observes the untouched payload; ordinary {@code +##}/{@code *##}
 * arithmetic produces canonical IEEE results exactly as the JVM opcodes do.
 */
public final class FloatLaneLowering {
  private FloatLaneLowering() {}

  /** {@code java.lang.Math} owner for pure-math invokes. */
  static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");

  static final MethodTypeDesc J_D = MethodTypeDesc.of(CD_double, CD_long);
  static final MethodTypeDesc D_J = MethodTypeDesc.of(CD_long, CD_double);
  static final MethodTypeDesc I_F = MethodTypeDesc.of(CD_float, CD_int);
  static final MethodTypeDesc F_I = MethodTypeDesc.of(CD_int, CD_float);
  static final MethodTypeDesc D_D = MethodTypeDesc.of(CD_double, CD_double);
  static final MethodTypeDesc F_F = MethodTypeDesc.of(CD_float, CD_float);
  static final MethodTypeDesc DDD_D =
      MethodTypeDesc.of(CD_double, CD_double, CD_double, CD_double);
  static final MethodTypeDesc FFF_F =
      MethodTypeDesc.of(CD_float, CD_float, CD_float, CD_float);

  /** JVM local-slot width of one lane: float takes one slot, all else two/one. */
  public static int slotSize(Rep rep) {
    if (rep.isRef() || rep.kind() == Rep.Kind.FLOAT) {
      return 1;
    }
    return 2;
  }

  /** JVM carrier of one lane in a private-worker descriptor. */
  public static ClassDesc laneDesc(Rep rep) {
    if (rep.isRef()) {
      return ClassDesc.of("java.lang.Object");
    }
    return switch (rep.kind()) {
      case DOUBLE -> CD_double;
      case FLOAT -> CD_float;
      default -> CD_long;
    };
  }

  /** Method type for a private-worker entry with the given lanes. */
  public static MethodTypeDesc workerMt(List<Rep> params, Rep result) {
    ClassDesc[] ps = new ClassDesc[params.size() + 1];
    ps[0] = ClassDesc.of("ghcjvm.rts.Fiber");
    for (int i = 0; i < params.size(); i++) {
      ps[i + 1] = laneDesc(params.get(i));
    }
    return MethodTypeDesc.of(laneDesc(result), ps);
  }

  /** Stack,... */
  public static void emitLongBitsToDouble(CodeBuilder cb) {
    cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
  }

  /** Stack {@code double} to raw {@code long} bits (payload-preserving). */
  public static void emitDoubleToLongBits(CodeBuilder cb) {
    cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
  }

  /** Stack zero-extended {@code long} bits to {@code float}. */
  public static void emitLongBitsToFloat(CodeBuilder cb) {
    cb.l2i();
    cb.invokestatic(CD_Float, "intBitsToFloat", I_F);
  }

  /** Stack {@code float} to zero-extended {@code long} raw bits. */
  public static void emitFloatToLongBits(CodeBuilder cb) {
    cb.invokestatic(CD_Float, "floatToRawIntBits", F_I);
    cb.i2l();
    cb.ldc(0xFFFF_FFFFL);
    cb.land();
  }

  /** Load a native lane local. */
  public static void loadLane(CodeBuilder cb, int slot, Rep rep) {
    if (rep.isRef()) {
      cb.aload(slot);
    } else if (rep.kind() == Rep.Kind.DOUBLE) {
      cb.dload(slot);
    } else if (rep.kind() == Rep.Kind.FLOAT) {
      cb.fload(slot);
    } else {
      cb.lload(slot);
    }
  }

  /** Store the stack top into a native lane local. */
  public static void storeLane(CodeBuilder cb, int slot, Rep rep) {
    if (rep.isRef()) {
      cb.astore(slot);
    } else if (rep.kind() == Rep.Kind.DOUBLE) {
      cb.dstore(slot);
    } else if (rep.kind() == Rep.Kind.FLOAT) {
      cb.fstore(slot);
    } else {
      cb.lstore(slot);
    }
  }

  /**
   * Whether {@code op} is a float division by an exact positive binary power
   * that {@link #tryDivPow2} would rewrite. Test hook (documents intent).
   */
  public static boolean isDivPow2Candidate(OpE op) {
    return tryDivPow2(op).isPresent();
  }

  /**
   * Peephole: {@code /## x P} to {@code *## x (1/P)} (and the float twin)
   * for exact positive binary powers {@code P} with a normal reciprocal.
   * Returns the rewritten operation, or empty when the divisor is not such a
   * constant (including {@code -0.0}, {@code 0.0}, negatives, NaN, infinities
   * and subnormal powers, all conservatively left alone).
   */
  public static Optional<OpE> tryDivPow2(OpE op) {
    if (!"primop".equals(op.op().k()) || op.args() == null || op.args().size() != 2) {
      return Optional.empty();
    }
    String name = op.op().name();
    boolean isDouble = "/##".equals(name);
    boolean isFloat = "divideFloat#".equals(name);
    if (!isDouble && !isFloat) {
      return Optional.empty();
    }
    Arg divisor = op.args().get(1);
    if (!(divisor instanceof LitArg la)) {
      return Optional.empty();
    }
    Lit lit = la.lit();
    OptionalLong recip;
    String mulName;
    Lit recipLit;
    if (isDouble) {
      if (!"double".equals(lit.kind()) || lit.bits() == null) {
        return Optional.empty();
      }
      long bits;
      try {
        bits = Long.parseUnsignedLong(lit.bits(), 16);
      } catch (NumberFormatException e) {
        return Optional.empty();
      }
      recip = reciprocalPow2Double(bits);
      if (recip.isEmpty()) {
        return Optional.empty();
      }
      mulName = "*##";
      recipLit = new Lit("double", null, null, Long.toHexString(recip.getAsLong()),
          null, null, null, null);
    } else {
      if (!"float".equals(lit.kind()) || lit.bits() == null) {
        return Optional.empty();
      }
      long bits;
      try {
        bits = Long.parseLong(lit.bits(), 16);
      } catch (NumberFormatException e) {
        return Optional.empty();
      }
      recip = reciprocalPow2Float((int) bits);
      if (recip.isEmpty()) {
        return Optional.empty();
      }
      mulName = "timesFloat#";
      recipLit = new Lit("float", null, null, Integer.toHexString((int) recip.getAsLong()),
          null, null, null, null);
    }
    Op mul = new Op(op.op().k(), mulName, op.op().unit(), op.op().conv(),
        op.op().safety(), op.op().target(), op.op().isFunction());
    List<Arg> args = List.of(op.args().get(0), new LitArg(recipLit));
    return Optional.of(new OpE(mul, args, op.resultReps(), op.resultTycon()));
  }

  /**
   * Exact reciprocal of a raw-bits double power of two, when both the value
   * and its reciprocal are normal (exponent magnitude at most 1022).
   */
  static OptionalLong reciprocalPow2Double(long bits) {
    double v = Double.longBitsToDouble(bits);
    if (Double.isNaN(v) || Double.isInfinite(v) || v == 0.0 || v < 0.0) {
      return OptionalLong.empty();
    }
    int e = Math.getExponent(v);
    if (v != Math.scalb(1.0, e) || e < -1022 || e > 1022) {
      return OptionalLong.empty();
    }
    double r = Math.scalb(1.0, -e);
    if (1.0 / r != v) {
      return OptionalLong.empty();
    }
    return OptionalLong.of(Double.doubleToRawLongBits(r));
  }

  /**
   * Exact reciprocal of a raw-bits (low 32) float power of two, when both the
   * value and its reciprocal are normal (exponent magnitude at most 126).
   */
  static OptionalLong reciprocalPow2Float(int bits) {
    float v = Float.intBitsToFloat(bits);
    if (Float.isNaN(v) || Float.isInfinite(v) || v == 0.0f || v < 0.0f) {
      return OptionalLong.empty();
    }
    int e = Math.getExponent(v);
    if (v != Math.scalb(1.0f, e) || e < -126 || e > 126) {
      return OptionalLong.empty();
    }
    float r = Math.scalb(1.0f, -e);
    if (1.0f / r != v) {
      return OptionalLong.empty();
    }
    return OptionalLong.of(Float.floatToRawIntBits(r) & 0xFFFF_FFFFL);
  }

  /** Stack FP binary op by primop name (two native values to one). */
  public static void emitFpBinary(String name, CodeBuilder cb) {
    switch (name) {
      case "+##" -> cb.dadd();
      case "-##" -> cb.dsub();
      case "*##" -> cb.dmul();
      case "/##" -> cb.ddiv();
      case "plusFloat#" -> cb.fadd();
      case "minusFloat#" -> cb.fsub();
      case "timesFloat#" -> cb.fmul();
      case "divideFloat#" -> cb.fdiv();
      default -> throw new IllegalArgumentException("not an FP binary op: " + name);
    }
  }

  /**
   * Stack FP fused multiply-add by primop name (three native values to one).
   * The FNM rows match the bit-lane families bit-for-bit: negating a factor
   * before a single-rounding {@code fma} flips exactly the product sign
   * (exact, cannot round), so {@code fnmadd(x,y,z) = -(x*y-z)} is emitted as
   * negate-after-{@code fmsub}, and {@code fnmsub} as negate-after-
   * {@code fmadd}. The rounded real is identical either way, hence the bits.
   */
  public static void emitFpFma(String name, CodeBuilder cb) {
    switch (name) {
      case "fmaddDouble#" -> cb.invokestatic(CD_MATH, "fma", DDD_D);
      case "fmsubDouble#" -> {
        cb.dneg();
        cb.invokestatic(CD_MATH, "fma", DDD_D);
      }
      case "fnmaddDouble#" -> {
        cb.dneg();
        cb.invokestatic(CD_MATH, "fma", DDD_D);
        cb.dneg();
      }
      case "fnmsubDouble#" -> {
        cb.invokestatic(CD_MATH, "fma", DDD_D);
        cb.dneg();
      }
      case "fmaddFloat#" -> cb.invokestatic(CD_MATH, "fma", FFF_F);
      case "fmsubFloat#" -> {
        cb.fneg();
        cb.invokestatic(CD_MATH, "fma", FFF_F);
      }
      case "fnmaddFloat#" -> {
        cb.fneg();
        cb.invokestatic(CD_MATH, "fma", FFF_F);
        cb.fneg();
      }
      case "fnmsubFloat#" -> {
        cb.invokestatic(CD_MATH, "fma", FFF_F);
        cb.fneg();
      }
      default -> throw new IllegalArgumentException("not an FP fma op: " + name);
    }
  }

  /** Stack FP unary op by primop name (one native value to one). */
  public static void emitFpUnary(String name, CodeBuilder cb) {
    switch (name) {
      case "negateDouble#" -> cb.dneg();
      case "negateFloat#" -> cb.fneg();
      // Math.abs clears the sign bit exactly like C fabs; a signalling NaN
      // is quieted by the JVM lane either way (documented transport limit).
      case "fabsDouble#" -> cb.invokestatic(CD_MATH, "abs", D_D);
      case "fabsFloat#" -> cb.invokestatic(CD_MATH, "abs", F_F);
      // Math.sqrt is correctly rounded per its specification, as C sqrt is.
      case "sqrtDouble#" -> cb.invokestatic(CD_MATH, "sqrt", D_D);
      case "sqrtFloat#" -> {
        // Mirror FloatFamily: double-intermediate sqrt via f2d/sqrt/d2f.
        cb.f2d();
        cb.invokestatic(CD_MATH, "sqrt", D_D);
        cb.d2f();
      }
      default -> throw new IllegalArgumentException("not an FP unary op: " + name);
    }
  }

  /** Stack FP lane conversion by primop name. */
  public static void emitFpConv(String name, CodeBuilder cb) {
    switch (name) {
      case "int2Double#" -> cb.l2d();
      case "int2Float#" -> cb.l2f();
      case "double2Int#" -> cb.d2l();
      case "float2Int#" -> cb.f2l();
      // Widening is exact: every binary32 value is representable in binary64.
      case "float2Double#" -> cb.f2d();
      // Narrowing rounds to nearest, ties to even (JVM d2f).
      case "double2Float#" -> cb.d2f();
      default -> throw new IllegalArgumentException("not an FP conversion op: " + name);
    }
  }

  /**
   * Compare the two stack-top native FP values, leaving the JVM comparison
   * int ({@code dcmpl}/{@code dcmpg}/{@code fcmpl}/{@code fcmpg}). The NaN
   * polarity mirrors the bit-lane families exactly: unordered fails every
   * ordered test and passes {@code /=}/{@code ne}.
   */
  public static void emitFpCmp(String name, CodeBuilder cb) {
    switch (name) {
      case "==##", "/=##", ">##", ">=##" -> cb.dcmpl();
      case "<##", "<=##" -> cb.dcmpg();
      case "eqFloat#", "neFloat#", "gtFloat#", "geFloat#" -> cb.fcmpl();
      case "ltFloat#", "leFloat#" -> cb.fcmpg();
      default -> throw new IllegalArgumentException("not an FP comparison op: " + name);
    }
  }

  /**
   * Branch the comparison int on the stack top to {@code isTrue}, mirroring
   * the bit-lane families ({@code ==} jumps on zero, ordered tests on the
   * matching sign; NaN never reaches the true arm, as above).
   */
  public static void emitFpCmpBranch(String name, CodeBuilder cb, Label isTrue) {
    switch (name) {
      case "==##", "eqFloat#" -> cb.ifeq(isTrue);
      case "/=##", "neFloat#" -> cb.ifne(isTrue);
      case "<##", "ltFloat#" -> cb.iflt(isTrue);
      case "<=##", "leFloat#" -> cb.ifle(isTrue);
      case ">##", "gtFloat#" -> cb.ifgt(isTrue);
      case ">=##", "geFloat#" -> cb.ifge(isTrue);
      default -> throw new IllegalArgumentException("not an FP comparison op: " + name);
    }
  }
}
