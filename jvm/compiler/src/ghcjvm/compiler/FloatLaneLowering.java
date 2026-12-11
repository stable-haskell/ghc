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
import java.util.Objects;
import java.util.Optional;
import java.util.OptionalLong;
import java.util.concurrent.ConcurrentHashMap;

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
 *   binary power of either sign ({@code 0.5}, {@code 2.0}, {@code -2.0},
 *   {@code 4.0}, ...; See Note [B3 FP division by negative powers])
 *   rewrites to multiplication by the exact reciprocal. Both spell the same
 *   real number (the reciprocal of a normal binary power is exact, sign
 *   included), each is a single correctly-rounded operation, and a single
 *   NaN input propagates identically through either opcode, so the rewrite
 *   is bit-identical for every input including {@code -0.0}, infinities,
 *   NaNs (any payload) and subnormals; the committed check verifies this
 *   bit-for-bit. Deliberately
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
 *
 * <p>Note [B3 FP division by negative powers]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The div-by-pow2 peephole ({@link #tryDivPow2}) now also fires on exact
 * <em>negative</em> binary powers ({@code -0.5}, {@code -2.0}, ...): a
 * negative normal power {@code P = -2^e} with a normal reciprocal is the
 * same shape as the positive case with the sign bit carried along, and the
 * old IEEE argument applies unchanged (one correctly-rounded scaling on
 * each side; a single NaN input propagates through the same binary-op
 * rule). Zero of either sign, infinities, NaNs, subnormal powers, and
 * powers whose reciprocal leaves the normal range still refuse exactly as
 * before. The reciprocal itself is now derived by pure integer
 * exponent-bit arithmetic instead of {@code Math.scalb} plus a redundant
 * floating-point round-trip check (the check could never fire: negating
 * the exponent of an exact in-range power is exact by construction), so
 * analysis performs no FP arithmetic at all on this path.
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

  /**
   * B3: static lane/method descriptors. The pre-slice shape built these via
   * {@code ClassDesc.of} on every {@link #laneDesc}/{@link #workerMt} call
   * (string parse plus allocation per reference lane, paid hundreds of
   * times per compiled module); the values are constants, so they are
   * built once. {@link #workerMt} still allocates only its varying
   * per-signature parameter array.
   */
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  /**
   * B3 V2: memoized private-worker descriptors by lane signature. {@link
   * #workerMt} runs per worker and per call-site shim; repeated shapes
   * (empty params, single word, word pairs) rebuild the identical immutable
   * {@code MethodTypeDesc} every time. The cache shares one instance per
   * signature; keys snapshot the lane lists so mutable caller lists stay
   * safe. General: keyed by lane identity, never by benchmark or symbol.
   */
  private record WorkerMtKey(List<Rep> params, Rep result) {}

  private static final ConcurrentHashMap<WorkerMtKey, MethodTypeDesc> WORKER_MT_CACHE =
      new ConcurrentHashMap<>();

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
      return CD_OBJECT;
    }
    return switch (rep.kind()) {
      case DOUBLE -> CD_double;
      case FLOAT -> CD_float;
      default -> CD_long;
    };
  }

  /** Method type for a private-worker entry with the given lanes. */
  public static MethodTypeDesc workerMt(List<Rep> params, Rep result) {
    WorkerMtKey key = new WorkerMtKey(List.copyOf(params), result);
    MethodTypeDesc hit = WORKER_MT_CACHE.get(key);
    if (hit != null) {
      return hit;
    }
    ClassDesc[] ps = new ClassDesc[params.size() + 1];
    ps[0] = CD_FIBER;
    for (int i = 0; i < params.size(); i++) {
      ps[i + 1] = laneDesc(params.get(i));
    }
    MethodTypeDesc mt = MethodTypeDesc.of(laneDesc(result), ps);
    WORKER_MT_CACHE.put(key, mt);
    return mt;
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
   * Whether {@code op} is a float division by an exact binary power
   * (either sign) that {@link #tryDivPow2} would rewrite. Test hook
   * (documents intent).
   */
  public static boolean isDivPow2Candidate(OpE op) {
    return tryDivPow2(op).isPresent();
  }

  /**
   * Peephole: {@code /## x P} to {@code *## x (1/P)} (and the float twin)
   * for exact binary powers {@code P} of either sign with a normal
   * reciprocal (See Note [B3 FP division by negative powers] for the
   * sign/edge argument). Returns the rewritten operation, or empty when
   * the divisor is not such a constant (including {@code -0.0},
   * {@code 0.0}, NaN, infinities and subnormal powers, all conservatively
   * left alone).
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
   * Exact reciprocal of a raw-bits binary power of two, of either sign,
   * when both the value and its reciprocal are normal (exponent magnitude
   * at most 1022). Pure integer exponent-bit arithmetic: the sign rides
   * along untouched and the unbiased exponent is negated, which is exact
   * for an in-range power by construction. See Note [B3 FP division by
   * negative powers].
   */
  static OptionalLong reciprocalPow2Double(long bits) {
    long sign = bits & 0x8000_0000_0000_0000L;
    int rawExp = (int) ((bits >>> 52) & 0x7FFL);
    if (rawExp == 0 || rawExp == 0x7FF || (bits & 0x000F_FFFF_FFFF_FFFFL) != 0) {
      // Zero or subnormal (no exponent), infinity or NaN (all-ones
      // exponent), or not an exact power (nonzero mantissa): refuse.
      return OptionalLong.empty();
    }
    int e = rawExp - 1023;
    if (e < -1022 || e > 1022) {
      return OptionalLong.empty();
    }
    return OptionalLong.of(sign | ((long) (1023 - e) << 52));
  }

  /**
   * Exact reciprocal of a raw-bits (low 32) binary power of two, of either
   * sign, when both the value and its reciprocal are normal (exponent
   * magnitude at most 126). Pure integer exponent-bit arithmetic, as
   * above. See Note [B3 FP division by negative powers].
   */
  static OptionalLong reciprocalPow2Float(int bits) {
    int sign = bits & 0x8000_0000;
    int rawExp = (bits >>> 23) & 0xFF;
    if (rawExp == 0 || rawExp == 0xFF || (bits & 0x007F_FFFF) != 0) {
      return OptionalLong.empty();
    }
    int e = rawExp - 127;
    if (e < -126 || e > 126) {
      return OptionalLong.empty();
    }
    return OptionalLong.of((long) (sign | ((127 - e) << 23)) & 0xFFFF_FFFFL);
  }

  /**
   * B3 V2: cold refusal builders, out of the hot FP emit switches. Each
   * returns the byte-identical {@code IllegalArgumentException} the inline
   * shape threw, so only hot-emit size changes (C2 inline budget), never
   * refusal text.
   */
  private static IllegalArgumentException refuseFpBinary(String name) {
    return new IllegalArgumentException("not an FP binary op: " + name);
  }

  /** B3 V2: cold refusal (see {@link #refuseFpBinary} for the contract). */
  private static IllegalArgumentException refuseFpFma(String name) {
    return new IllegalArgumentException("not an FP fma op: " + name);
  }

  /** B3 V2: cold refusal (see {@link #refuseFpBinary} for the contract). */
  private static IllegalArgumentException refuseFpUnary(String name) {
    return new IllegalArgumentException("not an FP unary op: " + name);
  }

  /** B3 V2: cold refusal (see {@link #refuseFpBinary} for the contract). */
  private static IllegalArgumentException refuseFpConv(String name) {
    return new IllegalArgumentException("not an FP conversion op: " + name);
  }

  /** B3 V2: cold refusal (see {@link #refuseFpBinary} for the contract). */
  private static IllegalArgumentException refuseFpCmp(String name) {
    return new IllegalArgumentException("not an FP comparison op: " + name);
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
      default -> throw refuseFpBinary(name);
    }
  }

  /**
   * Stack FP fused multiply-add by primop name (three native values to one).
   * The FNM rows match the bit-lane families bit-for-bit by negating a
   * factor <em>before</em> the single-rounding {@code fma} (exact, cannot
   * round): {@code fnmadd(x,y,z)} is {@code fma(x,-y,z)} and {@code fnmsub}
   * is {@code fma(x,-y,-z)}, with adjacent swaps reaching under the stack
   * top. The negated factor is the second one on both lanes, so the operand
   * bits reaching {@code Math.fma} are identical and NaN payload propagation
   * (left to the implementation by IEEE 754) agrees lane-to-lane (w190-08).
   * A trailing negation instead would flip an exact-zero {@code +0}
   * to {@code -0} (negation does not commute with the exact-zero sign
   * rule), disagreeing with both lanes on every exact cancellation.
   */
  public static void emitFpFma(String name, CodeBuilder cb) {
    switch (name) {
      case "fmaddDouble#" -> cb.invokestatic(CD_MATH, "fma", DDD_D);
      case "fmsubDouble#" -> {
        cb.dneg();
        cb.invokestatic(CD_MATH, "fma", DDD_D);
      }
      case "fnmaddDouble#" -> {
        EmitterSupport.swapTopLongs(cb);
        cb.dneg();
        EmitterSupport.swapTopLongs(cb);
        cb.invokestatic(CD_MATH, "fma", DDD_D);
      }
      case "fnmsubDouble#" -> {
        cb.dneg();
        EmitterSupport.swapTopLongs(cb);
        cb.dneg();
        EmitterSupport.swapTopLongs(cb);
        cb.invokestatic(CD_MATH, "fma", DDD_D);
      }
      case "fmaddFloat#" -> cb.invokestatic(CD_MATH, "fma", FFF_F);
      case "fmsubFloat#" -> {
        cb.fneg();
        cb.invokestatic(CD_MATH, "fma", FFF_F);
      }
      case "fnmaddFloat#" -> {
        // Single-slot float lane: plain swap reaches under the top.
        cb.swap();
        cb.fneg();
        cb.swap();
        cb.invokestatic(CD_MATH, "fma", FFF_F);
      }
      case "fnmsubFloat#" -> {
        cb.fneg();
        cb.swap();
        cb.fneg();
        cb.swap();
        cb.invokestatic(CD_MATH, "fma", FFF_F);
      }
      default -> throw refuseFpFma(name);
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
      default -> throw refuseFpUnary(name);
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
      default -> throw refuseFpConv(name);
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
      default -> throw refuseFpCmp(name);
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
      default -> throw refuseFpCmp(name);
    }
  }

  /** Cold name gate so fused sequences refuse before any emission. */
  private static void checkFpCmpName(String name) {
    switch (name) {
      case "==##", "/=##", "<##", "<=##", ">##", ">=##",
          "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#" -> { }
      default -> throw refuseFpCmp(name);
    }
  }

  /** Cold name gate so fused sequences refuse before any emission. */
  private static void checkFpBinaryName(String name) {
    switch (name) {
      case "+##", "-##", "*##", "/##",
          "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#" -> { }
      default -> throw refuseFpBinary(name);
    }
  }

  /**
   * W279 fused compare-branch: {@code dcmp}/{@code fcmp} plus the matching
   * conditional jump in one sequence, straight from the two native stack
   * operands. No comparison int is materialized into a local or word lane
   * and nothing is boxed ({@code Double.valueOf} routes never appear);
   * NaN polarity is exactly {@link #emitFpCmp}/{@link #emitFpCmpBranch}.
   * Both names are validated before emission, so a bogus fused sequence
   * refuses fail-closed with no partial bytecode.
   */
  public static void emitFpCmpBranchFused(String name, CodeBuilder cb, Label isTrue) {
    // W281-s2d: one switch emits compare+branch (was validate + emitFpCmp
    // + emitFpCmpBranch: three string dispatches per comparison in the
    // compiler process). Polarity table identical to the two helpers.
    switch (name) {
      case "==##" -> { cb.dcmpl(); cb.ifeq(isTrue); }
      case "/=##" -> { cb.dcmpl(); cb.ifne(isTrue); }
      case "<##" -> { cb.dcmpg(); cb.iflt(isTrue); }
      case "<=##" -> { cb.dcmpg(); cb.ifle(isTrue); }
      case ">##" -> { cb.dcmpl(); cb.ifgt(isTrue); }
      case ">=##" -> { cb.dcmpl(); cb.ifge(isTrue); }
      case "eqFloat#" -> { cb.fcmpl(); cb.ifeq(isTrue); }
      case "neFloat#" -> { cb.fcmpl(); cb.ifne(isTrue); }
      case "ltFloat#" -> { cb.fcmpg(); cb.iflt(isTrue); }
      case "leFloat#" -> { cb.fcmpg(); cb.ifle(isTrue); }
      case "gtFloat#" -> { cb.fcmpl(); cb.ifgt(isTrue); }
      case "geFloat#" -> { cb.fcmpl(); cb.ifge(isTrue); }
      default -> throw refuseFpCmp(name);
    }
  }

  /**
   * W281-s2d dual-target fused compare-branch: compare plus a jump to
   * {@code isTrue} when the ordered test holds, else a jump to {@code
   * isFalse} -- directly from the two native stack operands. The
   * materializing route ({@code dcmp} + conditional branch over pushed
   * 0/1 constants into a word lane, then {@code tagToEnum#} to the Bool
   * constructor a {@code case} scrutinee dispatches on) allocates the
   * flag word and the enum closure on every n-body/spectral-norm loop
   * test; this shape emits neither (no boxing, no {@code Double}/
   * {@code Float} constant, no flag local, no enum allocation). Null
   * builder/labels and bogus names refuse before any emission. NaN
   * polarity is exactly {@link #emitFpCmpBranchFused}: unordered tests
   * jump to {@code isFalse} except {@code /=}/{@code ne}, which jump to
   * {@code isTrue}.
   */
  public static void emitFpCmpBranches(String name, CodeBuilder cb, Label isTrue,
      Label isFalse) {
    // w287-e02: one string dispatch per comparison in the compiler process
    // (was a validate switch plus the emit switch). The fused switch still
    // refuses bogus names before emitting anything, and the null checks
    // still precede emission; only the doubly-invalid (bogus name plus
    // null builder/label) refusal kind changes, from the name check to the
    // null check. Emitted bytecode is identical.
    Objects.requireNonNull(cb, "FloatLaneLowering emitFpCmpBranches builder must not be null");
    Objects.requireNonNull(isTrue,
        "FloatLaneLowering emitFpCmpBranches isTrue label must not be null");
    Objects.requireNonNull(isFalse,
        "FloatLaneLowering emitFpCmpBranches isFalse label must not be null");
    emitFpCmpBranchFused(name, cb, isTrue);
    cb.goto_(isFalse);
  }

  /**
   * W279 fused arithmetic-then-compare-branch for spellings such as
   * {@code (a +## b) <## c} / {@code (a *## b) <## c}: the stack holds
   * {@code [z, x, y]} (compare operand below the arithmetic pair), this
   * emits the binary op on {@code x,y} (two roundings, exactly as
   * spelled; never fused into one rounding), then compares in reverse
   * ({@code z} below the result) with the mirrored branch condition:
   * {@code r < z} is {@code z > r} under {@code dcmpl}/{@code fcmpl}
   * (NaN yields -1, so the mirrored {@code ifgt} stays false, exactly
   * the ordered-test polarity of {@link #emitFpCmp}), {@code r > z} is
   * {@code z < r} under {@code dcmpg}/{@code fcmpg} (NaN yields +1, so
   * the mirrored {@code iflt} stays false), and equality is symmetric.
   * No stack swap is needed. The arithmetic result stays a native lane
   * throughout: no bit-lane round-trip, no boxing, no materialized flag.
   */
  public static void emitFpBinaryCmpBranch(String arith, String cmp, CodeBuilder cb,
      Label isTrue) {
    checkFpBinaryName(arith);
    checkFpCmpName(cmp);
    emitFpBinaryCmpBranchUnchecked(arith, cmp, cb, isTrue);
  }

  /**
   * w287-e02: {@link #emitFpBinaryCmpBranch} body without the name gates
   * (callers validate both names before any emission, so a bogus cmp name
   * still refuses with no partial bytecode). Bytecode identical.
   */
  private static void emitFpBinaryCmpBranchUnchecked(String arith, String cmp, CodeBuilder cb,
      Label isTrue) {
    emitFpBinary(arith, cb);
    switch (cmp) {
      case "<##" -> { cb.dcmpl(); cb.ifgt(isTrue); }
      case "<=##" -> { cb.dcmpl(); cb.ifge(isTrue); }
      case ">##" -> { cb.dcmpg(); cb.iflt(isTrue); }
      case ">=##" -> { cb.dcmpg(); cb.ifle(isTrue); }
      case "==##" -> { cb.dcmpl(); cb.ifeq(isTrue); }
      case "/=##" -> { cb.dcmpl(); cb.ifne(isTrue); }
      case "ltFloat#" -> { cb.fcmpl(); cb.ifgt(isTrue); }
      case "leFloat#" -> { cb.fcmpl(); cb.ifge(isTrue); }
      case "gtFloat#" -> { cb.fcmpg(); cb.iflt(isTrue); }
      case "geFloat#" -> { cb.fcmpg(); cb.ifle(isTrue); }
      case "eqFloat#" -> { cb.fcmpl(); cb.ifeq(isTrue); }
      case "neFloat#" -> { cb.fcmpl(); cb.ifne(isTrue); }
      default -> throw refuseFpCmp(cmp);
    }
  }

  /** Branchless nonzero of the stack-top cmp int: dup/ineg/ior/>>>31. */
  private static void selectNonzeroCmp(CodeBuilder cb) {
    cb.dup();
    cb.ineg();
    cb.ior();
    cb.bipush(31);
    cb.iushr();
  }

  /** Branchless 1 iff cmp int != 1 (i.e. cmp-1 != 0) for cmp in {-1,0,1}. */
  private static void selectNotOneCmp(CodeBuilder cb) {
    cb.iconst_1();
    cb.isub();
    selectNonzeroCmp(cb);
  }

  /** Invert a 0/1 select result on the stack top. */
  private static void invertSelect(CodeBuilder cb) {
    cb.iconst_1();
    cb.ixor();
  }

  /**
   * W282-s2b branchless FP compare-select: {@code dcmp}/{@code fcmp} on the
   * two native stack operands, folded straight to the {@code Int#} 0/1
   * result with ALU only -- no branch labels, no materialized flag word,
   * no boxed {@code Double}/{@code Float} or Bool enum (the route a value
   * position otherwise takes: cmp, conditional branch over pushed 0/1,
   * then {@code tagToEnum#}). The cmp int is in {-1,0,1} even for NaN
   * (-1 under {@code *cmpl}, +1 under {@code *cmpg}), so: eq is
   * {@code 1^nonzero(c)}, ne is {@code nonzero(c)}, lt (via {@code *cmpg})
   * is {@code c>>>31}, le (via {@code *cmpg}) is {@code nonzero(c-1)},
   * gt (via {@code *cmpl}) is {@code 1^nonzero(c-1)}, ge (via {@code *cmpl})
   * is {@code 1^(c>>>31)} -- ordered tests stay false on NaN and
   * {@code /=}/{@code ne} stay true, exactly {@link #emitFpCmpBranchFused}.
   * Name and builder are validated before any emission.
   */
  public static void emitFpCmpSelect(String name, CodeBuilder cb) {
    // w287-e02: single dispatch (see emitFpCmpBranches): the switch below
    // refuses bogus names before emitting, and the builder null check
    // still precedes emission. Bytecode identical.
    Objects.requireNonNull(cb, "FloatLaneLowering emitFpCmpSelect builder must not be null");
    switch (name) {
      case "==##" -> { cb.dcmpl(); selectNonzeroCmp(cb); invertSelect(cb); }
      case "/=##" -> { cb.dcmpl(); selectNonzeroCmp(cb); }
      case "<##" -> { cb.dcmpg(); cb.bipush(31); cb.iushr(); }
      case "<=##" -> { cb.dcmpg(); selectNotOneCmp(cb); }
      case ">##" -> { cb.dcmpl(); selectNotOneCmp(cb); invertSelect(cb); }
      case ">=##" -> { cb.dcmpl(); cb.bipush(31); cb.iushr(); invertSelect(cb); }
      case "eqFloat#" -> { cb.fcmpl(); selectNonzeroCmp(cb); invertSelect(cb); }
      case "neFloat#" -> { cb.fcmpl(); selectNonzeroCmp(cb); }
      case "ltFloat#" -> { cb.fcmpg(); cb.bipush(31); cb.iushr(); }
      case "leFloat#" -> { cb.fcmpg(); selectNotOneCmp(cb); }
      case "gtFloat#" -> { cb.fcmpl(); selectNotOneCmp(cb); invertSelect(cb); }
      case "geFloat#" -> { cb.fcmpl(); cb.bipush(31); cb.iushr(); invertSelect(cb); }
      default -> throw refuseFpCmp(name);
    }
  }

  /**
   * W281-s2d dual-target twin of {@link #emitFpBinaryCmpBranch}: the
   * arithmetic-then-compare sequence jumps straight to {@code isTrue}
   * or {@code isFalse}, so a following {@code case} scrutinee needs no
   * materialized 0/1 word and no {@code tagToEnum#} Bool allocation
   * (the n-body {@code (a *## b) <=## c} / spectral-norm loop-test
   * shape). Same mirrored polarity and two-rounding arithmetic as the
   * single-target form; both names and both labels are validated
   * before any emission, so bogus shapes refuse fail-closed.
   */
  public static void emitFpBinaryCmpBranches(String arith, String cmp, CodeBuilder cb,
      Label isTrue, Label isFalse) {
    checkFpBinaryName(arith);
    checkFpCmpName(cmp);
    Objects.requireNonNull(cb,
        "FloatLaneLowering emitFpBinaryCmpBranches builder must not be null");
    Objects.requireNonNull(isTrue,
        "FloatLaneLowering emitFpBinaryCmpBranches isTrue label must not be null");
    Objects.requireNonNull(isFalse,
        "FloatLaneLowering emitFpBinaryCmpBranches isFalse label must not be null");
    // w287-e02: names already validated above; emit through the unchecked
    // core instead of re-dispatching both gates in the single-target form.
    emitFpBinaryCmpBranchUnchecked(arith, cmp, cb, isTrue);
    cb.goto_(isFalse);
  }
}
