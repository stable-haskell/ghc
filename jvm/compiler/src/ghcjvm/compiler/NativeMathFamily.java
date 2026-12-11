// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_Float;

import java.lang.constant.ClassDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code nativemath} family (Goal 0024 W1, Batch B): the 34 foreign
 * math primops over the frozen {@code ghcjvm.rts.NativeMath} libm seam.
 *
 * <p>THIRTY-FOUR rows: the sixteen {@code Double#} unary ops
 * ({@code expDouble#}, {@code expm1Double#}, {@code logDouble#},
 * {@code log1pDouble#}, {@code sinDouble#}, {@code cosDouble#},
 * {@code tanDouble#}, {@code asinDouble#}, {@code acosDouble#},
 * {@code atanDouble#}, {@code sinhDouble#}, {@code coshDouble#},
 * {@code tanhDouble#}, {@code asinhDouble#}, {@code acoshDouble#},
 * {@code atanhDouble#}; pinned {@code primops/vendor/primops.txt.pp}
 * Double section from line 1178), the sixteen matching {@code Float#}
 * unary ops (Float section from line 1354), plus {@code **##}
 * ({@code DoublePowerOp}, line 1267) and {@code powerFloat#}
 * ({@code FloatPowerOp}, line 1443). Unary Specs are {@code (1,1,
 * [DOUBLE],[DOUBLE])} / {@code (1,1,[FLOAT],[FLOAT])}; powers are
 * {@code (2,1,[DOUBLE,DOUBLE],[DOUBLE])} /
 * {@code (2,1,[FLOAT,FLOAT],[FLOAT])}. No poly, no control effect, parks
 * false.
 *
 * <p>Both lanes are raw-bit word lanes: {@code Double#} travels as the
 * full 64 bits, {@code Float#} in the low 32 bits with the high 32 zero.
 * Eight lanes ({@code exp}/{@code log}/{@code sin}/{@code cos} on both
 * carriers) call {@code java.lang.Math} directly (see Note [W288 Direct
 * Math Transcendentals] below); the remaining 26 keep the single
 * {@code NativeMath} {@code invokestatic} edge with descriptor
 * {@code (J)J} / {@code (J,J)J}. Every emitter loads all argument lanes
 * before the call and stores after, satisfying the aliasing rule for
 * aliased result slots. PURE profile refuses in the RTS (no fallback);
 * profile selection is trusted in-package code only and unreachable from
 * the emitted call sites.
 *
 * <p>Claims: {@code primops/families/nativemath.json}. {@code Primops}
 * keeps the Spec shapes.
 */
public final class NativeMathFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "nativemath";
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

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.NativeMath");
  // B3 shared descriptor (see Note [B3 Arithmetic Families Inline & Alloc]
  // in WordFamily): the private single-word duplicate is gone; the unary
  // lane names EmitterSupport.J_J with byte-identical emission.

  /**
   * B3: cold arity-refusal builder shared by all 34 lanes (no per-name
   * duplication). The two hot lane factories keep only the length tests
   * plus the throw; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code (one {@code invokestatic} edge, no conversion).
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "nativemath " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /*
   * Note [W194-01 NativeMath Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (the unary
   * lanes read a[0]/r[0], the powers read a[0..1]/r[0]), so a short array
   * used to surface as the JVM's own bounds refusal with no op
   * attribution, a null array as a raw NullPointerException, a long array
   * was silently admitted, and a negative slot value was silently emitted
   * into the classfile far from the offending primop site. Every row is
   * therefore wrapped in checked(op, wantArgs, wantResults) (the
   * ArrayFamily/CharFamily precedent): a null carrier/slots refuses with
   * the attributed null diagnostic and an off-arity array with an
   * IllegalArgumentException naming the op and the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * refuses with the op-attributed slot diagnostic. An exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. Edge payloads (NaN, infinities, negative zero) need no value
   * gate: both lanes are raw-bit word lanes with no value-dependent
   * control flow, so every 2^64 double pattern and 2^32 float pattern
   * reaches its callee unchanged -- the {@code NativeMath} facade for
   * the seam lanes, {@code java.lang.Math} for the direct lanes of
   * Note [W288 Direct Math Transcendentals].
   */
  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "nativemath " + op + " emitter physical slot arity: saw null carrier or slots, want ("
            + wantArgs + "," + wantResults + ")");
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "nativemath " + op + " emitter slot index out of bounds: "
            + lane + " " + position + " saw " + slot + ", want [0, 65535]");
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "nativemath " + op + " emitter body must not be null");
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Primops.Emitter lane(String op, String method) {
    // Built once per lane name: per-emit compilation reuses this delegate
    // with zero allocation (the guard above is the only per-emit cost).
    // The refusal names the primop (op), not the facade (method): for most
    // lanes the two differ only by the '#' suffix, but '**##' binds the
    // 'powerDouble' facade, so refusing with the facade name misattributes
    // the malformed call site. Valid arities emit byte-identical code (one
    // invokestatic edge, no conversion).
    Primops.Emitter body =
        EmitterSupport.unary(cb -> cb.invokestatic(CD_OPS, method, EmitterSupport.J_J));
    return checked(op, 1, 1, body);
  }

  /*
   * Note [W288 Direct Math Transcendentals]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * exp, log, sin and cos (both carriers) are emitted as direct
   * java.lang.Math calls: raw bits decode with Double.longBitsToDouble /
   * Float.intBitsToFloat, Math.<op> runs on the double carrier (the
   * float lane widens exactly with f2d and narrows with d2f, mirroring
   * the sqrtFloat# double-intermediate in FloatFamily), and the result
   * raw-bits encode back with doubleToRawLongBits / floatToRawIntBits
   * plus the low-32 zero-extension. Math.* are strict, intrinsic-eligible
   * JDK calls, so these hot lanes skip the NativeMath facade entirely:
   * no (J)J bit lane, no FFM downcall, no pure-profile refusal, and no
   * dependence on native-access grants or the host libm. sqrtDouble# /
   * sqrtFloat# already take this shape in DoubleFamily / FloatFamily;
   * the other 26 lanes keep the libm seam, whose results are host-libm
   * bits that Math.* does not reproduce (expm1/log1p precision edges,
   * inverse/hyperbolic functions, pow).
   */
  private static Primops.Emitter directMathDouble(String op, String method) {
    Primops.Emitter body = EmitterSupport.unary(cb -> {
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.invokestatic(EmitterSupport.CD_MATH, method, EmitterSupport.D_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
    });
    return checked(op, 1, 1, body);
  }

  private static Primops.Emitter directMathFloat(String op, String method) {
    Primops.Emitter body = EmitterSupport.unary(cb -> {
      cb.l2i();
      cb.invokestatic(CD_Float, "intBitsToFloat", EmitterSupport.I_F);
      cb.f2d();
      cb.invokestatic(EmitterSupport.CD_MATH, method, EmitterSupport.D_D);
      cb.d2f();
      cb.invokestatic(CD_Float, "floatToRawIntBits", EmitterSupport.F_I);
      cb.i2l();
      cb.ldc(0xFFFF_FFFFL);
      cb.land();
    });
    return checked(op, 1, 1, body);
  }

  private static Primops.Emitter lane2(String op, String method) {
    // Built once per lane name: per-emit compilation reuses this delegate
    // with zero allocation (the guard above is the only per-emit cost).
    // See lane: the refusal names the primop (op), never the facade.
    Primops.Emitter body =
        EmitterSupport.binary(cb -> cb.invokestatic(CD_OPS, method, EmitterSupport.JJ_J));
    return checked(op, 2, 1, body);
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("expDouble#", directMathDouble("expDouble#", "exp"));
    out.put("expm1Double#", lane("expm1Double#", "expm1Double"));
    out.put("logDouble#", directMathDouble("logDouble#", "log"));
    out.put("log1pDouble#", lane("log1pDouble#", "log1pDouble"));
    out.put("sinDouble#", directMathDouble("sinDouble#", "sin"));
    out.put("cosDouble#", directMathDouble("cosDouble#", "cos"));
    out.put("tanDouble#", lane("tanDouble#", "tanDouble"));
    out.put("asinDouble#", lane("asinDouble#", "asinDouble"));
    out.put("acosDouble#", lane("acosDouble#", "acosDouble"));
    out.put("atanDouble#", lane("atanDouble#", "atanDouble"));
    out.put("sinhDouble#", lane("sinhDouble#", "sinhDouble"));
    out.put("coshDouble#", lane("coshDouble#", "coshDouble"));
    out.put("tanhDouble#", lane("tanhDouble#", "tanhDouble"));
    out.put("asinhDouble#", lane("asinhDouble#", "asinhDouble"));
    out.put("acoshDouble#", lane("acoshDouble#", "acoshDouble"));
    out.put("atanhDouble#", lane("atanhDouble#", "atanhDouble"));
    out.put("**##", lane2("**##", "powerDouble"));
    out.put("expFloat#", directMathFloat("expFloat#", "exp"));
    out.put("expm1Float#", lane("expm1Float#", "expm1Float"));
    out.put("logFloat#", directMathFloat("logFloat#", "log"));
    out.put("log1pFloat#", lane("log1pFloat#", "log1pFloat"));
    out.put("sinFloat#", directMathFloat("sinFloat#", "sin"));
    out.put("cosFloat#", directMathFloat("cosFloat#", "cos"));
    out.put("tanFloat#", lane("tanFloat#", "tanFloat"));
    out.put("asinFloat#", lane("asinFloat#", "asinFloat"));
    out.put("acosFloat#", lane("acosFloat#", "acosFloat"));
    out.put("atanFloat#", lane("atanFloat#", "atanFloat"));
    out.put("sinhFloat#", lane("sinhFloat#", "sinhFloat"));
    out.put("coshFloat#", lane("coshFloat#", "coshFloat"));
    out.put("tanhFloat#", lane("tanhFloat#", "tanhFloat"));
    out.put("asinhFloat#", lane("asinhFloat#", "asinhFloat"));
    out.put("acoshFloat#", lane("acoshFloat#", "acoshFloat"));
    out.put("atanhFloat#", lane("atanhFloat#", "atanhFloat"));
    out.put("powerFloat#", lane2("powerFloat#", "powerFloat"));
    return Map.copyOf(out);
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
