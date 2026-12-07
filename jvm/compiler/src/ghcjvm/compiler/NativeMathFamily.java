// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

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
 * <p>Both lanes are raw-bit word lanes, so the emitters are direct
 * {@code invokestatic} edges with no conversion: {@code Double#} travels
 * as the full 64 bits, {@code Float#} in the low 32 bits with the high 32
 * zero, exactly the {@code NativeMath} lane contract. Unary lanes use JVM
 * descriptor {@code (J)J}; powers use {@code (J,J)J}. Every emitter loads
 * all argument lanes before the call and stores after, satisfying the
 * seam's aliasing rule for aliased result slots. PURE profile refuses in
 * the RTS (no fallback); profile selection is trusted in-package code
 * only and unreachable from the emitted call sites.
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
    return (cb, a, r) -> {
      if (a.length != 1 || r.length != 1) {
        throw refuseArity(op, a.length, r.length, 1, 1);
      }
      body.emit(cb, a, r);
    };
  }

  private static Primops.Emitter lane2(String op, String method) {
    // Built once per lane name: per-emit compilation reuses this delegate
    // with zero allocation (the guard above is the only per-emit cost).
    // See lane: the refusal names the primop (op), never the facade.
    Primops.Emitter body =
        EmitterSupport.binary(cb -> cb.invokestatic(CD_OPS, method, EmitterSupport.JJ_J));
    return (cb, a, r) -> {
      if (a.length != 2 || r.length != 1) {
        throw refuseArity(op, a.length, r.length, 2, 1);
      }
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("expDouble#", lane("expDouble#", "expDouble"));
    out.put("expm1Double#", lane("expm1Double#", "expm1Double"));
    out.put("logDouble#", lane("logDouble#", "logDouble"));
    out.put("log1pDouble#", lane("log1pDouble#", "log1pDouble"));
    out.put("sinDouble#", lane("sinDouble#", "sinDouble"));
    out.put("cosDouble#", lane("cosDouble#", "cosDouble"));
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
    out.put("expFloat#", lane("expFloat#", "expFloat"));
    out.put("expm1Float#", lane("expm1Float#", "expm1Float"));
    out.put("logFloat#", lane("logFloat#", "logFloat"));
    out.put("log1pFloat#", lane("log1pFloat#", "log1pFloat"));
    out.put("sinFloat#", lane("sinFloat#", "sinFloat"));
    out.put("cosFloat#", lane("cosFloat#", "cosFloat"));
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
