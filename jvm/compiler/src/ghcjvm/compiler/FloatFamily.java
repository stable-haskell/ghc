// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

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

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();
  private static final MethodTypeDesc FFF_F =
      MethodTypeDesc.of(CD_float, CD_float, CD_float, CD_float);

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Float#. NaN compares false except under /=. sqrtFloat# is not lowered.
    out.put("plusFloat#", EmitterSupport.floatBinary(CodeBuilder::fadd));
    out.put("minusFloat#", EmitterSupport.floatBinary(CodeBuilder::fsub));
    out.put("timesFloat#", EmitterSupport.floatBinary(CodeBuilder::fmul));
    out.put("divideFloat#", EmitterSupport.floatBinary(CodeBuilder::fdiv));
    out.put("fmaddFloat#", fusedMultiplyAdd(false));
    out.put("fmsubFloat#", fusedMultiplyAdd(true));
    out.put("fnmaddFloat#", negativeFusedMultiplyAdd(false));
    out.put("fnmsubFloat#", negativeFusedMultiplyAdd(true));
    out.put("eqFloat#", EmitterSupport.floatCompare(false, CodeBuilder::ifeq));
    out.put("neFloat#", EmitterSupport.floatCompare(false, CodeBuilder::ifne));
    out.put("ltFloat#", EmitterSupport.floatCompare(true, CodeBuilder::iflt));
    out.put("leFloat#", EmitterSupport.floatCompare(true, CodeBuilder::ifle));
    out.put("gtFloat#", EmitterSupport.floatCompare(false, CodeBuilder::ifgt));
    out.put("geFloat#", EmitterSupport.floatCompare(false, CodeBuilder::ifge));
    out.put("negateFloat#", (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      cb.fneg();
      EmitterSupport.storeFloat(cb, r[0]);
    });
    out.put("fabsFloat#", EmitterSupport.unary(cb -> {
      cb.ldc(0x7FFF_FFFFL);
      cb.land();
    }));
    out.put("castFloatToWord32#", EmitterSupport.unary(cb -> {}));
    out.put("castWord32ToFloat#", EmitterSupport.unary(cb -> {}));
    return Map.copyOf(out);
  }

  /** Math.fma rounds once; negating z for fmsub adds no rounding step. */
  private static Primops.Emitter fusedMultiplyAdd(boolean subtract) {
    return (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      EmitterSupport.loadFloat(cb, a[1]);
      EmitterSupport.loadFloat(cb, a[2]);
      if (subtract) {
        cb.fneg();
      }
      cb.invokestatic(EmitterSupport.CD_MATH, "fma", FFF_F);
      EmitterSupport.storeFloat(cb, r[0]);
    };
  }

  /** Match GHC's scalar FNMAdd/FNMSub fallback by negating operands before fma. */
  private static Primops.Emitter negativeFusedMultiplyAdd(boolean subtract) {
    return (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      cb.fneg();
      EmitterSupport.loadFloat(cb, a[1]);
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
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }
}
