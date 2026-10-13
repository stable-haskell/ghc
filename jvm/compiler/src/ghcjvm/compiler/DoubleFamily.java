// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_double;

import java.lang.classfile.CodeBuilder;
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

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();
  private static final MethodTypeDesc DDD_D =
      MethodTypeDesc.of(CD_double, CD_double, CD_double, CD_double);

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Double#. NaN compares false except under /=.
    out.put("+##", EmitterSupport.doubleBinary(CodeBuilder::dadd));
    out.put("-##", EmitterSupport.doubleBinary(CodeBuilder::dsub));
    out.put("*##", EmitterSupport.doubleBinary(CodeBuilder::dmul));
    out.put("/##", EmitterSupport.doubleBinary(CodeBuilder::ddiv));
    out.put("fmaddDouble#", fusedMultiplyAdd(false));
    out.put("fmsubDouble#", fusedMultiplyAdd(true));
    out.put("fnmaddDouble#", negativeFusedMultiplyAdd(false));
    out.put("fnmsubDouble#", negativeFusedMultiplyAdd(true));
    out.put("==##", EmitterSupport.doubleCompare(false, CodeBuilder::ifeq));
    out.put("/=##", EmitterSupport.doubleCompare(false, CodeBuilder::ifne));
    out.put("<##", EmitterSupport.doubleCompare(true, CodeBuilder::iflt));
    out.put("<=##", EmitterSupport.doubleCompare(true, CodeBuilder::ifle));
    out.put(">##", EmitterSupport.doubleCompare(false, CodeBuilder::ifgt));
    out.put(">=##", EmitterSupport.doubleCompare(false, CodeBuilder::ifge));
    out.put("negateDouble#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.dneg();
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    });
    out.put("double2Int#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.d2l();
      cb.lstore(r[0]);
    });
    // Math.sqrt is correctly rounded (its specification); fabs clears the sign bit, as C fabs does.
    out.put("sqrtDouble#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.invokestatic(EmitterSupport.CD_MATH, "sqrt", EmitterSupport.D_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    });
    out.put("fabsDouble#", EmitterSupport.unary(cb -> {
      cb.ldc(Long.MAX_VALUE);
      cb.land();
    }));
    out.put("castDoubleToWord64#", EmitterSupport.unary(cb -> {}));
    out.put("castWord64ToDouble#", EmitterSupport.unary(cb -> {}));
    // Narrowing rounds to nearest, ties to even (JVM d2f), matching native
    // cvtsd2ss/FCVT on the measured ties, subnormal and overflow edges.
    out.put("double2Float#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.d2f();
      EmitterSupport.storeFloat(cb, r[0]);
    });
    return Map.copyOf(out);
  }

  /** The pinned GHC scalar fallback likewise implements fmsub as fma(x,y,-z). */
  private static Primops.Emitter fusedMultiplyAdd(boolean subtract) {
    return (cb, a, r) -> {
      for (int slot : a) {
        cb.lload(slot);
        cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      }
      if (subtract) {
        cb.dneg();
      }
      cb.invokestatic(EmitterSupport.CD_MATH, "fma", DDD_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    };
  }

  /** Match GHC's scalar FNMAdd/FNMSub fallback by negating operands before fma. */
  private static Primops.Emitter negativeFusedMultiplyAdd(boolean subtract) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.dneg();
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.lload(a[2]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      if (subtract) {
        cb.dneg();
      }
      cb.invokestatic(EmitterSupport.CD_MATH, "fma", DDD_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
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
