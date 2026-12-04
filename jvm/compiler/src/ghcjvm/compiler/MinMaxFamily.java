// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;

import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code minmax} family (Goal 0024 fp-exact slice): {@code Double#}
 * and {@code Float#} minimum/maximum. All four are pure single-block
 * emitters with no control effect and no park; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/minmax.json}
 * (governor hookup).
 *
 * <p>Min/max follow {@link Math#min}/{@link Math#max} (IEEE 754-2019
 * minimum/maximum: a NaN operand yields NaN; mixed zeros yield -0 for min
 * and +0 for max). The vendor contract (primops.txt.pp) leaves the
 * NaN-operand and numerically-equal selection explicitly unspecified, so
 * those observations are predicates or observation-only, never required
 * bit patterns (frozen policy P1-P5 in {@code FpExactSlice.hs}).
 */
public final class MinMaxFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "minmax";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final MethodTypeDesc DD_D =
      MethodTypeDesc.of(CD_double, CD_double, CD_double);
  private static final MethodTypeDesc FF_F =
      MethodTypeDesc.of(CD_float, CD_float, CD_float);

  /** B3 row table: the four rows differ only in lane and RTS entry. */
  private enum MinMaxLane { DOUBLE, FLOAT }

  private record MinMaxRow(String name, MinMaxLane lane, String entry) {}

  private static final List<MinMaxRow> MINMAX_ROWS = List.of(
      new MinMaxRow("minDouble#", MinMaxLane.DOUBLE, "min"),
      new MinMaxRow("maxDouble#", MinMaxLane.DOUBLE, "max"),
      new MinMaxRow("minFloat#", MinMaxLane.FLOAT, "min"),
      new MinMaxRow("maxFloat#", MinMaxLane.FLOAT, "max"));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (MinMaxRow row : MINMAX_ROWS) {
      out.put(row.name(), row.lane() == MinMaxLane.DOUBLE
          ? doubleMinMax(row.entry()) : floatMinMax(row.entry()));
    }
    return Map.copyOf(out);
  }

  private static Primops.Emitter doubleMinMax(String name) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.invokestatic(EmitterSupport.CD_MATH, name, DD_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    };
  }

  private static Primops.Emitter floatMinMax(String name) {
    return (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      EmitterSupport.loadFloat(cb, a[1]);
      cb.invokestatic(EmitterSupport.CD_MATH, name, FF_F);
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
