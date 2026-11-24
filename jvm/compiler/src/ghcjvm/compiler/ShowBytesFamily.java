// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * The {@code showbytes} fusion family: {@code integerToStringBytes#} lowers
 * one lifted {@code Integer} reference to one {@code ByteArray#} reference
 * holding the exact ASCII show bytes (or an empty array for invalid inputs),
 * and {@code foldByteArrayLinear#} lowers one {@code ByteArray#} plus four
 * {@code Int#} coefficients to one {@code Int#} affine byte-fold. Both have
 * no State# position, control effect or park. Claims:
 * {@code primops/families/showbytes.json}.
 *
 * <p>The RTS helpers own rendering, canonical validation and the empty-on-
 * invalid contract; they never force their arguments. The emitters forward
 * the supplied slots; the integration owner registers each Spec shape in
 * Primops.
 */
public final class ShowBytesFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_BIGNATOPS = ClassDesc.of("ghcjvm.rts.BigNatOps");
  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final MethodTypeDesc MT_BOXED = MethodTypeDesc.of(CD_BA, CD_Object);
  private static final MethodTypeDesc MT_FOLD_LINEAR = MethodTypeDesc.of(
      CD_long, CD_Object, CD_long, CD_long, CD_long, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "integerToStringBytes#", (cb, a, r) -> {
        cb.aload(a[0]);
        cb.invokestatic(CD_BIGNATOPS, "integerToStringBytesBoxed", MT_BOXED);
        cb.astore(r[0]);
      },
      "foldByteArrayLinear#", (cb, a, r) -> {
        cb.aload(a[0]);
        cb.lload(a[1]);
        cb.lload(a[2]);
        cb.lload(a[3]);
        cb.lload(a[4]);
        cb.invokestatic(CD_BIGNATOPS, "foldByteArrayLinear", MT_FOLD_LINEAR);
        cb.lstore(r[0]);
      });

  @Override
  public String id() {
    return "showbytes";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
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
