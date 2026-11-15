// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * The {@code showbytes} fusion family: {@code integerToStringBytes#} lowers
 * one lifted {@code Integer} reference to one {@code ByteArray#} reference
 * holding the exact ASCII show bytes (or an empty array for invalid inputs).
 * It has no State# position, word lane, control effect or park. Claims:
 * {@code primops/families/showbytes.json}.
 *
 * <p>The RTS helper owns rendering, canonical validation and the empty-on-
 * invalid contract; it never forces its argument. The emitter forwards the
 * supplied slots; the integration owner registers its Spec shape in Primops.
 */
public final class ShowBytesFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_BIGNATOPS = ClassDesc.of("ghcjvm.rts.BigNatOps");
  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final MethodTypeDesc MT_BOXED = MethodTypeDesc.of(CD_BA, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "integerToStringBytes#", (cb, a, r) -> {
        cb.aload(a[0]);
        cb.invokestatic(CD_BIGNATOPS, "integerToStringBytesBoxed", MT_BOXED);
        cb.astore(r[0]);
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
