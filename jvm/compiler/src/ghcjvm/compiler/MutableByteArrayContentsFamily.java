// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * The {@code mutablecontents} memory family: {@code mutableByteArrayContents#}
 * lowers one MutableByteArray# reference to one Addr# reference. It has no
 * State# position, word lane, control effect or park. Claims:
 * {@code primops/families/mutablecontents.json}.
 *
 * <p>The frozen RTS helper owns pinned/mutable validation, storage aliasing
 * and owner lifetime. The emitter forwards the supplied slots; the integration
 * owner registers its Spec shape in Primops.
 */
public final class MutableByteArrayContentsFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_BYTEARRAY_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_CONTENTS = MethodTypeDesc.of(CD_ADDR, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "mutableByteArrayContents#", (cb, a, r) -> {
        cb.aload(a[0]);
        cb.invokestatic(CD_BYTEARRAY_OPS, "mutableByteArrayContents", MT_CONTENTS);
        cb.astore(r[0]);
      });

  @Override
  public String id() {
    return "mutablecontents";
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
