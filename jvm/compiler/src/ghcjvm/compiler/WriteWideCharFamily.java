// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * Ordinary emitter for the mutable {@code writeWideCharOffAddr#} operation.
 * Formal State# positions remain in the Spec, but occupy no JVM slots.
 * The Addr helper scales the element index by four and stores the low
 * 32 bits of the Char# word lane. No parking or control dispatch is needed.
 */
public final class WriteWideCharFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_WRITE =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "writeWideCharOffAddr#", (cb, args, results) -> {
        cb.aload(args[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(args[1]);
        cb.lload(args[2]);
        cb.invokevirtual(CD_ADDR, "writeWideCharOff", MT_WRITE);
      });

  @Override
  public String id() {
    return "writewidechar";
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
