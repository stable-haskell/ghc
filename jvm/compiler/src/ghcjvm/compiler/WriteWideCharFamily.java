// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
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

  /**
   * B3 spec table: the write-wide-char rows (today one) share the single
   * reference-plus-index-plus-value store shape (the low 32 bits ride the
   * Char# word lane).
   */
  private record WideCharWriteSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<WideCharWriteSpec> WRITEWIDECHAR_SPECS = List.of(
      new WideCharWriteSpec("writeWideCharOffAddr#", "writeWideCharOff", MT_WRITE));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (WideCharWriteSpec spec : WRITEWIDECHAR_SPECS) {
      out.put(spec.op(), (cb, args, results) -> {
        cb.aload(args[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(args[1]);
        cb.lload(args[2]);
        cb.invokevirtual(CD_ADDR, spec.method(), spec.desc());
      });
    }
    return Map.copyOf(out);
  }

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
