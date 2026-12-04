// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_char;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code indexchar} memory family: {@code indexCharOffAddr#} reads one
 * unsigned byte into the {@code Char#} word lane. The index is a byte offset
 * (Char width 1 in GHC's AccessOps); no State# argument or scaling applies.
 * Claims: {@code primops/families/indexchar.json}.
 *
 * <p>The existing {@link ghcjvm.rts.Addr#readCharOff(long)} runtime path owns
 * the target-defined static-literal bounds and virtual NUL terminator rule.
 * Pure and native addresses remain refused there. This family only lowers
 * the supplied reference and word slots; the integration owner registers
 * its Spec shape in Primops.
 */
public final class IndexCharFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ_CHAR = MethodTypeDesc.of(CD_char, CD_long);

  /**
   * B3 spec table: the index-char rows (today one) share the single
   * reference-plus-offset read shape; the JVM char result is already
   * unsigned and widens into the Char# word lane.
   */
  private record CharReadSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<CharReadSpec> CHAR_READ_SPECS = List.of(
      new CharReadSpec("indexCharOffAddr#", "readCharOff", MT_READ_CHAR));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (CharReadSpec spec : CHAR_READ_SPECS) {
      out.put(spec.op(), (cb, a, r) -> {
        cb.aload(a[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(a[1]);
        cb.invokevirtual(CD_ADDR, spec.method(), spec.desc());
        // JVM char is already unsigned; widen into the Char# word lane.
        cb.i2l();
        cb.lstore(r[0]);
      });
    }
    return Map.copyOf(out);
  }

  @Override
  public String id() {
    return "indexchar";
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
