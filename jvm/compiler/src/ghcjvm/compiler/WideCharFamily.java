// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code widechar} family (HELLO-WIDECHAR-RECUT, post-S2b): the {@code
 * readWideCharOffAddr#} plain emitter. {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/widechar.json}.
 *
 * <p>Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): the
 * reference-lane operand is the {@code Addr} object, the word lane the
 * element index, and the {@code Char#} result rides the word lane (no
 * separate Char lane yet, like {@code readWideCharArray#}). Native
 * addresses read little-endian and zero-extend; pure and static addresses
 * refuse inside {@code Addr.readWideCharOff} (target-defined).
 */
public final class WideCharFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "widechar";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  /** HELLO-WIDECHAR: the {@code Addr} carrier for OffAddr emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_READ_WIDECHAR =
      MethodTypeDesc.of(CD_long, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // readWideCharOffAddr#: Addr# -> Int# -> State# s -> (# State# s, Char# #)
    // (saturated shape (3, 2); the State# positions are zero-width and elided
    // from the slot arrays).
    out.put("readWideCharOffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_ADDR_READ_WIDECHAR);
      cb.lstore(r[0]);
    });
    return Map.copyOf(out);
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
