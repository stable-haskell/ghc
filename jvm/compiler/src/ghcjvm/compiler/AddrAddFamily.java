// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code addradd} family (HELLO-PLUSADDR-RECUT, post-S2b): the
 * {@code plusAddr#} plain emitter ({@code Addr# -> Int# -> Addr#},
 * saturated shape (2, 1)) via {@link ghcjvm.rts.Addr#plus(long)}.
 * {@code Primops} keeps the {@code Spec} shape. Claims:
 * {@code primops/families/addradd.json}.
 *
 * <p>Pure, no park, no control effect: the ordinary emitter path applies
 * (no Codegen-owned dispatch). The reference-lane operand is the
 * {@code Addr} object, the word lane the signed byte offset.
 * Pure/native profiles add with wraparound {@code long} arithmetic,
 * matching native address arithmetic bit for bit; static-profile
 * operands move the token offset within the same owner (H2a).
 */
public final class AddrAddFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addradd";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_PLUS =
      MethodTypeDesc.of(CD_ADDR, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // plusAddr#: (ADDR, INT) -> ADDR via Addr.plus.
    out.put("plusAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "plus", MT_ADDR_PLUS);
      cb.astore(r[0]);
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
