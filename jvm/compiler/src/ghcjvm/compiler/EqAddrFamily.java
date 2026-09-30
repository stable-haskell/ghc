// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code eqaddr} family (HELLO-EQADDR re-cut, post-S2b): {@code eqAddr#}
 * ({@code Addr# -> Addr# -> Int#}, saturated shape (2, 1)) is machine-word
 * pointer equality (GHC {@code mo_wordEq}, pinned GHC 9.14 {@code
 * StgToCmm/Prim.hs}) by delegating to {@code ghcjvm.rts.Addr#eq(Addr)}.
 * Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): both operands
 * are {@code Addr} references and the {@code Int#} result rides the word
 * lane (1 when the {@code boolean} is nonzero, else 0). Same-profile
 * addresses compare by value (native absolute words, pure tokens, static
 * owner identity plus token); cross-profile comparison refuses inside
 * {@code Addr.eq} (target-defined, pre-existing {@code Addr} contract).
 * {@code Primops} keeps the {@code Spec} shape. Claims:
 * {@code primops/families/eqaddr.json}.
 */
public final class EqAddrFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "eqaddr";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  /** HELLO-EQADDR: the {@code Addr} carrier for Addr# emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_EQ =
      MethodTypeDesc.of(CD_boolean, CD_ADDR);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("eqAddr#", EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "eq", MT_ADDR_EQ);
    }, CodeBuilder::ifne));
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
