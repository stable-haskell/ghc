// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_Object;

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
 * StgToCmm/Prim.hs}) by delegating to the carrier-aware {@code
 * ghcjvm.rts.Addr#eqCarrier(Object, Object)}: {@code Addr} pairs compare
 * by value, {@code StablePtr} pairs by carrier identity (Goal 0028
 * sharedCAF), mixed carriers answer false. W2-R1 ADDR-ORD adds the
 * unsigned order row ({@code ltAddr#}, {@code leAddr#}, {@code gtAddr#},
 * {@code geAddr#}, same (2, 1) shape, GHC {@code mo_wordULt} and friends)
 * by delegating to {@code ghcjvm.rts.Addr#lt/le/gt/ge(Addr)}, plus {@code
 * neAddr#} as the inverted-{@code eq} branch (likewise carrier-aware).
 * Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): both
 * operands ride reference lanes ({@code Addr} or {@code StablePtr}
 * carriers) and the {@code Int#} result rides the word lane (1 when the
 * {@code boolean} is nonzero, else 0). Same-profile addresses compare by
 * value (native absolute words, pure tokens, static owner identity plus
 * token for {@code eq}/{@code ne}); the order row is supported for PURE
 * token pairs and NATIVE pairs with the same live owner, while STATIC,
 * cross-profile, and distinct-native-owner ordering refuse inside {@code
 * Addr.lt/le/gt/ge}; cross-profile {@code eq} answers false ({@code ne}
 * 1) in both orders (target-defined, pre-existing {@code Addr} contract).
 * {@code Primops} keeps the {@code Spec} shapes.
 * Claims: {@code primops/families/eqaddr.json}.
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
  /** Shared shape of the {@code Addr} boolean comparisons ({@code eq/lt/le/gt/ge}). */
  private static final MethodTypeDesc MT_ADDR_CMP =
      MethodTypeDesc.of(CD_boolean, CD_ADDR);
  /** Carrier-aware equality ({@code eqAddr#}/{@code neAddr#}) over reference lanes. */
  private static final MethodTypeDesc MT_ADDR_CARRIER_CMP =
      MethodTypeDesc.of(CD_boolean, CD_Object, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("eqAddr#", EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_ADDR, "eqCarrier", MT_ADDR_CARRIER_CMP);
    }, CodeBuilder::ifne));
    // W2-R1 ADDR-ORD: unsigned order row plus inverted-eq neAddr#.
    out.put("ltAddr#", EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "lt", MT_ADDR_CMP);
    }, CodeBuilder::ifne));
    out.put("leAddr#", EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "le", MT_ADDR_CMP);
    }, CodeBuilder::ifne));
    out.put("gtAddr#", EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "gt", MT_ADDR_CMP);
    }, CodeBuilder::ifne));
    out.put("geAddr#", EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "ge", MT_ADDR_CMP);
    }, CodeBuilder::ifne));
    out.put("neAddr#", EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_ADDR, "eqCarrier", MT_ADDR_CARRIER_CMP);
    }, CodeBuilder::ifeq));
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
