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
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class EqAddrFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "eqaddr";
  }

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /** HELLO-EQADDR: the {@code Addr} carrier for Addr# emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  /** Shared shape of the {@code Addr} boolean comparisons ({@code eq/lt/le/gt/ge}). */
  private static final MethodTypeDesc MT_ADDR_CMP =
      MethodTypeDesc.of(CD_boolean, CD_ADDR);
  /** Carrier-aware equality ({@code eqAddr#}/{@code neAddr#}) over reference lanes. */
  private static final MethodTypeDesc MT_ADDR_CARRIER_CMP =
      MethodTypeDesc.of(CD_boolean, CD_Object, CD_Object);

  /**
   * B3 cold arity-refusal builder shared by all six comparison lanes (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "eqaddr " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("eqAddr#", checked("eqAddr#", 2, 1, EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_ADDR, "eqCarrier", MT_ADDR_CARRIER_CMP);
    }, CodeBuilder::ifne)));
    // W2-R1 ADDR-ORD: unsigned order row plus inverted-eq neAddr#.
    out.put("ltAddr#", checked("ltAddr#", 2, 1, EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "lt", MT_ADDR_CMP);
    }, CodeBuilder::ifne)));
    out.put("leAddr#", checked("leAddr#", 2, 1, EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "le", MT_ADDR_CMP);
    }, CodeBuilder::ifne)));
    out.put("gtAddr#", checked("gtAddr#", 2, 1, EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "gt", MT_ADDR_CMP);
    }, CodeBuilder::ifne)));
    out.put("geAddr#", checked("geAddr#", 2, 1, EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "ge", MT_ADDR_CMP);
    }, CodeBuilder::ifne)));
    out.put("neAddr#", checked("neAddr#", 2, 1, EmitterSupport.compare((cb, a) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_ADDR, "eqCarrier", MT_ADDR_CARRIER_CMP);
    }, CodeBuilder::ifeq)));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
