// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_Object;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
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

  /*
   * Note [W205-01 EqAddr Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (a[0..1],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null carrier or slot array as a raw
   * NullPointerException, a negative slot value was silently emitted into
   * the classfile far from the offending primop site, and a long array
   * was silently admitted. Every row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the OffAddrAtomicFamily
   * precedent) with precedence null, arity, slot values, emit: a null
   * builder, carrier, or slot array refuses with the attributed null
   * diagnostic, an off-arity array with an IllegalArgumentException
   * naming the op and the saw/want shapes, and a negative or past-limit
   * (> 0xFFFF, JVMS max_locals is u2) slot value with the op-attributed
   * slot diagnostic; an exact-arity, in-bounds call delegates unchanged.
   * Valid arities emit byte-identical bodies. Carrier/profile refusals
   * stay inside {@code Addr.eqCarrier}/{@code lt/le/gt/ge} (each row pins
   * its exact entry target so the audit stays bound). The (null, [], [])
   * audit probe refuses with the attributed arity diagnostic, never a raw
   * NullPointerException or a silent admit.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "eqaddr " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /**
   * B3 cold null-slot refusal: a null builder, carrier, or slot array is a
   * malformed emitter invocation, so it refuses with the attributed family
   * text instead of surfacing the JVM's own NullPointerException with no
   * op attribution. The message keeps the family id and the {@code
   * physical slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "eqaddr ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "eqaddr ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Null/arity/slot-index guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "eqaddr emitter op must not be null");
    Objects.requireNonNull(body, "eqaddr ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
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
