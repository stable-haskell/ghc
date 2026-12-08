// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code addradd} family (HELLO-PLUSADDR-RECUT, post-S2b, extended by
 * the AddrArith slice): the {@code plusAddr#} plain emitter ({@code Addr#
 * -> Int# -> Addr#}, saturated shape (2, 1)) via {@link
 * ghcjvm.rts.Addr#plus(long)}, plus the {@code minusAddr#} ({@code Addr#
 * -> Addr# -> Int#}, shape (2, 1)) and {@code remAddr#} ({@code Addr# ->
 * Int# -> Int#}, shape (2, 1)) plain emitters via {@link
 * ghcjvm.rts.Addr#minus(ghcjvm.rts.Addr)} and {@link
 * ghcjvm.rts.Addr#rem(long)}. {@code Primops} keeps the {@code Spec}
 * shapes. Claims: {@code primops/families/addradd.json}.
 *
 * <p>Pure, no park, no control effect: the ordinary emitter path applies
 * (no Codegen-owned dispatch). The reference-lane operand is the
 * {@code Addr} object, the word lane the signed byte offset (plus), the
 * second address (minus), or the modulus (rem); both new results ride the
 * word lane. Pure/native profiles compute with wraparound {@code long}
 * arithmetic (minus) and unsigned remainder (rem), matching native
 * address arithmetic bit for bit; static-profile operands stay REFUSED
 * inside {@code Addr} (target-defined, pre-existing {@code Addr}
 * contract), as do cross-profile/cross-owner minus and rem by zero.
 */
public final class AddrAddFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addradd";
  }

  /**
   * B3 hoisted empty registries: the no-handler / no-owned / no-effect
   * answers are single shared instances, so repeated registry queries
   * allocate nothing per call.
   */
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_NAMES = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_ADDR_PLUS =
      MethodTypeDesc.of(CD_ADDR, CD_long);
  private static final MethodTypeDesc MT_ADDR_MINUS_CARRIER =
      MethodTypeDesc.of(CD_long, CD_OBJECT, CD_OBJECT);
  private static final MethodTypeDesc MT_ADDR_REM =
      MethodTypeDesc.of(CD_long, CD_long);

  /*
   * Note [W193-02 AddrAdd Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (a[0..1],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null array as a raw
   * NullPointerException, and a negative slot value was silently emitted
   * into the classfile far from the offending primop site. Every row is
   * therefore wrapped in checked(op, 2, 1) (the ArrayFamily precedent): a
   * null carrier/slots refuses with the attributed null diagnostic and an
   * off-arity array with an IllegalArgumentException naming the op and
   * the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * refuses with the op-attributed slot diagnostic. An exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. Runtime value checks (cross-profile/cross-owner minus, rem by
   * zero, static-profile arithmetic) stay refused inside Addr (the
   * pre-existing target-defined contract); the emitter pins the exact
   * entry targets so that audit stays bound.
   *
   * <p>W208 hardening: the {@code checked} prologue additionally fails
   * fast with {@code Objects.requireNonNull} naming the op when the
   * emitter body (a wiring-time programming error) is absent, and {@code
   * slotCount} states the null-hostile normalization (a null side saws
   * -1, never 0) the explicit null gate implements inline. The
   * {@code (null, [], [])} audit probe refuses closed through the null
   * gate on every row.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "addradd ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "addradd ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * Slot count with a null-hostile sentinel: a null array saws -1, never 0.
   * The explicit null gate in {@link #checked} refuses a null carrier or
   * slot array before any length test, so a null side can never alias a
   * valid shape (including an empty-slot shape); this counter states the
   * same ArrayFamily normalization for the audit.
   */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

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
        "addradd ".concat(op).concat(" emitter slot index out of bounds: ")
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

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "addradd emitter op must not be null");
    Objects.requireNonNull(body,
        "addradd ".concat(op).concat(" emitter body must not be null"));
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
    // plusAddr#: (ADDR, INT) -> ADDR via Addr.plus.
    out.put("plusAddr#", checked("plusAddr#", 2, 1, addrVirtual("plus", MT_ADDR_PLUS, true)));
    // minusAddr#: (ADDR, ADDR) -> INT via Addr.minusCarrier.
    out.put("minusAddr#", checked("minusAddr#", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_ADDR, "minusCarrier", MT_ADDR_MINUS_CARRIER);
      cb.lstore(r[0]);
    }));
    // remAddr#: (ADDR, INT) -> INT via Addr.rem. Same call shape as
    // plusAddr# (reference receiver plus word lane, invokevirtual); the
    // unsigned remainder rides the word lane.
    out.put("remAddr#", checked("remAddr#", 2, 1, addrVirtual("rem", MT_ADDR_REM, false)));
    return Map.copyOf(out);
  }

  /**
   * Shared (ADDR, INT) virtual-call lowering: checked receiver plus word
   * lane, one {@code invokevirtual}, result on the address lane (plus) or
   * the word lane (rem). B3 table-driven shape; exact RTS targets kept.
   */
  private static Primops.Emitter addrVirtual(
      String method, MethodTypeDesc type, boolean resultAddr) {
    return (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, method, type);
      if (resultAddr) {
        cb.astore(r[0]);
      } else {
        cb.lstore(r[0]);
      }
    };
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_NAMES;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_NAMES;
  }
}
