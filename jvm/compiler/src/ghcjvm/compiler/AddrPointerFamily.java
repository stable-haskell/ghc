// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code addrpointer} family (F-A2 bounded bridge): the single
 * {@code readAddrOffAddr#} plain emitter ({@code Addr# -> Int# -> State# s
 * -> (# State# s, Addr# #)}, saturated shape (3, 2), emitted slots
 * {@code [a0, a1] -> [r0]}) via {@link ghcjvm.rts.Addr#readAddrOff(long)}.
 * {@code Primops} keeps the {@code Spec} shape (coordinator wires at
 * READY). Claims: {@code primops/families/addrpointer.json}.
 *
 * <p>Pure emitter path (no Codegen-owned dispatch, no control effect, no
 * park): the reference-lane operand is the {@code Addr} source object,
 * the word lane the element index (scaled x8 inside the helper, checked
 * arithmetic plus an explicit full-8-byte span check); the loaded
 * address rides the reference lane. NATIVE source required; pure, static,
 * and closed profiles refuse inside {@code Addr}, as do unknown,
 * changed, or unregistered nonzero words — only trusted-registered
 * cells with exact loaded bits reconstruct, and only the zero word maps
 * to {@code nullAddr#} (after the span checks).
 */
public final class AddrPointerFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addrpointer";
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
  private static final MethodTypeDesc MT_READ_ADDR_OFF =
      MethodTypeDesc.of(CD_ADDR, CD_long);

  /*
   * Note [W193-02 AddrPointer Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter below indexes the physical slot arrays directly (a[0..1],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null array as a raw
   * NullPointerException, a negative slot value was silently emitted into
   * the classfile far from the offending primop site, and a long array
   * was silently admitted. The row is therefore wrapped in checked(op, 2,
   * 1) (the ArrayFamily precedent): a null carrier/slots refuses with the
   * attributed null diagnostic, an off-arity array with an
   * IllegalArgumentException naming the op and the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * with the op-attributed slot diagnostic; an exact-arity, in-bounds
   * call delegates unchanged. Valid arities emit byte-identical bodies.
   * The 8-byte index scaling and the full-span check stay inside {@code
   * Addr.readAddrOff} (overflow-checked scaling plus the explicit span
   * gate); the emitter pins that exact entry target so the audit stays
   * bound.
   *
   * <p>W208 hardening: the {@code checked} prologue additionally fails
   * fast with {@code Objects.requireNonNull} naming the op when the
   * emitter body (a wiring-time programming error) is absent, and {@code
   * slotCount} states the null-hostile normalization (a null side saws
   * -1, never 0) the explicit null gate implements inline. The
   * {@code (null, [], [])} audit probe refuses closed through the null
   * gate.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "addrpointer ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "addrpointer ".concat(op).concat(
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
        "addrpointer ".concat(op).concat(" emitter slot index out of bounds: ")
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
    Objects.requireNonNull(op, "addrpointer emitter op must not be null");
    Objects.requireNonNull(body,
        "addrpointer ".concat(op).concat(" emitter body must not be null"));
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

  private static final Map<String, Primops.Emitter> EMITTERS =
      Map.of("readAddrOffAddr#", checked("readAddrOffAddr#", 2, 1, readEmitter()));

  // readAddrOffAddr#: (ADDR, INT) -> ADDR via Addr.readAddrOff.
  // (3, 2); the VOID state lanes are omitted from the slot arrays by
  // the generic caller, so the emitter moves only a0/a1 into r0.
  private static Primops.Emitter readEmitter() {
    return (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readAddrOff", MT_READ_ADDR_OFF);
      cb.astore(r[0]);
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
