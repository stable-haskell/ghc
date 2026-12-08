// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code bytecontents} memory family: {@code byteArrayContents#} lowers
 * one ByteArray# reference to one Addr# reference. It has no State# position,
 * word lane, control effect or park. Claims:
 * {@code primops/families/bytecontents.json}.
 *
 * <p>The frozen RTS helper owns frozen/pinned validation, canonical storage
 * and owner lifetime. The emitter forwards the supplied slots; the integration
 * owner registers its Spec shape in Primops.
 *
 * <p>B3 intword slice: the descriptor stays {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so the hot entry stays well under the C2 {@code FreqInlineSize} (325 B)
 * budget.
 */
public final class ByteArrayContentsFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_BYTEARRAY_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_CONTENTS = MethodTypeDesc.of(CD_ADDR, CD_Object);

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /*
   * Note [W194-03 ByteContents Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter below indexes the physical slot arrays directly (a[0],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null array as a raw
   * NullPointerException, a negative slot value was silently emitted into
   * the classfile far from the offending primop site, and a long array
   * was silently admitted. The row is therefore wrapped in
   * checked(op, 1, 1) (the ArrayFamily precedent) with precedence null,
   * arity, slot values, emit: a null builder or slot array refuses with
   * the attributed null diagnostic, an off-arity array with an
   * IllegalArgumentException naming the op and the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * with the op-attributed slot diagnostic; an exact-arity, in-bounds
   * call delegates unchanged. Valid arities with in-bounds slots emit
   * byte-identical bodies. The frozen/pinned validation, the canonical
   * storage and owner-lifetime checks, and the unpinned/mutable-carrier
   * ownership refusal stay inside {@code ByteArrayOps.byteArrayContents}
   * (the row pins that exact entry target so the audit stays bound).
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so the hot entry
   * stays well under the 325 B C2 inline budget.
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
        "bytecontents ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null builder or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bytecontents ".concat(op).concat(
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
        "bytecontents ".concat(op).concat(" emitter slot index out of bounds: ")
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
    Objects.requireNonNull(op, "bytecontents emitter op must not be null");
    Objects.requireNonNull(body,
        "bytecontents ".concat(op).concat(" emitter body must not be null"));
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

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "byteArrayContents#", checked("byteArrayContents#", 1, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.invokestatic(CD_BYTEARRAY_OPS, "byteArrayContents", MT_CONTENTS);
        cb.astore(r[0]);
      }));

  @Override
  public String id() {
    return "bytecontents";
  }

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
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
