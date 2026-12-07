// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code showbytes} fusion family: {@code integerToStringBytes#} lowers
 * one lifted {@code Integer} reference to one {@code ByteArray#} reference
 * holding the exact ASCII show bytes (or an empty array for invalid inputs),
 * and {@code foldByteArrayLinear#} lowers one {@code ByteArray#} plus four
 * {@code Int#} coefficients to one {@code Int#} affine byte-fold. Both have
 * no State# position, control effect or park. Claims:
 * {@code primops/families/showbytes.json}.
 *
 * <p>The RTS helpers own rendering, canonical validation and the empty-on-
 * invalid contract; they never force their arguments. The emitters forward
 * the supplied slots; the integration owner registers each Spec shape in
 * Primops.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class ShowBytesFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_BIGNATOPS = ClassDesc.of("ghcjvm.rts.BigNatOps");
  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final MethodTypeDesc MT_BOXED = MethodTypeDesc.of(CD_BA, CD_Object);
  private static final MethodTypeDesc MT_FOLD_LINEAR = MethodTypeDesc.of(
      CD_long, CD_Object, CD_long, CD_long, CD_long, CD_long);

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /*
   * Note [Wave 205 ShowBytes Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Both lanes below index the physical slot arrays directly, so a short
   * array used to surface as the JVM's own bounds refusal with no op
   * attribution, a null carrier or slot array as a raw
   * NullPointerException, and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value was silently emitted into the classfile
   * far from the offending primop site. Both rows are therefore wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * precedence null, arity, slot values, emit: a null builder refuses with
   * the attributed null-builder diagnostic, a null slot array saws -1
   * (never 0, so it cannot alias a valid shape) and lands in the
   * attributed arity diagnostic, and a negative or past-limit slot value
   * refuses with the op-attributed slot diagnostic; an exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. Rendering, validation, and the empty-on-invalid contract stay
   * inside the {@code BigNatOps} entries.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "showbytes ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal builder (ArrayFamily parity): a null
   * {@code CodeBuilder} refuses with an attributed {@code
   * IllegalArgumentException} naming the op instead of escaping as a raw
   * {@code NullPointerException} inside the classfile API. Outlined so hot
   * entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "showbytes ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. Previously a negative slot was silently
   * emitted. The upper method-frame bound stays the verifier's domain
   * (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "showbytes ".concat(op).concat(" emitter slot index out of bounds: ")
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

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The (null, [], []) audit probe refuses closed
   * here (fail-closed parity with the ArrayFamily null-builder gate).
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        "showbytes ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (cb == null) {
        throw refuseBuilder(op);
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "integerToStringBytes#", checked("integerToStringBytes#", 1, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.invokestatic(CD_BIGNATOPS, "integerToStringBytesBoxed", MT_BOXED);
        cb.astore(r[0]);
      }),
      "foldByteArrayLinear#", checked("foldByteArrayLinear#", 5, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.lload(a[1]);
        cb.lload(a[2]);
        cb.lload(a[3]);
        cb.lload(a[4]);
        cb.invokestatic(CD_BIGNATOPS, "foldByteArrayLinear", MT_FOLD_LINEAR);
        cb.lstore(r[0]);
      }));

  @Override
  public String id() {
    return "showbytes";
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
