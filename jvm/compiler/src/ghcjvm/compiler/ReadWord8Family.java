// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code readword8} family (PRIMOP-FAM-READWORD8, post-S2b): the {@code
 * readWord8OffAddr#} plain emitter. {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/readword8.json}.
 *
 * <p>Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): the
 * reference-lane operand is the {@code Addr} object, the word lane the
 * element index, and the {@code Word8#} result rides the word lane (long
 * slot, like {@code readWord8Array#}). Word8 width is 1, so the element
 * index is the byte offset (no scaling) and the read delegates to the
 * shared 1-byte native path {@code Addr.readInt8Off}; the emitter
 * zero-extends ({@code & 0xFF}) into the word lane. Pure addresses
 * refuse inside {@code Addr.readInt8Off} (target-defined); static
 * regions are served there as immutable readonly loads (H2b fix), so
 * this emitter needs no static branch and its behavior is unchanged.
 * {@code jvm/rts/src} is owned elsewhere; this note tracks the
 * delegation contract only.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so the hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class ReadWord8Family implements PrimopFamilySpi {
  @Override
  public String id() {
    return "readword8";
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

  /** PRIMOP-FAM-READWORD8: the {@code Addr} carrier for OffAddr emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_READ_INT8 =
      MethodTypeDesc.of(CD_byte, CD_long);

  /*
   * Note [W193-04 ReadWord8 Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The row emitter below indexes the physical slot arrays directly
   * (a[0..1], r[0]), so a short array used to surface as the JVM's own
   * bounds refusal with no op attribution. The pre-existing arity guard
   * already attributed off-arity shapes but still dereferenced a null
   * carrier/slots as a raw NullPointerException and silently emitted a
   * negative slot value into the classfile. The row stays wrapped in the
   * local checked(op, 2, 1) with the null gate ahead of the arity gate
   * and the slot gate behind it (precedence: null, arity, slots,
   * emit): a null carrier/slots refuses with the attributed null
   * diagnostic and a negative or past-limit (> 0xFFFF, JVMS max_locals
   * is u2) slot value with the op-attributed slot diagnostic. An
   * exact-arity, in-bounds call delegates unchanged; valid arities emit
   * byte-identical bodies. The emitter pins the exact RTS entry
   * (Addr.readInt8Off), so the runtime refusal audit (negative and
   * overflowing offsets, out-of-span element indexes, pure/managed
   * carriers) stays bound inside Addr.
   *
   * <p>B3 cold refusal builders. The {@code checked} guard keeps only
   * the null/arity/slot tests plus the throw on the hot path; the message
   * concat and the {@code IllegalArgumentException} construction live
   * here so the hot entry stays well under the 325 B C2 inline budget.
   * Previously a short slot array surfaced as the JVM's own bounds
   * refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "readword8 " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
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
        "readword8 " + op
            + " emitter physical slot arity: saw null carrier or slots, want ("
            + wantArgs + "," + wantResults + ")");
  }

  /**
   * Slot count with a null-hostile sentinel (the ArrayFamily precedent): a
   * null array saws -1, never 0, so a null carrier cannot alias a valid
   * zero-slot shape in the arity diagnostic below.
   */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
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
        "readword8 " + op + " emitter slot index out of bounds: "
            + lane + " " + position + " saw " + slot + ", want [0, 65535]");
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
   * Arity guard: fail closed on malformed slots, delegate unchanged
   * otherwise. The audit probe ({@code null}, {@code []}, {@code []})
   * refuses closed here via the null arm (fail-closed parity with the
   * ArrayFamily precedent: no emission, an attributed diagnostic).
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        () -> "readword8 " + op + " emitter body must not be null");
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, slotCount(a), slotCount(r), wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // readWord8OffAddr#: Addr# -> Int# -> State# s -> (# State# s, Word8# #)
    // (saturated shape (3, 2); the State# positions are zero-width and elided
    // from the slot arrays). The invokevirtual leaves the sign-extended byte
    // as an int; sipush+iand zero-extends to the Word8# value, i2l widens to
    // the word lane.
    out.put("readWord8OffAddr#", checked("readWord8OffAddr#", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_ADDR_READ_INT8);
      cb.sipush(0xFF);
      cb.iand();
      cb.i2l();
      cb.lstore(r[0]);
    }));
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
