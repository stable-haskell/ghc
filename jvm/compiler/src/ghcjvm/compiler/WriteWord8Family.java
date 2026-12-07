// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code writeword8} family (WRITEWORD8, post-S2b): the {@code
 * writeWord8OffAddr#} plain emitter. {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/writeword8.json}.
 *
 * <p>Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): the
 * reference-lane operand is the {@code Addr} object, the first word lane
 * the byte offset, the second word lane the value whose low 8 bits are
 * stored ({@code l2i+i2b} truncation, mirroring {@code
 * ByteArrayOps.writeWord8}'s {@code (byte) v}). There is no Word8 OffAddr
 * RTS entry point, so the emitter calls {@code Addr.writeInt8Off}: the
 * same single-byte store at {@code base+offset} (GHC lowers both primops
 * to the same 8-bit write), including its native-only profile contract —
 * pure and static addresses refuse inside {@code Addr.writeInt8Off}
 * (target-defined).
 */
public final class WriteWord8Family implements PrimopFamilySpi {
  @Override
  public String id() {
    return "writeword8";
  }

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /** WRITEWORD8: the {@code Addr} carrier for OffAddr emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_WRITE_INT8 =
      MethodTypeDesc.of(CD_void, CD_long, CD_byte);

  /**
   * B3 prim-misc slice: the row table stays {@code static final}; the
   * registries are static instances (no per-call {@code Map.of}/{@code
   * Set.of}); and the physical-slot arity refusal is a shared cold builder
   * so the hot entry stays well under the C2 {@code FreqInlineSize}
   * (325 B) budget.
   */

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /*
   * Note [W205-01 WriteWord8 Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter below indexes the physical slot arrays directly (a[0..2]),
   * so a short array used to surface as the JVM's own bounds refusal with
   * no op attribution, a null carrier or slot array as a raw
   * NullPointerException, a negative slot value was silently emitted into
   * the classfile far from the offending primop site, and a long array
   * was silently admitted. The row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the OffAddrAtomicFamily
   * precedent) with precedence null, arity, slot values, emit: a null
   * builder, carrier, or slot array refuses with the attributed null
   * diagnostic, an off-arity array with an IllegalArgumentException
   * naming the op and the saw/want shapes, and a negative or past-limit
   * (> 0xFFFF, JVMS max_locals is u2) slot value with the op-attributed
   * slot diagnostic; an exact-arity, in-bounds call delegates unchanged.
   * Valid arities emit byte-identical bodies. Lane ownership/profile
   * refusals stay inside {@code Addr.writeInt8Off} (the row pins its
   * exact entry target so the audit stays bound). The (null, [], [])
   * audit probe refuses with the attributed arity diagnostic, never a raw
   * NullPointerException or a silent admit.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so the hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "writeword8 " + op + " emitter physical slot arity: saw ("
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
        "writeword8 ".concat(op).concat(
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
        "writeword8 ".concat(op).concat(" emitter slot index out of bounds: ")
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
    Objects.requireNonNull(op, "writeword8 emitter op must not be null");
    Objects.requireNonNull(body, "writeword8 ".concat(op).concat(" emitter body must not be null"));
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

  /**
   * B3 spec table: the write-word8 rows (today one) share the single
   * reference-plus-offset-plus-value store shape; the {@code l2i}/{@code
   * i2b} narrowing keeps the low-8-bit truncation contract of {@code
   * ByteArrayOps.writeWord8}.
   */
  private record Word8WriteSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<Word8WriteSpec> WRITEWORD8_SPECS = List.of(
      new Word8WriteSpec("writeWord8OffAddr#", "writeInt8Off", MT_ADDR_WRITE_INT8));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // writeWord8OffAddr#: Addr# -> Int# -> Word8# -> State# s -> State# s
    // (saturated shape (4, 1); the State# positions are zero-width and elided
    // from the slot arrays).
    for (Word8WriteSpec spec : WRITEWORD8_SPECS) {
      out.put(spec.op(), checked(spec.op(), 3, 0, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(a[1]);
        cb.lload(a[2]);
        cb.l2i();
        cb.i2b();
        cb.invokevirtual(CD_ADDR, spec.method(), spec.desc());
      }));
    }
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
