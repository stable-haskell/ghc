// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code offaddr64} family (Goal 0024 P6, BUILD policy): 30 64-bit
 * OffAddr read/write/index emitters over the frozen native-memory helpers.
 *
 * <p>Element group (15; index scaled x8 inside the helper): {@code
 * readIntOffAddr#}, {@code writeIntOffAddr#}, {@code indexIntOffAddr#},
 * {@code readWordOffAddr#}, {@code writeWordOffAddr#}, {@code
 * indexWordOffAddr#}, {@code readInt64OffAddr#}, {@code writeInt64OffAddr#},
 * {@code indexInt64OffAddr#}, {@code readWord64OffAddr#}, {@code
 * writeWord64OffAddr#}, {@code indexWord64OffAddr#}, {@code
 * readDoubleOffAddr#}, {@code writeDoubleOffAddr#}, {@code
 * indexDoubleOffAddr#}. {@code Int}/{@code Word} are 64-bit on this
 * profile, so all five lanes share the same 8-byte cells and delegate to
 * {@code Addr.readInt64Off}/{@code writeInt64Off} (frozen LE-unaligned
 * 8-byte layout, F-E1). All 64 bits are preserved; there is no
 * sign/zero extension step (Int vs Word differ only in downstream
 * interpretation, and the Check asserts both readings of shared
 * bit patterns).
 *
 * <p>Word8As group (15; raw byte offset, unaligned-tolerant): {@code
 * readWord8OffAddrAsInt#}, {@code writeWord8OffAddrAsInt#}, {@code
 * indexWord8OffAddrAsInt#}, and the {@code AsWord}, {@code AsInt64},
 * {@code AsWord64}, {@code AsDouble} siblings. All delegate to {@code
 * Addr.readInt64OffAt}/{@code writeInt64OffAt} (frozen byte-offset
 * 8-byte LE layout, F-E1).
 *
 * <p>{@code Double} is a raw 64-bit reinterpret only: the DOUBLE lane
 * already rides the long word lane (same identity as the {@code
 * castDoubleToWord64#} precedent), so the emitters pass the bits through
 * with no FP arithmetic, no {@code Math}, and no bit-conversion calls.
 *
 * <p>Pure {@code index*} emitters issue the same load as the stateful
 * {@code read*} (F-P1; effect difference is sequencing-only). Bounds are
 * fail-closed (F-B1): overflow-checked index scaling and token addition
 * plus FFM span faults; pure/static/closed profiles refuse inside {@code
 * Addr}. No extra keepAlive is emitted (F-L1). Emitters call only {@code
 * Addr.*Off*} methods, never {@code NativeSegment} directly. Claims:
 * {@code primops/families/offaddr64.json}. {@code Primops} keeps the
 * Spec shapes (coordinator wires at READY).
 */
public final class OffAddr64Family implements PrimopFamilySpi {
  @Override
  public String id() {
    return "offaddr64";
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
  private static final MethodTypeDesc MT_READ64 =
      MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE64 =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);
  // B3 descriptor dedup (see Note [B3 Mem Families Perf] in {@code
  // OffAddrFamily}): the byte-offset rows name the same element
  // descriptors above instead of carrying identical duplicates; every
  // 64-bit lane in this profile shares the same 8-byte cell shape.

  /*
   * Note [W205-01 OffAddr64 Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (a[0..2],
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
   * Valid arities emit byte-identical bodies. Lane ownership/profile
   * refusals stay inside the {@code Addr} entries (each row pins its
   * exact entry target so the audit stays bound). The (null, [], [])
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
        "offaddr64 " + op + " emitter physical slot arity: saw ("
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
        "offaddr64 ".concat(op).concat(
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
        "offaddr64 ".concat(op).concat(" emitter slot index out of bounds: ")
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
    Objects.requireNonNull(op, "offaddr64 emitter op must not be null");
    Objects.requireNonNull(body, "offaddr64 ".concat(op).concat(" emitter body must not be null"));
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

  // B3 fused shapes (see Note [B3 Mem Families Perf] in {@code
  // OffAddrFamily}): the 30 rows below collapse to 4 shared checked
  // instances. Element reads and indexes (F-P1 same load) share one
  // instance, as do the byte-offset read/index twins; all five 64-bit
  // lanes share the element shapes. Emission is byte-identical to the
  // pre-slice per-row lambdas.
  /** Element 64-bit load (helper scales the element index x8). */
  private static final Primops.Emitter READ_ELEM = checked("read:elem64", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readInt64Off", MT_READ64);
    cb.lstore(r[0]);
  });

  /** Element 64-bit store (all 64 bits at token + index*8). */
  private static final Primops.Emitter WRITE_ELEM = checked("write:elem64", 3, 0, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.lload(a[2]);
    cb.invokevirtual(CD_ADDR, "writeInt64Off", MT_WRITE64);
  });

  /** Byte-offset 64-bit load (raw byte offset, unaligned-tolerant LE). */
  private static final Primops.Emitter READ_AT = checked("read:at64", 2, 1, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokevirtual(CD_ADDR, "readInt64OffAt", MT_READ64);
    cb.lstore(r[0]);
  });

  /** Byte-offset 64-bit store (all 64 bits at token + offset). */
  private static final Primops.Emitter WRITE_AT = checked("write:at64", 3, 0, (cb, a, r) -> {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.lload(a[2]);
    cb.invokevirtual(CD_ADDR, "writeInt64OffAt", MT_WRITE64);
  });

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Element group: Int, Word, Int64, Word64, Double (64-bit cells).
    out.put("readIntOffAddr#", READ_ELEM);
    out.put("writeIntOffAddr#", WRITE_ELEM);
    out.put("indexIntOffAddr#", READ_ELEM);
    out.put("readWordOffAddr#", READ_ELEM);
    out.put("writeWordOffAddr#", WRITE_ELEM);
    out.put("indexWordOffAddr#", READ_ELEM);
    out.put("readInt64OffAddr#", READ_ELEM);
    out.put("writeInt64OffAddr#", WRITE_ELEM);
    out.put("indexInt64OffAddr#", READ_ELEM);
    out.put("readWord64OffAddr#", READ_ELEM);
    out.put("writeWord64OffAddr#", WRITE_ELEM);
    out.put("indexWord64OffAddr#", READ_ELEM);
    // Double: raw-bits identity (DOUBLE rides the long lane; no conversion).
    out.put("readDoubleOffAddr#", READ_ELEM);
    out.put("writeDoubleOffAddr#", WRITE_ELEM);
    out.put("indexDoubleOffAddr#", READ_ELEM);
    // Word8As group: byte-offset AsInt, AsWord, AsInt64, AsWord64, AsDouble.
    out.put("readWord8OffAddrAsInt#", READ_AT);
    out.put("writeWord8OffAddrAsInt#", WRITE_AT);
    out.put("indexWord8OffAddrAsInt#", READ_AT);
    out.put("readWord8OffAddrAsWord#", READ_AT);
    out.put("writeWord8OffAddrAsWord#", WRITE_AT);
    out.put("indexWord8OffAddrAsWord#", READ_AT);
    out.put("readWord8OffAddrAsInt64#", READ_AT);
    out.put("writeWord8OffAddrAsInt64#", WRITE_AT);
    out.put("indexWord8OffAddrAsInt64#", READ_AT);
    out.put("readWord8OffAddrAsWord64#", READ_AT);
    out.put("writeWord8OffAddrAsWord64#", WRITE_AT);
    out.put("indexWord8OffAddrAsWord64#", READ_AT);
    out.put("readWord8OffAddrAsDouble#", READ_AT);
    out.put("writeWord8OffAddrAsDouble#", WRITE_AT);
    out.put("indexWord8OffAddrAsDouble#", READ_AT);
    return Map.copyOf(out);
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
