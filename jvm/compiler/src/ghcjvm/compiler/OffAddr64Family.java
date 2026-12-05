// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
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

  /**
   * B3 cold arity-refusal builder shared by all offaddr64 lanes (see Note
   * [B3 Mem Families Perf] in {@code OffAddrFamily}). The {@code checked}
   * guard keeps only the length tests plus the throw on the hot path; the
   * message concat and the {@code IllegalArgumentException} construction
   * live here so every hot entry stays well under the 325 B C2 inline
   * budget. Previously a short slot array surfaced as the JVM's own
   * bounds refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddr64 " + op + " emitter physical slot arity: saw ("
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
