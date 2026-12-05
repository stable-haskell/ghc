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
  private static final MethodTypeDesc MT_READ64_AT =
      MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE64_AT =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Element read: Addr# -> Int# -> State# s -> (# State# s, <64-bit lane> #)
    // (3, 2); helper scales the element index x8. Full 64 bits preserved.
    Primops.Emitter elemRead = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt64Off", MT_READ64);
      cb.lstore(r[0]);
    };
    // Element write: Addr# -> Int# -> <64-bit lane> -> State# s -> State# s
    // (4, 1); stores all 64 bits at token + index*8.
    Primops.Emitter elemWrite = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokevirtual(CD_ADDR, "writeInt64Off", MT_WRITE64);
    };
    // Element index: Addr# -> Int# -> <64-bit lane> (2, 1); F-P1 same load.
    Primops.Emitter elemIndex = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt64Off", MT_READ64);
      cb.lstore(r[0]);
    };
    // Byte-offset read: Addr# -> Int# -> State# s -> (# State# s, <lane> #)
    // (3, 2); raw byte offset, unaligned-tolerant 8-byte LE access.
    Primops.Emitter atRead = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt64OffAt", MT_READ64_AT);
      cb.lstore(r[0]);
    };
    // Byte-offset write (4, 1); stores all 64 bits at token + offset.
    Primops.Emitter atWrite = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokevirtual(CD_ADDR, "writeInt64OffAt", MT_WRITE64_AT);
    };
    // Byte-offset index (2, 1); F-P1 same load as the read sibling.
    Primops.Emitter atIndex = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt64OffAt", MT_READ64_AT);
      cb.lstore(r[0]);
    };
    // Element group: Int, Word, Int64, Word64, Double (64-bit cells).
    out.put("readIntOffAddr#", elemRead);
    out.put("writeIntOffAddr#", elemWrite);
    out.put("indexIntOffAddr#", elemIndex);
    out.put("readWordOffAddr#", elemRead);
    out.put("writeWordOffAddr#", elemWrite);
    out.put("indexWordOffAddr#", elemIndex);
    out.put("readInt64OffAddr#", elemRead);
    out.put("writeInt64OffAddr#", elemWrite);
    out.put("indexInt64OffAddr#", elemIndex);
    out.put("readWord64OffAddr#", elemRead);
    out.put("writeWord64OffAddr#", elemWrite);
    out.put("indexWord64OffAddr#", elemIndex);
    // Double: raw-bits identity (DOUBLE rides the long lane; no conversion).
    out.put("readDoubleOffAddr#", elemRead);
    out.put("writeDoubleOffAddr#", elemWrite);
    out.put("indexDoubleOffAddr#", elemIndex);
    // Word8As group: byte-offset AsInt, AsWord, AsInt64, AsWord64, AsDouble.
    out.put("readWord8OffAddrAsInt#", atRead);
    out.put("writeWord8OffAddrAsInt#", atWrite);
    out.put("indexWord8OffAddrAsInt#", atIndex);
    out.put("readWord8OffAddrAsWord#", atRead);
    out.put("writeWord8OffAddrAsWord#", atWrite);
    out.put("indexWord8OffAddrAsWord#", atIndex);
    out.put("readWord8OffAddrAsInt64#", atRead);
    out.put("writeWord8OffAddrAsInt64#", atWrite);
    out.put("indexWord8OffAddrAsInt64#", atIndex);
    out.put("readWord8OffAddrAsWord64#", atRead);
    out.put("writeWord8OffAddrAsWord64#", atWrite);
    out.put("indexWord8OffAddrAsWord64#", atIndex);
    out.put("readWord8OffAddrAsDouble#", atRead);
    out.put("writeWord8OffAddrAsDouble#", atWrite);
    out.put("indexWord8OffAddrAsDouble#", atIndex);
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
