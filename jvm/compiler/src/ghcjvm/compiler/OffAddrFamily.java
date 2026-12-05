// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code offaddr} family (Goal 0024 P3, C3 GO/GO-R): 18 OffAddr
 * read/write/index emitters over the frozen native-memory helpers.
 *
 * <p>8-bit group (byte offset, no scaling): {@code readInt8OffAddr#},
 * {@code writeInt8OffAddr#}, {@code readCharOffAddr#}, {@code
 * writeCharOffAddr#}, {@code readWord8OffAddrAsChar#}, {@code
 * writeWord8OffAddrAsChar#}, {@code indexInt8OffAddr#}, {@code
 * indexWord8OffAddr#}, {@code indexWord8OffAddrAsChar#}. All delegate to
 * {@code Addr.readInt8Off}/{@code writeInt8Off} with emitter-side
 * sign/zero extension (Int8 sign-extends via {@code i2l}; Char/Word8
 * zero-extend via {@code & 0xFF}).
 *
 * <p>32-bit group (element index scaled x4 inside the helper, R-32): {@code
 * readInt32OffAddr#}, {@code readWord32OffAddr#}, {@code
 * writeInt32OffAddr#}, {@code writeWord32OffAddr#}, {@code
 * readFloatOffAddr#}, {@code writeFloatOffAddr#}, {@code
 * indexInt32OffAddr#}, {@code indexWord32OffAddr#}, {@code
 * indexFloatOffAddr#}. All delegate to {@code Addr.readWideCharOff}/{@code
 * writeWideCharOff} (frozen LE-unaligned 4-byte layout, F-E1). Int32
 * sign-extends via {@code l2i/i2l}; Word32 passes the zero-extended bits
 * through; Float passes raw IEEE-754 bits through bit-exact (FLOAT lane
 * is zero-extended raw bits, so the reinterpret is the identity, same as
 * the {@code castWord32ToFloat#} precedent; no arithmetic).
 *
 * <p>Pure {@code index*} emitters issue the same load as the stateful
 * {@code read*} (F-P1; effect difference is sequencing-only). Bounds are
 * fail-closed (F-B1): overflow-checked index scaling and token addition
 * plus FFM span faults; pure/closed profiles refuse inside {@code Addr}
 * and static writes refuse, while static 1-byte reads are served by
 * the shared {@code Addr.readInt8Off} path (H2b adoption). Claims:
 * {@code primops/families/offaddr.json}. {@code Primops} keeps the
 * Spec shapes (coordinator wires at READY).
 */
public final class OffAddrFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "offaddr";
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
  private static final MethodTypeDesc MT_READ_INT8 =
      MethodTypeDesc.of(CD_byte, CD_long);
  private static final MethodTypeDesc MT_WRITE_INT8 =
      MethodTypeDesc.of(CD_void, CD_long, CD_byte);
  private static final MethodTypeDesc MT_READ_WIDE =
      MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE_WIDE =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // readInt8OffAddr#: Addr# -> Int# -> State# s -> (# State# s, Int8# #)
    // (3, 2); invokevirtual leaves the sign-extended byte as int; i2l
    // sign-extends to the INT8 canonical form.
    out.put("readInt8OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
      cb.i2l();
      cb.lstore(r[0]);
    });
    // writeInt8OffAddr#: Addr# -> Int# -> Int8# -> State# s -> State# s
    // (4, 1); l2i+i2b truncates to the low 8 bits (same store GHC lowers).
    out.put("writeInt8OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.l2i();
      cb.i2b();
      cb.invokevirtual(CD_ADDR, "writeInt8Off", MT_WRITE_INT8);
    });
    // readCharOffAddr#: Addr# -> Int# -> State# s -> (# State# s, Char# #)
    // (3, 2); NATIVE 1-byte load zero-extended into the WORD lane (Char#
    // rides WORD; STATIC-only indexCharOffAddr# is a different primop).
    out.put("readCharOffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
      cb.sipush(0xFF);
      cb.iand();
      cb.i2l();
      cb.lstore(r[0]);
    });
    // writeCharOffAddr#: Addr# -> Int# -> Char# -> State# s -> State# s
    // (4, 1); identical 8-bit store; Char# value rides WORD lane.
    out.put("writeCharOffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.l2i();
      cb.i2b();
      cb.invokevirtual(CD_ADDR, "writeInt8Off", MT_WRITE_INT8);
    });
    // readWord8OffAddrAsChar#: layout-identical to readCharOffAddr#
    // (1-byte, byte offset); distinct table row T562.
    out.put("readWord8OffAddrAsChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
      cb.sipush(0xFF);
      cb.iand();
      cb.i2l();
      cb.lstore(r[0]);
    });
    // writeWord8OffAddrAsChar#: layout-identical to writeCharOffAddr#.
    out.put("writeWord8OffAddrAsChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.l2i();
      cb.i2b();
      cb.invokevirtual(CD_ADDR, "writeInt8Off", MT_WRITE_INT8);
    });
    // readInt32OffAddr#: Addr# -> Int# -> State# s -> (# State# s, Int32# #)
    // (3, 2); element index scaled x4 in readWideCharOff (R-32); l2i/i2l
    // re-establishes the sign-extended INT32 canonical form.
    out.put("readInt32OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
      cb.l2i();
      cb.i2l();
      cb.lstore(r[0]);
    });
    // readWord32OffAddr#: (3, 2); readWideCharOff already zero-extends.
    out.put("readWord32OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
      cb.lstore(r[0]);
    });
    // writeInt32OffAddr#: (4, 1); low32 store via writeWideCharOff.
    out.put("writeInt32OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokevirtual(CD_ADDR, "writeWideCharOff", MT_WRITE_WIDE);
    });
    // writeWord32OffAddr#: (4, 1); same low32 store.
    out.put("writeWord32OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokevirtual(CD_ADDR, "writeWideCharOff", MT_WRITE_WIDE);
    });
    // readFloatOffAddr#: (3, 2); raw LE bits zero-extended = FLOAT lane.
    // Bit-exact reinterpret is the identity (castWord32ToFloat# precedent);
    // no arithmetic, no Loader change (Float is allowlisted for oracles).
    out.put("readFloatOffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
      cb.lstore(r[0]);
    });
    // writeFloatOffAddr#: (4, 1); low32 raw-bits store, bit-exact.
    out.put("writeFloatOffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokevirtual(CD_ADDR, "writeWideCharOff", MT_WRITE_WIDE);
    });
    // indexInt8OffAddr#: Addr# -> Int# -> Int8# (2, 1); F-P1 same load.
    out.put("indexInt8OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
      cb.i2l();
      cb.lstore(r[0]);
    });
    // indexWord8OffAddr#: (2, 1); same zero-extending load.
    out.put("indexWord8OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
      cb.sipush(0xFF);
      cb.iand();
      cb.i2l();
      cb.lstore(r[0]);
    });
    // indexWord8OffAddrAsChar#: (2, 1); same load, WORD result.
    out.put("indexWord8OffAddrAsChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readInt8Off", MT_READ_INT8);
      cb.sipush(0xFF);
      cb.iand();
      cb.i2l();
      cb.lstore(r[0]);
    });
    // indexInt32OffAddr#: (2, 1); element-indexed, sign-extended.
    out.put("indexInt32OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
      cb.l2i();
      cb.i2l();
      cb.lstore(r[0]);
    });
    // indexWord32OffAddr#: (2, 1); element-indexed, zero-extended.
    out.put("indexWord32OffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
      cb.lstore(r[0]);
    });
    // indexFloatOffAddr#: (2, 1); element-indexed raw bits, bit-exact.
    out.put("indexFloatOffAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readWideCharOff", MT_READ_WIDE);
      cb.lstore(r[0]);
    });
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
