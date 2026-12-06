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
 * The {@code stableptrcell} family (Goal 0024 L-StablePtr lane): 12
 * StablePtr-target pointer ops on the frozen F-STAB source-owner-scoped
 * lifted-cell contract. Pinned-table evidence: {@code
 * primops/generated/table.tsv} rows {@code IndexByteArrayOp_StablePtr}
 * (398), {@code IndexByteArrayOp_Word8AsStablePtr} (414), {@code
 * ReadByteArrayOp_StablePtr} (428), {@code
 * ReadByteArrayOp_Word8AsStablePtr} (444), {@code
 * WriteByteArrayOp_StablePtr} (458), {@code
 * WriteByteArrayOp_Word8AsStablePtr} (474), {@code
 * IndexOffAddrOp_StablePtr} (523), {@code
 * IndexOffAddrOp_Word8AsStablePtr} (539), {@code
 * ReadOffAddrOp_StablePtr} (553), {@code
 * ReadOffAddrOp_Word8AsStablePtr} (569), {@code
 * WriteOffAddrOp_StablePtr} (583), {@code
 * WriteOffAddrOp_Word8AsStablePtr} (599). Claims: {@code
 * primops/families/stableptrcell.json}. {@code Primops} keeps the Spec
 * shapes (coordinator wires at READY).
 *
 * <p>StablePtr# carriers ride the Object lane holding {@code
 * StableTable.StablePtr} objects (the S1 ADDR-lane Spec convention for
 * StablePtr positions): emitters pass carriers with plain {@code aload} /
 * {@code astore} and NO {@code checkcast} (mirroring {@link
 * StablePtrFamily}); validation lives inside the RTS ({@code
 * StablePtrOps.requireCarrier}). Carrier, span, overflow, alignment,
 * profile, and staleness failures all refuse before any table is changed,
 * and installs/writes store no payload bytes.
 *
 * <p>Per-name emitter paths (all single-block, no control effect, no park):
 *
 * <ul>
 *   <li>{@code indexStablePtrArray#} {@code (2,1,[UNLIFTED,INT],[ADDR])}
 *   and {@code readStablePtrArray#} {@code
 *   (3,2,[UNLIFTED,INT,VOID],[VOID,ADDR])}: element reads — {@code
 *   invokestatic StablePtrCells.indexStablePtrArray/readStablePtrArray
 *   (Object;J)Object;}. The index form resolves frozen pinned carriers
 *   while the read form resolves mutable pinned carriers (the L2b
 *   deliberate split); both then issue the F-P1 same lifted load.</li>
 *   <li>{@code indexWord8ArrayAsStablePtr#} {@code (2,1,[UNLIFTED,INT],
 *   [ADDR])} and {@code readWord8ArrayAsStablePtr#} {@code
 *   (3,2,[UNLIFTED,INT,VOID],[VOID,ADDR])}: byte-offset views over any
 *   full-8-byte in-span cell (unaligned-tolerant; exact-offset lookup) —
 *   {@code invokestatic
 *   StablePtrCells.indexWord8ArrayAsStablePtr/readWord8ArrayAsStablePtr
 *   (Object;J)Object;}.</li>
 *   <li>{@code writeStablePtrArray#} and {@code
 *   writeWord8ArrayAsStablePtr#} {@code
 *   (4,1,[UNLIFTED,INT,ADDR,VOID],[VOID])}: bytes-untouched
 *   single-cell registrations — {@code invokestatic
 *   StablePtrCells.writeStablePtrArray/writeWord8ArrayAsStablePtr
 *   (Object;J;Object;)V} (carrier validated inside the RTS; no
 *   checkcast).</li>
 *   <li>{@code indexStablePtrOffAddr#} {@code (2,1,[ADDR,INT],[ADDR])} and
 *   {@code readStablePtrOffAddr#} {@code (3,2,[ADDR,INT,VOID],
 *   [VOID,ADDR])}: element reads over a native base ({@code checkcast
 *   Addr} on the base only) — {@code invokestatic
 *   StablePtrCells.indexStablePtrOffAddr/readStablePtrOffAddr
 *   (LAddr;J)Object;}, the F-P1 same lifted load.</li>
 *   <li>{@code indexWord8OffAddrAsStablePtr#} {@code (2,1,[ADDR,INT],
 *   [ADDR])} and {@code readWord8OffAddrAsStablePtr#} {@code
 *   (3,2,[ADDR,INT,VOID],[VOID,ADDR])}: byte-offset views — {@code
 *   invokestatic
 *   StablePtrCells.indexWord8OffAddrAsStablePtr/readWord8OffAddrAsStablePtr
 *   (LAddr;J)Object;}.</li>
 *   <li>{@code writeStablePtrOffAddr#} and {@code
 *   writeWord8OffAddrAsStablePtr#} {@code
 *   (4,1,[ADDR,INT,ADDR,VOID],[VOID])}: bytes-untouched single-cell
 *   registrations — {@code invokestatic
 *   StablePtrCells.writeStablePtrOffAddr/writeWord8OffAddrAsStablePtr
 *   (LAddr;J;Object;)V}.</li>
 * </ul>
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared lowering per shape ({@code emitBaRead}
 * / {@code emitBaWrite} / {@code emitOffRead} / {@code emitOffWrite}),
 * cold builders via {@code .concat(...)}.
 */
public final class StablePtrCellFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "stableptrcell";
  }

  /**
   * B3 shared registries: the empty handler/ownership/effect queries each
   * built a fresh immutable per call; one static each serves every call.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> NO_OWNED = Set.of();
  private static final Set<String> NO_FX = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return EMPTY_HANDLERS;
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.StablePtrCells");
  private static final ClassDesc CD_OBJ = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_BA_READ =
      MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_long);
  private static final MethodTypeDesc MT_BA_WRITE =
      MethodTypeDesc.of(CD_void, CD_OBJ, CD_long, CD_OBJ);
  private static final MethodTypeDesc MT_OFF_READ =
      MethodTypeDesc.of(CD_OBJ, CD_ADDR, CD_long);
  private static final MethodTypeDesc MT_OFF_WRITE =
      MethodTypeDesc.of(CD_void, CD_ADDR, CD_long, CD_OBJ);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /**
   * B3 shared array-cell read: the four pinned-carrier reads differ only in
   * the RTS entry (frozen vs mutable contents, cell vs byte-offset view);
   * one lowering emits the F-P1 same lifted load for all four rows.
   */
  private static void emitBaRead(
      java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String entry) {
    cb.aload(a[0]);
    cb.lload(a[1]);
    cb.invokestatic(CD_OPS, entry, MT_BA_READ);
    cb.astore(r[0]);
  }

  /**
   * B3 shared array-cell write: the two pinned-carrier registrations differ
   * only in the RTS entry; one lowering emits the bytes-untouched single
   * cell store for both rows.
   */
  private static void emitBaWrite(
      java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String entry) {
    cb.aload(a[0]);
    cb.lload(a[1]);
    cb.aload(a[2]);
    cb.invokestatic(CD_OPS, entry, MT_BA_WRITE);
  }

  /**
   * B3 shared off-addr read: the four native-base reads differ only in the
   * RTS entry; one lowering emits the base checkcast plus the F-P1 same
   * lifted load for all four rows.
   */
  private static void emitOffRead(
      java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String entry) {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.invokestatic(CD_OPS, entry, MT_OFF_READ);
    cb.astore(r[0]);
  }

  /**
   * B3 shared off-addr write: the two native-base registrations differ only
   * in the RTS entry; one lowering emits the bytes-untouched single-cell
   * store for both rows.
   */
  private static void emitOffWrite(
      java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String entry) {
    cb.aload(a[0]);
    cb.checkcast(CD_ADDR);
    cb.lload(a[1]);
    cb.aload(a[2]);
    cb.invokestatic(CD_OPS, entry, MT_OFF_WRITE);
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // indexStablePtrArray#: ByteArray# -> Int# -> StablePtr# a (2, 1);
    // frozen pinned carrier, resolved through the immutable-contents path.
    out.put("indexStablePtrArray#", (cb, a, r) -> emitBaRead(cb, a, r, "indexStablePtrArray"));
    // readStablePtrArray#: MutableByteArray# s -> Int# -> State# s ->
    // StablePtr# a (3, 2); mutable pinned carrier, resolved through the
    // mutable-contents path, then the F-P1 same lifted load.
    out.put("readStablePtrArray#", (cb, a, r) -> emitBaRead(cb, a, r, "readStablePtrArray"));
    // indexWord8ArrayAsStablePtr#: byte-offset view over a frozen pinned
    // carrier; any full-8-byte in-span cell (unaligned-tolerant).
    out.put("indexWord8ArrayAsStablePtr#",
        (cb, a, r) -> emitBaRead(cb, a, r, "indexWord8ArrayAsStablePtr"));
    // readWord8ArrayAsStablePtr#: byte-offset view over a mutable pinned
    // carrier (F-P1 with the index form).
    out.put("readWord8ArrayAsStablePtr#",
        (cb, a, r) -> emitBaRead(cb, a, r, "readWord8ArrayAsStablePtr"));
    // writeStablePtrArray#: MutableByteArray# s -> Int# -> StablePtr# a ->
    // State# s -> State# s (4, 1); bytes-untouched single-cell
    // registration at base + index*8. No checkcast: the RTS validates.
    out.put("writeStablePtrArray#", (cb, a, r) -> emitBaWrite(cb, a, r, "writeStablePtrArray"));
    // writeWord8ArrayAsStablePtr#: bytes-untouched single-cell
    // registration at base + byteOffset.
    out.put("writeWord8ArrayAsStablePtr#",
        (cb, a, r) -> emitBaWrite(cb, a, r, "writeWord8ArrayAsStablePtr"));
    // indexStablePtrOffAddr#: Addr# -> Int# -> StablePtr# a (2, 1); native
    // base only (checkcast on the base; the carrier needs none).
    out.put("indexStablePtrOffAddr#",
        (cb, a, r) -> emitOffRead(cb, a, r, "indexStablePtrOffAddr"));
    // readStablePtrOffAddr#: the F-P1 same lifted load as the index form.
    out.put("readStablePtrOffAddr#", (cb, a, r) -> emitOffRead(cb, a, r, "readStablePtrOffAddr"));
    // indexWord8OffAddrAsStablePtr#: byte-offset view over a native base.
    out.put("indexWord8OffAddrAsStablePtr#",
        (cb, a, r) -> emitOffRead(cb, a, r, "indexWord8OffAddrAsStablePtr"));
    // readWord8OffAddrAsStablePtr#: the F-P1 same lifted load.
    out.put("readWord8OffAddrAsStablePtr#",
        (cb, a, r) -> emitOffRead(cb, a, r, "readWord8OffAddrAsStablePtr"));
    // writeStablePtrOffAddr#: Addr# -> Int# -> StablePtr# a -> State# s ->
    // State# s (4, 1); bytes-untouched registration at base + index*8.
    out.put("writeStablePtrOffAddr#",
        (cb, a, r) -> emitOffWrite(cb, a, r, "writeStablePtrOffAddr"));
    // writeWord8OffAddrAsStablePtr#: bytes-untouched registration at
    // base + byteOffset.
    out.put("writeWord8OffAddrAsStablePtr#",
        (cb, a, r) -> emitOffWrite(cb, a, r, "writeWord8OffAddrAsStablePtr"));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_FX;
  }
}
