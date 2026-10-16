// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code bytearray} family (SPEC-GEN S2b, R2): ByteArray# /
 * MutableByteArray# corpus ops against {@code ghcjvm.rts.ByteArrayOps}.
 * Emitters moved from {@code Primops}; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/bytearray.json}.
 */
public final class ByteArrayFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "bytearray";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_BA_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_CHARGE = ClassDesc.of("ghcjvm.rts.AllocationCharge");
  private static final MethodTypeDesc MT_FIBER_J_BA =
      MethodTypeDesc.of(CD_BA, CD_FIBER, CD_long);
  private static final MethodTypeDesc MT_FIBER_JJ_BA =
      MethodTypeDesc.of(CD_BA, CD_FIBER, CD_long, CD_long);
  private static final MethodTypeDesc MT_J_BA = MethodTypeDesc.of(CD_BA, CD_long);
  private static final MethodTypeDesc MT_JJ_BA = MethodTypeDesc.of(CD_BA, CD_long, CD_long);
  private static final MethodTypeDesc MT_O_J = MethodTypeDesc.of(CD_long, CD_Object);
  private static final MethodTypeDesc MT_O_BA = MethodTypeDesc.of(CD_BA, CD_Object);
  private static final MethodTypeDesc MT_OJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long);
  private static final MethodTypeDesc MT_OJ_BA = MethodTypeDesc.of(CD_BA, CD_Object, CD_long);
  private static final MethodTypeDesc MT_OJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long);
  private static final MethodTypeDesc MT_OJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long);
  private static final MethodTypeDesc MT_OJJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long, CD_long);
  private static final MethodTypeDesc MT_OJOJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_Object, CD_long, CD_long);
  private static final MethodTypeDesc MT_OJOJJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_Object, CD_long, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Guest logical allocation accounting, first slice (bytearray only):
    // the charged wrappers allocate first and debit exactly once after
    // success (16+roundUp8(payload) shape count). The running fiber
    // rides local slot 1 (AllocationCounterFamily precedent). Direct
    // ByteArrayOps calls elsewhere stay uncharged (non-guest paths).
    out.put("newByteArray#", (cb, a, r) -> {
      cb.aload(1);
      cb.lload(a[0]);

      cb.invokestatic(CD_CHARGE, "newByteArrayCharged", MT_FIBER_J_BA);
      cb.astore(r[0]);
    });
    out.put("newPinnedByteArray#", (cb, a, r) -> {
      cb.aload(1);
      cb.lload(a[0]);

      cb.invokestatic(CD_CHARGE, "newPinnedByteArrayCharged", MT_FIBER_J_BA);
      cb.astore(r[0]);
    });
    out.put("newAlignedPinnedByteArray#", (cb, a, r) -> {
      cb.aload(1);
      cb.lload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_CHARGE, "newAlignedPinnedByteArrayCharged", MT_FIBER_JJ_BA);
      cb.astore(r[0]);
    });
    out.put("isMutableByteArrayPinned#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "isPinned", MT_O_J);
      cb.lstore(r[0]);
    });
    out.put("isByteArrayPinned#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "isPinned", MT_O_J);
      cb.lstore(r[0]);
    });
    out.put("isByteArrayWeaklyPinned#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "isWeaklyPinned", MT_O_J);
      cb.lstore(r[0]);
    });
    out.put("isMutableByteArrayWeaklyPinned#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "isWeaklyPinned", MT_O_J);
      cb.lstore(r[0]);
    });
    out.put("shrinkMutableByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "shrink", MT_OJ_V);
    });
    out.put("resizeMutableByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "resize", MT_OJ_BA);
      cb.astore(r[0]);
    });
    out.put("unsafeFreezeByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "freeze", MT_O_BA);
      cb.astore(r[0]);
    });
    out.put("unsafeThawByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "thaw", MT_O_BA);
      cb.astore(r[0]);
    });
    out.put("sizeofByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "sizeof", MT_O_J);
      cb.lstore(r[0]);
    });
    out.put("sizeofMutableByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "sizeof", MT_O_J);
      cb.lstore(r[0]);
    });
    out.put("getSizeofMutableByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);

      cb.invokestatic(CD_BA_OPS, "sizeof", MT_O_J);
      cb.lstore(r[0]);
    });
    out.put("indexCharArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWideCharArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWideChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexIntArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWordArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexFloatArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexFloatBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexDoubleArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexDoubleBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexInt8Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt8", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord8", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexInt16Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord16Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexInt32Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord32Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexInt64Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord64Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsWideChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWideChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsInt#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsWord#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsFloat#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asFloatBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsDouble#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asDoubleBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsInt16#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsWord16#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsInt32#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsWord32#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsInt64#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("indexWord8ArrayAsWord64#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readCharArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWideCharArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWideChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readIntArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWordArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readFloatArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexFloatBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readDoubleArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexDoubleBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readInt8Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt8", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord8", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readInt16Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord16Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readInt32Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord32Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readInt64Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexInt64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord64Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "indexWord64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsWideChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWideChar", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsInt#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsWord#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsFloat#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asFloatBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsDouble#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asDoubleBits", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsInt16#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsWord16#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord16", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsInt32#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsWord32#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord32", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsInt64#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asInt64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("readWord8ArrayAsWord64#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "asWord64", MT_OJ_J);
      cb.lstore(r[0]);
    });
    out.put("writeCharArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeChar", MT_OJJ_V);
    });
    out.put("writeWideCharArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeWideChar", MT_OJJ_V);
    });
    out.put("writeIntArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeInt", MT_OJJ_V);
    });
    out.put("writeWordArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeWord", MT_OJJ_V);
    });
    out.put("writeFloatArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeFloatBits", MT_OJJ_V);
    });
    out.put("writeDoubleArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeDoubleBits", MT_OJJ_V);
    });
    out.put("writeInt8Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeInt8", MT_OJJ_V);
    });
    out.put("writeWord8Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeWord8", MT_OJJ_V);
    });
    out.put("writeInt16Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeInt16", MT_OJJ_V);
    });
    out.put("writeWord16Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeWord16", MT_OJJ_V);
    });
    out.put("writeInt32Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeInt32", MT_OJJ_V);
    });
    out.put("writeWord32Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeWord32", MT_OJJ_V);
    });
    out.put("writeInt64Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeInt64", MT_OJJ_V);
    });
    out.put("writeWord64Array#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeWord64", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsChar", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsWideChar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsWideChar", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsInt#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsInt", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsWord#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsWord", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsFloat#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsFloatBits", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsDouble#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsDoubleBits", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsInt16#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsInt16", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsWord16#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsWord16", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsInt32#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsInt32", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsWord32#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsWord32", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsInt64#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsInt64", MT_OJJ_V);
    });
    out.put("writeWord8ArrayAsWord64#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, "writeAsWord64", MT_OJJ_V);
    });
    out.put("compareByteArrays#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.lload(a[3]);
      cb.lload(a[4]);

      cb.invokestatic(CD_BA_OPS, "compare", MT_OJOJJ_J);
      cb.lstore(r[0]);
    });
    out.put("copyByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.lload(a[3]);
      cb.lload(a[4]);

      cb.invokestatic(CD_BA_OPS, "copy", MT_OJOJJ_V);
    });
    out.put("copyMutableByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.lload(a[3]);
      cb.lload(a[4]);

      cb.invokestatic(CD_BA_OPS, "copy", MT_OJOJJ_V);
    });
    out.put("copyMutableByteArrayNonOverlapping#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.lload(a[3]);
      cb.lload(a[4]);

      cb.invokestatic(CD_BA_OPS, "copy", MT_OJOJJ_V);
    });
    out.put("setByteArray#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.lload(a[3]);

      cb.invokestatic(CD_BA_OPS, "set", MT_OJJJ_V);
    });
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }
}
