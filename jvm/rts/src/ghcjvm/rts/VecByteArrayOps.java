// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Raw little-endian transfers between ByteArray memory and SIMD carriers. */
public final class VecByteArrayOps {
  private VecByteArrayOps() {}

  public static VecCarrier indexArray(Object array, long index, VecCarrier.Kind kind) {
    return read(array, index, kind, false);
  }

  public static VecCarrier readArray(Object array, long index, VecCarrier.Kind kind) {
    return read(array, index, kind, false);
  }

  public static VecCarrier indexArrayAs(Object array, long index, VecCarrier.Kind kind) {
    return read(array, index, kind, true);
  }

  public static VecCarrier readArrayAs(Object array, long index, VecCarrier.Kind kind) {
    return read(array, index, kind, true);
  }

  public static void writeArray(
      Object array, long index, VecCarrier value, VecCarrier.Kind kind) {
    write(array, index, value, kind, false);
  }

  public static void writeArrayAs(
      Object array, long index, VecCarrier value, VecCarrier.Kind kind) {
    write(array, index, value, kind, true);
  }

  private static VecCarrier read(
      Object array, long index, VecCarrier.Kind kind, boolean scalarIndexed) {
    ByteArray bytes = asByteArray(array);
    int width = vectorBytes(kind);
    int offset = offset(index, scalarIndexed ? kind.elemBits / 8 : width);
    byte[] raw = bytes.snapshotBytes(offset, width);
    long[] lanes = new long[kind.lanes];
    int laneBytes = kind.elemBits / 8;
    for (int lane = 0; lane < lanes.length; lane++) {
      long value = 0;
      int start = lane * laneBytes;
      for (int b = 0; b < laneBytes; b++) {
        value |= (raw[start + b] & 0xffL) << (b * 8);
      }
      lanes[lane] = value;
    }
    return VecCarrier.of(kind, lanes);
  }

  private static void write(
      Object array, long index, VecCarrier value, VecCarrier.Kind kind,
      boolean scalarIndexed) {
    ByteArray bytes = asByteArray(array);
    int width = vectorBytes(kind);
    if (value == null || value.kind() != kind) {
      throw new IllegalArgumentException("vector carrier kind does not match " + kind);
    }
    int offset = offset(index, scalarIndexed ? kind.elemBits / 8 : width);
    int laneBytes = kind.elemBits / 8;
    byte[] encoded = new byte[width];
    for (int lane = 0; lane < kind.lanes; lane++) {
      long bits = value.lane(lane);
      int start = lane * laneBytes;
      for (int b = 0; b < laneBytes; b++) {
        encoded[start + b] = (byte) (bits >>> (b * 8));
      }
    }
    bytes.writeBytes(offset, encoded);
  }

  private static int vectorBytes(VecCarrier.Kind kind) {
    if (kind == null) {
      throw new IllegalArgumentException("null vector kind");
    }
    return kind.lanes * (kind.elemBits / 8);
  }

  private static int offset(long index, int scale) {
    final long byteOffset;
    try {
      byteOffset = Math.multiplyExact(index, (long) scale);
    } catch (ArithmeticException overflow) {
      throw new IndexOutOfBoundsException("index*width overflow: " + index + "*" + scale);
    }
    if (byteOffset < 0) {
      throw new IndexOutOfBoundsException("size " + byteOffset);
    }
    try {
      return Math.toIntExact(byteOffset);
    } catch (ArithmeticException tooLarge) {
      throw new ArithmeticException("size " + byteOffset);
    }
  }

  private static ByteArray asByteArray(Object array) {
    if (!(array instanceof ByteArray bytes)) {
      throw new IllegalArgumentException("not a ByteArray: " + array);
    }
    return bytes;
  }
}
