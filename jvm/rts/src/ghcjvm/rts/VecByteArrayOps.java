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
    // B3 zero-alloc slice: lanes assemble straight into the result array and
    // canonicalize in place (one pass, no second copy); the array is handed
    // to the carrier without copying since every lane is already canonical.
    long[] lanes = new long[kind.lanes];
    int laneBytes = kind.elemBits / 8;
    for (int lane = 0; lane < lanes.length; lane++) {
      long value = 0;
      int start = lane * laneBytes;
      for (int b = 0; b < laneBytes; b++) {
        value |= (raw[start + b] & 0xffL) << (b * 8);
      }
      lanes[lane] = VecCarrier.canonical(kind, value);
    }
    return VecCarrier.wrap(kind, lanes);
  }

  private static void write(
      Object array, long index, VecCarrier value, VecCarrier.Kind kind,
      boolean scalarIndexed) {
    ByteArray bytes = asByteArray(array);
    int width = vectorBytes(kind);
    if (value == null || value.kind() != kind) {
      throw kindMismatchFail(kind);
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
      throw nullKindFail();
    }
    return kind.lanes * (kind.elemBits / 8);
  }

  /** Cold null-kind refusal (never on a hot transfer). */
  private static IllegalArgumentException nullKindFail() {
    return new IllegalArgumentException("null vector kind");
  }

  /** Cold carrier-kind refusal (never on a hot transfer). */
  private static IllegalArgumentException kindMismatchFail(VecCarrier.Kind kind) {
    return new IllegalArgumentException("vector carrier kind does not match " + kind);
  }

  private static int offset(long index, int scale) {
    final long byteOffset;
    try {
      byteOffset = Math.multiplyExact(index, (long) scale);
    } catch (ArithmeticException overflow) {
      throw overflowFail(index, scale);
    }
    if (byteOffset < 0) {
      throw negativeFail(byteOffset);
    }
    try {
      return Math.toIntExact(byteOffset);
    } catch (ArithmeticException tooLarge) {
      throw tooLargeFail(byteOffset);
    }
  }

  /** Cold scale-overflow refusal (never on a hot transfer). */
  private static IndexOutOfBoundsException overflowFail(long index, int scale) {
    return new IndexOutOfBoundsException("index*width overflow: " + index + "*" + scale);
  }

  /** Cold negative-offset refusal (never on a hot transfer). */
  private static IndexOutOfBoundsException negativeFail(long byteOffset) {
    return new IndexOutOfBoundsException("size " + byteOffset);
  }

  /** Cold over-wide refusal (never on a hot transfer). */
  private static ArithmeticException tooLargeFail(long byteOffset) {
    return new ArithmeticException("size " + byteOffset);
  }

  private static ByteArray asByteArray(Object array) {
    if (!(array instanceof ByteArray bytes)) {
      throw notByteArrayFail(array);
    }
    return bytes;
  }

  /** Cold non-ByteArray refusal (never on a hot transfer). */
  private static IllegalArgumentException notByteArrayFail(Object array) {
    return new IllegalArgumentException("not a ByteArray: " + array);
  }
}
