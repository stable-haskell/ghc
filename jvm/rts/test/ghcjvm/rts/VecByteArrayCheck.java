// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.Map;

/** Focused checks for raw SIMD ByteArray transfers across all carrier kinds. */
public final class VecByteArrayCheck {
  private VecByteArrayCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(
      String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static int width(VecCarrier.Kind kind) {
    return kind.lanes * (kind.elemBits / 8);
  }

  private static long raw(VecCarrier.Kind kind, int lane, int seed) {
    long v = 0x9e3779b97f4a7c15L * (seed + 1L) + 0xd1b54a32d192ed03L * (lane + 3L);
    if (lane >= 4) {
      return v;
    }
    if (kind.isFloat && kind.elemBits == 32) {
      return switch (lane % 4) {
        case 0 -> 0x7f800001L | (seed & 0x003ffffeL); // NaN payload, including signaling forms.
        case 1 -> 0x80000000L;
        case 2 -> 0x00000000L;
        default -> 0x7f800000L;
      };
    }
    if (kind.isFloat) {
      return switch (lane % 4) {
        case 0 -> 0x7ff0000000000001L | (seed & 0x0007fffffffffffEL);
        case 1 -> 0x8000000000000000L;
        case 2 -> 0L;
        default -> 0x7ff0000000000000L;
      };
    }
    return switch (lane % 4) {
      case 0 -> 0L;
      case 1 -> -1L;
      case 2 -> 1L << (kind.elemBits - 1);
      default -> kind.elemBits == 64 ? Long.MAX_VALUE : (1L << (kind.elemBits - 1)) - 1;
    };
  }

  private static long[] lanes(VecCarrier.Kind kind, int seed) {
    long[] out = new long[kind.lanes];
    for (int i = 0; i < out.length; i++) {
      out[i] = VecCarrier.canonical(kind, raw(kind, i, seed));
    }
    return out;
  }

  private static byte[] encode(VecCarrier.Kind kind, long[] values) {
    int laneBytes = kind.elemBits / 8;
    byte[] out = new byte[width(kind)];
    for (int lane = 0; lane < kind.lanes; lane++) {
      long v = values[lane];
      for (int b = 0; b < laneBytes; b++) {
        out[lane * laneBytes + b] = (byte) (v >>> (b * 8));
      }
    }
    return out;
  }

  private static long[] decode(VecCarrier.Kind kind, byte[] bytes) {
    int laneBytes = kind.elemBits / 8;
    long[] out = new long[kind.lanes];
    for (int lane = 0; lane < kind.lanes; lane++) {
      long v = 0;
      for (int b = 0; b < laneBytes; b++) {
        v |= (bytes[lane * laneBytes + b] & 0xffL) << (b * 8);
      }
      out[lane] = VecCarrier.canonical(kind, v);
    }
    return out;
  }

  private static void putBytes(ByteArray array, int offset, byte[] bytes) {
    for (int i = 0; i < bytes.length; i++) {
      array.writeInt8(offset + i, bytes[i]);
    }
  }

  private static byte[] getBytes(ByteArray array, int offset, int length) {
    byte[] out = new byte[length];
    for (int i = 0; i < length; i++) {
      out[i] = array.readInt8(offset + i);
    }
    return out;
  }

  private static void checkCarrier(
      String name, VecCarrier got, VecCarrier.Kind kind, long[] expected) {
    check(name + " kind", got.kind() == kind);
    check(name + " lanes", Arrays.equals(got.lanes(), expected));
  }

  private static void everyKind() {
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      int bytes = width(kind);
      int laneBytes = kind.elemBits / 8;
      long[] expected = lanes(kind, kind.ordinal() + 1);
      byte[] encoded = encode(kind, expected);
      for (boolean pinned : new boolean[] {false, true}) {
        String name = kind + (pinned ? " pinned" : " heap");
        ByteArray source = new ByteArray(bytes * 2 + laneBytes, pinned);
        ByteArray destination = new ByteArray(bytes * 2 + laneBytes, pinned);
        if (pinned) {
          source.pin();
          destination.pin();
        }
        ByteArray exactEnd = new ByteArray(bytes, pinned);
        if (pinned) {
          exactEnd.pin();
        }
        VecByteArrayOps.writeArray(exactEnd, 0, VecCarrier.of(kind, expected), kind);
        check(name + " full-span exact end",
            Arrays.equals(exactEnd.snapshotBytes(0, bytes), encoded));
        ByteArray shortSpan = new ByteArray(bytes + 1, pinned);
        shortSpan.shrink(bytes - 1);
        if (pinned) {
          shortSpan.pin();
        }
        byte[] shortBefore = shortSpan.snapshotBytes(0, bytes - 1);
        expect(name + " one-byte-short span", IndexOutOfBoundsException.class,
            () -> VecByteArrayOps.writeArray(shortSpan, 0, VecCarrier.of(kind, expected), kind));
        check(name + " short-span write unchanged",
            Arrays.equals(shortSpan.snapshotBytes(0, bytes - 1), shortBefore));
        byte[] seed = new byte[source.length()];
        for (int i = 0; i < seed.length; i++) {
          seed[i] = (byte) (i * 73 + kind.ordinal() * 19 + 0x35);
        }
        putBytes(source, 0, seed);
        putBytes(destination, 0, seed);

        int ordinaryOffset = bytes;
        putBytes(source, ordinaryOffset, encoded);
        long[] ordinaryExpected = decode(kind,
            Arrays.copyOfRange(seedWith(seed, ordinaryOffset, encoded), ordinaryOffset,
                ordinaryOffset + bytes));
        checkCarrier(name + " index ordinary", VecByteArrayOps.indexArray(source, 1, kind),
            kind, ordinaryExpected);
        checkCarrier(name + " read ordinary", VecByteArrayOps.readArray(source, 1, kind),
            kind, ordinaryExpected);
        VecByteArrayOps.writeArray(destination, 1, VecCarrier.of(kind, expected), kind);
        check(name + " ordinary write bytes",
            Arrays.equals(getBytes(destination, ordinaryOffset, bytes), encoded));
        checkCarrier(name + " ordinary write readback",
            VecByteArrayOps.readArray(destination, 1, kind), kind, expected);

        int asOffset = laneBytes;
        ByteArray asExactEnd = new ByteArray(bytes + laneBytes, pinned);
        if (pinned) {
          asExactEnd.pin();
        }
        VecByteArrayOps.writeArrayAs(asExactEnd, 1, VecCarrier.of(kind, expected), kind);
        check(name + " as full-span exact end",
            Arrays.equals(asExactEnd.snapshotBytes(asOffset, bytes), encoded));
        ByteArray asShortSpan = new ByteArray(bytes + laneBytes, pinned);
        asShortSpan.shrink(bytes + laneBytes - 1);
        if (pinned) {
          asShortSpan.pin();
        }
        byte[] asShortBefore = asShortSpan.snapshotBytes(0, asShortSpan.length());
        expect(name + " as one-byte-short span", IndexOutOfBoundsException.class,
            () -> VecByteArrayOps.writeArrayAs(
                asShortSpan, 1, VecCarrier.of(kind, expected), kind));
        check(name + " as short-span write unchanged",
            Arrays.equals(asShortSpan.snapshotBytes(0, asShortSpan.length()), asShortBefore));
        byte[] asSource = seed.clone();
        System.arraycopy(encoded, 0, asSource, asOffset, bytes);
        putBytes(source, 0, asSource);
        long[] asExpected = decode(kind,
            Arrays.copyOfRange(asSource, asOffset, asOffset + bytes));
        checkCarrier(name + " index as", VecByteArrayOps.indexArrayAs(source, 1, kind),
            kind, asExpected);
        checkCarrier(name + " read as", VecByteArrayOps.readArrayAs(source, 1, kind),
            kind, asExpected);
        VecByteArrayOps.writeArrayAs(destination, 1, VecCarrier.of(kind, expected), kind);
        check(name + " as write bytes",
            Arrays.equals(getBytes(destination, asOffset, bytes), encoded));
        checkCarrier(name + " as write readback",
            VecByteArrayOps.readArrayAs(destination, 1, kind), kind, expected);

        byte[] expectedDestination = destination.snapshotBytes(0, destination.length());
        ByteArray alias = destination.freeze().thaw();
        check(name + " freeze/thaw destination bytes",
            Arrays.equals(destination.snapshotBytes(0, destination.length()),
                expectedDestination));
        check(name + " freeze/thaw alias bytes",
            Arrays.equals(alias.snapshotBytes(0, alias.length()), expectedDestination));
        if (pinned) {
          destination.unpin();
          check(name + " migration destination bytes",
              Arrays.equals(destination.snapshotBytes(0, destination.length()),
                  expectedDestination));
          check(name + " migration alias bytes",
              Arrays.equals(alias.snapshotBytes(0, alias.length()), expectedDestination));
        }
      }
    }
  }

  private static byte[] seedWith(byte[] seed, int offset, byte[] value) {
    byte[] result = seed.clone();
    System.arraycopy(value, 0, result, offset, value.length);
    return result;
  }

  private static void refusals() {
    VecCarrier.Kind kind = VecCarrier.Kind.I32x4;
    VecCarrier value = VecCarrier.of(kind, new long[] {1, 2, 3, 4});
    ByteArray array = new ByteArray(96);
    byte[] before = new byte[96];
    for (int i = 0; i < before.length; i++) {
      before[i] = (byte) (i * 41 + 7);
    }
    putBytes(array, 0, before);
    expect("wrong kind rejected", IllegalArgumentException.class,
        () -> VecByteArrayOps.writeArray(array, 0, value, VecCarrier.Kind.W32x4));
    expect("null carrier rejected", IllegalArgumentException.class,
        () -> VecByteArrayOps.writeArray(array, 0, null, kind));
    expect("null kind rejected", IllegalArgumentException.class,
        () -> VecByteArrayOps.writeArray(array, 0, value, null));
    check("kind failures before mutation", Arrays.equals(array.snapshotBytes(0, 96), before));
    expect("wrong array rejected", IllegalArgumentException.class,
        () -> VecByteArrayOps.readArray(new Object(), 0, kind));
    expect("negative index rejected", IndexOutOfBoundsException.class,
        () -> VecByteArrayOps.writeArray(array, -1, value, kind));
    expect("multiply overflow rejected", IndexOutOfBoundsException.class,
        () -> VecByteArrayOps.writeArray(array, Long.MAX_VALUE, value, kind));
    expect("int offset overflow rejected", ArithmeticException.class,
        () -> VecByteArrayOps.readArray(array, Long.MAX_VALUE / 16, kind));
    expect("full span overrun rejected", IndexOutOfBoundsException.class,
        () -> VecByteArrayOps.writeArray(array, 6, value, kind));
    check("geometry failures before mutation", Arrays.equals(array.snapshotBytes(0, 96), before));

    ByteArray spare = new ByteArray(64);
    spare.shrink(16);
    VecCarrier.Kind wide = VecCarrier.Kind.I8x32;
    VecCarrier wideValue = VecCarrier.broadcast(wide, 0x55);
    expect("logical length not capacity", IndexOutOfBoundsException.class,
        () -> VecByteArrayOps.writeArray(spare, 0, wideValue, wide));
    expect("logical span beyond capacity rejected", IndexOutOfBoundsException.class,
        () -> VecByteArrayOps.readArray(spare, 0, wide));
    check("logical failure unchanged", spare.length() == 16);

    ByteArray mutable = new ByteArray(32);
    byte[] original = new byte[32];
    Arrays.fill(original, (byte) 0x6c);
    putBytes(mutable, 0, original);
    ByteArray frozen = mutable.freeze();
    checkCarrier("frozen source read", VecByteArrayOps.indexArray(
        frozen, 0, VecCarrier.Kind.I8x16), VecCarrier.Kind.I8x16,
        decode(VecCarrier.Kind.I8x16, Arrays.copyOf(original, 16)));
    expect("frozen destination rejected", IllegalStateException.class,
        () -> VecByteArrayOps.writeArray(frozen, 0, VecCarrier.broadcast(
            VecCarrier.Kind.I8x16, 9), VecCarrier.Kind.I8x16));
    check("frozen failure unchanged", Arrays.equals(mutable.snapshotBytes(0, 32), original));

    liftedSpanRefusal();
  }

  private static void floatingPatternSweep() {
    long[] f32 = {
      0x00000000L, 0x80000000L,
      0x7f800000L, 0xff800000L,
      0x7fc12345L, 0xffc54321L,
      0x7f812345L, 0xff812345L,
      0x7fc54321L, 0xffc12345L
    };
    long[] f64 = {
      0x0000000000000000L, 0x8000000000000000L,
      0x7ff0000000000000L, 0xfff0000000000000L,
      0x7ff8123456789abcL, 0xfff8fedcba987654L,
      0x7ff0123456789abcL, 0xfff0123456789abcL,
      0x7ff8fedcba987654L, 0xfff8123456789abcL
    };
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      if (!kind.isFloat) {
        continue;
      }
      long[] patterns = kind.elemBits == 32 ? f32 : f64;
      int rounds = (patterns.length + kind.lanes - 1) / kind.lanes;
      for (int round = 0; round < rounds; round++) {
        long[] raw = new long[kind.lanes];
        for (int lane = 0; lane < raw.length; lane++) {
          raw[lane] = patterns[(round * kind.lanes + lane) % patterns.length];
        }
        ByteArray array = new ByteArray(width(kind));
        VecCarrier value = VecCarrier.of(kind, raw);
        VecByteArrayOps.writeArray(array, 0, value, kind);
        byte[] expectedBytes = encode(kind, raw);
        check(kind + " floating raw bytes round " + round,
            Arrays.equals(array.snapshotBytes(0, width(kind)), expectedBytes));
        checkCarrier(kind + " floating raw result round " + round,
            VecByteArrayOps.readArray(array, 0, kind), kind,
            decode(kind, expectedBytes));
      }
    }
  }

  private static void liftedSpanRefusal() {
    ByteArray array = new ByteArray(64, true);
    array.pin();
    byte[] original = new byte[64];
    for (int i = 0; i < original.length; i++) {
      original[i] = (byte) (i * 23 + 5);
    }
    putBytes(array, 0, original);
    NativeSegment owner = (NativeSegment) array.mutableContents().owner;
    StableTable.StablePtr pointer = StableTable.RUNTIME.mkPtr(new Object());
    try {
      owner.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(8L, new NativeSegment.StablePtrCell(pointer))));
      VecCarrier.Kind kind = VecCarrier.Kind.I8x16;
      VecCarrier update = VecCarrier.broadcast(kind, 0xa5);
      expect("late lifted intersection refuses", IllegalStateException.class,
          () -> VecByteArrayOps.writeArray(array, 0, update, kind));
      check("late lifted refusal preserves whole array",
          Arrays.equals(array.snapshotBytes(0, 64), original));
      VecByteArrayOps.writeArray(array, 2, update, kind);
      check("disjoint vector write succeeds",
          Arrays.equals(array.snapshotBytes(32, 16), encode(kind, update.lanes())));
      check("disjoint write preserves lifted cell bytes",
          Arrays.equals(array.snapshotBytes(8, 8), Arrays.copyOfRange(original, 8, 16)));
    } finally {
      StableTable.RUNTIME.free(pointer.id);
    }
  }

  public static void main(String[] args) {
    everyKind();
    refusals();
    floatingPatternSweep();
    System.out.println("vec-bytearray-checks " + checks);
  }
}
