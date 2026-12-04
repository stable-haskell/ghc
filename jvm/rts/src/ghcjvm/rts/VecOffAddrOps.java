// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Raw little-endian transfers between native {@link Addr} memory and SIMD
 * carriers for the six generic OffAddr vector templates ({@code
 * indexOffAddr#}, {@code readOffAddr#}, {@code writeOffAddr#},
 * {@code indexOffAddrAs#}, {@code readOffAddrAs#}, {@code writeOffAddrAs#};
 * table rows 734-736 and 740-742).
 *
 * <p>Structure mirrors {@link VecByteArrayOps} exactly: ordinary indices
 * scale by the full vector width in bytes, {@code As} indices scale by the
 * matching scalar element width, and the concrete {@link VecCarrier.Kind}
 * is a caller-supplied parameter (the {@code VecByteArrayFamily} precedent:
 * the future emitter resolves the kind from the concrete use site, so a
 * mismatched carrier cannot mutate bytes). Lanes transfer in the frozen
 * little-endian order through {@link VecCarrier#canonical}, never through
 * Java {@code float}/{@code double}, so NaN payloads, signed zeros, and
 * every bit pattern survive bit-exact.
 *
 * <p>Address discipline is inherited, not reimplemented: index scaling is
 * overflow-checked ({@code index*width overflow}), then every transfer
 * delegates to {@link Addr#readNativeBytes(long, int)} / {@link
 * Addr#writeNativeBytes(long, byte[])} (MEM-NATIVE-SPAN-001), which supply
 * NATIVE-only profiles, checked token addition, full-span validation
 * before any copy, read-only write guards, and lifted-cell intersect
 * guards. Negative indices are therefore legal exactly when the full
 * vector span lies inside the same owner (the frozen native precedent,
 * unlike the ByteArray int-offset helper which rejects negatives). Pure
 * {@code index*} entry points issue the same load as the stateful {@code
 * read*} (F-P1; effect difference is sequencing-only).
 *
 * <p>This class adds no cell kinds, no table storage, and no ordering
 * change. The three generic ByteArray {@code As} templates ({@code
 * indexArrayAs#}, {@code readArrayAs#}, {@code writeArrayAs#}) are already
 * served by {@link VecByteArrayOps#indexArrayAs} / {@link
 * VecByteArrayOps#readArrayAs} / {@link VecByteArrayOps#writeArrayAs} and
 * are deliberately not duplicated here. Mapping the bare generic external
 * names to a concrete kind is coordinator-owned integration (Spec /
 * registration); these helpers are the memory legs those emitters call.
 */
public final class VecOffAddrOps {
  private VecOffAddrOps() {}

  public static VecCarrier indexOffAddr(Addr base, long index, VecCarrier.Kind kind) {
    return read(base, index, kind, false, "indexOffAddr#");
  }

  public static VecCarrier readOffAddr(Addr base, long index, VecCarrier.Kind kind) {
    return read(base, index, kind, false, "readOffAddr#");
  }

  public static VecCarrier indexOffAddrAs(Addr base, long index, VecCarrier.Kind kind) {
    return read(base, index, kind, true, "indexOffAddrAs#");
  }

  public static VecCarrier readOffAddrAs(Addr base, long index, VecCarrier.Kind kind) {
    return read(base, index, kind, true, "readOffAddrAs#");
  }

  public static void writeOffAddr(
      Addr base, long index, VecCarrier value, VecCarrier.Kind kind) {
    write(base, index, value, kind, false, "writeOffAddr#");
  }

  public static void writeOffAddrAs(
      Addr base, long index, VecCarrier value, VecCarrier.Kind kind) {
    write(base, index, value, kind, true, "writeOffAddrAs#");
  }

  private static VecCarrier read(
      Addr base, long index, VecCarrier.Kind kind, boolean scalarIndexed, String op) {
    requireBase(base, op);
    int width = vectorBytes(kind);
    long byteOffset = scaledOffset(index, scalarIndexed ? kind.elemBits / 8 : width);
    byte[] raw = base.readNativeBytes(byteOffset, width);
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
      Addr base, long index, VecCarrier value, VecCarrier.Kind kind,
      boolean scalarIndexed, String op) {
    requireBase(base, op);
    int width = vectorBytes(kind);
    if (value == null || value.kind() != kind) {
      // B3: concat-free cold formatting inline (the retained VecOffAddrCheck
      // pins eleven declared methods, so no *Fail outline here; String.concat
      // emits no invokedynamic and the message is byte-identical).
      throw new IllegalArgumentException(
          "vector carrier kind does not match ".concat(String.valueOf(kind)));
    }
    long byteOffset = scaledOffset(index, scalarIndexed ? kind.elemBits / 8 : width);
    int laneBytes = kind.elemBits / 8;
    byte[] encoded = new byte[width];
    for (int lane = 0; lane < kind.lanes; lane++) {
      long bits = value.lane(lane);
      int start = lane * laneBytes;
      for (int b = 0; b < laneBytes; b++) {
        encoded[start + b] = (byte) (bits >>> (b * 8));
      }
    }
    base.writeNativeBytes(byteOffset, encoded);
  }

  private static int vectorBytes(VecCarrier.Kind kind) {
    if (kind == null) {
      throw new IllegalArgumentException("null vector kind");
    }
    return kind.lanes * (kind.elemBits / 8);
  }

  private static long scaledOffset(long index, int scale) {
    try {
      return Math.multiplyExact(index, (long) scale);
    } catch (ArithmeticException overflow) {
      // B3: concat-free cold formatting inline (eleven-method pin, see above).
      throw new IndexOutOfBoundsException("index*width overflow: ".concat(Long.toString(index))
          .concat("*")
          .concat(Integer.toString(scale)));
    }
  }

  private static void requireBase(Addr base, String op) {
    if (base == null) {
      // B3: concat-free cold formatting inline (eleven-method pin, see above).
      throw new IllegalStateException(
          "REFUSED: ".concat(String.valueOf(op)).concat(" with null base Addr"));
    }
  }
}
