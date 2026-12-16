// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Immutable runtime-private SIMD carrier (Goal 0024 F-VEC seam).
 *
 * <p>One carrier holds one vector value of exactly one of GHC's 30 vector
 * shapes (pinned {@code ALL_VECTOR_TYPES}:
 * {@code primops/vendor/primops.txt.pp}). Lanes live in a single private
 * {@code long[]} in canonical raw form and the class never converts through
 * Java {@code float}/{@code double}, so NaN payloads, signed zeros, and
 * every bit pattern survive structural operations bit-exact:
 *
 * <ul>
 *   <li>Signed 8/16/32-bit lanes: sign-extended to {@code long}.</li>
 *   <li>Unsigned 8/16/32-bit lanes: zero-extended to {@code long}.</li>
 *   <li>64-bit int/word lanes: all 64 bits preserved.</li>
 *   <li>Float lanes: raw binary32 bits, zero-extended.</li>
 *   <li>Double lanes: raw binary64 bits.</li>
 * </ul>
 *
 * <p>Factories copy caller arrays; no mutable array escapes ({@link #lanes()}
 * copies); insert/arithmetic create fresh carriers. Helpers are synchronous
 * and bounded by N &le; 64 with no RTS safe points. The carrier holds no
 * Haskell object pointers and is a numeric leaf; generated code sees one
 * {@code Object} reference in the existing ref lane (VEC kind maps to
 * {@code REP_REF} physically while Specs/manifests retain exact
 * {@code vec:N:E} strings).
 */
public final class VecCarrier {
  /**
   * GHC's 30 vector shapes. Enum names use bit-explicit elements
   * ({@code I8} = pinned {@code Int8}, {@code F32} = pinned {@code Float},
   * {@code F64} = pinned {@code Double}); concrete primop names keep the
   * pinned spelling ({@code broadcastFloatX4#}).
   */
  public enum Kind {
    I8x16(16, 8, true, false),
    I8x32(32, 8, true, false),
    I8x64(64, 8, true, false),
    I16x8(8, 16, true, false),
    I16x16(16, 16, true, false),
    I16x32(32, 16, true, false),
    I32x4(4, 32, true, false),
    I32x8(8, 32, true, false),
    I32x16(16, 32, true, false),
    I64x2(2, 64, true, false),
    I64x4(4, 64, true, false),
    I64x8(8, 64, true, false),
    W8x16(16, 8, false, false),
    W8x32(32, 8, false, false),
    W8x64(64, 8, false, false),
    W16x8(8, 16, false, false),
    W16x16(16, 16, false, false),
    W16x32(32, 16, false, false),
    W32x4(4, 32, false, false),
    W32x8(8, 32, false, false),
    W32x16(16, 32, false, false),
    W64x2(2, 64, false, false),
    W64x4(4, 64, false, false),
    W64x8(8, 64, false, false),
    F32x4(4, 32, false, true),
    F32x8(8, 32, false, true),
    F32x16(16, 32, false, true),
    F64x2(2, 64, false, true),
    F64x4(4, 64, false, true),
    F64x8(8, 64, false, true);

    /** Lane count N (2..64). */
    public final int lanes;
    /** Element width in bits (8/16/32/64). */
    public final int elemBits;
    /** True for signed int lanes (canonical form sign-extends). */
    public final boolean signed;
    /** True for Float/Double lanes (raw-bits canonical form). */
    public final boolean isFloat;

    Kind(int lanes, int elemBits, boolean signed, boolean isFloat) {
      this.lanes = lanes;
      this.elemBits = elemBits;
      this.signed = signed;
      this.isFloat = isFloat;
    }
  }

  private final Kind kind;
  private final long[] lanes;

  private VecCarrier(Kind kind, long[] lanes) {
    this.kind = kind;
    this.lanes = lanes;
  }

  /**
   * Wraps a freshly built canonical lane array without copying (B3
   * inline-budget/zero-alloc slice): the caller hands over ownership of
   * {@code lanes} (never retained or mutated afterwards) and every lane is
   * already in this kind's canonical form. Length is validated; the failure
   * renders out of line so hot producers carry no diagnostic formatting.
   */
  static VecCarrier wrap(Kind kind, long[] lanes) {
    if (kind == null || lanes == null || lanes.length != kind.lanes) {
      return wrapFail(kind, lanes);
    }
    return new VecCarrier(kind, lanes);
  }

  /** Cold length-kind refusal for {@link #wrap} (never on a hot path). */
  private static VecCarrier wrapFail(Kind kind, long[] lanes) {
    throw new IllegalArgumentException(
        "VecCarrier.wrap needs "
            + (kind == null ? "?" : Integer.toString(kind.lanes))
            + " lanes, got "
            + (lanes == null ? "null" : Integer.toString(lanes.length)));
  }

  /** Cold null-kind refusal for {@link #canonical} (never on a hot path). */
  private static IllegalArgumentException canonicalFail() {
    return new IllegalArgumentException("VecCarrier.canonical needs a kind");
  }

  /** Cold refusal for {@link #of} (never on a hot path). */
  private static IllegalArgumentException ofFail(Kind kind) {
    throw new IllegalArgumentException(
        "VecCarrier.of needs " + (kind == null ? "?" : Integer.toString(kind.lanes)) + " lanes");
  }

  /** Cold refusal for {@link #broadcast} (never on a hot path). */
  private static IllegalArgumentException broadcastFail() {
    throw new IllegalArgumentException("VecCarrier.broadcast needs a kind");
  }

  /** Cold refusal for lane-index faults (never on a hot path). */
  private static IndexOutOfBoundsException laneFail(int index, int count) {
    throw new IndexOutOfBoundsException("VecCarrier lane " + index + " of " + count);
  }

  /**
   * Canonicalizes {@code raw} into this kind's lane form: integer lanes
   * truncate to {@code elemBits} then sign/zero-extend (64-bit lanes pass
   * through); float lanes keep raw binary32 zero-extended; double lanes
   * keep raw binary64. All arithmetic is exact; no float/double conversion.
   */
  public static long canonical(Kind kind, long raw) {
    if (kind == null) {
      throw canonicalFail();
    }
    if (kind.isFloat) {
      if (kind.elemBits == 32) {
        return raw & 0xFFFF_FFFFL;
      }
      return raw;
    }
    return switch (kind.elemBits) {
      case 8 -> kind.signed ? (long) (byte) raw : raw & 0xFFL;
      case 16 -> kind.signed ? (long) (short) raw : raw & 0xFFFFL;
      case 32 -> kind.signed ? (long) (int) raw : raw & 0xFFFF_FFFFL;
      default -> raw;
    };
  }

  /** Fresh carrier; {@code raw} is copied lane-by-lane through {@link #canonical}. */
  public static VecCarrier of(Kind kind, long[] raw) {
    if (kind == null || raw == null || raw.length != kind.lanes) {
      throw ofFail(kind);
    }
    long[] lanes = new long[kind.lanes];
    for (int i = 0; i < lanes.length; i++) {
      lanes[i] = canonical(kind, raw[i]);
    }
    return new VecCarrier(kind, lanes);
  }

  /** Broadcasts one canonical scalar to every lane. */
  public static VecCarrier broadcast(Kind kind, long scalar) {
    if (kind == null) {
      throw broadcastFail();
    }
    long[] lanes = new long[kind.lanes];
    Arrays.fill(lanes, canonical(kind, scalar));
    return new VecCarrier(kind, lanes);
  }

  /** Fresh carrier with lane {@code index} replaced (bounds-checked). */
  public VecCarrier withLane(int index, long scalar) {
    if (index < 0 || index >= kind.lanes) {
      throw laneFail(index, kind.lanes);
    }
    long[] next = lanes.clone();
    next[index] = canonical(kind, scalar);
    return new VecCarrier(kind, next);
  }

  /** Exact kind metadata. */
  public Kind kind() {
    return kind;
  }

  /** Lane count N. */
  public int laneCount() {
    return kind.lanes;
  }

  /** Canonical lane value (bounds-checked). */
  public long lane(int index) {
    if (index < 0 || index >= kind.lanes) {
      throw laneFail(index, kind.lanes);
    }
    return lanes[index];
  }

  /** Defensive copy of the canonical lanes. */
  public long[] lanes() {
    return lanes.clone();
  }

  @Override
  public boolean equals(Object other) {
    if (!(other instanceof VecCarrier that)) {
      return false;
    }
    return kind == that.kind && Arrays.equals(lanes, that.lanes);
  }

  @Override
  public int hashCode() {
    return 31 * kind.hashCode() + Arrays.hashCode(lanes);
  }
}
