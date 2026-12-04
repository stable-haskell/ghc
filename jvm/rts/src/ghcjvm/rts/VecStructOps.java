// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import ghcjvm.rts.VecCarrier.Kind;

/**
 * Static pure helpers behind the SIMD struct emitters (Goal 0024 SIMD-S1
 * STRUCT slice). Every entry point is a pure function of its arguments:
 * inputs are never mutated and every result is a freshly built {@link
 * VecCarrier} (or a lane value).
 *
 * <p>All lanes travel as canonical raw {@code long}s in Main's frozen
 * carrier form (see {@link VecCarrier}): signed 8/16/32-bit lanes are
 * sign-extended, unsigned lanes zero-extended, 64-bit lanes pass through,
 * Float lanes are raw binary32 bits zero-extended, Double lanes raw
 * binary64 bits. No {@code float}/{@code double} conversion or arithmetic
 * occurs here: NaN payloads, signaling NaNs, and signed zeros survive
 * every structural operation bit-exact.
 *
 * <p>Every consuming entry point takes the emitter's expected {@link Kind}
 * first and compares it exactly ({@code ==}) against each consumed
 * carrier's kind. A same-width, same-count carrier of the wrong kind is
 * refused: e.g. an {@code I8x16} carrier must not flow through an
 * {@code unpackWord8X16#} lane read (signed {@code -1} versus canonical
 * {@code 255}).
 *
 * <p>Shuffle select rule (pinned GHC rev {@code 2c2ebfa8}): result lane
 * {@code i} is {@code (x ++ y)[idx[i]]} over the concatenation of the two
 * input vectors. GHC checks the indices at compile time ({@code
 * doShuffleOp} in {@code compiler/GHC/StgToCmm/Prim.hs} requires literal
 * indices with {@code 0 <= i < 2*N}, else a compile-time error), so an
 * out-of-range select is unreachable from admitted code and is recorded
 * target-defined unchecked here: this helper fails closed with {@link
 * IndexOutOfBoundsException} rather than faking a lane. Lane-index bounds
 * otherwise follow the frozen carrier policy ({@link VecCarrier#lane} /
 * {@link VecCarrier#withLane}).
 */
public final class VecStructOps {
  private VecStructOps() {}

  private static Kind requireExpected(Kind expected, String op) {
    if (expected == null) {
      throw expectedFail(op);
    }
    return expected;
  }

  private static VecCarrier requireCarrier(VecCarrier value, String op) {
    if (value == null) {
      throw carrierFail(op);
    }
    return value;
  }

  private static void requireExactKind(Kind expected, VecCarrier value, String op) {
    if (value.kind() != expected) {
      throw exactKindFail(expected, value, op);
    }
  }

  /** Cold null-kind refusal (never on a hot shuffle/pack path). */
  private static IllegalArgumentException expectedFail(String op) {
    return new IllegalArgumentException(op + " needs a Kind, got null");
  }

  /** Cold null-carrier refusal (never on a hot shuffle/pack path). */
  private static IllegalArgumentException carrierFail(String op) {
    return new IllegalArgumentException(op + " needs a VecCarrier, got null");
  }

  /** Cold kind-mismatch refusal (never on a hot shuffle/pack path). */
  private static IllegalArgumentException exactKindFail(Kind expected, VecCarrier value, String op) {
    return new IllegalArgumentException(op + " needs " + expected + ", got " + value.kind());
  }

  /**
   * Broadcasts one raw scalar to all lanes. The scalar is canonicalized to
   * the expected kind (integer lanes truncate to {@code elemBits} then
   * sign/zero-extend; float lanes keep raw bits, see {@link VecCarrier}).
   */
  public static VecCarrier broadcast(Kind expected, long raw) {
    requireExpected(expected, "broadcast");
    return VecCarrier.broadcast(expected, raw);
  }

  /**
   * Packs caller-built raw lanes into a vector. The array is normalized
   * lane by lane into a fresh array; the caller's array is never retained.
   */
  public static VecCarrier pack(Kind expected, long[] raw) {
    requireExpected(expected, "pack");
    if (raw == null) {
      throw packFail(expected, -1);
    }
    if (raw.length != expected.lanes) {
      throw packFail(expected, raw.length);
    }
    return VecCarrier.of(expected, raw);
  }

  /** Cold pack-arity refusal (never on a hot shuffle/pack path). */
  private static IllegalArgumentException packFail(Kind expected, int got) {
    return new IllegalArgumentException(
        "pack needs " + expected.lanes + " lanes for " + expected + ", got "
            + (got < 0 ? "null" : Integer.toString(got)));
  }

  /** Reads one canonical raw lane; the carrier's kind must equal {@code expected} exactly. */
  public static long lane(Kind expected, VecCarrier value, int index) {
    requireExpected(expected, "lane");
    requireCarrier(value, "lane");
    requireExactKind(expected, value, "lane");
    return value.lane(index);
  }

  /**
   * Returns a copy of the vector with lane {@code index} replaced by the
   * raw scalar (canonicalized to {@code expected}). The input carrier is
   * never mutated and its kind must equal {@code expected} exactly.
   */
  public static VecCarrier insert(Kind expected, VecCarrier value, long raw, int index) {
    requireExpected(expected, "insert");
    requireCarrier(value, "insert");
    requireExactKind(expected, value, "insert");
    return value.withLane(index, raw);
  }

  /**
   * Shuffles the concatenation of the two input vectors into the result:
   * result lane {@code i} is {@code (x ++ y)[idx[i]]}, indices below N
   * selecting from {@code x} and indices at/above N selecting from {@code
   * y} at {@code idx[i] - N}. Both inputs must equal {@code expected}
   * exactly and {@code idx} must hold exactly N entries. An out-of-range
   * select is recorded target-defined unchecked (unreachable from admitted
   * code: GHC and the coordinator admission require literal indices in
   * {@code [0, 2*N)}); this helper fails closed with {@link
   * IndexOutOfBoundsException} rather than faking a lane.
   */
  public static VecCarrier shuffle(Kind expected, VecCarrier x, VecCarrier y, int[] idx) {
    requireExpected(expected, "shuffle");
    requireCarrier(x, "shuffle");
    requireCarrier(y, "shuffle");
    requireExactKind(expected, x, "shuffle");
    requireExactKind(expected, y, "shuffle");
    int n = expected.lanes;
    if (idx == null) {
      throw shuffleArityFail(expected, n, -1);
    }
    if (idx.length != n) {
      throw shuffleArityFail(expected, n, idx.length);
    }
    // B3 zero-alloc slice: shuffle selects straight into the result array
    // (inputs are already canonical, so no second copy); the array is handed
    // to the carrier without copying.
    long[] out = new long[n];
    for (int i = 0; i < n; i++) {
      int s = idx[i];
      if (s < 0 || s >= 2 * n) {
        throw shuffleSelectFail(expected, n, s);
      }
      out[i] = s < n ? x.lane(s) : y.lane(s - n);
    }
    return VecCarrier.wrap(expected, out);
  }

  /** Cold shuffle-arity refusal (never on a hot shuffle path). */
  private static IllegalArgumentException shuffleArityFail(Kind expected, int n, int got) {
    return new IllegalArgumentException(
        "shuffle needs " + n + " indices for " + expected + ", got "
            + (got < 0 ? "null" : Integer.toString(got)));
  }

  /** Cold shuffle-select refusal (never on a hot shuffle path). */
  private static IndexOutOfBoundsException shuffleSelectFail(Kind expected, int n, int s) {
    return new IndexOutOfBoundsException(
        "shuffle select " + s + " out of range for " + expected + " (2*" + n + " lanes)");
  }
}
