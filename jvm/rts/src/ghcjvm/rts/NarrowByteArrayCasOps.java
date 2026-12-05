// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * 8/16-bit {@code MutableByteArray#} CAS over aligned 32-bit covers.
 *
 * <p>FFM {@code VarHandle.compareAndExchange} on byte/short layouts throws
 * {@link UnsupportedOperationException} on the pinned JDK (probe-confirmed),
 * so each narrow lane CAS loops on the 4-aligned 32-bit cover word that
 * contains it. Every loop iteration calls one pin-serialized {@link
 * ByteArray#caxInt8} / {@link ByteArray#caxInt16} step (frozen guard, logical
 * bounds, one volatile cover CX on the padded envelope). A lost iteration
 * retries with the fresh cover witness, so cover contention from neighboring
 * bits (or pin/unpin migration between iterations) only causes a spurious
 * retry, never a false narrow-mismatch witness. The loop is lock-free: an
 * iteration fails only when another thread changed the cover. Padding bits
 * are preserved in the expected cover across retries; the full-width cover
 * CX stores all four bytes including padding.
 *
 * <p>Indexing mirrors the plain narrow readers: {@code casInt8Array#} takes a
 * byte offset, {@code casInt16Array#} takes 16-bit units. Inputs truncate to
 * the low 8/16 bits; witnesses sign-extend (Int8#/Int16#).
 *
 * <p>Out-of-logical lanes fail with {@link IndexOutOfBoundsException} from
 * the pin-serialized bounds check ({@code o > len-lane}). Tail partial words
 * ({@code length % 4 != 0} and arrays shorter than 4 bytes) succeed through
 * the padded envelope; frozen arrays refuse with {@link IllegalStateException}.
 */
public final class NarrowByteArrayCasOps {
  private NarrowByteArrayCasOps() {}

  /**
   * {@code casInt8Array#}: byte-offset lane; low-8 inputs; sign-extended
   * witness. See Note [Atomic seqlock fast lane] in {@link ByteArray}: the
   * lock-free word cover decides uncontended and neighbor-contended lanes
   * with one volatile op; any doubt falls through to the exact
   * pin-serialized step below (identical witness protocol).
   */
  public static long casInt8(Object ba, long i, long expected, long desired) {
    ByteArray a = asBA(ba);
    int o = checkSize(i);
    int shift = (o & 3) * 8; // ByteArray pins little-endian lanes (ADR 0022 D1).
    int e = ((byte) expected) & 0xFF;
    int d = ((byte) desired) & 0xFF;
    int guess = 0;
    for (;;) {
      try {
        return (byte) a.caxInt8Cover(o, e, d);
      } catch (ByteArray.CoverDoubt ignored) {
        // Exact step below (frozen/bounds/pinned/tail/lifecycle/contended).
      }
      int witness = a.caxInt8(o, guess, e, d);
      int lane = (witness >>> shift) & 0xFF;
      if (lane != e) {
        return (byte) lane;
      }
      if (witness == guess) {
        return (byte) e;
      }
      guess = witness;
    }
  }

  /**
   * {@code casInt16Array#}: 16-bit-unit index; low-16 inputs; sign-extended
   * witness. See Note [Atomic seqlock fast lane] in {@link ByteArray}:
   * same cover-then-exact discipline as {@link #casInt8}.
   */
  public static long casInt16(Object ba, long i, long expected, long desired) {
    ByteArray a = asBA(ba);
    int o = elem(i, 2);
    int shift = (o & 2) * 8; // Little-endian cover; o is even by construction.
    int e = ((short) expected) & 0xFFFF;
    int d = ((short) desired) & 0xFFFF;
    int guess = 0;
    for (;;) {
      try {
        return (short) a.caxInt16Cover(o, e, d);
      } catch (ByteArray.CoverDoubt ignored) {
        // Exact step below (frozen/bounds/pinned/tail/lifecycle/contended).
      }
      int witness = a.caxInt16(o, guess, e, d);
      int lane = (witness >>> shift) & 0xFFFF;
      if (lane != e) {
        return (short) lane;
      }
      if (witness == guess) {
        return (short) e;
      }
      guess = witness;
    }
  }

  private static ByteArray asBA(Object o) {
    if (!(o instanceof ByteArray ba)) {
      throw failNotByteArray(o);
    }
    return ba;
  }

  /**
   * Cold refusal builder (B3 inline-budget outlining): the carrier string
   * concatenation lives here, never on the hot CAS entries, so the entries
   * carry zero {@code invokedynamic} string concats. The message is
   * byte-identical to the pre-B3 inline string.
   */
  private static IllegalArgumentException failNotByteArray(Object o) {
    return new IllegalArgumentException("not a ByteArray: " + o);
  }

  /**
   * Cold refusal builders (B3 inline-budget outlining): the carrier string
   * concatenations live here, never on the hot {@link #casInt8} /
   * {@link #casInt16} index-validation path, so the hot entries carry zero
   * {@code invokedynamic} string concats. Messages byte-identical to the
   * pre-B3 inline strings.
   */
  private static IndexOutOfBoundsException coldBadSize(long n) {
    return new IndexOutOfBoundsException("size " + n);
  }

  private static ArithmeticException coldHugeSize(long n) {
    return new ArithmeticException("size " + n);
  }

  private static IndexOutOfBoundsException coldElemOverflow(long i, int width) {
    return new IndexOutOfBoundsException("index*width overflow: " + i + "*" + width);
  }

  private static int checkSize(long n) {
    if (n < 0) {
      throw coldBadSize(n);
    }
    try {
      return Math.toIntExact(n);
    } catch (ArithmeticException e) {
      throw coldHugeSize(n);
    }
  }

  private static int elem(long i, int width) {
    long off;
    try {
      off = Math.multiplyExact(i, (long) width);
    } catch (ArithmeticException e) {
      throw coldElemOverflow(i, width);
    }
    return checkSize(off);
  }
}
