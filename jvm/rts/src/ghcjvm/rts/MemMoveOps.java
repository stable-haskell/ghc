// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * C-order, lease-protected entry points for native {@code memmove},
 * {@code memcmp}, and {@code memset}. Sizes are unsigned C sizes carried in
 * a Java {@code long}; spans above the snapshot limit refuse before any
 * lease is acquired or any byte is read or written.
 */
public final class MemMoveOps {
  private MemMoveOps() {}

  /** Copies {@code unsignedSize} bytes from {@code src} to {@code dst}. */
  public static Addr move(Addr dst, Addr src, long unsignedSize) {
    if (Long.compareUnsigned(unsignedSize, Integer.MAX_VALUE) > 0) {
      // B3: cold diagnostic (single invokedynamic concat) out of the hot
      // entry; the bound check itself stays first so oversized spans
      // refuse before any lease is acquired.
      throw coldSizeLimit(unsignedSize);
    }

    NativeOpLease dstLease = null;
    NativeOpLease srcLease = null;
    try {
      if (dst != null && dst.profile() == Addr.Profile.NATIVE) {
        dstLease = NativeOpLease.acquireSpan(dst, unsignedSize);
      }
      if (src != null && src.profile() == Addr.Profile.NATIVE) {
        srcLease = NativeOpLease.acquireSpan(src, unsignedSize);
      }
      AddrCopyOps.copy(src, dst, unsignedSize);
      return dst;
    } finally {
      if (srcLease != null) {
        srcLease.release();
      }
      if (dstLease != null) {
        dstLease.release();
      }
    }
  }

  /**
   * C {@code memcmp}: unsigned lexicographic comparison of the first
   * differing byte over {@code unsignedSize} bytes, exactly like C (the
   * result is that byte's unsigned difference, {@code -255..255}). Both
   * spans are bounds-validated before any byte is read: NATIVE sides take
   * a span lease (closed, lifted-intersect, and overrun refusal), and the
   * comparison itself delegates to {@link MallocOps#memcmpCrossSpace},
   * which validates STATIC sides (including the one-past-payload NUL read
   * rule) and refuses PURE/MANAGED/null carriers. Oversized unsigned sizes
   * refuse before either lease.
   */
  public static int compare(Addr a, Addr b, long unsignedSize) {
    if (Long.compareUnsigned(unsignedSize, Integer.MAX_VALUE) > 0) {
      throw coldCompareSizeLimit(unsignedSize);
    }
    NativeOpLease aLease = null;
    NativeOpLease bLease = null;
    try {
      if (a != null && a.profile() == Addr.Profile.NATIVE) {
        aLease = NativeOpLease.acquireSpan(a, unsignedSize);
      }
      if (b != null && b.profile() == Addr.Profile.NATIVE) {
        bLease = NativeOpLease.acquireSpan(b, unsignedSize);
      }
      return (int) MallocOps.memcmpCrossSpace(a, b, unsignedSize);
    } finally {
      if (bLease != null) {
        bLease.release();
      }
      if (aLease != null) {
        aLease.release();
      }
    }
  }

  /**
   * C {@code memset}: fill {@code unsignedSize} bytes at {@code dst} with
   * the unsigned-char conversion of {@code c} (only the low eight bits of
   * the C {@code int} lane are used, exactly like C) and return {@code
   * dst}. The destination span is lease-validated before any write, so a
   * refused span (closed, STATIC/PURE/MANAGED, lifted-intersect, overrun,
   * oversized unsigned size, read-only storage) writes no byte at all.
   */
  public static Addr fill(Addr dst, int c, long unsignedSize) {
    if (Long.compareUnsigned(unsignedSize, Integer.MAX_VALUE) > 0) {
      throw coldFillSizeLimit(unsignedSize);
    }
    NativeOpLease lease = NativeOpLease.acquireSpan(dst, unsignedSize);
    try {
      if (unsignedSize != 0L) {
        NativeSegment seg = (NativeSegment) dst.owner;
        seg.fill(dst.token, unsignedSize, (byte) c);
      }
      return dst;
    } finally {
      lease.release();
    }
  }

  /** Cold {@code memcmp} size-limit refusal (see {@link #coldSizeLimit}). */
  private static IndexOutOfBoundsException coldCompareSizeLimit(long unsignedSize) {
    return new IndexOutOfBoundsException(
        "memcmp size exceeds snapshot limit: " + Long.toUnsignedString(unsignedSize));
  }

  /** Cold {@code memset} size-limit refusal (see {@link #coldSizeLimit}). */
  private static IndexOutOfBoundsException coldFillSizeLimit(long unsignedSize) {
    return new IndexOutOfBoundsException(
        "memset size exceeds snapshot limit: " + Long.toUnsignedString(unsignedSize));
  }

  /**
   * Cold size-limit refusal builder (B3 inline-budget outlining): the
   * carrier string concatenation lives here, never on the hot
   * {@link #move} entry. The message is byte-identical to the pre-B3
   * inline string.
   */
  private static IndexOutOfBoundsException coldSizeLimit(long unsignedSize) {
    return new IndexOutOfBoundsException(
        "memmove size exceeds snapshot limit: " + Long.toUnsignedString(unsignedSize));
  }
}
