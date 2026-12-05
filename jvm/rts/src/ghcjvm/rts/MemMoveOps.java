// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** C-order, lease-protected entry point for native {@code memmove}. */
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
