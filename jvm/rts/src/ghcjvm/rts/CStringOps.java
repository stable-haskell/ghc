// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Bounded runtime support for GHC's {@code cstringLength#} operation. */
public final class CStringOps {
  private CStringOps() {}

  /**
   * Returns the byte length before the first NUL. A STATIC address has its
   * documented virtual NUL at the payload end. NATIVE callers must keep the
   * bytes stable for this call; the owner lease prevents close, not mutation.
   */
  public static long strlen(Addr address) {
    if (address == null) {
      throw refused("strlen with null Addr");
    }
    if (address.profile == Addr.Profile.STATIC) {
      if (!(address.owner instanceof byte[] payload)) {
        throw refused("strlen with malformed STATIC owner");
      }
      long start = address.token;
      if (start < 0 || start > payload.length) {
        throw new IndexOutOfBoundsException("strlen STATIC offset out of span: " + start);
      }
      int i = (int) start;
      while (i < payload.length && payload[i] != 0) {
        i++;
      }
      return (long) i - start;
    }
    if (address.profile != Addr.Profile.NATIVE || !(address.owner instanceof NativeSegment owner)) {
      throw refused("strlen requires STATIC or NATIVE Addr, got " + address.profile);
    }

    // A zero-span lease validates the base and pins the owner without
    // rejecting lifted cells beyond a NUL that may occur earlier in the span.
    NativeOpLease lease = NativeOpLease.acquireSpan(address, 0);
    try {
      long start = address.token;
      long size = owner.byteSize();
      // acquireSpan already validates this exact base. Keep the subtraction
      // locally explicit: scan bounds and every address sum stay in range.
      if (start < 0 || start > size) {
        throw new IndexOutOfBoundsException("strlen NATIVE offset out of span: " + start);
      }
      long remaining = size - start;
      for (long i = 0; i < remaining; i++) {
        long at = start + i;
        address.refuseIfLiftedIntersect("strlen", at, 1);
        if (owner.getByte(at) == 0) {
          return i;
        }
      }
      throw new IndexOutOfBoundsException(
          "strlen NATIVE span has no in-span NUL (" + remaining + " bytes)");
    } finally {
      lease.release();
    }
  }

  private static IllegalStateException refused(String detail) {
    return new IllegalStateException("REFUSED: " + detail);
  }
}
