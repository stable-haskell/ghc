// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;

/**
 * S2 Addr-to-Addr copies (Goal 0024 W5): {@code copyAddrToAddr#} and
 * {@code copyAddrToAddrNonOverlapping#} over the frozen S2/S3 copy-profile
 * binding: native destinations; STATIC source including the NUL terminator
 * lawful; PURE refused; closed/overrun refused; zero-length end-exact OK and
 * past-end refused; cross-owner lawful; both rows overlap-correct.
 *
 * <p>Pinned vendor shapes ({@code primops/vendor/primops.txt.pp}:2200-2234):
 * {@code Addr# -> Addr# -> Int# -> State# RealWorld -> State# RealWorld}
 * (src, dst, len). Spec {@code (4,1,[ADDR,ADDR,INT,VOID],[VOID])}; no poly;
 * ordinary emitter; no control effect; parks false (source keeps its
 * {@code ReadWriteEffect}).
 *
 * <p>Both rows snapshot the source range first, validate both spans, then
 * perform the single write, so overlap (same or aliased owners) copies with
 * {@code memmove} semantics on both rows. The non-overlapping row keeps its
 * unchecked vendor precondition (callers promise disjointness) but stays
 * overlap-correct rather than refusing or mis-copying overlap.
 *
 * <p>STATIC sources read the literal payload plus the NUL-terminator read
 * rule ({@link Addr#readCharOff(long)}): the readable span is {@code
 * [token, payload.length]} inclusive, so {@code "ab"#} copies {@code
 * [97,98,0]} for {@code len 3}. STATIC destinations stay refused (immutable
 * literals). PURE addresses are opaque tokens on both lanes and stay
 * refused. Bounds follow the {@code setAddrRange#} F-B1 precedent: negative
 * length refuses, the base must be in-span-or-end-exact even for zero
 * length, token arithmetic is overflow-checked, and overruns refuse before
 * any write. FFM span faults surface as {@code IndexOutOfBoundsException};
 * profile/carrier/closed violations surface as loud {@code REFUSED}
 * diagnostics ({@code IllegalStateException}, wrong carrier type as {@code
 * IllegalArgumentException}).
 */
public final class AddrCopyOps {
  private AddrCopyOps() {}

  /**
   * {@code copyAddrToAddr#}: copy {@code len} bytes from {@code src} to
   * {@code dst}; overlap permitted (JVM descriptor
   * {@code (Ljava/lang/Object;Ljava/lang/Object;J)V}).
   */
  public static void copy(Object src, Object dst, long len) {
    copyImpl("copyAddrToAddr#", src, dst, len);
  }

  /**
   * {@code copyAddrToAddrNonOverlapping#}: same contract as {@link
   * #copy(Object, Object, long)}; callers promise disjoint spans (unchecked,
   * per vendor) and overlap still copies correctly.
   */
  public static void copyNonOverlapping(Object src, Object dst, long len) {
    copyImpl("copyAddrToAddrNonOverlapping#", src, dst, len);
  }

  private static void copyImpl(String op, Object src, Object dst, long len) {
    Addr s = asAddr(op, src, "src");
    Addr d = asAddr(op, dst, "dst");
    if (len < 0) {
      throw new IndexOutOfBoundsException(op + " negative length: " + len);
    }
    int n = checkedLen(op, len);
    MemorySegment srcSeg = validatedSrcSegment(op, s, n);
    NativeSegment seg = checkedNativeDst(op, d, n);
    if (n == 0) {
      return;
    }
    // F-STAB: copying bytes out of a lifted cell would orphan the carrier
    // meaning, and copying over one would leave a ghost carrier; both
    // sides refuse on intersection (GHC copies the StablePtr words as
    // ordinary valid words — no silent divergence).
    s.refuseIfLiftedIntersect(op, s.token, n);
    d.refuseIfLiftedIntersect(op, d.token, n);
    if (s.profile() == Addr.Profile.STATIC) {
      // No staging: bulk-copy the literal part straight into the
      // destination, then the single NUL terminator when covered.
      // B3-BULK: the destination owner was validated open in this same
      // operation (checkedNativeDst), so the transfer folds the live
      // segment directly instead of re-checking openness per call
      // (same-operation W8-4 contract); FFM span faults stay as backstop.
      byte[] payload = (byte[]) s.owner;
      long start = s.token;
      int head = (int) Math.min((long) n, (long) payload.length - start);
      if (head > 0) {
        MemorySegment.copy(srcSeg, start, seg.segmentOpen(), d.token, head);
      }
      if (head < n) {
        seg.setByteOpen(d.token + head, (byte) 0);
      }
      return;
    }
    // Direct segment-to-segment transfer with memmove semantics: same or
    // aliased owners overlap correctly with no snapshot allocation.
    // B3-BULK: same-operation open segment (see above).
    MemorySegment.copy(srcSeg, s.token, seg.segmentOpen(), d.token, n);
  }

  /**
   * Validated source span: NATIVE returns the live segment, STATIC returns
   * the literal payload segment (the caller appends the NUL terminator
   * when the span covers it), PURE refuses. Both spans are validated
   * before the destination write; no bytes are staged.
   */
  private static MemorySegment validatedSrcSegment(String op, Addr s, int n) {
    if (s.profile() == Addr.Profile.PURE) {
      throw new IllegalStateException("REFUSED: " + op + " on a pure Addr# token");
    }
    if (s.profile() == Addr.Profile.STATIC) {
      byte[] payload = (byte[]) s.owner;
      long start = s.token;
      if (start < 0) {
        throw new IndexOutOfBoundsException(op + " static src base out of span: " + start);
      }
      long end;
      try {
        end = Math.addExact(start, (long) n);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException(op + " static src range overruns span");
      }
      if (end > (long) payload.length + 1) {
        throw new IndexOutOfBoundsException(op + " static src range overruns span");
      }
      return MemorySegment.ofArray(payload);
    }
    if (!(s.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " src owner closed or missing");
    }
    long size = seg.byteSize();
    if (s.token < 0 || s.token > size) {
      throw new IndexOutOfBoundsException(op + " src base out of span: " + s.token);
    }
    if ((long) n > size - s.token) {
      throw new IndexOutOfBoundsException(op + " src range overruns span");
    }
    // B3-BULK: just validated open above in this same operation; fold the
    // live segment instead of re-checking (same-operation W8-4 contract).
    return seg.segmentOpen();
  }

  /** NATIVE-only destination span check (STATIC/PURE/closed/bounds refused). */
  private static NativeSegment checkedNativeDst(String op, Addr d, int n) {
    if (d.profile() == Addr.Profile.STATIC) {
      throw new IllegalStateException("REFUSED: " + op + " on a static Addr# byte region");
    }
    if (d.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: wrong-profile Addr op: have " + d.profile() + " want NATIVE");
    }
    if (!(d.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " dst owner closed or missing");
    }
    long size = seg.byteSize();
    if (d.token < 0 || d.token > size) {
      throw new IndexOutOfBoundsException(op + " dst base out of span: " + d.token);
    }
    if ((long) n > size - d.token) {
      throw new IndexOutOfBoundsException(op + " dst range overruns span");
    }
    return seg;
  }

  private static Addr asAddr(String op, Object o, String role) {
    if (!(o instanceof Addr a)) {
      throw new IllegalArgumentException(op + " " + role + " is not an Addr: " + o);
    }
    return a;
  }

  /** Snapshot lengths are int-sized ({@code ByteArrayOps.checkSize} precedent). */
  private static int checkedLen(String op, long len) {
    try {
      return Math.toIntExact(len);
    } catch (ArithmeticException e) {
      throw new ArithmeticException(op + " length " + len);
    }
  }
}
