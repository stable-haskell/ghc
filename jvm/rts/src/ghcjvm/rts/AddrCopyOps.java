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
 * <p>The scalar 1-byte read twin of this pad doctrine is Note [W294
 * Envelope-Pad Byte Read] in {@link Addr}: pad bytes read zero there and
 * zero-fill here, writes and past-envelope ends stay refused everywhere.
 *
 * <p>Note [W292 Envelope-Pad Source]: a NATIVE source end may reach into
 * the owner's physical envelope padding (the same-base {@code
 * AtomicStorage} span, at most the {@code roundUp4} slack) while the
 * source base stays inside the logical span-or-end and the destination
 * stays logical-bounded. Native {@code memmove} reads that alignment
 * slack (NoFib {@code shootout/fannkuch-redux} final carry reads one
 * byte past a 10-byte {@code allocaArray}); here the pad tail is never
 * read — it is zero-filled — so no envelope byte leaks and no cover
 * padding escapes, while ends past the envelope still refuse.
 *
 * <p>Note [B3 Primops-CAS Inline Budget]: every refusal diagnostic
 * concatenation lives in the cold builders at the bottom of this file, so
 * the hot copy/validate entries carry zero {@code invokedynamic} string
 * concatenation and stay within HotSpot C2's {@code FreqInlineSize} budget.
 * Messages are byte-identical to the pre-B3 inline strings; refusal order,
 * span checks, and the lifted-intersect guards are untouched.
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
      throw failNegativeLength(op, len);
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
    // B3-BULK: the destination owner was validated open in this same
    // operation (checkedNativeDst), so both transfers below fold the live
    // segment directly instead of re-checking openness per call
    // (same-operation W8-4 contract); FFM span faults stay as backstop.
    MemorySegment dstSeg = seg.segmentOpen();
    if (s.profile() == Addr.Profile.STATIC) {
      // No staging: bulk-copy the literal part straight into the
      // destination, then the single NUL terminator when covered.
      byte[] payload = (byte[]) s.owner;
      long start = s.token;
      int head = (int) Math.min((long) n, (long) payload.length - start);
      if (head > 0) {
        MemorySegment.copy(srcSeg, start, dstSeg, d.token, head);
      }
      if (head < n) {
        seg.setByteOpen(d.token + head, (byte) 0);
      }
      return;
    }
    // Direct segment-to-segment transfer with memmove semantics: same or
    // aliased owners overlap correctly with no snapshot allocation. See
    // Note [W292 Envelope-Pad Source]: the in-logical head copies from the
    // exact segment; any tail past the logical source end (admitted only
    // inside the physical envelope by validatedSrcSegment) zero-fills
    // instead of reading pad bytes. The tail destination range is disjoint
    // from the head range, so overlap stays memmove-correct.
    NativeSegment srcOwner = (NativeSegment) s.owner;
    long srcSize = srcOwner.byteSize();
    int head = (int) Math.min((long) n, srcSize - s.token);
    if (head > 0) {
      MemorySegment.copy(srcSeg, s.token, dstSeg, d.token, head);
    }
    if (head < n) {
      dstSeg.asSlice(d.token + head, (long) n - head).fill((byte) 0);
    }
  }

  /**
   * Validated source span: NATIVE returns the live segment, STATIC returns
   * the literal payload segment (the caller appends the NUL terminator
   * when the span covers it), PURE refuses. Both spans are validated
   * before the destination write; no bytes are staged.
   */
  private static MemorySegment validatedSrcSegment(String op, Addr s, int n) {
    if (s.profile() == Addr.Profile.PURE) {
      throw refusePureSrc(op);
    }
    if (s.profile() == Addr.Profile.STATIC) {
      byte[] payload = (byte[]) s.owner;
      long start = s.token;
      if (start < 0) {
        throw failStaticSrcBase(op, start);
      }
      long end;
      try {
        end = Math.addExact(start, (long) n);
      } catch (ArithmeticException e) {
        throw failStaticSrcOverrun(op);
      }
      if (end > (long) payload.length + 1) {
        throw failStaticSrcOverrun(op);
      }
      return MemorySegment.ofArray(payload);
    }
    if (!(s.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseSrcClosed(op);
    }
    long size = seg.byteSize();
    if (s.token < 0 || s.token > size) {
      throw failSrcBase(op, s.token);
    }
    // See Note [W292 Envelope-Pad Source]: the base stays logical-bounded
    // (above), but the source end may reach the physical envelope end.
    if ((long) n > readableSrcSize(seg, size) - s.token) {
      throw failSrcOverrun(op);
    }
    // B3-BULK: just validated open above in this same operation; fold the
    // live segment instead of re-checking (same-operation W8-4 contract).
    return seg.segmentOpen();
  }

  /**
   * Physical readable span for a NATIVE source: the same-base {@link
   * AtomicStorage} envelope size when it strictly covers the logical span
   * (direct arena owners and trusted pinned borrows allocate {@code
   * roundUp4} envelopes; external/libc borrows carry their exact segment
   * as envelope, contributing no pad), else the logical size. See Note
   * [W292 Envelope-Pad Source]. The envelope is storage-only: its size is
   * consulted here, its pad bytes are never read by the copy.
   */
  private static long readableSrcSize(NativeSegment seg, long size) {
    MemorySegment envelope = seg.atomicStorage().envelope();
    if (envelope.byteSize() > size
        && envelope.address() == seg.segmentOpen().address()) {
      return envelope.byteSize();
    }
    return size;
  }

  /** NATIVE-only destination span check (STATIC/PURE/closed/bounds refused). */
  private static NativeSegment checkedNativeDst(String op, Addr d, int n) {
    if (d.profile() == Addr.Profile.STATIC) {
      throw refuseStaticDst(op);
    }
    if (d.profile() != Addr.Profile.NATIVE) {
      throw refuseWrongProfileDst(op, d.profile());
    }
    if (!(d.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseDstClosed(op);
    }
    long size = seg.byteSize();
    if (d.token < 0 || d.token > size) {
      throw failDstBase(op, d.token);
    }
    if ((long) n > size - d.token) {
      throw failDstOverrun(op);
    }
    return seg;
  }

  private static Addr asAddr(String op, Object o, String role) {
    if (!(o instanceof Addr a)) {
      throw failNotAddr(op, role, o);
    }
    return a;
  }

  /** Snapshot lengths are int-sized ({@code ByteArrayOps.checkSize} precedent). */
  private static int checkedLen(String op, long len) {
    try {
      return Math.toIntExact(len);
    } catch (ArithmeticException e) {
      throw failLenOverflow(op, len);
    }
  }

  // See Note [B3 Primops-CAS Inline Budget]: cold refusal builders. Each is
  // a single throw site reached only on refusal, so the hot entries above
  // carry zero invokedynamic string concatenation. Messages verbatim.

  private static IndexOutOfBoundsException failNegativeLength(String op, long len) {
    return new IndexOutOfBoundsException(op + " negative length: " + len);
  }

  private static IllegalStateException refusePureSrc(String op) {
    return new IllegalStateException("REFUSED: " + op + " on a pure Addr# token");
  }

  private static IndexOutOfBoundsException failStaticSrcBase(String op, long start) {
    return new IndexOutOfBoundsException(op + " static src base out of span: " + start);
  }

  /**
   * Package-visible (never called on the hot path) so the RTS triad
   * exercises the arm directly as its failing-first seam: the new check
   * names this method, so the pre-slice tree cannot compile it.
   */
  static IndexOutOfBoundsException failStaticSrcOverrun(String op) {
    return new IndexOutOfBoundsException(op + " static src range overruns span");
  }

  private static IllegalStateException refuseSrcClosed(String op) {
    return new IllegalStateException("REFUSED: " + op + " src owner closed or missing");
  }

  private static IndexOutOfBoundsException failSrcBase(String op, long token) {
    return new IndexOutOfBoundsException(op + " src base out of span: " + token);
  }

  private static IndexOutOfBoundsException failSrcOverrun(String op) {
    return new IndexOutOfBoundsException(op + " src range overruns span");
  }

  private static IllegalStateException refuseStaticDst(String op) {
    return new IllegalStateException("REFUSED: " + op + " on a static Addr# byte region");
  }

  private static IllegalStateException refuseWrongProfileDst(String op, Addr.Profile have) {
    return new IllegalStateException(
        "REFUSED: wrong-profile Addr op: have " + have + " want NATIVE");
  }

  private static IllegalStateException refuseDstClosed(String op) {
    return new IllegalStateException("REFUSED: " + op + " dst owner closed or missing");
  }

  private static IndexOutOfBoundsException failDstBase(String op, long token) {
    return new IndexOutOfBoundsException(op + " dst base out of span: " + token);
  }

  private static IndexOutOfBoundsException failDstOverrun(String op) {
    return new IndexOutOfBoundsException(op + " dst range overruns span");
  }

  private static IllegalArgumentException failNotAddr(String op, String role, Object o) {
    return new IllegalArgumentException(op + " " + role + " is not an Addr: " + o);
  }

  private static ArithmeticException failLenOverflow(String op, long len) {
    return new ArithmeticException(op + " length " + len);
  }
}
