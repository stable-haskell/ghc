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
 * <p>Note [W168 Empty nullAddr# Source]: the sole admitted PURE source
 * is the exact {@code nullAddr#} ({@code owner == null}, {@code token ==
 * 0}, not inert) at length zero — the encoding004 {@code copyBytes} from
 * an empty ByteString shape. It manufactures no segment and reads no
 * bytes: validation returns no segment, the destination is still
 * validated by the caller, and the existing zero-length return then
 * applies. Every other PURE source (nonzero length, shifted offsets,
 * nonzero/compact tokens, inert words including inert zero) and every
 * lenient-looking non-null source stays refused, preserving the
 * src-before-dst refusal order.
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
   * when the span covers it), PURE refuses except the exact
   * {@code nullAddr#} at length zero (see Note [W168 Empty nullAddr#
   * Source], which returns no segment and manufactures no authority).
   * Both spans are validated before the destination write; no bytes are
   * staged.
   */
  private static MemorySegment validatedSrcSegment(String op, Addr s, int n) {
    if (s.profile() == Addr.Profile.PURE) {
      // See Note [W168 Empty nullAddr# Source]: exact null only. Owner
      // null already excludes inert sentinels; the explicit inert check
      // keeps that refusal load-bearing if the owner bijection changes.
      // Returning null is safe: n == 0, so copyImpl validates the
      // destination next and returns before touching the segment.
      if (n == 0 && s.owner == null && s.token == 0L && !s.isInertWord()) {
        return null;
      }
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

  // ------------------------------------------------------- W296 refusal lanes

  /**
   * Resolved Addr span: exactly one owner kind, exact-fit proven.
   *
   * <p>Note [W301 Span Terminator and Pad Admission]: on the byte lanes
   * (fps count/extremes, sbs elem index) an explicit-length span may cover
   * the STATIC virtual NUL terminator (owner offset {@code
   * payload.length}) and, for NATIVE owners, the same-base envelope pad
   * tail -- the same readable spans {@link #validatedSrcSegment} admits
   * for copies and the scalar pad doctrine in {@code Addr} reads as zero.
   * The UTF-8 and strlen resolutions never admit the tail (logical-only:
   * the pinned {@code Utf8Primitives} refusal contract). {@link #byteAt}
   * therefore never reads the terminator slot or a pad byte from storage:
   * offsets at or past {@link #logicalEnd} read zero (the terminator byte
   * itself, then zero-filled pad, exactly as the copy tail zero-fills).
   * {@code toEnd} (strlen) spans stay logical-length: a NATIVE buffer
   * without an in-span NUL still refuses rather than finding a synthetic
   * pad zero, and a STATIC buffer still answers its payload end through
   * the virtual terminator.
   */
  private static final class AddrSpan {
    final Addr addr;
    final byte[] bytes; // non-null for STATIC byte[] owners
    final NativeSegment seg; // non-null for NATIVE owners
    final long base;
    final long n;
    /** Owner offset where logical bytes end (payload length / segment size). */
    final long logicalEnd;

    AddrSpan(Addr addr, byte[] bytes, NativeSegment seg, long base, long n, long logicalEnd) {
      this.addr = addr;
      this.bytes = bytes;
      this.seg = seg;
      this.base = base;
      this.n = n;
      this.logicalEnd = logicalEnd;
    }

    int byteAt(long i) {
      long off = base + i;
      if (off >= logicalEnd) {
        return 0;
      }
      return bytes != null ? bytes[(int) off] & 0xFF : seg.getByte(off) & 0xFF;
    }
  }

  /**
   * Resolve an exact-fit span over {@code addr.token} (STATIC byte[] incl.
   * virtual terminator semantics, or open NATIVE segment), or null on any
   * refuse: non-Addr, PURE/MANAGED, closed, negative base, base past owner
   * end, negative/exact-overrun length. {@code toEnd} takes the remainder
   * (strlen). Subtraction form only: no base+len sum is ever formed.
   * Explicit lengths admit the terminator/pad tail only on the byte-lane
   * resolutions ({@code admitTail}: fps count/extremes, sbs elem index),
   * matching the scalar zero-read doctrine in {@code Addr} (See Note
   * [W301 Span Terminator and Pad Admission]). The UTF-8 resolution keeps
   * the pinned logical-only bound of {@code Utf8Primitives} (an over-long
   * C length refuses there, never a guessed verdict), and {@code toEnd}
   * (strlen) stays logical-length on every lane.
   */
  private static AddrSpan resolveSpan(Object addrObj, long len, boolean toEnd, boolean admitTail) {
    if (!(addrObj instanceof Addr a) || len < 0 && !toEnd) {
      return null;
    }
    try {
      if (a.profile() == Addr.Profile.STATIC && a.owner instanceof byte[] payload) {
        long base = a.token;
        if (base < 0 || base > payload.length) {
          return null;
        }
        long avail = payload.length - base;
        long n = toEnd ? avail : len;
        long readable = toEnd || !admitTail ? avail : avail + 1;
        return n >= 0 && n <= readable
            ? new AddrSpan(a, payload, null, base, n, payload.length)
            : null;
      }
      if (a.profile() == Addr.Profile.NATIVE && a.owner instanceof NativeSegment seg
          && !seg.isClosed()) {
        long base = a.token;
        long size = seg.byteSize();
        if (base < 0 || base > size) {
          return null;
        }
        long avail = size - base;
        long n = toEnd ? avail : len;
        long readable = toEnd || !admitTail ? avail : readableSrcSize(seg, size) - base;
        return n >= 0 && n <= readable ? new AddrSpan(a, null, seg, base, n, size) : null;
      }
      return null;
    } catch (RuntimeException e) {
      return null;
    }
  }

  /**
   * {@code strlen} over a raw {@code Addr}: bytes before the first NUL.
   * STATIC owners answer the payload end (virtual terminator); NATIVE
   * spans without an in-span NUL refuse. Returns -1 on any refuse (null,
   * non-Addr, PURE/MANAGED/closed, out-of-span base).
   */
  public static long strlenAddr(Object addrObj) {
    AddrSpan span = resolveSpan(addrObj, 0, true, false);
    if (span == null) {
      return -1;
    }
    try {
      for (long i = 0; i < span.n; i++) {
        if (span.byteAt(i) == 0) {
          return i;
        }
      }
      return span.bytes != null ? span.n : -1;
    } catch (RuntimeException e) {
      return -1;
    } finally {
      java.lang.ref.Reference.reachabilityFence(span.addr);
    }
  }

  /**
   * {@code bytestring_is_valid_utf8} over a raw {@code Addr} span: 1 valid,
   * 0 invalid (overlong, surrogate, &gt; U+10FFFF, truncated, stray
   * continuation), -1 refuse (span outside owner, null/non-Addr, exotic).
   */
  public static int isValidUtf8Addr(Object addrObj, long len) {
    AddrSpan span = resolveSpan(addrObj, len, false, false);
    if (span == null) {
      return -1;
    }
    try {
      long i = 0;
      while (i < span.n) {
        int b0 = span.byteAt(i);
        if (b0 < 0x80) {
          i++;
          continue;
        }
        int need;
        int lo = 0x80;
        int hi = 0xBF;
        if (b0 >= 0xC2 && b0 <= 0xDF) {
          need = 1;
        } else if (b0 == 0xE0) {
          need = 2;
          lo = 0xA0;
        } else if ((b0 >= 0xE1 && b0 <= 0xEC) || b0 == 0xEE || b0 == 0xEF) {
          need = 2;
        } else if (b0 == 0xED) {
          need = 2;
          hi = 0x9F;
        } else if (b0 == 0xF0) {
          need = 3;
          lo = 0x90;
        } else if (b0 >= 0xF1 && b0 <= 0xF3) {
          need = 3;
        } else if (b0 == 0xF4) {
          need = 3;
          hi = 0x8F;
        } else {
          return 0;
        }
        if (need > span.n - 1 - i) {
          return 0;
        }
        int b1 = span.byteAt(i + 1);
        if (b1 < lo || b1 > hi) {
          return 0;
        }
        for (int k = 2; k <= need; k++) {
          int bk = span.byteAt(i + k);
          if (bk < 0x80 || bk > 0xBF) {
            return 0;
          }
        }
        i += need + 1;
      }
      return 1;
    } catch (RuntimeException e) {
      return -1;
    } finally {
      java.lang.ref.Reference.reachabilityFence(span.addr);
    }
  }

  private static boolean needleRefused(long needle) {
    return needle < 0 || needle > 0xFF;
  }

  /**
   * {@code fps_count}: occurrences of {@code needle} in the span, word-SWAR
   * on byte[] owners; -1 on any refuse incl. needle outside [0,255].
   */
  public static long fpsCountAddr(Object addrObj, long len, long needle) {
    AddrSpan span = resolveSpan(addrObj, len, false, true);
    if (span == null || needleRefused(needle)) {
      return -1;
    }
    try {
      if (span.bytes != null) {
        long repeated = (needle & 0xFFL) * 0x0101010101010101L;
        long total = 0;
        long i = 0;
        int off = (int) span.base;
        // SWAR chunks stay fully inside the payload array; a chunk ending
        // on the virtual terminator slot (See Note [W301 Span Terminator
        // and Pad Admission]) falls through to the scalar tail, whose
        // byteAt reads the terminator as zero without touching the array.
        while (span.n - i >= 8 && off + i + 8 <= span.bytes.length) {
          long x = 0;
          for (int k = 0; k < 8; k++) {
            x |= (span.bytes[off + (int) i + k] & 0xFFL) << (k << 3);
          }
          // Exact zero mask, twin of MemchrIntrinsic.swarHit (W304): the
          // classic (x-ONES)&~x&HIGHS form borrow-propagates from a zero
          // lane, counting each following diff-0x01 lane as a hit (e.g.
          // [0x41, 0x40 x7] for needle 0x41 counted 8, exact 1). Here each
          // low-7 lane plus 0x7F stays within its byte and sets the high
          // bit iff the lane is nonzero; |x covers lanes >= 0x80.
          long diff = x ^ repeated;
          long hit = ~(((diff & 0x7F7F7F7F7F7F7F7FL) + 0x7F7F7F7F7F7F7F7FL) | diff)
              & 0x8080808080808080L;
          total += Long.bitCount(hit);
          i += 8;
        }
        while (i < span.n) {
          if (span.byteAt(i) == needle) {
            total++;
          }
          i++;
        }
        return total;
      }
      long total = 0;
      for (long i = 0; i < span.n; i++) {
        if (span.byteAt(i) == needle) {
          total++;
        }
      }
      return total;
    } catch (RuntimeException e) {
      return -1;
    } finally {
      java.lang.ref.Reference.reachabilityFence(span.addr);
    }
  }

  /** {@code fps_maximum}: largest unsigned byte; -1 refuse incl. empty. */
  public static long fpsMaximumAddr(Object addrObj, long len) {
    return fpsExtreme(addrObj, len, true);
  }

  /** {@code fps_minimum}: smallest unsigned byte; -1 refuse incl. empty. */
  public static long fpsMinimumAddr(Object addrObj, long len) {
    return fpsExtreme(addrObj, len, false);
  }

  private static long fpsExtreme(Object addrObj, long len, boolean max) {
    AddrSpan span = resolveSpan(addrObj, len, false, true);
    if (span == null || span.n == 0) {
      return -1;
    }
    try {
      int best = span.byteAt(0);
      for (long i = 1; i < span.n; i++) {
        int b = span.byteAt(i);
        best = max ? Math.max(best, b) : Math.min(best, b);
      }
      return best;
    } catch (RuntimeException e) {
      return -1;
    } finally {
      java.lang.ref.Reference.reachabilityFence(span.addr);
    }
  }

  /**
   * {@code sbs_elem_index}: first index of {@code needle} in the span, or
   * -1 when absent; {@link Long#MIN_VALUE} on any refuse (span outside
   * owner, needle outside [0,255], null/non-Addr/exotic carrier).
   */
  public static long sbsElemIndexAddr(Object addrObj, long len, long needle) {
    AddrSpan span = resolveSpan(addrObj, len, false, true);
    if (span == null || needleRefused(needle)) {
      return Long.MIN_VALUE;
    }
    try {
      for (long i = 0; i < span.n; i++) {
        if (span.byteAt(i) == needle) {
          return i;
        }
      }
      return -1;
    } catch (RuntimeException e) {
      return Long.MIN_VALUE;
    } finally {
      java.lang.ref.Reference.reachabilityFence(span.addr);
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
