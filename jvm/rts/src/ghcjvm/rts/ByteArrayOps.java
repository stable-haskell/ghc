// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteOrder;
import java.util.Arrays;

/**
 * Primop-facing ByteArray# / MutableByteArray# helpers (W1.13).
 * Word lanes are {@code long}; reference lanes are {@link ByteArray}.
 * Multi-byte accesses use {@link ByteArray#NATIVE_ORDER} (little-endian).
 */
public final class ByteArrayOps {
  private ByteArrayOps() {}

  public static ByteArray newByteArray(long nBytes) {
    return new ByteArray(checkSize(nBytes), false);
  }

  public static ByteArray newPinnedByteArray(long nBytes) {
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      return new ByteArray(checkSize(nBytes), true, 16L);
    }
    return new ByteArray(checkSize(nBytes), true);
  }

  public static ByteArray newAlignedPinnedByteArray(long nBytes, long align) {
    // GHC requires a power-of-two alignment. Its pinned allocator supplies at
    // least word alignment, so requests below the 64-bit word size normalize
    // to the existing 8-byte direct-storage minimum here as well.
    if (align <= 0 || (align & (align - 1L)) != 0L) {
      throw failAlign(align);
    }
    long effectiveAlignment = Math.max(8L, align);
    return new ByteArray(checkSize(nBytes), true, effectiveAlignment);
  }

  public static long isPinned(Object ba) {
    return isPinned(asBA(ba));
  }

  public static long isPinned(ByteArray ba) {
    return asBA(ba).isPinned() ? 1L : 0L;
  }

  public static long isWeaklyPinned(Object ba) {
    return isWeaklyPinned(asBA(ba));
  }

  public static long isWeaklyPinned(ByteArray ba) {
    return asBA(ba).isWeaklyPinned() ? 1L : 0L;
  }

  /**
   * Mutable contents address. See Note [W292 Pin-on-Demand Contents] in
   * {@link ByteArray}: an unpinned mutable array is pinned on demand (the
   * ordinary {@code pin()} transition under the Pin monitor) so the Addr
   * aliases canonical storage, matching real GHC's unconditional payload
   * address; frozen aliases still refuse before any pinning.
   */
  public static Addr mutableByteArrayContents(Object ba) {
    // See Note [Single-validation Object overloads].
    return asBA(ba).mutableContents();
  }

  public static Addr mutableByteArrayContents(ByteArray ba) {
    return asBA(ba).mutableContents();
  }

  /**
   * Frozen contents address; pins an unpinned frozen array on demand (see
   * Note [W294 Pin-on-Demand Immutable Contents] in {@link ByteArray}),
   * retaining the writable canonical Addr view. Mutable carriers refuse.
   */
  public static Addr byteArrayContents(Object ba) {
    // See Note [Single-validation Object overloads].
    return asBA(ba).immutableContents();
  }

  public static Addr byteArrayContents(ByteArray ba) {
    return asBA(ba).immutableContents();
  }

  public static void shrink(Object ba, long n) {
    shrink(asBA(ba), n);
  }

  public static void shrink(ByteArray ba, long n) {
    asBA(ba).shrink(checkSize(n));
  }

  public static ByteArray resize(Object ba, long n) {
    return resize(asBA(ba), n);
  }

  public static ByteArray resize(ByteArray ba, long n) {
    return asBA(ba).resize(checkSize(n));
  }

  public static ByteArray freeze(Object ba) {
    return freeze(asBA(ba));
  }

  public static ByteArray freeze(ByteArray ba) {
    return asBA(ba).freeze();
  }

  public static ByteArray thaw(Object ba) {
    return thaw(asBA(ba));
  }

  public static ByteArray thaw(ByteArray ba) {
    return asBA(ba).thaw();
  }

  public static long sizeof(Object ba) {
    return sizeof(asBA(ba));
  }

  public static long sizeof(ByteArray ba) {
    return asBA(ba).length();
  }

  public static void set(Object ba, long off, long len, long byteVal) {
    // See Note [Single-validation Object overloads].
    ByteArray a = asBA(ba);
    int o = checkSize(off);
    int n = checkSize(len);
    byte v = (byte) byteVal;
    // D-122: no zero-length shortcut on the checked path: negative and
    // past-end offsets refuse via checkSize/setRange exactly as unchecked.
    // The short/aligned words lane declines every doubt to setRange.
    if (!trySetWords(a, o, n, v)) {
      a.setRange(o, n, v);
    }
  }

  public static void set(ByteArray ba, long off, long len, long byteVal) {
    // D-122: no zero-length shortcut on the checked path: negative and
    // past-end offsets refuse via checkSize/setRange exactly as unchecked.
    ByteArray a = asBA(ba);
    int o = checkSize(off);
    int n = checkSize(len);
    byte v = (byte) byteVal;
    if (!trySetWords(a, o, n, v)) {
      a.setRange(o, n, v);
    }
  }

  public static void copy(
      Object src, long srcOff, Object dst, long dstOff, long n) {
    // See Note [Single-validation Object overloads].
    ByteArray s = asBA(src);
    ByteArray d = asBA(dst);
    refuseFrozenOverlap(s, srcOff, d, dstOff, n);
    int so = checkSize(srcOff);
    int doff = checkSize(dstOff);
    int nn = checkSize(n);
    if (!tryCopyWords(s, so, d, doff, nn)) {
      ByteArray.copy(s, so, d, doff, nn);
    }
  }

  public static void copy(
      ByteArray src, long srcOff, ByteArray dst, long dstOff, long n) {
    // B3-BULK: the typed overload arrives with proven carriers; validate
    // once into locals instead of re-probing per overlap/copy site (the
    // Object overload above already binds its own single validation).
    ByteArray s = asBA(src);
    ByteArray d = asBA(dst);
    refuseFrozenOverlap(s, srcOff, d, dstOff, n);
    int so = checkSize(srcOff);
    int doff = checkSize(dstOff);
    int nn = checkSize(n);
    if (!tryCopyWords(s, so, d, doff, nn)) {
      ByteArray.copy(s, so, d, doff, nn);
    }
  }

  /**
   * Checked-mode frozen-overlap refusal (D-122). The cheap overlap
   * precondition runs before the {@code ghcjvm.checkPrimBounds} property
   * read so the common disjoint/unfrozen copy pays no property lookup;
   * the property is still read live on every potentially-overlapping
   * call (runtime {@code System.setProperty} takes effect immediately,
   * exactly as before). Zero-length ranges never refuse here; the range
   * validation in the legacy lanes still runs on empty ranges.
   */
  private static void refuseFrozenOverlap(
      ByteArray s, long srcOff, ByteArray d, long dstOff, long n) {
    // W290-e14 exact guard: the subtraction overlap form never computes
    // off+n, so near-MAX offsets/lengths cannot wrap an end-exclusive sum
    // into a missed (or spurious) overlap verdict. Sizes outside the
    // int-checkable range fall through untouched: checkSize below refuses
    // them with the identical exception, so refusal precedence for every
    // checkable size is unchanged and no valid range is newly admitted.
    if (n > 0 && n <= Integer.MAX_VALUE
        && srcOff >= 0 && srcOff <= Integer.MAX_VALUE
        && dstOff >= 0 && dstOff <= Integer.MAX_VALUE
        && s.isFrozen() && s.sharesStorageWith(d)
        && srcOff - dstOff < n && dstOff - srcOff < n
        && Boolean.getBoolean("ghcjvm.checkPrimBounds")) {
      throw new IndexOutOfBoundsException("memcpy range overlap");
    }
  }

  public static long compare(
      Object a, long aOff, Object b, long bOff, long n) {
    // See Note [Single-validation Object overloads]: this validation order
    // (carrier, offset, carrier, offset, length) matches the previous
    // delegation exactly, so refusal precedence is unchanged.
    ByteArray aa = asBA(a);
    int ao = checkSize(aOff);
    ByteArray bb = asBA(b);
    int bo = checkSize(bOff);
    int nn = checkSize(n);
    // D-122: no zero-length shortcut on the checked path: negative and
    // past-end offsets refuse via checkSize/compare exactly as unchecked.
    // The short/aligned words lane declines every doubt to compare.
    long fast = tryCompareWords(aa, ao, bb, bo, nn);
    return fast != Long.MIN_VALUE ? fast : ByteArray.compare(aa, ao, bb, bo, nn);
  }

  public static long compare(
      ByteArray a, long aOff, ByteArray b, long bOff, long n) {
    // D-122: no zero-length shortcut on the checked path: negative and
    // past-end offsets refuse via checkSize/compare exactly as unchecked.
    ByteArray aa = asBA(a);
    int ao = checkSize(aOff);
    ByteArray bb = asBA(b);
    int bo = checkSize(bOff);
    int nn = checkSize(n);
    long fast = tryCompareWords(aa, ao, bb, bo, nn);
    return fast != Long.MIN_VALUE ? fast : ByteArray.compare(aa, ao, bb, bo, nn);
  }

  // --- short/aligned words[] fast lanes (copy/compare/set) ---
  //
  // Note [Short aligned words lanes]: bulk primops on short spans paid the
  // full segment machinery (cached heap-view fetch, slice/mismatch FFM
  // dispatch, Pin-monitor fallback probing) through ByteArray.copy/compare/
  // setRange even for an 8-byte aligned transfer between two plain heap
  // arrays. The lanes below serve only spans that are provably inside both
  // logical lengths on unpinned heap storage, inside the standard fast
  // epoch (enterFastEpoch/exitFastEpoch: pin()/shrink() drain in-epoch
  // regions before mutating, so words[] and the logical length snapshot
  // are stable for the bracketed transfer). Every doubt — pinned or lifted
  // storage (wordsIfUnpinned null), frozen destination, out-of-range span,
  // same-storage overlap on copy, big-endian host, over-long span — declines
  // to the exact legacy lane, which reproduces the precise fault or verdict.
  // Bounds are re-proven inside the epoch against length() before any byte
  // moves, so a racing shrink can never turn a decline into a stray write.
  // General lane dispatch only, no benchmark or symbol special-casing
  // (INV-QUAL-006); INV-RTS-004 untouched (same epoch discipline as the
  // segment fast lanes, no new ordering).

  /** Host word layout the byte-extraction lanes are defined against. */
  private static final boolean WORDS_LE_LANE =
      ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  /** Aligned copy/compare/set lane cap in bytes (longer spans: legacy). */
  private static final int SHORT_WORDS_MAX = 512;

  /**
   * Unaligned lane cap in bytes for copy/compare/set. W289-e14: the
   * unaligned lanes below now run word-at-a-time (head bytes to the
   * destination/peers' alignment, combined-word middle, scalar tail), so
   * medium spans up to the aligned cap stay in the epoch lane instead of
   * declining to the segment machinery for want of a byte loop.
   */
  private static final int SHORT_BYTES_MAX = 512;

  /** Decline sentinel for {@link #tryCompareWords} (verdicts are [-255,255]). */
  private static final long CMP_DECLINE = Long.MIN_VALUE;

  /**
   * W290-e14 exact span fit: {@code [off, off+len)} inside
   * {@code logicalLen}. Subtraction form only — {@code off + len} is never
   * formed, so a span ending at {@code Integer.MAX_VALUE} cannot wrap; the
   * {@code logicalLen - len < 0} case (len past the logical end) refuses
   * every non-negative off, including the zero-length end-exact case
   * staying admissible at {@code off == logicalLen}.
   */
  private static boolean spanFits(int off, int len, int logicalLen) {
    return len >= 0 && off >= 0 && off <= logicalLen - len;
  }

  /**
   * W290-e14 exact word-index fit: the word holding the last span byte
   * exists in {@code w}. The caller proves {@link #spanFits} first, so
   * {@code off + len - 1} is inside the logical length and cannot
   * overflow. Applied to every lane (aligned included): a short storage
   * array declines to the legacy lane instead of faulting mid-transfer
   * after earlier bytes/words already moved.
   */
  private static boolean lastWordFits(long[] w, int off, int len) {
    return len <= 0 || ((off + len - 1) >>> 3) < w.length;
  }

  /**
   * W290-e14 exact half-open range overlap for two spans of equal length
   * {@code n} whose fits are already proven (sums bounded by the logical
   * lengths, so the difference form cannot overflow).
   */
  private static boolean rangesOverlap(int aOff, int bOff, int n) {
    return aOff - bOff < n && bOff - aOff < n;
  }

  private static boolean tryCopyWords(ByteArray s, int so, ByteArray d, int doff, int n) {
    if (n <= 0 || n > SHORT_WORDS_MAX || !WORDS_LE_LANE || d.isFrozen()) {
      return false;
    }
    boolean aligned = ((so | doff | n) & 7) == 0;
    if (!aligned && n > SHORT_BYTES_MAX) {
      return false;
    }
    int slot = ByteArray.enterFastEpoch();
    if (slot < 0) {
      return false;
    }
    try {
      long[] sw = s.wordsIfUnpinned();
      long[] dw = d.wordsIfUnpinned();
      if (sw == null || dw == null) {
        return false;
      }
      // W290-e14: exact span fits first (subtraction form, no off+n), then
      // the same-storage overlap test in difference form (fits proven, so
      // no sum can overflow), then the last-word fit on every lane.
      if (!spanFits(so, n, s.length()) || !spanFits(doff, n, d.length())) {
        return false;
      }
      if (sw == dw && rangesOverlap(so, doff, n)) {
        return false; // same-storage overlap: legacy memmove owns it
      }
      // Combined-word loads read one word past a chunk's first word; the
      // last byte's word index bounds every such read (W289-e14), and the
      // aligned arraycopy/fill lanes now prove the same index up front
      // (W290-e14) instead of faulting on a short storage array.
      if (!lastWordFits(sw, so, n) || !lastWordFits(dw, doff, n)) {
        return false;
      }
      if (aligned) {
        System.arraycopy(sw, so >>> 3, dw, doff >>> 3, n >>> 3);
      } else {
        copyBytesWords(sw, so, dw, doff, n);
      }
      return true;
    } finally {
      ByteArray.exitFastEpoch(slot);
    }
  }

  /**
   * One little-endian word at an arbitrary byte offset. The caller proves
   * {@code off + 7} is inside the logical span (and the lane proves that
   * span's last word index is inside {@code w}), so the straddling second
   * word read is in bounds whenever the shift is non-zero.
   */
  private static long loadWordAt(long[] w, int off) {
    int sh = (off & 7) << 3;
    long lo = w[off >>> 3] >>> sh;
    return sh == 0 ? lo : lo | (w[(off >>> 3) + 1] << (64 - sh));
  }

  /** Extract the {@code k}-th byte (0 = lowest address, LE) of a word. */
  private static long wordByte(long w, int k) {
    return (w >>> (k << 3)) & 0xFFL;
  }

  /**
   * W289-e14 unaligned copy: scalar head bytes align the destination,
   * then one combined-word load + one aligned word store per 8 bytes,
   * then a scalar tail. Same-storage overlap already declined to legacy
   * memmove, and both spans are length-proven inside the epoch, so the
   * word stores touch exactly the proven destination words.
   */
  private static void copyBytesWords(long[] sw, int so, long[] dw, int doff, int n) {
    int done = 0;
    while (done < n && ((doff + done) & 7) != 0) {
      int si = so + done;
      int di = doff + done;
      int sh = (di & 7) << 3;
      long b = (sw[si >>> 3] >>> ((si & 7) << 3)) & 0xFFL;
      dw[di >>> 3] = (dw[di >>> 3] & ~(0xFFL << sh)) | (b << sh);
      done++;
    }
    while (n - done >= 8) {
      int di = doff + done;
      dw[di >>> 3] = loadWordAt(sw, so + done);
      done += 8;
    }
    while (done < n) {
      int si = so + done;
      int di = doff + done;
      int sh = (di & 7) << 3;
      long b = (sw[si >>> 3] >>> ((si & 7) << 3)) & 0xFFL;
      dw[di >>> 3] = (dw[di >>> 3] & ~(0xFFL << sh)) | (b << sh);
      done++;
    }
  }

  private static long tryCompareWords(ByteArray a, int ao, ByteArray b, int bo, int n) {
    if (n < 0 || n > SHORT_WORDS_MAX || !WORDS_LE_LANE) {
      return CMP_DECLINE;
    }
    boolean aligned = ((ao | bo | n) & 7) == 0;
    if (!aligned && n > SHORT_BYTES_MAX) {
      return CMP_DECLINE;
    }
    int slot = ByteArray.enterFastEpoch();
    if (slot < 0) {
      return CMP_DECLINE;
    }
    try {
      long[] aw = a.wordsIfUnpinned();
      long[] bw = b.wordsIfUnpinned();
      if (aw == null || bw == null) {
        return CMP_DECLINE;
      }
      // n == 0 keeps the legacy range refusal: end-exact OK, past-end and
      // negative (already checkSize-refused) decline to compare's throw.
      // W290-e14: exact span fits in subtraction form (no off+n formed).
      if (!spanFits(ao, n, a.length()) || !spanFits(bo, n, b.length())) {
        return CMP_DECLINE;
      }
      if (n == 0 || (a == b && ao == bo)) {
        return 0L;
      }
      // W289-e14/W290-e14: bound every combined-word straddle (and the
      // aligned word loads) by the last byte's word index on each side,
      // or decline to the exact legacy compare.
      if (!lastWordFits(aw, ao, n) || !lastWordFits(bw, bo, n)) {
        return CMP_DECLINE;
      }
      if (aligned) {
        int words = n >>> 3;
        int ai = ao >>> 3;
        int bi = bo >>> 3;
        for (int i = 0; i < words; i++) {
          long x = aw[ai + i];
          long y = bw[bi + i];
          if (x != y) {
            // LE: the lowest differing byte is the trailing-zero byte of
            // the xor; its unsigned difference decides the order (the
            // pre-w289 inner extraction loop reached the same byte).
            int k = Long.numberOfTrailingZeros(x ^ y) >>> 3;
            return wordByte(x, k) - wordByte(y, k);
          }
        }
        return 0L;
      }
      // W289-e14 unaligned compare: scalar head aligns the left span,
      // combined-word middle (either side may straddle), scalar tail.
      int i = 0;
      while (i < n && ((ao + i) & 7) != 0) {
        int ai2 = ao + i;
        int bi2 = bo + i;
        long xb = (aw[ai2 >>> 3] >>> ((ai2 & 7) << 3)) & 0xFFL;
        long yb = (bw[bi2 >>> 3] >>> ((bi2 & 7) << 3)) & 0xFFL;
        if (xb != yb) {
          return xb - yb;
        }
        i++;
      }
      while (n - i >= 8) {
        long x = loadWordAt(aw, ao + i);
        long y = loadWordAt(bw, bo + i);
        if (x != y) {
          int k = Long.numberOfTrailingZeros(x ^ y) >>> 3;
          return wordByte(x, k) - wordByte(y, k);
        }
        i += 8;
      }
      while (i < n) {
        int ai2 = ao + i;
        int bi2 = bo + i;
        long xb = (aw[ai2 >>> 3] >>> ((ai2 & 7) << 3)) & 0xFFL;
        long yb = (bw[bi2 >>> 3] >>> ((bi2 & 7) << 3)) & 0xFFL;
        if (xb != yb) {
          return xb - yb;
        }
        i++;
      }
      return 0L;
    } finally {
      ByteArray.exitFastEpoch(slot);
    }
  }

  private static boolean trySetWords(ByteArray a, int off, int len, byte v) {
    if (len <= 0 || len > SHORT_WORDS_MAX || !WORDS_LE_LANE || a.isFrozen()) {
      return false;
    }
    boolean aligned = ((off | len) & 7) == 0;
    if (!aligned && len > SHORT_BYTES_MAX) {
      return false;
    }
    int slot = ByteArray.enterFastEpoch();
    if (slot < 0) {
      return false;
    }
    try {
      long[] w = a.wordsIfUnpinned();
      // W290-e14: exact span fit plus the same last-word fit the copy and
      // compare lanes prove; the unaligned head/tail scalar stores and
      // the aligned fill bounds all index through the last span word, so
      // a short storage array declines before any byte is stored.
      if (w == null || !spanFits(off, len, a.length()) || !lastWordFits(w, off, len)) {
        return false;
      }
      long broadcast = (v & 0xFFL) * 0x0101010101010101L;
      // W291-e05: the span fit above (subtraction form) proves
      // off <= logicalLen - len, so this single end formation is inside
      // the logical length and cannot wrap; every lane below consumes
      // this one proven end instead of re-forming off + len per bound.
      int end = off + len;
      if (aligned) {
        Arrays.fill(w, off >>> 3, end >>> 3, broadcast);
      } else {
        // W289-e14 unaligned set: scalar head to the next word boundary,
        // one broadcast fill over the aligned middle words, scalar tail.
        // Fill bounds are word-aligned inside the proven [off, end)
        // span, so no byte outside the span is touched.
        long bv = v & 0xFFL;
        int headEnd = Math.min(end, (off + 7) & ~7);
        for (int di = off; di < headEnd; di++) {
          int sh = (di & 7) << 3;
          w[di >>> 3] = (w[di >>> 3] & ~(0xFFL << sh)) | (bv << sh);
        }
        int alignedEnd = end & ~7;
        if (headEnd < alignedEnd) {
          Arrays.fill(w, headEnd >>> 3, alignedEnd >>> 3, broadcast);
        }
        for (int di = Math.max(headEnd, alignedEnd); di < end; di++) {
          int sh = (di & 7) << 3;
          w[di >>> 3] = (w[di >>> 3] & ~(0xFFL << sh)) | (bv << sh);
        }
      }
      return true;
    } finally {
      ByteArray.exitFastEpoch(slot);
    }
  }

  // --- byte index (Word8 / Int8 / Char as byte) ---

  public static long indexWord8(Object ba, long i) {
    return indexWord8(asBA(ba), i);
  }

  /**
   * W21-5: counted-loop-hoisted byte read over a preheader-hoisted {@link
   * ByteArray.CountedLoopView}. Fast lane: the folded {@code
   * countedLoopSingleCap} guard plus view bounds prove the {@code words[]}
   * shift/mask lane exact with zero volatile reads. Any doubt (a hoisted
   * view from another array, a pinned view, an out-of-range index) falls
   * through to the exact legacy {@link #indexWord8(ByteArray, long)} body,
   * preserving bounds diagnostics bit-for-bit.
   */
  public static long indexWord8Hoisted(Object ba, ByteArray.CountedLoopView v, long i) {
    ByteArray a = asBA(ba);
    if (v != null && v.words != null && ByteArray.countedLoopSingleCap(v)
        && i >= 0 && i < (long) v.length) {
      int ii = (int) i;
      // W291-e05 exact word-index fit: the logical-length check above
      // bounds i by v.length, but a view whose words[] is truncated
      // w.r.t. that length (stale or hand-assembled views) must decline
      // to the legacy lane instead of faulting mid-word on ii >>> 3.
      // The fit is the same last-word index the bulk SWAR lanes prove
      // (see lastWordFits); every in-range genuine view satisfies it.
      if ((ii >>> 3) < v.words.length) {
        return (v.words[ii >>> 3] >>> ((ii & 7) << 3)) & 0xFFL;
      }
    }
    return indexWord8(a, i);
  }

  public static long indexWord8(ByteArray ba, long i) {
    return asBA(ba).readInt8(checkSize(i)) & 0xffL;
  }

  public static long indexInt8(Object ba, long i) {
    return indexInt8(asBA(ba), i);
  }

  public static long indexInt8(ByteArray ba, long i) {
    return asBA(ba).readInt8(checkSize(i));
  }

  public static void writeWord8(Object ba, long i, long v) {
    writeWord8(asBA(ba), i, v);
  }

  /**
   * W21-5: counted-loop-hoisted byte write over a preheader-hoisted {@link
   * ByteArray.CountedLoopView}. Fast lane mirrors {@link
   * #indexWord8Hoisted(Object, ByteArray.CountedLoopView, long)} (plus a
   * frozen check, since frozen stores refuse); any doubt falls through to
   * the exact legacy {@link #writeWord8(ByteArray, long, long)} body.
   */
  public static void writeWord8Hoisted(
      Object ba, ByteArray.CountedLoopView v, long i, long val) {
    ByteArray a = asBA(ba);
    if (v != null && v.words != null && !a.isFrozen() && ByteArray.countedLoopSingleCap(v)
        && i >= 0 && i < (long) v.length) {
      int ii = (int) i;
      // W291-e05 exact word-index fit, mirroring indexWord8Hoisted: a
      // truncated-words view declines to the legacy store below (which
      // reproduces the precise bounds fault or success) instead of
      // faulting on the shift/mask lane after the length check passed.
      if ((ii >>> 3) < v.words.length) {
        int sh = (ii & 7) << 3;
        long mask = 0xFFL << sh;
        v.words[ii >>> 3] = (v.words[ii >>> 3] & ~mask) | ((val & 0xFFL) << sh);
        return;
      }
    }
    writeWord8(a, i, val);
  }

  public static void writeWord8(ByteArray ba, long i, long v) {
    asBA(ba).writeInt8(checkSize(i), (byte) v);
  }

  /**
   * Finite guarded counted byte-store strip: the per-element body
   * {@code writeWord8Array#(ba, i, wordToWord8#(int2Word#(ds)))} with
   * {@code t = i + seed}, {@code r = t `remInt#` divisor} (truncated) and
   * {@code ds = r == 0 ? 0 : r + (t < 0 ? (-1 &amp; divisor) : 0)}, for
   * {@code i} in {@code [lo, hi)}, run as one epoch-bracketed loop instead
   * of one dispatcher bounce per element.
   *
   * <p>Returns 0 (decline: no store, no gate consumed, {@code out}
   * untouched; the caller falls through to the untouched eager body),
   * 1 (completed every store through {@code hi - 1}, every gate granted;
   * {@code out[0] = hi}), 2 (a post-store bounded-tail gate refused
   * after a store; {@code out[0]} is the next index after the last
   * completed store, so the caller commits it and bails exactly like
   * the eager wide-self bail -- {@code applyWordVoid(self, next)} --
   * never resuming the loop head, whose prefix lacks the post-store
   * legs), or 3 (stopped before storing {@code out[0]}: a pre-store
   * evaluated-Con leg refused at {@code out[0] > lo}, or the finite
   * chunk cap was reached with every granted store complete; the
   * caller commits it and resumes the eager body there, which re-pays
   * the read-only pre-store legs for that element and owns its exact
   * force/bounce -- no element is stored twice or skipped, and no
   * charged grant is paid twice). Every element pays the exact eager
   * gates: the pre-store evaluated-Con legs (raised, debug stepping,
   * poll word, direct-force gate) and, after its store, the bounded-tail
   * legs (fuel &gt; 1, checking, poll word, raised, delivering, alloc
   * limit, debug stepping, then {@code tryEnterBoundedTail}), including
   * the final element -- no grant is skipped or minted. Stores are
   * exact-width single-byte segment stores inside one fast epoch
   * (released in {@code finally} on every path, including gate refusal
   * and decline); no whole-word {@code words[]} read-modify-write is
   * used, and nothing inside the epoch blocks: the section itself
   * lives in {@code ByteArray.writeWord8StripChunk} (the segment view
   * never escapes that class), the full direct-force gate is hoisted
   * before entry, the per-element pre-store recheck is the lock-free
   * {@code directForceGateClosedNoLock} twin (fail-closed when the
   * lock-backed pending-async probe would be owed), the length is the
   * owner's in-epoch-immutable length word, and the chunk cap bounds
   * the section even against a concurrent pin/shrink drain.
   * Only a positive divisor is admitted: the adjust formula is the
   * Euclidean {@code mod} shape only for {@code divisor > 0}. Any
   * other doubt -- null arguments, non-positive divisor, empty or
   * inverted span, span outside the logical length, frozen or pinned
   * storage, a dead epoch guard, or a seed carrier that is not already
   * an evaluated {@code I#} Con (never forced here) -- declines with
   * status 0 before any store or gate, so the eager body reproduces
   * its exact fault, force, or bounce. The span is finite by
   * construction ({@code hi}, the chunk cap) and by fuel/tail-budget
   * consumption, so no Java frame ever recurses (INV-STACK-001/004).
   */
  public static long writeWord8Strip(
      Fiber f, Object ba, Object seedCarrier, long lo, long hi, long divisor,
      long[] out) {
    if (f == null || !(ba instanceof ByteArray a) || seedCarrier == null
        || out == null || out.length < 1 || divisor <= 0L
        || lo < 0L || hi <= lo || a.isFrozen()) {
      return 0L;
    }
    Object seedRaw = Thunk.unwrapIfCon(seedCarrier);
    if (!(seedRaw instanceof Con.W1 seed) || seed.info == null
        || !seed.info.isIntLikeCon) {
      return 0L;
    }
    long seedWord = seed.word(0);
    // The full direct-force gate (including its lock-backed
    // pending-async probe) is hoisted before the epoch: nothing that
    // can park runs inside the epoch section, which re-reads only
    // lock-free legs per element (ByteArray.writeWord8StripChunk).
    // A closed gate here declines exactly like the first element's
    // pre-store leg did (status 0, untouched).
    if (Thunk.directForceGateClosed(f)) {
      return 0L;
    }
    return a.writeWord8StripChunk(f, lo, hi, divisor, seedWord, out);
  }

  public static void writeInt8(Object ba, long i, long v) {
    writeInt8(asBA(ba), i, v);
  }

  public static void writeInt8(ByteArray ba, long i, long v) {
    asBA(ba).writeInt8(checkSize(i), (byte) v);
  }

  // --- element-indexed widths (index in elements) ---

  public static long indexWord16(Object ba, long i) {
    return indexWord16(asBA(ba), i);
  }

  public static long indexWord16(ByteArray ba, long i) {
    return asBA(ba).readInt16(elem(i, 2)) & 0xffffL;
  }

  public static long indexInt16(Object ba, long i) {
    return indexInt16(asBA(ba), i);
  }

  public static long indexInt16(ByteArray ba, long i) {
    return asBA(ba).readInt16(elem(i, 2));
  }

  public static void writeWord16(Object ba, long i, long v) {
    writeWord16(asBA(ba), i, v);
  }

  public static void writeWord16(ByteArray ba, long i, long v) {
    asBA(ba).writeInt16(elem(i, 2), (short) v);
  }

  public static void writeInt16(Object ba, long i, long v) {
    writeInt16(asBA(ba), i, v);
  }

  public static void writeInt16(ByteArray ba, long i, long v) {
    asBA(ba).writeInt16(elem(i, 2), (short) v);
  }

  public static long indexWord32(Object ba, long i) {
    return indexWord32(asBA(ba), i);
  }

  public static long indexWord32(ByteArray ba, long i) {
    return asBA(ba).readInt32(elem(i, 4)) & 0xffffffffL;
  }

  public static long indexInt32(Object ba, long i) {
    return indexInt32(asBA(ba), i);
  }

  public static long indexInt32(ByteArray ba, long i) {
    return asBA(ba).readInt32(elem(i, 4));
  }

  public static void writeWord32(Object ba, long i, long v) {
    writeWord32(asBA(ba), i, v);
  }

  public static void writeWord32(ByteArray ba, long i, long v) {
    asBA(ba).writeInt32(elem(i, 4), (int) v);
  }

  public static void writeInt32(Object ba, long i, long v) {
    writeInt32(asBA(ba), i, v);
  }

  public static void writeInt32(ByteArray ba, long i, long v) {
    asBA(ba).writeInt32(elem(i, 4), (int) v);
  }

  public static long indexWord64(Object ba, long i) {
    return indexWord64(asBA(ba), i);
  }

  public static long indexWord64(ByteArray ba, long i) {
    return asBA(ba).readInt64(elem(i, 8));
  }

  public static long indexInt64(Object ba, long i) {
    return indexInt64(asBA(ba), i);
  }

  public static long indexInt64(ByteArray ba, long i) {
    return asBA(ba).readInt64(elem(i, 8));
  }

  public static void writeWord64(Object ba, long i, long v) {
    writeWord64(asBA(ba), i, v);
  }

  public static void writeWord64(ByteArray ba, long i, long v) {
    asBA(ba).writeInt64(elem(i, 8), v);
  }

  public static void writeInt64(Object ba, long i, long v) {
    writeInt64(asBA(ba), i, v);
  }

  public static void writeInt64(ByteArray ba, long i, long v) {
    asBA(ba).writeInt64(elem(i, 8), v);
  }

  public static long indexWord(Object ba, long i) {
    return indexWord(asBA(ba), i);
  }

  public static long indexWord(ByteArray ba, long i) {
    return indexWord64(ba, i);
  }

  public static long indexInt(Object ba, long i) {
    return indexInt(asBA(ba), i);
  }

  public static long indexInt(ByteArray ba, long i) {
    return indexInt64(ba, i);
  }

  public static void writeWord(Object ba, long i, long v) {
    writeWord(asBA(ba), i, v);
  }

  public static void writeWord(ByteArray ba, long i, long v) {
    writeWord64(ba, i, v);
  }

  public static void writeInt(Object ba, long i, long v) {
    writeInt(asBA(ba), i, v);
  }

  public static void writeInt(ByteArray ba, long i, long v) {
    writeInt64(ba, i, v);
  }

  public static long indexFloatBits(Object ba, long i) {
    return indexFloatBits(asBA(ba), i);
  }

  public static long indexFloatBits(ByteArray ba, long i) {
    return Float.floatToRawIntBits(asBA(ba).readFloat(elem(i, 4))) & 0xffffffffL;
  }

  public static void writeFloatBits(Object ba, long i, long bits) {
    writeFloatBits(asBA(ba), i, bits);
  }

  public static void writeFloatBits(ByteArray ba, long i, long bits) {
    asBA(ba).writeFloat(elem(i, 4), Float.intBitsToFloat((int) bits));
  }

  public static long indexDoubleBits(Object ba, long i) {
    return indexDoubleBits(asBA(ba), i);
  }

  public static long indexDoubleBits(ByteArray ba, long i) {
    return Double.doubleToRawLongBits(asBA(ba).readDouble(elem(i, 8)));
  }

  public static void writeDoubleBits(Object ba, long i, long bits) {
    writeDoubleBits(asBA(ba), i, bits);
  }

  public static void writeDoubleBits(ByteArray ba, long i, long bits) {
    asBA(ba).writeDouble(elem(i, 8), Double.longBitsToDouble(bits));
  }

  public static long indexChar(Object ba, long i) {
    return indexChar(asBA(ba), i);
  }

  public static long indexChar(ByteArray ba, long i) {
    // GHC CharArray# / indexCharArray#: 1-byte Latin-1 element (WideChar is 4).
    return indexWord8(ba, i);
  }

  public static void writeChar(Object ba, long i, long v) {
    writeChar(asBA(ba), i, v);
  }

  public static void writeChar(ByteArray ba, long i, long v) {
    writeWord8(ba, i, v);
  }

  public static long indexWideChar(Object ba, long i) {
    return indexWideChar(asBA(ba), i);
  }

  public static long indexWideChar(ByteArray ba, long i) {
    return indexWord32(ba, i);
  }

  public static void writeWideChar(Object ba, long i, long v) {
    writeWideChar(asBA(ba), i, v);
  }

  public static void writeWideChar(ByteArray ba, long i, long v) {
    writeWord32(ba, i, v);
  }

  // --- Word8ArrayAs* (byte offset) ---

  public static long asWord16(Object ba, long off) {
    return asWord16(asBA(ba), off);
  }

  public static long asWord16(ByteArray ba, long off) {
    return asBA(ba).readInt16(checkSize(off)) & 0xffffL;
  }

  public static long asInt16(Object ba, long off) {
    return asInt16(asBA(ba), off);
  }

  public static long asInt16(ByteArray ba, long off) {
    return asBA(ba).readInt16(checkSize(off));
  }

  public static void writeAsWord16(Object ba, long off, long v) {
    writeAsWord16(asBA(ba), off, v);
  }

  public static void writeAsWord16(ByteArray ba, long off, long v) {
    asBA(ba).writeInt16(checkSize(off), (short) v);
  }

  public static void writeAsInt16(Object ba, long off, long v) {
    writeAsInt16(asBA(ba), off, v);
  }

  public static void writeAsInt16(ByteArray ba, long off, long v) {
    asBA(ba).writeInt16(checkSize(off), (short) v);
  }

  public static long asWord32(Object ba, long off) {
    return asWord32(asBA(ba), off);
  }

  public static long asWord32(ByteArray ba, long off) {
    return asBA(ba).readInt32(checkSize(off)) & 0xffffffffL;
  }

  public static long asInt32(Object ba, long off) {
    return asInt32(asBA(ba), off);
  }

  public static long asInt32(ByteArray ba, long off) {
    return asBA(ba).readInt32(checkSize(off));
  }

  public static void writeAsWord32(Object ba, long off, long v) {
    writeAsWord32(asBA(ba), off, v);
  }

  public static void writeAsWord32(ByteArray ba, long off, long v) {
    asBA(ba).writeInt32(checkSize(off), (int) v);
  }

  public static void writeAsInt32(Object ba, long off, long v) {
    writeAsInt32(asBA(ba), off, v);
  }

  public static void writeAsInt32(ByteArray ba, long off, long v) {
    asBA(ba).writeInt32(checkSize(off), (int) v);
  }

  public static long asWord64(Object ba, long off) {
    return asWord64(asBA(ba), off);
  }

  public static long asWord64(ByteArray ba, long off) {
    return asBA(ba).readInt64(checkSize(off));
  }

  public static long asInt64(Object ba, long off) {
    return asInt64(asBA(ba), off);
  }

  public static long asInt64(ByteArray ba, long off) {
    return asBA(ba).readInt64(checkSize(off));
  }

  public static void writeAsWord64(Object ba, long off, long v) {
    writeAsWord64(asBA(ba), off, v);
  }

  public static void writeAsWord64(ByteArray ba, long off, long v) {
    asBA(ba).writeInt64(checkSize(off), v);
  }

  public static void writeAsInt64(Object ba, long off, long v) {
    writeAsInt64(asBA(ba), off, v);
  }

  public static void writeAsInt64(ByteArray ba, long off, long v) {
    asBA(ba).writeInt64(checkSize(off), v);
  }

  public static long asWord(Object ba, long off) {
    return asWord(asBA(ba), off);
  }

  public static long asWord(ByteArray ba, long off) {
    return asWord64(ba, off);
  }

  public static long asInt(Object ba, long off) {
    return asInt(asBA(ba), off);
  }

  public static long asInt(ByteArray ba, long off) {
    return asInt64(ba, off);
  }

  public static void writeAsWord(Object ba, long off, long v) {
    writeAsWord(asBA(ba), off, v);
  }

  public static void writeAsWord(ByteArray ba, long off, long v) {
    writeAsWord64(ba, off, v);
  }

  public static void writeAsInt(Object ba, long off, long v) {
    writeAsInt(asBA(ba), off, v);
  }

  public static void writeAsInt(ByteArray ba, long off, long v) {
    writeAsInt64(ba, off, v);
  }

  public static long asFloatBits(Object ba, long off) {
    return asFloatBits(asBA(ba), off);
  }

  public static long asFloatBits(ByteArray ba, long off) {
    return Float.floatToRawIntBits(asBA(ba).readFloat(checkSize(off))) & 0xffffffffL;
  }

  public static void writeAsFloatBits(Object ba, long off, long bits) {
    writeAsFloatBits(asBA(ba), off, bits);
  }

  public static void writeAsFloatBits(ByteArray ba, long off, long bits) {
    asBA(ba).writeFloat(checkSize(off), Float.intBitsToFloat((int) bits));
  }

  public static long asDoubleBits(Object ba, long off) {
    return asDoubleBits(asBA(ba), off);
  }

  public static long asDoubleBits(ByteArray ba, long off) {
    return Double.doubleToRawLongBits(asBA(ba).readDouble(checkSize(off)));
  }

  public static void writeAsDoubleBits(Object ba, long off, long bits) {
    writeAsDoubleBits(asBA(ba), off, bits);
  }

  public static void writeAsDoubleBits(ByteArray ba, long off, long bits) {
    asBA(ba).writeDouble(checkSize(off), Double.longBitsToDouble(bits));
  }

  public static long asChar(Object ba, long off) {
    return asChar(asBA(ba), off);
  }

  public static long asChar(ByteArray ba, long off) {
    // Word8ArrayAsChar#: 1-byte read at a byte offset (zero-extended).
    return indexWord8(ba, off);
  }

  public static void writeAsChar(Object ba, long off, long v) {
    writeAsChar(asBA(ba), off, v);
  }

  public static void writeAsChar(ByteArray ba, long off, long v) {
    writeWord8(ba, off, v);
  }

  public static long asWideChar(Object ba, long off) {
    return asWideChar(asBA(ba), off);
  }

  public static long asWideChar(ByteArray ba, long off) {
    return asWord32(ba, off);
  }

  public static void writeAsWideChar(Object ba, long off, long v) {
    writeAsWideChar(asBA(ba), off, v);
  }

  public static void writeAsWideChar(ByteArray ba, long off, long v) {
    writeAsWord32(ba, off, v);
  }

  // --- byte search (scanByte / elemIndex seam; D2b SWAR fast paths) ---

  /**
   * Offset of the first {@code needle} byte in {@code [off, off + len)},
   * or {@code -1} when absent. The low 8 bits of {@code needle} select the
   * lane. Out-of-logical ranges fault exactly like the other range-checked
   * ops; frozen sources read identically.
   */
  public static long elemIndex(Object ba, long off, long len, long needle) {
    // See Note [Single-validation Object overloads].
    ByteArray a = asBA(ba);
    return a.elemIndex(checkSize(off), checkSize(len), (byte) needle);
  }

  public static long elemIndex(ByteArray ba, long off, long len, long needle) {
    return asBA(ba).elemIndex(checkSize(off), checkSize(len), (byte) needle);
  }

  private static ByteArray asBA(Object o) {
    if (!(o instanceof ByteArray ba)) {
      throw failNotByteArray(o);
    }
    return ba;
  }

  /**
   * R-8 / AR-7: out-of-int sizes fault with {@link ArithmeticException}.
   * W278: branch form instead of try/catch around an exact-conversion call
   * (paid up to 3x per bulk copy/compare entry); the cold {@link #failSize}
   * helper preserves the exact exception classes and messages (negative
   * gets {@link IndexOutOfBoundsException}, above-int gets {@link
   * ArithmeticException}, both {@code "size " + n}).
   */
  private static int checkSize(long n) {
    if (n >= 0 && n <= Integer.MAX_VALUE) {
      return (int) n;
    }
    throw failSize(n);
  }

  /** Cold size refusal behind {@link #checkSize} (never on a hot lane). */
  private static RuntimeException failSize(long n) {
    return n < 0 ? failSizeRange(n) : failSizeOverflow(n);
  }

  // Note [B3 Primops-CAS Inline Budget]: cold refusal builders for the
  // hottest validation lanes. asBA/checkSize/elem inline into nearly every
  // entry above, so their refusal concatenations live out of line here and
  // the hot lanes carry zero invokedynamic string concatenation. Messages
  // byte-identical to the pre-B3 inline strings.

  private static IllegalArgumentException failAlign(long align) {
    return new IllegalArgumentException("align " + align);
  }

  private static IllegalArgumentException failNotByteArray(Object o) {
    return new IllegalArgumentException("not a ByteArray: " + o);
  }

  private static IndexOutOfBoundsException failSizeRange(long n) {
    return new IndexOutOfBoundsException("size " + n);
  }

  private static ArithmeticException failSizeOverflow(long n) {
    return new ArithmeticException("size " + n);
  }

  private static IndexOutOfBoundsException failIndexWidthOverflow(long i, int width) {
    return new IndexOutOfBoundsException("index*width overflow: " + i + "*" + width);
  }

  // --- word/32/64 atomics (ADR 0022 D4; element-indexed lanes) ---
  //
  // Note [Single-validation Object overloads]: the primop handlers call the
  // Object overloads, so generated-code-called Object overloads carry the
  // full lane body behind exactly one asBA validation (the pre-fix shape
  // delegated to the typed overload, paying a second validation per call
  // that C2 does not fold away on the hot path: ~2.3 ns/op measured on the
  // word-atomic lanes). The typed overloads keep their own validation
  // untouched, so direct typed callers observe byte-identical behavior
  // including exception order (validation first, then index, then the lane
  // bounds inside ByteArray). casInt32 shares its W29AN cover body through
  // the private casInt32Impl (single maintenance point for the cover-spin
  // logic) instead of duplicating it per overload; the contents lanes
  // inline their one-line bodies for the same single-validation reason.
  // The non-atomic bulk Object overloads (set/copy/compare/elemIndex) use
  // the same shape: validate once into locals, then run the exact lane
  // body (the copy overlap probe reads the cached locals, so the branch
  // costs no repeat validation; compare keeps the previous
  // carrier/offset/carrier/offset/length refusal order). Fail-closed
  // behavior is unchanged: identical carriers, identical conversions, and
  // identical ByteArray lane calls, only without the duplicate validation.
  // INV-RTS-004: validation placement only, no ordering change — every lane
  // below keeps its exact acquire/release/volatile discipline.
  // See Note [Atomic seqlock fast lane] in ByteArray: lock-free dispatch
  // with zero locked RMWs and zero EPOCH enrollment on the fast lanes.

  public static long atomicReadWord(Object ba, long i) {
    return asBA(ba).atomicReadWord(elem(i, 8));
  }

  public static long atomicReadWord(ByteArray ba, long i) {
    return asBA(ba).atomicReadWord(elem(i, 8));
  }

  public static void atomicWriteWord(Object ba, long i, long v) {
    asBA(ba).atomicWriteWord(elem(i, 8), v);
  }

  public static void atomicWriteWord(ByteArray ba, long i, long v) {
    asBA(ba).atomicWriteWord(elem(i, 8), v);
  }

  public static long casWord(Object ba, long i, long expected, long desired) {
    return asBA(ba).casWord(elem(i, 8), expected, desired);
  }

  public static long casWord(ByteArray ba, long i, long expected, long desired) {
    return asBA(ba).casWord(elem(i, 8), expected, desired);
  }

  /**
   * 32-bit CAS: low 32 bits of {@code expected}/{@code desired} select the
   * lane value; the witness returns sign-extended to {@code long}.
   */
  public static long casInt32(Object ba, long i, long expected, long desired) {
    // See Note [Single-validation Object overloads].
    return casInt32Impl(asBA(ba), i, expected, desired);
  }

  /**
   * W29AN: bounded cover spins before the exact locked path serializes a
   * hot high-half contention miss.
   */
  private static final int CAS_INT32_COVER_SPIN = 8;

  /**
   * W29AN: monitor-free 32-bit CAS cover through the 64-bit word lane.
   *
   * <p>The int lane at element {@code i} (byte offset {@code o = 4*i}) sits
   * in the aligned 64-bit word {@code w = o & ~7} at shift {@code (o & 7) *
   * 8} (little-endian, matching the words[] lane). The CAS runs as a
   * neighbor-preserving word cover with bounded retries, so uncontended
   * cells pay volatile array ops instead of the Pin monitor plus gate plus
   * segment dispatch. (See Note [Single-guard int32 cover] in ByteArray.)
   *
   * <p>Linearizable for the int lane: each winning cover CAS is the lane's
   * linearization point (neighbors preserved bit-for-bit), and each observed
   * lane mismatch returns the current lane witness without storing, exactly
   * like the locked path. Any refusal from the wider cover span (frozen,
   * out-of-bounds on a sub-word array, lifted intersection) falls back to
   * the exact 4-byte locked path below, which reproduces the precise fault
   * or success — observable behavior is identical, including the
   * sign-extended witness.
   *
   * <p>INV-RTS-004: the cover uses the same volatile word VarHandles as the
   * word lanes. Coherence with borrowed Addr atomics holds: the
   * monitor-free word lane only applies when no native view exists (pin is
   * null), and any pinned or aliased cell runs the exact gated path here or
   * inside the cover word ops.
   */
  public static long casInt32(ByteArray ba, long i, long expected, long desired) {
    // See Note [Single-validation Object overloads].
    return casInt32Impl(asBA(ba), i, expected, desired);
  }

  /*
   * Note [W160 CAS Cover Single Offset]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The element offset is computed once up front and shared by the cover
   * attempt and the exact-path fallback. The pre-fix shape recomputed
   * {@code elem(i, 4)} in the fallback after a cover miss, paying a second
   * multiply-and-range-check on exactly the slow trajectory (contended
   * high-half spins, pinned/frozen/sub-word fallbacks) that the cover
   * exists to keep cheap. Overflow faults surface identically either way:
   * the old try-block computation threw them into the broad catch, whose
   * fallback recomputed and re-threw the same fault; the hoisted
   * computation throws the same fault before the try. The broad catch
   * still keeps any cover-internal defect fail-safe via the exact path,
   * never a miscompilation. Ordering is untouched (validation placement
   * only, no barrier added or removed — INV-RTS-004).
   */
  /**
   * Shared int32 CAS body behind both overloads (single maintenance point
   * for the cover-spin logic). Callers validate exactly once; {@code a} is
   * already proven non-null here. See Note [W160 CAS Cover Single Offset].
   */
  private static long casInt32Impl(ByteArray a, long i, long expected, long desired) {
    int o = elem(i, 4);
    try {
      return a.casInt32Cover(o, (int) expected, (int) desired, CAS_INT32_COVER_SPIN);
    } catch (RuntimeException coverMiss) {
      // Fall through to the exact path, which reproduces the precise fault.
      // The single-guard cover throws only its stateless CoverDoubt on
      // doubt; catching broadly here also keeps any cover-internal defect
      // fail-safe (the exact path, never a miscompilation).
    }
    return a.casInt32(o, (int) expected, (int) desired);
  }

  public static long casInt64(Object ba, long i, long expected, long desired) {
    return asBA(ba).casInt64(elem(i, 8), expected, desired);
  }

  public static long casInt64(ByteArray ba, long i, long expected, long desired) {
    return asBA(ba).casInt64(elem(i, 8), expected, desired);
  }

  public static long fetchAddWord(Object ba, long i, long v) {
    return asBA(ba).fetchAddWord(elem(i, 8), v);
  }

  public static long fetchAddWord(ByteArray ba, long i, long v) {
    return asBA(ba).fetchAddWord(elem(i, 8), v);
  }

  public static long fetchSubWord(Object ba, long i, long v) {
    return asBA(ba).fetchSubWord(elem(i, 8), v);
  }

  public static long fetchSubWord(ByteArray ba, long i, long v) {
    return asBA(ba).fetchSubWord(elem(i, 8), v);
  }

  public static long fetchAndWord(Object ba, long i, long v) {
    return asBA(ba).fetchAndWord(elem(i, 8), v);
  }

  public static long fetchAndWord(ByteArray ba, long i, long v) {
    return asBA(ba).fetchAndWord(elem(i, 8), v);
  }

  public static long fetchOrWord(Object ba, long i, long v) {
    return asBA(ba).fetchOrWord(elem(i, 8), v);
  }

  public static long fetchOrWord(ByteArray ba, long i, long v) {
    return asBA(ba).fetchOrWord(elem(i, 8), v);
  }

  public static long fetchXorWord(Object ba, long i, long v) {
    return asBA(ba).fetchXorWord(elem(i, 8), v);
  }

  public static long fetchXorWord(ByteArray ba, long i, long v) {
    return asBA(ba).fetchXorWord(elem(i, 8), v);
  }

  /** Atomic fetch-and-NAND ({@code new = ~(old & operand)}); returns old. */
  public static long fetchNandWord(Object ba, long i, long v) {
    return asBA(ba).fetchNandWord(elem(i, 8), v);
  }

  public static long fetchNandWord(ByteArray ba, long i, long v) {
    return asBA(ba).fetchNandWord(elem(i, 8), v);
  }

  private static int elem(long i, int width) {
    // Refuse silent wrap of index×width (BA-8 / AR-7 sibling).
    // Wave 29AK: hot atomic lanes pass small non-negative element indices
    // (primop loops over 1-element cells use index 0 with width 4 or 8).
    // When the product provably fits in an int, one multiply delivers the
    // exact multiplyExact+toIntExact result with no overflow possible and no
    // exception path: i < 2^28 with width 4 or 8 gives i*width < 2^31.
    // Every other input (negative, huge, or odd width) keeps the exact path
    // below with identical exceptions.
    if (i >= 0 && i < (1L << 28) && (width == 4 || width == 8)) {
      return (int) (i * width);
    }
    long off;
    try {
      off = Math.multiplyExact(i, (long) width);
    } catch (ArithmeticException e) {
      throw failIndexWidthOverflow(i, width);
    }
    return checkSize(off);
  }
}
