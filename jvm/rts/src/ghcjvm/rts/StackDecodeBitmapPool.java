// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Large-bitmap image pool for D-STACK first-slice decoding (Goal 0024).
 *
 * <p>Owned entry (exact descriptor): {@link #getLargeBitmap(Fiber, Object,
 * long)} fills {@code fiber.r[0]} with the bitmap-words Addr and
 * {@code fiber.w[0]} with the payload size in bits, mirroring native
 * {@code getLargeBitmapzh} (words pointer plus {@code StgLargeBitmap.size},
 * excluding the size header). No other fiber state is touched; on any fault
 * both banks keep their prior values.
 *
 * <p>Bitmap convention (frozen): payload slots run words-then-refs, bit
 * {@code i} (LSB-first, native {@code bitmapWordPointerness}) is 0 for a
 * pointer slot and 1 for a non-pointer slot, so word-lane slots read 1 and
 * reference-lane slots read 0. The readable span is {@code floor(n/64)+1}
 * words for payload size {@code n}, including the extra word at sizes
 * 64/128 (native {@code usedBitmapWords}); bits at and beyond {@code n} are
 * zero padding. Only bitmap-kind frames (RET_SMALL/RET_BIG shapes) are
 * served, and only sizes above 58: small shapes and non-bitmap frames
 * (STOP, UNDERFLOW, UPDATE, CATCH, STM) fault on the wrong lane, and there
 * is no RET_BCO/RET_FUN bitmap (never-emit, never fabricated).
 *
 * <p>Pool rule (correction 5): each image is a fresh pinned-ByteArray
 * allocation surfaced through the existing contents bridge
 * ({@code ByteArray.immutableContents} over
 * {@code NativeSegment.borrowPinnedBuffer}), with size and bounds checks.
 * The returned Addr retains its storage through the automatic FFM scope
 * with no guest edges; nothing is registered globally, so dropping the
 * Addr releases the image. Bitmaps vary per frame and are never
 * canonicalized.
 *
 * <p>Out of scope for this slice: the small-bitmap lane (walker-owned),
 * the RET_BCO/RET_FUN getter entries, and all facade/Admission/Codegen
 * wiring (coordinator-owned).
 *
 * <p>See Note [B3 BCO Decode Inline Budget] in {@link StackDecodeLayout}:
 * every string-assembling refusal below is outlined into a cold helper,
 * keeping the hot entry inside the 325B HotSpot {@code FreqInlineSize}
 * budget with byte-identical diagnostics.
 */
public final class StackDecodeBitmapPool {
  private StackDecodeBitmapPool() {}

  /**
   * Native {@code getLargeBitmapzh}: resolves {@code (carrier,
   * wordOffset)} to one frame and fills {@code fiber.r[0]} with the
   * bitmap-words image Addr and {@code fiber.w[0]} with the payload size.
   */
  public static void getLargeBitmap(Fiber fiber, Object carrier, long wordOffset)
      throws StackClone.CloneFailedException {
    if (fiber == null) {
      throw failNullFiber();
    }
    StackDecodeItbl.ResolvedFrame resolved = StackDecodeItbl.resolveFrame(carrier, wordOffset);
    int tag = StackDecodeItbl.nativeTypeFor(resolved.info, resolved.words, resolved.refs);
    if (tag != StackDecodeItbl.TAG_RET_SMALL && tag != StackDecodeItbl.TAG_RET_BIG) {
      throw failNotBitmap(resolved.info);
    }
    long size = (long) resolved.words + resolved.refs;
    if (size <= StackDecodeItbl.SMALL_BITMAP_MAX) {
      throw failSmallLane(size);
    }
    // Payload bits come from int extents, so size < 2^32, the span is below
    // 2^26 words, and the byte span cannot overflow a long; the int range
    // check below is unreachable defense. Shifts replace the division and
    // multiply (size is positive here, so the shift forms are identical).
    long spanWords = (size >>> 6) + 1;
    long spanBytes = spanWords << 3;
    if (spanBytes > Integer.MAX_VALUE) {
      throw failSpan(spanBytes);
    }
    Addr wordsAddr = materializeBitmap(resolved.words, (int) spanWords);
    // Publish only into banks that can hold both results: a short (e.g.
    // unmounted) bank must fault typed with both banks unsullied, never
    // pollute r[0] and then throw a raw ArrayIndexOutOfBoundsException.
    if (fiber.r == null || fiber.w == null || fiber.r.length < 1 || fiber.w.length < 1) {
      throw failShortBanks();
    }
    fiber.r[0] = wordsAddr;
    fiber.w[0] = size;
  }

  /**
   * Materializes one zero-padded bitmap span through the pinned ByteArray
   * contents bridge. Every span word is written explicitly; the frozen
   * wrapper is dropped on return and the Addr alone retains the storage.
   */
  private static Addr materializeBitmap(int wordSlots, int spanWords)
      throws StackClone.CloneFailedException {
    try {
      ByteArray img = new ByteArray(spanWords << 3, true);
      for (int k = 0; k < spanWords; k++) {
        img.writeInt64(k << 3, bitmapWord(wordSlots, k));
      }
      Addr wordsAddr = img.freeze().immutableContents();
      if (!(wordsAddr.owner instanceof NativeSegment seg)
          || seg.isClosed()
          || wordsAddr.token != 0
          || seg.byteSize() != (long) spanWords * 8) {
        throw new StackClone.CloneFailedException(
            StackClone.FailReason.ALLOC_FAILED, "bitmap bridge span");
      }
      return wordsAddr;
    } catch (OutOfMemoryError oom) {
      throw StackClone.outOfMemoryFault();
    }
  }

  /** Cold naming refusals for the entry above: identical diagnostics, outlined. */
  private static StackClone.CloneFailedException failNullFiber() {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "null fiber");
  }

  private static StackClone.CloneFailedException failNotBitmap(Info info) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "wrong lane: " + info.name + " is not a bitmap frame");
  }

  private static StackClone.CloneFailedException failSmallLane(long size) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "wrong lane: size " + size + " fits the small lane");
  }

  private static StackClone.CloneFailedException failShortBanks() {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "result banks too short");
  }

  private static StackClone.CloneFailedException failSpan(long spanBytes) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.ALLOC_FAILED, "bitmap span " + spanBytes);
  }

  /**
   * Bitmap word {@code k} for a frame with {@code wordSlots} word-lane
   * slots: slots below {@code wordSlots} read 1 (non-pointer), slots at
   * and beyond it read 0 (reference lane or zero padding). The partial
   * arm shifts by 1..63 only, so no shift is ever masked or sign-poisoned.
   */
  private static long bitmapWord(int wordSlots, int k) {
    long base = (long) k << 6;
    if (base + 64 <= wordSlots) {
      return -1L;
    }
    if (base >= wordSlots) {
      return 0L;
    }
    return (1L << (wordSlots - base)) - 1;
  }
}
