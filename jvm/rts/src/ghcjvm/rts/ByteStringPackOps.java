// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W20-5 short-list {@code ByteString.pack} fast path (RTS half).
 *
 * <p>Packs an already-evaluated {@code [Word8]} spine ({@code Con.R2} cells
 * of {@code Con.W1} bytes) into a pinned {@link ByteArray} in a single
 * pass, then wraps it as a {@code ByteString} value from caller-supplied
 * constructor descriptors. The caller ({@code BytePackIntrinsic}) resolves
 * the {@code BS}/{@code ForeignPtr}/{@code PlainPtr}/{@code W8#}/{@code :}/
 * {@code []} descriptors from the document and verifies their field shapes
 * before the helper can run; this class trusts those descriptors the way
 * generated constructor code trusts the linker.
 *
 * <p>Fail-closed contract: any spine cell or element that is not already a
 * matching constructor in weak-head normal form (in particular any
 * unevaluated or black-holed {@link Thunk}, or partial application), any
 * length mismatch (including over- and under-long spines), any negative
 * length, and any length above {@link #MAX_PACK} decline with {@link
 * #NO_PROGRESS}, and the caller runs the ordinary STG body, which
 * evaluates thunks through ordinary evaluation. Evaluated values behind
 * {@link Thunk#INDIRECTION} links (spine cells, elements, or the length
 * box already forced by an outer pass such as {@code length}) are followed
 * without entering anything, exactly like {@link
 * ListOps#unwrapIndirection}; only genuinely unevaluated thunks decline.
 * Nothing is allocated or mutated before the decline, except the freshly
 * allocated destination array on the success path.
 */
public final class ByteStringPackOps {
  private ByteStringPackOps() {}

  /** Helper succeeded: the packed {@code ByteString} is in {@code f.r[0]}. */
  public static final int DONE = 2;

  /** Helper declined: run the ordinary STG body (it evaluates thunks). */
  public static final int NO_PROGRESS = 0;

  /** Short-list cap in bytes. Longer spines always take the reference body. */
  public static final int MAX_PACK = 512;

  /**
   * B3: reusable per-thread staging buffer (general lane sizing, zero
   * workload special-casing per INV-QUAL-006). The one-argument and counted
   * shapes staged into a fresh {@code byte[]} per call; the buffer below
   * replaces that per-pack allocation with a single thread-local reuse.
   * Provably safe: the buffer never escapes (stage writes precede the one
   * bulk transfer into the pinned destination, and every decline path
   * returns before publishing, so stale bytes are always overwritten from
   * index 0 before the next publish reads them), it is synchronous within
   * one call (no reentrancy between stage and publish), and it holds only
   * primitive bytes (no {@code Closure}/{@code Con} retention across calls,
   * INV-HEAP-002).
   */
  private static final ThreadLocal<Stage> STAGE = ThreadLocal.withInitial(Stage::new);

  /**
   * W287-e14: one holder per thread carrying both the staging array and
   * its cached heap-segment view. The pre-fix shape kept two thread-locals
   * (B3 staging buffer + B3 cached view) and paid two {@code ThreadLocal}
   * hash lookups per pack — one in the counted/uncounted entry, one in
   * {@code publishPacked}. The holder costs one lookup per pack total;
   * buffer and view are immutable pairings (the view is built once over
   * the never-replaced array, exactly the B3 caching argument), and the
   * holder never escapes the synchronous stage/publish bracket.
   */
  private static final class Stage {
    final byte[] buf = new byte[MAX_PACK + 1];
    final java.lang.foreign.MemorySegment view = java.lang.foreign.MemorySegment.ofArray(buf);
  }

  /**
   * Try a single-pass pack of {@code spine} into a pinned array wrapped
   * as a {@code ByteString} in {@code f.r[0]}.
   *
   * @param lenBoxOrNull the exact element count as a lifted {@code I#}
   *     box, or null (the one-argument {@code packBytes} shape) to derive
   *     it by a counting walk. A non-{@code W1} box (in particular any
   *     {@link Thunk}) declines: the fallback body evaluates it.
   * @param unpackedBs true when the resolved {@code BS} descriptor carries
   *     the unpacked {@code (Addr#, ForeignPtrContents, Int#)} fields
   *     instead of the boxed {@code (ForeignPtr, Int#)} pair
   */
  public static int tryPackShort(
      Fiber f,
      Object spine,
      Object lenBoxOrNull,
      Info consInfo,
      Info nilInfo,
      Object nilVal,
      Info w8Info,
      Info bsInfo,
      Info fptrInfo,
      Info plainInfo,
      boolean unpackedBs) {
    // See Note [Single-pass staging pack]: shape dispatch only, so the
    // hot entry stays small for C2/Graal inlining; each shape owns its
    // staging buffer and success-path publication out of line.
    if (lenBoxOrNull == null) {
      return packUncounted(
          f, spine, consInfo, nilInfo, nilVal, w8Info, bsInfo, fptrInfo, plainInfo, unpackedBs);
    }
    if (ListOps.unwrapIndirection(lenBoxOrNull) instanceof Con.W1 w) {
      long len = w.w0;
      if (len < 0 || len > MAX_PACK) {
        return NO_PROGRESS;
      }
      return packCounted(
          f, spine, (int) len, consInfo, nilInfo, nilVal, w8Info,
          bsInfo, fptrInfo, plainInfo, unpackedBs);
    }
    return NO_PROGRESS;
  }

  /**
   * One-argument shape: stage up to {@link #MAX_PACK} bytes; the walk
   * itself reports the exact count (or -1 past the cap / off the spine).
   */
  private static int packUncounted(
      Fiber f,
      Object spine,
      Info consInfo,
      Info nilInfo,
      Object nilVal,
      Info w8Info,
      Info bsInfo,
      Info fptrInfo,
      Info plainInfo,
      boolean unpackedBs) {
    Stage stage = STAGE.get();
    int n = stageSpine(spine, consInfo, nilInfo, nilVal, w8Info, stage.buf, -1);
    if (n < 0 || n > MAX_PACK) {
      return NO_PROGRESS;
    }
    return publishPacked(f, stage, n, bsInfo, fptrInfo, plainInfo, unpackedBs)
        ? DONE : NO_PROGRESS;
  }

  /** Counted shape: stage exactly {@code n} bytes, demanding termination. */
  private static int packCounted(
      Fiber f,
      Object spine,
      int n,
      Info consInfo,
      Info nilInfo,
      Object nilVal,
      Info w8Info,
      Info bsInfo,
      Info fptrInfo,
      Info plainInfo,
      boolean unpackedBs) {
    // B3: the counted shape reuses the thread-local staging buffer (its
    // `n <= MAX_PACK` bound is enforced by the caller, so the buffer
    // always fits; `stageSpine` stops at `demand`, never at buffer end).
    Stage stage = STAGE.get();
    // W290-e14 exact entry guard: the counted demand is re-proven against
    // both the pack cap and the actual staging buffer before any write,
    // instead of trusting the caller bound alone.
    if (n < 0 || n > MAX_PACK || n > stage.buf.length) {
      return NO_PROGRESS;
    }
    if (stageSpine(spine, consInfo, nilInfo, nilVal, w8Info, stage.buf, n) != n) {
      return NO_PROGRESS;
    }
    return publishPacked(f, stage, n, bsInfo, fptrInfo, plainInfo, unpackedBs)
        ? DONE : NO_PROGRESS;
  }

  /**
   * Note [Single-pass staging pack]: the pack walk stages bytes into a
   * thread-local {@code byte[]} instead of issuing one
   * {@link ByteArray#writeInt8} per element (each of which enrolls in the
   * epoch and takes the Pin monitor on the freshly pinned destination, so
   * a 512-byte pack paid up to 512 monitor acquisitions). The staged bytes
   * move into the pinned destination with one bulk
   * {@link ByteArray#copyFromSegment} under a single monitor hold, and the
   * one-argument shape walks the spine once instead of twice (the old
   * count-then-pack shape traversed every cell twice). Refusal verdicts
   * are unchanged: the walk still demands WHNF {@code (:)}/{@code W8#}
   * constructors, the counted shape still demands exact termination, and
   * the uncounted shape still declines past {@link #MAX_PACK}. The staging
   * buffer is unreachable garbage on every decline; only the success path
   * allocates the destination array. General lane code only, no benchmark
   * or symbol special-casing (INV-QUAL-006).
   */
  private static int stageSpine(
      Object spine, Info consInfo, Info nilInfo, Object nilVal, Info w8Info,
      byte[] buf, int demand) {
    // W290-e14 exact staging guard: demand is either -1 (uncounted) or a
    // counted length in [0, MAX_PACK], and the buffer provably holds the
    // cap plus the one sentinel/nil-probe slot the uncounted walk may
    // stage before declining past the cap. Any other demand or a short
    // buffer refuses before the first spine cell is read.
    if (buf == null || buf.length < MAX_PACK + 1 || demand < -1 || demand > MAX_PACK) {
      return -1;
    }
    // B3: one fused loop limit (See Note [B3 RTS ByteString-ApStack Inline
    // Budget] in ByteArrayPointerOps). The counted shape guarantees
    // `demand <= MAX_PACK < buf.length` and the uncounted shape passes
    // `demand == -1`, so `limit` below admits exactly the inputs the old
    // two-condition guard admitted, with one comparison per element.
    int limit = demand >= 0 ? demand : MAX_PACK + 1;
    // `cur` is always already unwrapped on loop entry (the spine head is
    // unwrapped once above and every tail is unwrapped at the bottom), so
    // the nil test reads the unwrapped value directly instead of paying a
    // second unwrapIndirection+instanceof per element; the common direct
    // Con.W1 head likewise skips the unwrap call (identical verdict: the
    // fallback leg below is the old unwrap path for thunk-wrapped heads).
    Object cur = ListOps.unwrapIndirection(spine);
    int i = 0;
    while (true) {
      if (cur == nilVal || (cur instanceof Con nc && nc.info == nilInfo)) {
        return (demand < 0 || demand == i) ? i : -1;
      }
      if (i >= limit) {
        return -1;
      }
      // packWords 8x unroll (W287-e14): peek eight direct (:)/W8# cells
      // (pure reads, no writes until all eight prove out); any irregular
      // cell (nil mid-block, thunk tail, non-W8# head) falls through to
      // the 4x/scalar legs below, which reach the identical verdict.
      // Counted demand is honoured by requiring limit - i >= 8
      // (W291-e05 subtraction form: i < limit was proven just above, so
      // the difference is exact and no i+8 sum is ever formed). The
      // common mid-spine run of direct cells now unwraps once per eight
      // elements instead of once per four.
      if (limit - i >= 8 && cur instanceof Con.R2 p0 && p0.info == consInfo
          && p0.r0 instanceof Con.W1 q0 && q0.info == w8Info
          && p0.r1 instanceof Con.R2 p1 && p1.info == consInfo
          && p1.r0 instanceof Con.W1 q1 && q1.info == w8Info
          && p1.r1 instanceof Con.R2 p2 && p2.info == consInfo
          && p2.r0 instanceof Con.W1 q2 && q2.info == w8Info
          && p2.r1 instanceof Con.R2 p3 && p3.info == consInfo
          && p3.r0 instanceof Con.W1 q3 && q3.info == w8Info
          && p3.r1 instanceof Con.R2 p4 && p4.info == consInfo
          && p4.r0 instanceof Con.W1 q4 && q4.info == w8Info
          && p4.r1 instanceof Con.R2 p5 && p5.info == consInfo
          && p5.r0 instanceof Con.W1 q5 && q5.info == w8Info
          && p5.r1 instanceof Con.R2 p6 && p6.info == consInfo
          && p6.r0 instanceof Con.W1 q6 && q6.info == w8Info
          && p6.r1 instanceof Con.R2 p7 && p7.info == consInfo
          && p7.r0 instanceof Con.W1 q7 && q7.info == w8Info) {
        // W304: Word8# contents must lie in [0,255]; a corrupt box declines
        // instead of silently masking to a byte (cf. unwrapNeedle lanes).
        if (((q0.w0 | q1.w0 | q2.w0 | q3.w0 | q4.w0 | q5.w0 | q6.w0 | q7.w0) & ~0xFFL) != 0L) {
          return -1;
        }
        buf[i] = (byte) (q0.w0 & 0xFFL);
        buf[i + 1] = (byte) (q1.w0 & 0xFFL);
        buf[i + 2] = (byte) (q2.w0 & 0xFFL);
        buf[i + 3] = (byte) (q3.w0 & 0xFFL);
        buf[i + 4] = (byte) (q4.w0 & 0xFFL);
        buf[i + 5] = (byte) (q5.w0 & 0xFFL);
        buf[i + 6] = (byte) (q6.w0 & 0xFFL);
        buf[i + 7] = (byte) (q7.w0 & 0xFFL);
        i += 8;
        cur = ListOps.unwrapIndirection(p7.r1);
        continue;
      }
      // packWords 4x unroll: peek four direct (:)/W8# cells (pure reads, no
      // writes until all four prove out); any irregular cell (nil mid-block,
      // thunk tail, non-W8# head) falls through to the scalar leg below,
      // which reaches the identical verdict. Counted demand is honoured by
      // requiring limit - i >= 4 (W291-e05 subtraction form, as above)
      // before entering the block.
      if (limit - i >= 4 && cur instanceof Con.R2 p0 && p0.info == consInfo
          && p0.r0 instanceof Con.W1 q0 && q0.info == w8Info
          && p0.r1 instanceof Con.R2 p1 && p1.info == consInfo
          && p1.r0 instanceof Con.W1 q1 && q1.info == w8Info
          && p1.r1 instanceof Con.R2 p2 && p2.info == consInfo
          && p2.r0 instanceof Con.W1 q2 && q2.info == w8Info
          && p2.r1 instanceof Con.R2 p3 && p3.info == consInfo
          && p3.r0 instanceof Con.W1 q3 && q3.info == w8Info) {
        if (((q0.w0 | q1.w0 | q2.w0 | q3.w0) & ~0xFFL) != 0L) {
          return -1;
        }
        buf[i] = (byte) (q0.w0 & 0xFFL);
        buf[i + 1] = (byte) (q1.w0 & 0xFFL);
        buf[i + 2] = (byte) (q2.w0 & 0xFFL);
        buf[i + 3] = (byte) (q3.w0 & 0xFFL);
        i += 4;
        cur = ListOps.unwrapIndirection(p3.r1);
        continue;
      }
      // packWords 2x unroll (W289-e14): peek two direct (:)/W8# cells
      // (pure reads, no writes until both prove out). Short spines and
      // the 2-3 element tail left after an 8x/4x block previously paid
      // the scalar leg's unwrapIndirection fallback check per element;
      // the 2x leg unwraps the tail once for the pair and reaches the
      // identical verdict (any irregular cell falls through to scalar).
      // W291-e05: subtraction-form demand fit (limit - i >= 2), as above.
      if (limit - i >= 2 && cur instanceof Con.R2 p0 && p0.info == consInfo
          && p0.r0 instanceof Con.W1 q0 && q0.info == w8Info
          && p0.r1 instanceof Con.R2 p1 && p1.info == consInfo
          && p1.r0 instanceof Con.W1 q1 && q1.info == w8Info) {
        if (((q0.w0 | q1.w0) & ~0xFFL) != 0L) {
          return -1;
        }
        buf[i] = (byte) (q0.w0 & 0xFFL);
        buf[i + 1] = (byte) (q1.w0 & 0xFFL);
        i += 2;
        cur = ListOps.unwrapIndirection(p1.r1);
        continue;
      }
      if (!(cur instanceof Con.R2 cell) || cell.info != consInfo) {
        return -1;
      }
      Con.W1 w;
      if (cell.r0 instanceof Con.W1 direct && direct.info == w8Info) {
        w = direct;
      } else if (ListOps.unwrapIndirection(cell.r0) instanceof Con.W1 uw
          && uw.info == w8Info) {
        w = uw;
      } else {
        return -1;
      }
      if ((w.w0 & ~0xFFL) != 0L) {
        return -1;
      }
      buf[i] = (byte) (w.w0 & 0xFFL);
      i++;
      cur = ListOps.unwrapIndirection(cell.r1);
    }
  }

  /**
   * Success-path publication (out of line so the hot staging loop above
   * stays small for C2/Graal inlining): one bulk transfer of the first
   * {@code n} staged bytes into a fresh pinned array, then the exact
   * {@code BS} wrapping and allocation charge of the previous shape.
   */
  private static boolean publishPacked(
      Fiber f,
      Stage stage,
      int n,
      Info bsInfo,
      Info fptrInfo,
      Info plainInfo,
      boolean unpackedBs) {
    // W290-e14 exact publish guard: never bulk-transfer from a staging
    // view shorter than the claimed length, and never allocate a
    // destination outside the pack cap. Failure declines (false) so the
    // caller runs the reference STG body, per the fail-closed contract.
    // W291-e05: the view fit takes subtraction form (byteSize - n < 0)
    // so the guard forms no viewSize+n-style sum and reads exactly like
    // spanFitsOwner in ByteStringOps; the earlier disjuncts short-circuit
    // n<0/n>cap before the difference is ever consulted.
    if (n < 0 || n > MAX_PACK || n > stage.buf.length || stage.view.byteSize() - n < 0) {
      return false;
    }
    ByteArray arr = ByteArrayOps.newPinnedByteArray(n);
    if (n > 0) {
      // B3/W287-e14: the cached per-thread view carried by the Stage
      // holder (no per-pack view allocation, no second ThreadLocal
      // lookup); the first `n` bytes staged above are exactly what the
      // bulk transfer reads.
      arr.copyFromSegment(0, stage.view, 0, n);
    }
    Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
    Con plain = Con.make(plainInfo, null, new Object[] {arr});
    Con bs;
    if (unpackedBs) {
      bs = Con.make(bsInfo, new long[] {n}, new Object[] {contents, plain});
      AllocationCharge.chargeAfterSuccess(
          f, bsInfo.chargeBytes + plainInfo.chargeBytes + n);
    } else {
      Con fptr = Con.make(fptrInfo, null, new Object[] {contents, plain});
      bs = Con.make(bsInfo, new long[] {n}, new Object[] {fptr});
      AllocationCharge.chargeAfterSuccess(
          f, bsInfo.chargeBytes + fptrInfo.chargeBytes + plainInfo.chargeBytes + n);
    }
    f.r[0] = bs;
    return true;
  }

  // ------------------------------------------------------- W296 public lanes
  // Public entry points generated bytecode may name (this class is on the
  // Loader RTS allowlist; package-private ByteStringOps is not). Each
  // delegates to the fail-closed ByteStringOps lane of the same name.

  /** {@code ByteString.count} over an evaluated needle box and BS. */
  public static int countEvaluated(Fiber f, Object bs, Object needleBox,
      Info bsInfo, Info fptrInfo, Info idxInfo, boolean unpackedBs) {
    return ByteStringOps.tryCountByte(f, bs, needleBox, bsInfo, fptrInfo, idxInfo, unpackedBs);
  }

  /** {@code ByteString.maximum} over an evaluated BS (declines on empty). */
  public static int maximumEvaluated(Fiber f, Object bs,
      Info bsInfo, Info fptrInfo, Info w8Info, boolean unpackedBs) {
    return ByteStringOps.tryMaximumByte(f, bs, bsInfo, fptrInfo, w8Info, unpackedBs);
  }

  /** {@code ByteString.minimum} over an evaluated BS (declines on empty). */
  public static int minimumEvaluated(Fiber f, Object bs,
      Info bsInfo, Info fptrInfo, Info w8Info, boolean unpackedBs) {
    return ByteStringOps.tryMinimumByte(f, bs, bsInfo, fptrInfo, w8Info, unpackedBs);
  }

  /** {@code ByteString.elemIndex} over an evaluated needle box and BS. */
  public static int elemIndexEvaluated(Fiber f, Object bs, Object needleBox,
      Info bsInfo, Info fptrInfo, Info idxInfo, boolean unpackedBs) {
    if (f == null || idxInfo == null
        || !(ListOps.unwrapIndirection(needleBox) instanceof Con.W1 w)) {
      return NO_PROGRESS;
    }
    return ByteStringOps.tryElemIndexByte(f, bs, w.w0, bsInfo, fptrInfo, idxInfo, unpackedBs);
  }

  /** {@code ByteString.intersperse} over an evaluated separator box and BS. */
  public static int intersperseEvaluated(Fiber f, Object bs, Object sepBox,
      Info bsInfo, Info fptrInfo, Info plainInfo, boolean unpackedBs) {
    return ByteStringOps.tryIntersperseByte(f, bs, sepBox, bsInfo, fptrInfo, plainInfo, unpackedBs);
  }

  /** {@code ByteString.isValidUtf8} publishing caller True/False constructors. */
  public static int isValidUtf8Evaluated(Fiber f, Object bs,
      Info bsInfo, Info fptrInfo, Object trueCon, Object falseCon, boolean unpackedBs) {
    return ByteStringOps.tryIsValidUtf8Byte(f, bs, bsInfo, fptrInfo, trueCon, falseCon, unpackedBs);
  }

  /**
   * {@code strlen} over a raw evaluated {@code Addr} (the
   * {@code cstringLength} wrapper lane): publishes a fresh {@code I#} box,
   * declines on any {@link AddrCopyOps#strlenAddr} refuse.
   */
  public static int strlenAddrEvaluated(Fiber f, Object addrObj, Info idxInfo) {
    if (f == null || idxInfo == null || ListOps.yieldNow(f) || f.fuel <= 0) {
      return NO_PROGRESS;
    }
    long len = AddrCopyOps.strlenAddr(addrObj);
    if (len < 0) {
      return NO_PROGRESS;
    }
    f.r[0] = new Con.W1(idxInfo, len);
    AllocationCharge.chargeAfterSuccess(f, idxInfo.chargeBytes);
    f.fuel--;
    return DONE;
  }

}
