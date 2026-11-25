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
    long len;
    if (lenBoxOrNull == null) {
      len = countSpine(spine, consInfo, nilInfo, nilVal, w8Info);
      if (len < 0) {
        return NO_PROGRESS;
      }
    } else if (ListOps.unwrapIndirection(lenBoxOrNull) instanceof Con.W1 w) {
      len = w.w0;
      if (len < 0) {
        return NO_PROGRESS;
      }
    } else {
      return NO_PROGRESS;
    }
    if (len > MAX_PACK) {
      return NO_PROGRESS;
    }
    int n = (int) len;
    ByteArray arr = ByteArrayOps.newPinnedByteArray(n);
    Object cur = ListOps.unwrapIndirection(spine);
    for (int i = 0; i < n; i++) {
      if (!(ListOps.unwrapIndirection(cur) instanceof Con.R2 cell) || cell.info != consInfo) {
        return NO_PROGRESS;
      }
      if (!(ListOps.unwrapIndirection(cell.r0) instanceof Con.W1 w) || w.info != w8Info) {
        return NO_PROGRESS;
      }
      arr.writeInt8(i, (byte) (w.w0 & 0xFFL));
      cur = ListOps.unwrapIndirection(cell.r1);
    }
    if (!isNil(cur, nilInfo, nilVal)) {
      return NO_PROGRESS;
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
    return DONE;
  }

  /**
   * Count-and-validate walk for the one-argument shape: returns the exact
   * element count, or -1 on any non-WHNF cell/element, length above {@link
   * #MAX_PACK}, or a non-terminating/improper spine.
   */
  private static long countSpine(
      Object spine, Info consInfo, Info nilInfo, Object nilVal, Info w8Info) {
    long n = 0;
    Object cur = ListOps.unwrapIndirection(spine);
    while (true) {
      if (isNil(cur, nilInfo, nilVal)) {
        return n;
      }
      if (!(ListOps.unwrapIndirection(cur) instanceof Con.R2 cell) || cell.info != consInfo) {
        return -1;
      }
      if (!(ListOps.unwrapIndirection(cell.r0) instanceof Con.W1 w) || w.info != w8Info) {
        return -1;
      }
      n++;
      if (n > MAX_PACK) {
        return -1;
      }
      cur = ListOps.unwrapIndirection(cell.r1);
    }
  }

  /** Nil test: the registered static box, or any constructor with the nil descriptor. */
  private static boolean isNil(Object v, Info nilInfo, Object nilVal) {
    Object u = ListOps.unwrapIndirection(v);
    if (u == nilVal) {
      return true;
    }
    return u instanceof Con c && c.info == nilInfo;
  }
}
