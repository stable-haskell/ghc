// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import org.bouncycastle.crypto.digests.MD5Digest;

/**
 * MD5 provider bridge for {@code __hsbase_MD5Init/Update/Final} (Goal 0024,
 * adopted scope eac21a92 "MD5 provider bridge ADOPTED with aliases").
 *
 * <p>Stateless each-call raw 88-byte context import/export; no handles,
 * attachments, or global maps. The context layout mirrors struct
 * MD5Context from the pinned GHC source ({@code buf[4]} u32 at 0,
 * {@code bytes[2]} u32 at 16, {@code in[16]} u32 at 24; 88 bytes total).
 * Words are little-endian ({@link NativeSegment} layout, LE differential
 * hosts): the C {@code byteSwap} step is a memory no-op on LE, so block
 * words are consumed as the LE u32 values already in memory and no swap
 * writes are performed (C-undefined data-race observation only).
 *
 * <p>Ordering mirrors native C exactly (single-threaded observable order):
 * count is published BEFORE any input read; input/context bytes move
 * forward low-to-high with live memory reads (glibc-like for the
 * C-undefined overlapping-memcpy cases); the chaining value is exported
 * after EACH completed block before later (possibly aliased) input reads;
 * Final writes the 16 digest bytes then zeros the full 88. Init writes the
 * first 24 bytes only. Same-context concurrent mutation is C-undefined:
 * plain accesses, no invented atomicity. Separate contexts are
 * independent. Errno is never touched.
 *
 * <p>All MD5 compression/padding arithmetic runs exclusively through the
 * pinned Bouncy Castle 1.83 public API. Updates reconstruct at most one
 * {@link MD5Digest} from an empty-buffer encoded state carrying the
 * imported chaining value and total, feed it whole 64-byte blocks, and
 * re-serialize after each block to export the chaining value. Final
 * imports the chaining value, total, and staged pending bytes into one
 * provider state and calls {@code doFinal} once — no manual padding
 * construction anywhere. Init exports the IV/counter from a fresh
 * provider state. Adapter code performs only ABI encoding, memcpy
 * buffer preservation, and count serialization. No handwritten crypto,
 * no opaque handles, no global maps.
 */
public final class FingerprintMd5 {
  private FingerprintMd5() {}

  /** Raw context size in bytes (struct MD5Context: 4+2+16 u32 words). */
  public static final int CTX_BYTES = 88;

  /** Chaining state {@code buf[4]}: bytes [0,16). */
  private static final int BUF_OFF = 0;
  /** Total byte count {@code bytes[2]}: bytes [16,24). */
  private static final int COUNT_OFF = 16;
  /** Staged block buffer {@code in[16]}: bytes [24,88). */
  private static final int IN_OFF = 24;
  /** MD5 block size. */
  private static final int BLOCK = 64;
  /** Digest size. */
  private static final int DIGEST = 16;

  /**
   * Trailing byte of a fresh BC encoded state, captured from the pinned
   * provider at class load (constructor-tolerant; round-tripped verbatim).
   */
  private static final byte ENCODED_TRAILER = encodedTrailer();

  private static byte encodedTrailer() {
    byte[] fresh = new MD5Digest().getEncodedState();
    return fresh[fresh.length - 1];
  }

  /**
   * {@code __hsbase_MD5Init}: write the chaining IV and zero count (first
   * 24 bytes only), both exported from a fresh provider state — no
   * hardcoded words. Bytes [24,88) and neighbours are untouched, so only
   * the [ctx,ctx+24) span is declared; a shorter span is REFUSED before
   * any write (target-defined, matching the closed/pure posture).
   */
  public static void init(Addr ctx) {
    NativeSegment seg = segOf(ctx, "MD5Init");
    long base = ctx.token;
    requireSpan(seg, base, COUNT_OFF + 8, "MD5Init ctx");
    byte[] fresh = new MD5Digest().getEncodedState();
    seg.setInt(add(base, BUF_OFF), getIntBe(fresh, 16));
    seg.setInt(add(base, BUF_OFF + 4), getIntBe(fresh, 20));
    seg.setInt(add(base, BUF_OFF + 8), getIntBe(fresh, 24));
    seg.setInt(add(base, BUF_OFF + 12), getIntBe(fresh, 28));
    long count = getLongBe(fresh, 8);
    seg.setInt(add(base, COUNT_OFF), (int) count);
    seg.setInt(add(base, COUNT_OFF + 4), (int) (count >>> 32));
  }

  /**
   * {@code __hsbase_MD5Update}: hash {@code len} bytes (signed CInt) from
   * {@code input} into {@code ctx}, mirroring native C copy/block
   * boundaries, the stale staged buffer, and all alias orderings. The
   * complete declared spans (88-byte context, {@code len} input bytes)
   * are pre-validated up front: a negative length or an out-of-span
   * context/input is REFUSED before any mutation (target-defined; no
   * count publish on the refused path), consistent with closed/pure.
   * Sole exception (W304): an exact {@code nullAddr#} input at length
   * zero reads nothing and only republishes the unchanged count.
   */
  public static void update(Addr ctx, Addr input, int len) {
    NativeSegment cseg = segOf(ctx, "MD5Update");
    long cbase = ctx.token;
    if (len < 0) {
      throw negativeLength(len);
    }
    requireSpan(cseg, cbase, CTX_BYTES, "MD5Update ctx");
    // W304 zero-length parity (cf. Note [W168 Empty nullAddr# Source] in
    // AddrCopyOps): an exact nullAddr# input at len 0 reads no bytes, so
    // it needs no segment; the context span above is still fully proven
    // and the count publish below still runs (+0). Every other non-native
    // input (nonzero len, shifted/inert tokens) refuses via segOf.
    boolean nullInput = len == 0 && input != null && input.owner == null
        && input.token == 0L && !input.isInertWord();
    NativeSegment iseg = null;
    long ibase = 0L;
    if (!nullInput) {
      iseg = segOf(input, "MD5Update");
      ibase = input.token;
      requireSpan(iseg, ibase, len, "MD5Update input");
    }
    long lenU = len & 0xFFFFFFFFL;

    // C order: read-modify-write bytes[0] (u32 wrap), carry into bytes[1].
    // The total is published BEFORE any input read.
    long oldLow = cseg.getInt(add(cbase, COUNT_OFF)) & 0xFFFFFFFFL;
    long newLow = (oldLow + lenU) & 0xFFFFFFFFL;
    cseg.setInt(add(cbase, COUNT_OFF), (int) newLow);
    if (newLow < oldLow) {
      long hiAt = add(cbase, COUNT_OFF + 4);
      cseg.setInt(hiAt, cseg.getInt(hiAt) + 1);
    }

    if (!nullInput) {
      hashBytes(cseg, cbase, iseg, ibase, lenU, oldLow);
    }
  }

  /**
   * B3: the staging/block arm of {@link #update}, outlined so the entry fits
   * the C2 inline budget. Exact C copy/block boundaries, staging, and alias
   * orderings; the hot block loop stays allocation-free (one digest, one
   * scratch block) exactly as before.
   */
  private static void hashBytes(
      NativeSegment cseg, long cbase, NativeSegment iseg, long ibase, long lenU, long oldLow) {
    // Staging space from the OLD low count (at least 1).
    long space = BLOCK - (oldLow & 0x3FL);
    long remaining = lenU;
    long src = ibase;
    MD5Digest digest = null;
    byte[] block = null;

    if (space > remaining) {
      copyBytes(iseg, src, cseg, add(cbase, IN_OFF + BLOCK - space), remaining);
      return;
    }
    copyBytes(iseg, src, cseg, add(cbase, IN_OFF + BLOCK - space), space);
    src = add(src, space);
    remaining -= space;
    digest = openDigest(cseg, cbase, oldLow);
    block = new byte[BLOCK];
    transform(cseg, cbase, digest, block);

    while (remaining >= BLOCK) {
      copyBytes(iseg, src, cseg, add(cbase, IN_OFF), BLOCK);
      src = add(src, BLOCK);
      remaining -= BLOCK;
      transform(cseg, cbase, digest, block);
    }
    if (remaining > 0) {
      copyBytes(iseg, src, cseg, add(cbase, IN_OFF), remaining);
    }
  }

  /** B3 cold refusal builder for the negative-length arm of {@link #update}. */
  private static IllegalStateException negativeLength(int len) {
    return new IllegalStateException(
        "REFUSED: MD5Update with negative len " + len + " (target-defined; no C-unsigned huge)");
  }

  /**
   * {@code __hsbase_MD5Final}: finalize from {@code ctx}, write the 16
   * digest bytes to {@code output}, then zero the full 88-byte context
   * (C order: output write BEFORE the zeroing, so overlapping outputs
   * observe write-then-zero). All padding/length arithmetic runs inside
   * the provider: the chaining value, total byte count, and staged
   * pending bytes are imported into provider state and finalized with
   * one {@code doFinal} call — no manual padding construction anywhere.
   * The digest lands in {@code buf} exactly as a C final transform
   * leaves it there, so the output copy keeps live source reads
   * (glibc-like for the C-undefined src/dst overlap cases).
   */
  public static void finish(Addr output, Addr ctx) {
    NativeSegment oseg = segOf(output, "MD5Final");
    NativeSegment cseg = segOf(ctx, "MD5Final");
    long obase = output.token;
    long cbase = ctx.token;
    requireSpan(cseg, cbase, CTX_BYTES, "MD5Final ctx");
    requireSpan(oseg, obase, DIGEST, "MD5Final output");

    long lo = cseg.getInt(add(cbase, COUNT_OFF)) & 0xFFFFFFFFL;
    long hi = cseg.getInt(add(cbase, COUNT_OFF + 4)) & 0xFFFFFFFFL;
    int staged = (int) (lo & 0x3FL);
    byte[] pending = new byte[staged];
    for (int i = 0; i < staged; i++) {
      pending[i] = cseg.getByte(add(cbase, IN_OFF + i));
    }
    MD5Digest digest = openDigestPending((hi << 32) | lo, chainWords(cseg, cbase), pending);
    byte[] out = new byte[DIGEST];
    digest.doFinal(out, 0);
    // C order: the final transform leaves the digest in buf; memcpy it
    // out with live forward reads, then memset(ctx, 0, 88).
    for (int i = 0; i < DIGEST; i++) {
      cseg.setByte(add(cbase, i), out[i]);
    }
    for (int i = 0; i < DIGEST; i++) {
      oseg.setByte(add(obase, i), cseg.getByte(add(cbase, i)));
    }
    zeroBytes(cseg, cbase, CTX_BYTES);
  }

  /**
   * Reconstruct a BC digest at the first completed block of an update:
   * chaining value from live {@code buf} (C Transform entry reads),
   * total from the pre-call low count plus the live high word. The high
   * word is read here (after the publish) purely to serialize the true
   * total into the provider state; it affects only provider padding
   * bookkeeping, never compression, and the update path never finalizes
   * the provider digest (only Final calls {@code doFinal}).
   */
  private static MD5Digest openDigest(NativeSegment cseg, long cbase, long oldLow) {
    long hi = cseg.getInt(add(cbase, COUNT_OFF + 4)) & 0xFFFFFFFFL;
    return openDigestWords((hi << 32) | oldLow, chainWords(cseg, cbase));
  }

  /**
   * Provider state for a final: {@code (total, chain)} plus the staged
   * pending bytes, so one {@code doFinal} performs the exact C
   * pad/length/transform tail. Encoded-state layout (pinned BC 1.83,
   * verified byte-identical against the provider's own serialization):
   * {@code xBuf(4)}, {@code xBufOff BE}, {@code byteCount BE long},
   * {@code H[4] BE}, {@code xOff BE}, {@code X[xOff] BE words} (each word
   * the little-endian decode of 4 pending bytes, matching the provider's
   * word fill), provider trailer byte. With {@code q} pending bytes,
   * {@code xOff = q/4} and {@code xBufOff = q%4}.
   */
  private static MD5Digest openDigestPending(long total, int[] h, byte[] pending) {
    int words = pending.length / 4;
    int rest = pending.length % 4;
    byte[] enc = new byte[37 + 4 * words];
    for (int i = 0; i < rest; i++) {
      enc[i] = pending[4 * words + i];
    }
    putIntBe(enc, 4, rest);
    putLongBe(enc, 8, total);
    putIntBe(enc, 16, h[0]);
    putIntBe(enc, 20, h[1]);
    putIntBe(enc, 24, h[2]);
    putIntBe(enc, 28, h[3]);
    putIntBe(enc, 32, words);
    for (int i = 0; i < words; i++) {
      putIntBe(enc, 36 + 4 * i, getIntLe(pending, 4 * i));
    }
    enc[enc.length - 1] = ENCODED_TRAILER;
    return new MD5Digest(enc);
  }

  private static int[] chainWords(NativeSegment cseg, long cbase) {
    return new int[] {
      cseg.getInt(add(cbase, BUF_OFF)),
      cseg.getInt(add(cbase, BUF_OFF + 4)),
      cseg.getInt(add(cbase, BUF_OFF + 8)),
      cseg.getInt(add(cbase, BUF_OFF + 12)),
    };
  }

  /**
   * Empty-buffer BC encoded state for (total, chain): {@code xBuf(4)=0},
   * {@code xBufOff(4)=0}, {@code byteCount BE long}, {@code H[4] BE
   * words}, {@code xOff(4)=0}, provider trailer byte (pinned BC 1.83
   * layout, verified by digest round-trip).
   */
  private static MD5Digest openDigestWords(long total, int[] h) {
    byte[] enc = new byte[37];
    putLongBe(enc, 8, total);
    putIntBe(enc, 16, h[0]);
    putIntBe(enc, 20, h[1]);
    putIntBe(enc, 24, h[2]);
    putIntBe(enc, 28, h[3]);
    enc[36] = ENCODED_TRAILER;
    return new MD5Digest(enc);
  }

  /**
   * One C {@code MD5Transform}: feed the 64 staged bytes (post-memcpy
   * memory, read low-to-high) to the provider, then export the chaining
   * value to {@code buf} BEFORE any later aliased input read. The
   * provider buffer stays empty (whole blocks only), so its serialized
   * form is always the 37-byte empty-buffer layout; anything else fails
   * loudly instead of hashing wrongly.
   */
  private static void transform(NativeSegment cseg, long cbase, MD5Digest digest, byte[] block) {
    for (int i = 0; i < BLOCK; i++) {
      block[i] = cseg.getByte(add(cbase, IN_OFF + i));
    }
    digest.update(block, 0, BLOCK);
    byte[] st = digest.getEncodedState();
    if (st.length != 37) {
      throw providerBuffered(st.length);
    }
    cseg.setInt(add(cbase, BUF_OFF), getIntBe(st, 16));
    cseg.setInt(add(cbase, BUF_OFF + 4), getIntBe(st, 20));
    cseg.setInt(add(cbase, BUF_OFF + 8), getIntBe(st, 24));
    cseg.setInt(add(cbase, BUF_OFF + 12), getIntBe(st, 28));
  }

  /** B3 cold refusal builder for the provider-state tripwire in {@link #transform}. */
  private static IllegalStateException providerBuffered(int stateLength) {
    return new IllegalStateException(
        "REFUSED: MD5 provider left a non-empty buffer (state " + stateLength + " bytes)");
  }

  /** Forward byte copy with live reads; each access is span-checked. */
  private static void copyBytes(
      NativeSegment src, long srcOff, NativeSegment dst, long dstOff, long n) {
    for (long i = 0; i < n; i++) {
      dst.setByte(add(dstOff, i), src.getByte(add(srcOff, i)));
    }
  }

  /** Forward zero fill; each access is span-checked. */
  private static void zeroBytes(NativeSegment seg, long off, long n) {
    for (long i = 0; i < n; i++) {
      seg.setByte(add(off, i), (byte) 0);
    }
  }

  /**
   * Target-defined bounds: the complete declared span {@code [base,
   * base+len)} must lie inside the live segment, else REFUSE before any
   * mutation (consistent with the closed/pure posture). Overflow-free:
   * no address addition is performed here.
   */
  private static void requireSpan(NativeSegment seg, long base, long len, String what) {
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw refuseSpan(what, base, len, size);
    }
  }

  private static NativeSegment segOf(Addr a, String op) {
    if (a == null) {
      throw refuseNullAddr(op);
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw refuseNonNative(op, a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseClosedOwner(op);
    }
    return seg;
  }

  /*
   * Outlined span/owner refusal builders (See Note [B3 Compact Cont Inline Budget] in {@link
   * HsHandle}): every `update`/`finish`/`init` path funnels through `requireSpan`/`segOf`, so
   * the message construction lives here and the hot entries pay one branch plus one call.
   * Each message is verbatim (same class, same text); only the formatting moved.
   */

  private static IllegalStateException refuseSpan(String what, long base, long len, long size) {
    return new IllegalStateException(
        "REFUSED: " + what + " span over [" + base + ",+" + len + ") outside 0.." + size);
  }

  private static IllegalStateException refuseNullAddr(String op) {
    return new IllegalStateException("REFUSED: " + op + " with null Addr");
  }

  private static IllegalStateException refuseNonNative(String op, Object profile) {
    return new IllegalStateException(
        "REFUSED: " + op + " needs a native Addr, have " + profile);
  }

  private static IllegalStateException refuseClosedOwner(String op) {
    return new IllegalStateException("REFUSED: " + op + " owner closed or missing");
  }

  /** Checked address arithmetic; overflow faults like an out-of-span access. */
  private static long add(long base, long off) {
    try {
      return Math.addExact(base, off);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("MD5 span arithmetic overflow");
    }
  }

  private static void putIntBe(byte[] b, int at, int v) {
    b[at] = (byte) (v >>> 24);
    b[at + 1] = (byte) (v >>> 16);
    b[at + 2] = (byte) (v >>> 8);
    b[at + 3] = (byte) v;
  }

  private static void putLongBe(byte[] b, int at, long v) {
    putIntBe(b, at, (int) (v >>> 32));
    putIntBe(b, at + 4, (int) v);
  }

  private static int getIntBe(byte[] b, int at) {
    return ((b[at] & 0xFF) << 24)
        | ((b[at + 1] & 0xFF) << 16)
        | ((b[at + 2] & 0xFF) << 8)
        | (b[at + 3] & 0xFF);
  }

  private static long getLongBe(byte[] b, int at) {
    return (((long) getIntBe(b, at)) << 32) | (getIntBe(b, at + 4) & 0xFFFFFFFFL);
  }

  private static int getIntLe(byte[] b, int at) {
    return (b[at] & 0xFF)
        | ((b[at + 1] & 0xFF) << 8)
        | ((b[at + 2] & 0xFF) << 16)
        | ((b[at + 3] & 0xFF) << 24);
  }
}
