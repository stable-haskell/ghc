// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteOrder;
import java.util.Arrays;

// W34AL: single-pass truncating-to-flooring divMod derivation for BigNatOps.
//
// Keeps BigNatOps hot entrypoints under HotSpot C2's FreqInlineSize budget
// while eliminating input long[] clones, re-division, BigInteger fallbacks,
// and intermediate Con[] array allocations when deriving (div, mod) from a
// cached (quot, rem) pair on the same operands.
//
// Note [Single-guard div/mod operand snapshot]
//
// Every 1..5-limb divider leg below used to read each operand limb through
// `conLimb` on every pass (compare, subtract, floor adjust): one
// SwitchPoint-guarded `wordsIfUnpinned` view fetch per limb read, so a
// same-length 5-limb division paid ~20 guarded fetches before any
// arithmetic. Each leg now fetches its operands' `words[]` views ONCE via
// `snapshotView` (the same `HEAP_WORDS_LE` + `eff <= view.length` gate the
// reader uses, so a missing or short view keeps the exact `conLimb`
// fallback limb for limb, including `W1` and pinned shapes) and reads every
// later pass as a plain array load. Pure duplicate-fetch fusion, zero
// behavior change: output limbs, trims, packs, charges, and decline shapes
// are identical. 100% general (INV-QUAL-006): the snapshot keys only on
// effective limb counts, never on benchmark names, symbols, widths, or
// values.
final class BigNatFastArithShow {
  private BigNatFastArithShow() {}

  private static final boolean HEAP_WORDS_LE =
      ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  private static final int INVALID = Integer.MIN_VALUE;

  /**
   * P2 sub2x remediation: single-pass {@code (sign, eff)} probe. Walks the
   * backing once and packs {@code sign} in the high 32 bits ({@link
   * #INVALID} when malformed, exactly the old {@code conSign} contract) and
   * {@code eff} in the low 32 (exactly the old {@code conEff} contract,
   * including {@code 0} for a zero magnitude). Replaces the old sign-walk
   * plus eff-walk pair on every divmod pair leg (two full limb walks per
   * operand per {@code quotRem}/{@code divMod} become one); pure probe
   * fusion, zero behavior change.
   */
  private static long signEffOf(Con c) {
    if (c instanceof Con.W1 w) {
      if (c.info == null || c.info.tag != 1) {
        return (((long) INVALID) << 32) | (0xFFFFFFFFL);
      }
      int sign = Long.signum(w.w0);
      int eff = w.w0 == 0L ? 0 : 1;
      return (((long) sign) << 32) | (eff & 0xFFFFFFFFL);
    }
    if (c instanceof Con.R1 r && c.info != null && r.r0 instanceof ByteArray ba) {
      int tag = c.info.tag;
      if (tag != 2 && tag != 3) {
        return (((long) INVALID) << 32) | (0xFFFFFFFFL);
      }
      int raw = ba.length();
      if (raw == 0 || (raw & 7) != 0) {
        return (((long) INVALID) << 32) | (0xFFFFFFFFL);
      }
      int n = raw >>> 3;
      // W295: one guarded view fetch for the whole trim scan (the same
      // `wordsIfUnpinned` gate `snapshotView` uses; `n <= vw.length`
      // keeps every scanned index inside the live backing, where
      // `vw[i]` is exactly limb `i`). The per-limb `readInt64` loop
      // stays bit-identical for pinned, BE, or short views. Zero
      // behavior change: same trimmed count, same sign, same
      // INVALID shapes (general view-shape gating, INV-QUAL-006).
      long[] vw = HEAP_WORDS_LE ? ba.wordsIfUnpinned() : null;
      if (vw != null && n <= vw.length) {
        while (n > 0 && vw[n - 1] == 0L) {
          n--;
        }
      } else {
        while (n > 0 && ba.readInt64((n - 1) << 3) == 0L) {
          n--;
        }
      }
      if (n == 0) {
        return (((long) INVALID) << 32);
      }
      int sign = tag == 2 ? 1 : -1;
      return (((long) sign) << 32) | (n & 0xFFFFFFFFL);
    }
    return (((long) INVALID) << 32) | (0xFFFFFFFFL);
  }

  /** Sign half of {@link #signEffOf} (kept tiny so probe sites inline). */
  private static int packedSign(long packed) {
    return (int) (packed >> 32);
  }

  /** Effective-limb half of {@link #signEffOf} (kept tiny so probe sites inline). */
  private static int packedEff(long packed) {
    return (int) packed;
  }

  private static long conLimb(Con c, int i) {
    if (c instanceof Con.W1 w) {
      if (i != 0) {
        return 0L;
      }
      long x = w.w0;
      return x >= 0L ? x : -x;
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    int raw = ba.length() >>> 3;
    if (i >= raw) {
      return 0L;
    }
    long[] vw = HEAP_WORDS_LE ? ba.wordsIfUnpinned() : null;
    if (vw != null && i < vw.length) {
      return vw[i];
    }
    return ba.readInt64(i << 3);
  }

  // See Note [Single-guard div/mod operand snapshot]: one guarded view
  // fetch per operand per divider leg (never a clone); every later pass
  // reads plain array loads, with the exact `conLimb` fallback for `W1`,
  // pinned, ragged, or short views. Kept tiny so every call site inlines.
  private static long[] snapshotView(Con c, int eff) {
    if (HEAP_WORDS_LE && c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      long[] w = ba.wordsIfUnpinned();
      if (w != null && eff <= w.length) {
        return w;
      }
    }
    return null;
  }

  // See Note [Single-guard div/mod operand snapshot]: bounded scalar read
  // over a leg's one view fetch. For `i < eff` this is exactly `conLimb`
  // (a plain array load on a live view, else the one `readInt64` the old
  // code paid per limb); for `i >= eff` it answers `0`, which is exactly
  // what `conLimb` answers above the trimmed magnitude (`W1` limbs past
  // index 0 are zero by shape, `R1` limbs past `eff` are zero by trim).
  // Kept tiny so every call site inlines.
  private static long limbAt(Con c, long[] v, int eff, int i) {
    if (i >= eff) {
      return 0L;
    }
    return v != null ? v[i] : conLimb(c, i);
  }

  // B3I: view-backed copy shared by `deriveFloorFromTrunc` below (kept
  // tiny so both call sites inline it). A live view copies via one
  // intrinsified arraycopy instead of `n` guarded per-limb reads; the
  // pinned rarity keeps the identical scalar fill. General buffer sizing,
  // zero workload special-casing; bit-identical outputs on every input.
  private static long[] copyViewOrFill(Con c, long[] v, int n) {
    if (v != null) {
      return Arrays.copyOf(v, n);
    }
    long[] out = new long[n];
    for (int i = 0; i < n; i++) {
      out[i] = limbAt(c, v, n, i);
    }
    return out;
  }

  /**
   * W278: unsigned decimal digit count of one limb in pure longs (no
   * {@code long[]} magnitude staging, no chunk vector). Two
   * {@code 10^19}-scaled divisions leave a {@code < 10^19} head whose width
   * is decided by one threshold cascade; zero answers one digit
   * ({@code "0"}), exactly like the decimal engine's empty case.
   */
  // w292-e10: digit thresholds 10^1..10^19 (10^19 in unsigned bits).
  // Static and read-only; sized by decimal place only (INV-QUAL-006).
  private static final long[] POW10_THRESHOLDS = {
      10L, 100L, 1000L, 10000L, 100000L, 1000000L, 10000000L, 100000000L,
      1000000000L, 10000000000L, 100000000000L, 1000000000000L, 10000000000000L,
      100000000000000L, 1000000000000000L, 10000000000000000L, 100000000000000000L,
      1000000000000000000L, 0x8AC7230489E80000L};

  /**
   * W278/w292-e10: unsigned decimal digit count of one limb in pure longs
   * (no {@code long[]} magnitude staging, no chunk vector); zero answers
   * one digit ({@code "0"}), exactly like the decimal engine's empty case.
   * W295: a leading-zeros estimate corrected against
   * {@link #POW10_THRESHOLDS} (see the body) decides the width in about
   * two unsigned compares on the common path. Answers identical to the
   * former binary search on every {@code u < 2^64}.
   */
  static int decimalDigitsUnsigned(long u) {
    if (u == 0L) {
      return 1;
    }
    // W295: leading-zeros estimate plus exact threshold correction.
    // `bits * 1233 >> 12` approximates `floor(bits * log10(2))` within
    // one for every bits in [1, 64], so the estimate lands within one
    // digit of the truth; the two correction loops then settle on the
    // unique `d` with `10^(d-1) <= u < 10^d` by construction (each
    // step strictly moves `d` toward that fixed point, and the
    // `d < 20` / `d > 1` guards keep every table index in [0, 18]).
    // Answers are therefore identical to the binary search above on
    // every `u < 2^64` -- including every power-of-ten seam -- while
    // the common small-value path pays one multiply and about two
    // unsigned compares instead of five search iterations.
    int bits = 64 - Long.numberOfLeadingZeros(u);
    int d = ((bits * 1233) >>> 12) + 1;
    while (d < 20 && Long.compareUnsigned(u, POW10_THRESHOLDS[d - 1]) >= 0) {
      d++;
    }
    while (d > 1 && Long.compareUnsigned(u, POW10_THRESHOLDS[d - 2]) < 0) {
      d--;
    }
    return d;
  }

  // W295: two-digit ASCII pairs "00".."99" for the tiny-Show lane.
  // Static and read-only after class init; indexed only by a value in
  // [0, 100) proven at each site, so every lookup is exact-size and
  // division-free. Sized by decimal place only (INV-QUAL-006).
  private static final byte[] SMALL_PAIRS = buildSmallPairs();

  private static byte[] buildSmallPairs() {
    byte[] t = new byte[200];
    for (int i = 0; i < 100; i++) {
      t[i << 1] = (byte) ('0' + i / 10);
      t[(i << 1) + 1] = (byte) ('0' + i % 10);
    }
    return t;
  }

  /**
   * w292-e10: render exactly {@code end - start} decimal digits of
   * {@code v} (callers guarantee {@code v < 10^(end-start)}) backwards into
   * {@code buf[start..end)}, two digits per unsigned divmod-by-100 -- one
   * division per pair instead of one per digit, and none for a lone
   * trailing digit. Byte-identical to the per-digit divide-by-10 loop it
   * replaces on every admitted input, including zero-padded interior
   * heads and values above {@code Long.MAX_VALUE} (unsigned division and
   * multiply-subtract remainders throughout).
   */
  static void writeTopDecimal(byte[] buf, int start, int end, long v) {
    // W295: exact two-digit head from the pair table -- no unsigned
    // divmod-by-100 on the width-2 tail the small-Show lanes hit most.
    // The caller guarantee `v < 10^(end-start)` makes `v < 100` here,
    // and `v >= 0` keeps the table index in [0, 200) on every input.
    if (end - start == 2 && v >= 0L && v < 100L) {
      int vi = ((int) v) << 1;
      buf[start] = SMALL_PAIRS[vi];
      buf[start + 1] = SMALL_PAIRS[vi + 1];
      return;
    }
    int p = end;
    int width = end - start;
    while (width >= 2) {
      long q = Long.divideUnsigned(v, 100L);
      int c = (int) (v - q * 100L);
      int ones = c - (c / 10) * 10;
      buf[--p] = (byte) ('0' + ones);
      buf[--p] = (byte) ('0' + (c - ones) / 10);
      v = q;
      width -= 2;
    }
    if (width == 1) {
      buf[--p] = (byte) ('0' + (int) v);
    }
  }

  /**
   * W278: exact-size ASCII decimal bytes of one unsigned limb (optional
   * leading {@code '-'}), filled back-to-front by repeated
   * {@code divideUnsigned} by {@code 10^9} pairs. One allocation (the
   * returned buffer) for the whole rendering; bit-identical to the
   * base-{@code 10^19} engine on every {@code u < 2^64}.
   */
  static byte[] decimalBytesSingleUnsigned(long u, boolean neg) {
    if (u == 0L) {
      return new byte[] {(byte) '0'};
    }
    // W295: tiny magnitudes (the overwhelmingly common Show shapes)
    // render division-free from the pair table. The `u >= 0` conjunct
    // is load-bearing: every bit pattern at or above 2^63 is
    // signed-negative yet unsigned-huge, so a bare `u < 100` signed
    // test would wrongly capture it. Byte-identical to the general
    // lane below on every admitted input, sign included.
    if (u >= 0L && u < 10L) {
      return neg
          ? new byte[] {(byte) '-', (byte) ('0' + (int) u)}
          : new byte[] {(byte) ('0' + (int) u)};
    }
    if (u >= 0L && u < 100L) {
      byte[] tiny = new byte[neg ? 3 : 2];
      int vi = ((int) u) << 1;
      if (neg) {
        tiny[0] = (byte) '-';
        tiny[1] = SMALL_PAIRS[vi];
        tiny[2] = SMALL_PAIRS[vi + 1];
      } else {
        tiny[0] = SMALL_PAIRS[vi];
        tiny[1] = SMALL_PAIRS[vi + 1];
      }
      return tiny;
    }
    int digits = decimalDigitsUnsigned(u);
    byte[] buf = new byte[digits + (neg ? 1 : 0)];
    int pos = buf.length;
    long v = u;
    while (Long.compareUnsigned(v, 1000000000L) >= 0) {
      long q = Long.divideUnsigned(v, 1000000000L);
      // w282: 9 digits backwards as four pairs plus the leading digit
      // (four divmod-by-100 steps instead of nine divmod-by-10, zero
      // temporary arrays; chunk < 10^9 fits int). Byte-identical digits.
      int c = (int) (v - q * 1000000000L);
      for (int k = 0; k < 4; k++) {
        // W295: pair-table digits (pos advances two per step exactly
        // as the %10//10 form did); chunk < 10^9 keeps `p` in [0,100).
        int p = (c % 100) << 1;
        c /= 100;
        buf[--pos] = SMALL_PAIRS[p + 1];
        buf[--pos] = SMALL_PAIRS[p];
      }
      buf[--pos] = (byte) ('0' + c);
      v = q;
    }
    // w292-e10: pair-wise tail (one divmod-by-100 per two digits).
    writeTopDecimal(buf, neg ? 1 : 0, pos, v);
    if (neg) {
      buf[0] = (byte) '-';
    }
    return buf;
  }



  private static Con packExact(Info is, Info ip, Info in, int sign, long[] out, int eff) {
    int e = eff;
    while (e > 0 && out[e - 1] == 0L) {
      e--;
    }
    if (e == 0 || sign == 0) {
      return is == null ? null : BigNatOps.boxIS(null, 0L, is);
    }
    if (e == 1) {
      long m = out[0];
      if (sign > 0) {
        if (m >= 0L) {
          return is == null ? null : BigNatOps.boxIS(null, m, is);
        }
      } else {
        if (m == Long.MIN_VALUE) {
          return is == null ? null : BigNatOps.boxIS(null, Long.MIN_VALUE, is);
        }
        if (m > 0L) {
          return is == null ? null : BigNatOps.boxIS(null, -m, is);
        }
      }
      Info use = sign > 0 ? ip : in;
      if (use == null) {
        return null;
      }
      return new Con.R1(use, ByteArray.wrapWords(new long[] {m}, 8));
    }
    Info use = sign > 0 ? ip : in;
    if (use == null) {
      return null;
    }
    return new Con.R1(use, ByteArray.wrapWords(
        out.length == e ? out : Arrays.copyOf(out, e), e << 3));
  }

  // W34AL: truncating-to-flooring pair derivation without re-dividing,
  // input limb-cloning, or intermediate Con[] wrapper allocation.
  static UnboxedRet.RetRR deriveFloorFromTrunc(Con ca, Con cb, Con q, Con r,
      Info is, Info ip, Info in) {
    if (is == null || ip == null || in == null || q == null || r == null) {
      return null;
    }
    // P2 sub2x: one fused probe per operand (was seven separate walks), with
    // the original laziness (exact divisions return before touching ca/cb).
    long pr = signEffOf(r);
    long pq = signEffOf(q);
    int rs = packedSign(pr);
    if (rs == INVALID || packedSign(pq) == INVALID) {
      return null;
    }
    if (rs == 0) {
      return new UnboxedRet.RetRR(q, r);
    }
    long pa = signEffOf(ca);
    long pb = signEffOf(cb);
    int sa = packedSign(pa);
    int sb = packedSign(pb);
    if (sa == INVALID || sb == INVALID || sa == 0 || sb == 0) {
      return null;
    }
    if (sa == sb) {
      return new UnboxedRet.RetRR(q, r);
    }
    int qn = packedEff(pq);
    int bn = packedEff(pb);
    int rn = packedEff(pr);
    if (qn < 0 || bn <= 0 || rn <= 0 || bn < rn) {
      return null;
    }
    // See Note [Single-guard div/mod operand snapshot]: one guarded view
    // fetch per operand for all four passes below (the top compare, the
    // q+1 add, and the b-r subtract were one guarded fetch per limb read
    // before); every read below is a plain array load with the exact
    // conLimb fallback for W1, pinned, or short views.
    long[] qv = snapshotView(q, qn);
    long[] bv = snapshotView(cb, bn);
    long[] rv = snapshotView(r, rn);
    if (bn == rn) {
      int top = 0;
      // W295: live-view top compare as plain array loads (snapshot
      // gate `eff <= view.length` covers every index); the `limbAt`
      // lane below is the exact W1/pinned/short-view fallback.
      if (bv != null && rv != null) {
        for (int i = bn - 1; i >= 0; i--) {
          top = Long.compareUnsigned(bv[i], rv[i]);
          if (top != 0) {
            break;
          }
        }
      } else {
        for (int i = bn - 1; i >= 0; i--) {
          top = Long.compareUnsigned(limbAt(cb, bv, bn, i), limbAt(r, rv, rn, i));
          if (top != 0) {
            break;
          }
        }
      }
      if (top <= 0) {
        return null;
      }
    }
    // B3: exact-size q+1 increment (the old qn+1 over-alloc forced a
    // packExact trim+copy on the common no-overflow path). Increment the
    // exact copy in place; only a full-magnitude carry extends by one limb
    // (q = 2^(64k)-1, vanishingly rare and still exact).
    // B3I: view-backed copy via `copyViewOrFill` (one intrinsified
    // arraycopy on a live view instead of `qn` guarded per-limb reads).
    long[] qm = copyViewOrFill(q, qv, qn);
    long carry = 1L;
    int qi = 0;
    while (carry != 0L && qi < qn) {
      long s = qm[qi] + carry;
      carry = Long.compareUnsigned(s, qm[qi]) < 0 ? 1L : 0L;
      qm[qi] = s;
      qi++;
    }
    int qe = carry != 0L ? qn + 1 : qn;
    long[] qAlloc = qm;
    if (carry != 0L) {
      qAlloc = Arrays.copyOf(qm, qe);
      qAlloc[qn] = carry;
    }
    Con q2 = packExact(is, ip, in, -1, qAlloc, qe);
    if (q2 == null) {
      return null;
    }
    // B3I: view-backed `b - r` minuend via `copyViewOrFill` (see the
    // `q+1` copy above); the in-place subtract and borrow recurrence
    // below are untouched, so outputs are bit-identical.
    long[] mm = copyViewOrFill(cb, bv, bn);
    long borrow = 0L;
    for (int i = 0; i < bn; i++) {
      long x = mm[i];
      long y = limbAt(r, rv, rn, i);
      long d = x - y - borrow;
      borrow = Long.compareUnsigned(x, y) < 0
          || (borrow != 0L && x - y == 0L) ? 1L : 0L;
      mm[i] = d;
    }
    if (borrow != 0L) {
      return null;
    }
    Con m = packExact(is, ip, in, sb, mm, bn);
    if (m == null) {
      return null;
    }
    return new UnboxedRet.RetRR(q2, m);
  }

  // W34AO: zero-input-clone 1..4-limb unsigned divider for the
  // `integer-divmod` 64..256-bit shapes.
  //
  // Both magnitudes are read through `conLimb` (zero-copy `words[]` view
  // when unpinned, else one `readInt64` per limb — never a
  // `magLimbsCons`/`readMagLimbsNoCopy` clone) into scalar locals and
  // divided with pure registers. The 1-limb-divisor leg runs straight
  // top-down `quot128` steps; the 2..4-by-2..4 leg runs the same
  // normalized base-2^64 Knuth D as `BigNatOps.quotRemSmall` (identical
  // qhat clamp, adjust loop, and single add-back) over scalar `u0..u4`
  // and `v0..v3` — zero scratch `long[]`, zero per-digit `prod`, zero
  // `Arrays.copyOf` trims. Only the exact-size trimmed quotient and
  // remainder backings are allocated (empty array means zero).
  //
  // Returns the trimmed truncating `[qm, rm]` pair, or null when the shape
  // belongs to another leg: `bn <= 0` (caller owns zero), `an > 4 ||
  // bn > 4` (wide leg), `an <= bn` (the `|a| <= |b|` shortcut and the
  // same-length leg own those), both sides at most 2 limbs (the scalar
  // leg owns those), or a ragged zero top limb (the exact leg owns it).
  static long[][] quotRemTruncSmall(Con ca, Con cb, int an, int bn) {
    if (ca == null || cb == null || bn <= 0 || an <= bn || an > 4 || bn > 4) {
      return null;
    }
    if (an <= 2 && bn <= 2) {
      return null;
    }
    // See Note [Single-guard div/mod operand snapshot]: one guarded view
    // fetch per operand for the whole scalar leg (was one guarded fetch
    // per limb read); every scalar below is a plain array load, with the
    // exact `conLimb` fallback for `W1`, pinned, or short views.
    long[] av = snapshotView(ca, an);
    long[] bv = snapshotView(cb, bn);
    // W295: when both single-guard views are live, the eight scalars
    // are plain array loads (the snapshot gate `eff <= view.length`
    // makes every `i < eff` load in-bounds, and `i >= eff` answers 0
    // exactly as `limbAt` does); otherwise the exact `limbAt` lane
    // below serves W1, pinned, or short views limb-for-limb.
    long a0;
    long a1;
    long a2;
    long a3;
    long b0;
    long b1;
    long b2;
    long b3;
    if (av != null && bv != null) {
      a0 = av[0];
      a1 = an > 1 ? av[1] : 0L;
      a2 = an > 2 ? av[2] : 0L;
      a3 = an > 3 ? av[3] : 0L;
      b0 = bv[0];
      b1 = bn > 1 ? bv[1] : 0L;
      b2 = bn > 2 ? bv[2] : 0L;
      b3 = bn > 3 ? bv[3] : 0L;
    } else {
      a0 = limbAt(ca, av, an, 0);
      a1 = limbAt(ca, av, an, 1);
      a2 = limbAt(ca, av, an, 2);
      a3 = limbAt(ca, av, an, 3);
      b0 = limbAt(cb, bv, bn, 0);
      b1 = limbAt(cb, bv, bn, 1);
      b2 = limbAt(cb, bv, bn, 2);
      b3 = limbAt(cb, bv, bn, 3);
    }
    long aTop = an == 4 ? a3 : an == 3 ? a2 : a1;
    long bTop = bn == 4 ? b3 : bn == 3 ? b2 : bn == 2 ? b1 : b0;
    if (aTop == 0L || bTop == 0L) {
      return null;
    }
    if (bn == 1) {
      return quotRem1Limb(a0, a1, a2, a3, an, b0);
    }
    return quotRemKnuth44(a0, a1, a2, a3, an, b0, b1, b2, b3, bn);
  }

  // W34AT: zero-clone `$jvmDirect` entry for `integerQuotRemLimbsDirect`
  // (and the eager `integerQuotRem`): `an == bn` (non-zero canonical
  // magnitudes at any width — the `<= 5`-limb lane below plus the
  // width-general `quotRemSameLenWide` lane; see Note [Width-general
  // same-length direct div/mod]) plus `an > bn` (`an <= 5`, `bn <= 4`)
  // with zero input `long[]` clones (limbs read via `conLimb`:
  // zero-copy `words[]` view when unpinned, else one `readInt64` per
  // limb) and zero intermediate `Con[2]`/`long[][]` wrapper arrays for
  // the `an == bn` lane. Same-length magnitudes compare top-down:
  // `|a| < |b|` declines (the caller owns the `q = 0, r = a` alias leg
  // with its canonical sharing discipline); `|a| == |b|` answers
  // `(+-1, 0)`; `|a| > |b|` answers `|q| = 1` when `|a| - |b| < |b|`
  // (always true when the MSB of `b` is set, checked in one pass) and
  // declines when `|q| >= 2` (the scalar/Knuth lane owns that).
  // `an > bn` delegates to `quotRemTruncSmall` (3..4 limbs, both
  // `bn == 1` and Knuth legs) plus a dedicated 5-limb/1-limb `quot128`
  // chain; wider diff-length or ragged shapes decline to the caller's
  // `truncShortCon`/`truncKnuthCon` legs.
  // Returns freshly packed canonical `Con` outputs (never the inputs, so
  // the caller's `chargeDirect`/`chargeCon` accounting matches the limb
  // legs bit-for-bit), or `null` exactly when another leg owns the shape.
  //
  // Note [Width-general same-length direct div/mod]
  //
  // The `an == bn` single-subtract probe is width-general: comparing the
  // two magnitudes top-down decides `|q|` in `{0, 1}` at every width
  // (equal answers `(+-1, 0)`; less declines to the caller's `q = 0`
  // alias leg; greater answers `|q| = 1` exactly when the single
  // subtract lands below `|b|`, else declines to the multi-quotient
  // legs). The outlined `quotRemSameLenWide` / `divModSameLenWide`
  // helpers run that probe over one `snapshotView` per operand (see Note
  // [Single-guard div/mod operand snapshot]), so a wide same-length
  // pair — e.g. the per-round `(acc + t) mod modulus` same-width step of
  // modular multiply-add loops — answers in O(n) with zero input clones
  // and zero `Con[]` wrappers instead of falling through to the
  // caller-extracted `truncShortCon` / `floorShortCon` / Knuth legs.
  // Gating is only on probed effective lengths and magnitude order (never
  // on benchmark names, symbols, widths, or values, INV-QUAL-006), and
  // every decline shape is preserved bit-for-bit (the callers keep the
  // `|a| <= |b|` shortcut, the `|q| >= 2` Knuth legs, and the malformed
  // / zero / ragged refusals). The helpers stay outlined so the hot
  // entries keep their HotSpot C2 FreqInlineSize budget.
  static UnboxedRet.RetRR quotRemSameLenWide(Con ca, Con cb, int n, int sa, int qs,
      Info is, Info ip, Info in) {
    // See Note [Single-guard div/mod operand snapshot]: one guarded view
    // fetch per operand; every pass below reads plain array loads with the
    // exact `conLimb` fallback for `W1`, pinned, or short views.
    long[] av = snapshotView(ca, n);
    long[] bv = snapshotView(cb, n);
    int top = 0;
    for (int i = n - 1; i >= 0; i--) {
      long ai = av != null ? av[i] : conLimb(ca, i);
      long bi = bv != null ? bv[i] : conLimb(cb, i);
      top = Long.compareUnsigned(ai, bi);
      if (top != 0) {
        break;
      }
    }
    if (top == 0) {
      Con q = BigNatOps.boxIS(null, qs == 1 ? 1L : -1L, is);
      Con r = BigNatOps.boxIS(null, 0L, is);
      if (q == null || r == null) {
        return null;
      }
      return new UnboxedRet.RetRR(q, r);
    }
    if (top < 0) {
      return null;
    }
    // |a| > |b|: single-subtract probe. |q| == 1 iff |a| - |b| < |b|.
    long[] d = new long[n];
    long borrow = 0L;
    for (int i = 0; i < n; i++) {
      long x = av != null ? av[i] : conLimb(ca, i);
      long y = bv != null ? bv[i] : conLimb(cb, i);
      long dd = x - y - borrow;
      borrow = Long.compareUnsigned(x, y) < 0
          || (borrow != 0L && x - y == 0L) ? 1L : 0L;
      d[i] = dd;
    }
    if (borrow != 0L) {
      return null;
    }
    int de = n;
    while (de > 0 && d[de - 1] == 0L) {
      de--;
    }
    boolean dLtB = de < n;
    if (!dLtB) {
      int c = 0;
      for (int i = n - 1; i >= 0; i--) {
        long di = i < de ? d[i] : 0L;
        long bi = bv != null ? bv[i] : conLimb(cb, i);
        c = Long.compareUnsigned(di, bi);
        if (c != 0) {
          break;
        }
      }
      dLtB = c < 0;
    }
    if (!dLtB) {
      return null;
    }
    Con q = BigNatOps.boxIS(null, qs == 1 ? 1L : -1L, is);
    Con r = packExact(is, ip, in, sa, d, de);
    if (q == null || r == null) {
      return null;
    }
    return new UnboxedRet.RetRR(q, r);
  }

  static UnboxedRet.RetRR quotRemTruncSmallDirect(Con ca, Con cb, Info is, Info ip, Info in) {
    if (ca == null || cb == null || is == null || ip == null || in == null) {
      return null;
    }
    // P2 sub2x: one fused probe per operand (was four separate walks).
    long pa = signEffOf(ca);
    long pb = signEffOf(cb);
    int sa = packedSign(pa);
    int sb = packedSign(pb);
    if (sa == INVALID || sb == INVALID || sb == 0 || sa == 0) {
      return null;
    }
    int an = packedEff(pa);
    int bn = packedEff(pb);
    if (an <= 0 || bn <= 0 || an < bn) {
      return null;
    }
    // See Note [Width-general same-length direct div/mod]: the an == bn
    // lane below is width-general (the outlined helper owns an > 5); the
    // an > bn lane keeps the 1..5-limb scalar/Knuth shapes except for the
    // width-general single-limb lane (`bn == 1`, any `an`), which answers
    // below on the same bit-identical recurrence.
    if (an != bn && bn != 1 && (bn > 4 || an > 5)) {
      return null;
    }
    int qs = sa == sb ? 1 : -1;
    if (an == bn) {
      if (an > 5) {
        return quotRemSameLenWide(ca, cb, an, sa, qs, is, ip, in);
      }
      // See Note [Single-guard div/mod operand snapshot].
      long[] av = snapshotView(ca, an);
      long[] bv = snapshotView(cb, bn);
      int top = 0;
      for (int i = an - 1; i >= 0; i--) {
        long ai = av != null ? av[i] : conLimb(ca, i);
        long bi = bv != null ? bv[i] : conLimb(cb, i);
        top = Long.compareUnsigned(ai, bi);
        if (top != 0) {
          break;
        }
      }
      if (top == 0) {
        Con q = BigNatOps.boxIS(null, qs == 1 ? 1L : -1L, is);
        Con r = BigNatOps.boxIS(null, 0L, is);
        if (q == null || r == null) {
          return null;
        }
        return new UnboxedRet.RetRR(q, r);
      }
      if (top < 0) {
        return null;
      }
      // |a| > |b|: single-subtract probe. |q| == 1 iff |a| - |b| < |b|.
      long[] d = new long[an];
      long borrow = 0L;
      for (int i = 0; i < an; i++) {
        long x = av != null ? av[i] : conLimb(ca, i);
        long y = bv != null ? bv[i] : conLimb(cb, i);
        long dd = x - y - borrow;
        borrow = Long.compareUnsigned(x, y) < 0
            || (borrow != 0L && x - y == 0L) ? 1L : 0L;
        d[i] = dd;
      }
      if (borrow != 0L) {
        return null;
      }
      int de = an;
      while (de > 0 && d[de - 1] == 0L) {
        de--;
      }
      if (de == 0) {
        Con q = BigNatOps.boxIS(null, qs == 1 ? 1L : -1L, is);
        Con r = BigNatOps.boxIS(null, 0L, is);
        if (q == null || r == null) {
          return null;
        }
        return new UnboxedRet.RetRR(q, r);
      }
      boolean dLtB = de < bn;
      if (!dLtB) {
        if (de > bn) {
          return null;
        }
        int c = 0;
        for (int i = bn - 1; i >= 0; i--) {
          long di = i < de ? d[i] : 0L;
          long bi = bv != null ? bv[i] : conLimb(cb, i);
          c = Long.compareUnsigned(di, bi);
          if (c != 0) {
            break;
          }
        }
        dLtB = c < 0;
      }
      if (!dLtB) {
        return null;
      }
      Con q = BigNatOps.boxIS(null, qs == 1 ? 1L : -1L, is);
      Con r = packExact(is, ip, in, sa, d, de);
      if (q == null || r == null) {
        return null;
      }
      return new UnboxedRet.RetRR(q, r);
    }
    // an > bn from here.
    long[][] tq;
    if (bn == 1) {
      // W34B2: the width-general single-limb lane answers every `an > 1`
      // shape on the same bit-identical `quot128` recurrence the retired
      // 5x1 inline chain and the 3..4-limb `quotRem1Limb` leg ran (plus
      // the newly covered `an == 2` and `an > 5`, which both used to
      // decline to the clone-and-redivide legs). One `snapshotView`
      // fetch per operand for the whole entry (see Note [Single-guard
      // div/mod operand snapshot]).
      long[] bv = snapshotView(cb, bn);
      tq = quotRemWide1(ca, an, limbAt(cb, bv, bn, 0));
      if (tq == null) {
        return null;
      }
    } else {
      tq = quotRemTruncSmall(ca, cb, an, bn);
      if (tq == null) {
        return null;
      }
    }
    Con q = packExact(is, ip, in, qs, tq[0], tq[0].length);
    Con r = packExact(is, ip, in, sa, tq[1], tq[1].length);
    if (q == null || r == null) {
      return null;
    }
    // Defensive: quotRemTruncSmall declines |a| <= |b|, so a zero quotient
    // here would alias the caller's shortcut discipline; never emit it.
    return new UnboxedRet.RetRR(q, r);
  }

  // W34AO: flooring counterpart of `quotRemTruncSmall` for the
  // `divMod` half of `integer-divmod/checkPair`. Runs the truncating
  // divider above, then folds the opposite-sign adjustment (`q + 1`,
  // `|b| - |r|`) over the same scalar-reachable limbs — never a
  // truncating `Con` pair adjusted via `integerSub`/`integerAdd`.
  // Returns the trimmed flooring `[qm, rm]` pair, or null exactly when
  // `quotRemTruncSmall` declines (plus a defensive null when the
  // subtraction borrows out, which an exact remainder never does).
  /**
   * B3: outlined {@link #quotRemFloorSmall} {@code |b| - |r|} tail (cold
   * opposite-sign remainder shaping). One guarded view fetch plus one
   * in-place subtract over a fresh exact-size minuend; the borrow-out
   * refusal and the trim are verbatim, so outputs are bit-identical on
   * every shape. General limb-count sizing only, zero workload
   * special-casing (INV-QUAL-006).
   */
  private static long[] floorSmallRemTail(Con cb, int bn, long[] rm) {
    // See Note [Single-guard div/mod operand snapshot].
    long[] bvs = snapshotView(cb, bn);
    long[] mm = new long[bn];
    long borrow = 0L;
    for (int i = 0; i < bn; i++) {
      long x = bvs != null ? bvs[i] : conLimb(cb, i);
      long y = i < rm.length ? rm[i] : 0L;
      long d = x - y - borrow;
      borrow = Long.compareUnsigned(x, y) < 0
          || (borrow != 0L && x - y == 0L) ? 1L : 0L;
      mm[i] = d;
    }
    if (borrow != 0L) {
      return null;
    }
    int me = bn;
    while (me > 0 && mm[me - 1] == 0L) {
      me--;
    }
    return me == bn ? mm : Arrays.copyOf(mm, me);
  }

  static long[][] quotRemFloorSmall(Con ca, Con cb, int an, int bn, int aSign, int bSign) {
    long[][] tq = quotRemTruncSmall(ca, cb, an, bn);
    if (tq == null || tq[1].length == 0 || aSign == bSign) {
      return tq;
    }
    long[] qm = tq[0];
    long[] rm = tq[1];
    // B3: in-place q+1 increment over the fresh truncating quotient (the
    // retired `Arrays.copyOf(qm, qm.length)` duplicated a just-allocated
    // exact-size array on every flooring division; `qm` is owned here --
    // `quotRem1Limb`/`quotRemKnuth44` allocate it fresh per call, and the
    // length-0 `EMPTY_MAG` path below never writes before extending).
    // Only a full-magnitude carry extends by one limb.
    long[] qq = qm;
    long carry = 1L;
    int qi = 0;
    while (carry != 0L && qi < qq.length) {
      long s = qq[qi] + carry;
      carry = Long.compareUnsigned(s, qq[qi]) < 0 ? 1L : 0L;
      qq[qi] = s;
      qi++;
    }
    if (carry != 0L) {
      qq = Arrays.copyOf(qq, qq.length + 1);
      qq[qq.length - 1] = carry;
    }
    long[] mmT = floorSmallRemTail(cb, bn, rm);
    if (mmT == null) {
      return null;
    }
    return new long[][] {qq, mmT};
  }

  // Flooring counterpart of `quotRemTruncSmallDirect` for the `divMod`,
  // `div` and `mod` entries: the same fused-probe, zero-clone lane (same
  // decline shapes, same canonical packing via `packExact`), with the
  // opposite-sign adjustment folded before `Con` construction — never a
  // re-divide, never `BigInteger`, never caller-extracted limb clones,
  // never a truncating `Con` pair adjusted via `integerSub` /
  // `integerAdd`. The `an == bn` lane is width-general via the outlined
  // `divModSameLenWide` helper (see Note [Width-general same-length
  // direct div/mod]); only the `an > bn` lane keeps the 1..5-limb
  // shapes. Gates only on effective limb counts (INV-QUAL-006);
  // bit-identical to the `floorShortCon` / `floorKnuthCon` legs it
  // short-circuits. Only the `needQ` / `needR` sides are packed; the
  // magnitudes for both sides are still computed (the floor adjustment
  // needs the remainder either way).
  //
  // See Note [Width-general same-length direct div/mod].
  static UnboxedRet.RetRR divModSameLenWide(Con ca, Con cb, int n, int sa, int sb,
      Info is, Info ip, Info in, boolean needQ, boolean needR) {
    // See Note [Single-guard div/mod operand snapshot]: one guarded view
    // fetch per operand; every pass below reads plain array loads with the
    // exact `conLimb` fallback for `W1`, pinned, or short views.
    long[] av = snapshotView(ca, n);
    long[] bv = snapshotView(cb, n);
    int top = 0;
    for (int i = n - 1; i >= 0; i--) {
      long ai = av != null ? av[i] : conLimb(ca, i);
      long bi = bv != null ? bv[i] : conLimb(cb, i);
      top = Long.compareUnsigned(ai, bi);
      if (top != 0) {
        break;
      }
    }
    if (top == 0) {
      // |a| == |b|: exact, so floor == trunc.
      Con q = needQ ? BigNatOps.boxIS(null, sa == sb ? 1L : -1L, is) : null;
      Con r = needR ? BigNatOps.boxIS(null, 0L, is) : null;
      if ((needQ && q == null) || (needR && r == null)) {
        return null;
      }
      return new UnboxedRet.RetRR(q, r);
    }
    if (top < 0) {
      return null;
    }
    // |a| > |b|: single-subtract probe. |q| == 1 iff |a| - |b| < |b|.
    long[] d = new long[n];
    long borrow = 0L;
    for (int i = 0; i < n; i++) {
      long x = av != null ? av[i] : conLimb(ca, i);
      long y = bv != null ? bv[i] : conLimb(cb, i);
      long dd = x - y - borrow;
      borrow = Long.compareUnsigned(x, y) < 0
          || (borrow != 0L && x - y == 0L) ? 1L : 0L;
      d[i] = dd;
    }
    if (borrow != 0L) {
      return null;
    }
    int de = n;
    while (de > 0 && d[de - 1] == 0L) {
      de--;
    }
    boolean dLtB = de < n;
    if (!dLtB) {
      int c = 0;
      for (int i = n - 1; i >= 0; i--) {
        long di = i < de ? d[i] : 0L;
        long bi = bv != null ? bv[i] : conLimb(cb, i);
        c = Long.compareUnsigned(di, bi);
        if (c != 0) {
          break;
        }
      }
      dLtB = c < 0;
    }
    if (!dLtB) {
      return null;
    }
    if (sa == sb) {
      Con q = needQ ? BigNatOps.boxIS(null, 1L, is) : null;
      Con r = needR ? packExact(is, ip, in, sa, d, de) : null;
      if ((needQ && q == null) || (needR && r == null)) {
        return null;
      }
      return new UnboxedRet.RetRR(q, r);
    }
    // Opposite signs, inexact: q = -2, m = |b| - d (d < |b|, no borrow-out).
    Con q = needQ ? BigNatOps.boxIS(null, -2L, is) : null;
    Con r = null;
    if (needR) {
      // See Note [Single-guard div/mod operand snapshot]: `bv` is the
      // leg's one view fetch; `d` is already a plain array.
      long[] mm = new long[n];
      long br = 0L;
      for (int i = 0; i < n; i++) {
        long x = bv != null ? bv[i] : conLimb(cb, i);
        long y = i < de ? d[i] : 0L;
        long dd = x - y - br;
        br = Long.compareUnsigned(x, y) < 0
            || (br != 0L && x - y == 0L) ? 1L : 0L;
        mm[i] = dd;
      }
      if (br != 0L) {
        return null;
      }
      int me = n;
      while (me > 0 && mm[me - 1] == 0L) {
        me--;
      }
      r = packExact(is, ip, in, sb, mm, me);
      if (r == null) {
        return null;
      }
    }
    if (needQ && q == null) {
      return null;
    }
    return new UnboxedRet.RetRR(q, r);
  }

  static UnboxedRet.RetRR divModFloorSmallDirect(Con ca, Con cb,
      Info is, Info ip, Info in, boolean needQ, boolean needR) {
    if (ca == null || cb == null || is == null || ip == null || in == null) {
      return null;
    }
    long pa = signEffOf(ca);
    long pb = signEffOf(cb);
    int sa = packedSign(pa);
    int sb = packedSign(pb);
    if (sa == INVALID || sb == INVALID || sb == 0 || sa == 0) {
      return null;
    }
    int an = packedEff(pa);
    int bn = packedEff(pb);
    if (an <= 0 || bn <= 0 || an < bn) {
      return null;
    }
    // See Note [Width-general same-length direct div/mod]: the an == bn
    // lane below is width-general (the outlined helper owns an > 5); the
    // an > bn lane keeps the 1..5-limb scalar/Knuth shapes except for the
    // width-general single-limb lane (`bn == 1`, any `an`), which answers
    // below on the same bit-identical recurrence.
    if (an != bn && bn != 1 && (bn > 4 || an > 5)) {
      return null;
    }
    if (an == bn) {
      if (an > 5) {
        return divModSameLenWide(ca, cb, an, sa, sb, is, ip, in, needQ, needR);
      }
      // See Note [Single-guard div/mod operand snapshot].
      long[] av = snapshotView(ca, an);
      long[] bv = snapshotView(cb, bn);
      int top = 0;
      for (int i = an - 1; i >= 0; i--) {
        long ai = av != null ? av[i] : conLimb(ca, i);
        long bi = bv != null ? bv[i] : conLimb(cb, i);
        top = Long.compareUnsigned(ai, bi);
        if (top != 0) {
          break;
        }
      }
      if (top == 0) {
        // |a| == |b|: exact, so floor == trunc.
        Con q = needQ ? BigNatOps.boxIS(null, sa == sb ? 1L : -1L, is) : null;
        Con r = needR ? BigNatOps.boxIS(null, 0L, is) : null;
        if ((needQ && q == null) || (needR && r == null)) {
          return null;
        }
        return new UnboxedRet.RetRR(q, r);
      }
      if (top < 0) {
        return null;
      }
      // |a| > |b|: single-subtract probe. |q| == 1 iff |a| - |b| < |b|.
      long[] d = new long[an];
      long borrow = 0L;
      for (int i = 0; i < an; i++) {
        long x = av != null ? av[i] : conLimb(ca, i);
        long y = bv != null ? bv[i] : conLimb(cb, i);
        long dd = x - y - borrow;
        borrow = Long.compareUnsigned(x, y) < 0
            || (borrow != 0L && x - y == 0L) ? 1L : 0L;
        d[i] = dd;
      }
      if (borrow != 0L) {
        return null;
      }
      int de = an;
      while (de > 0 && d[de - 1] == 0L) {
        de--;
      }
      boolean dLtB = de < bn;
      if (!dLtB) {
        if (de > bn) {
          return null;
        }
        int c = 0;
        for (int i = bn - 1; i >= 0; i--) {
          long di = i < de ? d[i] : 0L;
          long bi = bv != null ? bv[i] : conLimb(cb, i);
          c = Long.compareUnsigned(di, bi);
          if (c != 0) {
            break;
          }
        }
        dLtB = c < 0;
      }
      if (!dLtB) {
        return null;
      }
      if (sa == sb) {
        Con q = needQ ? BigNatOps.boxIS(null, 1L, is) : null;
        Con r = needR ? packExact(is, ip, in, sa, d, de) : null;
        if ((needQ && q == null) || (needR && r == null)) {
          return null;
        }
        return new UnboxedRet.RetRR(q, r);
      }
      // Opposite signs, inexact: q = -2, m = |b| - d (d < |b|, no borrow-out).
      Con q = needQ ? BigNatOps.boxIS(null, -2L, is) : null;
      Con r = null;
      if (needR) {
        // See Note [Single-guard div/mod operand snapshot]: `bv` is the
        // leg's one view fetch; `d` is already a plain array.
        long[] mm = new long[bn];
        long br = 0L;
        for (int i = 0; i < bn; i++) {
          long x = bv != null ? bv[i] : conLimb(cb, i);
          long y = i < de ? d[i] : 0L;
          long dd = x - y - br;
          br = Long.compareUnsigned(x, y) < 0
              || (br != 0L && x - y == 0L) ? 1L : 0L;
          mm[i] = dd;
        }
        if (br != 0L) {
          return null;
        }
        int me = bn;
        while (me > 0 && mm[me - 1] == 0L) {
          me--;
        }
        r = packExact(is, ip, in, sb, mm, me);
        if (r == null) {
          return null;
        }
      }
      if (needQ && q == null) {
        return null;
      }
      return new UnboxedRet.RetRR(q, r);
    }
    // an > bn from here.
    if (bn == 1) {
      // W34B2: the width-general single-limb lane answers every `an > 1`
      // shape on the same bit-identical `quot128` recurrence the retired
      // 5x1 inline chain ran (plus the newly covered `an == 2..4` and
      // `an > 5`, which both used to decline into `quotRemFloorSmall`
      // and the clone-and-redivide legs). The opposite-sign adjustment
      // folds over the lane outputs exactly like the retired chain
      // (`q + 1`, `|b| - |r|`); inexactness still needs the remainder,
      // so both magnitudes are computed while only the needed sides
      // pack. One `snapshotView` fetch per operand for the whole entry
      // (see Note [Single-guard div/mod operand snapshot]).
      long[] bvs = snapshotView(cb, bn);
      long b0 = limbAt(cb, bvs, bn, 0);
      long[][] tq = quotRemWide1(ca, an, b0);
      if (tq == null) {
        return null;
      }
      long[] qm = tq[0];
      long[] rm = tq[1];
      if (qm.length == 0) {
        return null;
      }
      long rem = rm.length == 0 ? 0L : rm[0];
      if (sa != sb && rem != 0L) {
        // B3 (See Note [B3 BigNat-Compact Hot-Path Budget] in
        // BigNatOps): in-place q+1 increment over the fresh exact-size
        // quotient `quotRemWide1` just allocated (owned here, never a
        // caller view, so no copy is needed to preserve sharing). The
        // retired `Arrays.copyOf(qm, qm.length)` duplicated that fresh
        // array on every opposite-sign flooring division; only a
        // full-magnitude carry extends by one limb.
        long carry = 1L;
        int qi = 0;
        while (carry != 0L && qi < qm.length) {
          long s = qm[qi] + carry;
          carry = Long.compareUnsigned(s, qm[qi]) < 0 ? 1L : 0L;
          qm[qi] = s;
          qi++;
        }
        if (carry != 0L) {
          qm = Arrays.copyOf(qm, qm.length + 1);
          qm[qm.length - 1] = carry;
        }
        rm = new long[] {b0 - rem};
      }
      Con q = needQ ? packExact(is, ip, in, sa == sb ? 1 : -1, qm, qm.length) : null;
      Con r = needR ? packExact(is, ip, in, sb, rm, rm.length) : null;
      if ((needQ && q == null) || (needR && r == null)) {
        return null;
      }
      return new UnboxedRet.RetRR(q, r);
    }
    long[][] fm = quotRemFloorSmall(ca, cb, an, bn, sa, sb);
    if (fm == null) {
      return null;
    }
    Con q = needQ ? packExact(is, ip, in, sa == sb ? 1 : -1, fm[0], fm[0].length) : null;
    Con r = needR ? packExact(is, ip, in, sb, fm[1], fm[1].length) : null;
    if ((needQ && q == null) || (needR && r == null)) {
      return null;
    }
    return new UnboxedRet.RetRR(q, r);
  }

  private static final long[] EMPTY_MAG = new long[0];

  private static final long MASK32 = 0xFFFF_FFFFL;

  // W34AO: unsigned 128-by-64 division step `(u1:u0) / v`, bit-identical to
  // the `BigNatOps` engine (same normalization, same two qhat correction
  // loops). Duplicated here so the zero-clone lane never touches a
  // caller-extracted limb array.
  private static long quot128(long u1, long u0, long v) {
    if (u1 == 0L) {
      return Long.divideUnsigned(u0, v);
    }
    int s = Long.numberOfLeadingZeros(v);
    long vn = v << s;
    long vn1 = vn >>> 32;
    long vn0 = vn & MASK32;
    long un32 = s == 0 ? u1 : (u1 << s) | (u0 >>> (64 - s));
    long un10 = u0 << s;
    long un1 = un10 >>> 32;
    long un0 = un10 & MASK32;
    long q1 = Long.divideUnsigned(un32, vn1);
    long rhat = un32 - q1 * vn1;
    while ((q1 >>> 32) != 0L || Long.compareUnsigned(q1 * vn0, (rhat << 32) | un1) > 0) {
      q1--;
      rhat += vn1;
      if ((rhat >>> 32) != 0L) {
        break;
      }
    }
    long un21 = (un32 << 32) + un1 - q1 * vn;
    long q0 = Long.divideUnsigned(un21, vn1);
    rhat = un21 - q0 * vn1;
    while ((q0 >>> 32) != 0L || Long.compareUnsigned(q0 * vn0, (rhat << 32) | un0) > 0) {
      q0--;
      rhat += vn1;
      if ((rhat >>> 32) != 0L) {
        break;
      }
    }
    return (q1 << 32) | q0;
  }

  // W34AO: 1-limb-divisor leg (`an` in 3..4, `bn == 1`): straight-line
  // top-down `quot128` chain with the same guard-per-position and trim
  // discipline as the `BigNatOps.quotRemSmall` `vn == 1` leg.
  /**
   * B3: outlined {@link #quotRem1Limb} exact-size pack tail (cold result
   * shaping). The hot kernel keeps the four {@code quot128} digits and the
   * trim; the moved pack is verbatim (same sizes, same shared
   * {@link #EMPTY_MAG} zero), so outputs are bit-identical on every shape.
   * General limb-count sizing only, zero workload special-casing
   * (INV-QUAL-006).
   */
  private static long[][] packQuot1Limb(long q0, long q1, long q2, long q3, int qn, long rem) {
    long[] qm;
    if (qn == 4) {
      qm = new long[] {q0, q1, q2, q3};
    } else if (qn == 3) {
      qm = new long[] {q0, q1, q2};
    } else if (qn == 2) {
      qm = new long[] {q0, q1};
    } else if (qn == 1) {
      qm = new long[] {q0};
    } else {
      qm = EMPTY_MAG;
    }
    return new long[][] {qm, rem == 0L ? EMPTY_MAG : new long[] {rem}};
  }

  private static long[][] quotRem1Limb(long a0, long a1, long a2, long a3, int un, long d) {
    long q0 = 0L;
    long q1 = 0L;
    long q2 = 0L;
    long q3 = 0L;
    long rem = 0L;
    if (un > 3) {
      long qi = quot128(rem, a3, d);
      q3 = qi;
      rem = a3 - qi * d;
    }
    if (un > 2) {
      long qi = quot128(rem, a2, d);
      q2 = qi;
      rem = a2 - qi * d;
    }
    if (un > 1) {
      long qi = quot128(rem, a1, d);
      q1 = qi;
      rem = a1 - qi * d;
    }
    {
      long qi = quot128(rem, a0, d);
      q0 = qi;
      rem = a0 - qi * d;
    }
    int qn = un;
    if (qn == 4 && q3 == 0L) {
      qn = 3;
    }
    if (qn == 3 && q2 == 0L) {
      qn = 2;
    }
    if (qn == 2 && q1 == 0L) {
      qn = 1;
    }
    if (qn == 1 && q0 == 0L) {
      qn = 0;
    }
    return packQuot1Limb(q0, q1, q2, q3, qn, rem);
  }

  // W34B2: width-general single-limb-divisor lane for the `an > bn == 1`
  // shapes the 1..5-limb scalar legs decline (`an > 5`, plus `an == 2`
  // which `quotRemTruncSmall` refuses outright). One `snapshotView`
  // fetch (see Note [Single-guard div/mod operand snapshot]), then the
  // same top-down `quot128` chain `quotRemMag` runs on its `vn == 1` leg
  // (bit-identical digits, remainder recurrence, and trim), with zero
  // input `long[]` clones and zero `Con[]` wrappers: only the
  // exact-size trimmed quotient and remainder backings are allocated
  // (empty array means zero). Gating is only on probed effective counts
  // (never on benchmark names, symbols, widths, or values, INV-QUAL-006).
  // `d == 0` and a ragged zero top limb decline exactly like the scalar
  // legs (the callers own the divide-by-zero and shortcut disciplines).
  static long[][] quotRemWide1(Con ca, int an, long d) {
    if (ca == null || d == 0L || an < 2) {
      return null;
    }
    // See Note [Single-guard div/mod operand snapshot]: one guarded view
    // fetch for the whole chain; every digit below reads a plain array
    // load with the exact `conLimb` fallback for `W1`, pinned, or short
    // views.
    long[] av = snapshotView(ca, an);
    if (limbAt(ca, av, an, an - 1) == 0L) {
      return null;
    }
    long[] q = new long[an];
    long rem = 0L;
    for (int i = an - 1; i >= 0; i--) {
      long limb = limbAt(ca, av, an, i);
      long qi = quot128(rem, limb, d);
      q[i] = qi;
      rem = limb - qi * d;
    }
    int qn = an;
    while (qn > 0 && q[qn - 1] == 0L) {
      qn--;
    }
    long[] qm = qn == an ? q : Arrays.copyOf(q, qn);
    long[] rm = rem == 0L ? EMPTY_MAG : new long[] {rem};
    return new long[][] {qm, rm};
  }

  private static long unAt(long u0, long u1, long u2, long u3, long u4, int i) {
    return switch (i) {
      case 0 -> u0;
      case 1 -> u1;
      case 2 -> u2;
      case 3 -> u3;
      case 4 -> u4;
      default -> 0L;
    };
  }

  private static long vnAt(long v0, long v1, long v2, long v3, int i) {
    return switch (i) {
      case 0 -> v0;
      case 1 -> v1;
      case 2 -> v2;
      case 3 -> v3;
      default -> 0L;
    };
  }

  // W34AO: multi-limb leg (`2 <= bn < an <= 4`): normalized base-2^64
  // Knuth D over scalar `u0..u4`/`v0..v3`, mirroring the
  // `BigNatOps.quotRemSmall` multi-limb leg step for step (same qhat
  // clamp, same two-decrement adjust bound, same single add-back).
  private static long[][] quotRemKnuth44(long a0, long a1, long a2, long a3, int un,
      long b0, long b1, long b2, long b3, int vn) {
    long vTop = vn == 4 ? b3 : vn == 3 ? b2 : b1;
    int shift = Long.numberOfLeadingZeros(vTop);
    long v0;
    long v1;
    long v2;
    long v3;
    long u0;
    long u1;
    long u2;
    long u3;
    long u4;
    if (shift == 0) {
      v0 = b0;
      v1 = vn > 1 ? b1 : 0L;
      v2 = vn > 2 ? b2 : 0L;
      v3 = vn > 3 ? b3 : 0L;
      u0 = a0;
      u1 = un > 1 ? a1 : 0L;
      u2 = un > 2 ? a2 : 0L;
      u3 = un > 3 ? a3 : 0L;
      u4 = 0L;
    } else {
      int rsh = 64 - shift;
      v0 = b0 << shift;
      v1 = vn > 1 ? (b1 << shift) | (b0 >>> rsh) : 0L;
      v2 = vn > 2 ? (b2 << shift) | (b1 >>> rsh) : 0L;
      v3 = vn > 3 ? (b3 << shift) | (b2 >>> rsh) : 0L;
      u0 = a0 << shift;
      u1 = un > 1 ? (a1 << shift) | (a0 >>> rsh) : (a0 >>> rsh);
      u2 = un > 2 ? (a2 << shift) | (a1 >>> rsh) : (un == 2 ? (a1 >>> rsh) : 0L);
      u3 = un > 3 ? (a3 << shift) | (a2 >>> rsh) : (un == 3 ? (a2 >>> rsh) : 0L);
      u4 = un == 4 ? (a3 >>> rsh) : 0L;
    }
    long vT = vnAt(v0, v1, v2, v3, vn - 1);
    long vNm2 = vnAt(v0, v1, v2, v3, vn - 2);
    long qd0 = 0L;
    long qd1 = 0L;
    long qd2 = 0L;
    for (int j = un - vn; j >= 0; j--) {
      long top = unAt(u0, u1, u2, u3, u4, j + vn);
      long uMid = unAt(u0, u1, u2, u3, u4, j + vn - 1);
      long qhat;
      long rhat;
      int rhatHi;
      if (Long.compareUnsigned(top, vT) >= 0) {
        qhat = -1L;
        rhat = uMid + vT;
        rhatHi = Long.compareUnsigned(rhat, uMid) < 0 ? 1 : 0;
      } else {
        qhat = quot128(top, uMid, vT);
        rhat = uMid - qhat * vT;
        rhatHi = 0;
      }
      long uJm2 = unAt(u0, u1, u2, u3, u4, j + vn - 2);
      while (true) {
        long ph = Math.unsignedMultiplyHigh(qhat, vNm2);
        long pl = qhat * vNm2;
        int c = rhatHi != 0 ? -1 : Long.compareUnsigned(ph, rhat);
        if (c < 0 || (c == 0 && Long.compareUnsigned(pl, uJm2) <= 0)) {
          break;
        }
        qhat--;
        long nr = rhat + vT;
        rhatHi += Long.compareUnsigned(nr, rhat) < 0 ? 1 : 0;
        rhat = nr;
        if (rhatHi >= 1) {
          break;
        }
      }
      long p0 = 0L;
      long p1 = 0L;
      long p2 = 0L;
      long p3 = 0L;
      long p4 = 0L;
      long carry = 0L;
      long carryTop = 0L;
      for (int i = 0; i < vn; i++) {
        long vi = vnAt(v0, v1, v2, v3, i);
        long p1x = qhat * vi;
        long ph = Math.unsignedMultiplyHigh(qhat, vi);
        long t = p1x + carry;
        long cc = Long.compareUnsigned(t, p1x) < 0 ? 1L : 0L;
        t += carryTop;
        cc += Long.compareUnsigned(t, carryTop) < 0 ? 1L : 0L;
        if (i == 0) {
          p0 = t;
        } else if (i == 1) {
          p1 = t;
        } else if (i == 2) {
          p2 = t;
        } else {
          p3 = t;
        }
        long nc = ph + cc;
        carryTop = Long.compareUnsigned(nc, ph) < 0 ? 1L : 0L;
        carry = nc;
      }
      if (vn == 0) {
        p0 = carry;
      } else if (vn == 1) {
        p1 = carry;
      } else if (vn == 2) {
        p2 = carry;
      } else if (vn == 3) {
        p3 = carry;
      } else {
        p4 = carry;
      }
      long borrow = 0L;
      for (int i = 0; i <= vn; i++) {
        long pi = i == 0 ? p0 : i == 1 ? p1 : i == 2 ? p2 : i == 3 ? p3 : p4;
        int idx = j + i;
        long w = unAt(u0, u1, u2, u3, u4, idx);
        boolean needWrap = borrow != 0L && pi == -1L;
        long need = pi + borrow;
        borrow = (needWrap || Long.compareUnsigned(w, need) < 0) ? 1L : 0L;
        long nw = w - need;
        if (idx == 0) {
          u0 = nw;
        } else if (idx == 1) {
          u1 = nw;
        } else if (idx == 2) {
          u2 = nw;
        } else if (idx == 3) {
          u3 = nw;
        } else {
          u4 = nw;
        }
      }
      if (borrow != 0L) {
        qhat--;
        long cb = 0L;
        for (int i = 0; i < vn; i++) {
          int idx = j + i;
          long w = unAt(u0, u1, u2, u3, u4, idx);
          long vi = vnAt(v0, v1, v2, v3, i);
          long t = w + vi;
          long cc = Long.compareUnsigned(t, w) < 0 ? 1L : 0L;
          t += cb;
          cc += Long.compareUnsigned(t, cb) < 0 ? 1L : 0L;
          if (idx == 0) {
            u0 = t;
          } else if (idx == 1) {
            u1 = t;
          } else if (idx == 2) {
            u2 = t;
          } else if (idx == 3) {
            u3 = t;
          } else {
            u4 = t;
          }
          cb = cc;
        }
        int idxT = j + vn;
        long wT = unAt(u0, u1, u2, u3, u4, idxT);
        long nT = wT + cb;
        if (idxT == 0) {
          u0 = nT;
        } else if (idxT == 1) {
          u1 = nT;
        } else if (idxT == 2) {
          u2 = nT;
        } else if (idxT == 3) {
          u3 = nT;
        } else {
          u4 = nT;
        }
      }
      if (j == 0) {
        qd0 = qhat;
      } else if (j == 1) {
        qd1 = qhat;
      } else {
        qd2 = qhat;
      }
    }
    long r0;
    long r1;
    long r2;
    long r3;
    if (shift == 0) {
      r0 = u0;
      r1 = u1;
      r2 = u2;
      r3 = u3;
    } else {
      int rsh = 64 - shift;
      r0 = vn > 1 ? (u0 >>> shift) | (u1 << rsh) : (u0 >>> shift);
      r1 = vn > 2 ? (u1 >>> shift) | (u2 << rsh) : (vn == 2 ? (u1 >>> shift) : 0L);
      r2 = vn > 3 ? (u2 >>> shift) | (u3 << rsh) : (vn == 3 ? (u2 >>> shift) : 0L);
      r3 = vn == 4 ? (u3 >>> shift) : 0L;
    }
    int nd = un - vn + 1;
    int qn = nd;
    if (qn == 3 && qd2 == 0L) {
      qn = 2;
    }
    if (qn == 2 && qd1 == 0L) {
      qn = 1;
    }
    if (qn == 1 && qd0 == 0L) {
      qn = 0;
    }
    long[] qm;
    if (qn == 3) {
      qm = new long[] {qd0, qd1, qd2};
    } else if (qn == 2) {
      qm = new long[] {qd0, qd1};
    } else if (qn == 1) {
      qm = new long[] {qd0};
    } else {
      qm = EMPTY_MAG;
    }
    int rn = vn;
    if (rn == 4 && r3 == 0L) {
      rn = 3;
    }
    if (rn == 3 && r2 == 0L) {
      rn = 2;
    }
    if (rn == 2 && r1 == 0L) {
      rn = 1;
    }
    if (rn == 1 && r0 == 0L) {
      rn = 0;
    }
    long[] rm;
    if (rn == 4) {
      rm = new long[] {r0, r1, r2, r3};
    } else if (rn == 3) {
      rm = new long[] {r0, r1, r2};
    } else if (rn == 2) {
      rm = new long[] {r0, r1};
    } else if (rn == 1) {
      rm = new long[] {r0};
    } else {
      rm = EMPTY_MAG;
    }
    return new long[][] {qm, rm};
  }

  // Note [Zero-clone small reduce]
  //
  // Exact-`Rational` recurrences (`bernoulli`, dense `Ratio` sums) normalize
  // through `integerReduceFused` on operands that grow from machine words
  // into a few limbs: the operation mix is dominated by `1..2`-limb reduces
  // (measured: 82% of bernoulli-48 reduces are single-limb). The fused leg
  // extracts two magnitude clones, copies both again inside `gcdLimbsPure`,
  // and runs two full `quotRemMag` engine divisions even when every value
  // fits two limbs: six-plus staging allocations plus engine dispatch per
  // reduce, dwarfing the dozen arithmetic steps the reduction needs.
  //
  // `reduceSmall2` answers the whole `reduce` for magnitudes below `2^128`
  // in registers: a scalar Stein GCD (single-word leg below two limbs, a
  // register-only 128-bit Stein loop above) followed by two scalar exact
  // divisions (a top-down `quot128` chain under a one-limb GCD, one
  // normalized Knuth digit under a two-limb GCD, where the quotient
  // provably fits one limb since `g >= 2^64`). Only the two trimmed
  // exact-size quotient arrays allocate, and `pack` wraps those with zero
  // further copies; the caller packs through the same `packSignedLimbs`
  // (same canonical forms, same charges) as the existing leg, so outputs
  // and accounting are identical.
  //
  // Total on valid nonzero inputs; defensive `null` (zero GCD, inexact
  // quotient, iteration-cap trip) declines to the existing leg, so refusal
  // behavior is unchanged. Gating is only on raw backing limb counts
  // (never benchmark names, symbols, widths, or values, INV-QUAL-006).
  static long[][] reduceSmall2(long a1, long a0, long b1, long b0) {
    long g1;
    long g0;
    if ((a1 | b1) == 0L) {
      g1 = 0L;
      g0 = gcd64(a0, b0);
    } else {
      long[] g = gcd128(a1, a0, b1, b0);
      if (g == null) {
        return null;
      }
      g0 = g[0];
      g1 = g.length > 1 ? g[1] : 0L;
    }
    if ((g1 | g0) == 0L) {
      return null;
    }
    long[] qx = divExact2(a1, a0, g1, g0);
    if (qx == null) {
      return null;
    }
    long[] qy = divExact2(b1, b0, g1, g0);
    if (qy == null) {
      return null;
    }
    return new long[][] {qx, qy};
  }

  // See Note [Zero-clone small reduce]: small-ratio result carrier. The
  // numerator sign is computed (sums can flip it), so magnitudes alone do
  // not suffice; one 40-byte carrier replaces a dozen staging arrays.
  static final class SmallRatio {
    final int numSign;
    final long[] num;
    final long[] den;

    SmallRatio(int numSign, long[] num, long[] den) {
      this.numSign = numSign;
      this.num = num;
      this.den = den;
    }
  }

  // See Note [Zero-clone small reduce]: unsigned 64-bit Stein GCD in pure
  // scalar longs (zero allocation). Total: `gcd(0, x) == x`.
  private static long gcd64(long u, long v) {
    if (u == 0L) {
      return v;
    }
    if (v == 0L) {
      return u;
    }
    int su = Long.numberOfTrailingZeros(u);
    int sv = Long.numberOfTrailingZeros(v);
    int s = Math.min(su, sv);
    u >>>= su;
    v >>>= sv;
    while (v != 0L) {
      v >>>= Long.numberOfTrailingZeros(v);
      if (Long.compareUnsigned(u, v) > 0) {
        long t = u;
        u = v;
        v = t;
      }
      v = v - u;
    }
    return u << s;
  }

  // See Note [Zero-clone small reduce]: unsigned 128-bit magnitude compare.
  private static int cmp128(long a1, long a0, long b1, long b0) {
    if (a1 != b1) {
      return Long.compareUnsigned(a1, b1);
    }
    return Long.compareUnsigned(a0, b0);
  }

  // See Note [Zero-clone small reduce]: low limb of `(hi:lo) >>> n`.
  private static long shr128Lo(long hi, long lo, int n) {
    if (n == 0) {
      return lo;
    }
    if (n >= 64) {
      return n >= 128 ? 0L : hi >>> (n - 64);
    }
    return (lo >>> n) | (hi << (64 - n));
  }

  // See Note [Zero-clone small reduce]: high limb of `(hi:lo) >>> n`.
  private static long shr128Hi(long hi, long lo, int n) {
    if (n == 0 || n >= 64) {
      return n == 0 ? hi : 0L;
    }
    return hi >>> n;
  }

  // See Note [Zero-clone small reduce]: unsigned 128-bit Stein GCD with the
  // working pair in scalar locals (zero staging arrays). Answers the trimmed
  // GCD (`null` only when both inputs are zero or the defensive iteration
  // cap trips; the GCD divides inputs below `2^128`, so it always fits two
  // limbs and the final shift never overflows past bit 128).
  private static long[] gcd128(long a1, long a0, long b1, long b0) {
    if ((a1 | a0) == 0L) {
      if ((b1 | b0) == 0L) {
        return null;
      }
      return b1 == 0L ? new long[] {b0} : new long[] {b0, b1};
    }
    if ((b1 | b0) == 0L) {
      return a1 == 0L ? new long[] {a0} : new long[] {a0, a1};
    }
    // w263b: both magnitudes single-limb — scalar 64-bit Stein loop, no
    // 128-bit strip/shift staging (gcd64 is total on nonzero operands here).
    if (a1 == 0L && b1 == 0L) {
      long g = gcd64(a0, b0);
      return g == 0L ? new long[] {0L} : new long[] {g};
    }
    int za = a0 != 0L ? Long.numberOfTrailingZeros(a0) : 64 + Long.numberOfTrailingZeros(a1);
    int zb = b0 != 0L ? Long.numberOfTrailingZeros(b0) : 64 + Long.numberOfTrailingZeros(b1);
    int s = Math.min(za, zb);
    long u1 = shr128Hi(a1, a0, za);
    long u0 = shr128Lo(a1, a0, za);
    long v1 = shr128Hi(b1, b0, zb);
    long v0 = shr128Lo(b1, b0, zb);
    int guard = 0;
    while ((v1 | v0) != 0L) {
      if (++guard > 512) {
        return null;
      }
      int zv = v0 != 0L ? Long.numberOfTrailingZeros(v0) : 64 + Long.numberOfTrailingZeros(v1);
      long t1 = shr128Hi(v1, v0, zv);
      long t0 = shr128Lo(v1, v0, zv);
      v1 = t1;
      v0 = t0;
      if (cmp128(u1, u0, v1, v0) > 0) {
        long x1 = u1;
        long x0 = u0;
        u1 = v1;
        u0 = v0;
        v1 = x1;
        v0 = x0;
      }
      // v -= u (v >= u here).
      long d0 = v0 - u0;
      long br = Long.compareUnsigned(v0, u0) < 0 ? 1L : 0L;
      v0 = d0;
      v1 = v1 - u1 - br;
    }
    // g = u << s: the value divides inputs below 2^128, so bits at 128 and
    // above are zero and the two-limb form below is exact.
    if (s >= 64) {
      return new long[] {0L, u0 << (s - 64)};
    }
    if (s == 0) {
      return u1 == 0L ? new long[] {u0} : new long[] {u0, u1};
    }
    long r0 = u0 << s;
    long r1 = (u1 << s) | (u0 >>> (64 - s));
    return r1 == 0L ? new long[] {r0} : new long[] {r0, r1};
  }

  // See Note [Zero-clone small reduce]: exact quotient of `(a1:a0)` divided
  // by `(g1:g0)`, or `null` when the shape needs a wider leg (zero divisor)
  // or the quotient is unexpectedly inexact (unreachable when `g` divides
  // `a`: callers decline to the existing leg, so behavior is unchanged).
  // One-limb divisors run the top-down `quot128` chain (the `quotRemWide1`
  // recurrence for at most two limbs); two-limb divisors divide once: the
  // quotient fits one limb (`a < 2^128`, `g >= 2^64`), so a single
  // normalized Knuth digit (the `quotRemKnuth44` per-digit step for one
  // position) settles it and the remainder must vanish.
  private static long[] divExact2(long a1, long a0, long g1, long g0) {
    if ((g1 | g0) == 0L) {
      return null;
    }
    if (g1 == 0L) {
      long r = 0L;
      long q1 = quot128(r, a1, g0);
      r = a1 - q1 * g0;
      long q0 = quot128(r, a0, g0);
      r = a0 - q0 * g0;
      if (r != 0L) {
        return null;
      }
      return q1 == 0L ? new long[] {q0} : new long[] {q0, q1};
    }
    int s = Long.numberOfLeadingZeros(g1);
    long v1;
    long v0;
    long u2;
    long u1;
    long u0;
    if (s == 0) {
      v1 = g1;
      v0 = g0;
      u2 = 0L;
      u1 = a1;
      u0 = a0;
    } else {
      int rsh = 64 - s;
      v1 = (g1 << s) | (g0 >>> rsh);
      v0 = g0 << s;
      u1 = (a1 << s) | (a0 >>> rsh);
      u0 = a0 << s;
      u2 = a1 >>> rsh;
    }
    // Single Knuth digit (see `quotRemKnuth44`): `qhat` estimates
    // `(u2:u1:u0)/(v1:v0)`, corrected at most twice, then one add-back.
    long qhat;
    long rhat;
    int rhatHi;
    if (Long.compareUnsigned(u2, v1) >= 0) {
      qhat = -1L;
      rhat = u1 + v1;
      rhatHi = Long.compareUnsigned(rhat, u1) < 0 ? 1 : 0;
    } else {
      qhat = quot128(u2, u1, v1);
      rhat = u1 - qhat * v1;
      rhatHi = 0;
    }
    while (true) {
      long ph = Math.unsignedMultiplyHigh(qhat, v0);
      long pl = qhat * v0;
      int c = rhatHi != 0 ? -1 : Long.compareUnsigned(ph, rhat);
      if (c < 0 || (c == 0 && Long.compareUnsigned(pl, u0) <= 0)) {
        break;
      }
      qhat--;
      long nr = rhat + v1;
      rhatHi += Long.compareUnsigned(nr, rhat) < 0 ? 1 : 0;
      rhat = nr;
      if (rhatHi >= 1) {
        break;
      }
    }
    long p0 = qhat * v0;
    long c0 = Math.unsignedMultiplyHigh(qhat, v0);
    long p1l = qhat * v1;
    long p1 = p1l + c0;
    long c1 = Math.unsignedMultiplyHigh(qhat, v1)
        + (Long.compareUnsigned(p1, p1l) < 0 ? 1L : 0L);
    long d0 = u0 - p0;
    long b0x = Long.compareUnsigned(u0, p0) < 0 ? 1L : 0L;
    long d1 = u1 - p1 - b0x;
    long b1x = Long.compareUnsigned(u1, p1) < 0 || (b0x != 0L && u1 - p1 == 0L) ? 1L : 0L;
    long d2 = u2 - c1 - b1x;
    long borrow = Long.compareUnsigned(u2, c1) < 0 || (b1x != 0L && u2 - c1 == 0L) ? 1L : 0L;
    long q = qhat;
    if (borrow != 0L) {
      q--;
      long s0 = d0 + v0;
      long cc = Long.compareUnsigned(s0, d0) < 0 ? 1L : 0L;
      long s1 = d1 + v1;
      long cc1 = Long.compareUnsigned(s1, d1) < 0 ? 1L : 0L;
      s1 += cc;
      cc1 += Long.compareUnsigned(s1, cc) < 0 ? 1L : 0L;
      long s2 = d2 + c1 + cc1;
      d0 = s0;
      d1 = s1;
      d2 = s2;
    }
    if ((d2 | d1 | d0) != 0L) {
      return null;
    }
    return new long[] {q};
  }

  // See Note [Zero-clone small reduce]: `(a1:a0)` times `(b1:b0)` as
  // `(p3:p2:p1:p0)` in scalar locals (zero allocation). Exact column sums
  // with carry counting (the `mulMag2x2` idiom): the true product below
  // `2^256` always fits, so the top column needs no overflow guard.
  // w263b: 1x1 scalar product `(hi:lo)` in registers; exact-length 2-limb
  // result (the schoolbook alen+blen shape), one allocation, no acc array.
  static long[] mul11(long a0, long b0) {
    return new long[] {a0 * b0, Math.unsignedMultiplyHigh(a0, b0)};
  }

  // w263b: widened to package scope so BigNatOps.mulLimbsSchoolbook's 2x2
  // lane reuses this column-sum kernel (exact 4-limb shape) instead of the
  // generic acc-loop. Semantics unchanged.
  static long[] mul22(long a1, long a0, long b1, long b0) {
    long p0 = a0 * b0;
    long h00 = Math.unsignedMultiplyHigh(a0, b0);
    long m1 = a0 * b1;
    long h01 = Math.unsignedMultiplyHigh(a0, b1);
    long m2 = a1 * b0;
    long h10 = Math.unsignedMultiplyHigh(a1, b0);
    long l11 = a1 * b1;
    long p3 = Math.unsignedMultiplyHigh(a1, b1);
    long s1 = h00 + m1;
    long c1 = Long.compareUnsigned(s1, m1) < 0 ? 1L : 0L;
    s1 += m2;
    c1 += Long.compareUnsigned(s1, m2) < 0 ? 1L : 0L;
    long s2 = h01 + h10;
    long c2 = Long.compareUnsigned(s2, h01) < 0 ? 1L : 0L;
    s2 += l11;
    c2 += Long.compareUnsigned(s2, l11) < 0 ? 1L : 0L;
    s2 += c1;
    c2 += Long.compareUnsigned(s2, c1) < 0 ? 1L : 0L;
    return new long[] {p0, s1, s2, p3 + c2};
  }

  // w286-e04: 3x3 scalar product, exact column sums in the mul22 idiom
  // (Note just above) extended to six columns: each column sums its
  // lo terms plus the hi terms of the products one column below, and
  // the per-addition unsigned wrap count (a small count, never a limb)
  // carries into the next column. Zero limbs are ordinary terms, so
  // 1x3/2x3/3x1/3x2 shapes ride this kernel unchanged. Trims by value
  // before allocating: the exact-size result (empty for zero) is the
  // only allocation, replacing the schoolbook acc[alen+blen] staging
  // plus pack trim-copy and the mul44 long[9] staging at 1-3 limbs.
  // Gating is only on limb counts (INV-QUAL-006).
  static long[] mul33(long a2, long a1, long a0, long b2, long b1, long b0) {
    long p00 = a0 * b0;
    long s1 = Math.unsignedMultiplyHigh(a0, b0);
    long t = a0 * b1;
    long c1 = Long.compareUnsigned(s1 + t, t) < 0 ? 1L : 0L;
    s1 += t;
    t = a1 * b0;
    c1 += Long.compareUnsigned(s1 + t, t) < 0 ? 1L : 0L;
    s1 += t;
    long s2 = Math.unsignedMultiplyHigh(a0, b1);
    long c2 = 0L;
    t = Math.unsignedMultiplyHigh(a1, b0);
    c2 += Long.compareUnsigned(s2 + t, t) < 0 ? 1L : 0L;
    s2 += t;
    t = a0 * b2;
    c2 += Long.compareUnsigned(s2 + t, t) < 0 ? 1L : 0L;
    s2 += t;
    t = a1 * b1;
    c2 += Long.compareUnsigned(s2 + t, t) < 0 ? 1L : 0L;
    s2 += t;
    t = a2 * b0;
    c2 += Long.compareUnsigned(s2 + t, t) < 0 ? 1L : 0L;
    s2 += t;
    c2 += Long.compareUnsigned(s2 + c1, c1) < 0 ? 1L : 0L;
    s2 += c1;
    long s3 = Math.unsignedMultiplyHigh(a0, b2);
    long c3 = 0L;
    t = Math.unsignedMultiplyHigh(a1, b1);
    c3 += Long.compareUnsigned(s3 + t, t) < 0 ? 1L : 0L;
    s3 += t;
    t = Math.unsignedMultiplyHigh(a2, b0);
    c3 += Long.compareUnsigned(s3 + t, t) < 0 ? 1L : 0L;
    s3 += t;
    t = a1 * b2;
    c3 += Long.compareUnsigned(s3 + t, t) < 0 ? 1L : 0L;
    s3 += t;
    t = a2 * b1;
    c3 += Long.compareUnsigned(s3 + t, t) < 0 ? 1L : 0L;
    s3 += t;
    c3 += Long.compareUnsigned(s3 + c2, c2) < 0 ? 1L : 0L;
    s3 += c2;
    long s4 = Math.unsignedMultiplyHigh(a1, b2);
    long c4 = 0L;
    t = Math.unsignedMultiplyHigh(a2, b1);
    c4 += Long.compareUnsigned(s4 + t, t) < 0 ? 1L : 0L;
    s4 += t;
    t = a2 * b2;
    c4 += Long.compareUnsigned(s4 + t, t) < 0 ? 1L : 0L;
    s4 += t;
    c4 += Long.compareUnsigned(s4 + c3, c3) < 0 ? 1L : 0L;
    s4 += c3;
    long s5 = Math.unsignedMultiplyHigh(a2, b2) + c4;
    if (s5 != 0L) {
      return new long[] {p00, s1, s2, s3, s4, s5};
    }
    if (s4 != 0L) {
      return new long[] {p00, s1, s2, s3, s4};
    }
    if (s3 != 0L) {
      return new long[] {p00, s1, s2, s3};
    }
    if (s2 != 0L) {
      return new long[] {p00, s1, s2};
    }
    if (s1 != 0L) {
      return new long[] {p00, s1};
    }
    return p00 != 0L ? new long[] {p00} : EMPTY_MAG;
  }

  // w286-e04: 3-limb unsigned quotRem over scalar limbs, delegating to
  // the register Knuth leg above (quotRemKnuth44, vn >= 2) and the
  // top-down quot128 chain (quotRem1Limb, vn == 1): no vn/un/prod/q
  // staging arrays, no trim copies; only the exact trimmed q/r pair
  // allocates. Declines (null) on a zero divisor word or a ragged
  // zero top divisor limb, exactly where quotRemSmall's caller-owned
  // contract keeps those shapes. Caller guarantees trimmed
  // 1 <= vn <= un == 3 limbs (un < vn keeps the caller's a<b leg).
  static long[][] quotRemSmall3(long a0, long a1, long a2, int un,
      long b0, long b1, long b2, int vn) {
    if (vn <= 0 || vn > un || un > 3) {
      return null;
    }
    long bTop = vn == 3 ? b2 : vn == 2 ? b1 : b0;
    if (bTop == 0L) {
      return null;
    }
    if (vn == 1) {
      return quotRem1Limb(a0, a1, a2, 0L, un, b0);
    }
    return quotRemKnuth44(a0, a1, a2, 0L, un, b0, b1, b2, 0L, vn);
  }

  // See Note [Zero-clone small reduce]: unsigned 4-limb compare of
  // `(a3:a2:a1:a0)` against `(b3:b2:b1:b0)`.
  private static int cmp4(long a3, long a2, long a1, long a0,
      long b3, long b2, long b1, long b0) {
    if (a3 != b3) {
      return Long.compareUnsigned(a3, b3);
    }
    if (a2 != b2) {
      return Long.compareUnsigned(a2, b2);
    }
    if (a1 != b1) {
      return Long.compareUnsigned(a1, b1);
    }
    return Long.compareUnsigned(a0, b0);
  }

  // See Note [Zero-clone small reduce]: fused small `Ratio` add with
  // denominator cancellation for magnitudes below `2^128`, answering the
  // fully reduced pair in registers. Mirrors `ratioPlusCancelFused`
  // step-for-step (`g0 = gcd(d1, d2)`, `e1 = d1/g0`, `e2 = d2/g0`,
  // `t1 = |n1|*e2`, `t2 = |n2|*e1`, `n = s1*t1 + s2*t2`, `d = e1*d2`,
  // final reduce), declining (`null`) the moment an intermediate exceeds
  // two limbs so the existing leg owns every wider shape. Only the two
  // final quotient arrays (plus one carrier) allocate; the caller packs
  // through the same `packSignedLimbs` (identical canonical forms and
  // charges) as the existing leg, so outputs and accounting are identical.
  // Total on valid inputs with strictly positive denominators; defensive
  // `null` (zero GCD, inexact quotient) declines to the existing leg, so
  // refusal behavior is unchanged. Gating is only on raw backing limb
  // counts (never benchmark names, symbols, widths, or values,
  // INV-QUAL-006).
  static SmallRatio plusSmall2(
      long m11, long m10, int s1, long d11, long d10,
      long m21, long m20, int s2, long d21, long d20) {
    long g1;
    long g0;
    if ((d11 | d21) == 0L) {
      g1 = 0L;
      g0 = gcd64(d10, d20);
    } else {
      long[] g = gcd128(d11, d10, d21, d20);
      if (g == null) {
        return null;
      }
      g0 = g[0];
      g1 = g.length > 1 ? g[1] : 0L;
    }
    if ((g1 | g0) == 0L) {
      return null;
    }
    long[] e1 = divExact2(d11, d10, g1, g0);
    long[] e2 = divExact2(d21, d20, g1, g0);
    if (e1 == null || e2 == null) {
      return null;
    }
    long e1h = e1.length > 1 ? e1[1] : 0L;
    long e2h = e2.length > 1 ? e2[1] : 0L;
    long[] t1 = mul22(m11, m10, e2h, e2[0]);
    long[] t2 = mul22(m21, m20, e1h, e1[0]);
    // n = s1*t1 + s2*t2 over 4-limb magnitudes (sums can carry into a
    // fifth limb, which declines below).
    int ns;
    long n4;
    long n3;
    long n2;
    long n1;
    long n0;
    if (s1 == 0) {
      ns = s2;
      n4 = 0L;
      n3 = t2[3];
      n2 = t2[2];
      n1 = t2[1];
      n0 = t2[0];
    } else if (s2 == 0) {
      ns = s1;
      n4 = 0L;
      n3 = t1[3];
      n2 = t1[2];
      n1 = t1[1];
      n0 = t1[0];
    } else if (s1 == s2) {
      // Carry idiom mirrors `addMagFast` exactly (the wrapped-sum test
      // reads the updated sum against the incoming carry).
      ns = s1;
      n0 = t1[0] + t2[0];
      long c0 = Long.compareUnsigned(n0, t1[0]) < 0 ? 1L : 0L;
      long s1x = t1[1] + t2[1];
      long c1 = Long.compareUnsigned(s1x, t1[1]) < 0 ? 1L : 0L;
      n1 = s1x + c0;
      c1 += Long.compareUnsigned(n1, c0) < 0 ? 1L : 0L;
      long s2x = t1[2] + t2[2];
      long c2 = Long.compareUnsigned(s2x, t1[2]) < 0 ? 1L : 0L;
      n2 = s2x + c1;
      c2 += Long.compareUnsigned(n2, c1) < 0 ? 1L : 0L;
      long s3x = t1[3] + t2[3];
      long c3 = Long.compareUnsigned(s3x, t1[3]) < 0 ? 1L : 0L;
      n3 = s3x + c2;
      c3 += Long.compareUnsigned(n3, c2) < 0 ? 1L : 0L;
      n4 = c3;
    } else {
      int cmp = cmp4(t1[3], t1[2], t1[1], t1[0], t2[3], t2[2], t2[1], t2[0]);
      if (cmp == 0) {
        return new SmallRatio(0, new long[] {0L}, new long[] {1L});
      }
      n4 = 0L;
      long[] big;
      long[] small;
      if (cmp > 0) {
        ns = s1;
        big = t1;
        small = t2;
      } else {
        ns = s2;
        big = t2;
        small = t1;
      }
      n0 = big[0] - small[0];
      long br = Long.compareUnsigned(big[0], small[0]) < 0 ? 1L : 0L;
      n1 = big[1] - small[1] - br;
      br = Long.compareUnsigned(big[1], small[1]) < 0
          || (br != 0L && big[1] - small[1] == 0L) ? 1L : 0L;
      n2 = big[2] - small[2] - br;
      br = Long.compareUnsigned(big[2], small[2]) < 0
          || (br != 0L && big[2] - small[2] == 0L) ? 1L : 0L;
      n3 = big[3] - small[3] - br;
    }
    if (ns != 0 && (n4 != 0L || n3 != 0L || n2 != 0L)) {
      return null;
    }
    long[] dd = mul22(e1h, e1[0], d21, d20);
    if (dd[3] != 0L || dd[2] != 0L) {
      return null;
    }
    if (ns == 0) {
      return new SmallRatio(0, new long[] {0L}, new long[] {1L});
    }
    long[][] nd = reduceSmall2(n1, n0, dd[1], dd[0]);
    if (nd == null) {
      return null;
    }
    return new SmallRatio(ns, nd[0], nd[1]);
  }
}
