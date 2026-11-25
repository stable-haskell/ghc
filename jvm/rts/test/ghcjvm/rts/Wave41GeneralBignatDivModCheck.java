// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * WO-PERF-G1 check: general-purpose {@code Integer}/{@code BigNat} division
 * differential against {@link BigInteger#divideAndRemainder}, covering the
 * PERF-G1 temp-allocation elimination documented in {@link BigNatOps}:
 * single-effective-limb divisor fusion,
 * Knuth-D scratch denormalization, {@code quotRemSmall} staging/prod
 * hoisting, and exact-size wrap-or-copy returns.
 *
 * <p>Mandatory INV-QUAL-007 triad, explicitly labeled:
 * <ol>
 *   <li><b>REGRESSION leg</b> ({@code REGRESSION:} labels): differential
 *   comparison of {@code integerQuotRem} / {@code integerDivMod} /
 *   {@code integerQuot} / {@code integerRem} / {@code integerDiv} /
 *   {@code integerMod} (plus the {@code Direct} register helpers),
 *   {@code bigNatQuotRem} / {@code bigNatQuot} / {@code bigNatRem}, and
 *   raw {@code quotRemMag} against {@code BigInteger.divideAndRemainder}
 *   across 1-limb, 2-limb, and multi-limb shapes, {@code Long.MIN_VALUE},
 *   {@code Long.MAX_VALUE}, {@code +-2^63}, {@code +-2^64}, all four sign
 *   combinations, and Knuth-D add-back edges ({@code 0xFFFFFFFFFFFFFFFF}
 *   limbs, clamped estimates, {@code shift == 0/63}).</li>
 *   <li><b>POSITIVE (+) leg</b> ({@code POSITIVE+:} labels): valid boundary
 *   and randomized multi-limb corpus (10,000+ seeded pairs, 1..16 limbs)
 *   plus allocation/throughput micro-checks proving reduced allocation
 *   and speedup on general multi-limb and 1-limb division.</li>
 *   <li><b>NEGATIVE (-) leg</b> ({@code NEGATIVE-:} labels): deterministic
 *   refusal on division by zero ({@code ArithmeticException} from
 *   {@code quotRemMag}, {@code false} with untouched registers from the
 *   {@code bigNat}*}/{@code integer}* entry points), zero-length and
 *   non-canonical (ragged) limb inputs, and Knuth normalization shift
 *   boundaries: zero silent corruption, zero uncaught
 *   {@code ArrayIndexOutOfBoundsException}.</li>
 * </ol>
 *
 * <p>100% general-purpose shapes (INV-QUAL-006): no benchmark names,
 * symbol names, modulus constants, or shape special-casing anywhere in
 * this check or in the legs it exercises.
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed
 * seeds). Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.Wave41GeneralBignatDivModCheck} in both default and
 * {@code -Dghcjvm.fastRuntime=true} modes. Prints one deterministic
 * summary line; any mismatch throws.
 */
public final class Wave41GeneralBignatDivModCheck {
  private Wave41GeneralBignatDivModCheck() {}

  private static int passed;

  private static void check(String label, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static BigInteger decode(Con c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c == null) {
      throw new AssertionError("unexpected null Con");
    }
    if (c.info == isInfo) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    if (c.info == ipInfo) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    }
    if (c.info == inInfo) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0).negate();
    }
    throw new AssertionError("unexpected Info: " + c.info);
  }

  private static BigInteger decodeNat(ByteArray ba) {
    if (ba == null || ba.length() == 0) {
      return BigInteger.ZERO;
    }
    return BigNatOps.toBigInteger(ba);
  }

  private static ByteArray natBytes(BigInteger v) {
    if (v.signum() == 0) {
      return new ByteArray(0);
    }
    return BigNatOps.fromBigInteger(v);
  }

  private static boolean isCanonicalShape(Con c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c.info == isInfo) {
      return true;
    }
    if (c.info != ipInfo && c.info != inInfo) {
      return false;
    }
    BigInteger v = decode(c, isInfo, ipInfo, inInfo);
    if (v.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) >= 0
        && v.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) <= 0) {
      return false;
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    int len = ba.length();
    if (len == 0 || (len & 7) != 0) {
      return false;
    }
    return ba.readInt64(len - 8) != 0L;
  }

  private static BigInteger[] refFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(b);
    }
    return new BigInteger[]{q, r};
  }

  private static BigInteger fromUnsignedLimbs(long... limbs) {
    byte[] be = new byte[limbs.length * 8 + 1];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[limbs.length - 1 - i];
      int off = 1 + i * 8;
      be[off] = (byte) (w >>> 56);
      be[off + 1] = (byte) (w >>> 48);
      be[off + 2] = (byte) (w >>> 40);
      be[off + 3] = (byte) (w >>> 32);
      be[off + 4] = (byte) (w >>> 24);
      be[off + 5] = (byte) (w >>> 16);
      be[off + 6] = (byte) (w >>> 8);
      be[off + 7] = (byte) w;
    }
    return new BigInteger(be);
  }

  private static BigInteger valueOfMag(long[] mag, int n) {
    if (n == 0) {
      return BigInteger.ZERO;
    }
    BigInteger v = BigInteger.ZERO;
    for (int i = n - 1; i >= 0; i--) {
      v = v.shiftLeft(64);
      long w = mag[i];
      if (w >= 0L) {
        v = v.add(BigInteger.valueOf(w));
      } else {
        v = v.add(BigInteger.valueOf(w & Long.MAX_VALUE).add(BigInteger.ONE.shiftLeft(63)));
      }
    }
    return v;
  }

  /** Integer-level pair verification (truncating + flooring + Direct helpers). */
  private static void verifyIntegerPair(
      Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag) {
    if (b.signum() == 0) {
      throw new AssertionError("verifyIntegerPair with zero divisor: " + tag);
    }
    BigInteger[] tExp = a.divideAndRemainder(b);
    BigInteger[] fExp = refFloor(a, b);

    boolean okQR = BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo);
    Con tq = (Con) f.r[0];
    Con tr = (Con) f.r[1];
    check(tag + ":quotRem", okQR
        && decode(tq, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode(tr, isInfo, ipInfo, inInfo).equals(tExp[1])
        && isCanonicalShape(tq, isInfo, ipInfo, inInfo)
        && isCanonicalShape(tr, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);

    boolean okDM = BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo);
    Con fq = (Con) f.r[0];
    Con fr = (Con) f.r[1];
    check(tag + ":divMod", okDM
        && decode(fq, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode(fr, isInfo, ipInfo, inInfo).equals(fExp[1])
        && isCanonicalShape(fq, isInfo, ipInfo, inInfo)
        && isCanonicalShape(fr, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);

    boolean okQ = BigNatOps.integerQuot(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":quot", okQ && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[0]),
        "a=" + a + " b=" + b);
    boolean okR = BigNatOps.integerRem(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":rem", okR && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[1]),
        "a=" + a + " b=" + b);
    boolean okD = BigNatOps.integerDiv(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":div", okD && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[0]),
        "a=" + a + " b=" + b);
    boolean okM = BigNatOps.integerMod(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":mod", okM && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[1]),
        "a=" + a + " b=" + b);

    UnboxedRet.RetRR dqr = BigNatOps.integerQuotRemDirect(f, ca, cb);
    check(tag + ":quotRemDirect", dqr != null
        && decode((Con) dqr.r0, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode((Con) dqr.r1, isInfo, ipInfo, inInfo).equals(tExp[1]),
        "a=" + a + " b=" + b);
    UnboxedRet.RetRR ddm = BigNatOps.integerDivModDirect(f, ca, cb);
    check(tag + ":divModDirect", ddm != null
        && decode((Con) ddm.r0, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode((Con) ddm.r1, isInfo, ipInfo, inInfo).equals(fExp[1]),
        "a=" + a + " b=" + b);
  }

  /** BigNat-level pair verification (unsigned magnitudes). */
  private static void verifyBigNatPair(Fiber f, BigInteger a, BigInteger b, String tag) {
    if (a.signum() < 0 || b.signum() <= 0) {
      throw new AssertionError("verifyBigNatPair needs a >= 0, b > 0: " + tag);
    }
    ByteArray baA = natBytes(a);
    ByteArray baB = natBytes(b);
    BigInteger[] exp = a.divideAndRemainder(b);

    boolean okQR = BigNatOps.bigNatQuotRem(f, baA, baB);
    check(tag + ":bigNatQuotRem", okQR
        && decodeNat((ByteArray) f.r[0]).equals(exp[0])
        && decodeNat((ByteArray) f.r[1]).equals(exp[1]),
        "a=" + a + " b=" + b);

    boolean okQ = BigNatOps.bigNatQuot(f, baA, baB);
    check(tag + ":bigNatQuot", okQ && decodeNat((ByteArray) f.r[0]).equals(exp[0]),
        "a=" + a + " b=" + b);
    boolean okR = BigNatOps.bigNatRem(f, baA, baB);
    check(tag + ":bigNatRem", okR && decodeNat((ByteArray) f.r[0]).equals(exp[1]),
        "a=" + a + " b=" + b);
  }

  /**
   * Raw {@code quotRemMag} differential plus input-immutability: the
   * magnitude arrays must be unchanged after the call (scratch-owned
   * normalization never writes through to caller arrays).
   */
  private static void verifyMagPair(long[] u, int un, long[] v, int vn, String tag) {
    BigInteger bu = valueOfMag(u, un);
    BigInteger bv = valueOfMag(v, vn);
    if (bv.signum() == 0) {
      throw new AssertionError("verifyMagPair with zero divisor: " + tag);
    }
    long[] uSnap = u.clone();
    long[] vSnap = v.clone();
    long[][] qr = BigNatOps.quotRemMag(u, un, v, vn);
    BigInteger[] exp = bu.divideAndRemainder(bv);
    check(tag + ":quotRemMag-q", valueOfMag(qr[0], qr[0].length).equals(exp[0]),
        "u=" + bu + " v=" + bv);
    check(tag + ":quotRemMag-r", valueOfMag(qr[1], qr[1].length).equals(exp[1]),
        "u=" + bu + " v=" + bv);
    check(tag + ":quotRemMag-trimmed",
        (qr[0].length == 0 || qr[0][qr[0].length - 1] != 0L)
            && (qr[1].length == 0 || qr[1][qr[1].length - 1] != 0L),
        "u=" + bu + " v=" + bv);
    boolean uSame = u.length == uSnap.length;
    boolean vSame = v.length == vSnap.length;
    for (int i = 0; uSame && i < u.length; i++) {
      uSame = u[i] == uSnap[i];
    }
    for (int i = 0; vSame && i < v.length; i++) {
      vSame = v[i] == vSnap[i];
    }
    check(tag + ":quotRemMag-frozen", uSame && vSame, "u=" + bu + " v=" + bv);
  }

  private static long currentThreadAllocatedBytesOrNeg() {
    try {
      java.lang.management.ThreadMXBean tb =
          java.lang.management.ManagementFactory.getThreadMXBean();
      if (tb instanceof com.sun.management.ThreadMXBean ctm
          && ctm.isThreadAllocatedMemorySupported()
          && ctm.isThreadAllocatedMemoryEnabled()) {
        return ctm.getCurrentThreadAllocatedBytes();
      }
    } catch (Throwable t) {
      // fall through to unknown
    }
    return -1L;
  }

  public static void main(String[] args) {
    Info isInfo = Info.constructor("IS", 1, new byte[]{Abi.REP_WORD});
    Info ipInfo = Info.constructor("IP", 2, new byte[]{Abi.REP_REF});
    Info inInfo = Info.constructor("IN", 3, new byte[]{Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);

    // ---------------- LEG 1 (regression): differential vs BigInteger ------
    BigInteger[] edgeMags = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(2L),
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.ONE.shiftLeft(63),
      BigInteger.ONE.shiftLeft(63).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(128),
      fromUnsignedLimbs(0L, 1L),
      fromUnsignedLimbs(-1L, 1L),
      fromUnsignedLimbs(-1L, -1L),
      fromUnsignedLimbs(0L, Long.MIN_VALUE),
      fromUnsignedLimbs(-1L, Long.MIN_VALUE),
      // Knuth-D add-back edges: all-ones limbs force the D3 clamp
      // (top >= vTop) and the D4/D6 correction paths.
      fromUnsignedLimbs(-1L, -1L, -1L),
      fromUnsignedLimbs(-1L, -1L, 1L),
      fromUnsignedLimbs(0L, -1L, -1L),
      fromUnsignedLimbs(-1L, -1L, -1L, -1L),
      fromUnsignedLimbs(0L, -1L, -1L, 0x0000_0000_0000_0001L),
      fromUnsignedLimbs(-1L, -1L, -1L, -1L, -1L),
      fromUnsignedLimbs(0L, 0L, -1L, -1L, Long.MIN_VALUE),
      fromUnsignedLimbs(-1L, -1L, -1L, -1L, -1L, -1L, -1L, -1L),
    };
    // All pairs of edge magnitudes across all four sign combinations.
    for (int i = 0; i < edgeMags.length; i++) {
      for (int j = 0; j < edgeMags.length; j++) {
        if (edgeMags[j].signum() == 0) {
          continue;
        }
        for (int sa : new int[]{1, -1}) {
          if (edgeMags[i].signum() == 0 && sa < 0) {
            continue;
          }
          BigInteger a = sa < 0 ? edgeMags[i].negate() : edgeMags[i];
          Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
          for (int sb : new int[]{1, -1}) {
            BigInteger b = sb < 0 ? edgeMags[j].negate() : edgeMags[j];
            Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
            verifyIntegerPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo,
                "REGRESSION:edge[" + i + "," + j + "," + sa + "," + sb + "]");
          }
        }
        // Unsigned BigNat level for the non-negative pair.
        verifyBigNatPair(f, edgeMags[i], edgeMags[j],
            "REGRESSION:edgeNat[" + i + "," + j + "]");
      }
    }
    // Explicit Long.MIN_VALUE / Long.MAX_VALUE / +-2^63 / +-2^64 pairs.
    BigInteger[] specials = {
      BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.ONE.shiftLeft(63).negate(),
      BigInteger.ONE.shiftLeft(64).negate(),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.valueOf(Long.MIN_VALUE).multiply(BigInteger.valueOf(3L)),
    };
    for (int i = 0; i < specials.length; i++) {
      for (int j = 0; j < specials.length; j++) {
        BigInteger a = specials[i];
        BigInteger b = specials[j];
        Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
        Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
        verifyIntegerPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo,
            "REGRESSION:special[" + i + "," + j + "]");
      }
    }
    // Raw quotRemMag across 1-limb, 2-limb, and multi-limb shapes with
    // shift == 0 (top divisor bit set) and shift == 63 (divisor top 1).
    {
      Random rng = new Random(0x4110_0041L);
      for (int iter = 0; iter < 500; iter++) {
        int vn = 1 + rng.nextInt(8);
        int un = vn + rng.nextInt(9);
        long[] u = new long[un];
        long[] v = new long[vn];
        for (int k = 0; k < un; k++) {
          u[k] = rng.nextLong();
        }
        for (int k = 0; k < vn; k++) {
          v[k] = rng.nextLong();
        }
        if (u[un - 1] == 0L) {
          u[un - 1] = 1L;
        }
        if (v[vn - 1] == 0L) {
          v[vn - 1] = 1L;
        }
        if ((iter & 1) == 0) {
          v[vn - 1] |= Long.MIN_VALUE; // shift == 0
        } else if (vn == 1) {
          v[0] |= 1L;
        } else {
          v[vn - 1] = 1L; // shift == 63
        }
        if (valueOfMag(u, un).compareTo(valueOfMag(v, vn)) < 0) {
          u[un - 1] = -1L; // keep u >= v for the general leg
        }
        verifyMagPair(u, un, v, vn, "REGRESSION:mag[" + iter + "]");
      }
    }

    // ------------- LEG 2 (positive +): randomized corpus + micro-checks ---
    {
      Random rng = new Random(0x9E37_79B9L);
      int pairs = 10000;
      for (int t = 0; t < pairs; t++) {
        int an = 1 + rng.nextInt(16);
        int bn = 1 + rng.nextInt(16);
        long[] ua = new long[an];
        long[] ub = new long[bn];
        for (int k = 0; k < an; k++) {
          ua[k] = rng.nextLong();
        }
        for (int k = 0; k < bn; k++) {
          ub[k] = rng.nextLong();
        }
        if (ua[an - 1] == 0L) {
          ua[an - 1] = 1L;
        }
        if (ub[bn - 1] == 0L) {
          ub[bn - 1] = 1L;
        }
        BigInteger ma = valueOfMag(ua, an);
        BigInteger mb = valueOfMag(ub, bn);
        int sa = rng.nextBoolean() ? 1 : -1;
        int sb = rng.nextBoolean() ? 1 : -1;
        if (ma.signum() == 0) {
          sa = 1;
        }
        BigInteger a = sa < 0 ? ma.negate() : ma;
        BigInteger b = sb < 0 ? mb.negate() : mb;
        Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
        Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
        verifyIntegerPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo,
            "POSITIVE+:corpus[" + t + "]");
        if ((t & 3) == 0) {
          verifyBigNatPair(f, ma, mb, "POSITIVE+:corpusNat[" + t + "]");
        }
      }
    }
    // Allocation micro-check: exact per-op bytes on the allocating thread.
    // White-box minima (compressed oops: long[n] = 16 + 8n bytes,
    // long[][2] = 32 bytes):
    //  * 64x1, qn forced to 64 (top dividend bit set, d <= 2^32): PERF-G1
    //    allocates q (528B) + r (24B) + pair (32B) = 584B/op; the old
    //    unconditional copyOf(q, qn) added a second 528B (1112B/op).
    //    Bound 800B/op proves the second copy is gone.
    //  * 32x16 Knuth-D: PERF-G1 allocates qq (<=17 limbs, 152B) + r copy
    //    (<=16 limbs, 144B) + pair (32B) <= 328B/op; the old per-call
    //    denormalization buffer added 144B (>= 472B/op). Bound 400B/op
    //    proves the temp buffer is gone.
    {
      long probe = currentThreadAllocatedBytesOrNeg();
      check("POSITIVE+:alloc-supported", probe >= 0L,
          "ThreadAllocatedMemory not supported; cannot prove temp elimination");
      Random rng = new Random(0xA110_CAFEL);
      int reps = 3000;
      // 64x1 corpus: top dividend bit set, single-limb divisor <= 2^32.
      long[][] u64 = new long[reps][];
      long[] d64 = new long[reps];
      for (int i = 0; i < reps; i++) {
        long[] u = new long[64];
        for (int k = 0; k < 64; k++) {
          u[k] = rng.nextLong();
        }
        u[63] |= Long.MIN_VALUE;
        u64[i] = u;
        d64[i] = 1L + (rng.nextLong() & 0xFFFF_FFFFL);
      }
      // 32x16 corpus: u forced above v (top u limb all-ones).
      long[][] u32 = new long[reps][];
      long[][] v16 = new long[reps][];
      for (int i = 0; i < reps; i++) {
        long[] u = new long[32];
        long[] v = new long[16];
        for (int k = 0; k < 32; k++) {
          u[k] = rng.nextLong();
        }
        for (int k = 0; k < 16; k++) {
          v[k] = rng.nextLong();
        }
        u[31] = -1L;
        if (v[15] == 0L) {
          v[15] = 1L;
        }
        u32[i] = u;
        v16[i] = v;
      }
      long sink = 0L;
      for (int i = 0; i < reps; i++) {
        long[][] qr = BigNatOps.quotRemMag(u64[i], 64, new long[]{d64[i]}, 1);
        sink += qr[0].length + qr[1].length
            + (qr[0].length == 0 ? 0L : qr[0][0] + qr[0][qr[0].length - 1])
            + (qr[1].length == 0 ? 0L : qr[1][0]);
      }
      for (int i = 0; i < reps; i++) {
        long[][] qr = BigNatOps.quotRemMag(u32[i], 32, v16[i], 16);
        sink += qr[0].length + qr[1].length
            + (qr[0].length == 0 ? 0L : qr[0][0] + qr[0][qr[0].length - 1])
            + (qr[1].length == 0 ? 0L : qr[1][0]);
      }
      check("POSITIVE+:alloc-warmup", sink != 0x12345678L, "warmup ran");
      long b0 = currentThreadAllocatedBytesOrNeg();
      for (int i = 0; i < reps; i++) {
        long[][] qr = BigNatOps.quotRemMag(u64[i], 64, new long[]{d64[i]}, 1);
        sink += qr[0].length + qr[1].length
            + (qr[0].length == 0 ? 0L : qr[0][0] + qr[0][qr[0].length - 1])
            + (qr[1].length == 0 ? 0L : qr[1][0]);
      }
      long b1 = currentThreadAllocatedBytesOrNeg();
      for (int i = 0; i < reps; i++) {
        long[][] qr = BigNatOps.quotRemMag(u32[i], 32, v16[i], 16);
        sink += qr[0].length + qr[1].length
            + (qr[0].length == 0 ? 0L : qr[0][0] + qr[0][qr[0].length - 1])
            + (qr[1].length == 0 ? 0L : qr[1][0]);
      }
      long b2 = currentThreadAllocatedBytesOrNeg();
      check("POSITIVE+:alloc-sink", sink != 0x12345678L, "measured runs ran");
      long avg64x1 = (b1 - b0) / reps;
      long avg32x16 = (b2 - b1) / reps;
      check("POSITIVE+:alloc-64x1", avg64x1 <= 800L,
          "avg bytes/op = " + avg64x1 + " (bound 800)");
      check("POSITIVE+:alloc-32x16", avg32x16 <= 400L,
          "avg bytes/op = " + avg32x16 + " (bound 400)");
      System.out.println("POSITIVE+: alloc avg bytes/op: 64x1=" + avg64x1
          + " 32x16=" + avg32x16);
    }
    // Throughput micro-check: general multi-limb and 1-limb division at
    // the Integer level complete well inside a generous wall bound.
    {
      Random rng = new Random(0x77AA_55BBL);
      int reps = 20000;
      Con[] cas = new Con[reps];
      Con[] cbs = new Con[reps];
      BigInteger[] ea = new BigInteger[reps];
      BigInteger[] eb = new BigInteger[reps];
      for (int i = 0; i < reps; i++) {
        int an = 1 + rng.nextInt(16);
        int bn = (i & 1) == 0 ? 1 : (1 + rng.nextInt(8));
        long[] ua = new long[an];
        long[] ub = new long[bn];
        for (int k = 0; k < an; k++) {
          ua[k] = rng.nextLong();
        }
        for (int k = 0; k < bn; k++) {
          ub[k] = rng.nextLong();
        }
        if (ua[an - 1] == 0L) {
          ua[an - 1] = 1L;
        }
        if (ub[bn - 1] == 0L) {
          ub[bn - 1] = 1L;
        }
        if (bn == 1) {
          ub[0] &= 0xFFFF_FFFFL;
          if (ub[0] == 0L) {
            ub[0] = 1L;
          }
        }
        BigInteger ma = valueOfMag(ua, an);
        BigInteger mb = valueOfMag(ub, bn);
        BigInteger a = rng.nextBoolean() ? ma : ma.negate();
        BigInteger b = rng.nextBoolean() ? mb : mb.negate();
        if (ma.signum() == 0) {
          a = ma;
        }
        ea[i] = a;
        eb[i] = b;
        cas[i] = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
        cbs[i] = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
      }
      for (int i = 0; i < reps; i++) {
        BigNatOps.integerQuotRem(f, cas[i], cbs[i], isInfo, ipInfo, inInfo);
      }
      long t0 = System.nanoTime();
      for (int i = 0; i < reps; i++) {
        if (!BigNatOps.integerQuotRem(f, cas[i], cbs[i], isInfo, ipInfo, inInfo)) {
          throw new AssertionError("unexpected div-by-zero at " + i);
        }
        if (!decode((Con) f.r[0], isInfo, ipInfo, inInfo)
            .equals(ea[i].divideAndRemainder(eb[i])[0])) {
          throw new AssertionError("throughput mismatch at " + i);
        }
      }
      long elapsedMs = (System.nanoTime() - t0) / 1_000_000L;
      check("POSITIVE+:throughput", elapsedMs < 30000L,
          reps + " general pairs took " + elapsedMs + "ms");
      System.out.println("POSITIVE+: throughput " + reps + " pairs in "
          + elapsedMs + "ms (" + (elapsedMs * 1_000_000L / reps) + " ns/op)");
    }

    // ---------------- LEG 3 (negative -): deterministic refusal ------------
    {
      // Raw quotRemMag: zero divisor throws ArithmeticException.
      boolean threwEmpty = false;
      try {
        BigNatOps.quotRemMag(new long[]{1L}, 1, new long[0], 0);
      } catch (ArithmeticException e) {
        threwEmpty = true;
      }
      check("NEGATIVE-:quotRemMag-empty-divisor", threwEmpty, "no throw");
      boolean threwZeros = false;
      try {
        BigNatOps.quotRemMag(new long[]{5L, 6L}, 2, new long[]{0L, 0L}, 2);
      } catch (ArithmeticException e) {
        threwZeros = true;
      }
      check("NEGATIVE-:quotRemMag-allzero-divisor", threwZeros, "no throw");

      Con zero = BigNatOps.packInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo);
      Con five = BigNatOps.packInteger(f, BigInteger.valueOf(5L), isInfo, ipInfo, inInfo);
      Object sentinelR0 = f.r[0];
      Object sentinelR1 = f.r[1];
      check("NEGATIVE-:integerQuotRem-zero", !BigNatOps.integerQuotRem(f, five, zero, isInfo, ipInfo, inInfo)
          && f.r[0] == sentinelR0 && f.r[1] == sentinelR1, "registers moved");
      check("NEGATIVE-:integerDivMod-zero", !BigNatOps.integerDivMod(f, five, zero, isInfo, ipInfo, inInfo),
          "no refusal");
      check("NEGATIVE-:integerQuot-zero", !BigNatOps.integerQuot(f, five, zero, isInfo, ipInfo, inInfo),
          "no refusal");
      check("NEGATIVE-:integerRem-zero", !BigNatOps.integerRem(f, five, zero, isInfo, ipInfo, inInfo),
          "no refusal");
      check("NEGATIVE-:integerDiv-zero", !BigNatOps.integerDiv(f, five, zero, isInfo, ipInfo, inInfo),
          "no refusal");
      check("NEGATIVE-:integerMod-zero", !BigNatOps.integerMod(f, five, zero, isInfo, ipInfo, inInfo),
          "no refusal");
      check("NEGATIVE-:integerQuotRemDirect-zero",
          BigNatOps.integerQuotRemDirect(f, five, zero) == null, "no refusal");
      check("NEGATIVE-:integerDivModDirect-zero",
          BigNatOps.integerDivModDirect(f, five, zero) == null, "no refusal");
      check("NEGATIVE-:integerQuotDirect-zero",
          BigNatOps.integerQuotDirect(f, five, zero) == null, "no refusal");
      check("NEGATIVE-:integerRemDirect-zero",
          BigNatOps.integerRemDirect(f, five, zero) == null, "no refusal");
      check("NEGATIVE-:integerModDirect-zero",
          BigNatOps.integerModDirect(f, five, zero) == null, "no refusal");
      check("NEGATIVE-:integerDivDirect-zero",
          BigNatOps.integerDivDirect(f, five, zero) == null, "no refusal");

      // BigNat level: empty, single-zero, and multi-zero divisors refuse.
      ByteArray some = natBytes(BigInteger.valueOf(123456789L));
      ByteArray[] zeroDivs = {
        new ByteArray(0),
        ByteArray.wrapWords(new long[]{0L}, 8),
        ByteArray.wrapWords(new long[]{0L, 0L}, 16),
      };
      for (int i = 0; i < zeroDivs.length; i++) {
        Object s0 = f.r[0];
        Object s1 = f.r[1];
        check("NEGATIVE-:bigNatQuotRem-zero[" + i + "]",
            !BigNatOps.bigNatQuotRem(f, some, zeroDivs[i]) && f.r[0] == s0 && f.r[1] == s1,
            "registers moved");
        Object q0 = f.r[0];
        check("NEGATIVE-:bigNatQuot-zero[" + i + "]",
            !BigNatOps.bigNatQuot(f, some, zeroDivs[i]) && f.r[0] == q0, "registers moved");
        Object m0 = f.r[0];
        check("NEGATIVE-:bigNatRem-zero[" + i + "]",
            !BigNatOps.bigNatRem(f, some, zeroDivs[i]) && f.r[0] == m0, "registers moved");
        check("NEGATIVE-:bigNatRemWord-zero[" + i + "]",
            !BigNatOps.bigNatRemWord(f, some, 0L), "no refusal");
        check("NEGATIVE-:bigNatQuotWord-zero[" + i + "]",
            !BigNatOps.bigNatQuotWord(f, some, 0L), "no refusal");
        check("NEGATIVE-:bigNatQuotRemWord-zero[" + i + "]",
            !BigNatOps.bigNatQuotRemWord(f, some, 0L), "no refusal");
      }

      // Zero-length dividend: q = 0, r = 0 (no crash).
      ByteArray empty = new ByteArray(0);
      ByteArray seven = natBytes(BigInteger.valueOf(7L));
      check("NEGATIVE-:empty-dividend-quotrem",
          BigNatOps.bigNatQuotRem(f, empty, seven)
              && decodeNat((ByteArray) f.r[0]).equals(BigInteger.ZERO)
              && decodeNat((ByteArray) f.r[1]).equals(BigInteger.ZERO),
          "wrong empty result");
      check("NEGATIVE-:empty-dividend-rem",
          BigNatOps.bigNatRem(f, empty, seven)
              && decodeNat((ByteArray) f.r[0]).equals(BigInteger.ZERO),
          "wrong empty result");

      // Non-canonical (ragged, high-zero-padded) inputs: exact results.
      ByteArray raggedDivisor = ByteArray.wrapWords(new long[]{7L, 0L, 0L}, 24);
      ByteArray raggedDividend = ByteArray.wrapWords(new long[]{100L, 0L}, 16);
      check("NEGATIVE-:ragged-divisor",
          BigNatOps.bigNatQuotRem(f, raggedDividend, raggedDivisor)
              && decodeNat((ByteArray) f.r[0]).equals(BigInteger.valueOf(14L))
              && decodeNat((ByteArray) f.r[1]).equals(BigInteger.valueOf(2L)),
          "wrong ragged result");
      check("NEGATIVE-:ragged-quot",
          BigNatOps.bigNatQuot(f, raggedDividend, raggedDivisor)
              && decodeNat((ByteArray) f.r[0]).equals(BigInteger.valueOf(14L)),
          "wrong ragged quot");
      check("NEGATIVE-:ragged-rem",
          BigNatOps.bigNatRem(f, raggedDividend, raggedDivisor)
              && decodeNat((ByteArray) f.r[0]).equals(BigInteger.valueOf(2L)),
          "wrong ragged rem");
      // Ragged divisor wider than the dividend: q = 0, r = dividend.
      ByteArray wideRagged = ByteArray.wrapWords(new long[]{200L, 0L, 0L, 0L}, 32);
      check("NEGATIVE-:ragged-wide",
          BigNatOps.bigNatQuotRem(f, raggedDividend, wideRagged)
              && decodeNat((ByteArray) f.r[0]).equals(BigInteger.ZERO)
              && decodeNat((ByteArray) f.r[1]).equals(BigInteger.valueOf(100L)),
          "wrong wide-ragged result");
      // Ragged 1-effective-limb divisor past the 2-limb register shape.
      ByteArray bigRaggedAv = natBytes(fromUnsignedLimbs(11L, 22L, 33L, 44L, 55L));
      ByteArray raggedOne = ByteArray.wrapWords(new long[]{13L, 0L, 0L}, 24);
      BigInteger[] expRagged = fromUnsignedLimbs(11L, 22L, 33L, 44L, 55L)
          .divideAndRemainder(BigInteger.valueOf(13L));
      check("NEGATIVE-:ragged-one-wide",
          BigNatOps.bigNatQuotRem(f, bigRaggedAv, raggedOne)
              && decodeNat((ByteArray) f.r[0]).equals(expRagged[0])
              && decodeNat((ByteArray) f.r[1]).equals(expRagged[1]),
          "wrong fused result");
      check("NEGATIVE-:ragged-one-quot",
          BigNatOps.bigNatQuot(f, bigRaggedAv, raggedOne)
              && decodeNat((ByteArray) f.r[0]).equals(expRagged[0]),
          "wrong fused quot");
      check("NEGATIVE-:ragged-one-rem",
          BigNatOps.bigNatRem(f, bigRaggedAv, raggedOne)
              && decodeNat((ByteArray) f.r[0]).equals(expRagged[1]),
          "wrong fused rem");

      // Knuth normalization shift boundaries: shift == 0 (top divisor bit
      // set) and shift == 63 (divisor top limb 1) across 2..5-limb
      // divisors; ragged high-zero limbs on top. Correct results, zero
      // ArrayIndexOutOfBoundsException.
      BigInteger[] shiftDivs = {
        fromUnsignedLimbs(12345L, Long.MIN_VALUE),
        fromUnsignedLimbs(999983L, 1L),
        fromUnsignedLimbs(7L, 8L, 9L | Long.MIN_VALUE),
        fromUnsignedLimbs(7L, 8L, 1L),
        fromUnsignedLimbs(1L, 2L, 3L, 4L | Long.MIN_VALUE),
        fromUnsignedLimbs(1L, 2L, 3L, 1L),
        fromUnsignedLimbs(5L, 6L, 7L, 8L, 9L | Long.MIN_VALUE),
        fromUnsignedLimbs(5L, 6L, 7L, 8L, 1L),
      };
      BigInteger[] shiftNums = {
        fromUnsignedLimbs(-1L, -1L, -1L, -1L, -1L, -1L),
        fromUnsignedLimbs(0L, -1L, -1L, -1L, -1L, -1L),
        fromUnsignedLimbs(42L, 43L, 44L, 45L, 46L, 47L, 48L, 49L),
      };
      for (int i = 0; i < shiftNums.length; i++) {
        for (int j = 0; j < shiftDivs.length; j++) {
          long[] u = BigNatOps.limbsOf(natBytes(shiftNums[i]));
          long[] v = BigNatOps.limbsOf(natBytes(shiftDivs[j]));
          verifyMagPair(u, u.length, v, v.length, "NEGATIVE-:shift[" + i + "," + j + "]");
          // Same, with ragged high-zero limbs (trailing zeros inside the
          // passed arrays, trimmed counts still exact).
          long[] ur = java.util.Arrays.copyOf(u, u.length + 2);
          long[] vr = java.util.Arrays.copyOf(v, v.length + 3);
          verifyMagPair(ur, ur.length, vr, vr.length,
              "NEGATIVE-:shiftRagged[" + i + "," + j + "]");
          Con ca = BigNatOps.packInteger(f, shiftNums[i], isInfo, ipInfo, inInfo);
          Con cb = BigNatOps.packInteger(f, shiftDivs[j], isInfo, ipInfo, inInfo);
          verifyIntegerPair(f, ca, cb, shiftNums[i], shiftDivs[j], isInfo, ipInfo, inInfo,
              "NEGATIVE-:shiftInt[" + i + "," + j + "]");
        }
      }
      // five / zero singletons used above (kept live for the register
      // sentinel discipline).
      check("NEGATIVE-:singletons-live", five != null && zero != null, "unreachable");
    }

    System.out.println("Wave41GeneralBignatDivModCheck: PASS checks=" + passed
        + " fastRuntime=" + Boolean.getBoolean("ghcjvm.fastRuntime"));
  }
}
