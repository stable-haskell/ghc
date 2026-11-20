// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * Wave 33N Gate-1 check: differential verification of {@link BigNatOps}
 * same-length 64-bit division ({@code divSameLenInto}/{@code divSameLenCon}),
 * {@code truncShortCon}/{@code floorShortCon} {@code |a| <= |b|} shortcuts
 * (including canonical vs non-canonical {@code a} and opposite-sign
 * {@code subMag4} floor remainder), exact-size {@code addSameSign4}/{@code subMag4},
 * {@code compareMagCons}/{@code scalarLimb}/{@code isCanonicalIntCon} direct-word
 * paths, and {@code chargeCon} nursery-buffered accounting across both default
 * and {@code -Dghcjvm.fastRuntime=true} modes.
 */
public final class Wave33NBigNatDivModFastCheck {
  private Wave33NBigNatDivModFastCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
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

  private static Con makeNonCanonical(Info ipInfo, Info inInfo, boolean neg, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(limbs.clone(), limbs.length * 8);
    return new Con.R1(neg ? inInfo : ipInfo, ba);
  }

  private static void verifyPair(
      Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag) {
    verifyPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo, tag, true);
  }

  private static void verifyPair(
      Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag, boolean requireCanonRem) {
    // Add & Sub (exercises addSameSign4, subMag4, compareMagCons, scalarLimb)
    BigInteger expAdd = a.add(b);
    BigInteger expSub = a.subtract(b);
    boolean okAdd = BigNatOps.integerAdd(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":add", okAdd && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expAdd)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + f.r[0] + " exp=" + expAdd);
    boolean okSub = BigNatOps.integerSub(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":sub", okSub && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expSub)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + f.r[0] + " exp=" + expSub);

    if (b.signum() == 0) {
      return;
    }
    BigInteger[] tExp = a.divideAndRemainder(b);
    BigInteger[] fExp = refFloor(a, b);

    // integerQuotRem
    boolean okQR = BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo);
    Con tq = (Con) f.r[0];
    Con tr = (Con) f.r[1];
    check(tag + ":quotRem", okQR
        && decode(tq, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode(tr, isInfo, ipInfo, inInfo).equals(tExp[1])
        && isCanonicalShape(tq, isInfo, ipInfo, inInfo)
        && (!requireCanonRem || isCanonicalShape(tr, isInfo, ipInfo, inInfo)),
        "a=" + a + " b=" + b + " got=(" + decode(tq, isInfo, ipInfo, inInfo)
            + "," + decode(tr, isInfo, ipInfo, inInfo) + ") exp=(" + tExp[0] + "," + tExp[1] + ")");

    // integerDivMod
    boolean okDM = BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo);
    Con fq = (Con) f.r[0];
    Con fr = (Con) f.r[1];
    check(tag + ":divMod", okDM
        && decode(fq, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode(fr, isInfo, ipInfo, inInfo).equals(fExp[1])
        && isCanonicalShape(fq, isInfo, ipInfo, inInfo)
        && (!requireCanonRem || isCanonicalShape(fr, isInfo, ipInfo, inInfo)),
        "a=" + a + " b=" + b + " got=(" + decode(fq, isInfo, ipInfo, inInfo)
            + "," + decode(fr, isInfo, ipInfo, inInfo) + ") exp=(" + fExp[0] + "," + fExp[1] + ")");

    // Single-output quot, rem, div, mod
    boolean okQ = BigNatOps.integerQuot(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":quot", okQ && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[0]),
        "got=" + f.r[0] + " exp=" + tExp[0]);
    boolean okR = BigNatOps.integerRem(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":rem", okR && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[1]),
        "got=" + f.r[0] + " exp=" + tExp[1]);
    boolean okD = BigNatOps.integerDiv(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":div", okD && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[0]),
        "got=" + f.r[0] + " exp=" + fExp[0]);
    boolean okM = BigNatOps.integerMod(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":mod", okM && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[1]),
        "got=" + f.r[0] + " exp=" + fExp[1]);

    // Direct register helpers
    UnboxedRet.RetRR dqr = BigNatOps.integerQuotRemDirect(f, ca, cb);
    check(tag + ":quotRemDirect", dqr != null
        && decode((Con) dqr.r0, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode((Con) dqr.r1, isInfo, ipInfo, inInfo).equals(tExp[1]),
        "dqr mismatch");
    UnboxedRet.RetRR ddm = BigNatOps.integerDivModDirect(f, ca, cb);
    check(tag + ":divModDirect", ddm != null
        && decode((Con) ddm.r0, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode((Con) ddm.r1, isInfo, ipInfo, inInfo).equals(fExp[1]),
        "ddm mismatch");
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

  public static void main(String[] args) {
    Info isInfo = Info.constructor("IS", 1, new byte[]{Abi.REP_WORD});
    Info ipInfo = Info.constructor("IP", 2, new byte[]{Abi.REP_REF});
    Info inInfo = Info.constructor("IN", 3, new byte[]{Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);

    // 1. Targeted divSameLenInto / divSameLenCon adversarial edge cases:
    //    - s == 0 (top bit of v set => q0 == 1)
    //    - s == 63 (vTop == 1, uTop == 0xFFFF_FFFF_FFFF_FFFF => q0 == 2^64-1,
    //      floor opposite-sign q = -(q0+1) = -2^64 carries to 2 limbs!)
    //    - Knuth qHat overestimate by 1 and by 2
    //    - exact divisibility (r == 0) across 2, 3, 4, 5 limbs
    //    - addSameSign4 carry-out from 4 limbs to 5 limbs & subMag4 borrow across all 4 limbs
    BigInteger[] edgeMags = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.ONE.shiftLeft(63),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      // 2-limb boundary
      fromUnsignedLimbs(0L, 1L),
      fromUnsignedLimbs(-1L, 1L),
      fromUnsignedLimbs(-1L, -1L),
      fromUnsignedLimbs(0L, Long.MIN_VALUE),
      fromUnsignedLimbs(-1L, Long.MIN_VALUE),
      // 3-limb adversarial Knuth overestimate & s=0/s=63/carry-out cases
      fromUnsignedLimbs(0L, 0L, 1L),
      fromUnsignedLimbs(-1L, -1L, 1L),
      fromUnsignedLimbs(0L, -1L, 1L),
      fromUnsignedLimbs(-1L, -1L, -1L),
      fromUnsignedLimbs(0L, 0L, Long.MIN_VALUE),
      fromUnsignedLimbs(-1L, -1L, Long.MIN_VALUE),
      fromUnsignedLimbs(-1L, -1L, 0x8000_0000_0000_0001L),
      fromUnsignedLimbs(0L, 0xFFFF_FFFF_FFFF_FFFFL, 0x4000_0000_0000_0000L),
      fromUnsignedLimbs(0L, 0L, 0x7FFF_FFFF_FFFF_FFFFL),
      // 4-limb adversarial (256-bit, matching integer-divmod & 4->5 carry)
      fromUnsignedLimbs(0L, 0L, 0L, 1L),
      fromUnsignedLimbs(-1L, -1L, -1L, 1L),
      fromUnsignedLimbs(1L, 0L, 0L, 1L),
      fromUnsignedLimbs(-1L, -1L, -1L, -1L),
      fromUnsignedLimbs(0L, 0L, 0L, Long.MIN_VALUE),
      fromUnsignedLimbs(-1L, -1L, -1L, Long.MIN_VALUE),
      fromUnsignedLimbs(0L, -1L, -1L, 0x0000_0000_0000_0001L),
      fromUnsignedLimbs(-2L, -1L, -1L, -1L),
      // 5-limb (exercises >4 fallback in floorShortCon & divSameLenCon n=5)
      fromUnsignedLimbs(0L, 0L, 0L, 0L, 1L),
      fromUnsignedLimbs(-1L, -1L, -1L, -1L, 1L),
      fromUnsignedLimbs(-1L, -1L, -1L, -1L, -1L),
      fromUnsignedLimbs(0L, 0L, 0L, 0L, Long.MIN_VALUE),
    };

    // Explicit q0 == 2^64 - 1 with non-zero remainder (opposite-sign floor => q = -2^64)
    BigInteger vTinyTop3 = fromUnsignedLimbs(1L, 0L, 1L);
    BigInteger uMax3 = fromUnsignedLimbs(-1L, -1L, -1L);
    BigInteger vTinyTop4 = fromUnsignedLimbs(3L, 0L, 0L, 1L);
    BigInteger uMax4 = fromUnsignedLimbs(-1L, -1L, -1L, -1L);
    for (BigInteger[] special : new BigInteger[][]{
        {uMax3, vTinyTop3},
        {uMax3.negate(), vTinyTop3},
        {uMax3, vTinyTop3.negate()},
        {uMax3.negate(), vTinyTop3.negate()},
        {uMax4, vTinyTop4},
        {uMax4.negate(), vTinyTop4},
        {uMax4, vTinyTop4.negate()},
        {uMax4.negate(), vTinyTop4.negate()},
        // Exact multiple with q0 = 2^64 - 1 (remainder == 0)
        {vTinyTop3.multiply(fromUnsignedLimbs(-1L)), vTinyTop3},
        {vTinyTop3.multiply(fromUnsignedLimbs(-1L)).negate(), vTinyTop3},
        // Exact Knuth overestimate by 2: v = (1, 2^64-1, 2^64-1), u = (0, 2^64-1, 2^64-1) * 2 + ...
        {fromUnsignedLimbs(0L, -1L, -2L), fromUnsignedLimbs(-1L, -1L, 1L)},
        {fromUnsignedLimbs(0L, 0L, 0xFFFF_FFFF_FFFF_FFFEL), fromUnsignedLimbs(-1L, -1L, 2L)},
    }) {
      Con ca = BigNatOps.packInteger(f, special[0], isInfo, ipInfo, inInfo);
      Con cb = BigNatOps.packInteger(f, special[1], isInfo, ipInfo, inInfo);
      verifyPair(f, ca, cb, special[0], special[1], isInfo, ipInfo, inInfo, "special");
    }

    // All pairs of edgeMags across all 4 sign combinations (sampled systematically)
    for (int i = 0; i < edgeMags.length; i++) {
      for (int j = 0; j < edgeMags.length; j++) {
        for (int sa : new int[]{1, -1}) {
          if (edgeMags[i].signum() == 0 && sa < 0) continue;
          BigInteger a = sa < 0 ? edgeMags[i].negate() : edgeMags[i];
          Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
          for (int sb : new int[]{1, -1}) {
            if (edgeMags[j].signum() == 0 && sb < 0) continue;
            BigInteger b = sb < 0 ? edgeMags[j].negate() : edgeMags[j];
            Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
            verifyPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo, "edge[" + i + "," + j + "]");
          }
        }
      }
    }

    // 2. Non-canonical IP/IN input handling when |a| < |b| with equal raw byte length
    //    (bypasses isSmallVsWide raw-length check and exercises truncShortCon/floorShortCon repacking!)
    Con nonCanonSmall = makeNonCanonical(ipInfo, inInfo, false, 42L, 0L, 0L, 0L);
    Con nonCanonNegSmall = makeNonCanonical(ipInfo, inInfo, true, 42L, 0L, 0L, 0L);
    Con nonCanon3 = makeNonCanonical(ipInfo, inInfo, false, 7L, 8L, 9L, 0L);
    BigInteger bigB = fromUnsignedLimbs(1L, 2L, 3L, 4L);
    Con conBigB = BigNatOps.packInteger(f, bigB, isInfo, ipInfo, inInfo);
    Con conNegBigB = BigNatOps.packInteger(f, bigB.negate(), isInfo, ipInfo, inInfo);
    verifyPair(f, nonCanonSmall, conBigB, BigInteger.valueOf(42), bigB, isInfo, ipInfo, inInfo, "nonCanon+pos", true);
    verifyPair(f, nonCanonSmall, conNegBigB, BigInteger.valueOf(42), bigB.negate(), isInfo, ipInfo, inInfo, "nonCanon+neg", true);
    verifyPair(f, nonCanonNegSmall, conBigB, BigInteger.valueOf(-42), bigB, isInfo, ipInfo, inInfo, "nonCanonNeg+pos", true);
    verifyPair(f, nonCanonNegSmall, conNegBigB, BigInteger.valueOf(-42), bigB.negate(), isInfo, ipInfo, inInfo, "nonCanonNeg+neg", true);
    verifyPair(f, nonCanon3, conBigB, fromUnsignedLimbs(7L, 8L, 9L), bigB, isInfo, ipInfo, inInfo, "nonCanon3+pos", true);
    verifyPair(f, nonCanon3, conNegBigB, fromUnsignedLimbs(7L, 8L, 9L), bigB.negate(), isInfo, ipInfo, inInfo, "nonCanon3+neg", true);

    // 3. Direct quotRemMag same-length and mixed-length differential
    Random rng = new Random(0x33F1_D170L);
    for (int iter = 0; iter < 500; iter++) {
      int n = 2 + rng.nextInt(6);
      long[] u = new long[n];
      long[] v = new long[n];
      for (int k = 0; k < n; k++) {
        u[k] = rng.nextLong();
        v[k] = rng.nextLong();
      }
      if (v[n - 1] == 0L) v[n - 1] = 1L;
      if (u[n - 1] == 0L) u[n - 1] = 1L;
      // Also bias leading zeros across full 0..63 range
      if ((iter & 3) == 0) {
        int shift = rng.nextInt(64);
        v[n - 1] = (v[n - 1] >>> shift) | 1L;
      }
      BigInteger bu = fromUnsignedLimbs(u);
      BigInteger bv = fromUnsignedLimbs(v);
      long[][] qr = BigNatOps.quotRemMag(u, n, v, n);
      BigInteger[] exp = bu.divideAndRemainder(bv);
      BigInteger gotQ = qr[0].length == 0 ? BigInteger.ZERO : fromUnsignedLimbs(qr[0]);
      BigInteger gotR = qr[1].length == 0 ? BigInteger.ZERO : fromUnsignedLimbs(qr[1]);
      check("quotRemMag[" + iter + "]", gotQ.equals(exp[0]) && gotR.equals(exp[1]),
          "n=" + n + " got=(" + gotQ + "," + gotR + ") exp=(" + exp[0] + "," + exp[1] + ")");
    }

    // 4. Randomized 1..320-bit signed pairs matching integer-divmod workload
    for (int iter = 0; iter < 1500; iter++) {
      int bitsA = 1 + rng.nextInt(320);
      int bitsB = (iter % 3 == 0) ? bitsA : (1 + rng.nextInt(320));
      BigInteger a = new BigInteger(bitsA, rng);
      BigInteger b = new BigInteger(bitsB, rng);
      if (rng.nextBoolean()) a = a.negate();
      if (rng.nextBoolean()) b = b.negate();
      if (b.signum() == 0) b = BigInteger.ONE;
      Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
      Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
      verifyPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo, "rand[" + iter + "]");
    }

    // 5. Allocation charge parity check with semantic field reps (exercises chargeCon fast + fallback paths)
    Info isSem = Info.constructor("IS", 1, new byte[]{Abi.REP_WORD}, new String[]{"int64"});
    Info ipSem = Info.constructor("IP", 2, new byte[]{Abi.REP_REF}, new String[]{"unlifted"});
    Info inSem = Info.constructor("IN", 3, new byte[]{Abi.REP_REF}, new String[]{"unlifted"});
    Fiber fBuf = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    fBuf.nurseryBufferingActive = true;
    long beforeAlloc = AllocationCounterOps.readCurrent(fBuf);
    Con ca4 = BigNatOps.packInteger(f, fromUnsignedLimbs(11L, 22L, 33L, 44L), isSem, ipSem, inSem);
    Con cb4 = BigNatOps.packInteger(f, fromUnsignedLimbs(3L, 4L, 5L, 6L), isSem, ipSem, inSem);
    BigNatOps.integerDivMod(fBuf, ca4, cb4, isSem, ipSem, inSem);
    long charged = beforeAlloc - AllocationCounterOps.readCurrent(fBuf);
    check("allocChargePositive", charged > 0L, "charged=" + charged);

    System.out.println("PASS Wave33NBigNatDivModFastCheck (" + passed + " checks)");
  }
}
