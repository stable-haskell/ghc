// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Wave 34AL check: exhaustive {@code quotRem}/{@code divMod} differential
 * verification for the 1..6-limb signed {@code Integer} fast lanes (WO-W34AL).
 *
 * <p>Covers both the eager {@link BigNatOps} entry points
 * ({@code integerQuotRem}, {@code integerDivMod}, {@code integerQuot},
 * {@code integerRem}, {@code integerDiv}, {@code integerMod},
 * {@code integerMul}, {@code integerAdd}, {@code integerSub}) and the
 * {@code $jvmDirect} register helpers ({@code integerQuotRemDirect},
 * {@code integerDivModDirect}, {@code integerMulDirect},
 * {@code integerAddDirect}, {@code integerSubDirect}) plus the
 * {@link IntegerFastOps} pair fast path, across all four sign combinations,
 * powers of two {@code 2^k +/- 1}, {@code |n| < |d|}, {@code |n| == |d|},
 * {@code Long.MIN_VALUE}, unit divisors, and single/multi-limb divisors with
 * high-bit normalization edges, against
 * {@link BigInteger#divideAndRemainder} plus the exact Haskell floor
 * {@code divMod} laws. Also asserts the Haskell reconstruction and
 * sign/bound laws from {@code integer-divmod/checkPair}
 * ({@code q * d + r == n}, {@code q2 * d + m == n},
 * {@code abs m < abs d}, {@code signum m == signum d} unless
 * {@code m == 0}, and the truncating analogues).
 */
public final class Wave34ALDivModAndJsonSub2xCheck {
  private Wave34ALDivModAndJsonSub2xCheck() {}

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
      return c instanceof Con.W1;
    }
    if (c.info != ipInfo && c.info != inInfo) {
      return false;
    }
    if (!(c instanceof Con.R1)) {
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

  private static void verifyTruncLaws(String tag, BigInteger n, BigInteger d,
      BigInteger q, BigInteger r) {
    check(tag + ":truncRecon", q.multiply(d).add(r).equals(n),
        "q*d+r=" + q.multiply(d).add(r) + " n=" + n);
    if (d.signum() == 0) {
      return;
    }
    check(tag + ":truncBound", r.abs().compareTo(d.abs()) < 0,
        "|r|=" + r.abs() + " |d|=" + d.abs());
    check(tag + ":truncSign", r.signum() == 0 || r.signum() == n.signum(),
        "signum r=" + r.signum() + " signum n=" + n.signum());
  }

  private static void verifyFloorLaws(String tag, BigInteger n, BigInteger d,
      BigInteger q, BigInteger m) {
    check(tag + ":floorRecon", q.multiply(d).add(m).equals(n),
        "q*d+m=" + q.multiply(d).add(m) + " n=" + n);
    if (d.signum() == 0) {
      return;
    }
    check(tag + ":floorBound", m.abs().compareTo(d.abs()) < 0,
        "|m|=" + m.abs() + " |d|=" + d.abs());
    check(tag + ":floorSign", m.signum() == 0 || m.signum() == d.signum(),
        "signum m=" + m.signum() + " signum d=" + d.signum());
  }

  private static void verifyPair(
      Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag) {
    BigInteger expAdd = a.add(b);
    BigInteger expSub = a.subtract(b);
    BigInteger expMul = a.multiply(b);
    boolean okAdd = BigNatOps.integerAdd(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":add", okAdd && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expAdd)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);
    boolean okSub = BigNatOps.integerSub(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":sub", okSub && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expSub)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);
    boolean okMul = BigNatOps.integerMul(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":mul", okMul && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expMul)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + f.r[0] + " exp=" + expMul);
    Con dAdd = BigNatOps.integerAddDirect(f, ca, cb);
    check(tag + ":addDirect", dAdd != null
        && decode(dAdd, isInfo, ipInfo, inInfo).equals(expAdd),
        "a=" + a + " b=" + b);
    Con dSub = BigNatOps.integerSubDirect(f, ca, cb);
    check(tag + ":subDirect", dSub != null
        && decode(dSub, isInfo, ipInfo, inInfo).equals(expSub),
        "a=" + a + " b=" + b);
    Con dMul = BigNatOps.integerMulDirect(f, ca, cb);
    check(tag + ":mulDirect", dMul != null
        && decode(dMul, isInfo, ipInfo, inInfo).equals(expMul),
        "a=" + a + " b=" + b + " exp=" + expMul);

    if (b.signum() == 0) {
      boolean noQR = !BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo);
      check(tag + ":quotRemZero", noQR, "expected refusal");
      boolean noDM = !BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo);
      check(tag + ":divModZero", noDM, "expected refusal");
      check(tag + ":quotRemDirectZero",
          BigNatOps.integerQuotRemDirect(f, ca, cb) == null, "expected null");
      check(tag + ":divModDirectZero",
          BigNatOps.integerDivModDirect(f, ca, cb) == null, "expected null");
      return;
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
    verifyTruncLaws(tag + ":qr", a, b,
        decode(tq, isInfo, ipInfo, inInfo), decode(tr, isInfo, ipInfo, inInfo));

    boolean okDM = BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo);
    Con fq = (Con) f.r[0];
    Con fr = (Con) f.r[1];
    check(tag + ":divMod", okDM
        && decode(fq, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode(fr, isInfo, ipInfo, inInfo).equals(fExp[1])
        && isCanonicalShape(fq, isInfo, ipInfo, inInfo)
        && isCanonicalShape(fr, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=(" + fq + "," + fr + ")");
    verifyFloorLaws(tag + ":dm", a, b,
        decode(fq, isInfo, ipInfo, inInfo), decode(fr, isInfo, ipInfo, inInfo));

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

    UnboxedRet.RetRR dqr = BigNatOps.integerQuotRemDirect(f, ca, cb);
    check(tag + ":quotRemDirect", dqr != null
        && decode((Con) dqr.r0, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode((Con) dqr.r1, isInfo, ipInfo, inInfo).equals(tExp[1]),
        "dqr mismatch a=" + a + " b=" + b);
    verifyTruncLaws(tag + ":dqr", a, b,
        decode((Con) dqr.r0, isInfo, ipInfo, inInfo),
        decode((Con) dqr.r1, isInfo, ipInfo, inInfo));
    UnboxedRet.RetRR ddm = BigNatOps.integerDivModDirect(f, ca, cb);
    check(tag + ":divModDirect", ddm != null
        && decode((Con) ddm.r0, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode((Con) ddm.r1, isInfo, ipInfo, inInfo).equals(fExp[1]),
        "ddm mismatch a=" + a + " b=" + b);
    verifyFloorLaws(tag + ":ddm", a, b,
        decode((Con) ddm.r0, isInfo, ipInfo, inInfo),
        decode((Con) ddm.r1, isInfo, ipInfo, inInfo));

    boolean okPQR = IntegerFastOps.evalPairToScratch(
        f, IntegerFastOps.QUOT_REM, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":pairQuotRem", okPQR
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode((Con) f.r[1], isInfo, ipInfo, inInfo).equals(tExp[1]),
        "pair qr mismatch");
    boolean okPDM = IntegerFastOps.evalPairToScratch(
        f, IntegerFastOps.DIV_MOD, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":pairDivMod", okPDM
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode((Con) f.r[1], isInfo, ipInfo, inInfo).equals(fExp[1]),
        "pair dm mismatch");
  }

  public static void main(String[] args) {
    Info isInfo = Info.constructor("IS", 1, new byte[]{Abi.REP_WORD});
    Info ipInfo = Info.constructor("IP", 2, new byte[]{Abi.REP_REF});
    Info inInfo = Info.constructor("IN", 3, new byte[]{Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);

    List<BigInteger> mags = new ArrayList<>();
    mags.add(BigInteger.ZERO);
    mags.add(BigInteger.ONE);
    mags.add(BigInteger.TWO);
    for (int k : new int[]{63, 64, 65, 127, 128, 129, 191, 192, 193, 255, 256, 257}) {
      BigInteger p = BigInteger.ONE.shiftLeft(k);
      mags.add(p.subtract(BigInteger.ONE));
      mags.add(p);
      mags.add(p.add(BigInteger.ONE));
    }
    mags.add(BigInteger.valueOf(Long.MAX_VALUE));
    mags.add(BigInteger.ONE.shiftLeft(63));
    mags.add(fromUnsignedLimbs(0L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(-1L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(0L, 0L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(-1L, -1L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(0L, 0L, 0L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(-1L, -1L, -1L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(0L, 0L, 0L, 0L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(-1L, -1L, -1L, -1L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(0L, 0L, 0L, 0L, 0L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(-1L, -1L, -1L, -1L, -1L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(0L, 0L, 0L, 0L, 0L, 1L));
    for (int k : new int[]{100, 200, 300, 320, 321, 383}) {
      BigInteger p = BigInteger.ONE.shiftLeft(k);
      mags.add(p.subtract(BigInteger.ONE));
      mags.add(p);
      mags.add(p.add(BigInteger.ONE));
    }

    List<BigInteger> units = List.of(
        BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.TWO, BigInteger.TWO.negate(),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MIN_VALUE).negate(),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MAX_VALUE).negate());

    for (int i = 0; i < mags.size(); i++) {
      for (int j = 0; j < mags.size(); j++) {
        BigInteger m = mags.get(i);
        BigInteger n = mags.get(j);
        for (int sa : new int[]{1, -1}) {
          if (m.signum() == 0 && sa < 0) {
            continue;
          }
          BigInteger a = sa < 0 ? m.negate() : m;
          Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
          for (int sb : new int[]{1, -1}) {
            if (n.signum() == 0 && sb < 0) {
              continue;
            }
            BigInteger b = sb < 0 ? n.negate() : n;
            Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
            verifyPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo,
                "mag[" + i + "," + j + "]");
          }
        }
      }
    }

    for (BigInteger u : units) {
      Con cu = BigNatOps.packInteger(f, u, isInfo, ipInfo, inInfo);
      for (int i = 0; i < mags.size(); i++) {
        BigInteger m = mags.get(i);
        for (int sa : new int[]{1, -1}) {
          if (m.signum() == 0 && sa < 0) {
            continue;
          }
          BigInteger a = sa < 0 ? m.negate() : m;
          Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
          verifyPair(f, cu, ca, u, a, isInfo, ipInfo, inInfo, "unitN[" + i + "]");
          verifyPair(f, ca, cu, a, u, isInfo, ipInfo, inInfo, "unitD[" + i + "]");
        }
      }
    }

    verifyPair(f, BigNatOps.packInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo),
        BigNatOps.packInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo),
        BigInteger.ZERO, BigInteger.ZERO, isInfo, ipInfo, inInfo, "zeroZero");
    verifyPair(f, BigNatOps.packInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo),
        BigNatOps.packInteger(f, BigInteger.ONE, isInfo, ipInfo, inInfo),
        BigInteger.ZERO, BigInteger.ONE, isInfo, ipInfo, inInfo, "zeroOne");
    verifyPair(f, BigNatOps.packInteger(f, BigInteger.valueOf(Long.MIN_VALUE), isInfo, ipInfo, inInfo),
        BigNatOps.packInteger(f, BigInteger.valueOf(-1L), isInfo, ipInfo, inInfo),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-1L),
        isInfo, ipInfo, inInfo, "minByNegOne");
    verifyPair(f, BigNatOps.packInteger(f, BigInteger.valueOf(Long.MIN_VALUE), isInfo, ipInfo, inInfo),
        BigNatOps.packInteger(f, BigInteger.valueOf(Long.MIN_VALUE), isInfo, ipInfo, inInfo),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        isInfo, ipInfo, inInfo, "minByMin");

    Random rng = new Random(0x34A1D170L);
    for (int iter = 0; iter < 1200; iter++) {
      int bitsA = 1 + rng.nextInt(384);
      int bitsB = (iter % 3 == 0) ? bitsA : (1 + rng.nextInt(384));
      BigInteger a = new BigInteger(bitsA, rng);
      BigInteger b = new BigInteger(bitsB, rng);
      if (rng.nextBoolean()) {
        a = a.negate();
      }
      if (rng.nextBoolean()) {
        b = b.negate();
      }
      if (b.signum() == 0) {
        b = BigInteger.ONE;
      }
      Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
      Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
      verifyPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo, "rand[" + iter + "]");
    }

    System.out.println("Wave34ALDivModAndJsonSub2xCheck: " + passed + " checks passed");
  }
}
