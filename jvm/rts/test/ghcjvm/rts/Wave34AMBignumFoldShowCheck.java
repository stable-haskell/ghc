// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Wave 34AM check: exhaustive {@code integerMod}/{@code integerRem} fast-lane
 * verification for the {@code bignum-arith-show:arith} kernel shapes, plus
 * {@code integerMulDirect}/{@code integerAddDirect} small-limb coverage and
 * {@code decimalBytes}/{@code integerShow} decimal rendering across 1..200
 * limbs, all differential against {@link BigInteger}.
 *
 * <p>Covers both the eager {@link BigNatOps} entry points and the
 * {@code $jvmDirect} register helpers. The arith core is {@code IP} 1..63
 * limbs {@code mod} {@code IP} 64 limbs ({@code 2^4032 - 159}) and
 * {@code IP} 65 limbs ({@code 2^4096 - 159}, the real
 * {@code arithKernel} modulus), ragged zero-padded {@link ByteArray}
 * backings (the raw-length fast lane must refuse them while the value stays
 * exact), negative dividends/divisors (floor vs truncation laws), the
 * equal-limb boundary ({@code M-1}, {@code M}, {@code M+1}), and zero
 * divisors (refusal). Canonical small-vs-wide hits must return the dividend
 * {@code Con} itself (reference identity, zero allocation, zero limb copy).
 * Every {@code show} expectation is checked against
 * {@link BigInteger#toString}, including the {@code sentinel-t22671}
 * {@code 2^1048576} shape (exactly 315653 digits).
 *
 * <p>Run: {@code java -cp <rts> ghcjvm.rts.Wave34AMBignumFoldShowCheck}.
 * Prints one deterministic summary line; any failure throws.
 */
public final class Wave34AMBignumFoldShowCheck {
  private Wave34AMBignumFoldShowCheck() {}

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

  private static BigInteger refMod(BigInteger a, BigInteger b) {
    BigInteger r = a.remainder(b);
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      r = r.add(b);
    }
    return r;
  }

  private static void verifyModCase(Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag, boolean expectIdentity) {
    BigInteger expTrunc = a.remainder(b);
    BigInteger expFloor = refMod(a, b);
    boolean okM = BigNatOps.integerMod(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":mod", okM
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expFloor)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + f.r[0]);
    boolean okR = BigNatOps.integerRem(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":rem", okR
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expTrunc)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + f.r[0]);
    Con dM = BigNatOps.integerModDirect(f, ca, cb);
    check(tag + ":modDirect", dM != null
        && decode(dM, isInfo, ipInfo, inInfo).equals(expFloor)
        && isCanonicalShape(dM, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + dM);
    Con dR = BigNatOps.integerRemDirect(f, ca, cb);
    check(tag + ":remDirect", dR != null
        && decode(dR, isInfo, ipInfo, inInfo).equals(expTrunc)
        && isCanonicalShape(dR, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + dR);
    if (expectIdentity) {
      check(tag + ":modIdentity", dM == ca, "fast lane must return the dividend Con");
    }
  }

  private static void verifyZeroDivisor(Fiber f, Con ca, Con cb, BigInteger a,
      Info isInfo, Info ipInfo, Info inInfo, String tag) {
    check(tag + ":modZero", !BigNatOps.integerMod(f, ca, cb, isInfo, ipInfo, inInfo),
        "expected refusal a=" + a);
    check(tag + ":remZero", !BigNatOps.integerRem(f, ca, cb, isInfo, ipInfo, inInfo),
        "expected refusal a=" + a);
    check(tag + ":modDirectZero", BigNatOps.integerModDirect(f, ca, cb) == null,
        "expected null a=" + a);
    check(tag + ":remDirectZero", BigNatOps.integerRemDirect(f, ca, cb) == null,
        "expected null a=" + a);
  }

  private static void verifyAddMul(Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag) {
    BigInteger expAdd = a.add(b);
    BigInteger expMul = a.multiply(b);
    boolean okAdd = BigNatOps.integerAdd(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":add", okAdd
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expAdd)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);
    boolean okMul = BigNatOps.integerMul(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":mul", okMul
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(expMul)
        && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + f.r[0]);
    Con dAdd = BigNatOps.integerAddDirect(f, ca, cb);
    check(tag + ":addDirect", dAdd != null
        && decode(dAdd, isInfo, ipInfo, inInfo).equals(expAdd)
        && isCanonicalShape(dAdd, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);
    Con dMul = BigNatOps.integerMulDirect(f, ca, cb);
    check(tag + ":mulDirect", dMul != null
        && decode(dMul, isInfo, ipInfo, inInfo).equals(expMul)
        && isCanonicalShape(dMul, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b + " got=" + dMul);
  }

  private static void verifyShow(Con cn, BigInteger v, String tag) {
    String exp = v.toString();
    byte[] bytes = BigNatOps.integerToStringBytes(cn);
    check(tag + ":showBytes", bytes != null
        && new String(bytes, java.nio.charset.StandardCharsets.ISO_8859_1).equals(exp),
        "v=" + v);
    check(tag + ":showLength", BigNatOps.integerShowLength(cn) == (long) exp.length(),
        "v=" + v + " len=" + exp.length());
  }

  public static void main(String[] args) {
    Info isInfo = Info.constructor("IS", 1, new byte[]{Abi.REP_WORD});
    Info ipInfo = Info.constructor("IP", 2, new byte[]{Abi.REP_REF});
    Info inInfo = Info.constructor("IN", 3, new byte[]{Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);

    BigInteger m64 = BigInteger.ONE.shiftLeft(4032).subtract(BigInteger.valueOf(159));
    BigInteger m65 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    List<BigInteger> moduli = List.of(m64, m65);
    List<String> modNames = List.of("m64", "m65");
    for (int mi = 0; mi < moduli.size(); mi++) {
      BigInteger m = moduli.get(mi);
      check("moduli:bits" + modNames.get(mi), m.bitLength() == (mi == 0 ? 4032 : 4096)
          && m.signum() > 0, "m=" + m);
    }

    // IP 1..63 limbs mod IP 64/65 limbs: every canonical small-vs-wide hit
    // must answer the dividend Con itself.
    for (int k = 1; k <= 63; k++) {
      List<BigInteger> dividends = new ArrayList<>();
      dividends.add(BigInteger.ONE.shiftLeft(64 * k - 1));
      dividends.add(BigInteger.ONE.shiftLeft(64 * k).subtract(BigInteger.ONE));
      dividends.add(BigInteger.ONE.shiftLeft(64 * k - 1)
          .add(BigInteger.valueOf(0x9E3779B97F4A7C15L).add(BigInteger.valueOf(k))));
      dividends.add(BigInteger.valueOf(k));
      for (int vi = 0; vi < dividends.size(); vi++) {
        BigInteger a = dividends.get(vi);
        Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
        check("arith:k" + k + "v" + vi + ":canonical",
            isCanonicalShape(ca, isInfo, ipInfo, inInfo), "a=" + a);
        for (int mi = 0; mi < moduli.size(); mi++) {
          BigInteger m = moduli.get(mi);
          Con cm = BigNatOps.packInteger(f, m, isInfo, ipInfo, inInfo);
          verifyModCase(f, ca, cm, a, m, isInfo, ipInfo, inInfo,
              "arith:k" + k + "v" + vi + modNames.get(mi), a.compareTo(m) < 0);
        }
      }
    }

    // Equal-limb boundary around the real kernel modulus.
    Con cM = BigNatOps.packInteger(f, m65, isInfo, ipInfo, inInfo);
    BigInteger[] bounds = new BigInteger[]{
        m65.subtract(BigInteger.ONE), m65, m65.add(BigInteger.ONE),
        m65.multiply(BigInteger.TWO).subtract(BigInteger.ONE),
        m65.multiply(BigInteger.TWO), m65.multiply(BigInteger.TWO).add(BigInteger.ONE)};
    for (int i = 0; i < bounds.length; i++) {
      BigInteger a = bounds[i];
      Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
      verifyModCase(f, ca, cM, a, m65, isInfo, ipInfo, inInfo, "arith:bound" + i,
          a.compareTo(m65) < 0);
    }

    // Negative dividends and divisors (floor vs truncation).
    BigInteger[] negAs = new BigInteger[]{
        BigInteger.ONE.negate(), BigInteger.valueOf(-159),
        m65.negate(), m65.negate().subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(200).negate().add(BigInteger.ONE)};
    BigInteger[] negBs = new BigInteger[]{m65, m65.negate(), BigInteger.valueOf(-159)};
    for (int i = 0; i < negAs.length; i++) {
      for (int j = 0; j < negBs.length; j++) {
        BigInteger a = negAs[i];
        BigInteger b = negBs[j];
        Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
        Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
        verifyModCase(f, ca, cb, a, b, isInfo, ipInfo, inInfo, "arith:neg" + i + "x" + j,
            false);
      }
    }

    // Ragged zero-padded backings: the O(1) lane must refuse (no unsound
    // identity), while the value stays exact through the slow path.
    long[] raggedLimbs = new long[]{5L, 0L, 0L};
    ByteArray raggedBa = ByteArray.wrapWords(raggedLimbs, 24);
    Con raggedCa = new Con.R1(ipInfo, raggedBa);
    boolean fastLane = BigNatOps.isSmallVsWide(raggedCa, cM);
    check("arith:raggedRefusesFastLane", !fastLane, "zero-padded dividend must not shortcut");
    verifyModCase(f, raggedCa, cM, BigInteger.valueOf(5), m65, isInfo, ipInfo, inInfo,
        "arith:raggedValue", false);
    ByteArray raggedBa2 = ByteArray.wrapWords(new long[]{1L, 2L, 0L, 0L}, 32);
    Con raggedCa2 = new Con.R1(ipInfo, raggedBa2);
    BigInteger v2 = BigInteger.valueOf(2).shiftLeft(64).add(BigInteger.ONE);
    check("arith:ragged2RefusesFastLane",
        !BigNatOps.isSmallVsWide(raggedCa2, cM), "zero-padded dividend must not shortcut");
    verifyModCase(f, raggedCa2, cM, v2, m65, isInfo, ipInfo, inInfo, "arith:ragged2Value",
        false);

    // Zero divisors refuse on every entry point.
    Con cZero = BigNatOps.packInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo);
    Con cSmall = BigNatOps.packInteger(f, BigInteger.valueOf(123456789), isInfo, ipInfo,
        inInfo);
    verifyZeroDivisor(f, cSmall, cZero, BigInteger.valueOf(123456789), isInfo, ipInfo, inInfo,
        "arith:zeroDiv");
    verifyZeroDivisor(f, cZero, cZero, BigInteger.ZERO, isInfo, ipInfo, inInfo,
        "arith:zeroZero");

    // integerMulDirect / integerAddDirect on 1..4-limb IS/IP operands.
    List<BigInteger> smalls = new ArrayList<>();
    smalls.add(BigInteger.ZERO);
    smalls.add(BigInteger.ONE);
    smalls.add(BigInteger.valueOf(Long.MAX_VALUE));
    smalls.add(BigInteger.valueOf(Long.MIN_VALUE));
    smalls.add(BigInteger.ONE.shiftLeft(63));
    smalls.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    smalls.add(BigInteger.ONE.shiftLeft(64));
    smalls.add(BigInteger.ONE.shiftLeft(127));
    smalls.add(BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE));
    smalls.add(BigInteger.ONE.shiftLeft(128));
    smalls.add(BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(0x9E3779B9L)));
    smalls.add(BigInteger.ONE.shiftLeft(255));
    smalls.add(BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE));
    Random rng = new Random(0x34A44DL);
    for (int i = 0; i < 24; i++) {
      int bits = 1 + rng.nextInt(256);
      BigInteger v = new BigInteger(bits, rng);
      smalls.add(rng.nextBoolean() ? v : v.negate());
    }
    for (int i = 0; i < smalls.size(); i++) {
      for (int j = 0; j < smalls.size(); j++) {
        BigInteger a = smalls.get(i);
        BigInteger b = smalls.get(j);
        Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
        Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
        verifyAddMul(f, ca, cb, a, b, isInfo, ipInfo, inInfo, "arith:pair" + i + "x" + j);
      }
    }

    // decimalBytes / integerShow across 1..200 limbs against BigInteger.
    for (int k = 1; k <= 200; k++) {
      BigInteger v = BigInteger.ONE.shiftLeft(64 * k - 1)
          .add(BigInteger.valueOf(1234567L * k + 89));
      Con cv = BigNatOps.packInteger(f, v, isInfo, ipInfo, inInfo);
      check("show:k" + k + ":limbs", isCanonicalShape(cv, isInfo, ipInfo, inInfo),
          "v=" + v);
      verifyShow(cv, v, "show:k" + k);
    }
    verifyShow(BigNatOps.packInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo),
        BigInteger.ZERO, "show:zero");
    verifyShow(BigNatOps.packInteger(f, BigInteger.ONE, isInfo, ipInfo, inInfo),
        BigInteger.ONE, "show:one");
    verifyShow(BigNatOps.packInteger(f, BigInteger.valueOf(Long.MIN_VALUE), isInfo, ipInfo,
        inInfo), BigInteger.valueOf(Long.MIN_VALUE), "show:min");
    verifyShow(BigNatOps.packInteger(f, BigInteger.valueOf(Long.MAX_VALUE), isInfo, ipInfo,
        inInfo), BigInteger.valueOf(Long.MAX_VALUE), "show:max");
    BigInteger neg200 = BigInteger.ONE.shiftLeft(64 * 200 - 1).negate()
        .subtract(BigInteger.valueOf(42));
    verifyShow(BigNatOps.packInteger(f, neg200, isInfo, ipInfo, inInfo), neg200,
        "show:neg200");

    // sentinel-t22671: length (show (2^(2^20))) is exactly 315653 digits.
    BigInteger sentinel = BigInteger.ONE.shiftLeft(1 << 20);
    Con cSentinel = BigNatOps.packInteger(f, sentinel, isInfo, ipInfo, inInfo);
    check("show:sentinelLength", BigNatOps.integerShowLength(cSentinel) == 315653L,
        "len=" + BigNatOps.integerShowLength(cSentinel));
    byte[] sentinelBytes = BigNatOps.integerToStringBytes(cSentinel, Integer.MAX_VALUE);
    check("show:sentinelBytes", sentinelBytes != null && sentinelBytes.length == 315653
        && new String(sentinelBytes, java.nio.charset.StandardCharsets.ISO_8859_1)
            .equals(sentinel.toString()),
        "len=" + (sentinelBytes == null ? -1 : sentinelBytes.length));

    System.out.println("Wave34AMBignumFoldShowCheck: " + passed + " checks passed");
  }
}
