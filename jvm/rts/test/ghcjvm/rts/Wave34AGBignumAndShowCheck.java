// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 34A bignum/show differential check: {@link BigNatOps} limb kernels and
 * the boxed {@code Integer} legs against a {@link BigInteger} oracle.
 *
 * <p>Covers {@code BigNat} add/sub/mul/sqr/quot/rem/quotRem/gcd plus
 * {@code Integer} add/sub/mul/sqr/quot/rem/div/mod/quotRem/divMod/gcd and
 * decimal {@code show}, over 1/2/3/8/32/128/512-limb shapes, boundary
 * magnitudes ({@code 0, 1, 2^64-1, 2^64, 2^128-1, 10^19-1, 10^19, 10^38},
 * {@code 2^k +/- 1}), Knuth-Division-D estimator stress vectors (minimal
 * normalized divisor top limb with all-ones dividends, plus top-limb-biased
 * pseudo-random pairs exercising qhat correction and the add-back leg), and
 * Lehmer-GCD-style vectors (co-prime pairs, pairs sharing a wide factor,
 * unequal-size pairs).
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed seeds).
 * Run: {@code java -cp <rts-classes>:<this-class-dir> ghcjvm.rts.Wave34AGBignumAndShowCheck}.
 * Prints one deterministic summary line; any mismatch throws.
 */
public final class Wave34AGBignumAndShowCheck {
  private Wave34AGBignumAndShowCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave34AGBignumAndShowCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("Wave34AGBignumAndShowCheck: not an Integer: " + o);
  }

  private static BigInteger decodeBigNat(Object o) {
    if (o instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("Wave34AGBignumAndShowCheck: not a BigNat: " + o);
  }

  private static void checkIntegerCanon(String name, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 63) {
      check(name + "-canon-is", c instanceof Con.W1 && c.info.tag == 1);
    } else if (want.signum() > 0) {
      check(name + "-canon-ip", c instanceof Con.R1 && c.info.tag == 2 && nonEmpty((Con.R1) c));
    } else {
      check(name + "-canon-in", c instanceof Con.R1 && c.info.tag == 3 && nonEmpty((Con.R1) c));
    }
    check(name, decodeInteger(got).equals(want));
  }

  private static boolean nonEmpty(Con.R1 c) {
    return c.r0 instanceof ByteArray ba && ba.length() > 0;
  }

  private static void checkBigNatVal(String name, Object got, BigInteger want) {
    check(name, decodeBigNat(got).equals(want));
  }

  // ---------------------------------------------------------- value universe

  /** Deterministic 64-bit xorshift; fixed seed, no platform dependence. */
  private static final class XorShift {
    private long s;
    XorShift(long seed) {
      s = seed != 0L ? seed : 0x9E3779B97F4A7C15L;
    }
    long next() {
      long x = s;
      x ^= x << 13;
      x ^= x >>> 7;
      x ^= x << 17;
      s = x;
      return x;
    }
  }

  /** Exactly-n-limb positive magnitude (top limb nonzero, high bit set). */
  private static BigInteger sizedMag(int limbs, XorShift rng) {
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      long w = rng.next();
      if (i == limbs - 1) {
        w |= Long.MIN_VALUE;
        if (w == 0L) {
          w = Long.MIN_VALUE;
        }
        if (limbs > 1 && w == Long.MIN_VALUE) {
          w |= 1L;
        }
      }
      v = v.add(BigInteger.valueOf(w >= 0 ? w : w & Long.MAX_VALUE)
          .add(w < 0 ? BigInteger.ONE.shiftLeft(63) : BigInteger.ZERO)
          .shiftLeft(64 * i));
    }
    return v;
  }

  private static List<BigInteger> boundaryMags() {
    List<BigInteger> out = new ArrayList<>();
    out.add(BigInteger.ZERO);
    out.add(BigInteger.ONE);
    out.add(BigInteger.TWO.pow(64).subtract(BigInteger.ONE));
    out.add(BigInteger.TWO.pow(64));
    out.add(BigInteger.TWO.pow(128).subtract(BigInteger.ONE));
    BigInteger p19 = BigInteger.TEN.pow(19);
    out.add(p19.subtract(BigInteger.ONE));
    out.add(p19);
    out.add(BigInteger.TEN.pow(38));
    int[] ks = {1, 2, 63, 64, 65, 127, 128, 129, 191, 192, 255, 256, 511, 512,
        1023, 1024, 2047, 2048, 4095, 4096};
    for (int k : ks) {
      BigInteger p2k = BigInteger.TWO.pow(k);
      out.add(p2k.subtract(BigInteger.ONE));
      out.add(p2k);
      out.add(p2k.add(BigInteger.ONE));
    }
    // dedupe, preserve order
    List<BigInteger> uniq = new ArrayList<>();
    for (BigInteger v : out) {
      if (!uniq.contains(v)) {
        uniq.add(v);
      }
    }
    return uniq;
  }

  private static List<BigInteger> sizedMags() {
    List<BigInteger> out = new ArrayList<>();
    XorShift rng = new XorShift(0x34A6B16E5EEDL);
    int[] limbs = {1, 2, 3, 8, 32, 128, 512};
    for (int n : limbs) {
      out.add(sizedMag(n, rng));
      out.add(sizedMag(n, rng));
    }
    return out;
  }

  // ------------------------------------------------------- BigNat operators

  private static void bigNatAddSubMul(String tag, BigInteger a, BigInteger b) {
    ByteArray ba = BigNatOps.fromBigInteger(a);
    ByteArray bb = BigNatOps.fromBigInteger(b);
    Fiber f = fiber();
    check(tag + "-add-handled", BigNatOps.bigNatAdd(f, ba, bb));
    checkBigNatVal(tag + "-add", f.r[0], a.add(b));
    if (a.compareTo(b) >= 0) {
      f = fiber();
      check(tag + "-sub-handled", BigNatOps.bigNatSub(f, ba, bb));
      checkBigNatVal(tag + "-sub", f.r[0], a.subtract(b));
    } else {
      f = fiber();
      check(tag + "-sub-refused", !BigNatOps.bigNatSub(f, ba, bb));
    }
    f = fiber();
    check(tag + "-mul-handled", BigNatOps.bigNatMul(f, ba, bb));
    checkBigNatVal(tag + "-mul", f.r[0], a.multiply(b));
  }

  private static void bigNatSqr(String tag, BigInteger a) {
    Fiber f = fiber();
    check(tag + "-sqr-handled", BigNatOps.bigNatSqr(f, BigNatOps.fromBigInteger(a)));
    checkBigNatVal(tag + "-sqr", f.r[0], a.multiply(a));
  }

  private static void bigNatDiv(String tag, BigInteger a, BigInteger b) {
    ByteArray ba = BigNatOps.fromBigInteger(a);
    ByteArray bb = BigNatOps.fromBigInteger(b);
    if (b.signum() == 0) {
      Fiber f = fiber();
      check(tag + "-quot-refused", !BigNatOps.bigNatQuot(f, ba, bb));
      f = fiber();
      check(tag + "-rem-refused", !BigNatOps.bigNatRem(f, ba, bb));
      f = fiber();
      check(tag + "-quotrem-refused", !BigNatOps.bigNatQuotRem(f, ba, bb));
      return;
    }
    BigInteger[] qr = a.divideAndRemainder(b);
    Fiber f = fiber();
    check(tag + "-quot-handled", BigNatOps.bigNatQuot(f, ba, bb));
    checkBigNatVal(tag + "-quot", f.r[0], qr[0]);
    f = fiber();
    check(tag + "-rem-handled", BigNatOps.bigNatRem(f, ba, bb));
    checkBigNatVal(tag + "-rem", f.r[0], qr[1]);
    f = fiber();
    check(tag + "-quotrem-handled", BigNatOps.bigNatQuotRem(f, ba, bb));
    checkBigNatVal(tag + "-quotrem-q", f.r[0], qr[0]);
    checkBigNatVal(tag + "-quotrem-r", f.r[1], qr[1]);
  }

  private static void bigNatGcd(String tag, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check(tag + "-gcd-handled",
        BigNatOps.bigNatGcd(f, BigNatOps.fromBigInteger(a), BigNatOps.fromBigInteger(b)));
    checkBigNatVal(tag + "-gcd", f.r[0], a.gcd(b));
  }

  private static void bigNatSweep(List<BigInteger> mags) {
    for (int i = 0; i < mags.size(); i++) {
      bigNatSqr("bn-sqr-" + i, mags.get(i));
      bigNatGcd("bn-gcd-self-" + i, mags.get(i), mags.get(i));
      bigNatGcd("bn-gcd-zero-" + i, mags.get(i), BigInteger.ZERO);
    }
    // Pairwise over a strided subset (full cross product is quadratic in the
    // 512-limb heavies); stride keeps every size class represented.
    for (int i = 0; i < mags.size(); i += 3) {
      for (int j = 0; j < mags.size(); j += 4) {
        String tag = "bn-" + i + "-" + j;
        bigNatAddSubMul(tag, mags.get(i), mags.get(j));
        bigNatDiv(tag, mags.get(i), mags.get(j));
        bigNatGcd(tag, mags.get(i), mags.get(j));
      }
    }
  }

  /** Knuth Algorithm D estimator stress: minimal normalized divisor top limb
   * ({@code 2^63}) against all-ones dividends, plus top-limb-biased randoms.
   * These maximize qhat overestimation, exercising the correction and
   * add-back legs; the oracle ({@link BigInteger}, Burnikel-Ziegler) is an
   * independent division algorithm. */
  private static void knuthDVectors() {
    int[] numLimbs = {2, 3, 4, 8, 9, 33, 65, 129};
    int[] denLimbs = {1, 2, 3, 8, 32, 64, 128};
    for (int nn : numLimbs) {
      BigInteger ones = BigInteger.TWO.pow(64 * nn).subtract(BigInteger.ONE);
      for (int dn : denLimbs) {
        if (dn > nn) {
          continue;
        }
        // Minimal normalized top limb, low limbs all-ones.
        BigInteger den = BigInteger.ONE.shiftLeft(64 * dn - 1)
            .add(BigInteger.TWO.pow(64 * (dn - 1)).subtract(BigInteger.ONE));
        bigNatDiv("knuth-minnorm-" + nn + "-" + dn, ones, den);
        // Denominator just above a power of two (qhat near b-1).
        BigInteger den2 = BigInteger.ONE.shiftLeft(64 * (dn - 1)).add(BigInteger.ONE);
        bigNatDiv("knuth-pow2p1-" + nn + "-" + dn, ones, den2);
      }
    }
    // Top-limb-biased pseudo-random division pairs at crossover sizes.
    XorShift rng = new XorShift(0xD171510L);
    int[] sizes = {2, 3, 8, 32, 33, 64, 128, 256, 512};
    for (int n : sizes) {
      for (int round = 0; round < 4; round++) {
        BigInteger num = sizedMag(n, rng);
        int dn = 1 + (int) (rng.next() & 0x7FFF_FFFFL) % n;
        BigInteger den = sizedMag(dn, rng);
        bigNatDiv("knuth-rand-" + n + "-" + dn + "-" + round, num, den);
      }
    }
    // Integer-level Knuth pairs with signs (truncating + flooring legs).
    BigInteger big = BigInteger.TWO.pow(2048).subtract(BigInteger.ONE);
    BigInteger den = BigInteger.ONE.shiftLeft(1023).add(BigInteger.valueOf(3));
    BigInteger[] signs = {BigInteger.ONE, BigInteger.ONE.negate()};
    for (BigInteger s1 : signs) {
      for (BigInteger s2 : signs) {
        integerDivPair("knuth-int-" + s1.signum() + "-" + s2.signum(),
            big.multiply(s1), den.multiply(s2));
      }
    }
  }

  /** Lehmer-GCD-style vectors: co-prime pairs, pairs sharing a wide factor,
   * and unequal-size pairs, at 1..512-limb shapes. */
  private static void lehmerGcdVectors() {
    // Co-prime: Fermat-like neighbors and distinct large primes-ish.
    BigInteger f7 = BigInteger.TWO.pow(256).add(BigInteger.valueOf(297));
    BigInteger f8 = BigInteger.TWO.pow(512).add(BigInteger.valueOf(1217));
    bigNatGcd("lehmer-coprime-1", f7, f8);
    bigNatGcd("lehmer-coprime-2",
        BigInteger.TWO.pow(1024).subtract(BigInteger.ONE),
        BigInteger.TWO.pow(1023).add(BigInteger.ONE));
    // Shared wide factor p: gcd(p*x, p*y) = p*gcd(x, y).
    XorShift rng = new XorShift(0x6CD5EEDL);
    BigInteger p = sizedMag(64, rng);
    BigInteger x = sizedMag(32, rng);
    BigInteger y = sizedMag(48, rng);
    bigNatGcd("lehmer-shared-1", p.multiply(x), p.multiply(y));
    bigNatGcd("lehmer-shared-2", p.multiply(x).add(p), p.multiply(y).subtract(p));
    // Unequal sizes: 512 limbs vs 1 limb, and neighbours.
    BigInteger huge = sizedMag(512, new XorShift(0xB16B00B5L));
    long[] smalls = {1L, 2L, 3L, 7L, 42L, -1L & Long.MAX_VALUE};
    for (int i = 0; i < smalls.length; i++) {
      BigInteger s = BigInteger.valueOf(smalls[i]);
      bigNatGcd("lehmer-unequal-" + i, huge, s);
      bigNatGcd("lehmer-unequal-rev-" + i, s, huge);
    }
    // Powers: gcd(2^a, 2^b +/- 1) shapes.
    int[] exps = {64, 128, 512, 1024, 4096};
    for (int ea : exps) {
      for (int eb : exps) {
        bigNatGcd("lehmer-pow-" + ea + "-" + eb,
            BigInteger.TWO.pow(ea), BigInteger.TWO.pow(eb).subtract(BigInteger.ONE));
      }
    }
    // Same vectors at the Integer level (signed, incl. gcd(0,0) = 0).
    integerGcd("lehmer-int-coprime", f7, f8.negate());
    integerGcd("lehmer-int-shared", p.multiply(x).negate(), p.multiply(y));
    integerGcd("lehmer-int-unequal", huge, BigInteger.valueOf(42));
    integerGcd("lehmer-int-zerozero", BigInteger.ZERO, BigInteger.ZERO);
    integerGcd("lehmer-int-zero", BigInteger.ZERO, f7.negate());
  }

  // ------------------------------------------------------- Integer operators

  private static void integerAddSubMul(String tag, BigInteger a, BigInteger b) {
    Object ca = conInteger(a);
    Object cb = conInteger(b);
    Fiber f = fiber();
    check(tag + "-add-handled", BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-add", f.r[0], a.add(b));
    f = fiber();
    check(tag + "-sub-handled", BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-sub", f.r[0], a.subtract(b));
    f = fiber();
    check(tag + "-mul-handled", BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-mul", f.r[0], a.multiply(b));
  }

  private static void integerSqr(String tag, BigInteger a) {
    Fiber f = fiber();
    check(tag + "-sqr-handled", BigNatOps.integerSqr(f, conInteger(a), INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-sqr", f.r[0], a.multiply(a));
  }

  private static BigInteger[] divModFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(b);
    }
    return qr;
  }

  private static void integerDivPair(String tag, BigInteger a, BigInteger b) {
    Object ca = conInteger(a);
    Object cb = conInteger(b);
    if (b.signum() == 0) {
      for (String op : new String[] {"quot", "rem", "div", "mod", "quotrem", "divmod"}) {
        Fiber f = fiber();
        boolean handled = switch (op) {
          case "quot" -> BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
          case "rem" -> BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
          case "div" -> BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
          case "mod" -> BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
          case "quotrem" -> BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
          default -> BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
        };
        check(tag + "-" + op + "-refused", !handled);
      }
      return;
    }
    BigInteger[] tr = a.divideAndRemainder(b);
    BigInteger[] fl = divModFloor(a, b);
    Fiber f = fiber();
    check(tag + "-quot-handled", BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-quot", f.r[0], tr[0]);
    f = fiber();
    check(tag + "-rem-handled", BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-rem", f.r[0], tr[1]);
    f = fiber();
    check(tag + "-div-handled", BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-div", f.r[0], fl[0]);
    f = fiber();
    check(tag + "-mod-handled", BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-mod", f.r[0], fl[1]);
    f = fiber();
    check(tag + "-quotrem-handled",
        BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-quotrem-q", f.r[0], tr[0]);
    checkIntegerCanon(tag + "-quotrem-r", f.r[1], tr[1]);
    f = fiber();
    check(tag + "-divmod-handled",
        BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-divmod-q", f.r[0], fl[0]);
    checkIntegerCanon(tag + "-divmod-r", f.r[1], fl[1]);
  }

  private static void integerGcd(String tag, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check(tag + "-gcd-handled",
        BigNatOps.integerGcd(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    checkIntegerCanon(tag + "-gcd", f.r[0], a.gcd(b));
  }

  private static void integerSweep(List<BigInteger> mags) {
    List<BigInteger> vals = new ArrayList<>(mags);
    vals.add(BigInteger.ONE.negate());
    vals.add(BigInteger.valueOf(-42L));
    vals.add(BigInteger.valueOf(Long.MIN_VALUE));
    vals.add(BigInteger.valueOf(Long.MAX_VALUE));
    for (int i = 0; i < vals.size(); i++) {
      integerSqr("int-sqr-" + i, vals.get(i));
      integerGcd("int-gcd-self-" + i, vals.get(i), vals.get(i));
    }
    for (int i = 0; i < vals.size(); i += 2) {
      for (int j = 0; j < vals.size(); j += 3) {
        String tag = "int-" + i + "-" + j;
        BigInteger a = vals.get(i);
        BigInteger b = vals.get(j);
        integerAddSubMul(tag, a, b);
        integerDivPair(tag, a, b);
        integerGcd(tag, a, b);
        integerDivPair(tag + "-neg", a.negate(), b);
      }
    }
  }

  // ------------------------------------------------------------------- show

  private static void showVal(String tag, BigInteger v) {
    String want = v.toString();
    byte[] got = BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE);
    check(tag + "-show-nonnull", got != null);
    check(tag + "-show", new String(got, java.nio.charset.StandardCharsets.US_ASCII).equals(want));
    check(tag + "-showlen", BigNatOps.integerShowLength(conInteger(v)) == want.length());
  }

  private static void showSweep(List<BigInteger> mags) {
    for (int i = 0; i < mags.size(); i++) {
      showVal("show-pos-" + i, mags.get(i));
      if (mags.get(i).signum() != 0) {
        showVal("show-neg-" + i, mags.get(i).negate());
      }
    }
    // Default-cap path agrees on values under the cap.
    BigInteger small = BigInteger.TWO.pow(2048).add(BigInteger.valueOf(7));
    byte[] capped = BigNatOps.integerToStringBytes(conInteger(small));
    check("show-default-cap", capped != null
        && new String(capped, java.nio.charset.StandardCharsets.US_ASCII).equals(small.toString()));
    // 512-limb show renders fully through the explicit-cap overload.
    BigInteger wide = BigInteger.TWO.pow(512 * 64 - 1).add(BigInteger.valueOf(12345));
    showVal("show-wide-pos", wide);
    showVal("show-wide-neg", wide.negate());
  }

  public static void main(String[] args) {
    List<BigInteger> mags = new ArrayList<>(boundaryMags());
    mags.addAll(sizedMags());
    bigNatSweep(mags);
    knuthDVectors();
    lehmerGcdVectors();
    integerSweep(mags);
    showSweep(mags);

    System.out.println("Wave34AGBignumAndShowCheck: " + checks + " checks passed");
  }
}
