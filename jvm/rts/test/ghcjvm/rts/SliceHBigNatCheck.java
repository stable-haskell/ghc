// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;

/**
 * Slice H check triad for the {@link BigNatOps} limb-arithmetic and decimal
 * {@code show} fast paths plus the {@link IntegerFastOps} single-decode
 * divisor legs.
 *
 * <p>Slice H makes strictly general-purpose improvements (INV-QUAL-006):
 * the decimal scratch window covers the whole serial base-{@code 10^19}
 * engine (no per-call work-copy allocation on any shape it serves), the
 * divide-and-conquer splits read the input array directly instead of an
 * opening clone (the engines never mutate their inputs), wide fixed blocks
 * reuse already-16-limb halves in place, and the {@code 2^64} divisor legs
 * decode each backing once. Every threshold exercised here is a general
 * limb-count window (Karatsuba/Toom-3/crossover/scratch caps), never a
 * workload shape.
 *
 * <p>Every expectation is checked against a direct {@link BigInteger} oracle
 * (used only inside this test): zero divergence between the fast legs and
 * the oracle at every size. Three sections:
 *
 * <ul>
 *   <li>{@code +} positive: valid general, boundary, and sized
 *   {@code 0/1/2/4..200}-limb inputs across {@code mul}/{@code sqr}/
 *   {@code add}/{@code sub}/{@code quot}/{@code rem}/{@code div}/
 *   {@code mod}/{@code quotRem}/{@code divMod}/{@code gcd} (all
 *   {@code Integer} sign combinations) plus decimal {@code show} at every
 *   decimal-engine boundary.
 *   <li>{@code -} negative: corrupt/out-of-range/ill-typed inputs fail
 *   closed deterministically (zero divisors, non-canonical backings,
 *   oversized show, malformed {@code IntegerFastOps} inputs) with zero
 *   throws past the documented contract, zero hangs, and zero silent
 *   miscompilation.
 *   <li>regression: the exact boundary shapes the Slice H legs could
 *   misrender or misroute (old scratch-cap edge, divide-and-conquer
 *   entry, in-place half reuse, single-decode divisor legs, crossover
 *   pairs, power-of-two carry/borrow boundaries) plus the input-array
 *   immutability contract the removed clone relied on.
 * </ul>
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed seed).
 * Run: {@code java -cp <rts-classes>:<this-class-dir> ghcjvm.rts.SliceHBigNatCheck}.
 * Prints one deterministic summary line; any mismatch throws.
 */
public final class SliceHBigNatCheck {
  private SliceHBigNatCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("SliceHBigNatCheck: " + name);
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
    throw new AssertionError("SliceHBigNatCheck: not an Integer: " + o);
  }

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

  /** Exactly-n-limb positive magnitude (top byte MSB set, top limb nonzero). */
  private static BigInteger sizedMag(int limbs, XorShift rng) {
    if (limbs <= 0) {
      return BigInteger.ZERO;
    }
    byte[] be = new byte[limbs * 8];
    for (int i = 0; i < be.length; i++) {
      be[i] = (byte) rng.next();
    }
    be[0] = (byte) (be[0] | 0x80);
    BigInteger v = new BigInteger(1, be);
    int have = (v.bitLength() + 63) / 64;
    if (have < limbs) {
      v = v.add(BigInteger.ONE.shiftLeft((limbs - 1) * 64));
    }
    return v;
  }

  private static String showAscii(byte[] bytes) {
    return new String(bytes, StandardCharsets.ISO_8859_1);
  }

  // ------------------------------------------------------------- regression

  /** Slice H scratch-cap edge: 72/73 limbs plus the serial window up to 128. */
  private static void regressionScratchCapEdge() {
    XorShift rng = new XorShift(0x5CA1AB1E5CA1AB1EL);
    int[] sizes = {71, 72, 73, 74, 100, 127, 128, 129};
    for (int t = 0; t < sizes.length; t++) {
      BigInteger v = sizedMag(sizes[t], rng);
      String want = v.toString();
      long[] limbs = BigNatOps.bigIntegerToLimbs(v);
      check("regression-cap-string-" + t,
          BigNatOps.decimalStringFromMag(limbs).equals(want));
      check("regression-cap-bytes-" + t,
          showAscii(BigNatOps.decimalBytesFromMag(limbs)).equals(want));
      Object con = conInteger(v);
      byte[] boxed = BigNatOps.integerToStringBytes(con, Integer.MAX_VALUE);
      check("regression-cap-boxed-" + t, boxed != null && showAscii(boxed).equals(want));
    }
  }

  /**
   * Slice H input-immutability contract: divide-and-conquer show reads the
   * caller array directly (the opening clone is gone), so the input must
   * come back bit-identical on wide shapes.
   */
  private static void regressionInputImmutable() {
    XorShift rng = new XorShift(0x17AB1E00000001L);
    int[] sizes = {128, 129, 200, 256};
    for (int t = 0; t < sizes.length; t++) {
      BigInteger v = sizedMag(sizes[t], rng);
      long[] limbs = BigNatOps.bigIntegerToLimbs(v);
      long[] before = limbs.clone();
      String got = showAscii(BigNatOps.decimalBytesFromMag(limbs));
      check("regression-immutable-v-" + t, got.equals(v.toString()));
      check("regression-immutable-in-" + t, java.util.Arrays.equals(limbs, before));
    }
  }

  /** Limb-multiply crossover pairs (schoolbook/Karatsuba/Toom-3/intrinsified). */
  private static void regressionMulCrossovers() {
    XorShift rng = new XorShift(0xC20550E5C20550E5L);
    int[][] pairs = {
        {31, 31}, {31, 32}, {32, 32}, {32, 33}, {33, 33},
        {63, 63}, {63, 64}, {64, 64}, {64, 65}, {100, 100}, {16, 100},
    };
    for (int t = 0; t < pairs.length; t++) {
      BigInteger a = sizedMag(pairs[t][0], rng);
      BigInteger b = sizedMag(pairs[t][1], rng);
      long[] la = BigNatOps.bigIntegerToLimbs(a);
      long[] lb = BigNatOps.bigIntegerToLimbs(b);
      check("regression-mul-" + t,
          new BigInteger(1, toBeBytes(BigNatOps.mulLimbs(la, la.length, lb, lb.length)))
              .equals(a.multiply(b)));
      Fiber f = fiber();
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      check("regression-intmul-" + t,
          BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("regression-intmul-v-" + t, decodeInteger(f.r[0]).equals(a.multiply(b)));
      check("regression-intsqr-" + t,
          BigNatOps.integerSqr(f, ca, INFO_IS, INFO_IP, INFO_IN));
      check("regression-intsqr-v-" + t, decodeInteger(f.r[0]).equals(a.multiply(a)));
    }
  }

  private static byte[] toBeBytes(long[] limbs) {
    if (limbs.length == 0) {
      return new byte[] {0};
    }
    byte[] be = new byte[limbs.length * 8];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[i];
      for (int k = 0; k < 8; k++) {
        be[(limbs.length - 1 - i) * 8 + k] = (byte) (w >>> (56 - 8 * k));
      }
    }
    int s = 0;
    while (s < be.length - 1 && be[s] == 0) {
      s++;
    }
    return java.util.Arrays.copyOfRange(be, s, be.length);
  }

  /** Power-of-two carry/borrow boundaries through the wide legs. */
  private static void regressionPow2Boundaries() {
    BigInteger[] edges = {
        BigInteger.ONE.shiftLeft(1984).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(1984),
        BigInteger.ONE.shiftLeft(2048).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(2048),
        BigInteger.ONE.shiftLeft(2048).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(4096),
    };
    for (int i = 0; i < edges.length; i++) {
      for (int j = 0; j < edges.length; j++) {
        BigInteger a = edges[i];
        BigInteger b = edges[j];
        Fiber f = fiber();
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        check("regression-pow2-mul-" + i + "-" + j,
            BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("regression-pow2-mul-v-" + i + "-" + j,
            decodeInteger(f.r[0]).equals(a.multiply(b)));
        if (b.signum() != 0) {
          check("regression-pow2-qr-" + i + "-" + j,
              BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          BigInteger[] qr = a.divideAndRemainder(b);
          check("regression-pow2-qr-v-" + i + "-" + j,
              decodeInteger(f.r[0]).equals(qr[0]) && decodeInteger(f.r[1]).equals(qr[1]));
        }
        check("regression-pow2-show-" + i,
            BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(a)).equals(a.toString()));
      }
    }
    BigInteger g = BigInteger.ONE.shiftLeft(2048).subtract(BigInteger.ONE);
    check("regression-pow2-gcd", gcdIs(g, g, g));
    check("regression-pow2-gcd-pow2", gcdIs(BigInteger.ONE.shiftLeft(4096), BigInteger.ONE
        .shiftLeft(2048), BigInteger.ONE.shiftLeft(2048)));
  }

  private static boolean gcdIs(BigInteger a, BigInteger b, BigInteger want) {
    Fiber f = fiber();
    if (!BigNatOps.integerGcd(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN)) {
      return false;
    }
    return decodeInteger(f.r[0]).equals(want);
  }

  /** Single-decode {@code 2^64} divisor legs must match the oracle exactly. */
  private static void regressionTwoPow64Div() {
    XorShift rng = new XorShift(0x2AAAAAAA2AAAAAAAL);
    BigInteger twoPow64 = BigInteger.ONE.shiftLeft(64);
    Object denom = conInteger(twoPow64);
    BigInteger[] dividends = {
        BigInteger.ONE, BigInteger.valueOf(Long.MAX_VALUE), twoPow64.subtract(BigInteger.ONE),
        twoPow64, twoPow64.add(BigInteger.ONE), sizedMag(2, rng), sizedMag(10, rng),
    };
    int[] ops = {
        IntegerFastOps.QUOT, IntegerFastOps.REM, IntegerFastOps.DIV, IntegerFastOps.MOD,
    };
    for (int d = 0; d < dividends.length; d++) {
      Object num = conInteger(dividends[d]);
      for (int o = 0; o < ops.length; o++) {
        Fiber f = fiber();
        Con got = IntegerFastOps.evalBinaryOrNull(f, ops[o], num, denom,
            INFO_IS, INFO_IP, INFO_IN);
        BigInteger want =
            switch (ops[o]) {
              case IntegerFastOps.QUOT -> dividends[d].divide(twoPow64);
              case IntegerFastOps.REM -> dividends[d].remainder(twoPow64);
              case IntegerFastOps.DIV -> dividends[d].divideAndRemainder(twoPow64)[0]
                  .add(dividends[d].remainder(twoPow64).signum() == 0
                      || dividends[d].remainder(twoPow64).signum() == twoPow64.signum() ? BigInteger.ZERO
                      : BigInteger.ONE.negate());
              default -> {
                BigInteger r = dividends[d].remainder(twoPow64);
                if (r.signum() != 0 && r.signum() != twoPow64.signum()) {
                  r = r.add(twoPow64);
                }
                yield r;
              }
            };
        check("regression-2p64-" + d + "-" + o, got != null && decodeInteger(got).equals(want));
      }
      for (int pair = 0; pair < 2; pair++) {
        Fiber f = fiber();
        boolean ok = IntegerFastOps.evalPairToScratch(f, pair, num, denom,
            INFO_IS, INFO_IP, INFO_IN);
        check("regression-2p64-pair-" + d + "-" + pair, ok);
        BigInteger[] qr = dividends[d].divideAndRemainder(twoPow64);
        BigInteger q = qr[0];
        BigInteger r = qr[1];
        if (pair == IntegerFastOps.DIV_MOD && r.signum() != 0
            && ((r.signum() < 0) != (twoPow64.signum() < 0))) {
          q = q.subtract(BigInteger.ONE);
          r = r.add(twoPow64);
        }
        check("regression-2p64-pair-v-" + d + "-" + pair,
            decodeInteger(f.r[0]).equals(q) && decodeInteger(f.r[1]).equals(r));
      }
    }
  }

  // ------------------------------------------------------------------ plus

  /** General randomized differential vs BigInteger across the limb windows. */
  private static void positiveArithSweep() {
    XorShift rng = new XorShift(0x42C0FFEE42C0FFEEL);
    int[] sizes = {1, 2, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 40, 63, 64, 65, 100};
    for (int t = 0; t < sizes.length; t++) {
      BigInteger ma = sizedMag(sizes[t], rng);
      BigInteger mb = sizedMag(sizes[(t * 5 + 1) % sizes.length], rng);
      if (mb.equals(BigInteger.ZERO)) {
        mb = BigInteger.ONE;
      }
      BigInteger[][] signs = {{ma, mb}, {ma.negate(), mb}, {ma, mb.negate()},
          {ma.negate(), mb.negate()}};
      for (int s = 0; s < signs.length; s++) {
        BigInteger a = signs[s][0];
        BigInteger b = signs[s][1];
        Fiber f = fiber();
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        check("pos-add-" + t + "-" + s,
            BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-add-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.add(b)));
        check("pos-sub-" + t + "-" + s,
            BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-sub-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.subtract(b)));
        check("pos-mul-" + t + "-" + s,
            BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-mul-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.multiply(b)));
        check("pos-quot-" + t + "-" + s,
            BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-quot-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.divide(b)));
        check("pos-rem-" + t + "-" + s,
            BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-rem-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.remainder(b)));
        check("pos-qr-" + t + "-" + s,
            BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        BigInteger[] qr = a.divideAndRemainder(b);
        check("pos-qr-v-" + t + "-" + s,
            decodeInteger(f.r[0]).equals(qr[0]) && decodeInteger(f.r[1]).equals(qr[1]));
        check("pos-dm-" + t + "-" + s,
            BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        BigInteger q = qr[0];
        BigInteger r = qr[1];
        if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
          q = q.subtract(BigInteger.ONE);
          r = r.add(b);
        }
        check("pos-dm-v-" + t + "-" + s,
            decodeInteger(f.r[0]).equals(q) && decodeInteger(f.r[1]).equals(r));
        check("pos-gcd-" + t + "-" + s, gcdIs(a, b, a.gcd(b)));
      }
      Fiber f = fiber();
      check("pos-sqr-" + t,
          BigNatOps.integerSqr(f, conInteger(ma), INFO_IS, INFO_IP, INFO_IN));
      check("pos-sqr-v-" + t, decodeInteger(f.r[0]).equals(ma.multiply(ma)));
    }
  }

  /** Show differential across every decimal-engine boundary. */
  private static void positiveShowSweep() {
    XorShift rng = new XorShift(0x5EED5EED5EED5EEDL);
    int[] sizes = {1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65,
        71, 72, 73, 74, 100, 127, 128, 129, 200};
    for (int t = 0; t < sizes.length; t++) {
      BigInteger v = sizedMag(sizes[t], rng);
      String want = v.toString();
      long[] limbs = BigNatOps.bigIntegerToLimbs(v);
      check("pos-show-string-" + t, BigNatOps.decimalStringFromMag(limbs).equals(want));
      check("pos-show-bytes-" + t, showAscii(BigNatOps.decimalBytesFromMag(limbs)).equals(want));
      byte[] boxed = BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE);
      check("pos-show-boxed-" + t, boxed != null && showAscii(boxed).equals(want));
      BigInteger neg = v.negate();
      byte[] nboxed = BigNatOps.integerToStringBytes(conInteger(neg), Integer.MAX_VALUE);
      check("pos-show-neg-" + t, nboxed != null && showAscii(nboxed).equals(neg.toString()));
      BigInteger ones = BigInteger.ONE.shiftLeft(sizes[t] * 64).subtract(BigInteger.ONE);
      check("pos-show-ones-" + t,
          BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(ones))
              .equals(ones.toString()));
      BigInteger p2 = BigInteger.ONE.shiftLeft(sizes[t] * 64 - 1);
      check("pos-show-pow2-" + t,
          BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(p2)).equals(p2.toString()));
    }
    check("pos-show-zero", BigNatOps.decimalStringFromMag(new long[0]).equals("0"));
  }

  /** IntegerFastOps entry legs against the oracle. */
  private static void positiveFastOpsLegs() {
    XorShift rng = new XorShift(0xFA570451FA570451L);
    int[] sizes = {1, 2, 8, 32, 100};
    int[] ops = {
        IntegerFastOps.ADD, IntegerFastOps.SUB, IntegerFastOps.MUL, IntegerFastOps.QUOT,
        IntegerFastOps.REM, IntegerFastOps.DIV, IntegerFastOps.MOD,
    };
    for (int t = 0; t < sizes.length; t++) {
      BigInteger ma = sizedMag(sizes[t], rng);
      BigInteger mb = sizedMag(sizes[(t + 2) % sizes.length], rng);
      if (mb.equals(BigInteger.ZERO)) {
        mb = BigInteger.ONE;
      }
      BigInteger a = (t & 1) == 0 ? ma : ma.negate();
      BigInteger b = (t & 2) == 0 ? mb : mb.negate();
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      for (int o = 0; o < ops.length; o++) {
        Fiber f = fiber();
        Con got = IntegerFastOps.evalBinaryOrNull(f, ops[o], ca, cb,
            INFO_IS, INFO_IP, INFO_IN);
        BigInteger want =
            switch (ops[o]) {
              case IntegerFastOps.ADD -> a.add(b);
              case IntegerFastOps.SUB -> a.subtract(b);
              case IntegerFastOps.MUL -> a.multiply(b);
              case IntegerFastOps.QUOT -> a.divide(b);
              case IntegerFastOps.REM -> a.remainder(b);
              case IntegerFastOps.DIV -> divFloor(a, b);
              default -> modFloor(a, b);
            };
        check("pos-fastop-" + t + "-" + o, got != null && decodeInteger(got).equals(want));
      }
      Fiber gf = fiber();
      Con gg = IntegerFastOps.evalGcdOrNull(gf, ca, cb, INFO_IS, INFO_IP, INFO_IN);
      check("pos-fastop-gcd-" + t, gg != null && decodeInteger(gg).equals(a.gcd(b)));
      check("pos-cmp-" + t,
          IntegerFastOps.evalCompare(ca, cb, INFO_IS, INFO_IP, INFO_IN) == a.compareTo(b));
      Fiber f = fiber();
      check("pos-toword-" + t,
          IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, ca, INFO_IS, INFO_IP, INFO_IN)
              && f.w[0] == a.longValue());
      check("pos-neg-" + t, decodeInteger(IntegerFastOps.evalUnaryOrNull(fiber(),
          IntegerFastOps.NEGATE, ca, INFO_IS, INFO_IP, INFO_IN)).equals(a.negate()));
      check("pos-abs-" + t, decodeInteger(IntegerFastOps.evalUnaryOrNull(fiber(),
          IntegerFastOps.ABS, ca, INFO_IS, INFO_IP, INFO_IN)).equals(a.abs()));
      check("pos-signum-" + t, decodeInteger(IntegerFastOps.evalUnaryOrNull(fiber(),
          IntegerFastOps.SIGNUM, ca, INFO_IS, INFO_IP, INFO_IN))
          .equals(BigInteger.valueOf(a.signum())));
    }
  }

  private static BigInteger divFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      return qr[0].subtract(BigInteger.ONE);
    }
    return qr[0];
  }

  private static BigInteger modFloor(BigInteger a, BigInteger b) {
    BigInteger r = a.remainder(b);
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      return r.add(b);
    }
    return r;
  }

  // ----------------------------------------------------------------- minus

  /** Refusal and adversarial inputs fail closed deterministically. */
  private static void negativeRefusals() {
    Fiber f = fiber();
    ByteArray two = BigNatOps.fromBigInteger(BigInteger.TWO);
    ByteArray zero = BigNatOps.fromBigInteger(BigInteger.ZERO);
    check("neg-quot-zero", !BigNatOps.bigNatQuot(f, two, zero));
    check("neg-rem-zero", !BigNatOps.bigNatRem(f, two, zero));
    check("neg-quotrem-zero", !BigNatOps.bigNatQuotRem(f, two, zero));
    Object cTwo = conInteger(BigInteger.TWO);
    Object cZero = conInteger(BigInteger.ZERO);
    check("neg-intquot-zero",
        !BigNatOps.integerQuot(f, cTwo, cZero, INFO_IS, INFO_IP, INFO_IN));
    check("neg-intrem-zero",
        !BigNatOps.integerRem(f, cTwo, cZero, INFO_IS, INFO_IP, INFO_IN));
    check("neg-intdiv-zero",
        !BigNatOps.integerDiv(f, cTwo, cZero, INFO_IS, INFO_IP, INFO_IN));
    check("neg-intmod-zero",
        !BigNatOps.integerMod(f, cTwo, cZero, INFO_IS, INFO_IP, INFO_IN));
    check("neg-intqr-zero",
        !BigNatOps.integerQuotRem(f, cTwo, cZero, INFO_IS, INFO_IP, INFO_IN));
    check("neg-intdm-zero",
        !BigNatOps.integerDivMod(f, cTwo, cZero, INFO_IS, INFO_IP, INFO_IN));
    check("neg-ifast-binop-zero",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, cTwo, cZero,
            INFO_IS, INFO_IP, INFO_IN) == null);
    check("neg-ifast-pair-zero",
        !IntegerFastOps.evalPairToScratch(f, IntegerFastOps.QUOT_REM, cTwo, cZero,
            INFO_IS, INFO_IP, INFO_IN));
    // Negative magnitudes are not BigNat values: construction rejects.
    boolean threw = false;
    try {
      BigNatOps.fromBigInteger(BigInteger.valueOf(-1L));
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("neg-frombig-negative", threw);
    // Non-canonical (high-zero-padded) backings refuse on the show path.
    ByteArray padded = new ByteArray(16);
    padded.writeInt64(0, 1L);
    padded.writeInt64(8, 0L);
    Object paddedCon = new Con.R1(INFO_IP, padded);
    check("neg-show-noncanonical", BigNatOps.integerToStringBytes(paddedCon) == null);
    // Ragged backings refuse on the show path.
    ByteArray ragged = new ByteArray(12);
    ragged.writeInt64(0, 1L);
    ragged.writeInt32(8, 7);
    Object raggedCon = new Con.R1(INFO_IP, ragged);
    check("neg-show-ragged", BigNatOps.integerToStringBytes(raggedCon) == null);
    // Oversized magnitudes refuse under the default cap but render with an
    // explicit cap (the wide divide-and-conquer leg).
    BigInteger wide = BigInteger.ONE.shiftLeft(257 * 64);
    Object wideCon = conInteger(wide);
    check("neg-show-oversized", BigNatOps.integerToStringBytes(wideCon) == null);
    byte[] wideBytes = BigNatOps.integerToStringBytes(wideCon, Integer.MAX_VALUE);
    check("neg-show-wide-explicit",
        wideBytes != null && showAscii(wideBytes).equals(wide.toString()));
    // Ill-typed inputs refuse with null/-1, never throw.
    check("neg-show-illtyped", BigNatOps.integerToStringBytes("not-an-integer") == null);
    check("neg-show-null", BigNatOps.integerToStringBytes(null) == null);
    check("neg-showlen-illtyped", BigNatOps.integerShowLength("not-an-integer") == -1L);
    Object bad = new Object();
    check("neg-ifast-binop-malformed",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, bad, cTwo,
            INFO_IS, INFO_IP, INFO_IN) == null);
    check("neg-ifast-pair-malformed",
        !IntegerFastOps.evalPairToScratch(f, IntegerFastOps.DIV_MOD, bad, cTwo,
            INFO_IS, INFO_IP, INFO_IN));
    check("neg-ifast-cmp-malformed",
        IntegerFastOps.evalCompare(bad, cTwo, INFO_IS, INFO_IP, INFO_IN) == Integer.MIN_VALUE);
    check("neg-ifast-cnv-badop",
        !IntegerFastOps.evalToWord(f, 999, cTwo, INFO_IS, INFO_IP, INFO_IN));
    check("neg-ifast-una-badop",
        IntegerFastOps.evalUnaryOrNull(f, 999, cTwo, INFO_IS, INFO_IP, INFO_IN) == null);
    // Total gcd legs: zero pairs stay total.
    check("neg-gcd-zero-zero", gcdIs(BigInteger.ZERO, BigInteger.ZERO, BigInteger.ZERO));
    check("neg-gcd-zero-x",
        gcdIs(BigInteger.ZERO, BigInteger.valueOf(-42L), BigInteger.valueOf(42L)));
  }

  public static void main(String[] args) {
    regressionScratchCapEdge();
    regressionInputImmutable();
    regressionMulCrossovers();
    regressionPow2Boundaries();
    regressionTwoPow64Div();
    positiveArithSweep();
    positiveShowSweep();
    positiveFastOpsLegs();
    negativeRefusals();

    System.out.println("SliceHBigNatCheck: " + checks + " checks passed");
  }
}
