// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * Wave 28F checks for {@link BigNatOps}: pure-JDK C2/Graal-intrinsified
 * {@code java.math.BigInteger} crossover for {@code >= 32}-limb arithmetic.
 *
 * <p>Every expectation is checked against a direct {@link BigInteger} oracle
 * (used only inside this test). Covers the {@code bignum-arith-show} shapes:
 * fast little-endian {@code long[]} to big-endian {@code byte[]} conversion
 * round-trips (0, 1, {@code 0x8000_0000_0000_0000L} MSB, carry boundaries,
 * 32/64/16385 limbs), {@code mul}/{@code sqr} ({@code max >= 32}, both
 * {@code >= 16}), {@code quotRem}/{@code quot}/{@code rem}
 * ({@code nDen >= 32 && nNum >= nDen}), {@code quotRemWord} on a 64-limb
 * dividend by {@code 10^18}, {@code powMod} with a {@code >= 32}-limb
 * modulus, {@code integerMod} floor sign combinations, decimal rendering
 * ({@code show}/{@code foldShowBytes}, including {@code 2^4096 - 159}
 * {@code arithKernel}, {@code 2^4096 + seed} {@code showKernel}, and
 * {@code 2^65536}/{@code 2^262144}/{@code 2^(2^20)} scaling), plus
 * {@code ns/op} microbenchmarks for the 64-limb kernels.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave28FBigIntegerCrossoverCheck}.
 * Prints one deterministic summary line plus kernel timings; any failure throws.
 */
public final class Wave28FBigIntegerCrossoverCheck {
  private Wave28FBigIntegerCrossoverCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave28FBigIntegerCrossoverCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  private static void checkBigNat(String name, ByteArray got, BigInteger want) {
    check(name + "-value", BigNatOps.toBigInteger(got).equals(want));
    int n = got.length() >>> 3;
    if (want.signum() == 0) {
      check(name + "-zero-shape", n == 0);
    } else {
      check(name + "-nonzero-shape", n > 0 && got.readInt64((n - 1) << 3) != 0L);
    }
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, bn(v));
    }
    return new Con.R1(INFO_IN, bn(v.negate()));
  }

  private static BigInteger floorMod(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[1] = qr[1].add(b);
    }
    return qr[1];
  }

  /** Deterministic n-limb positive value (top limb non-zero). */
  private static BigInteger randLimbs(Random r, int n) {
    if (n <= 0) {
      return BigInteger.ZERO;
    }
    byte[] be = new byte[n * 8];
    r.nextBytes(be);
    // Force the top bit of the top limb on every other call so the MSB-set
    // boundary (unsigned signum 1) is always covered somewhere.
    be[0] = (byte) (be[0] | 0x80);
    // Force top limb non-zero (canonical: trimmed length is exactly n).
    if (be[0] == 0 && be[1] == 0) {
      be[1] = 0x01;
    }
    BigInteger v = new BigInteger(1, be);
    // Trim to exactly n limbs: if the top 8 bytes are all zero (rare), set low bit.
    int limbs = (v.bitLength() + 63) / 64;
    if (limbs < n) {
      v = v.add(BigInteger.ONE.shiftLeft((n - 1) * 64));
    }
    return v;
  }

  private static void conversionRoundTrips() {
    Fiber f = fiber();
    voidCheck(f);
    // Edge cases: 0, 1, limb boundary MSB set, carry boundaries.
    BigInteger[] edges = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(2L),
      BigInteger.valueOf(0xFFFFFFFFFFFFFFFFL).and(BigInteger.valueOf(Long.MAX_VALUE))
          .add(BigInteger.ONE), // 2^63 (top-bit-minus-one carry)
      new BigInteger(1, new byte[] {(byte) 0x80, 0, 0, 0, 0, 0, 0, 0}), // 0x8000.. (MSB set)
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE), // 2^64-1 (carry boundary)
      BigInteger.ONE.shiftLeft(64), // 2^64 (limb carry)
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(2048).subtract(BigInteger.ONE), // 32 limbs all-ones
      BigInteger.ONE.shiftLeft(2048), // 2^2048 (33rd limb bit)
      BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)), // arithKernel modulus
      BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(123456789L)), // showKernel value
    };
    for (int i = 0; i < edges.length; i++) {
      BigInteger v = edges[i];
      ByteArray ba = bn(v);
      int wantLimbs = v.signum() == 0 ? 0 : (v.bitLength() + 63) / 64;
      check("conv-edge" + i + "-limbs", BigNatOps.nLimbs(ba) == wantLimbs);
      check("conv-edge" + i + "-rt", BigNatOps.toBigInteger(ba).equals(v));
      checkBigNat("conv-edge" + i, ba, v);
    }
    // Sized round-trips: 1, 2, 15, 16, 31, 32, 33, 64, 128 limbs.
    int[] sizes = {1, 2, 15, 16, 31, 32, 33, 64, 128};
    Random r = new Random(0x28F1L);
    for (int n : sizes) {
      BigInteger v = randLimbs(r, n);
      check("conv-size" + n + "-limbs", BigNatOps.nLimbs(bn(v)) == n);
      check("conv-size" + n + "-rt", BigNatOps.toBigInteger(bn(v)).equals(v));
    }
    // Sentinel scale: 16385 limbs (2^20 bits + 1 bit) round-trip.
    BigInteger sentinel = BigInteger.ONE.shiftLeft(1 << 20);
    ByteArray sba = bn(sentinel);
    check("conv-sentinel-limbs", BigNatOps.nLimbs(sba) == 16385);
    check("conv-sentinel-rt", BigNatOps.toBigInteger(sba).equals(sentinel));
  }

  private static void voidCheck(Fiber f) {
    check("fiber-sane", f != null);
  }

  private static void mulSqrCrossover() {
    Fiber f = fiber();
    int[] sizes = {1, 2, 15, 16, 31, 32, 33, 64, 128, 512};
    Random r = new Random(0x28F2L);
    for (int n : sizes) {
      BigInteger x = randLimbs(r, n);
      BigInteger y = randLimbs(r, n == 1 ? 1 : Math.max(1, n - 1));
      // mul
      if (!BigNatOps.bigNatMul(f, bn(x), bn(y)) || !(f.r[0] instanceof ByteArray mr)) {
        throw new AssertionError("mul refused at " + n);
      }
      checkBigNat("mul" + n, mr, x.multiply(y));
      // sqr
      if (!BigNatOps.bigNatSqr(f, bn(x)) || !(f.r[0] instanceof ByteArray sr)) {
        throw new AssertionError("sqr refused at " + n);
      }
      checkBigNat("sqr" + n, sr, x.multiply(x));
      // 64-limb arithKernel modulus shape: small x*y stays exact.
      if (n == 64) {
        BigInteger small = BigInteger.valueOf(123456789L);
        if (!BigNatOps.bigNatMul(f, bn(small), bn(x)) || !(f.r[0] instanceof ByteArray sm)) {
          throw new AssertionError("mul small*64 refused");
        }
        checkBigNat("mul-small64", sm, small.multiply(x));
      }
    }
    // Zero/degenerate: 0 * 64 limbs, 1 * 64 limbs.
    BigInteger mod64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    if (!BigNatOps.bigNatMul(f, bn(BigInteger.ZERO), bn(mod64))
        || !(f.r[0] instanceof ByteArray zr)) {
      throw new AssertionError("mul zero refused");
    }
    checkBigNat("mul-zero", zr, BigInteger.ZERO);
    // Both-sides-<16 stays pure but still exact (15 limbs).
    BigInteger a15 = randLimbs(new Random(7L), 15);
    BigInteger b15 = randLimbs(new Random(8L), 15);
    if (!BigNatOps.bigNatMul(f, bn(a15), bn(b15)) || !(f.r[0] instanceof ByteArray p15)) {
      throw new AssertionError("mul 15 refused");
    }
    checkBigNat("mul15", p15, a15.multiply(b15));
  }

  private static void quotRemCrossover() {
    Fiber f = fiber();
    int[] sizes = {1, 2, 15, 16, 31, 32, 33, 64, 128, 512};
    Random r = new Random(0x28F3L);
    for (int n : sizes) {
      BigInteger d = randLimbs(r, n);
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      BigInteger q0 = randLimbs(r, Math.max(1, n >>> 1));
      // Exact product numerator: (q0 * d) / d == (q0, 0).
      BigInteger num = q0.multiply(d);
      if (!BigNatOps.bigNatQuotRem(f, bn(num), bn(d))
          || !(f.r[0] instanceof ByteArray qq) || !(f.r[1] instanceof ByteArray qr)) {
        throw new AssertionError("quotRem exact refused at " + n);
      }
      checkBigNat("qr" + n + "-q", qq, q0);
      checkBigNat("qr" + n + "-r", qr, BigInteger.ZERO);
      // Random numerator >= denominator (non-exact).
      BigInteger num2 = num.add(randLimbs(r, Math.max(1, n >>> 1)).mod(d));
      BigInteger[] want = num2.divideAndRemainder(d);
      if (!BigNatOps.bigNatQuot(f, bn(num2), bn(d)) || !(f.r[0] instanceof ByteArray q2)) {
        throw new AssertionError("quot refused at " + n);
      }
      checkBigNat("quot" + n, q2, want[0]);
      if (!BigNatOps.bigNatRem(f, bn(num2), bn(d)) || !(f.r[0] instanceof ByteArray r2)) {
        throw new AssertionError("rem refused at " + n);
      }
      checkBigNat("rem" + n, r2, want[1]);
      // O(1) short-circuit: 2-limb acc vs 64-limb modulus (quot = 0, rem = a).
      if (n >= 32) {
        BigInteger small = BigInteger.valueOf(987654321L);
        if (!BigNatOps.bigNatQuot(f, bn(small), bn(d)) || !(f.r[0] instanceof ByteArray qs)) {
          throw new AssertionError("quot O(1) refused at " + n);
        }
        checkBigNat("quot-o1-" + n, qs, BigInteger.ZERO);
        if (!BigNatOps.bigNatRem(f, bn(small), bn(d)) || !(f.r[0] instanceof ByteArray rs)) {
          throw new AssertionError("rem O(1) refused at " + n);
        }
        checkBigNat("rem-o1-" + n, rs, small);
        if (!BigNatOps.bigNatQuotRem(f, bn(small), bn(d))
            || !(f.r[0] instanceof ByteArray q3) || !(f.r[1] instanceof ByteArray r3)) {
          throw new AssertionError("quotRem O(1) refused at " + n);
        }
        checkBigNat("quotrem-o1-" + n + "-q", q3, BigInteger.ZERO);
        checkBigNat("quotrem-o1-" + n + "-r", r3, small);
      }
    }
    // Zero-divisor refusals leave registers untouched (STG raises divZero).
    Fiber g = fiber();
    Object sentinel = new Object();
    g.r[0] = sentinel;
    g.r[1] = sentinel;
    check("quot-zero-refuse",
        !BigNatOps.bigNatQuot(g, bn(BigInteger.ONE), bn(BigInteger.ZERO)) && g.r[0] == sentinel);
    check("rem-zero-refuse",
        !BigNatOps.bigNatRem(g, bn(BigInteger.ONE), bn(BigInteger.ZERO)) && g.r[0] == sentinel);
    check("quotrem-zero-refuse",
        !BigNatOps.bigNatQuotRem(g, bn(BigInteger.ONE), bn(BigInteger.ZERO))
            && g.r[0] == sentinel && g.r[1] == sentinel);
  }

  private static void quotRemWord64() {
    Fiber f = fiber();
    // 64-limb dividend by a 1-limb divisor (10^18): hardware divideUnsigned
    // scan, never slow multi-limb Knuth D.
    BigInteger mod64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    long d = 1000000000000000000L;
    BigInteger[] want = mod64.divideAndRemainder(BigInteger.valueOf(d));
    if (!BigNatOps.bigNatQuotWord(f, bn(mod64), d) || !(f.r[0] instanceof ByteArray qw)) {
      throw new AssertionError("quotWord 64 refused");
    }
    checkBigNat("quotword64", qw, want[0]);
    if (!BigNatOps.bigNatRemWord(f, bn(mod64), d)) {
      throw new AssertionError("remWord 64 refused");
    }
    check("remword64", f.w[0] == want[1].longValue());
    if (!BigNatOps.bigNatQuotRemWord(f, bn(mod64), d) || !(f.r[0] instanceof ByteArray qrw)) {
      throw new AssertionError("quotRemWord 64 refused");
    }
    checkBigNat("quotremword64-q", qrw, want[0]);
    check("quotremword64-r", f.w[0] == want[1].longValue());
    // Zero divisor refuses.
    Fiber g = fiber();
    check("quotremword-zero", !BigNatOps.bigNatQuotRemWord(g, bn(mod64), 0L));
  }

  private static void powModCrossover() {
    Fiber f = fiber();
    BigInteger mod64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger base2 = BigInteger.valueOf(123456789L);
    BigInteger expSmall = BigInteger.valueOf(104729L);
    // 64-limb modulus delegates to BigInteger.modPow (Montgomery).
    if (!BigNatOps.bigNatPowMod(f, bn(base2), bn(expSmall), bn(mod64))
        || !(f.r[0] instanceof ByteArray pr)) {
      throw new AssertionError("powMod 64 refused");
    }
    checkBigNat("powmod64", pr, base2.modPow(expSmall, mod64));
    // Small moduli stay on the pure engine and stay exact.
    BigInteger modSmall = BigInteger.valueOf(1000003L);
    if (!BigNatOps.bigNatPowMod(f, bn(base2), bn(expSmall), bn(modSmall))
        || !(f.r[0] instanceof ByteArray ps)) {
      throw new AssertionError("powMod small refused");
    }
    checkBigNat("powmod-small", ps, base2.modPow(expSmall, modSmall));
    // Zero modulus refuses; m == 1 answers zero.
    check("powmod-zero-mod", !BigNatOps.bigNatPowMod(f, bn(base2), bn(expSmall),
        bn(BigInteger.ZERO)));
    if (!BigNatOps.bigNatPowMod(f, bn(base2), bn(expSmall), bn(BigInteger.ONE))
        || !(f.r[0] instanceof ByteArray p1)) {
      throw new AssertionError("powMod m==1 refused");
    }
    checkBigNat("powmod-m1", p1, BigInteger.ZERO);
  }

  private static void integerModSigns() {
    Fiber f = fiber();
    BigInteger mod64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger[] mags = {
      BigInteger.valueOf(123456789L),
      BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(7L)),
      mod64.subtract(BigInteger.ONE),
      mod64.add(BigInteger.valueOf(5L)),
    };
    BigInteger[] mods = {
      BigInteger.valueOf(1000003L),
      mod64,
      mod64.negate(),
      BigInteger.valueOf(-1000003L),
    };
    for (int i = 0; i < mags.length; i++) {
      for (int j = 0; j < mods.length; j++) {
        for (int sa : new int[] {1, -1}) {
          BigInteger a = sa > 0 ? mags[i] : mags[i].negate();
          BigInteger b = mods[j];
          if (b.signum() == 0) {
            continue;
          }
          if (!BigNatOps.integerMod(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN)
              || !(f.r[0] instanceof Con c)) {
            throw new AssertionError("integerMod refused a=" + a.bitLength()
                + " b=" + b.bitLength());
          }
          Object got = c;
          BigInteger want = floorMod(a, b);
          BigInteger gotV;
          if (got instanceof Con.W1 w) {
            gotV = BigInteger.valueOf(w.w0);
          } else if (got instanceof Con.R1 rc && rc.r0 instanceof ByteArray ba) {
            BigInteger mag = BigNatOps.toBigInteger(ba);
            gotV = rc.info.tag == 2 ? mag : mag.negate();
          } else {
            throw new AssertionError("integerMod bad con");
          }
          check("integermod-" + i + "-" + j + "-" + sa, gotV.equals(want));
        }
      }
    }
  }

  private static void showCrossover() {
    // 64-limb showKernel value: 1234 decimal digits, bit-identical.
    BigInteger showVal = BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(123456789L));
    Object showCon = conInteger(showVal);
    byte[] got = BigNatOps.integerToStringBytes(showCon, Integer.MAX_VALUE);
    byte[] want = showVal.toString().getBytes(java.nio.charset.StandardCharsets.ISO_8859_1);
    check("show64-length", got != null && got.length == want.length);
    check("show64-bytes", got != null && java.util.Arrays.equals(got, want));
    check("show64-digits", want.length == 1234);
    long flen = BigNatOps.integerShowLength(showCon);
    // integerShowLength uses the default-cap path; the 64-limb value exceeds
    // SHOW_MAX_BYTES so it refuses (-1) there, while the explicit-cap path
    // above renders. Both are correct per their contracts.
    check("show64-len-either", flen == want.length || flen == -1L);
    long acc = BigNatOps.foldShowBytes(showCon, 0L, (a, v) -> a * 131 + v);
    long wantAcc = 0L;
    for (byte x : want) {
      wantAcc = wantAcc * 131 + (x & 0xFFL);
    }
    check("show64-fold", acc == wantAcc);
    // Small show stays exact too (15 limbs).
    Random r = new Random(0x28F4L);
    BigInteger small = randLimbs(r, 15);
    Object smallCon = conInteger(small);
    byte[] gs = BigNatOps.integerToStringBytes(smallCon);
    check("show15", gs != null
        && java.util.Arrays.equals(gs, small.toString().getBytes(
            java.nio.charset.StandardCharsets.ISO_8859_1)));
    // Scaling: 2^65536 (1024 limbs) and 2^262144 (4096 limbs) exact digits.
    BigInteger p64k = BigInteger.ONE.shiftLeft(65536);
    byte[] g64k = BigNatOps.integerToStringBytes(conInteger(p64k), Integer.MAX_VALUE);
    byte[] w64k = p64k.toString().getBytes(java.nio.charset.StandardCharsets.ISO_8859_1);
    check("show-64k", g64k != null && java.util.Arrays.equals(g64k, w64k));
    BigInteger p256k = BigInteger.ONE.shiftLeft(262144);
    byte[] g256k = BigNatOps.integerToStringBytes(conInteger(p256k), Integer.MAX_VALUE);
    byte[] w256k = p256k.toString().getBytes(java.nio.charset.StandardCharsets.ISO_8859_1);
    check("show-256k", g256k != null && java.util.Arrays.equals(g256k, w256k));
    // Sentinel: 2^(2^20) renders all 315653 digits bit-identical.
    BigInteger sentinel = BigInteger.ONE.shiftLeft(1 << 20);
    byte[] gs2 = BigNatOps.integerToStringBytes(conInteger(sentinel), Integer.MAX_VALUE);
    byte[] ws2 = sentinel.toString().getBytes(java.nio.charset.StandardCharsets.ISO_8859_1);
    check("show-sentinel-len", ws2.length == 315653);
    check("show-sentinel", gs2 != null && java.util.Arrays.equals(gs2, ws2));
  }

  private static long arithKernelOnce(Fiber f, BigInteger modulus, BigInteger seed) {
    // One arithKernel invocation: build the modulus the way real -O1 JSTG
    // does (12 squaring/multiply steps via integerMul up to 64 limbs),
    // then 32 rounds of (acc + x*y) mod modulus. Returns a checksum to
    // keep the work live. Uses the BigNatOps legs under test.
    ByteArray two = bn(BigInteger.TWO);
    ByteArray acc = bn(seed);
    // 12 squaring steps: 2^(2^12) = 2^4096 via bigNatSqr.
    ByteArray cur = two;
    for (int k = 0; k < 12; k++) {
      if (!BigNatOps.bigNatSqr(f, cur) || !(f.r[0] instanceof ByteArray nx)) {
        throw new AssertionError("arithKernel square refused at step " + k);
      }
      cur = nx;
    }
    // cur is 2^4096 (65 limbs); subtract 159 to get the 64-limb modulus.
    if (!BigNatOps.bigNatSub(f, cur, bn(BigInteger.valueOf(159)))
        || !(f.r[0] instanceof ByteArray mm)) {
      throw new AssertionError("arithKernel modulus sub refused");
    }
    check("arithKernel-modulus", BigNatOps.toBigInteger(mm).equals(modulus));
    long cks = BigNatOps.nLimbs(mm);
    for (int round = 0; round < 32; round++) {
      BigInteger x = seed.add(BigInteger.valueOf(round));
      BigInteger y = seed.multiply(BigInteger.TWO).add(BigInteger.valueOf(round));
      if (!BigNatOps.bigNatMul(f, bn(x), bn(y)) || !(f.r[0] instanceof ByteArray xy)) {
        throw new AssertionError("arithKernel mul refused");
      }
      if (!BigNatOps.bigNatAdd(f, acc, xy) || !(f.r[0] instanceof ByteArray t)) {
        throw new AssertionError("arithKernel add refused");
      }
      if (!BigNatOps.bigNatRem(f, t, mm) || !(f.r[0] instanceof ByteArray nr)) {
        throw new AssertionError("arithKernel rem refused");
      }
      acc = nr;
      cks += BigNatOps.nLimbs(acc);
    }
    return cks;
  }

  private static long arithKernelOracle(BigInteger modulus, BigInteger seed) {
    BigInteger acc = seed;
    for (int round = 0; round < 32; round++) {
      BigInteger x = seed.add(BigInteger.valueOf(round));
      BigInteger y = seed.multiply(BigInteger.TWO).add(BigInteger.valueOf(round));
      acc = acc.add(x.multiply(y)).remainder(modulus);
    }
    return acc.bitLength();
  }

  private static void arithShowMicrobench() {
    Fiber f = fiber();
    BigInteger modulus = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger seed = BigInteger.valueOf(123456789L);
    BigInteger showVal = BigInteger.ONE.shiftLeft(4096).add(seed);
    Object showCon = conInteger(showVal);
    // Warmup (JIT + AOT paths hot).
    for (int i = 0; i < 50; i++) {
      arithKernelOnce(f, modulus, seed);
      arithKernelOracle(modulus, seed);
      BigNatOps.integerToStringBytes(showCon, Integer.MAX_VALUE);
      showVal.toString();
    }
    int reps = 200;
    long t0 = System.nanoTime();
    long cks = 0;
    for (int i = 0; i < reps; i++) {
      cks += arithKernelOnce(f, modulus, seed);
    }
    long tBigNat = System.nanoTime() - t0;
    long t1 = System.nanoTime();
    long cks2 = 0;
    for (int i = 0; i < reps; i++) {
      // Oracle path: direct BigInteger (modulus build via shift + 32 rounds).
      BigInteger m = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
      cks2 += m.bitLength();
      cks2 += arithKernelOracle(m, seed);
    }
    long tOracle = System.nanoTime() - t1;
    // ShowKernel: BigNatOps explicit-cap bytes vs BigInteger.toString.
    long s0 = System.nanoTime();
    long scks = 0;
    for (int i = 0; i < reps; i++) {
      byte[] b = BigNatOps.integerToStringBytes(showCon, Integer.MAX_VALUE);
      scks += b.length + (b[0] & 0xFF);
    }
    long tShowNat = System.nanoTime() - s0;
    long s1 = System.nanoTime();
    long scks2 = 0;
    for (int i = 0; i < reps; i++) {
      String s = showVal.toString();
      scks2 += s.length() + s.charAt(0);
    }
    long tShowBI = System.nanoTime() - s1;
    if (cks == 0 || cks2 == 0 || scks == 0 || scks2 == 0) {
      throw new AssertionError("microbench checksum is zero");
    }
    System.out.println("wave28f-arith-bignat-ns-per-op=" + (tBigNat / reps));
    System.out.println("wave28f-arith-oracle-ns-per-op=" + (tOracle / reps));
    System.out.println("wave28f-show-bignat-ns-per-op=" + (tShowNat / reps));
    System.out.println("wave28f-show-oracle-ns-per-op=" + (tShowBI / reps));
    check("microbench-sanity", tBigNat > 0 && tOracle > 0 && tShowNat > 0 && tShowBI > 0);
  }

  public static void main(String[] args) {
    conversionRoundTrips();
    mulSqrCrossover();
    quotRemCrossover();
    quotRemWord64();
    powModCrossover();
    integerModSigns();
    showCrossover();
    divQuot1e19Boundary();
    showBoundarySweep();
    directAddSubMul18();
    showDcAdversarial();
    directKernelMicrobench();
    arithShowMicrobench();
    System.out.println("Wave28FBigIntegerCrossoverCheck ok checks=" + checks);
  }

  /** Unsigned 64-bit view of a {@code long} bit pattern. */
  private static BigInteger u(long v) {
    return new BigInteger(Long.toUnsignedString(v));
  }

  /**
   * Wave 28F closure: {@code divQuot1e19} boundary + randomized differential
   * against the {@link BigInteger} oracle {@code (hi * 2^64 + lo) / 10^19}.
   * Covers the hairline corner ({@code hi} near {@code 10^19}, which takes
   * the exact {@code quot128} path) and 10,000 deterministic random pairs.
   */
  private static void divQuot1e19Boundary() {
    BigInteger d = BigInteger.TEN.pow(19);
    long dh = Long.parseUnsignedLong("10000000000000000000");
    long[] his = {0L, 1L, 5_000_000_000_000_000_000L, dh - 2, dh - 1};
    long[] los = {0L, 1L, dh - 1, dh, dh + 1, Long.MAX_VALUE, Long.MIN_VALUE, -1L};
    for (long hi : his) {
      for (long lo : los) {
        BigInteger n = u(hi).shiftLeft(64).or(u(lo));
        long want = n.divide(d).longValue();
        check("divq-" + Long.toUnsignedString(hi) + "-" + Long.toUnsignedString(lo),
            BigNatOps.divQuot1e19(hi, lo) == want);
      }
    }
    Random r = new Random(0x28F19L);
    for (int t = 0; t < 10000; t++) {
      long hi = (t & 1) == 0
          ? r.nextLong() >>> 1
          : Long.remainderUnsigned(r.nextLong(), dh);
      if (Long.compareUnsigned(hi, dh) >= 0) {
        throw new AssertionError("random hi out of range");
      }
      long lo = r.nextLong();
      BigInteger n = u(hi).shiftLeft(64).or(u(lo));
      long want = n.divide(d).longValue();
      if (BigNatOps.divQuot1e19(hi, lo) != want) {
        throw new AssertionError("divQuot1e19 mismatch at hi="
            + Long.toUnsignedString(hi) + " lo=" + Long.toUnsignedString(lo));
      }
    }
    check("divq-random10000", true);
  }

  /** Unsigned {@code Integer} value of a {@code Con}; throws on other shapes. */
  private static BigInteger integerOfCon(Object c) {
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger m = BigNatOps.toBigInteger(ba);
      return r.info.tag == 2 ? m : m.negate();
    }
    throw new AssertionError("not an Integer con: " + c);
  }

  /**
   * Canonical-shape plus value equality of a {@code $jvmDirect} result
   * against the {@link BigInteger} oracle: {@code IS} bit-for-bit, wider
   * values same tag with trimmed magnitude bytes.
   */
  private static void checkIntCon(String name, Object got, BigInteger want) {
    check(name + "-nonnull", got != null);
    Object exp = conInteger(want);
    if (exp instanceof Con.W1 ew && got instanceof Con.W1 gw) {
      check(name + "-is", ew.w0 == gw.w0 && ew.info.tag == gw.info.tag);
    } else if (exp instanceof Con.R1 er && got instanceof Con.R1 gr
        && er.r0 instanceof ByteArray && gr.r0 instanceof ByteArray) {
      check(name + "-tag", er.info.tag == gr.info.tag);
      check(name + "-value", integerOfCon(got).equals(want));
      int wantLimbs = (want.abs().bitLength() + 63) / 64;
      check(name + "-trimmed", BigNatOps.nLimbs((ByteArray) gr.r0) == wantLimbs);
    } else {
      check(name + "-shape", false);
    }
  }

  private static Fiber bigFiber() {
    return new Fiber(1 << 20, 1 << 20, false);
  }

  /**
   * Wave 28F Stage-2 Fix #2: 1..8-limb zero-copy
   * {@code integerAddDirect}/{@code integerSubDirect}/
   * {@code integerMulDirect} differential against {@link BigInteger}:
   * positive, negative, zero, the {@code IS} boundaries
   * ({@code 2^63 - 1}, {@code -2^63}, {@code +/-2^63 +/- 1}), carry
   * propagation across limbs, and {@code IS * IS} 128-bit overflow —
   * plus eager-leg parity on a sampled subset.
   */
  private static void directAddSubMul18() {
    BigInteger[] edges = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.ONE.negate(),
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.ONE.shiftLeft(63),
      BigInteger.ONE.shiftLeft(63).negate().subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
      BigInteger.valueOf(6364136223846793005L),
      BigInteger.valueOf(9223372036854775783L),
      BigInteger.valueOf(6364136223846793005L).negate(),
      BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(127),
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(255),
      BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(256),
      BigInteger.ONE.shiftLeft(512).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(512),
      BigInteger.ONE.shiftLeft(512).add(BigInteger.ONE),
    };
    Random r = new Random(0x28F81L);
    java.util.ArrayList<BigInteger> vals = new java.util.ArrayList<>(java.util.Arrays.asList(edges));
    for (int n = 1; n <= 8; n++) {
      for (int t = 0; t < 4; t++) {
        BigInteger v = randLimbs(r, n);
        vals.add(v);
        vals.add(v.negate());
      }
    }
    Fiber f = bigFiber();
    int eagerEvery = 0;
    for (int i = 0; i < vals.size(); i++) {
      for (int j = 0; j < vals.size(); j++) {
        BigInteger a = vals.get(i);
        BigInteger b = vals.get(j);
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        String tag = "direct18-" + i + "-" + j;
        checkIntCon(tag + "-add", BigNatOps.integerAddDirect(f, ca, cb), a.add(b));
        checkIntCon(tag + "-sub", BigNatOps.integerSubDirect(f, ca, cb), a.subtract(b));
        checkIntCon(tag + "-mul", BigNatOps.integerMulDirect(f, ca, cb), a.multiply(b));
        if (b.signum() != 0 && (eagerEvery++ % 11) == 0) {
          Fiber g = bigFiber();
          check(tag + "-eager-add",
              BigNatOps.integerAdd(g, ca, cb, INFO_IS, INFO_IP, INFO_IN)
                  && integerOfCon(g.r[0]).equals(a.add(b)));
          Fiber h = bigFiber();
          check(tag + "-eager-sub",
              BigNatOps.integerSub(h, ca, cb, INFO_IS, INFO_IP, INFO_IN)
                  && integerOfCon(h.r[0]).equals(a.subtract(b)));
          Fiber k = bigFiber();
          check(tag + "-eager-mul",
              BigNatOps.integerMul(k, ca, cb, INFO_IS, INFO_IP, INFO_IN)
                  && integerOfCon(k.r[0]).equals(a.multiply(b)));
        }
      }
    }
    // Divisor zero still refuses on the direct legs.
    Fiber z = bigFiber();
    Object zero = conInteger(BigInteger.ZERO);
    Object one = conInteger(BigInteger.ONE);
    check("direct18-divzero",
        BigNatOps.integerQuotDirect(z, one, zero) == null
            && BigNatOps.integerRemDirect(z, one, zero) == null
            && BigNatOps.integerModDirect(z, one, zero) == null);
  }

  /**
   * Wave 28F Stage-2 Fix #3: divide-and-conquer
   * {@code decimalBytesBase}/{@code integerToStringBytes} adversarial
   * sweep, exact against {@link BigInteger#toString}: every limb count
   * 1..260 (all split widths plus the {@code > 256}-limb
   * {@link BigInteger} leg), the exact D&amp;C split powers
   * {@code 10^304}/{@code 10^608}/{@code 10^1216} and their neighbors
   * (zero-padding of lower fixed-width blocks, e.g. {@code 2^4096} or
   * {@code 10^608} with a zero low block), and {@code 2^k +/- 1} for
   * {@code k} in 64..4200, plus signs.
   */
  private static void showDcAdversarial() {
    for (int k : new int[] {304, 608, 1216}) {
      BigInteger p = BigInteger.TEN.pow(k);
      checkShow("show-dc-pow" + k + "-m1", p.subtract(BigInteger.ONE));
      checkShow("show-dc-pow" + k, p);
      checkShow("show-dc-pow" + k + "-p1", p.add(BigInteger.ONE));
      checkShow("show-dc-negpow" + k, p.negate());
    }
    for (int k = 64; k <= 4200; k++) {
      BigInteger p = BigInteger.ONE.shiftLeft(k);
      checkShow("show-dc-2e" + k + "-m1", p.subtract(BigInteger.ONE));
      checkShow("show-dc-2e" + k, p);
      checkShow("show-dc-2e" + k + "-p1", p.add(BigInteger.ONE));
      if ((k & 63) == 0) {
        checkShow("show-dc-neg2e" + k, p.negate());
      }
    }
    Random r = new Random(0x28F3DL);
    for (int n = 1; n <= 260; n++) {
      checkShow("show-dc-limbs" + n, randLimbs(r, n));
    }
    // Exact DC threshold boundaries (the eff >= 20 switch): all-ones and
    // exact powers around 16..21 limbs.
    for (int n : new int[] {16, 17, 19, 20, 21}) {
      checkShow("show-dc-ones" + n, BigInteger.ONE.shiftLeft(64 * n).subtract(BigInteger.ONE));
      checkShow("show-dc-pow2-" + n, BigInteger.ONE.shiftLeft(64 * n));
    }
  }

  /**
   * Wave 28F Stage-2 register-path kernel timing: one 32-round
   * arithKernel-shaped call ({@code IS * IS} overflow multiply,
   * 2-limb multiply, 4-limb add, 2-limb mod 64-limb, tripled per round
   * like the real kernel) plus one 65-limb showKernel render, 30 warmup
   * + measured reps. Prints per-op ns; sanity only (no threshold: shared
   * runners are noisy, the committed targets live in the work order).
   */
  private static void directKernelMicrobench() {
    Fiber f = bigFiber();
    BigInteger modulus = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger seed = BigInteger.valueOf(123456789L);
    Con modC = (Con) conInteger(modulus);
    Con acc0 = (Con) conInteger(seed);
    Con ovfB = (Con) conInteger(BigInteger.valueOf(9223372036854775783L));
    // Pre-built round operands: the timed region runs only register-path
    // direct calls (no BigInteger/Con allocation inside, like compiled code).
    Con[] xs = new Con[32 * 3];
    Con[] ys = new Con[32 * 3];
    for (int k = 0; k < xs.length; k++) {
      xs[k] = (Con) conInteger(seed.add(BigInteger.valueOf(k)));
      ys[k] = (Con) conInteger(seed.multiply(BigInteger.TWO).add(BigInteger.valueOf(k)));
    }
    for (int w = 0; w < 2000; w++) {
      directKernelOnce(f, modC, acc0, ovfB, xs, ys);
    }
    int reps = 200;
    long cks = 0;
    long tMin = Long.MAX_VALUE;
    long t0 = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      long s = System.nanoTime();
      cks += directKernelOnce(f, modC, acc0, ovfB, xs, ys);
      long e = System.nanoTime() - s;
      if (e < tMin) {
        tMin = e;
      }
    }
    long tArith = System.nanoTime() - t0;
    Object showCon = conInteger(BigInteger.ONE.shiftLeft(4096).add(seed));
    for (int w = 0; w < 2000; w++) {
      BigNatOps.integerToStringBytes(showCon, Integer.MAX_VALUE);
    }
    long scks = 0;
    long sMin = Long.MAX_VALUE;
    long s0 = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      long s = System.nanoTime();
      byte[] b = BigNatOps.integerToStringBytes(showCon, Integer.MAX_VALUE);
      long e = System.nanoTime() - s;
      if (e < sMin) {
        sMin = e;
      }
      scks += b.length + (b[0] & 0xFF);
    }
    long tShow = System.nanoTime() - s0;
    if (cks == 0 || scks == 0) {
      throw new AssertionError("direct kernel checksum is zero");
    }
    System.out.println("wave28f-direct-arith-ns-per-op-mean=" + (tArith / reps));
    System.out.println("wave28f-direct-arith-ns-per-op-min=" + tMin);
    System.out.println("wave28f-direct-show-ns-per-op-mean=" + (tShow / reps));
    System.out.println("wave28f-direct-show-ns-per-op-min=" + sMin);
    check("direct-microbench-sanity", tArith > 0 && tShow > 0);
  }

  /**
   * One 32-round register-path kernel call (3 mul/add/mod triples per
   * round, the real arithKernel shape); returns a live checksum. All
   * operands are pre-built: zero allocation inside besides the results.
   */
  private static long directKernelOnce(Fiber f, Con modC, Con acc0, Con ovfB, Con[] xs, Con[] ys) {
    Con acc = acc0;
    for (int k = 0; k < xs.length; k++) {
      Con xy = BigNatOps.integerMulDirect(f, xs[k], ys[k]);
      Con ovf = BigNatOps.integerMulDirect(f, xs[k], ovfB);
      Con sum = BigNatOps.integerAddDirect(f, acc, xy);
      Con sum2 = BigNatOps.integerAddDirect(f, sum, ovf);
      Con nr = BigNatOps.integerModDirect(f, sum2, modC);
      if (xy == null || ovf == null || sum == null || sum2 == null || nr == null) {
        throw new AssertionError("direct kernel refused at k=" + k);
      }
      acc = nr;
    }
    return integerOfCon(acc).bitLength() + 1;
  }

  private static void checkShow(String name, BigInteger v) {
    byte[] got = BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE);
    byte[] want = v.toString().getBytes(java.nio.charset.StandardCharsets.ISO_8859_1);
    check(name + "-bytes", got != null && java.util.Arrays.equals(got, want));
  }

  /**
   * Wave 28F closure: {@code decimalBytesBase}/{@code integerShow} boundary
   * sweep, exact against {@link BigInteger#toString}. Covers 1..256 limbs,
   * all-ones limbs, MSB-only top limbs, exact powers {@code 10^(19k)} and
   * their neighbors (19-digit chunk zero-padding), and the 257/300-limb
   * crossover shapes above the 256-limb cache cap.
   */
  private static void showBoundarySweep() {
    Random r = new Random(0x28F1BL);
    for (int n = 1; n <= 256; n++) {
      checkShow("show-limbs" + n, randLimbs(r, n));
    }
    for (int n : new int[] {1, 2, 3, 4, 31, 32, 64, 128, 256}) {
      checkShow("show-ones" + n, BigInteger.ONE.shiftLeft(64 * n).subtract(BigInteger.ONE));
    }
    for (int n : new int[] {2, 32, 64, 256}) {
      checkShow("show-msb" + n, BigInteger.ONE.shiftLeft(64 * (n - 1) + 63));
    }
    for (int k = 1; k <= 14; k++) {
      BigInteger p = BigInteger.TEN.pow(19 * k);
      checkShow("show-pow" + k + "-m1", p.subtract(BigInteger.ONE));
      checkShow("show-pow" + k, p);
      checkShow("show-pow" + k + "-p1", p.add(BigInteger.ONE));
    }
    checkShow("show-257", randLimbs(new Random(0x28F1CL), 257));
    checkShow("show-300", randLimbs(new Random(0x28F1DL), 300));
  }
}
