// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * Wave 12-3 checks for {@link BigNatOps}: pure-limb 64-bit
 * {@code unsignedMultiplyHigh} multiplication (schoolbook, symmetric square,
 * Karatsuba at {@code >= 32} limbs) and zero-{@code BigInteger} Montgomery
 * {@code powMod} (scalar single-word leg, odd-modulus Montgomery multiply /
 * square with a 4-bit window, even-modulus CRT/Garner split), plus the
 * {@code naturalPowMod} / {@code integerPowMod} residue entry points.
 *
 * <p>Every arithmetic expectation is checked against a {@link BigInteger}
 * oracle (used only inside this test). Refusals (zero modulus, negative
 * exponents, non-positive {@code Integer} moduli, malformed carriers)
 * leave registers and the allocation counter untouched. Allocation-charge
 * parity: {@code BigNat#} results debit nothing, boxed results debit
 * exactly one constructor.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave12BigNatPowModCheck}.
 * Prints one deterministic summary line plus RSA throughput lines; any
 * failure throws.
 */
public final class Wave12BigNatPowModCheck {
  private Wave12BigNatPowModCheck() {}

  private static int checks;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave12BigNatPowModCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_NS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
  private static final Info INFO_NB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});

  private static void armSentinels(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    f.w[0] = SENTINEL_W;
    f.w[1] = SENTINEL_W2;
  }

  private static void checkUntouched(String name, Fiber f) {
    check(name + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(name + "-r1-untouched", f.r[1] == SENTINEL_R2);
    check(name + "-w0-untouched", f.w[0] == SENTINEL_W);
    check(name + "-w1-untouched", f.w[1] == SENTINEL_W2);
  }

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    Info info = Info.constructor(name, tag, reps, sems);
    int ptrs = 0;
    for (String s : sems) {
      if (s.equals("lifted") || s.equals("unlifted") || s.equals("boxed")) {
        ptrs++;
      }
    }
    int sizeWords = HeapClosureOps.constructorSizeWords(info);
    int nonptrWords = sizeWords - HeapClosureOps.HEADER_WORDS - ptrs;
    info.attachHeapInfo(new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(),
        Info.constrNativeType(ptrs, nonptrWords), tag - 1, ptrs, nonptrWords,
        HeapClosureOps.fieldOffsets(info)));
    return info;
  }

  /** Canonical {@code BigNat#} for a non-negative value. */
  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  /** Canonical (possibly untrimmed-all-zero) raw limb array. */
  private static ByteArray raw(long... limbs) {
    ByteArray out = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      out.writeInt64(i << 3, limbs[i]);
    }
    return out;
  }

  /** Check a {@code BigNat#} result equals the oracle with canonical shape. */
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

  private static Object conNatural(BigInteger v) {
    if (v.bitLength() <= 64) {
      return new Con.W1(INFO_NS, v.longValue());
    }
    return new Con.R1(INFO_NB, bn(v));
  }

  private static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) r.r0);
    return k.info.tag == 2 ? mag : mag.negate();
  }

  private static BigInteger naturalOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigNatOps.unsignedWordToBigInteger(w.w0);
    }
    return BigNatOps.toBigInteger((ByteArray) ((Con.R1) k).r0);
  }

  // ---------------------------------------------------------- edge cases

  private static final BigInteger[] EDGE_BASES = {
      BigInteger.ZERO, BigInteger.ONE, BigInteger.TWO,
      new BigInteger("-1"), new BigInteger("-2"),
      BigInteger.valueOf(-123456789L), BigInteger.valueOf(123456789L),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(65).add(BigInteger.ONE),
  };

  private static final BigInteger[] EDGE_EXPS = {
      BigInteger.ZERO, BigInteger.ONE, BigInteger.TWO, BigInteger.valueOf(3),
      BigInteger.valueOf(63), BigInteger.valueOf(64), BigInteger.valueOf(65),
      BigInteger.valueOf(255),
  };

  private static final BigInteger[] EDGE_MODS = {
      BigInteger.ONE, BigInteger.TWO, BigInteger.valueOf(3), BigInteger.valueOf(4),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(128),
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.valueOf(159)),
  };

  private static void edges() {
    for (BigInteger b : EDGE_BASES) {
      for (BigInteger e : EDGE_EXPS) {
        for (BigInteger m : EDGE_MODS) {
          String tag = "edge-b" + b.bitLength() + (b.signum() < 0 ? "n" : "")
              + "-e" + e + "-m" + m.bitLength();
          // BigNat leg: non-negative bases only.
          if (b.signum() >= 0) {
            Fiber f = fiber();
            check(tag + "-handled", BigNatOps.bigNatPowMod(f, bn(b), bn(e), bn(m)));
            checkBigNat(tag + "-bignat", (ByteArray) f.r[0], b.modPow(e, m));
          }
          // Boxed legs.
          if (b.signum() >= 0) {
            Fiber f = fiber();
            check(tag + "-nat-handled",
                BigNatOps.naturalPowMod(f, conNatural(b), conNatural(e),
                    conNatural(m), INFO_NS, INFO_NB));
            check(tag + "-nat", naturalOf(f.r[0]).equals(b.modPow(e, m)));
          }
          {
            Fiber f = fiber();
            check(tag + "-int-handled",
                BigNatOps.integerPowMod(f, conInteger(b), conInteger(e),
                    conInteger(m), INFO_IS, INFO_IP, INFO_IN));
            check(tag + "-int", integerOf(f.r[0]).equals(b.modPow(e, m)));
          }
        }
      }
    }
    // Single-word-modulus spot checks, including the unsigned 2^64-1 shape.
    long[] wordMods = {2L, 3L, 4L, 7L, -1L, Long.MIN_VALUE, 123456789L};
    for (BigInteger b : EDGE_BASES) {
      if (b.signum() < 0) {
        continue;
      }
      for (BigInteger e : EDGE_EXPS) {
        for (long m : wordMods) {
          BigInteger mu = BigNatOps.unsignedWordToBigInteger(m);
          BigInteger want = m == 1L ? BigInteger.ZERO
              : e.signum() == 0 ? BigInteger.ONE
              : b.signum() == 0 ? BigInteger.ZERO
              : b.equals(BigInteger.ONE) ? BigInteger.ONE
              : b.modPow(e, mu);
          Fiber f = fiber();
          check("edgew-handled",
              BigNatOps.bigNatPowModWord(f, bn(b), bn(e), m));
          check("edgew", BigNatOps.unsignedWordToBigInteger(f.w[0]).equals(want));
        }
      }
    }
    // m == 0 refuses untouched on every powMod leg.
    ByteArray zero = new ByteArray(0);
    for (BigInteger b : new BigInteger[] {BigInteger.ZERO, BigInteger.TWO}) {
      for (BigInteger e : new BigInteger[] {BigInteger.ZERO, BigInteger.TWO}) {
        Fiber f = fiber();
        armSentinels(f);
        check("ref-zero-big", !BigNatOps.bigNatPowMod(f, bn(b), bn(e), zero));
        checkUntouched("ref-zero-big", f);
        f = fiber();
        armSentinels(f);
        check("ref-zero-word", !BigNatOps.bigNatPowModWord(f, bn(b), bn(e), 0L));
        checkUntouched("ref-zero-word", f);
        f = fiber();
        armSentinels(f);
        check("ref-zero-nat", !BigNatOps.naturalPowMod(f,
            conNatural(b), conNatural(e), conNatural(BigInteger.ZERO), INFO_NS, INFO_NB));
        checkUntouched("ref-zero-nat", f);
        f = fiber();
        armSentinels(f);
        check("ref-zero-int", !BigNatOps.integerPowMod(f,
            conInteger(b), conInteger(e), conInteger(BigInteger.ZERO),
            INFO_IS, INFO_IP, INFO_IN));
        checkUntouched("ref-zero-int", f);
      }
    }
    // Untrimmed all-zero modulus refuses like zero (never throws).
    {
      Fiber f = fiber();
      armSentinels(f);
      check("ref-zero-untrimmed",
          !BigNatOps.bigNatPowMod(f, bn(BigInteger.TWO), bn(BigInteger.TWO), raw(0L)));
      checkUntouched("ref-zero-untrimmed", f);
    }
    // Negative exponents and non-positive Integer moduli refuse untouched.
    {
      Object negExp = conInteger(BigInteger.valueOf(-3));
      Object negMod = conInteger(BigInteger.valueOf(-7));
      Object good = conInteger(BigInteger.valueOf(11));
      Fiber f = fiber();
      armSentinels(f);
      check("ref-negexp",
          !BigNatOps.integerPowMod(f, good, negExp, good, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("ref-negexp", f);
      f = fiber();
      armSentinels(f);
      check("ref-negmod",
          !BigNatOps.integerPowMod(f, good, good, negMod, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("ref-negmod", f);
    }
  }

  // ------------------------------------------------- Karatsuba cross-check

  private static long[] randLimbs(Random rnd, int n, boolean topNonzero) {
    long[] out = new long[n];
    for (int i = 0; i < n; i++) {
      out[i] = rnd.nextLong();
    }
    if (topNonzero && n > 0) {
      while (out[n - 1] == 0L) {
        out[n - 1] = rnd.nextLong();
      }
    }
    return out;
  }

  private static BigInteger limbsToBig(long[] limbs, int n) {
    if (n == 0) {
      return BigInteger.ZERO;
    }
    byte[] be = new byte[n << 3];
    for (int i = 0; i < n; i++) {
      long v = limbs[i];
      for (int k = 0; k < 8; k++) {
        be[be.length - (i + 1) * 8 + k] = (byte) (v >>> (56 - 8 * k));
      }
    }
    return new BigInteger(1, be);
  }

  private static void checkMulWhitebox(String name, long[] a, int an, long[] b, int bn) {
    BigInteger want = limbsToBig(a, an).multiply(limbsToBig(b, bn));
    long[] got = BigNatOps.mulLimbs(a, an, b, bn);
    check(name, limbsToBig(got, got.length).equals(want));
    long[] sq = BigNatOps.sqrLimbs(a, an);
    check(name + "-sqr", limbsToBig(sq, sq.length).equals(limbsToBig(a, an).pow(2)));
  }

  private static void karatsuba() {
    Random rnd = new Random(0x12345678L);
    // Limb lengths 1..96: random, all-ones carry chains, alternating bits.
    for (int n = 1; n <= 96; n++) {
      long[] ones = new long[n];
      java.util.Arrays.fill(ones, -1L);
      checkMulWhitebox("kara-ones-" + n, ones, n, ones, n);
      long[] alt = new long[n];
      for (int i = 0; i < n; i++) {
        alt[i] = (i & 1) == 0 ? 0xAAAAAAAAAAAAAAAAL : 0x5555555555555555L;
      }
      checkMulWhitebox("kara-alt-" + n, alt, n, alt, n);
      long[] a = randLimbs(rnd, n, true);
      long[] b = randLimbs(rnd, n, true);
      checkMulWhitebox("kara-rand-" + n, a, n, b, n);
      // Asymmetric shapes around the threshold.
      long[] shortB = randLimbs(rnd, 1 + (n % 3), true);
      checkMulWhitebox("kara-asym-" + n, a, n, shortB, shortB.length);
      // End-to-end through the BigNat entry points (canonical shape too).
      Fiber f = fiber();
      BigInteger ba = limbsToBig(a, n);
      BigInteger bb = limbsToBig(b, n);
      check("kara-big-" + n, BigNatOps.bigNatMul(f, bn(ba), bn(bb)));
      checkBigNat("kara-big-" + n, (ByteArray) f.r[0], ba.multiply(bb));
      f = fiber();
      check("kara-sqr-" + n, BigNatOps.bigNatSqr(f, bn(ba)));
      checkBigNat("kara-sqr-" + n, (ByteArray) f.r[0], ba.multiply(ba));
    }
    // Threshold boundary 31/32/33 limbs with random and all-ones operands.
    for (int n : new int[] {31, 32, 33}) {
      long[] a = randLimbs(rnd, n, true);
      long[] c = randLimbs(rnd, n + 5, true);
      checkMulWhitebox("kara-thr-" + n, a, n, c, n + 5);
    }
  }

  // ------------------------------------------------------- randomized powMod

  private static BigInteger randBits(Random rnd, int bits) {
    if (bits <= 0) {
      return BigInteger.ZERO;
    }
    return new BigInteger(bits, rnd);
  }

  private static BigInteger randOdd(Random rnd, int bits) {
    BigInteger v = randBits(rnd, bits);
    v = v.setBit(0);
    if (bits > 1) {
      v = v.setBit(bits - 1);
    }
    return v;
  }

  private static BigInteger randEven(Random rnd, int bits) {
    BigInteger v = randBits(rnd, bits).clearBit(0);
    if (bits > 1) {
      v = v.setBit(bits - 1);
    }
    return v;
  }

  private static void randomized() {
    Random rnd = new Random(0x121233EEDL);
    int[] sizes = {64, 128, 192, 256, 512, 1024, 2048, 3072};
    int[] expBits = {1, 7, 63, 64, 65, 129, 300, 1025};
    int cases = 0;
    for (int size : sizes) {
      for (int i = 0; i < 160; i++) {
        BigInteger m = (i & 1) == 0 ? randOdd(rnd, size) : randEven(rnd, size);
        if (m.signum() == 0) {
          m = BigInteger.valueOf(4);
        }
        BigInteger b = randBits(rnd, size + (i % 17) - 8);
        BigInteger e = randBits(rnd, expBits[(i + size) % expBits.length]);
        String tag = "rnd-" + size + "-" + i;
        BigInteger want = b.modPow(e, m);
        Fiber f = fiber();
        check(tag + "-handled", BigNatOps.bigNatPowMod(f, bn(b), bn(e), bn(m)));
        checkBigNat(tag, (ByteArray) f.r[0], want);
        // Boxed legs on a rotating subset (keeps runtime sane).
        if ((cases++ % 6) == 0) {
          Fiber fn = fiber();
          check(tag + "-nat-handled", BigNatOps.naturalPowMod(fn,
              conNatural(b), conNatural(e), conNatural(m), INFO_NS, INFO_NB));
          check(tag + "-nat", naturalOf(fn.r[0]).equals(want));
          BigInteger sb = (i % 3) == 0 ? b.negate() : b;
          Fiber fi = fiber();
          check(tag + "-int-handled", BigNatOps.integerPowMod(fi,
              conInteger(sb), conInteger(e), conInteger(m),
              INFO_IS, INFO_IP, INFO_IN));
          check(tag + "-int", integerOf(fi.r[0]).equals(sb.modPow(e, m)));
        }
      }
    }
    // RSA-shaped moduli (p*q, odd, with the 0x10001 and wide exponents).
    for (int half : new int[] {256, 512}) {
      BigInteger p = BigInteger.probablePrime(half, new Random(0xC0FFEE01L + half));
      BigInteger q = BigInteger.probablePrime(half, new Random(0xC0FFEE02L + half));
      BigInteger n = p.multiply(q);
      for (BigInteger e : new BigInteger[] {
          BigInteger.valueOf(0x10001), randBits(rnd, 2 * half - 3)}) {
        BigInteger b = randBits(rnd, 2 * half - 10);
        String tag = "rsa-" + half;
        BigInteger want = b.modPow(e, n);
        Fiber f = fiber();
        check(tag + "-handled", BigNatOps.bigNatPowMod(f, bn(b), bn(e), bn(n)));
        checkBigNat(tag, (ByteArray) f.r[0], want);
      }
    }
  }

  // ------------------------------------------------------- charge parity

  private static void chargeParity() {
    Info is = linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    Info ip = linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info in = linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info ns = linkedInfo("NS", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info nb = linkedInfo("NB", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    long isBytes = 8L * HeapClosureOps.constructorSizeWords(is);
    long ipBytes = 8L * HeapClosureOps.constructorSizeWords(ip);
    long inBytes = 8L * HeapClosureOps.constructorSizeWords(in);
    long nsBytes = 8L * HeapClosureOps.constructorSizeWords(ns);
    long nbBytes = 8L * HeapClosureOps.constructorSizeWords(nb);
    BigInteger b = BigInteger.valueOf(123456789L);
    BigInteger e = BigInteger.valueOf(65537L);
    BigInteger m = BigInteger.ONE.shiftLeft(1024).subtract(BigInteger.valueOf(159));
    BigInteger want = b.modPow(e, m);
    // BigNat leg installs a ByteArray: no allocation charge.
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check("charge-big", BigNatOps.bigNatPowMod(f, bn(b), bn(e), bn(m)));
    check("charge-big-debit", f.allocCounter.get() == before);
    checkBigNat("charge-big", (ByteArray) f.r[0], want);
    // Word leg installs a Word: no allocation charge.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-word", BigNatOps.bigNatPowModWord(f, bn(b), bn(e), 1_000_000_007L));
    check("charge-word-debit", f.allocCounter.get() == before);
    check("charge-word-val", f.w[0]
        == b.modPow(e, BigInteger.valueOf(1_000_000_007L)).longValue());
    // Boxed legs debit exactly one constructor.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-nat", BigNatOps.naturalPowMod(f, conNatural(b), conNatural(e),
        conNatural(m), ns, nb));
    long debit = before - f.allocCounter.get();
    check("charge-nat-debit",
        debit == (want.bitLength() <= 64 ? nsBytes : nbBytes));
    check("charge-nat-val", naturalOf(f.r[0]).equals(want));
    f = fiber();
    before = f.allocCounter.get();
    check("charge-int", BigNatOps.integerPowMod(f, conInteger(b.negate()),
        conInteger(e), conInteger(m), is, ip, in));
    BigInteger wantNeg = b.negate().modPow(e, m);
    debit = before - f.allocCounter.get();
    check("charge-int-debit", debit
        == (wantNeg.bitLength() <= 63 ? isBytes
            : (wantNeg.signum() > 0 ? ipBytes : inBytes)));
    check("charge-int-val", integerOf(f.r[0]).equals(wantNeg));
    // Refusals debit nothing and leave registers alone.
    f = fiber();
    armSentinels(f);
    before = f.allocCounter.get();
    check("charge-refused", !BigNatOps.naturalPowMod(f, conNatural(b),
        conNatural(e), conNatural(BigInteger.ZERO), ns, nb));
    check("charge-refused-debit", f.allocCounter.get() == before);
    checkUntouched("charge-refused", f);
  }

  // ------------------------------------------------------- RSA throughput

  private static void perf() {
    for (int half : new int[] {512, 1024}) {
      BigInteger p = BigInteger.probablePrime(half, new Random(0xA11CE5L + half));
      BigInteger q = BigInteger.probablePrime(half, new Random(0xB0BB135L + half));
      BigInteger n = p.multiply(q);
      BigInteger e = BigInteger.valueOf(0x10001);
      BigInteger b = new BigInteger(2 * half - 20, new Random(0xBE57ABL + half));
      ByteArray bb = bn(b);
      ByteArray be = bn(e);
      ByteArray bm = bn(n);
      BigInteger want = b.modPow(e, n);
      // Warmup.
      for (int i = 0; i < 5; i++) {
        Fiber f = fiber();
        if (!BigNatOps.bigNatPowMod(f, bb, be, bm)) {
          throw new AssertionError("Wave12BigNatPowModCheck: perf-warmup refused");
        }
      }
      int iters = half == 512 ? 40 : 12;
      long start = System.nanoTime();
      for (int i = 0; i < iters; i++) {
        Fiber f = fiber();
        if (!BigNatOps.bigNatPowMod(f, bb, be, bm)) {
          throw new AssertionError("Wave12BigNatPowModCheck: perf refused");
        }
        if (!BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(want)) {
          throw new AssertionError("Wave12BigNatPowModCheck: perf mismatch");
        }
      }
      long nanos = System.nanoTime() - start;
      double perOp = (double) nanos / iters;
      double ops = 1e9 / perOp;
      System.out.printf("Wave12BigNatPowModCheck: RSA-%d powMod: %.1f ops/sec (%.1f ms/op)%n",
          half * 2, ops, perOp / 1e6);
      checks++;
    }
  }

  public static void main(String[] args) {
    edges();
    karatsuba();
    randomized();
    chargeParity();
    perf();
    System.out.println("Wave12BigNatPowModCheck: " + checks + " checks passed");
  }
}
