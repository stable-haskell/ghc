// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Focused checks for the W4-2 JVM-native {@code BigNat#} bridge
 * ({@link BigNatOps}): {@code fromBigInteger}/{@code toBigInteger}
 * round-trips, all fifteen workers against a {@link BigInteger} oracle,
 * canonical limb trimming, and the {@code false}-fallback legs (division by
 * zero, {@code Unsafe} underflow) with untouched result registers.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.BigNatBridgePerfCheck}.
 * Prints one deterministic summary line; any failure throws.
 */
public final class BigNatBridgePerfCheck {
  private BigNatBridgePerfCheck() {}

  private static int checks;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("BigNatBridgePerfCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  private static BigInteger jb(ByteArray a) {
    return BigNatOps.toBigInteger(a);
  }

  /** Canonical shape: byte length is whole limbs, zero is empty, top live. */
  private static void checkCanonical(String name, ByteArray a, BigInteger want) {
    check(name + "-bytes", (a.length() & 7) == 0);
    int n = a.length() >>> 3;
    if (want.signum() == 0) {
      check(name + "-zero-empty", n == 0);
    } else {
      check(name + "-top-live", n > 0 && a.readInt64((n - 1) << 3) != 0L);
    }
    check(name, jb(a).equals(want));
  }

  private static void armSentinels(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    f.w[0] = SENTINEL_W;
  }

  private static void checkUntouched(String name, Fiber f) {
    check(name + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(name + "-r1-untouched", f.r[1] == SENTINEL_R2);
    check(name + "-w0-untouched", f.w[0] == SENTINEL_W);
  }

  public static void main(String[] args) {
    List<BigInteger> vals = new ArrayList<>(List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.valueOf(123456789L),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(192).add(BigInteger.valueOf(123456789L))));
    Random rnd = new Random(0xB16B00B5L);
    for (int i = 0; i < 50; i++) {
      BigInteger v = new BigInteger(1 + rnd.nextInt(2048), rnd);
      if (i % 3 == 0) {
        v = v.setBit(rnd.nextInt(2048));
      }
      vals.add(v);
    }

    roundTrip(vals);
    add(vals, rnd);
    addWord(vals, rnd);
    subUnsafe(vals, rnd);
    subWordUnsafe(vals, rnd);
    mul(vals, rnd);
    sqr(vals);
    mulWord(vals, rnd);
    wordDivMod(vals, rnd);
    multiDivMod(vals, rnd);
    gcd(vals, rnd);
    powMod(vals, rnd);
    trimming();
    negatives(rnd);

    System.out.println("BigNatBridgePerfCheck: " + checks + " checks passed");
  }

  private static void roundTrip(List<BigInteger> vals) {
    for (BigInteger v : vals) {
      checkCanonical("roundtrip-" + v.bitLength(), bn(v), v);
    }
  }

  private static void add(List<BigInteger> vals, Random rnd) {
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 7 + 3) % vals.size());
      Fiber f = fiber();
      check("add-handled", BigNatOps.bigNatAdd(f, bn(a), bn(b)));
      checkCanonical("add", (ByteArray) f.r[0], a.add(b));
    }
    // Carry out of the top limb grows the result by exactly one limb.
    BigInteger max64 = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    Fiber f = fiber();
    check("add-carry-handled", BigNatOps.bigNatAdd(f, bn(max64), bn(BigInteger.ONE)));
    ByteArray r = (ByteArray) f.r[0];
    check("add-carry-limbs", r.length() == 16);
    checkCanonical("add-carry", r, BigInteger.ONE.shiftLeft(64));
  }

  private static void addWord(List<BigInteger> vals, Random rnd) {
    long[] words = {0L, 1L, -1L, 5L, Long.MIN_VALUE, rnd.nextLong(), rnd.nextLong()};
    for (BigInteger a : vals) {
      for (long w : words) {
        Fiber f = fiber();
        check("addw-handled", BigNatOps.bigNatAddWord(f, bn(a), w));
        checkCanonical("addw", (ByteArray) f.r[0], a.add(unsigned(w)));
      }
    }
  }

  private static BigInteger unsigned(long w) {
    if (w >= 0L) {
      return BigInteger.valueOf(w);
    }
    byte[] be = new byte[8];
    for (int k = 0; k < 8; k++) {
      be[k] = (byte) (w >>> (56 - 8 * k));
    }
    return new BigInteger(1, be);
  }

  private static void subUnsafe(List<BigInteger> vals, Random rnd) {
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 5 + 1) % vals.size());
      Fiber f = fiber();
      if (a.compareTo(b) >= 0) {
        check("sub-handled", BigNatOps.bigNatSubUnsafe(f, bn(a), bn(b)));
        checkCanonical("sub", (ByteArray) f.r[0], a.subtract(b));
      } else {
        armSentinels(f);
        check("sub-underflow", !BigNatOps.bigNatSubUnsafe(f, bn(a), bn(b)));
        checkUntouched("sub", f);
      }
    }
  }

  private static void subWordUnsafe(List<BigInteger> vals, Random rnd) {
    long[] words = {0L, 1L, -1L, 7L, Long.MIN_VALUE, rnd.nextLong()};
    for (BigInteger a : vals) {
      for (long w : words) {
        BigInteger uw = unsigned(w);
        Fiber f = fiber();
        if (a.compareTo(uw) >= 0) {
          check("subw-handled", BigNatOps.bigNatSubWordUnsafe(f, bn(a), w));
          checkCanonical("subw", (ByteArray) f.r[0], a.subtract(uw));
        } else {
          armSentinels(f);
          check("subw-underflow", !BigNatOps.bigNatSubWordUnsafe(f, bn(a), w));
          checkUntouched("subw", f);
        }
      }
    }
  }

  private static void mul(List<BigInteger> vals, Random rnd) {
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 11 + 5) % vals.size());
      Fiber f = fiber();
      check("mul-handled", BigNatOps.bigNatMul(f, bn(a), bn(b)));
      checkCanonical("mul", (ByteArray) f.r[0], a.multiply(b));
    }
    // Both multiply lanes: 32 limbs stay schoolbook, 33 limbs go BigInteger.
    BigInteger wide32 = BigInteger.ONE.shiftLeft(32 * 64 - 1).add(BigInteger.ONE);
    BigInteger wide33 = BigInteger.ONE.shiftLeft(33 * 64 - 1).add(BigInteger.ONE);
    Fiber f = fiber();
    check("mul-32-handled", BigNatOps.bigNatMul(f, bn(wide32), bn(wide33)));
    checkCanonical("mul-32x33", (ByteArray) f.r[0], wide32.multiply(wide33));
    f = fiber();
    check("mul-max64", BigNatOps.bigNatMul(
        f, bn(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)),
        bn(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE))));
    checkCanonical("mul-max64sq", (ByteArray) f.r[0],
        BigInteger.ONE.shiftLeft(128)
            .subtract(BigInteger.ONE.shiftLeft(65)).add(BigInteger.ONE));
    // Zero times anything (either side) is the empty array.
    f = fiber();
    check("mul-zero", BigNatOps.bigNatMul(f, bn(BigInteger.ZERO), bn(wide33)));
    check("mul-zero-empty", ((ByteArray) f.r[0]).length() == 0);
  }

  private static void sqr(List<BigInteger> vals) {
    for (BigInteger a : vals) {
      Fiber f = fiber();
      check("sqr-handled", BigNatOps.bigNatSqr(f, bn(a)));
      checkCanonical("sqr", (ByteArray) f.r[0], a.multiply(a));
    }
  }

  private static void mulWord(List<BigInteger> vals, Random rnd) {
    long[] words = {0L, 1L, -1L, 3L, rnd.nextLong()};
    for (BigInteger a : vals) {
      for (long w : words) {
        Fiber f = fiber();
        check("mulw-handled", BigNatOps.bigNatMulWord(f, bn(a), w));
        checkCanonical("mulw", (ByteArray) f.r[0], a.multiply(unsigned(w)));
      }
    }
  }

  private static void wordDivMod(List<BigInteger> vals, Random rnd) {
    long[] divisors = {1L, 2L, 7L, -1L, Long.MIN_VALUE, rnd.nextLong() | 1L};
    for (BigInteger a : vals) {
      for (long d : divisors) {
        if (d == 0L) {
          continue;
        }
        BigInteger ud = unsigned(d);
        BigInteger[] qr = a.divideAndRemainder(ud);
        Fiber f = fiber();
        check("quotw-handled", BigNatOps.bigNatQuotWord(f, bn(a), d));
        checkCanonical("quotw", (ByteArray) f.r[0], qr[0]);
        f = fiber();
        check("remw-handled", BigNatOps.bigNatRemWord(f, bn(a), d));
        check("remw", f.w[0] == qr[1].longValue());
        f = fiber();
        check("quotremw-handled", BigNatOps.bigNatQuotRemWord(f, bn(a), d));
        checkCanonical("quotremw-q", (ByteArray) f.r[0], qr[0]);
        check("quotremw-r", f.w[0] == qr[1].longValue());
      }
    }
  }

  private static void multiDivMod(List<BigInteger> vals, Random rnd) {
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 13 + 7) % vals.size());
      if (b.signum() == 0) {
        continue;
      }
      // Exercise both the 1-limb divisor lane and the wide lane.
      BigInteger one = BigInteger.valueOf(1 + (i % 3));
      for (BigInteger divisor : new BigInteger[]{one, b}) {
        BigInteger[] qr = a.divideAndRemainder(divisor);
        Fiber f = fiber();
        check("quot-handled", BigNatOps.bigNatQuot(f, bn(a), bn(divisor)));
        checkCanonical("quot", (ByteArray) f.r[0], qr[0]);
        f = fiber();
        check("rem-handled", BigNatOps.bigNatRem(f, bn(a), bn(divisor)));
        checkCanonical("rem", (ByteArray) f.r[0], qr[1]);
        f = fiber();
        check("quotrem-handled", BigNatOps.bigNatQuotRem(f, bn(a), bn(divisor)));
        checkCanonical("quotrem-q", (ByteArray) f.r[0], qr[0]);
        checkCanonical("quotrem-r", (ByteArray) f.r[1], qr[1]);
      }
    }
  }

  private static void gcd(List<BigInteger> vals, Random rnd) {
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 3 + 2) % vals.size());
      Fiber f = fiber();
      check("gcd-handled", BigNatOps.bigNatGcd(f, bn(a), bn(b)));
      checkCanonical("gcd", (ByteArray) f.r[0], a.gcd(b));
    }
    Fiber f = fiber();
    check("gcd-0-0", BigNatOps.bigNatGcd(f, bn(BigInteger.ZERO), bn(BigInteger.ZERO)));
    check("gcd-0-0-empty", ((ByteArray) f.r[0]).length() == 0);
  }

  private static void powMod(List<BigInteger> vals, Random rnd) {
    for (int i = 0; i < 20; i++) {
      BigInteger b = vals.get(i % vals.size());
      BigInteger e = vals.get((i * 7 + 1) % vals.size());
      BigInteger m = vals.get((i * 3 + 4) % vals.size());
      if (m.signum() == 0) {
        continue;
      }
      Fiber f = fiber();
      check("powmod-handled", BigNatOps.bigNatPowMod(f, bn(b), bn(e), bn(m)));
      checkCanonical("powmod", (ByteArray) f.r[0], b.modPow(e, m));
    }
    Fiber f = fiber();
    check("powmod-m1", BigNatOps.bigNatPowMod(
        f, bn(BigInteger.valueOf(123)), bn(BigInteger.valueOf(456)), bn(BigInteger.ONE)));
    check("powmod-m1-empty", ((ByteArray) f.r[0]).length() == 0);
  }

  private static void trimming() {
    // (2^64 + 5) - (2^64 + 5) is the empty array, never a zero limb.
    BigInteger v = BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5));
    Fiber f = fiber();
    check("trim-sub-handled", BigNatOps.bigNatSubUnsafe(f, bn(v), bn(v)));
    check("trim-sub-empty", ((ByteArray) f.r[0]).length() == 0);
    // (2^64 + 5) - 2^64 is exactly one 8-byte limb.
    f = fiber();
    check("trim-sub-word",
        BigNatOps.bigNatSubUnsafe(f, bn(v), bn(BigInteger.ONE.shiftLeft(64))));
    ByteArray r = (ByteArray) f.r[0];
    check("trim-sub-onelimb", r.length() == 8);
    checkCanonical("trim-sub-val", r, BigInteger.valueOf(5));
    // A zero high word in the quotient (2^64 / (2^64 - 1) = 1) stays 1 limb.
    f = fiber();
    check("trim-quot",
        BigNatOps.bigNatQuotWord(f, bn(BigInteger.ONE.shiftLeft(64)),
            Long.parseUnsignedLong("18446744073709551615")));
    check("trim-quot-onelimb", ((ByteArray) f.r[0]).length() == 8);
  }

  private static void negatives(Random rnd) {
    BigInteger a = new BigInteger(200, rnd);
    // Division by zero (word and BigNat) falls back without touching registers.
    Fiber f = fiber();
    armSentinels(f);
    check("neg-remw-zero", !BigNatOps.bigNatRemWord(f, bn(a), 0L));
    checkUntouched("neg-remw", f);
    f = fiber();
    armSentinels(f);
    check("neg-quotw-zero", !BigNatOps.bigNatQuotWord(f, bn(a), 0L));
    checkUntouched("neg-quotw", f);
    f = fiber();
    armSentinels(f);
    check("neg-quotremw-zero", !BigNatOps.bigNatQuotRemWord(f, bn(a), 0L));
    checkUntouched("neg-quotremw", f);
    ByteArray zero = bn(BigInteger.ZERO);
    f = fiber();
    armSentinels(f);
    check("neg-quot-zero", !BigNatOps.bigNatQuot(f, bn(a), zero));
    checkUntouched("neg-quot", f);
    f = fiber();
    armSentinels(f);
    check("neg-rem-zero", !BigNatOps.bigNatRem(f, bn(a), zero));
    checkUntouched("neg-rem", f);
    f = fiber();
    armSentinels(f);
    check("neg-quotrem-zero", !BigNatOps.bigNatQuotRem(f, bn(a), zero));
    checkUntouched("neg-quotrem", f);
    f = fiber();
    armSentinels(f);
    check("neg-powmod-zero", !BigNatOps.bigNatPowMod(f, bn(a), bn(a), zero));
    checkUntouched("neg-powmod", f);
    // Underflow legs fall back without touching registers.
    BigInteger small = BigInteger.valueOf(42);
    BigInteger big = BigInteger.ONE.shiftLeft(100);
    f = fiber();
    armSentinels(f);
    check("neg-sub", !BigNatOps.bigNatSubUnsafe(f, bn(small), bn(big)));
    checkUntouched("neg-sub", f);
    f = fiber();
    armSentinels(f);
    check("neg-sub-sum", !BigNatOps.bigNatSub(f, bn(small), bn(big)));
    checkUntouched("neg-sub-sum", f);
    f = fiber();
    check("pos-sub-sum", BigNatOps.bigNatSub(f, bn(big), bn(small))
        && f.w[0] == 2L
        && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(big.subtract(small)));
    f = fiber();
    armSentinels(f);
    check("neg-subw", !BigNatOps.bigNatSubWordUnsafe(f, bn(small), -1L));
    checkUntouched("neg-subw", f);
    f = fiber();
    armSentinels(f);
    check("neg-subw-sum", !BigNatOps.bigNatSubWord(f, bn(small), -1L));
    checkUntouched("neg-subw-sum", f);
    f = fiber();
    check("pos-subw-sum", BigNatOps.bigNatSubWord(f, bn(big), 42L)
        && f.w[0] == 2L
        && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(big.subtract(small)));
  }
}
