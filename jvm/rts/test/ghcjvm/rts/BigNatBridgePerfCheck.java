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
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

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
    f.w[1] = SENTINEL_W2;
  }

  private static void checkUntouched(String name, Fiber f) {
    check(name + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(name + "-r1-untouched", f.r[1] == SENTINEL_R2);
    check(name + "-w0-untouched", f.w[0] == SENTINEL_W);
    check(name + "-w1-untouched", f.w[1] == SENTINEL_W2);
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
    // W5-2 boundary limbs: odd bit lengths stress the ragged head chunk of
    // fromBigInteger and the byte reversal of toBigInteger.
    vals.addAll(List.of(
        BigInteger.ONE.shiftLeft(63).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(65).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(129).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(255).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(63 * 64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64 * 64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64 * 64),
        BigInteger.ONE.shiftLeft(64 * 64).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(65 * 64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(65 * 64)));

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
    comparePreds(vals);
    wordPreds(vals, rnd);
    untrimmedComposition();
    isZeroSizeIndex(vals);
    shifts(vals);
    bitwise(vals, rnd);
    wordBitwise(vals, rnd);
    bitInspect(vals);
    fromWord2(rnd);
    gcdWord(vals, rnd);
    powModWord(vals, rnd);
    crossover();
    trimming();
    negatives(rnd);
    integerOps();
    naturalOps();
    indirection();
    showOps();
    chargeProof();
    compareWordSign();
    fromWordTwoInfo();
    negativeIntegerNatural();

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
    // Both lanes stay schoolbook under the 64-limb cap (the 63/64/65-limb
    // crossover itself is pinned by crossover()).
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

  private static void comparePreds(List<BigInteger> vals) {
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 5 + 1) % vals.size());
      int c = a.compareTo(b);
      Fiber f = fiber();
      check("eq-handled", BigNatOps.bigNatEq(f, bn(a), bn(b)));
      check("eq-01", f.w[0] == 0L || f.w[0] == 1L);
      check("eq", (f.w[0] == 1L) == (c == 0));
      f = fiber();
      check("ne-handled", BigNatOps.bigNatNe(f, bn(a), bn(b)));
      check("ne-01", f.w[0] == 0L || f.w[0] == 1L);
      check("ne", (f.w[0] == 1L) == (c != 0));
      f = fiber();
      check("ge-handled", BigNatOps.bigNatGe(f, bn(a), bn(b)));
      check("ge", (f.w[0] == 1L) == (c >= 0));
      f = fiber();
      check("gt-handled", BigNatOps.bigNatGt(f, bn(a), bn(b)));
      check("gt", (f.w[0] == 1L) == (c > 0));
      f = fiber();
      check("le-handled", BigNatOps.bigNatLe(f, bn(a), bn(b)));
      check("le", (f.w[0] == 1L) == (c <= 0));
    }
    // Self-comparison (including zero) is always equal.
    for (BigInteger a : vals) {
      Fiber f = fiber();
      check("eq-self", BigNatOps.bigNatEq(f, bn(a), bn(a)) && f.w[0] == 1L);
      f = fiber();
      check("ne-self", BigNatOps.bigNatNe(f, bn(a), bn(a)) && f.w[0] == 0L);
    }
  }

  private static void wordPreds(List<BigInteger> vals, Random rnd) {
    long[] words = {0L, 1L, 2L, 5L, -1L, Long.MIN_VALUE, rnd.nextLong(), rnd.nextLong()};
    for (BigInteger a : vals) {
      for (long w : words) {
        int c = a.compareTo(unsigned(w));
        Fiber f = fiber();
        check("eqw-handled", BigNatOps.bigNatEqWord(f, bn(a), w));
        check("eqw", (f.w[0] == 1L) == (c == 0));
        f = fiber();
        check("gtw-handled", BigNatOps.bigNatGtWord(f, bn(a), w));
        boolean gt = f.w[0] == 1L;
        check("gtw", gt == (c > 0));
        f = fiber();
        check("lew-handled", BigNatOps.bigNatLeWord(f, bn(a), w));
        // le is the exact complement of gt on every input.
        check("lew", ((f.w[0] == 1L) == (c <= 0)) && ((f.w[0] == 1L) != gt));
      }
    }
  }

  /**
   * P1/P2 composition: feed the untrimmed {@code [0]} produced by
   * {@code bigNatXorWord#} / {@code bigNatAndNotWord#} into the comparison
   * and bitwise workers. The pinned STG compares raw limb counts (no
   * trimming) and preserves limbs on the {@code Or}/{@code Xor}/
   * {@code AndNot} empty-operand legs, so with {@code x = [0]} (1 limb)
   * and {@code y = []} (0 limbs): {@code Eq} is 0, {@code Ne} is 1,
   * {@code Gt}/{@code Ge} are 1, {@code Le} is 0 (and reversed,
   * {@code Gt}/{@code Ge} are 0 and {@code Le} is 1).
   */
  private static void untrimmedComposition() {
    // x = bigNatXorWord#([5], 5) -> [0]; y = bigNatAndNotWord#([5], 5) -> [0].
    Fiber f = fiber();
    check("raw-x-handled", BigNatOps.bigNatXorWord(f, bn(BigInteger.valueOf(5)), 5L));
    ByteArray x = (ByteArray) f.r[0];
    check("raw-x-shape", x.length() == 8 && x.readInt64(0) == 0L);
    f = fiber();
    check("raw-y-handled", BigNatOps.bigNatAndNotWord(f, bn(BigInteger.valueOf(5)), 5L));
    ByteArray y = (ByteArray) f.r[0];
    check("raw-y-shape", y.length() == 8 && y.readInt64(0) == 0L);
    ByteArray e = bn(BigInteger.ZERO);
    check("raw-empty-shape", e.length() == 0);
    ByteArray five = bn(BigInteger.valueOf(5));

    // Raw comparisons against the empty array, both directions.
    record C(String name, ByteArray a, ByteArray b,
        long eq, long ne, long ge, long gt, long le) {}
    for (C c : List.of(
        new C("x-e", x, e, 0L, 1L, 1L, 1L, 0L),
        new C("e-x", e, x, 0L, 1L, 0L, 0L, 1L),
        new C("x-x", x, x, 1L, 0L, 1L, 0L, 1L),
        new C("y-e", y, e, 0L, 1L, 1L, 1L, 0L),
        new C("e-y", e, y, 0L, 1L, 0L, 0L, 1L),
        new C("x-5", x, five, 0L, 1L, 0L, 0L, 1L),
        new C("5-x", five, x, 0L, 1L, 1L, 1L, 0L))) {
      f = fiber();
      check("raw-" + c.name() + "-eq", BigNatOps.bigNatEq(f, c.a(), c.b())
          && f.w[0] == c.eq());
      f = fiber();
      check("raw-" + c.name() + "-ne", BigNatOps.bigNatNe(f, c.a(), c.b())
          && f.w[0] == c.ne());
      f = fiber();
      check("raw-" + c.name() + "-ge", BigNatOps.bigNatGe(f, c.a(), c.b())
          && f.w[0] == c.ge());
      f = fiber();
      check("raw-" + c.name() + "-gt", BigNatOps.bigNatGt(f, c.a(), c.b())
          && f.w[0] == c.gt());
      f = fiber();
      check("raw-" + c.name() + "-le", BigNatOps.bigNatLe(f, c.a(), c.b())
          && f.w[0] == c.le());
    }

    // Word lanes on the untrimmed [0]: EqWord is 0 against 0## (isZero
    // probes the byte size), GtWord is 0, LeWord is its complement.
    for (ByteArray u : List.of(x, y)) {
      f = fiber();
      check("raw-eqw-0", BigNatOps.bigNatEqWord(f, u, 0L) && f.w[0] == 0L);
      f = fiber();
      check("raw-eqw-5", BigNatOps.bigNatEqWord(f, u, 5L) && f.w[0] == 0L);
      f = fiber();
      check("raw-gtw-0", BigNatOps.bigNatGtWord(f, u, 0L) && f.w[0] == 0L);
      f = fiber();
      check("raw-gtw-5", BigNatOps.bigNatGtWord(f, u, 5L) && f.w[0] == 0L);
      f = fiber();
      check("raw-lew-0", BigNatOps.bigNatLeWord(f, u, 0L) && f.w[0] == 1L);
      f = fiber();
      check("raw-lew-5", BigNatOps.bigNatLeWord(f, u, 5L) && f.w[0] == 1L);
    }
    // Canonical controls: EqWord(0, []) is 1, GtWord is 0, LeWord is 1.
    f = fiber();
    check("raw-eqw-empty", BigNatOps.bigNatEqWord(f, e, 0L) && f.w[0] == 1L);
    f = fiber();
    check("raw-gtw-empty", BigNatOps.bigNatGtWord(f, e, 0L) && f.w[0] == 0L);
    f = fiber();
    check("raw-lew-empty", BigNatOps.bigNatLeWord(f, e, 0L) && f.w[0] == 1L);

    // Bitwise lanes preserve raw limbs on the empty-operand legs and trim
    // only where the pinned STG trims.
    record B(String name, ByteArray a, ByteArray b, ByteArray want) {}
    ByteArray empty = new ByteArray(0);
    for (B b : List.of(
        new B("or-x-e", x, e, x),
        new B("or-e-x", e, x, x),
        new B("or-x-x", x, x, x),
        new B("xor-x-e", x, e, x),
        new B("xor-e-x", e, x, x),
        new B("xor-x-x", x, x, empty),
        new B("xor-x-5", x, five, five),
        new B("and-x-e", x, e, empty),
        new B("and-e-x", e, x, empty),
        new B("and-x-x", x, x, empty),
        new B("andnot-x-e", x, e, x),
        new B("andnot-e-x", e, x, empty),
        new B("andnot-x-x", x, x, empty))) {
      f = fiber();
      boolean handled;
      if (b.name().startsWith("or-")) {
        handled = BigNatOps.bigNatOr(f, b.a(), b.b());
      } else if (b.name().startsWith("xor-")) {
        handled = BigNatOps.bigNatXor(f, b.a(), b.b());
      } else if (b.name().startsWith("andnot-")) {
        handled = BigNatOps.bigNatAndNot(f, b.a(), b.b());
      } else {
        handled = BigNatOps.bigNatAnd(f, b.a(), b.b());
      }
      check("raw-" + b.name() + "-handled", handled);
      checkRaw("raw-" + b.name(), (ByteArray) f.r[0], b.want());
    }

    // Predicates observe the raw shape: size counts the [0] limb, isZero
    // probes the byte size.
    f = fiber();
    check("raw-size-x", BigNatOps.bigNatSize(f, x) && f.w[0] == 1L);
    f = fiber();
    check("raw-size-e", BigNatOps.bigNatSize(f, e) && f.w[0] == 0L);
    f = fiber();
    check("raw-iszero-x", BigNatOps.bigNatIsZero(f, x) && f.w[0] == 0L);
    f = fiber();
    check("raw-iszero-e", BigNatOps.bigNatIsZero(f, e) && f.w[0] == 1L);
  }

  private static void isZeroSizeIndex(List<BigInteger> vals) {
    for (BigInteger a : vals) {
      Fiber f = fiber();
      check("iszero-handled", BigNatOps.bigNatIsZero(f, bn(a)));
      check("iszero", (f.w[0] == 1L) == (a.signum() == 0));
      int limbs = a.signum() == 0 ? 0 : (a.bitLength() + 63) / 64;
      f = fiber();
      check("size-handled", BigNatOps.bigNatSize(f, bn(a)));
      check("size", f.w[0] == limbs);
      for (int i = 0; i < limbs; i++) {
        f = fiber();
        check("index-handled", BigNatOps.bigNatIndex(f, bn(a), i));
        long want = a.shiftRight(i * 64).longValue();
        check("index-" + i, f.w[0] == want);
      }
    }
  }

  private static void shifts(List<BigInteger> vals) {
    long[] amounts = {0L, 1L, 63L, 64L, 65L, 127L, 128L, 4096L, 4097L};
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      for (long n : amounts) {
        Fiber f = fiber();
        check("shl-handled", BigNatOps.bigNatShiftL(f, bn(a), n));
        checkCanonical("shl", (ByteArray) f.r[0], a.shiftLeft((int) n));
        f = fiber();
        check("shr-handled", BigNatOps.bigNatShiftR(f, bn(a), n));
        checkCanonical("shr", (ByteArray) f.r[0], a.shiftRight((int) n));
      }
    }
    // Shift past the bit length collapses to the canonical zero.
    Fiber f = fiber();
    check("shr-past-end",
        BigNatOps.bigNatShiftR(f, bn(BigInteger.valueOf(12345)), 100000L)
            && ((ByteArray) f.r[0]).length() == 0);
  }

  private static void bitwise(List<BigInteger> vals, Random rnd) {
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 7 + 3) % vals.size());
      Fiber f = fiber();
      check("or-handled", BigNatOps.bigNatOr(f, bn(a), bn(b)));
      checkCanonical("or", (ByteArray) f.r[0], a.or(b));
      f = fiber();
      check("and-handled", BigNatOps.bigNatAnd(f, bn(a), bn(b)));
      checkCanonical("and", (ByteArray) f.r[0], a.and(b));
      f = fiber();
      check("xor-handled", BigNatOps.bigNatXor(f, bn(a), bn(b)));
      checkCanonical("xor", (ByteArray) f.r[0], a.xor(b));
      f = fiber();
      check("andnot-handled", BigNatOps.bigNatAndNot(f, bn(a), bn(b)));
      checkCanonical("andnot", (ByteArray) f.r[0], a.andNot(b));
    }
  }

  /**
   * Raw (possibly non-canonical) limb comparison: the word-bitwise STG
   * bodies use the untrimmed allocator, so a zeroed limb 0 is kept
   * (single {@code [0]}) and must compare exactly.
   */
  private static void checkRaw(String name, ByteArray got, ByteArray want) {
    check(name + "-bytes", got.length() == want.length());
    int n = got.length() >>> 3;
    boolean same = got.length() == want.length();
    for (int i = 0; same && i < n; i++) {
      same = got.readInt64(i << 3) == want.readInt64(i << 3);
    }
    check(name, same);
  }

  /** Untrimmed copy of {@code av} with limb 0 replaced (STG copy shape). */
  private static ByteArray rawWithLimb0(ByteArray av, long limb0) {
    int n = av.length() >>> 3;
    ByteArray out = new ByteArray(n << 3);
    out.writeInt64(0, limb0);
    for (int i = 1; i < n; i++) {
      out.writeInt64(i << 3, av.readInt64(i << 3));
    }
    return out;
  }

  private static void wordBitwise(List<BigInteger> vals, Random rnd) {
    long[] words = {0L, 1L, 5L, -1L, Long.MIN_VALUE, rnd.nextLong()};
    for (BigInteger a : vals) {
      for (long w : words) {
        ByteArray av = bn(a);
        // bigNatAndWord#: empty -> itself; else single fromWord#(a0 & w).
        Fiber f = fiber();
        check("andw-handled", BigNatOps.bigNatAndWord(f, av, w));
        if (a.signum() == 0) {
          check("andw-empty-same", f.r[0] == av);
        } else {
          checkCanonical("andw", (ByteArray) f.r[0], unsigned(a.longValue() & w));
        }
        // bigNatAndNotWord#: empty -> itself; else untrimmed copy.
        f = fiber();
        check("andnotw-handled", BigNatOps.bigNatAndNotWord(f, av, w));
        if (a.signum() == 0) {
          check("andnotw-empty-same", f.r[0] == av);
        } else {
          checkRaw("andnotw", (ByteArray) f.r[0],
              rawWithLimb0(av, av.readInt64(0) & ~w));
        }
        // bigNatXorWord#: empty -> fromWord# w; w == 0 -> itself; else copy.
        f = fiber();
        check("xorw-handled", BigNatOps.bigNatXorWord(f, av, w));
        if (a.signum() == 0) {
          checkCanonical("xorw-empty", (ByteArray) f.r[0], unsigned(w));
        } else if (w == 0L) {
          check("xorw-zero-same", f.r[0] == av);
        } else {
          checkRaw("xorw", (ByteArray) f.r[0],
              rawWithLimb0(av, av.readInt64(0) ^ w));
        }
      }
    }
    // The untrimmed wart: a single limb cleared by the word op stays [0].
    Fiber f = fiber();
    check("xorw-wart", BigNatOps.bigNatXorWord(f, bn(BigInteger.valueOf(5)), 5L));
    ByteArray r = (ByteArray) f.r[0];
    check("xorw-wart-shape", r.length() == 8 && r.readInt64(0) == 0L);
    f = fiber();
    check("andnotw-wart",
        BigNatOps.bigNatAndNotWord(f, bn(BigInteger.valueOf(5)), -1L));
    r = (ByteArray) f.r[0];
    check("andnotw-wart-shape", r.length() == 8 && r.readInt64(0) == 0L);
  }

  private static void bitInspect(List<BigInteger> vals) {
    for (BigInteger a : vals) {
      int bl = a.bitLength();
      long[] bits = {0L, 1L, 63L, 64L, 65L, 127L,
          Math.max(0, bl - 1), bl, (long) bl + 1, (long) bl + 100, 10000L};
      for (long n : bits) {
        Fiber f = fiber();
        check("testbit-handled", BigNatOps.bigNatTestBit(f, bn(a), n));
        check("testbit", (f.w[0] == 1L) == a.testBit((int) n));
      }
      Fiber f = fiber();
      check("popcount-handled", BigNatOps.bigNatPopCount(f, bn(a)));
      check("popcount", f.w[0] == a.bitCount());
      f = fiber();
      check("ctz-handled", BigNatOps.bigNatCtz(f, bn(a)));
      check("ctz", f.w[0] == (a.signum() == 0 ? 0 : a.getLowestSetBit()));
      f = fiber();
      check("log2-handled", BigNatOps.bigNatLog2(f, bn(a)));
      check("log2", f.w[0] == (a.signum() == 0 ? 0 : a.bitLength() - 1));
    }
  }

  private static void fromWord2(Random rnd) {
    long[] words = {0L, 1L, 2L, 5L, -1L, Long.MIN_VALUE, Long.MAX_VALUE,
        rnd.nextLong(), rnd.nextLong()};
    for (long hi : words) {
      for (long lo : words) {
        BigInteger want = hi == 0L
            ? (lo == 0L ? BigInteger.ZERO : unsigned(lo))
            : unsigned(hi).shiftLeft(64).or(unsigned(lo));
        Fiber f = fiber();
        check("fromword2-handled", BigNatOps.bigNatFromWord2(f, hi, lo));
        checkCanonical("fromword2", (ByteArray) f.r[0], want);
      }
    }
  }

  private static void gcdWord(List<BigInteger> vals, Random rnd) {
    long[] words = {0L, 1L, 2L, 7L, -1L, Long.MIN_VALUE, rnd.nextLong() | 1L};
    for (BigInteger a : vals) {
      for (long w : words) {
        // GHC answers 0 when either side is zero (not Euclid's gcd(a, 0)).
        long want = (a.signum() == 0 || w == 0L) ? 0L
            : a.gcd(unsigned(w)).longValue();
        Fiber f = fiber();
        check("gcdw-handled", BigNatOps.bigNatGcdWord(f, bn(a), w));
        check("gcdw", f.w[0] == want);
      }
    }
  }

  private static void powModWord(List<BigInteger> vals, Random rnd) {
    long[] mods = {1L, 2L, 7L, -1L, Long.MIN_VALUE, rnd.nextLong() | 1L};
    for (int i = 0; i < 20; i++) {
      BigInteger b = vals.get(i % vals.size());
      BigInteger e = vals.get((i * 7 + 1) % vals.size());
      for (long m : mods) {
        // GHC leg order: m == 1 -> 0, e == 0 -> 1, b == 0 -> 0, b == 1 -> 1.
        long want = m == 1L ? 0L
            : e.signum() == 0 ? 1L
            : b.signum() == 0 ? 0L
            : b.equals(BigInteger.ONE) ? 1L
            : b.modPow(e, unsigned(m)).longValue();
        Fiber f = fiber();
        check("powmodw-handled", BigNatOps.bigNatPowModWord(f, bn(b), bn(e), m));
        check("powmodw", f.w[0] == want);
      }
    }
  }

  private static void crossover() {
    // 63/64/65-limb crossover around SCHOOLBOOK_LIMB_CAP (64): carry and
    // borrow chains across the lane switch.
    BigInteger m63 = BigInteger.ONE.shiftLeft(63 * 64).subtract(BigInteger.ONE);
    BigInteger m64 = BigInteger.ONE.shiftLeft(64 * 64).subtract(BigInteger.ONE);
    BigInteger m65 = BigInteger.ONE.shiftLeft(65 * 64).subtract(BigInteger.ONE);
    Fiber f = fiber();
    check("x-mul-64x64", BigNatOps.bigNatMul(f, bn(m64), bn(m64)));
    checkCanonical("x-mul-64x64", (ByteArray) f.r[0], m64.multiply(m64));
    f = fiber();
    check("x-mul-64x65", BigNatOps.bigNatMul(f, bn(m64), bn(m65)));
    checkCanonical("x-mul-64x65", (ByteArray) f.r[0], m64.multiply(m65));
    f = fiber();
    check("x-mul-65x65", BigNatOps.bigNatMul(f, bn(m65), bn(m65)));
    checkCanonical("x-mul-65x65", (ByteArray) f.r[0], m65.multiply(m65));
    f = fiber();
    check("x-sqr-65", BigNatOps.bigNatSqr(f, bn(m65)));
    checkCanonical("x-sqr-65", (ByteArray) f.r[0], m65.multiply(m65));
    // All-ones plus one carries out of the top limb on both lanes.
    f = fiber();
    check("x-add-carry64", BigNatOps.bigNatAdd(f, bn(m64), bn(BigInteger.ONE)));
    checkCanonical("x-add-carry64", (ByteArray) f.r[0], BigInteger.ONE.shiftLeft(64 * 64));
    f = fiber();
    check("x-add-carry65", BigNatOps.bigNatAdd(f, bn(m65), bn(BigInteger.ONE)));
    checkCanonical("x-add-carry65", (ByteArray) f.r[0], BigInteger.ONE.shiftLeft(65 * 64));
    // A power of two minus one borrows down the whole chain.
    f = fiber();
    BigInteger p2 = BigInteger.ONE.shiftLeft(65 * 64);
    check("x-sub-borrow",
        BigNatOps.bigNatSubWordUnsafe(f, bn(p2), 1L));
    checkCanonical("x-sub-borrow", (ByteArray) f.r[0], m65);
    // 63-limb values stay schoolbook; spot-check one product.
    f = fiber();
    check("x-mul-63x63", BigNatOps.bigNatMul(f, bn(m63), bn(m63)));
    checkCanonical("x-mul-63x63", (ByteArray) f.r[0], m63.multiply(m63));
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
    // W5-2 fallbacks: zero modulus, out-of-bounds index, oversized shifts,
    // and a non-canonical all-zero array for ctz leave every register alone.
    f = fiber();
    armSentinels(f);
    check("neg-powmodw-zero", !BigNatOps.bigNatPowModWord(f, bn(a), bn(a), 0L));
    checkUntouched("neg-powmodw", f);
    ByteArray some = bn(new BigInteger(200, rnd));
    int limbs = some.length() >>> 3;
    f = fiber();
    armSentinels(f);
    check("neg-index-neg", !BigNatOps.bigNatIndex(f, some, -1L));
    checkUntouched("neg-index-neg", f);
    f = fiber();
    armSentinels(f);
    check("neg-index-past-end", !BigNatOps.bigNatIndex(f, some, limbs));
    checkUntouched("neg-index-past-end", f);
    f = fiber();
    armSentinels(f);
    check("neg-shl-huge", !BigNatOps.bigNatShiftL(f, some, 0x1_0000_0000L));
    checkUntouched("neg-shl-huge", f);
    f = fiber();
    armSentinels(f);
    check("neg-shl-maxword", !BigNatOps.bigNatShiftL(f, some, -1L));
    checkUntouched("neg-shl-maxword", f);
    f = fiber();
    armSentinels(f);
    check("neg-shr-huge", !BigNatOps.bigNatShiftR(f, some, 0x1_0000_0000L));
    checkUntouched("neg-shr-huge", f);
    f = fiber();
    armSentinels(f);
    check("neg-shr-maxword", !BigNatOps.bigNatShiftR(f, some, -1L));
    checkUntouched("neg-shr-maxword", f);
    // A non-empty array with no live limb is non-canonical: ctz falls back,
    // while the byte-size isZero probe still answers 0.
    ByteArray nonCanonical = new ByteArray(8);
    f = fiber();
    armSentinels(f);
    check("neg-ctz-noncanonical", !BigNatOps.bigNatCtz(f, nonCanonical));
    checkUntouched("neg-ctz-noncanonical", f);
    f = fiber();
    check("pos-iszero-noncanonical",
        BigNatOps.bigNatIsZero(f, nonCanonical) && f.w[0] == 0L);
  }

  // ---------------------------------------------------------- W6-1 fixtures

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_NS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
  private static final Info INFO_NB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_CONS =
      Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info INFO_CHAR = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD});

  private static final Object FALSE_CON = new Con.C0(Info.constructor("False", 1, new byte[0]));
  private static final Object TRUE_CON = new Con.C0(Info.constructor("True", 2, new byte[0]));
  private static final Object LT_CON = new Con.C0(Info.constructor("LT", 1, new byte[0]));
  private static final Object EQ_CON = new Con.C0(Info.constructor("EQ", 2, new byte[0]));
  private static final Object GT_CON = new Con.C0(Info.constructor("GT", 3, new byte[0]));

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w61-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("BigNatBridgePerfCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("BigNatBridgePerfCheck: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

  private static Thunk indirectionTo(Object v) {
    Thunk t = new Thunk(new NeverRun().entry());
    t.publish(v);
    return t;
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
    throw new AssertionError("BigNatBridgePerfCheck: not an Integer: " + o);
  }

  private static BigInteger decodeNatural(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigNatOps.unsignedWordToBigInteger(w.w0);
    }
    if (c instanceof Con.R1 r && c.info.tag == 2 && r.r0 instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("BigNatBridgePerfCheck: not a Natural: " + o);
  }

  private static void checkInteger(String name, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 63) {
      check(name + "-canon-is", c instanceof Con.W1 && c.info.tag == 1);
    } else if (want.signum() > 0) {
      check(name + "-canon-ip", c instanceof Con.R1 && c.info.tag == 2);
      check(name + "-limbs-live", ((ByteArray) c.ref(0)).length() > 0);
    } else {
      check(name + "-canon-in", c instanceof Con.R1 && c.info.tag == 3);
    }
    check(name, decodeInteger(got).equals(want));
  }

  private static void checkNatural(String name, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 64) {
      check(name + "-canon-ns", c instanceof Con.W1 && c.info.tag == 1);
    } else {
      check(name + "-canon-nb", c instanceof Con.R1 && c.info.tag == 2);
    }
    check(name, decodeNatural(got).equals(want));
  }

  private static List<BigInteger> integerVals() {
    BigInteger p63 = BigInteger.ONE.shiftLeft(63);
    return List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(127),
        BigInteger.valueOf(-128),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        p63,
        p63.negate().subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(12345)),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(12345)).negate(),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(5)).negate());
  }

  private static List<BigInteger> naturalVals() {
    BigInteger p64m1 = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    return List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.valueOf(127),
        BigInteger.valueOf(Long.MAX_VALUE),
        p64m1,
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(11)));
  }

  // ---------------------------------------------------------- W6-1 Integer

  private static void integerOps() {
    List<BigInteger> vals = integerVals();
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 7 + 3) % vals.size());
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      Fiber f = fiber();
      check("iadd-handled", BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("iadd", f.r[0], a.add(b));
      f = fiber();
      check("isub-handled", BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("isub", f.r[0], a.subtract(b));
      f = fiber();
      check("imul-handled", BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("imul", f.r[0], a.multiply(b));
      if (b.signum() != 0) {
        BigInteger[] tr = a.divideAndRemainder(b);
        BigInteger q = tr[0];
        BigInteger r = tr[1];
        BigInteger fq = q;
        BigInteger fr = r;
        if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
          fq = q.subtract(BigInteger.ONE);
          fr = r.add(b);
        }
        f = fiber();
        check("iquot-handled", BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("iquot", f.r[0], q);
        f = fiber();
        check("irem-handled", BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("irem", f.r[0], r);
        f = fiber();
        check("idiv-handled", BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("idiv", f.r[0], fq);
        f = fiber();
        check("imod-handled", BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("imod", f.r[0], fr);
        f = fiber();
        check("iquotrem-handled",
            BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("iquotrem-q", f.r[0], q);
        checkInteger("iquotrem-r", f.r[1], r);
        f = fiber();
        check("idivmod-handled",
            BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("idivmod-q", f.r[0], fq);
        checkInteger("idivmod-r", f.r[1], fr);
      }
      f = fiber();
      check("igcd-handled", BigNatOps.integerGcd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("igcd", f.r[0], a.gcd(b));
      BigInteger lcm =
          (a.signum() == 0 || b.signum() == 0)
              ? BigInteger.ZERO
              : a.abs().divide(a.gcd(b)).multiply(b.abs());
      f = fiber();
      check("ilcm-handled", BigNatOps.integerLcm(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("ilcm", f.r[0], lcm);
      f = fiber();
      check("iand-handled", BigNatOps.integerAnd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("iand", f.r[0], a.and(b));
      f = fiber();
      check("ior-handled", BigNatOps.integerOr(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("ior", f.r[0], a.or(b));
      f = fiber();
      check("ixor-handled", BigNatOps.integerXor(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("ixor", f.r[0], a.xor(b));
      int c = a.compareTo(b);
      f = fiber();
      check("ieq-handled", BigNatOps.integerEq(f, ca, cb) && (f.w[0] == 0L || f.w[0] == 1L));
      check("ieq", (f.w[0] == 1L) == (c == 0));
      f = fiber();
      check("ine-handled", BigNatOps.integerNe(f, ca, cb));
      check("ine", (f.w[0] == 1L) == (c != 0));
      f = fiber();
      check("ilt-handled", BigNatOps.integerLt(f, ca, cb));
      check("ilt", (f.w[0] == 1L) == (c < 0));
      f = fiber();
      check("ile-handled", BigNatOps.integerLe(f, ca, cb));
      check("ile", (f.w[0] == 1L) == (c <= 0));
      f = fiber();
      check("igt-handled", BigNatOps.integerGt(f, ca, cb));
      check("igt", (f.w[0] == 1L) == (c > 0));
      f = fiber();
      check("ige-handled", BigNatOps.integerGe(f, ca, cb));
      check("ige", (f.w[0] == 1L) == (c >= 0));
      f = fiber();
      check("ieqb-handled", BigNatOps.integerEqBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("ieqb", f.r[0] == ((c == 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("ineb-handled", BigNatOps.integerNeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("ineb", f.r[0] == ((c != 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("iltb-handled", BigNatOps.integerLtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("iltb", f.r[0] == ((c < 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("ileb-handled", BigNatOps.integerLeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("ileb", f.r[0] == ((c <= 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("igtb-handled", BigNatOps.integerGtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("igtb", f.r[0] == ((c > 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("igeb-handled", BigNatOps.integerGeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("igeb", f.r[0] == ((c >= 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("icmp-handled",
          BigNatOps.integerCompare(f, ca, cb, LT_CON, EQ_CON, GT_CON));
      check("icmp", f.r[0] == (c < 0 ? LT_CON : (c == 0 ? EQ_CON : GT_CON)));
    }
    // MIN_VALUE / -1 overflows 64 bits: quot is IP(2^63), rem is IS(0).
    Fiber f = fiber();
    Object min = conInteger(BigInteger.valueOf(Long.MIN_VALUE));
    Object neg1 = conInteger(BigInteger.ONE.negate());
    check("iquot-min-neg1",
        BigNatOps.integerQuot(f, min, neg1, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("iquot-min-neg1", f.r[0], BigInteger.ONE.shiftLeft(63));
    f = fiber();
    check("irem-min-neg1",
        BigNatOps.integerRem(f, min, neg1, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("irem-min-neg1", f.r[0], BigInteger.ZERO);
    // Unary workers and conversions across every boundary value.
    for (BigInteger a : vals) {
      Object ca = conInteger(a);
      f = fiber();
      check("ineg-handled", BigNatOps.integerNegate(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("ineg", f.r[0], a.negate());
      f = fiber();
      check("iabs-handled", BigNatOps.integerAbs(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("iabs", f.r[0], a.abs());
      f = fiber();
      check("isignum-handled", BigNatOps.integerSignum(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("isignum", f.r[0], BigInteger.valueOf(a.signum()));
      f = fiber();
      check("icompl-handled", BigNatOps.integerComplement(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("icompl", f.r[0], a.not());
      f = fiber();
      check("isqr-handled", BigNatOps.integerSqr(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("isqr", f.r[0], a.multiply(a));
      f = fiber();
      check("itoint-handled", BigNatOps.integerToInt(f, ca));
      check("itoint", f.w[0] == a.longValue());
      f = fiber();
      check("itoword-handled", BigNatOps.integerToWord(f, ca));
      check("itoword", f.w[0] == a.longValue());
    }
    long[] words = {0L, 1L, -1L, 5L, Long.MIN_VALUE, Long.MAX_VALUE,
        0x8000_0000_0000_0000L, 0xFFFF_FFFF_FFFF_FFFFL};
    for (long w : words) {
      BigInteger want = w >= 0L ? BigInteger.valueOf(w) : BigNatOps.unsignedWordToBigInteger(w);
      f = fiber();
      check("ifromword-handled", BigNatOps.integerFromWord(f, w, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("ifromword", f.r[0], want);
    }
    // Shifts, including the 65536 guard edge (65536 works, 65537 falls back).
    for (BigInteger a : vals.subList(0, 8)) {
      Object ca = conInteger(a);
      for (long n : new long[] {0L, 1L, 63L, 64L, 65L, 1000L, 65536L}) {
        f = fiber();
        check("ishl-handled", BigNatOps.integerShiftL(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("ishl", f.r[0], a.shiftLeft((int) n));
        f = fiber();
        check("ishr-handled", BigNatOps.integerShiftR(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("ishr", f.r[0], a.shiftRight((int) n));
      }
      f = fiber();
      armSentinels(f);
      check("ishl-toobig", !BigNatOps.integerShiftL(f, ca, 65537L, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("ishl", f);
      f = fiber();
      armSentinels(f);
      check("ishr-toobig", !BigNatOps.integerShiftR(f, ca, 65537L, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("ishr", f);
    }
    // Boxed BigNat comparisons against an independent oracle.
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i).abs();
      BigInteger b = vals.get((i * 5 + 1) % vals.size()).abs();
      int c = a.compareTo(b);
      f = fiber();
      check("bcmp-handled", BigNatOps.bigNatCompare(f, bn(a), bn(b), LT_CON, EQ_CON, GT_CON));
      check("bcmp", f.r[0] == (c < 0 ? LT_CON : (c == 0 ? EQ_CON : GT_CON)));
      f = fiber();
      check("bcmpw-handled",
          BigNatOps.bigNatCompareWord(f, bn(a), 0x123456789ABCDEFL, LT_CON, EQ_CON, GT_CON));
      int cw = a.compareTo(BigNatOps.unsignedWordToBigInteger(0x123456789ABCDEFL));
      check("bcmpw", f.r[0] == (cw < 0 ? LT_CON : (cw == 0 ? EQ_CON : GT_CON)));
    }
  }

  // ---------------------------------------------------------- W6-1 Natural

  private static void naturalOps() {
    List<BigInteger> vals = naturalVals();
    for (int i = 0; i < vals.size(); i++) {
      BigInteger a = vals.get(i);
      BigInteger b = vals.get((i * 5 + 2) % vals.size());
      Object ca = conNatural(a);
      Object cb = conNatural(b);
      Fiber f = fiber();
      check("nadd-handled", BigNatOps.naturalAdd(f, ca, cb, INFO_NS, INFO_NB));
      checkNatural("nadd", f.r[0], a.add(b));
      f = fiber();
      if (a.compareTo(b) >= 0) {
        check("nsubu-handled", BigNatOps.naturalSubUnsafe(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nsubu", f.r[0], a.subtract(b));
        f = fiber();
        check("nsubt-handled", BigNatOps.naturalSubThrow(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nsubt", f.r[0], a.subtract(b));
      } else {
        armSentinels(f);
        check("nsubu-under", !BigNatOps.naturalSubUnsafe(f, ca, cb, INFO_NS, INFO_NB));
        checkUntouched("nsubu", f);
        f = fiber();
        armSentinels(f);
        check("nsubt-under", !BigNatOps.naturalSubThrow(f, ca, cb, INFO_NS, INFO_NB));
        checkUntouched("nsubt", f);
      }
      f = fiber();
      check("nmul-handled", BigNatOps.naturalMul(f, ca, cb, INFO_NS, INFO_NB));
      checkNatural("nmul", f.r[0], a.multiply(b));
      if (b.signum() != 0) {
        BigInteger[] qr = a.divideAndRemainder(b);
        f = fiber();
        check("nquot-handled", BigNatOps.naturalQuot(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nquot", f.r[0], qr[0]);
        f = fiber();
        check("nrem-handled", BigNatOps.naturalRem(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nrem", f.r[0], qr[1]);
        f = fiber();
        check("nquotrem-handled", BigNatOps.naturalQuotRem(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nquotrem-q", f.r[0], qr[0]);
        checkNatural("nquotrem-r", f.r[1], qr[1]);
      }
      f = fiber();
      check("ngcd-handled", BigNatOps.naturalGcd(f, ca, cb, INFO_NS, INFO_NB));
      checkNatural("ngcd", f.r[0], a.gcd(b));
      BigInteger lcm =
          (a.signum() == 0 || b.signum() == 0)
              ? BigInteger.ZERO
              : a.divide(a.gcd(b)).multiply(b);
      f = fiber();
      check("nlcm-handled", BigNatOps.naturalLcm(f, ca, cb, INFO_NS, INFO_NB));
      checkNatural("nlcm", f.r[0], lcm);
      f = fiber();
      check("nand-handled", BigNatOps.naturalAnd(f, ca, cb, INFO_NS, INFO_NB));
      checkNatural("nand", f.r[0], a.and(b));
      f = fiber();
      check("nor-handled", BigNatOps.naturalOr(f, ca, cb, INFO_NS, INFO_NB));
      checkNatural("nor", f.r[0], a.or(b));
      f = fiber();
      check("nxor-handled", BigNatOps.naturalXor(f, ca, cb, INFO_NS, INFO_NB));
      checkNatural("nxor", f.r[0], a.xor(b));
      int c = a.compareTo(b);
      f = fiber();
      check("neq-handled", BigNatOps.naturalEq(f, ca, cb));
      check("neq", (f.w[0] == 1L) == (c == 0));
      f = fiber();
      check("nne-handled", BigNatOps.naturalNe(f, ca, cb));
      check("nne", (f.w[0] == 1L) == (c != 0));
      f = fiber();
      check("nlt-handled", BigNatOps.naturalLt(f, ca, cb));
      check("nlt", (f.w[0] == 1L) == (c < 0));
      f = fiber();
      check("nle-handled", BigNatOps.naturalLe(f, ca, cb));
      check("nle", (f.w[0] == 1L) == (c <= 0));
      f = fiber();
      check("ngt-handled", BigNatOps.naturalGt(f, ca, cb));
      check("ngt", (f.w[0] == 1L) == (c > 0));
      f = fiber();
      check("nge-handled", BigNatOps.naturalGe(f, ca, cb));
      check("nge", (f.w[0] == 1L) == (c >= 0));
      f = fiber();
      check("neqb-handled", BigNatOps.naturalEqBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("neqb", f.r[0] == ((c == 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("nneb-handled", BigNatOps.naturalNeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("nneb", f.r[0] == ((c != 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("nltb-handled", BigNatOps.naturalLtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("nltb", f.r[0] == ((c < 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("nleb-handled", BigNatOps.naturalLeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("nleb", f.r[0] == ((c <= 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("ngtb-handled", BigNatOps.naturalGtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("ngtb", f.r[0] == ((c > 0) ? TRUE_CON : FALSE_CON));
      f = fiber();
      check("ngeb-handled", BigNatOps.naturalGeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
      check("ngeb", f.r[0] == ((c >= 0) ? TRUE_CON : FALSE_CON));
    }
    // Unsigned high-bit words: NS(-1L) is 2^64 - 1, never -1.
    Fiber f = fiber();
    Object top = conNatural(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    check("ns-top-shape", top instanceof Con.W1 && ((Con.W1) top).w0 == -1L);
    check("ns-top-decode", decodeNatural(top).equals(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
    f = fiber();
    check("ntoword-top", BigNatOps.naturalToWord(f, top) && f.w[0] == -1L);
    f = fiber();
    Object nb = conNatural(BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
    check("ntoword-nb", BigNatOps.naturalToWord(f, nb)
        && f.w[0] == BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)).longValue());
    // naturalFromWord# keeps every 64-bit pattern as NS, high bit included.
    for (long w : new long[] {0L, 1L, -1L, Long.MIN_VALUE, 0x8000_0000_0000_0000L}) {
      f = fiber();
      check("nfromword-handled", BigNatOps.naturalFromWord(f, w, INFO_NS));
      Con c = BigNatOps.unwrapEvaluatedCon(f.r[0]);
      check("nfromword-shape", c instanceof Con.W1 && c.info.tag == 1 && ((Con.W1) c).w0 == w);
    }
    // Unary workers, shifts and conversions across every value.
    for (BigInteger a : vals) {
      Object ca = conNatural(a);
      f = fiber();
      check("nsqr-handled", BigNatOps.naturalSqr(f, ca, INFO_NS, INFO_NB));
      checkNatural("nsqr", f.r[0], a.multiply(a));
      f = fiber();
      check("nsignum-handled", BigNatOps.naturalSignum(f, ca, INFO_NS, INFO_NB));
      checkNatural("nsignum", f.r[0], a.signum() == 0 ? BigInteger.ZERO : BigInteger.ONE);
      f = fiber();
      check("ntoword-handled", BigNatOps.naturalToWord(f, ca));
      check("ntoword", f.w[0] == a.longValue());
      for (long n : new long[] {0L, 1L, 64L, 1000L, 65536L}) {
        f = fiber();
        check("nshl-handled", BigNatOps.naturalShiftL(f, ca, n, INFO_NS, INFO_NB));
        checkNatural("nshl", f.r[0], a.shiftLeft((int) n));
        f = fiber();
        check("nshr-handled", BigNatOps.naturalShiftR(f, ca, n, INFO_NS, INFO_NB));
        checkNatural("nshr", f.r[0], a.shiftRight((int) n));
      }
      f = fiber();
      armSentinels(f);
      check("nshl-toobig", !BigNatOps.naturalShiftL(f, ca, 65537L, INFO_NS, INFO_NB));
      checkUntouched("nshl", f);
    }
  }

  // ------------------------------------------------------ W6-1 indirection

  private static void indirection() {
    // unwrapEvaluatedCon: direct Cons pass through untouched.
    Object is5 = conInteger(BigInteger.valueOf(5));
    check("unwrap-direct", BigNatOps.unwrapEvaluatedCon(is5) == is5);
    check("unwrap-null", BigNatOps.unwrapEvaluatedCon(null) == null);
    check("unwrap-foreign", BigNatOps.unwrapEvaluatedCon("x") == null);
    check("unwrap-bytearray", BigNatOps.unwrapEvaluatedCon(bn(BigInteger.TEN)) == null);
    Object pap = Pap.ofN(Pap.descriptor("w61-p"),
        new Info(null, 0, Abi.FUNCTION, "w61-f", 0, 0, 0, 0, 0, new byte[0]),
        new long[0], new Object[0], new byte[0], 1);
    check("unwrap-pap", BigNatOps.unwrapEvaluatedCon(pap) == null);
    // One- and three-hop INDIRECTION chains resolve without entering.
    Con target = (Con) conInteger(BigInteger.ONE.shiftLeft(100).add(BigInteger.ONE));
    Thunk one = indirectionTo(target);
    check("unwrap-one", BigNatOps.unwrapEvaluatedCon(one) == target);
    Thunk three = indirectionTo(indirectionTo(indirectionTo(target)));
    check("unwrap-three", BigNatOps.unwrapEvaluatedCon(three) == target);
    // A 100-hop chain exceeds the bound and fails closed (terminates).
    // Each link is published while its inner link is still unevaluated:
    // Thunk.publish collapses an already-evaluated (INDIRECTION) payload to
    // WHNF (unwrapWhnfDeep), so publishing outside-in would fold the whole
    // chain to one hop and never exercise the 64-hop bound.
    Thunk[] links = new Thunk[100];
    for (int i = 0; i < links.length; i++) {
      links[i] = unevaluatedThunk();
    }
    for (int i = 0; i < links.length - 1; i++) {
      links[i].publish(links[i + 1]);
    }
    links[links.length - 1].publish(target);
    Object deep = links[0];
    check("unwrap-deep-null", BigNatOps.unwrapEvaluatedCon(deep) == null);
    // A two-thunk cycle terminates instead of looping forever.
    Thunk cycA = unevaluatedThunk();
    Thunk cycB = unevaluatedThunk();
    cycA.publish(cycB);
    cycB.publish(cycA);
    check("unwrap-cycle-null", BigNatOps.unwrapEvaluatedCon(cycA) == null);
    // Workers accept indirection chains for Integer and Natural alike.
    Thunk addArg = indirectionTo(indirectionTo(conInteger(BigInteger.valueOf(40))));
    Fiber f = fiber();
    check("indir-iadd",
        BigNatOps.integerAdd(f, addArg, conInteger(BigInteger.valueOf(2)),
            INFO_IS, INFO_IP, INFO_IN));
    checkInteger("indir-iadd", f.r[0], BigInteger.valueOf(42));
    Thunk natArg = indirectionTo(conNatural(BigInteger.ONE.shiftLeft(70)));
    f = fiber();
    check("indir-nsqr",
        BigNatOps.naturalSqr(f, natArg, INFO_NS, INFO_NB));
    checkNatural("indir-nsqr", f.r[0], BigInteger.ONE.shiftLeft(140));
    // A published RaiseClosure payload is not a Con: fail closed.
    Thunk raiseCell = unevaluatedThunk();
    raiseCell.publishRaise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
    check("unwrap-raise-null", BigNatOps.unwrapEvaluatedCon(raiseCell) == null);
  }

  // ----------------------------------------------------------- W6-1 Show

  /** Read a `(:)`/`C#` spine until the tail sentinel (cap 100000 cells). */
  private static String readChars(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 100000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2) || cell.info.tag != 2) {
        throw new AssertionError("BigNatBridgePerfCheck: not a (:) cell: " + cur);
      }
      Con ch = BigNatOps.unwrapEvaluatedCon(cell.ref(0));
      if (!(ch instanceof Con.W1) || ch.info.tag != 1) {
        throw new AssertionError("BigNatBridgePerfCheck: not a C# cell: " + cell.ref(0));
      }
      sb.append((char) ch.word(0));
      cur = cell.ref(1);
    }
    throw new AssertionError("BigNatBridgePerfCheck: char spine too long");
  }

  private static void showOps() {
    List<BigInteger> nonNeg = List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.valueOf(42),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(12345)),
        BigInteger.ONE.shiftLeft(2000).add(BigInteger.valueOf(7)));
    // integerToString': digits prepended onto an unevaluated tail thunk.
    for (BigInteger v : nonNeg) {
      Thunk tail = unevaluatedThunk();
      Fiber f = fiber();
      check("tostr-handled",
          BigNatOps.integerToString(f, conInteger(v), tail, INFO_CONS, INFO_CHAR));
      check("tostr-digits", readChars(f.r[0], tail).equals(v.toString()));
      check("tostr-tail-unevaluated",
          tail.stateAcquire() == Thunk.UNEVALUATED && tail.payload() == null);
    }
    // Zero renders as the single digit "0" onto the tail.
    Thunk zeroTail = unevaluatedThunk();
    Fiber f = fiber();
    check("tostr-zero",
        BigNatOps.integerToString(f, conInteger(BigInteger.ZERO), zeroTail, INFO_CONS, INFO_CHAR));
    check("tostr-zero-digits", readChars(f.r[0], zeroTail).equals("0"));
    // cshowsPrec2 at p = 0, 6 and 7 over zero/positive/negative/MIN/multi-limb.
    List<BigInteger> showVals = List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.valueOf(987654321),
        BigInteger.ONE.negate(),
        BigInteger.valueOf(-42),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(12345)),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(12345)).negate());
    for (long p : new long[] {0L, 6L, 7L}) {
      for (BigInteger v : showVals) {
        Thunk tail = unevaluatedThunk();
        f = fiber();
        check("shows-handled",
            BigNatOps.cshowsPrec2(f, p, conInteger(v), tail, INFO_CONS, INFO_CHAR));
        String digits = v.abs().toString();
        String want;
        if (v.signum() < 0 && p > 6) {
          want = "(" + "-" + digits + ")" ;
        } else if (v.signum() < 0) {
          want = "-" + digits;
        } else {
          want = digits;
        }
        check("shows-digits-p" + p, readChars(f.r[0], tail).equals(want));
        check("shows-tail-unevaluated-p" + p,
            tail.stateAcquire() == Thunk.UNEVALUATED && tail.payload() == null);
      }
    }
    // Oversized limb arrays (> 2048 bytes) fail closed before formatting.
    BigInteger huge = BigInteger.ONE.shiftLeft(16400);
    f = fiber();
    armSentinels(f);
    check("tostr-huge", !BigNatOps.integerToString(f, conInteger(huge), unevaluatedThunk(),
        INFO_CONS, INFO_CHAR));
    checkUntouched("tostr-huge", f);
    f = fiber();
    armSentinels(f);
    check("shows-huge", !BigNatOps.cshowsPrec2(f, 0L, conInteger(huge), unevaluatedThunk(),
        INFO_CONS, INFO_CHAR));
    checkUntouched("shows-huge", f);
  }

  // ---------------------------------------------------------- W6-1 charging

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

  private static void chargeProof() {
    Info is = linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    Info ip = linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info in = linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info ns = linkedInfo("NS", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info nb = linkedInfo("NB", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info cons = linkedInfo(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF},
        new String[] {"lifted", "lifted"});
    Info ch = linkedInfo("C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    long isBytes = 8L * HeapClosureOps.constructorSizeWords(is);
    long ipBytes = 8L * HeapClosureOps.constructorSizeWords(ip);
    long nbBytes = 8L * HeapClosureOps.constructorSizeWords(nb);
    long consBytes = 8L * HeapClosureOps.constructorSizeWords(cons);
    long chBytes = 8L * HeapClosureOps.constructorSizeWords(ch);
    // One freshly allocated IS Con debits exactly its constructor size.
    Fiber f = fiber();
    Object a = new Con.W1(is, 5L);
    Object b = new Con.W1(is, 7L);
    long before = f.allocCounter.get();
    check("charge-iadd", BigNatOps.integerAdd(f, a, b, is, ip, in));
    check("charge-iadd-debit", before - f.allocCounter.get() == isBytes);
    checkIntegerLinked("charge-iadd", f.r[0], BigInteger.valueOf(12), is, ip, in);
    // An IP result debits the IP constructor size.
    f = fiber();
    Object big = new Con.R1(ip, bn(BigInteger.ONE.shiftLeft(100)));
    before = f.allocCounter.get();
    check("charge-imul", BigNatOps.integerMul(f, big, new Con.W1(is, 2L), is, ip, in));
    check("charge-imul-debit", before - f.allocCounter.get() == ipBytes);
    // naturalFromWord# debits one NS cell; plain infos debit nothing.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-nfromword", BigNatOps.naturalFromWord(f, -1L, ns));
    check("charge-nfromword-debit",
        before - f.allocCounter.get() == 8L * HeapClosureOps.constructorSizeWords(ns));
    f = fiber();
    before = f.allocCounter.get();
    check("nocharge-plain", BigNatOps.integerAdd(f,
        new Con.W1(INFO_IS, 1L), new Con.W1(INFO_IS, 2L), INFO_IS, INFO_IP, INFO_IN));
    check("nocharge-plain-zero", f.allocCounter.get() == before);
    // A three-digit Show prepend debits 3 C# cells plus 3 (:) cells.
    f = fiber();
    Thunk tail = unevaluatedThunk();
    Object n = new Con.W1(is, 123L);
    before = f.allocCounter.get();
    check("charge-tostr", BigNatOps.integerToString(f, n, tail, cons, ch));
    check("charge-tostr-debit", before - f.allocCounter.get() == 3 * (chBytes + consBytes));
    check("charge-tostr-digits", readCharsLinked(f.r[0], tail, cons, ch).equals("123"));
    // An NB Natural result debits the NB constructor size.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-nsqr", BigNatOps.naturalSqr(
        f, new Con.R1(nb, bn(BigInteger.ONE.shiftLeft(70))), ns, nb));
    check("charge-nsqr-debit", before - f.allocCounter.get() == nbBytes);
    // P2-1: semantic-only descriptors (Linker-style: heapInfo() == null but
    // measurable via hasSemanticFieldReps) still charge their full size.
    Info semIS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    Info semIP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info semIN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info semNS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info semNB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info semCons = Info.constructor(":", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
    Info semCH = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    for (Info sem : new Info[] {semIS, semIP, semIN, semNS, semNB, semCons, semCH}) {
      check("charge-semonly-noheap-" + sem.name, sem.heapInfo() == null);
      check("charge-semonly-semrep-" + sem.name, sem.hasSemanticFieldReps());
    }
    check("charge-semonly-legacy-nosem-is", !INFO_IS.hasSemanticFieldReps());
    check("charge-semonly-legacy-nosem-ns", !INFO_NS.hasSemanticFieldReps());
    // A small IS+IS add through semantic-only infos debits one IS cell.
    long semISBytes = 8L * HeapClosureOps.constructorSizeWords(semIS);
    f = fiber();
    before = f.allocCounter.get();
    check("charge-semonly-iadd",
        BigNatOps.integerAdd(f, new Con.W1(semIS, 5L), new Con.W1(semIS, 7L),
            semIS, semIP, semIN));
    check("charge-semonly-iadd-debit", before - f.allocCounter.get() == semISBytes);
    check("charge-semonly-iadd-value", decodeInteger(f.r[0]).equals(BigInteger.valueOf(12)));
    // naturalFromWord# through a semantic-only NS debits one NS cell (16 bytes).
    long semNSBytes = 8L * HeapClosureOps.constructorSizeWords(semNS);
    check("charge-semonly-ns-bytes", semNSBytes == 16L);
    f = fiber();
    before = f.allocCounter.get();
    check("charge-semonly-nfromword", BigNatOps.naturalFromWord(f, 3L, semNS));
    check("charge-semonly-nfromword-debit", before - f.allocCounter.get() == semNSBytes);
    // An IP result through semantic-only infos debits the IP size.
    long semIPBytes = 8L * HeapClosureOps.constructorSizeWords(semIP);
    f = fiber();
    before = f.allocCounter.get();
    check("charge-semonly-imul", BigNatOps.integerMul(f,
        new Con.R1(semIP, bn(BigInteger.ONE.shiftLeft(100))), new Con.W1(semIS, 2L),
        semIS, semIP, semIN));
    check("charge-semonly-imul-debit", before - f.allocCounter.get() == semIPBytes);
    // A Show prepend through semantic-only (:)/C# debits cells plus chars.
    long semConsBytes = 8L * HeapClosureOps.constructorSizeWords(semCons);
    long semCHBytes = 8L * HeapClosureOps.constructorSizeWords(semCH);
    f = fiber();
    Thunk semTail = unevaluatedThunk();
    before = f.allocCounter.get();
    check("charge-semonly-tostr",
        BigNatOps.integerToString(f, new Con.W1(semIS, 42L), semTail, semCons, semCH));
    check("charge-semonly-tostr-debit",
        before - f.allocCounter.get() == 2 * (semCHBytes + semConsBytes));
    // Legacy 3-argument descriptors (no semantic tags) charge nothing.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-semonly-legacy-nfromword", BigNatOps.naturalFromWord(f, 3L, INFO_NS));
    check("charge-semonly-legacy-nfromword-zero", f.allocCounter.get() == before);
    f = fiber();
    Thunk legacyTail = unevaluatedThunk();
    before = f.allocCounter.get();
    check("charge-semonly-legacy-tostr",
        BigNatOps.integerToString(f, new Con.W1(INFO_IS, 42L), legacyTail, INFO_CONS, INFO_CHAR));
    check("charge-semonly-legacy-tostr-zero", f.allocCounter.get() == before);
    check("charge-semonly-legacy-tostr-digits",
        readChars(f.r[0], legacyTail).equals("42"));
  }

  private static void checkIntegerLinked(
      String name, Object got, BigInteger want, Info is, Info ip, Info in) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 63) {
      check(name + "-canon", c instanceof Con.W1 && c.info == is);
    } else if (want.signum() > 0) {
      check(name + "-canon", c instanceof Con.R1 && c.info == ip);
    } else {
      check(name + "-canon", c instanceof Con.R1 && c.info == in);
    }
    check(name, decodeInteger(got).equals(want));
  }

  private static String readCharsLinked(Object list, Object tail, Info cons, Info ch) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 100000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2) || cell.info != cons) {
        throw new AssertionError("BigNatBridgePerfCheck: not a linked (:) cell");
      }
      Con c = BigNatOps.unwrapEvaluatedCon(cell.ref(0));
      if (!(c instanceof Con.W1) || c.info != ch) {
        throw new AssertionError("BigNatBridgePerfCheck: not a linked C# cell");
      }
      sb.append((char) c.word(0));
      cur = cell.ref(1);
    }
    throw new AssertionError("BigNatBridgePerfCheck: char spine too long");
  }

  // --------------------------------------------- W6-1 compare-word signs

  private static void checkCompareWord(String name, ByteArray a, long w, Object want) {
    Fiber f = fiber();
    check(name + "-handled", BigNatOps.bigNatCompareWord(f, a, w, LT_CON, EQ_CON, GT_CON));
    check(name, f.r[0] == want);
  }

  /**
   * P2-2: {@code bigNatCompareWord} sign matrix, including the empty-array
   * boundary (zero matches only {@code 0L}) and multi-limb magnitudes.
   */
  private static void compareWordSign() {
    ByteArray empty = bn(BigInteger.ZERO);
    check("cmpw-empty-canonical", empty.length() == 0);
    ByteArray one = bn(BigInteger.ONE);
    ByteArray maxWord = bn(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    check("cmpw-maxword-limbs", maxWord.length() == 8);
    ByteArray twoLimbs = bn(BigInteger.ONE.shiftLeft(64));
    check("cmpw-twolimbs-limbs", twoLimbs.length() == 16);
    // Empty (zero) against +, -, boundary and unsigned-max words.
    checkCompareWord("cmpw-empty-0", empty, 0L, EQ_CON);
    checkCompareWord("cmpw-empty-1", empty, 1L, LT_CON);
    checkCompareWord("cmpw-empty-neg1", empty, -1L, LT_CON);
    checkCompareWord("cmpw-empty-min", empty, Long.MIN_VALUE, LT_CON);
    checkCompareWord("cmpw-empty-max", empty, Long.MAX_VALUE, LT_CON);
    // Single limbs against 0, self, and unsigned neighbors.
    checkCompareWord("cmpw-one-0", one, 0L, GT_CON);
    checkCompareWord("cmpw-one-1", one, 1L, EQ_CON);
    checkCompareWord("cmpw-one-2", one, 2L, LT_CON);
    checkCompareWord("cmpw-one-neg1", one, -1L, LT_CON);
    checkCompareWord("cmpw-maxword-maxword", maxWord, -1L, EQ_CON);
    checkCompareWord("cmpw-maxword-0", maxWord, 0L, GT_CON);
    checkCompareWord("cmpw-maxword-1", maxWord, 1L, GT_CON);
    checkCompareWord("cmpw-maxword-maxsigned", maxWord, Long.MAX_VALUE, GT_CON);
    // Multi-limb magnitudes exceed every single word, including 2^64 - 1.
    checkCompareWord("cmpw-twolimbs-0", twoLimbs, 0L, GT_CON);
    checkCompareWord("cmpw-twolimbs-neg1", twoLimbs, -1L, GT_CON);
    checkCompareWord("cmpw-twolimbs-maxsigned", twoLimbs, Long.MAX_VALUE, GT_CON);
    ByteArray threeLimbs = bn(BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
    checkCompareWord("cmpw-threelimbs-neg1", threeLimbs, -1L, GT_CON);
    checkCompareWord("cmpw-threelimbs-0", threeLimbs, 0L, GT_CON);
  }

  // --------------------------------------------- W6-1 two-Info fromWord

  /**
   * P2-3: the 2-{@code Info} {@code integerFromWord} overload serves the
   * emitted {@code (Fiber, long, Info, Info)} descriptor; the 3-{@code Info}
   * overload delegates to it. Unsigned words are never negative, so results
   * are {@code IS} below 2^63 and {@code IP} above.
   */
  private static void fromWordTwoInfo() {
    long[] words = {0L, 1L, 5L, -1L, Long.MIN_VALUE, Long.MAX_VALUE,
        0x8000_0000_0000_0000L, 0xFFFF_FFFF_FFFF_FFFFL, 0x123456789ABCDEFL};
    for (long w : words) {
      BigInteger want =
          w >= 0L ? BigInteger.valueOf(w) : BigNatOps.unsignedWordToBigInteger(w);
      Fiber f = fiber();
      check("ifromword2-handled", BigNatOps.integerFromWord(f, w, INFO_IS, INFO_IP));
      checkInteger("ifromword2", f.r[0], want);
      Con c = BigNatOps.unwrapEvaluatedCon(f.r[0]);
      if (w >= 0L) {
        check("ifromword2-is-shape",
            c instanceof Con.W1 && c.info == INFO_IS && ((Con.W1) c).w0 == w);
      } else {
        check("ifromword2-ip-shape", c instanceof Con.R1 && c.info == INFO_IP);
      }
      // The 3-Info overload answers the identical canonical value.
      f = fiber();
      check("ifromword3-handled", BigNatOps.integerFromWord(f, w, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("ifromword3", f.r[0], want);
    }
    // Negative-signed words land in IP with the 2^64 magnitude, never IN.
    Fiber f = fiber();
    check("ifromword2-neg1",
        BigNatOps.integerFromWord(f, -1L, INFO_IS, INFO_IP));
    checkInteger("ifromword2-neg1", f.r[0], BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    f = fiber();
    check("ifromword2-min",
        BigNatOps.integerFromWord(f, Long.MIN_VALUE, INFO_IS, INFO_IP));
    checkInteger("ifromword2-min", f.r[0], BigInteger.ONE.shiftLeft(63));
  }

  // ---------------------------------------------------------- W6-1 negatives

  private static Pap papValue() {
    return Pap.ofN(Pap.descriptor("w61-p"),
        new Info(null, 0, Abi.FUNCTION, "w61-f", 0, 0, 0, 0, 0, new byte[0]),
        new long[0], new Object[0], new byte[0], 1);
  }

  private static Thunk blackholedThunk() {
    // W14-4: the W14-1 `int state` field is gone (multiplexed slot); stage
    // BLACKHOLE through the test-claim hook, which installs the
    // waiter-less contended marker that decodes as BLACKHOLE with no owner.
    Thunk t = unevaluatedThunk();
    if (!t.tryClaimForTest()) {
      throw new AssertionError("BigNatBridgePerfCheck: cannot stage BLACKHOLE");
    }
    return t;
  }

  private static void checkRefused(String name, boolean handled, Fiber f, Object probe) {
    check(name, !handled);
    checkUntouched(name, f);
    if (probe instanceof Thunk t) {
      check(name + "-thunk-unforced",
          t.stateAcquire() == Thunk.UNEVALUATED || t.stateAcquire() == Thunk.BLACKHOLE);
    }
  }

  private static void negativeIntegerNatural() {
    Object is0 = conInteger(BigInteger.ZERO);
    Object is1 = conInteger(BigInteger.ONE);
    Object ns1 = conNatural(BigInteger.ONE);
    // Unevaluated thunks never force: every lifted-argument worker refuses.
    Thunk[] probes = {unevaluatedThunk(), unevaluatedThunk(), unevaluatedThunk()};
    Fiber f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-iadd",
        BigNatOps.integerAdd(f, probes[0], is1, INFO_IS, INFO_IP, INFO_IN), f, probes[0]);
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-iquot",
        BigNatOps.integerQuot(f, is1, probes[1], INFO_IS, INFO_IP, INFO_IN), f, probes[1]);
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-icmp",
        BigNatOps.integerCompare(f, probes[2], is1, LT_CON, EQ_CON, GT_CON), f, probes[2]);
    Thunk teq = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-ieq", BigNatOps.integerEq(f, teq, is1), f, teq);
    Thunk teqb = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-ieqb",
        BigNatOps.integerEqBoxed(f, teqb, is1, FALSE_CON, TRUE_CON), f, teqb);
    Thunk tto = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-itoint", BigNatOps.integerToInt(f, tto), f, tto);
    Thunk tn = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-nadd",
        BigNatOps.naturalAdd(f, tn, ns1, INFO_NS, INFO_NB), f, tn);
    Thunk tnq = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-nquot",
        BigNatOps.naturalQuot(f, ns1, tnq, INFO_NS, INFO_NB), f, tnq);
    Thunk tnt = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-ntoword", BigNatOps.naturalToWord(f, tnt), f, tnt);
    Thunk tst = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-tostr",
        BigNatOps.integerToString(f, tst, unevaluatedThunk(), INFO_CONS, INFO_CHAR), f, tst);
    Thunk tsh = unevaluatedThunk();
    f = fiber();
    armSentinels(f);
    checkRefused("neg-thunk-shows",
        BigNatOps.cshowsPrec2(f, 0L, tsh, unevaluatedThunk(), INFO_CONS, INFO_CHAR), f, tsh);
    // BLACKHOLE thunks and Paps refuse the same way without entering.
    Thunk bh = blackholedThunk();
    f = fiber();
    armSentinels(f);
    check("neg-blackhole", !BigNatOps.integerAdd(f, bh, is1, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-blackhole", f);
    check("neg-blackhole-state", bh.stateAcquire() == Thunk.BLACKHOLE);
    Pap pap = papValue();
    f = fiber();
    armSentinels(f);
    check("neg-pap", !BigNatOps.integerAdd(f, pap, is1, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-pap", f);
    f = fiber();
    armSentinels(f);
    check("neg-pap-natural", !BigNatOps.naturalAdd(f, pap, ns1, INFO_NS, INFO_NB));
    checkUntouched("neg-pap-natural", f);
    // Wrong tags and shapes refuse: W1 carrying tag 2, R1 ByteArray tag 1,
    // empty magnitudes, bare ByteArrays, nulls and foreign objects.
    Object badTag = new Con.W1(Info.constructor("IS?", 2, new byte[] {Abi.REP_INT}), 3L);
    f = fiber();
    armSentinels(f);
    check("neg-badtag", !BigNatOps.integerAdd(f, badTag, is1, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-badtag", f);
    Object badShape = new Con.R1(INFO_IS, bn(BigInteger.TEN));
    f = fiber();
    armSentinels(f);
    check("neg-badshape", !BigNatOps.integerAdd(f, badShape, is1, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-badshape", f);
    Object emptyMag = new Con.R1(INFO_IP, new ByteArray(0));
    f = fiber();
    armSentinels(f);
    check("neg-emptymag", !BigNatOps.integerAdd(f, emptyMag, is1, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-emptymag", f);
    f = fiber();
    armSentinels(f);
    check("neg-bare-array", !BigNatOps.integerAdd(f, bn(BigInteger.TEN), is1,
        INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-bare-array", f);
    f = fiber();
    armSentinels(f);
    check("neg-null", !BigNatOps.integerAdd(f, null, is1, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-null", f);
    // Division and modulo by zero refuse with registers untouched.
    Object zero = conInteger(BigInteger.ZERO);
    Object some = conInteger(BigInteger.valueOf(12345));
    Object nzero = conNatural(BigInteger.ZERO);
    Object nsome = conNatural(BigInteger.valueOf(12345));
    Object[][] divCases = {
        {"neg-iquot-zero", some, zero},
        {"neg-irem-zero", some, zero},
        {"neg-idiv-zero", some, zero},
        {"neg-imod-zero", some, zero},
    };
    for (Object[] c : divCases) {
      f = fiber();
      armSentinels(f);
      String n = (String) c[0];
      boolean handled;
      switch (n) {
        case "neg-iquot-zero" ->
            handled = BigNatOps.integerQuot(f, some, zero, INFO_IS, INFO_IP, INFO_IN);
        case "neg-irem-zero" ->
            handled = BigNatOps.integerRem(f, some, zero, INFO_IS, INFO_IP, INFO_IN);
        case "neg-idiv-zero" ->
            handled = BigNatOps.integerDiv(f, some, zero, INFO_IS, INFO_IP, INFO_IN);
        default ->
            handled = BigNatOps.integerMod(f, some, zero, INFO_IS, INFO_IP, INFO_IN);
      }
      check(n, !handled);
      checkUntouched(n, f);
    }
    f = fiber();
    armSentinels(f);
    check("neg-iquotrem-zero",
        !BigNatOps.integerQuotRem(f, some, zero, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-iquotrem-zero", f);
    f = fiber();
    armSentinels(f);
    check("neg-idivmod-zero",
        !BigNatOps.integerDivMod(f, some, zero, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-idivmod-zero", f);
    f = fiber();
    armSentinels(f);
    check("neg-nquot-zero", !BigNatOps.naturalQuot(f, nsome, nzero, INFO_NS, INFO_NB));
    checkUntouched("neg-nquot-zero", f);
    f = fiber();
    armSentinels(f);
    check("neg-nrem-zero", !BigNatOps.naturalRem(f, nsome, nzero, INFO_NS, INFO_NB));
    checkUntouched("neg-nrem-zero", f);
    f = fiber();
    armSentinels(f);
    check("neg-nquotrem-zero", !BigNatOps.naturalQuotRem(f, nsome, nzero, INFO_NS, INFO_NB));
    checkUntouched("neg-nquotrem-zero", f);
    // Natural subtraction below zero refuses; negative Integers never print.
    Object small = conNatural(BigInteger.valueOf(3));
    Object big = conNatural(BigInteger.valueOf(4));
    f = fiber();
    armSentinels(f);
    check("neg-nsubu", !BigNatOps.naturalSubUnsafe(f, small, big, INFO_NS, INFO_NB));
    checkUntouched("neg-nsubu", f);
    f = fiber();
    armSentinels(f);
    check("neg-nsubt", !BigNatOps.naturalSubThrow(f, small, big, INFO_NS, INFO_NB));
    checkUntouched("neg-nsubt", f);
    f = fiber();
    armSentinels(f);
    check("neg-tostr-isneg", !BigNatOps.integerToString(f,
        conInteger(BigInteger.ONE.negate()), unevaluatedThunk(), INFO_CONS, INFO_CHAR));
    checkUntouched("neg-tostr-isneg", f);
    f = fiber();
    armSentinels(f);
    check("neg-tostr-inneg", !BigNatOps.integerToString(f,
        conInteger(BigInteger.ONE.shiftLeft(70).negate()), unevaluatedThunk(),
        INFO_CONS, INFO_CHAR));
    checkUntouched("neg-tostr-inneg", f);
    // Negative shift counts (huge unsigned words) refuse.
    f = fiber();
    armSentinels(f);
    check("neg-ishl-neg",
        !BigNatOps.integerShiftL(f, some, -1L, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("neg-ishl-neg", f);
    f = fiber();
    armSentinels(f);
    check("neg-nshr-neg", !BigNatOps.naturalShiftR(f, nsome, -2L, INFO_NS, INFO_NB));
    checkUntouched("neg-nshr-neg", f);
  }
}
