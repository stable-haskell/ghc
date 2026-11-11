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
}
