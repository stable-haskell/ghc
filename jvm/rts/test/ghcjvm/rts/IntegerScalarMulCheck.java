// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Behavioral check for {@link IntegerFastOps#evalMulScalarOrNull}:
 * {@code IS(scalar) * boxed} with the scalar held unboxed must answer
 * exactly what {@link IntegerFastOps#evalBinaryOrNull} answers for
 * {@code MUL} against a test-constructed (uncharged) {@code IS(scalar)}
 * box -- same canonical value (checked against an independent
 * {@link BigInteger} oracle), same alias legs, same allocation charge --
 * while constructing no scalar box itself.
 *
 * <p>INV-QUAL-007 triad: (regression) the critical {@code IS * IS}
 * overflow hit packs the exact 128-bit product, and wide operands at
 * the synchronous limb cap answer while oversized ones decline;
 * (positive) both scalar and boxed signs across the full word domain,
 * evaluated {@code IP}/{@code IN} operands, evaluated thunk
 * indirections, and non-standard descriptor fallbacks; (negative)
 * null, unevaluated, mismatched-class, foreign-descriptor, ragged,
 * zero-magnitude, and oversized boxed shapes, plus missing-descriptor
 * overflow, decline with charges and registers untouched.
 */
public final class IntegerScalarMulCheck {
  private IntegerScalarMulCheck() {}

  private static final Info IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
  private static final Info IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Code DUMMY_CODE = new Code() {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return THUNK_INFO;
    }
  };

  private static final Info THUNK_INFO = Info.thunk(DUMMY_CODE, 0, "scalar-mul-thunk");

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Con wide(long[] limbs, Info info) {
    return new Con.R1(info, ByteArray.wrapWords(limbs, limbs.length << 3));
  }

  private static BigInteger wideValue(long[] limbs, boolean neg) {
    BigInteger mag = BigNatOps.toBigInteger(ByteArray.wrapWords(limbs, limbs.length << 3));
    return neg ? mag.negate() : mag;
  }

  /** Deterministic patterned limbs with a non-zero top limb. */
  private static long[] patterned(int n, long seed) {
    long[] la = new long[n];
    for (int i = 0; i < n; i++) {
      long x = seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29;
      x *= 0xBF58476D1CE4E5B9L;
      la[i] = x | 1L;
    }
    return la;
  }

  private static BigInteger decodeInfo(Con c, Info is, Info ip, Info in) {
    if (c.info == is) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    return c.info == in ? mag.negate() : mag;
  }

  private static BigInteger decode(Con c) {
    return decodeInfo(c, IS, IP, IN);
  }

  private static void checkCanonical(String label, Con c, BigInteger expected) {
    check(label + "-nonnull", c != null, "null result for " + expected);
    if (expected.bitLength() <= 63) {
      check(label + "-shape-is", c instanceof Con.W1 && c.info == IS,
          "fitting result must pack as IS, got info=" + (c == null ? null : c.info));
    } else {
      check(label + "-shape-wide", c instanceof Con.R1 && (c.info == IP || c.info == IN),
          "wide result must pack as IP/IN");
      ByteArray ba = (ByteArray) ((Con.R1) c).r0;
      check(label + "-shape-trimmed",
          ba.length() > 0 && (ba.length() & 7) == 0 && ba.readInt64(ba.length() - 8) != 0L,
          "wide backing must be trimmed whole limbs");
      check(label + "-shape-sign", (c.info == IP) == (expected.signum() > 0),
          "IP/IN tag must match the value sign");
    }
    check(label + "-value", decode(c).equals(expected),
        "got=" + decode(c) + " want=" + expected);
  }

  private static long chargeDelta(Fiber f, long before) {
    return before - AllocationCounterOps.readCurrent(f);
  }

  /**
   * Differential core: scalar entry vs the binary entry on an uncharged
   * test-built {@code IS(scalar)} box, plus the BigInteger oracle, charge
   * equality, and register preservation on both fibers.
   */
  private static void expectMul(String label, long scalar, Object boxed, BigInteger boxedVal) {
    BigInteger expected = BigInteger.valueOf(scalar).multiply(boxedVal);

    Fiber fs = fiber();
    Object sentinelS = new Object();
    fs.r[0] = sentinelS;
    long beforeS = AllocationCounterOps.readCurrent(fs);
    Con got = IntegerFastOps.evalMulScalarOrNull(fs, scalar, boxed, IS, IP, IN);
    long chargeS = chargeDelta(fs, beforeS);
    check(label + "-scalar-r0", fs.r[0] == sentinelS, "scalar entry clobbered f.r[0]");
    checkCanonical(label + "-scalar", got, expected);

    Fiber fb = fiber();
    Object sentinelB = new Object();
    fb.r[0] = sentinelB;
    long beforeB = AllocationCounterOps.readCurrent(fb);
    Con want = IntegerFastOps.evalBinaryOrNull(
        fb, IntegerFastOps.MUL, new Con.W1(IS, scalar), boxed, IS, IP, IN);
    long chargeB = chargeDelta(fb, beforeB);
    check(label + "-binary-r0", fb.r[0] == sentinelB, "binary entry clobbered f.r[0]");
    checkCanonical(label + "-binary", want, expected);
    check(label + "-charge-parity", chargeS == chargeB,
        "scalar charge=" + chargeS + " binary charge=" + chargeB + " scalar=" + scalar);
  }

  private static void expectDecline(
      String label, long scalar, Object boxed, Info is, Info ip, Info in) {
    Fiber f = fiber();
    Object sentinel = new Object();
    f.r[0] = sentinel;
    long before = AllocationCounterOps.readCurrent(f);
    Con got = IntegerFastOps.evalMulScalarOrNull(f, scalar, boxed, is, ip, in);
    check(label + "-declines", got == null, "scalar=" + scalar + " answered instead of declining");
    check(label + "-charge-untouched", chargeDelta(f, before) == 0L, "decline charged");
    check(label + "-r0-preserved", f.r[0] == sentinel, "decline clobbered f.r[0]");
  }

  private static void expectDecline(String label, long scalar, Object boxed) {
    expectDecline(label, scalar, boxed, IS, IP, IN);
  }

  private static Thunk evaluated(Object value) {
    Thunk t = new Thunk(THUNK_INFO);
    t.publish(value);
    return t;
  }

  public static void main(String[] args) {
    // CRITICAL REGRESSION / POSITIVE: IS * IS across the full word
    // domain, including overflows that must pack the exact 128-bit
    // product (2^63, 2^64, 2^126 magnitudes) in both sign combinations.
    long[] scalars = {
      0L, 1L, -1L, 2L, -2L, 3L, -3L,
      Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1L,
      1L << 32, -(1L << 32), 3037000500L, -3037000500L, 1L << 62, -(1L << 62),
    };
    long[] smalls = {
      0L, 1L, -1L, 2L, -2L, Long.MAX_VALUE, Long.MIN_VALUE,
      Long.MIN_VALUE + 1L, 1L << 32, -1234567890123L,
    };
    for (long s : scalars) {
      for (long v : smalls) {
        expectMul("is-is-" + s + "-x-" + v, s, new Con.W1(IS, v), BigInteger.valueOf(v));
      }
    }

    // POSITIVE: evaluated IP/IN operands in both signs, from a
    // single-limb 2^63 through the 4096-bit benchmark width to the cap.
    long[][] wideLimbs = {
      {5L},
      {Long.MIN_VALUE},
      {0L, 1L},
      {Long.MAX_VALUE, Long.MAX_VALUE},
      patterned(3, 424243L),
      patterned(64, 777L),
      patterned(1024, 12345L),
    };
    long[] wideScalars = {
      0L, 1L, -1L, 2L, -2L, 3L, -3L, 8L, -8L,
      Long.MAX_VALUE, Long.MIN_VALUE, 1L << 62, -(1L << 62),
    };
    for (int w = 0; w < wideLimbs.length; w++) {
      for (boolean neg : new boolean[] {false, true}) {
        Con boxed = wide(wideLimbs[w], neg ? IN : IP);
        BigInteger val = wideValue(wideLimbs[w], neg);
        for (long s : wideScalars) {
          expectMul("wide" + w + (neg ? "-in-" : "-ip-") + s, s, boxed, val);
        }
      }
    }

    // POSITIVE: padded backing inside the cap (raw 1024 limbs, value 5).
    long[] padded = new long[1024];
    padded[0] = 5L;
    expectMul("padded-at-cap", -2L, wide(padded, IP), BigInteger.valueOf(5));

    // POSITIVE: evaluated thunk indirections (single and double hop)
    // resolve exactly like the binary entry.
    Con thunkLeaf = wide(new long[] {9L, 1L}, IP);
    expectMul("thunk-wide", 3L, evaluated(thunkLeaf), wideValue(new long[] {9L, 1L}, false));
    expectMul("thunk-thunk-is", -4L, evaluated(evaluated(new Con.W1(IS, 11L))),
        BigInteger.valueOf(11));

    // ALIASES: scalar +1 returns a canonical boxed operand itself with
    // no charge; scalar -1 shares the backing under the opposite tag.
    Con canonIP = wide(new long[] {0L, 1L}, IP);
    Fiber fa = fiber();
    long beforeA = AllocationCounterOps.readCurrent(fa);
    Con aliased = IntegerFastOps.evalMulScalarOrNull(fa, 1L, canonIP, IS, IP, IN);
    check("alias-plus-one-identity", aliased == canonIP, "+1 must alias the canonical operand");
    check("alias-plus-one-charge", chargeDelta(fa, beforeA) == 0L, "+1 alias must not charge");

    Con canonIN = wide(patterned(3, 99L), IN);
    check("alias-plus-one-in",
        IntegerFastOps.evalMulScalarOrNull(fiber(), 1L, canonIN, IS, IP, IN) == canonIN,
        "+1 must alias a canonical IN operand");

    Con nonCanon = wide(new long[] {5L}, IP);
    Con recanon = IntegerFastOps.evalMulScalarOrNull(fiber(), 1L, nonCanon, IS, IP, IN);
    check("noncanonical-plus-one-fresh", recanon != null && recanon != nonCanon,
        "+1 on a non-canonical operand must pack a fresh result");
    checkCanonical("noncanonical-plus-one", recanon, BigInteger.valueOf(5));

    Con negSrc = wide(patterned(3, 31337L), IP);
    Con negated = IntegerFastOps.evalMulScalarOrNull(fiber(), -1L, negSrc, IS, IP, IN);
    check("neg-one-fresh-con", negated != null && negated != negSrc,
        "-1 must allocate the flipped constructor");
    check("neg-one-shares-backing",
        negated.info == IN && ((Con.R1) negated).r0 == ((Con.R1) negSrc).r0,
        "-1 must share the immutable backing under IN");

    // ALIASES (boxed unit): IP(1) times any scalar answers the scalar
    // itself with no charge, matching the binary alias leg; IN(1)
    // times a scalar answers its negation through the general pack.
    Fiber fu = fiber();
    long beforeU = AllocationCounterOps.readCurrent(fu);
    Con unitAns = IntegerFastOps.evalMulScalarOrNull(fu, Long.MIN_VALUE, wide(new long[] {1L}, IP), IS, IP, IN);
    check("boxed-unit-value", decode(unitAns).equals(BigInteger.valueOf(Long.MIN_VALUE)),
        "got=" + decode(unitAns));
    check("boxed-unit-charge", chargeDelta(fu, beforeU) == 0L, "boxed +1 unit must not charge");
    expectMul("boxed-neg-unit", 5L, wide(new long[] {1L}, IN), BigInteger.valueOf(-1));
    expectMul("boxed-neg-unit-min", Long.MIN_VALUE, wide(new long[] {1L}, IN), BigInteger.valueOf(-1));

    // POSITIVE: non-standard descriptors take the BigInteger fallback
    // with identical value and charge to the binary entry.
    Info isAlt = Info.constructor("IS", 20, new byte[] {Abi.REP_WORD});
    Info ipAlt = Info.constructor("IP", 21, new byte[] {Abi.REP_REF});
    Info inAlt = Info.constructor("IN", 22, new byte[] {Abi.REP_REF});
    Con altBoxed = wide(new long[] {Long.MIN_VALUE, 7L}, ipAlt);
    Fiber falt = fiber();
    long beforeAlt = AllocationCounterOps.readCurrent(falt);
    Con altGot = IntegerFastOps.evalMulScalarOrNull(falt, -3L, altBoxed, isAlt, ipAlt, inAlt);
    long altCharge = chargeDelta(falt, beforeAlt);
    Fiber faltB = fiber();
    long beforeAltB = AllocationCounterOps.readCurrent(faltB);
    Con altWant = IntegerFastOps.evalBinaryOrNull(
        faltB, IntegerFastOps.MUL, new Con.W1(isAlt, -3L), altBoxed, isAlt, ipAlt, inAlt);
    check("alt-tags-value",
        altGot != null && altWant != null
            && decodeInfo(altGot, isAlt, ipAlt, inAlt).equals(decodeInfo(altWant, isAlt, ipAlt, inAlt))
            && decodeInfo(altGot, isAlt, ipAlt, inAlt)
                .equals(BigInteger.valueOf(-3).multiply(wideValue(new long[] {Long.MIN_VALUE, 7L}, false))),
        "alt-tag scalar product diverged");
    check("alt-tags-charge", altCharge == chargeDelta(faltB, beforeAltB),
        "alt-tag charges diverged");

    // NEGATIVE: malformed or unsupported boxed shapes decline with no
    // charge and no register write.
    expectDecline("neg-null-boxed", 3L, null);
    expectDecline("neg-plain-object", 3L, "not-a-con");
    expectDecline("neg-unevaluated-thunk", 3L, new Thunk(THUNK_INFO));
    expectDecline("neg-w1-with-ip-info", 3L, new Con.W1(IP, 5L));
    expectDecline("neg-r1-with-is-info", 3L, wide(new long[] {5L}, IS));
    expectDecline("neg-r1-nonbytearray", 3L, new Con.R1(IP, "limbs"));
    expectDecline("neg-wide-zero-magnitude", 3L, wide(new long[] {0L, 0L}, IP));
    expectDecline("neg-wide-ragged", 3L, new Con.R1(IP, new ByteArray(12)));
    Info foreign = Info.constructor("Foreign", 2, new byte[] {Abi.REP_REF});
    expectDecline("neg-foreign-wide", 3L, wide(new long[] {5L, 1L}, foreign));
    Info foreignSmall = Info.constructor("Foreign", 1, new byte[] {Abi.REP_WORD});
    expectDecline("neg-foreign-is", 3L, new Con.W1(foreignSmall, 5L));
    expectDecline("neg-oversized", 3L, wide(patterned(1025, 5150L), IP));
    long[] paddedOver = new long[1025];
    paddedOver[0] = 5L;
    expectDecline("neg-padded-oversized", -2L, wide(paddedOver, IN));
    expectDecline("neg-overflow-no-ip-info", Long.MAX_VALUE, new Con.W1(IS, 2L), IS, null, IN);
    expectDecline("neg-no-is-info", 3L, wide(new long[] {5L}, IP), null, IP, IN);

    System.out.println("integer-scalar-mul ok (" + passed + " checks)");
  }
}
