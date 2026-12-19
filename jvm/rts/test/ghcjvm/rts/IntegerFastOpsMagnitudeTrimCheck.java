// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * Behavioral check for Note [Trim without a magnitude loan] in
 * {@link IntegerFastOps}: operand certification trims the raw backing
 * read-only (unpinned words scan, else a top-down {@code readInt64} scan)
 * instead of fetching a magnitude copy just to count effective limbs.
 *
 * <p>INV-QUAL-007 triad: (regression) padded, canonical, and pinned wide
 * operands answer with exact oracle values through the binary and GCD
 * entries, and operand backings are byte-identical afterwards (the trim
 * mutates nothing, borrows no alias); (positive) pinned multi-limb,
 * negative padded, and at-cap shapes exercise both trim lanes end to
 * end; (negative) all-zero, ragged, empty, and non-{@code ByteArray}
 * wide payloads decline with {@code f.r[0]} preserved, as do zero
 * divisors and over-cap GCD pairs whose trimmed counts the new lanes
 * measure.
 */
public final class IntegerFastOpsMagnitudeTrimCheck {
  private IntegerFastOpsMagnitudeTrimCheck() {}

  private static final Info IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
  private static final Info IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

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

  private static Con pinnedWide(long[] limbs, Info info) {
    ByteArray ba = new ByteArray(limbs.length << 3, true);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(info, ba);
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

  private static BigInteger magnitude(Con c) {
    return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
  }

  private static BigInteger decode(Con c) {
    check("decode-evaluated", c != null, "null result");
    if (c.info == IS) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    BigInteger mag = magnitude(c);
    return c.info == IN ? mag.negate() : mag;
  }

  private static void expectBinary(String label, int op, Object a, Object b, BigInteger want) {
    Con got = IntegerFastOps.evalBinaryOrNull(fiber(), op, a, b, IS, IP, IN);
    check(label, got != null && decode(got).equals(want),
        "got=" + (got == null ? null : decode(got)) + " want=" + want);
  }

  private static void expectDecline(String label, Con got, Fiber f, Object sentinel) {
    check(label + "-declines", got == null, "answered instead of declining");
    check(label + "-r0-preserved", f.r[0] == sentinel, "clobbered f.r[0]");
  }

  public static void main(String[] args) {
    Con one = new Con.W1(IS, 1L);
    Con zero = new Con.W1(IS, 0L);

    // REGRESSION: padded backings trim to their effective value and answer
    // exactly, on either lane (unpinned here), for both signs.
    long[] paddedFive = new long[64];
    paddedFive[0] = 5L;
    long[] paddedFiveBefore = paddedFive.clone();
    expectBinary("padded-ip-add", IntegerFastOps.ADD, wide(paddedFive, IP),
        new Con.W1(IS, 37L), BigInteger.valueOf(42));
    check("padded-backing-unmutated", Arrays.equals(paddedFive, paddedFiveBefore),
        "the trim mutated the operand backing");
    expectBinary("padded-in-add", IntegerFastOps.ADD, wide(paddedFive, IN),
        new Con.W1(IS, 5L), BigInteger.ZERO);
    long[] twoPow64Plus5 = new long[8];
    twoPow64Plus5[0] = 5L;
    twoPow64Plus5[1] = 1L;
    BigInteger bigValue = BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5));
    expectBinary("padded-multi-mul", IntegerFastOps.MUL, wide(twoPow64Plus5, IP),
        new Con.W1(IS, 3L), bigValue.multiply(BigInteger.valueOf(3)));

    // POSITIVE: pinned backings take the readInt64 top-scan trim lane and
    // still answer exactly, including a pinned multi-limb divisor leg.
    long[] pinnedLimbs = {5L, 1L, 0L, 0L};
    Con pinnedBig = pinnedWide(pinnedLimbs, IP);
    expectBinary("pinned-ip-add", IntegerFastOps.ADD, pinnedBig, one,
        bigValue.add(BigInteger.ONE));
    long[] pinnedSeven = new long[300];
    pinnedSeven[0] = 7L;
    expectBinary("pinned-padded-sub", IntegerFastOps.SUB, pinnedWide(pinnedSeven, IP),
        new Con.W1(IS, 10L), BigInteger.valueOf(-3));
    long[] pinnedNegLimbs = {9L, 0L, 0L, 1L};
    Con pinnedNeg = pinnedWide(pinnedNegLimbs, IN);
    BigInteger negWant = magnitude(pinnedNeg).negate().add(BigInteger.valueOf(9));
    expectBinary("pinned-in-add", IntegerFastOps.ADD, pinnedNeg,
        new Con.W1(IS, 9L), negWant);
    long[] pinnedDividend = {100L, 0L, 7L};
    Con pinnedDiv = pinnedWide(pinnedDividend, IP);
    expectBinary("pinned-quot", IntegerFastOps.QUOT, pinnedDiv,
        new Con.W1(IS, 10L), magnitude(pinnedDiv).divide(BigInteger.TEN));
    for (int i = 0; i < pinnedLimbs.length; i++) {
      check("pinned-backing-unmutated-" + i,
          ((ByteArray) ((Con.R1) pinnedBig).r0).readInt64(i << 3) == pinnedLimbs[i],
          "pinned limb " + i + " changed");
    }

    // POSITIVE: at-cap trimmed counts still answer through the GCD entry.
    Con atCap = wide(patterned(1024, 12345L), IP);
    Con gcdUnit = IntegerFastOps.evalGcdOrNull(fiber(), atCap, one, IS, IP, IN);
    check("gcd-at-cap-unit", gcdUnit != null && decode(gcdUnit).equals(BigInteger.ONE),
        "got=" + (gcdUnit == null ? null : decode(gcdUnit)));

    // NEGATIVE: shapes whose trimmed count the certification must refuse.
    Con allZero = wide(new long[] {0L, 0L, 0L}, IP);
    Con allZeroNeg = wide(new long[] {0L}, IN);
    Con ragged = new Con.R1(IP, new ByteArray(12));
    Con emptyBa = new Con.R1(IP, new ByteArray(0));
    Con foreignPayload = new Con.R1(IP, new Object());
    Object[][] declines = {
      {"all-zero-ip", allZero, one},
      {"all-zero-in", one, allZeroNeg},
      {"ragged", ragged, one},
      {"empty", emptyBa, one},
      {"foreign-payload", foreignPayload, one},
      {"non-con", new Object(), one},
    };
    for (Object[] row : declines) {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(
          f, IntegerFastOps.ADD, row[1], row[2], IS, IP, IN);
      expectDecline((String) row[0], got, f, sentinel);
    }
    {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(
          f, IntegerFastOps.QUOT, one, zero, IS, IP, IN);
      expectDecline("zero-divisor", got, f, sentinel);
    }

    // NEGATIVE: over-cap trimmed GCD pairs decline (both trim lanes),
    // with registers untouched, instead of running the unbounded chain.
    Con overCapA = wide(patterned(1025, 424243L), IP);
    Con overCapB = wide(patterned(1025, 777L), IP);
    {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalGcdOrNull(f, overCapA, overCapB, IS, IP, IN);
      expectDecline("gcd-over-cap-unpinned", got, f, sentinel);
    }
    {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalGcdOrNull(f,
          pinnedWide(patterned(1025, 31337L), IP),
          pinnedWide(patterned(1025, 999L), IP), IS, IP, IN);
      expectDecline("gcd-over-cap-pinned", got, f, sentinel);
    }

    System.out.println("integer-fastops-magnitude-trim ok (" + passed + " checks)");
  }
}
