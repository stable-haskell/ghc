// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Behavioral check for Note [Bounded synchronous binary entry] in
 * {@link IntegerFastOps#evalBinaryOrNull}: an operand whose raw backing
 * exceeds 1024 limbs declines ({@code null}, registers untouched) on every
 * binary opcode, before any limb scan, kernel, or BigInteger fallback, so
 * the synchronous emitted entry stays bounded and the guest path owns
 * larger operands.
 *
 * <p>INV-QUAL-007 triad: (regression) oversized-effective and oversized-
 * padded backings answered synchronously before the guard on every opcode;
 * (positive) operands at exactly the 1024-limb cap, padded backings within
 * the cap, and small {@code IS} operands still answer with exact
 * {@link BigInteger}-oracle results; (negative) oversized operands on
 * either side, oversized {@code IN}, and oversized operands under
 * non-standard tags decline deterministically with {@code f.r[0]}
 * preserved.
 */
public final class IntegerFastOpsBinaryBoundsCheck {
  private IntegerFastOpsBinaryBoundsCheck() {}

  private static final Info IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
  private static final Info IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final int CAP = 1024;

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

  /** Value 5 under {@code n} limbs of raw backing (mostly high zeros). */
  private static long[] padded(int n) {
    long[] la = new long[n];
    la[0] = 5L;
    return la;
  }

  private static BigInteger decode(Con c) {
    check("decode-evaluated", c != null, "null result");
    if (c.info == IS) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    return c.info == IN ? mag.negate() : mag;
  }

  private static BigInteger ref(int op, BigInteger a, BigInteger b) {
    return switch (op) {
      case IntegerFastOps.ADD -> a.add(b);
      case IntegerFastOps.SUB -> a.subtract(b);
      case IntegerFastOps.MUL -> a.multiply(b);
      case IntegerFastOps.XOR -> a.xor(b);
      case IntegerFastOps.AND -> a.and(b);
      case IntegerFastOps.OR -> a.or(b);
      case IntegerFastOps.QUOT -> a.divide(b);
      case IntegerFastOps.REM -> a.remainder(b);
      case IntegerFastOps.DIV, IntegerFastOps.MOD -> {
        BigInteger[] qr = a.divideAndRemainder(b);
        BigInteger q = qr[0];
        BigInteger r = qr[1];
        if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
          q = q.subtract(BigInteger.ONE);
          r = r.add(b);
        }
        yield op == IntegerFastOps.DIV ? q : r;
      }
      case IntegerFastOps.GCD -> a.gcd(b);
      default -> throw new IllegalArgumentException("op " + op);
    };
  }

  private static final int[] OPS = {
    IntegerFastOps.ADD, IntegerFastOps.SUB, IntegerFastOps.MUL, IntegerFastOps.XOR,
    IntegerFastOps.AND, IntegerFastOps.OR, IntegerFastOps.QUOT, IntegerFastOps.REM,
    IntegerFastOps.DIV, IntegerFastOps.MOD, IntegerFastOps.GCD,
  };

  private static void expectDecline(String label, int op, Object a, Object b) {
    Fiber f = fiber();
    Object sentinel = new Object();
    f.r[0] = sentinel;
    Con got = IntegerFastOps.evalBinaryOrNull(f, op, a, b, IS, IP, IN);
    check(label + "-declines", got == null, "op=" + op + " answered instead of declining");
    check(label + "-r0-preserved", f.r[0] == sentinel, "op=" + op + " clobbered f.r[0]");
  }

  private static void decimalIdentity() {
    Info cons = Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info chr = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD});
    Fiber f = fiber();
    Object suffix = new Object();
    Object marker = new Object();
    f.r[0] = marker;
    Info foreign = Info.constructor("Other", 2, new byte[] {Abi.REP_REF});
    Con bad = wide(new long[] {1L, 1L}, foreign);
    check("same tag is not Integer", !BigNatOps.cshowsPrec2(
        f, 7L, bad, suffix, cons, chr, IS, IP, IN), "foreign tag was rendered");
    check("decline leaves result", f.r[0] == marker, "register clobbered");
    check("thunk-like non-con", !BigNatOps.cshowsPrec2(
        f, 7L, marker, suffix, cons, chr, IS, IP, IN), "non-value was rendered");
    check("linked magnitude", BigNatOps.cshowsPrec2(
        f, 7L, wide(new long[] {1L, 1L}, IP), suffix, cons, chr, IS, IP, IN),
        "canonical IP declined");
    check("linked small", BigNatOps.cshowsPrec2(
        f, 0L, new Con.W1(IS, 7L), suffix, cons, chr, IS, IP, IN), "IS declined");
    check("preserve suffix", f.r[0] instanceof Con.R2 cell && cell.r1 == suffix,
        "a one-digit rendering must retain the original tail");
  }

  public static void main(String[] args) {
    decimalIdentity();
    Con one = new Con.W1(IS, 1L);
    Con zero = new Con.W1(IS, 0L);

    // REGRESSION / NEGATIVE: oversized-effective and oversized-padded
    // operands decline on every opcode, on either side.
    Con oversized = wide(patterned(CAP + 1, 424243L), IP);
    Con oversizedNeg = wide(patterned(CAP + 1, 777L), IN);
    Con paddedOversized = wide(padded(2 * CAP), IP);
    for (int op : OPS) {
      expectDecline("oversized-left", op, oversized, one);
      expectDecline("oversized-right", op, one, oversized);
      expectDecline("padded-left", op, paddedOversized, one);
      expectDecline("padded-right", op, one, paddedOversized);
    }
    expectDecline("oversized-negative", IntegerFastOps.ADD, oversizedNeg, one);
    expectDecline("oversized-negative-gcd", IntegerFastOps.GCD, one, oversizedNeg);
    // Pre-existing declines are unchanged beside the new guard.
    expectDecline("zero-divisor", IntegerFastOps.QUOT, one, zero);
    expectDecline("zero-divisor-mod", IntegerFastOps.MOD, one, zero);

    // NEGATIVE: oversized under non-standard tags declines before the
    // cold BigInteger fallback would run.
    Info ipAlt = Info.constructor("IP", 20, new byte[] {Abi.REP_REF});
    Con altOversized = wide(patterned(CAP + 1, 99L), ipAlt);
    check("oversized-alt-tags-decline",
        IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.ADD, altOversized, one,
            IS, ipAlt, IN) == null,
        "oversized alt-tag operand answered");

    // POSITIVE: exactly at the cap every opcode still answers exactly.
    long[] capLimbs = patterned(CAP, 12345L);
    Con atCap = wide(capLimbs, IP);
    BigInteger atCapVal = BigNatOps.toBigInteger((ByteArray) ((Con.R1) atCap).r0);
    for (int op : OPS) {
      Con got = IntegerFastOps.evalBinaryOrNull(fiber(), op, atCap, one, IS, IP, IN);
      check("at-cap-op-" + op, got != null && decode(got).equals(ref(op, atCapVal, BigInteger.ONE)),
          "op=" + op + " got=" + (got == null ? null : decode(got)));
    }

    // POSITIVE: padded backings within the cap still answer (raw length
    // at or below the cap), and small IS operands are untouched.
    Con paddedAtCap = wide(padded(CAP), IP);
    Con sum = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.ADD, paddedAtCap, one, IS, IP, IN);
    check("padded-at-cap-add", sum != null && decode(sum).equals(BigInteger.valueOf(6)),
        "got=" + (sum == null ? null : decode(sum)));
    Con small = IntegerFastOps.evalBinaryOrNull(
        fiber(), IntegerFastOps.ADD, new Con.W1(IS, 40L), new Con.W1(IS, 2L), IS, IP, IN);
    check("small-is-add", small != null && decode(small).equals(BigInteger.valueOf(42)),
        "got=" + (small == null ? null : decode(small)));

    System.out.println("integer-fastops-binary-bounds ok (" + passed + " checks)");
  }
}
