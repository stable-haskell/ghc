// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Wave 33F Pillar 1: synchronous pure-Java fast paths for evaluated
 * {@code Integer} values ({@code IS}/{@code IP}/{@code IN}).
 *
 * <p>Every entry point unwraps its arguments with {@link
 * BigNatOps#unwrapEvaluatedCon} and declines ({@code null}/{@code false}/
 * {@code Integer#MIN_VALUE}) unless every argument is an evaluated {@code
 * IS}, {@code IP}, or {@code IN} constructor matching the given {@link Info}
 * identities. A decline tells the compiler's {@code emitIntegerCallSite}
 * medium path to fall back to the normal imported call, preserving exact
 * lazy forcing order and {@code DivideByZero} semantics. In particular a
 * zero divisor ({@code IS 0}) always declines so the standard {@code
 * divZeroError} imported call runs.
 *
 * <p>Canonical packing goes through {@link BigNatOps#packInteger} (shared
 * {@code -128..255} cache, exact {@link AllocationCharge}); the few
 * single-constructor flips that need no {@link BigInteger} build the result
 * with {@link Con#make} and charge exactly one constructor via {@link
 * AllocationCharge#chargeAfterSuccess}. Returning an existing input {@link
 * Con} charges nothing and allocates nothing.
 *
 * <p>Opcode numbering mirrors {@code ghcjvm.compiler.IntegerCallSiteIntrinsic}
 * (the RTS cannot depend on the compiler): binary {@code ADD=0}, {@code
 * SUB=1}, {@code MUL=2}, {@code XOR=3}, {@code AND=4}, {@code OR=5}, {@code
 * QUOT=6}, {@code REM=7}, {@code DIV=8}, {@code MOD=9}; conversion {@code
 * TO_INT=30}, {@code TO_WORD=31}; unary (compiler-local) {@code negate=0},
 * {@code abs=1}, {@code signum=2}; pair {@code integerQuotRem#=0},
 * {@code integerDivMod#=1}.
 */
public final class IntegerFastOps {
  private IntegerFastOps() {}

  /** Binary opcodes (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int ADD = 0;
  public static final int SUB = 1;
  public static final int MUL = 2;
  public static final int XOR = 3;
  public static final int AND = 4;
  public static final int OR = 5;
  public static final int QUOT = 6;
  public static final int REM = 7;
  public static final int DIV = 8;
  public static final int MOD = 9;

  /** Conversion opcodes (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int TO_INT = 30;
  public static final int TO_WORD = 31;

  /** Unary opcodes (mirror {@code Codegen.integerUnaryOp}). */
  public static final int NEGATE = 0;
  public static final int ABS = 1;
  public static final int SIGNUM = 2;

  /** Pair opcodes (mirror {@code Codegen.integerPairOp}). */
  public static final int QUOT_REM = 0;
  public static final int DIV_MOD = 1;

  /** An evaluated {@code Integer} operand: sign plus unsigned magnitude. */
  private static final class View {
    /** -1, 0, or 1. */
    final int sign;
    /** Canonical input constructor (for zero-copy success legs). */
    final Con con;
    /** Exact value (null only for the zero-copy legs that never read it). */
    final BigInteger value;
    /** Limb array for {@code IP}/{@code IN} (null for {@code IS}). */
    final ByteArray limbs;

    View(int sign, Con con, BigInteger value, ByteArray limbs) {
      this.sign = sign;
      this.con = con;
      this.value = value;
      this.limbs = limbs;
    }
  }

  /**
   * Classified view of one evaluated {@code Integer}, or {@code null} for
   * every shape {@link BigNatOps#unwrapEvaluatedCon} cannot certify (a
   * {@link Thunk}, a {@link Pap}, or a constructor of another type). Never
   * forces: an unevaluated argument declines.
   */
  private static View view(Object obj, Info isInfo, Info ipInfo, Info inInfo) {
    Con c = BigNatOps.unwrapEvaluatedCon(obj);
    if (c == null || c.info == null) {
      return null;
    }
    if (c.info == isInfo) {
      if (!(c instanceof Con.W1)) {
        return null;
      }
      long w = c.word(0);
      int sign = Long.signum(w);
      return new View(sign, c, BigInteger.valueOf(w), null);
    }
    if (c.info == ipInfo || c.info == inInfo) {
      if (!(c instanceof Con.R1)) {
        return null;
      }
      Object payload = c.ref(0);
      if (!(payload instanceof ByteArray ba)) {
        return null;
      }
      if (ba.length() == 0 || (ba.length() & 7) != 0) {
        return null;
      }
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (mag.signum() == 0) {
        return null;
      }
      boolean neg = c.info == inInfo;
      return new View(neg ? -1 : 1, c, neg ? mag.negate() : mag, ba);
    }
    return null;
  }

  /**
   * Evaluated {@code Integer} binary operator, or {@code null} to run the
   * normal imported call. {@code QUOT}/{@code REM} truncate toward zero;
   * {@code DIV}/{@code MOD} floor toward negative infinity (the {@code
   * r.signum()}/{@code bb.signum()} correction, never Java's truncating
   * {@code divide}/{@code remainder} alone). A zero divisor declines so
   * {@code divZeroError} runs.
   */
  public static Con evalBinaryOrNull(
      Fiber f, int binOp, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    View va = view(a, isInfo, ipInfo, inInfo);
    View vb = view(b, isInfo, ipInfo, inInfo);
    if (va == null || vb == null) {
      return null;
    }
    if (vb.sign == 0 && (binOp == QUOT || binOp == REM || binOp == DIV || binOp == MOD)) {
      return null;
    }
    // Fast special case for the carry-overflow shape: a non-negative small
    // dividend under a single-limb positive divisor (0 <= a < 2^63 <= b)
    // has quotient 0 and remainder a with zero allocation.
    if ((binOp == QUOT || binOp == DIV) && va.sign >= 0 && vb.con != null
        && vb.con.info == ipInfo && va.limbs == null) {
      return BigNatOps.boxIS(f, 0L, isInfo);
    }
    if ((binOp == REM || binOp == MOD) && va.sign >= 0 && vb.con != null
        && vb.con.info == ipInfo && va.limbs == null) {
      return va.con;
    }
    BigInteger ba = va.value;
    BigInteger bb = vb.value;
    BigInteger r;
    switch (binOp) {
      case ADD -> r = ba.add(bb);
      case SUB -> r = ba.subtract(bb);
      case MUL -> r = ba.multiply(bb);
      case XOR -> r = ba.xor(bb);
      case AND -> r = ba.and(bb);
      case OR -> r = ba.or(bb);
      case QUOT -> r = ba.divide(bb);
      case REM -> r = ba.remainder(bb);
      case DIV, MOD -> {
        BigInteger[] qr = ba.divideAndRemainder(bb);
        BigInteger q = qr[0];
        BigInteger rem = qr[1];
        if (rem.signum() != 0 && ((rem.signum() < 0) != (bb.signum() < 0))) {
          q = q.subtract(BigInteger.ONE);
          rem = rem.add(bb);
        }
        r = binOp == DIV ? q : rem;
      }
      default -> {
        return null;
      }
    }
    return BigNatOps.packInteger(f, r, isInfo, ipInfo, inInfo);
  }

  /**
   * Evaluated {@code integerQuotRem#} ({@code pairOp == 0}, truncating) or
   * {@code integerDivMod#} ({@code pairOp == 1}, flooring). On success packs
   * both results, writes {@code f.r[0] = q} and {@code f.r[1] = r}, and
   * returns {@code true}; the caller reads them with {@code f.takeR}. Any
   * unevaluated argument or zero divisor returns {@code false} with the
   * registers untouched.
   */
  public static boolean evalPairToScratch(
      Fiber f, int pairOp, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    View va = view(a, isInfo, ipInfo, inInfo);
    View vb = view(b, isInfo, ipInfo, inInfo);
    if (va == null || vb == null || vb.sign == 0) {
      return false;
    }
    BigInteger q;
    BigInteger r;
    if (pairOp == QUOT_REM) {
      BigInteger[] qr = va.value.divideAndRemainder(vb.value);
      q = qr[0];
      r = qr[1];
    } else if (pairOp == DIV_MOD) {
      BigInteger[] qr = va.value.divideAndRemainder(vb.value);
      q = qr[0];
      r = qr[1];
      if (r.signum() != 0 && ((r.signum() < 0) != (vb.value.signum() < 0))) {
        q = q.subtract(BigInteger.ONE);
        r = r.add(vb.value);
      }
    } else {
      return false;
    }
    f.r[0] = BigNatOps.packInteger(f, q, isInfo, ipInfo, inInfo);
    f.r[1] = BigNatOps.packInteger(f, r, isInfo, ipInfo, inInfo);
    return true;
  }

  /**
   * Three-way comparison of two evaluated {@code Integer} values, or {@code
   * Integer.MIN_VALUE} when either side is not an evaluated {@code IS}/
   * {@code IP}/{@code IN}. Sign differences decide in O(1) without touching
   * limbs; same-sign {@code IS} values compare as signed longs, same-sign
   * {@code IP} values compare raw limbs unsigned, same-sign {@code IN}
   * values compare raw limbs reversed, and a small value of the lesser
   * magnitude class ({@code IS} under {@code IP}, {@code IN} under {@code
   * IS} for negatives) decides by class alone.
   */
  public static int evalCompare(Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    View va = view(a, isInfo, ipInfo, inInfo);
    View vb = view(b, isInfo, ipInfo, inInfo);
    if (va == null || vb == null) {
      return Integer.MIN_VALUE;
    }
    if (va.sign != vb.sign) {
      return Integer.compare(va.sign, vb.sign);
    }
    if (va.sign == 0) {
      return 0;
    }
    boolean aSmall = va.limbs == null;
    boolean bSmall = vb.limbs == null;
    if (aSmall && bSmall) {
      return Long.compare(va.value.longValue(), vb.value.longValue());
    }
    if (aSmall != bSmall) {
      // Same non-zero sign, different magnitude classes: the small class
      // is closer to zero (|IS| < 2^63 <= |IP| = |IN|).
      return va.sign > 0 ? (aSmall ? -1 : 1) : (aSmall ? 1 : -1);
    }
    int cmp = BigNatOps.compareRawLimbs(va.limbs, vb.limbs);
    return va.sign > 0 ? cmp : -cmp;
  }

  /**
   * Evaluated {@code integerToWord#} ({@code cnvOp == 31}) and {@code
   * integerToInt#} ({@code cnvOp == 30}): identical low-64-bit
   * two's-complement truncation. {@code IS} reads the word; {@code IP}
   * reads the low limb ({@code 0} when empty); {@code IN} negates the low
   * limb ({@code 0} when empty). Writes {@code f.w[0]} and returns {@code
   * true}, or {@code false} when unevaluated.
   */
  public static boolean evalToWord(
      Fiber f, int cnvOp, Object a, Info isInfo, Info ipInfo, Info inInfo) {
    if (cnvOp != TO_INT && cnvOp != TO_WORD) {
      return false;
    }
    View v = view(a, isInfo, ipInfo, inInfo);
    if (v == null) {
      return false;
    }
    long w;
    if (v.limbs == null) {
      w = v.value.longValue();
    } else {
      long lo = BigNatOps.nLimbs(v.limbs) > 0 ? BigNatOps.limbsDirect(v.limbs)[0] : 0L;
      w = v.sign < 0 ? -lo : lo;
    }
    f.w[0] = w;
    return true;
  }

  /**
   * Evaluated {@code integerNegate} ({@code unaOp == 0}), {@code
   * integerAbs} ({@code 1}), {@code integerSignum} ({@code 2}), or {@code
   * null} to run the normal imported call. Limb-backed legs need no {@link
   * BigInteger}: negation flips the constructor, absolute value of a
   * positive value returns the input unchanged, and signum boxes {@code
   * +/-1}. {@code IS(Long.MIN_VALUE)} negation/absolute packs {@code
   * 2^63} via {@link BigNatOps#packInteger}.
   */
  public static Con evalUnaryOrNull(
      Fiber f, int unaOp, Object a, Info isInfo, Info ipInfo, Info inInfo) {
    View v = view(a, isInfo, ipInfo, inInfo);
    if (v == null) {
      return null;
    }
    if (unaOp == SIGNUM) {
      return BigNatOps.boxIS(f, v.sign, isInfo);
    }
    if (unaOp == NEGATE) {
      if (v.limbs == null) {
        long w = v.value.longValue();
        if (w == Long.MIN_VALUE) {
          return BigNatOps.packInteger(f, BigInteger.ONE.shiftLeft(63), isInfo, ipInfo, inInfo);
        }
        return BigNatOps.boxIS(f, -w, isInfo);
      }
      if (v.sign > 0 && isExactlyTwoPow63(v.limbs)) {
        // -2^63 is IS-representable (Long.MIN_VALUE): keep the canonical
        // small form instead of a non-canonical single-limb IN.
        return BigNatOps.boxIS(f, Long.MIN_VALUE, isInfo);
      }
      Info flipped = v.sign > 0 ? inInfo : ipInfo;
      Con out = Con.make(flipped, Con.EMPTY_WORDS, new Object[] {v.limbs});
      AllocationCharge.chargeAfterSuccess(f, 24L);
      return out;
    }
    if (unaOp == ABS) {
      if (v.sign >= 0) {
        return v.con;
      }
      if (v.limbs == null) {
        long w = v.value.longValue();
        if (w == Long.MIN_VALUE) {
          return BigNatOps.packInteger(f, BigInteger.ONE.shiftLeft(63), isInfo, ipInfo, inInfo);
        }
        return BigNatOps.boxIS(f, -w, isInfo);
      }
      Con out = Con.make(ipInfo, Con.EMPTY_WORDS, new Object[] {v.limbs});
      AllocationCharge.chargeAfterSuccess(f, 24L);
      return out;
    }
    return null;
  }

  /** True when the limb array holds exactly the magnitude 2^63. */
  private static boolean isExactlyTwoPow63(ByteArray limbs) {
    return BigNatOps.nLimbs(limbs) == 1 && BigNatOps.limbsDirect(limbs)[0] == Long.MIN_VALUE;
  }

  /**
   * Infallible {@code integerFromWord#}: non-negative words box as {@code
   * IS}; words with the high bit set (unsigned {@code >= 2^63}) pack a
   * single limb as {@code IP}.
   */
  public static Con evalFromWord(Fiber f, long w, Info isInfo, Info ipInfo) {
    if (w >= 0) {
      return BigNatOps.boxIS(f, w, isInfo);
    }
    ByteArray ba = BigNatOps.pack(new long[] {w}, 1);
    AllocationCharge.chargeAfterSuccess(f, 48L);
    return Con.make(ipInfo, Con.EMPTY_WORDS, new Object[] {ba});
  }
}
