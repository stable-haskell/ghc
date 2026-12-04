// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * B2 {@code integer-divmod} verification: regression, positive (+), and
 * negative (-) coverage for the fused word-divisor and shape-routed
 * division dispatch (see Note [B2 fused word-divisor and shape-routed
 * division dispatch] in {@link BigNatOps}).
 *
 * <p>Regression pins the exact defect found while fusing the lanes: the
 * first single-word-divisor pair cut applied the flooring adjustment on the
 * truncating path whenever the signs differed (quotient one too low,
 * remainder on the wrong side of the divisor). The minimal reproducer is
 * {@code (-2^63 - 5) `quotRem` 3}; the full Slot 5 corpus pair below failed
 * the same way before the fix.
 *
 * <p>Positive (+) checks run every entry ({@code integerQuotRem},
 * {@code integerDivMod}, the four singles, the {@code *Direct} register
 * helpers, and the {@link IntegerFastOps} pair/single lanes) against {@code
 * BigInteger#divideAndRemainder} over random and structured widths {@code
 * 1..512} in all four sign quadrants, verifying reconstruction ({@code q *
 * d + r == n}), the remainder bound, the sign laws, canonical packs, input
 * immutability, and the divide-then-derive contract.
 *
 * <p>Negative (-) checks verify division by zero (small and wide, every
 * sign) fails closed with registers untouched across all entries, and that
 * malformed backings (zero-effective limbs, short byte length, padded
 * magnitudes) refuse or repack canonically without hangs or silent
 * corruption.
 */
public final class PerfIntegerDivModB2Check {
  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static int checks;

  private static void check(boolean cond, String message) {
    if (!cond) {
      throw new AssertionError("PerfIntegerDivModB2Check: " + message);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Con conInteger(BigInteger v) {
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
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return c.info.tag == 2 ? mag : mag.negate();
    }
    throw new AssertionError("PerfIntegerDivModB2Check: undecodable " + o);
  }

  private static boolean isCanonical(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1) {
      return true;
    }
    if (!(c instanceof Con.R1 r) || !(r.r0 instanceof ByteArray ba)) {
      return false;
    }
    if ((ba.length() & 7) != 0 || ba.length() == 0) {
      return false;
    }
    return ba.readInt64(ba.length() - 8) != 0L;
  }

  private static void checkPairLaws(BigInteger n, BigInteger d,
      BigInteger q, BigInteger r, boolean floor) {
    check(q.multiply(d).add(r).equals(n), "reconstruct n=" + n + " d=" + d);
    if (!r.equals(BigInteger.ZERO)) {
      check(r.abs().compareTo(d.abs()) < 0, "bound n=" + n + " d=" + d);
      if (floor) {
        check((r.signum() > 0) == (d.signum() > 0), "floor-sign n=" + n + " d=" + d);
      } else {
        check((r.signum() > 0) == (n.signum() > 0), "trunc-sign n=" + n + " d=" + d);
      }
    }
  }

  private static void checkQuotRem(BigInteger n, BigInteger d) {
    BigInteger[] tq = n.divideAndRemainder(d);
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    BigInteger beforeN = decodeInteger(cn);
    BigInteger beforeD = decodeInteger(cd);
    Fiber f = fiber();
    check(BigNatOps.integerQuotRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN),
        "quotrem-runs n=" + n + " d=" + d);
    BigInteger q = decodeInteger(f.r[0]);
    BigInteger r = decodeInteger(f.r[1]);
    check(q.equals(tq[0]), "quotrem-q n=" + n + " d=" + d + " got=" + q);
    check(r.equals(tq[1]), "quotrem-r n=" + n + " d=" + d + " got=" + r);
    checkPairLaws(n, d, q, r, false);
    check(isCanonical(f.r[0]), "quotrem-q-canonical n=" + n + " d=" + d);
    check(isCanonical(f.r[1]), "quotrem-r-canonical n=" + n + " d=" + d);
    check(decodeInteger(cn).equals(beforeN), "quotrem-immutable-n n=" + n + " d=" + d);
    check(decodeInteger(cd).equals(beforeD), "quotrem-immutable-d n=" + n + " d=" + d);
    if (n.abs().compareTo(d.abs()) < 0 && n.signum() != 0 && isCanonical(cn)
        && !(cn instanceof Con.W1)) {
      // Wide alias legs return the dividend itself (small words box fresh).
      check(f.r[1] == cn, "quotrem-alias n=" + n + " d=" + d);
    }
  }

  private static void checkDivMod(BigInteger n, BigInteger d) {
    BigInteger[] tq = n.divideAndRemainder(d);
    BigInteger fq = tq[0];
    BigInteger fm = tq[1];
    if (!fm.equals(BigInteger.ZERO) && ((fm.signum() > 0) != (d.signum() > 0))) {
      fq = fq.subtract(BigInteger.ONE);
      fm = fm.add(d);
    }
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    // Derive path: quotRem first, then divMod on the exact same pair.
    Fiber f = fiber();
    check(BigNatOps.integerQuotRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN),
        "divmod-qr-runs n=" + n + " d=" + d);
    check(BigNatOps.integerDivMod(f, cn, cd, INFO_IS, INFO_IP, INFO_IN),
        "divmod-runs n=" + n + " d=" + d);
    BigInteger q = decodeInteger(f.r[0]);
    BigInteger r = decodeInteger(f.r[1]);
    check(q.equals(fq), "divmod-q n=" + n + " d=" + d + " got=" + q);
    check(r.equals(fm), "divmod-r n=" + n + " d=" + d + " got=" + r);
    checkPairLaws(n, d, q, r, true);
    check(isCanonical(f.r[0]), "divmod-q-canonical n=" + n + " d=" + d);
    check(isCanonical(f.r[1]), "divmod-r-canonical n=" + n + " d=" + d);
  }

  private static void checkSingles(BigInteger n, BigInteger d) {
    BigInteger[] tq = n.divideAndRemainder(d);
    BigInteger fq = tq[0];
    BigInteger fm = tq[1];
    if (!fm.equals(BigInteger.ZERO) && ((fm.signum() > 0) != (d.signum() > 0))) {
      fq = fq.subtract(BigInteger.ONE);
      fm = fm.add(d);
    }
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    Fiber f = fiber();
    check(BigNatOps.integerQuot(f, cn, cd, INFO_IS, INFO_IP, INFO_IN), "quot-runs");
    check(decodeInteger(f.r[0]).equals(tq[0]), "quot n=" + n + " d=" + d);
    check(BigNatOps.integerRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN), "rem-runs");
    check(decodeInteger(f.r[0]).equals(tq[1]), "rem n=" + n + " d=" + d);
    check(BigNatOps.integerDiv(f, cn, cd, INFO_IS, INFO_IP, INFO_IN), "div-runs");
    check(decodeInteger(f.r[0]).equals(fq), "div n=" + n + " d=" + d);
    check(BigNatOps.integerMod(f, cn, cd, INFO_IS, INFO_IP, INFO_IN), "mod-runs");
    check(decodeInteger(f.r[0]).equals(fm), "mod n=" + n + " d=" + d);
  }

  private static void checkDirect(BigInteger n, BigInteger d) {
    BigInteger[] tq = n.divideAndRemainder(d);
    BigInteger fq = tq[0];
    BigInteger fm = tq[1];
    if (!fm.equals(BigInteger.ZERO) && ((fm.signum() > 0) != (d.signum() > 0))) {
      fq = fq.subtract(BigInteger.ONE);
      fm = fm.add(d);
    }
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    Fiber f = fiber();
    UnboxedRet.RetRR qr = BigNatOps.integerQuotRemDirect(f, cn, cd);
    check(qr != null, "direct-qr-runs n=" + n + " d=" + d);
    check(decodeInteger(qr.r0).equals(tq[0]), "direct-qr-q n=" + n + " d=" + d);
    check(decodeInteger(qr.r1).equals(tq[1]), "direct-qr-r n=" + n + " d=" + d);
    UnboxedRet.RetRR dm = BigNatOps.integerDivModDirect(f, cn, cd);
    check(dm != null, "direct-dm-runs n=" + n + " d=" + d);
    check(decodeInteger(dm.r0).equals(fq), "direct-dm-q n=" + n + " d=" + d);
    check(decodeInteger(dm.r1).equals(fm), "direct-dm-r n=" + n + " d=" + d);
  }

  private static void checkFastOps(BigInteger n, BigInteger d) {
    BigInteger[] tq = n.divideAndRemainder(d);
    BigInteger fq = tq[0];
    BigInteger fm = tq[1];
    if (!fm.equals(BigInteger.ZERO) && ((fm.signum() > 0) != (d.signum() > 0))) {
      fq = fq.subtract(BigInteger.ONE);
      fm = fm.add(d);
    }
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    Fiber f = fiber();
    check(IntegerFastOps.evalPairToScratch(f, 0, cn, cd, INFO_IS, INFO_IP, INFO_IN),
        "fastops-qr-runs n=" + n + " d=" + d);
    check(decodeInteger(f.r[0]).equals(tq[0]), "fastops-qr-q n=" + n + " d=" + d);
    check(decodeInteger(f.r[1]).equals(tq[1]), "fastops-qr-r n=" + n + " d=" + d);
    check(IntegerFastOps.evalPairToScratch(f, 1, cn, cd, INFO_IS, INFO_IP, INFO_IN),
        "fastops-dm-runs n=" + n + " d=" + d);
    check(decodeInteger(f.r[0]).equals(fq), "fastops-dm-q n=" + n + " d=" + d);
    check(decodeInteger(f.r[1]).equals(fm), "fastops-dm-r n=" + n + " d=" + d);
    Con q1 = IntegerFastOps.evalBinaryOrNull(
        f, IntegerFastOps.QUOT, cn, cd, INFO_IS, INFO_IP, INFO_IN);
    check(q1 != null && decodeInteger(q1).equals(tq[0]), "fastops-quot n=" + n);
    Con r1 = IntegerFastOps.evalBinaryOrNull(
        f, IntegerFastOps.REM, cn, cd, INFO_IS, INFO_IP, INFO_IN);
    check(r1 != null && decodeInteger(r1).equals(tq[1]), "fastops-rem n=" + n);
    Con q2 = IntegerFastOps.evalBinaryOrNull(
        f, IntegerFastOps.DIV, cn, cd, INFO_IS, INFO_IP, INFO_IN);
    check(q2 != null && decodeInteger(q2).equals(fq), "fastops-div n=" + n);
    Con r2 = IntegerFastOps.evalBinaryOrNull(
        f, IntegerFastOps.MOD, cn, cd, INFO_IS, INFO_IP, INFO_IN);
    check(r2 != null && decodeInteger(r2).equals(fm), "fastops-mod n=" + n);
  }

  private static void regressionSmallSigned() {
    long[] edges = {
        Long.MIN_VALUE, Long.MIN_VALUE + 1, -3L, -2L, -1L, 0L, 1L, 2L, 3L,
        255L, 256L, 100L, 60L, 7L, 5L,
        Long.MAX_VALUE - 1, Long.MAX_VALUE,
    };
    for (long x : edges) {
      for (long y : edges) {
        if (y == 0L) {
          continue;
        }
        if (x == Long.MIN_VALUE && y == -1L) {
          // Overflow edge: the wide legs answer 2^63, never trap.
          Object cn = conInteger(BigInteger.valueOf(x));
          Object cd = conInteger(BigInteger.valueOf(y));
          Fiber f = fiber();
          check(BigNatOps.integerQuotRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN),
              "minvalue-runs");
          check(decodeInteger(f.r[0]).equals(BigInteger.ONE.shiftLeft(63)),
              "minvalue-q");
          check(decodeInteger(f.r[1]).equals(BigInteger.ZERO), "minvalue-r");
          check(BigNatOps.integerDivMod(f, cn, cd, INFO_IS, INFO_IP, INFO_IN),
              "minvalue-dm-runs");
          check(decodeInteger(f.r[0]).equals(BigInteger.ONE.shiftLeft(63)),
              "minvalue-dm-q");
          continue;
        }
        BigInteger n = BigInteger.valueOf(x);
        BigInteger d = BigInteger.valueOf(y);
        checkQuotRem(n, d);
        checkDivMod(n, d);
        checkSingles(n, d);
        checkDirect(n, d);
        checkFastOps(n, d);
      }
    }
    // Minimal failing-first reproducer of the fused-lane defect: a wide
    // negative dividend against a small positive divisor must truncate
    // toward zero (q one closer to zero than the flooring adjustment).
    checkQuotRem(BigInteger.ONE.shiftLeft(63).negate().subtract(BigInteger.valueOf(5)),
        BigInteger.valueOf(3));
    checkQuotRem(BigInteger.valueOf(-100), BigInteger.valueOf(3));
    checkQuotRem(BigInteger.valueOf(100), BigInteger.valueOf(-3));
    // Exact Slot 5 corpus pair that failed before the fix.
    checkQuotRem(
        new BigInteger("-872845002235959663686703969170743953776731440645970282732388653"
            + "7820813242859451639636159585721439837427"),
        new BigInteger("35647118"));
    System.out.println("ok b2-regression-small-signed");
  }

  private static void regressionMultiLimb() {
    int[] widths = {64, 65, 127, 128, 129, 191, 192, 193, 255, 256, 257, 320, 384, 511, 512};
    for (int k : widths) {
      BigInteger twoK = BigInteger.ONE.shiftLeft(k);
      BigInteger[][] shapes = {
          // Exact, alias, single-subtract (|q| == 1), big quotient.
          {twoK, twoK}, {twoK.add(BigInteger.ONE), twoK},
          {twoK.add(BigInteger.valueOf(7)), twoK.add(BigInteger.valueOf(5))},
          {twoK.shiftLeft(3).add(BigInteger.ONE), twoK.add(BigInteger.ONE)},
          // Borrow/carry across limb boundaries.
          {twoK.subtract(BigInteger.ONE), BigInteger.valueOf(3)},
          {twoK.add(BigInteger.ONE), twoK.subtract(BigInteger.ONE)},
          {twoK.subtract(BigInteger.valueOf(12345)), BigInteger.valueOf(1000000007)},
          // Zero remainder at width.
          {twoK.multiply(BigInteger.valueOf(123456789)), BigInteger.valueOf(123456789)},
      };
      for (BigInteger[] shape : shapes) {
        for (int s = 0; s < 4; s++) {
          BigInteger n = ((s & 1) != 0) ? shape[0].negate() : shape[0];
          BigInteger d = ((s & 2) != 0) ? shape[1].negate() : shape[1];
          checkQuotRem(n, d);
          checkDivMod(n, d);
          checkSingles(n, d);
          checkDirect(n, d);
          checkFastOps(n, d);
        }
      }
    }
    System.out.println("ok b2-regression-multi-limb");
  }

  private static void positiveDifferential() {
    // Structured widths across every limb count 1..8 in all quadrants.
    int[] widths = {1, 2, 63, 64, 65, 126, 127, 128, 129, 190, 191, 192, 193,
        254, 255, 256, 257, 319, 320, 321, 383, 384, 385, 447, 448, 449, 510, 511, 512};
    for (int nb : widths) {
      for (int db : widths) {
        for (int s = 0; s < 4; s++) {
          BigInteger n = BigInteger.ONE.shiftLeft(nb).add(BigInteger.valueOf(nb * 31 + 7));
          BigInteger d = BigInteger.ONE.shiftLeft(db).add(BigInteger.valueOf(db * 17 + 3));
          if ((s & 1) != 0) {
            n = n.negate();
          }
          if ((s & 2) != 0) {
            d = d.negate();
          }
          checkQuotRem(n, d);
          checkDivMod(n, d);
          if ((nb + db) % 7 == 0) {
            checkSingles(n, d);
            checkDirect(n, d);
            checkFastOps(n, d);
          }
        }
      }
    }
    System.out.println("ok b2-positive-structured-widths");
    // Random 1..512-bit pairs (seeded) across every entry.
    Random rnd = new Random(0xB2C4A1L);
    for (int i = 0; i < 600; i++) {
      int nb = 1 + rnd.nextInt(512);
      int db = 1 + rnd.nextInt(512);
      BigInteger n = new BigInteger(nb, rnd);
      BigInteger d = new BigInteger(db, rnd);
      if (rnd.nextBoolean()) {
        n = n.negate();
      }
      if (rnd.nextBoolean()) {
        d = d.negate();
      }
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      if (rnd.nextInt(10) == 0) {
        n = BigInteger.valueOf(rnd.nextLong());
      }
      if (rnd.nextInt(10) == 0) {
        d = BigInteger.valueOf(rnd.nextLong());
        if (d.signum() == 0) {
          d = BigInteger.ONE;
        }
      }
      checkQuotRem(n, d);
      checkDivMod(n, d);
      checkSingles(n, d);
      checkDirect(n, d);
      checkFastOps(n, d);
    }
    System.out.println("ok b2-positive-random-differential");
  }

  private static void negativeRefusals() {
    BigInteger[] numerators = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(-1),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(200).negate(),
    };
    Object[] zeroDivisors = {
        new Con.W1(INFO_IS, 0L),
        new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {0L}, 8)),
        new Con.R1(INFO_IN, ByteArray.wrapWords(new long[] {0L}, 8)),
    };
    for (BigInteger n : numerators) {
      Object cn = conInteger(n);
      for (Object dz : zeroDivisors) {
        Fiber g = fiber();
        Object s0 = new Object();
        Object s1 = new Object();
        g.r[0] = s0;
        g.r[1] = s1;
        check(!BigNatOps.integerQuotRem(g, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && g.r[0] == s0 && g.r[1] == s1, "dz-quotrem n=" + n);
        g.r[0] = s0;
        g.r[1] = s1;
        check(!BigNatOps.integerDivMod(g, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && g.r[0] == s0 && g.r[1] == s1, "dz-divmod n=" + n);
        g.r[0] = s0;
        check(!BigNatOps.integerQuot(g, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && g.r[0] == s0, "dz-quot n=" + n);
        g.r[0] = s0;
        check(!BigNatOps.integerRem(g, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && g.r[0] == s0, "dz-rem n=" + n);
        g.r[0] = s0;
        check(!BigNatOps.integerDiv(g, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && g.r[0] == s0, "dz-div n=" + n);
        g.r[0] = s0;
        check(!BigNatOps.integerMod(g, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && g.r[0] == s0, "dz-mod n=" + n);
        check(BigNatOps.integerQuotRemDirect(g, cn, dz) == null
            && g.r[0] == s0 && g.r[1] == s1, "dz-direct-qr n=" + n);
        check(BigNatOps.integerDivModDirect(g, cn, dz) == null
            && g.r[0] == s0 && g.r[1] == s1, "dz-direct-dm n=" + n);
        check(!IntegerFastOps.evalPairToScratch(g, 0, cn, dz, INFO_IS, INFO_IP, INFO_IN),
            "dz-fastops-qr n=" + n);
        check(!IntegerFastOps.evalPairToScratch(g, 1, cn, dz, INFO_IS, INFO_IP, INFO_IN),
            "dz-fastops-dm n=" + n);
      }
    }
    System.out.println("ok b2-negative-division-by-zero");
    // Malformed backings fail closed: zero-effective limbs, short byte
    // length (not a whole limb count), and non-constructor payloads refuse
    // without touching registers, hangs, or silent corruption.
    Object cn = conInteger(BigInteger.valueOf(12345));
    Info badTag = Info.constructor("BAD", 9, new byte[] {Abi.REP_INT});
    Object[] malformed = {
        new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {0L, 0L}, 16)),
        new Con.R1(INFO_IN, ByteArray.wrapWords(new long[] {0L}, 8)),
        new Con.R1(INFO_IP, new ByteArray(7)),
        new Con.R1(INFO_IP, new ByteArray(0)),
        new Con.W1(badTag, 5L),
        null,
    };
    for (Object bad : malformed) {
      Fiber g = fiber();
      Object s0 = new Object();
      Object s1 = new Object();
      g.r[0] = s0;
      g.r[1] = s1;
      check(!BigNatOps.integerQuotRem(g, cn, bad, INFO_IS, INFO_IP, INFO_IN)
          && g.r[0] == s0 && g.r[1] == s1, "malformed-divisor");
      g.r[0] = s0;
      g.r[1] = s1;
      check(!BigNatOps.integerDivMod(g, bad, cn, INFO_IS, INFO_IP, INFO_IN)
          && g.r[0] == s0 && g.r[1] == s1, "malformed-dividend");
      check(BigNatOps.integerQuotRemDirect(g, cn, bad) == null, "malformed-direct");
    }
    // Padded (non-canonical but value-valid) dividends repack canonically
    // and never alias the padded input.
    {
      ByteArray ba = ByteArray.wrapWords(new long[] {5L, 7L, 0L, 0L}, 32);
      Object padN = new Con.R1(INFO_IP, ba);
      Object cd = conInteger(BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(11)));
      Fiber g = fiber();
      check(BigNatOps.integerQuotRem(g, padN, cd, INFO_IS, INFO_IP, INFO_IN),
          "padded-runs");
      check(isCanonical(g.r[1]), "padded-repack-canonical");
      check(g.r[1] != padN, "padded-repack-fresh");
      check(decodeInteger(g.r[1]).equals(new BigInteger("129127208515966861317")),
          "padded-repack-value");
    }
    System.out.println("ok b2-negative-malformed-refusal");
  }

  private static BigInteger signedAround(long seed, long i, int k) {
    BigInteger mag = BigInteger.ONE.shiftLeft(k);
    BigInteger span = mag.shiftLeft(1).add(BigInteger.ONE);
    return BigInteger.valueOf(seed).multiply(BigInteger.valueOf(1103515245L))
        .add(BigInteger.valueOf(i).multiply(BigInteger.valueOf(12345L)))
        .mod(span).subtract(mag);
  }

  private static void perfSmoke() {
    int pairs = 2000;
    List<Object[]> workload = new ArrayList<>(pairs);
    for (int i = 0; i < pairs; i++) {
      int k = 1 + ((1 + i) % 256);
      BigInteger n = signedAround(1, i, k);
      BigInteger d = signedAround(8, (long) i * 3 + 1, 1 + ((8 + i * 3 + 1) % 256));
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      workload.add(new Object[]{conInteger(n), conInteger(d)});
    }
    Fiber f = fiber();
    for (int w = 0; w < 8; w++) {
      for (Object[] p : workload) {
        BigNatOps.integerQuotRem(f, p[0], p[1], INFO_IS, INFO_IP, INFO_IN);
        BigNatOps.integerDivMod(f, p[0], p[1], INFO_IS, INFO_IP, INFO_IN);
      }
    }
    long best = Long.MAX_VALUE;
    for (int r = 0; r < 10; r++) {
      long t0 = System.nanoTime();
      for (Object[] p : workload) {
        BigNatOps.integerQuotRem(f, p[0], p[1], INFO_IS, INFO_IP, INFO_IN);
        BigNatOps.integerDivMod(f, p[0], p[1], INFO_IS, INFO_IP, INFO_IN);
      }
      long dt = System.nanoTime() - t0;
      if (dt < best) {
        best = dt;
      }
    }
    System.out.println("ok b2-perf-smoke-completes");
    System.out.println("ok b2-perf-warm-ns-pair=" + (best / pairs));
  }

  public static void main(String[] args) {
    regressionSmallSigned();
    regressionMultiLimb();
    positiveDifferential();
    negativeRefusals();
    perfSmoke();
    System.out.println("PerfIntegerDivModB2Check: PASS checks=" + checks);
  }
}
