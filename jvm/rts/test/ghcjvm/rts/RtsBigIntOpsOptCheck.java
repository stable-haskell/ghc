// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * INV-QUAL-007 triad for the rts-bigint-ops-opt hoisted-view remediation
 * (P0 perf from Tier-2 Temurin JFR: {@code bernoulli 6.88x} on
 * {@code mulMagSchoolbook4x4}/{@code magLimbOfValid}/{@code integerMul}/
 * {@code mulMagFast}, {@code integer-divmod 2.17x} on
 * {@code quotRemTruncSmallDirect}/{@code boxIS}).
 *
 * <p>General duplicate-read fusion, zero benchmark/symbol/constant
 * special-casing: the truncating and flooring 5x1 {@code quot128} chains
 * read each dividend limb once into a local (6 reads, was 11) instead of
 * re-reading it for the quotient digit and again for the remainder
 * update. Reads use the existing {@link BigNatFastArithShow} limb reader
 * with no new helpers and no lane-bound changes, so outputs, charges,
 * and refusal shapes are unchanged. (A wider hoisted-view fusion was
 * prototyped on these lanes and reverted: A/B under EpsilonGC showed a
 * steady-state slowdown because the new helpers crossed C2 inline
 * budgets while the existing reader already inlines hot.)
 *
 * <p>Every leg differentials against a {@link BigInteger} oracle with
 * general inputs: exhaustive small grids, limb-boundary widths,
 * deterministic patterned multi-limb shapes, sign edges, and fail-closed
 * refusal legs. Run: {@code java -cp <classes>
 * ghcjvm.rts.RtsBigIntOpsOptCheck}. Prints {@code ok <leg>} lines (plus
 * {@code perf <what> <ns-per-op>} timing lines with no threshold); any
 * failure throws.
 */
public final class RtsBigIntOpsOptCheck {
  private RtsBigIntOpsOptCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("RtsBigIntOpsOptCheck: " + name);
    }
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Object conInteger(BigInteger v) {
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
    check("decode-evaluated", c != null);
    if (c instanceof Con.W1 w && c.info != null && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && c.info != null && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("RtsBigIntOpsOptCheck: undecodable con");
  }

  /** Deterministic patterned limb (LCG over the index; general bit soup, no benchmark values). */
  private static long limbSoup(int seed, int i) {
    long x = (long) seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
    x ^= x >>> 29;
    x *= 0xBF58476D1CE4E5B9L;
    x ^= x >>> 32;
    return x;
  }

  private static BigInteger wideValue(int seed, int limbs, boolean topBit) {
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      long limb = limbSoup(seed, i);
      BigInteger part = BigInteger.valueOf(limb >>> 32).shiftLeft(32)
          .or(BigInteger.valueOf(limb & 0xFFFFFFFFL));
      v = v.or(part.shiftLeft(64 * i));
    }
    if (topBit && limbs > 0) {
      v = v.setBit(64 * limbs - 1);
    }
    return v;
  }

  private static void checkMul(String tag, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check(tag + "-runs", BigNatOps.integerMul(f, conInteger(a), conInteger(b),
        INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-value", decodeInteger(f.r[0]).equals(a.multiply(b)));
  }

  /** Regression: the hoisted schoolbook lane answers exactly (fast view + generic fallback). */
  private static void mulDifferential() {
    long[] edges = {0L, 1L, -1L, 127L, -128L, 255L, -256L, Long.MAX_VALUE, Long.MIN_VALUE,
        Long.MIN_VALUE + 1, 1L << 63, -1L >>> 1};
    for (long x : edges) {
      for (long y : edges) {
        checkMul("mul-edge", BigInteger.valueOf(x), BigInteger.valueOf(y));
      }
    }
    for (int al = 1; al <= 8; al++) {
      for (int bl = 1; bl <= 8; bl++) {
        for (int s = 0; s < 3; s++) {
          BigInteger a = wideValue(1000 + s, al, (al + s) % 2 == 0);
          BigInteger b = wideValue(2000 + s, bl, (bl + s) % 2 == 0);
          checkMul("mul-" + al + "x" + bl, a, b);
          checkMul("mul-neg-" + al + "x" + bl, a.negate(), b);
          checkMul("mul-negb-" + al + "x" + bl, a, b.negate());
        }
      }
    }
    // Dispatch guards beyond the hoisted window (Karatsuba + BigInteger
    // crossover legs are untouched; outputs must stay exact).
    checkMul("mul-karatsuba-33x33", wideValue(7, 33, true), wideValue(9, 33, true));
    checkMul("mul-crossover-70x20", wideValue(11, 70, true), wideValue(13, 20, true));
    checkMul("mul-zero-wide", BigInteger.ZERO, wideValue(17, 9, true));
    checkMul("mul-unit-wide", BigInteger.ONE, wideValue(19, 9, true).negate());
    checkMul("mul-negunit-wide", BigInteger.valueOf(-1), wideValue(23, 9, true));
    checkMul("mul-pow2-wide",
        BigInteger.ONE.shiftLeft(300), wideValue(29, 6, false));
    ok("bigintopt-mul-differential");
  }

  /** Regression: the differential inputs above actually ride the canonical hoisted views. */
  private static void mulCanonicalCovered() {
    for (int limbs = 1; limbs <= 8; limbs++) {
      Object c = conInteger(wideValue(42, limbs, true));
      check("bigintopt-covered-wide", c instanceof Con.R1);
      ByteArray ba = (ByteArray) ((Con.R1) c).r0;
      long[] canon = ba.canonicalBigNatWordsOrNull();
      check("bigintopt-covered-canon-" + limbs, canon != null && canon.length >= limbs);
    }
    ok("bigintopt-mul-canonical-covered");
  }

  /** Truncating oracle pair. */
  private static BigInteger[] oracleQuotRem(BigInteger n, BigInteger d) {
    return n.divideAndRemainder(d);
  }

  /** Flooring oracle pair derived from the truncating one. */
  private static BigInteger[] oracleDivMod(BigInteger n, BigInteger d) {
    BigInteger[] qr = n.divideAndRemainder(d);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (!r.equals(BigInteger.ZERO) && ((r.signum() < 0) != (d.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(d);
    }
    return new BigInteger[] {q, r};
  }

  private static void checkDivPair(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    BigInteger[] tq = oracleQuotRem(n, d);
    BigInteger[] fl = oracleDivMod(n, d);
    Fiber f1 = fiber();
    check(tag + "-quotrem-runs", BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-quotrem-q", decodeInteger(f1.r[0]).equals(tq[0]));
    check(tag + "-quotrem-r", decodeInteger(f1.r[1]).equals(tq[1]));
    Fiber f2 = fiber();
    check(tag + "-divmod-runs", BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-divmod-q", decodeInteger(f2.r[0]).equals(fl[0]));
    check(tag + "-divmod-r", decodeInteger(f2.r[1]).equals(fl[1]));
    Fiber f3 = fiber();
    check(tag + "-scratch-quotrem",
        IntegerFastOps.evalPairToScratch(f3, IntegerFastOps.QUOT_REM, cn, cd,
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-scratch-quotrem-q", decodeInteger(f3.r[0]).equals(tq[0]));
    check(tag + "-scratch-quotrem-r", decodeInteger(f3.r[1]).equals(tq[1]));
    Fiber f4 = fiber();
    check(tag + "-scratch-divmod-after-quotrem",
        IntegerFastOps.evalPairToScratch(f4, IntegerFastOps.DIV_MOD, cn, cd,
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-scratch-divmod-q", decodeInteger(f4.r[0]).equals(fl[0]));
    check(tag + "-scratch-divmod-r", decodeInteger(f4.r[1]).equals(fl[1]));
    Fiber f6 = fiber();
    check(tag + "-quot-runs", BigNatOps.integerQuot(f6, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-quot", decodeInteger(f6.r[0]).equals(tq[0]));
    Fiber f7 = fiber();
    check(tag + "-rem-runs", BigNatOps.integerRem(f7, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-rem", decodeInteger(f7.r[0]).equals(tq[1]));
    Fiber f8 = fiber();
    check(tag + "-div-runs", BigNatOps.integerDiv(f8, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-div", decodeInteger(f8.r[0]).equals(fl[0]));
    Fiber f9 = fiber();
    check(tag + "-mod-runs", BigNatOps.integerMod(f9, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-mod", decodeInteger(f9.r[0]).equals(fl[1]));
  }

  /** Regression: the hoisted 1..5-limb divider lanes answer exactly on every lane shape. */
  private static void divmodSmallDirectDifferential() {
    // Same-length lanes (1..5 limbs): equal, less, single-subtract, wide-quotient decline.
    for (int limbs = 1; limbs <= 5; limbs++) {
      BigInteger base = wideValue(500 + limbs, limbs, true);
      checkDivPair("divmod-eq-" + limbs, base, base);
      checkDivPair("divmod-eq-neg-" + limbs, base.negate(), base);
      checkDivPair("divmod-lt-" + limbs, base.shiftRight(7), base);
      checkDivPair("divmod-sub1-" + limbs, base, base.subtract(BigInteger.ONE));
      checkDivPair("divmod-wideq-" + limbs, base.shiftLeft(40), base);
      checkDivPair("divmod-5x1-" + limbs,
          wideValue(600 + limbs, 5, true), wideValue(700 + limbs, 1, false));
    }
    // Strictly longer dividends (2..5 x 1..4): 1-limb-divisor and Knuth legs.
    for (int al = 2; al <= 5; al++) {
      for (int bl = 1; bl <= 4 && bl < al; bl++) {
        BigInteger a = wideValue(800 + al * 10 + bl, al, true);
        BigInteger b = wideValue(900 + al * 10 + bl, bl, (al + bl) % 2 == 0);
        checkDivPair("divmod-" + al + "x" + bl, a, b);
        checkDivPair("divmod-neg-" + al + "x" + bl, a.negate(), b);
        checkDivPair("divmod-negb-" + al + "x" + bl, a, b.negate());
      }
    }
    // Exact divisions and zero numerators on small-direct shapes.
    checkDivPair("divmod-exact-4x2",
        wideValue(950, 2, true).shiftLeft(128), wideValue(951, 2, true));
    checkDivPair("divmod-zero-num", BigInteger.ZERO, wideValue(952, 3, true));
    checkDivPair("divmod-minbound", BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-1L));
    // Wider guards (small-direct declines; short/Knuth/BigInteger legs own them).
    checkDivPair("divmod-guard-6x3", wideValue(960, 6, true), wideValue(961, 3, true));
    checkDivPair("divmod-guard-8x8", wideValue(962, 8, true), wideValue(963, 8, true));
    ok("bigintopt-divmod-small-direct-differential");
  }

  /** Regression: the small-direct lane bounds decline exactly where the chain expects. */
  private static void smallDirectDeclineBounds() {
    Object wide6 = conInteger(wideValue(3000, 6, true));
    Object wide3 = conInteger(wideValue(3001, 3, true));
    Object wide5 = conInteger(wideValue(3002, 5, true));
    Object wide1 = conInteger(wideValue(3003, 1, false));
    Con c6 = BigNatOps.unwrapEvaluatedCon(wide6);
    Con c3 = BigNatOps.unwrapEvaluatedCon(wide3);
    Con c5 = BigNatOps.unwrapEvaluatedCon(wide5);
    Con c1 = BigNatOps.unwrapEvaluatedCon(wide1);
    // an > 5 declines; bn > 4 declines; an < bn declines.
    check("bigintopt-decline-an6",
        BigNatFastArithShow.quotRemTruncSmallDirect(c6, c3, INFO_IS, INFO_IP, INFO_IN) == null);
    check("bigintopt-decline-floor-an6",
        BigNatFastArithShow.divModFloorSmallDirect(
            c6, c3, INFO_IS, INFO_IP, INFO_IN, true, true) == null);
    check("bigintopt-decline-anltbn",
        BigNatFastArithShow.quotRemTruncSmallDirect(c1, c3, INFO_IS, INFO_IP, INFO_IN) == null);
    // Covered shapes answer (5x1 hits the read-once chain; 3x2 hits Knuth44).
    UnboxedRet.RetRR hit51 = BigNatFastArithShow.quotRemTruncSmallDirect(
        c5, c1, INFO_IS, INFO_IP, INFO_IN);
    check("bigintopt-hit-5x1", hit51 != null
        && decodeInteger(hit51.r0).equals(
            decodeInteger(wide5).divide(decodeInteger(wide1)))
        && decodeInteger(hit51.r1).equals(
            decodeInteger(wide5).remainder(decodeInteger(wide1))));
    UnboxedRet.RetRR hitF = BigNatFastArithShow.divModFloorSmallDirect(
        c5, c1, INFO_IS, INFO_IP, INFO_IN, true, true);
    check("bigintopt-hit-floor-5x1", hitF != null);
    ok("bigintopt-small-direct-decline-bounds");
  }

  /** Positive (+): general mul/div arithmetic laws over the touched lanes. */
  private static void arithmeticLaws() {
    for (int i = 0; i < 40; i++) {
      int al = 1 + (i * 7) % 8;
      int bl = 1 + (i * 11) % 8;
      BigInteger a = wideValue(4000 + i, al, i % 2 == 0);
      BigInteger b = wideValue(5000 + i, bl, i % 3 == 0);
      if (i % 2 == 1) {
        a = a.negate();
      }
      // Commutativity and identity through the public entry.
      Fiber f1 = fiber();
      check("bigintopt-law-mul-runs-" + i,
          BigNatOps.integerMul(f1, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
      BigInteger p = decodeInteger(f1.r[0]);
      Fiber f2 = fiber();
      check("bigintopt-law-mul-comm-runs-" + i,
          BigNatOps.integerMul(f2, conInteger(b), conInteger(a), INFO_IS, INFO_IP, INFO_IN));
      check("bigintopt-law-mul-comm-" + i, decodeInteger(f2.r[0]).equals(p));
      check("bigintopt-law-mul-oracle-" + i, p.equals(a.multiply(b)));
      if (!b.equals(BigInteger.ZERO)) {
        BigInteger[] tq = oracleQuotRem(a, b);
        BigInteger[] fl = oracleDivMod(a, b);
        check("bigintopt-law-qr-reconstruct-" + i,
            tq[0].multiply(b).add(tq[1]).equals(a)
                && (tq[1].signum() == 0 || tq[1].abs().compareTo(b.abs()) < 0));
        check("bigintopt-law-dm-reconstruct-" + i,
            fl[0].multiply(b).add(fl[1]).equals(a)
                && (fl[1].signum() == 0
                    || (fl[1].abs().compareTo(b.abs()) < 0 && fl[1].signum() == b.signum())));
      }
    }
    ok("bigintopt-mul-div-laws");
  }

  /** Positive (+): perf smoke — warms the kernels, prints ns/op lines, always completes. */
  private static void perfSmoke() {
    Object[] mulA = new Object[16];
    Object[] mulB = new Object[16];
    for (int i = 0; i < 16; i++) {
      mulA[i] = conInteger(wideValue(6000 + i, 3 + (i % 6), true));
      mulB[i] = conInteger(wideValue(6100 + i, 3 + ((i + 2) % 6), (i % 2) == 0));
    }
    Object[] divN = new Object[16];
    Object[] divD = new Object[16];
    for (int i = 0; i < 16; i++) {
      divN[i] = conInteger(wideValue(6200 + i, 2 + (i % 4), true));
      BigInteger d = wideValue(6300 + i, 1 + (i % 3), (i % 2) == 0);
      if (d.equals(BigInteger.ZERO)) {
        d = BigInteger.ONE;
      }
      divD[i] = conInteger(d);
    }
    Fiber f = fiber();
    for (int i = 0; i < 20000; i++) {
      BigNatOps.integerMul(f, mulA[i & 15], mulB[i & 15], INFO_IS, INFO_IP, INFO_IN);
      BigNatOps.integerQuotRem(f, divN[i & 15], divD[i & 15], INFO_IS, INFO_IP, INFO_IN);
      BigNatOps.integerDivMod(f, divN[i & 15], divD[i & 15], INFO_IS, INFO_IP, INFO_IN);
    }
    int reps = 100000;
    long t0 = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      BigNatOps.integerMul(f, mulA[i & 15], mulB[i & 15], INFO_IS, INFO_IP, INFO_IN);
    }
    long t1 = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      BigNatOps.integerQuotRem(f, divN[i & 15], divD[i & 15], INFO_IS, INFO_IP, INFO_IN);
    }
    long t2 = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      BigNatOps.integerDivMod(f, divN[i & 15], divD[i & 15], INFO_IS, INFO_IP, INFO_IN);
    }
    long t3 = System.nanoTime();
    System.out.println("perf bigintopt-mul-ns-per-op " + ((t1 - t0) / reps));
    System.out.println("perf bigintopt-quotrem-ns-per-op " + ((t2 - t1) / reps));
    System.out.println("perf bigintopt-divmod-ns-per-op " + ((t3 - t2) / reps));
    ok("bigintopt-perf-smoke-completes");
  }

  /** Negative (-): zero divisors fail closed with registers untouched. */
  private static void divZeroRefuses() {
    Object n = conInteger(wideValue(7000, 3, true));
    Object z = conInteger(BigInteger.ZERO);
    Object sentinel = new Object();
    Fiber f = fiber();
    f.r[0] = sentinel;
    f.r[1] = sentinel;
    check("bigintopt-divzero-quot", !BigNatOps.integerQuot(f, n, z, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-divzero-quot-reg", f.r[0] == sentinel && f.r[1] == sentinel);
    check("bigintopt-divzero-rem", !BigNatOps.integerRem(f, n, z, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-divzero-div", !BigNatOps.integerDiv(f, n, z, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-divzero-mod", !BigNatOps.integerMod(f, n, z, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-divzero-quotrem",
        !BigNatOps.integerQuotRem(f, n, z, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-divzero-divmod",
        !BigNatOps.integerDivMod(f, n, z, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-divzero-pair",
        !IntegerFastOps.evalPairToScratch(
            f, IntegerFastOps.QUOT_REM, n, z, INFO_IS, INFO_IP, INFO_IN));
    ok("bigintopt-divzero-refuses");
  }

  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "bigintopt-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("RtsBigIntOpsOptCheck: thunk info read");
    }

    @Override
    public int run(int label, Fiber ff) {
      throw new AssertionError("RtsBigIntOpsOptCheck: thunk entered");
    }
  }

  /** Negative (-): unevaluated and malformed inputs decline without forcing or crashing. */
  private static void refusalShapes() {
    Object good = conInteger(wideValue(7100, 3, true));
    Thunk thunk = new Thunk(new NeverRun().entry());
    Fiber f = fiber();
    check("bigintopt-thunk-mul",
        !BigNatOps.integerMul(f, thunk, good, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-thunk-divmod",
        !BigNatOps.integerDivMod(f, good, thunk, INFO_IS, INFO_IP, INFO_IN));
    Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
    Object badCon = new Con.W1(bad, 5L);
    Object badBig = new Con.R1(bad, BigNatOps.fromBigInteger(BigInteger.valueOf(42)));
    check("bigintopt-malformed-mul",
        !BigNatOps.integerMul(f, badCon, good, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-malformed-mul-big",
        !BigNatOps.integerMul(f, badBig, good, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-malformed-divmod",
        !BigNatOps.integerQuotRem(f, good, badCon, INFO_IS, INFO_IP, INFO_IN));
    check("bigintopt-malformed-small-direct",
        BigNatFastArithShow.quotRemTruncSmallDirect(
            BigNatOps.unwrapEvaluatedCon(badBig),
            BigNatOps.unwrapEvaluatedCon(good), INFO_IS, INFO_IP, INFO_IN)
            == null);
    ok("bigintopt-refusals-fail-closed");
  }

  public static void main(String[] args) {
    mulDifferential();
    mulCanonicalCovered();
    divmodSmallDirectDifferential();
    smallDirectDeclineBounds();
    arithmeticLaws();
    divZeroRefuses();
    refusalShapes();
    perfSmoke();
    System.out.println("RtsBigIntOpsOptCheck: all checks passed");
  }
}
