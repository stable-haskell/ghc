// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * INV-QUAL-007 triad for the single-word and magnitude-shortcut division
 * lanes (``Note [Single-word and magnitude-shortcut division]`` in {@link
 * IntegerFastOps}): one hardware division per {@code IS}/{@code IS} pair
 * (``q = x / y; r = x - q * y``), exact register-only unsigned division
 * when both magnitudes fit in one word, and zero-allocanswers for
 * {@code |a| < |b|} and {@code |a| == |b|} across all six {@code
 * QUOT}/{@code REM}/{@code DIV}/{@code MOD} entries (single and pair).
 *
 * <p>General-purpose only: every leg differentials against a {@link
 * BigInteger} oracle with general inputs (exhaustive small grids,
 * single-word limb-boundary edges, patterned multi-limb soup, sign edges,
 * {@code Long#MIN_VALUE} canonicality) and fail-closed refusal legs. Run:
 * {@code java -cp <classes> ghcjvm.rts.RtsIntegerDivShortCheck}. Prints
 * {@code ok <leg>} lines (plus {@code perf <what>} timing lines with no
 * threshold); any failure throws.
 */
public final class RtsIntegerDivShortCheck {
  private RtsIntegerDivShortCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("RtsIntegerDivShortCheck: " + name);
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
    throw new AssertionError("RtsIntegerDivShortCheck: undecodable con");
  }

  /** Deterministic patterned limb (general bit soup, no benchmark values). */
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

  /** All six entries (four singles plus both pairs) against the oracle. */
  private static void checkAllSix(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    BigInteger[] tq = oracleQuotRem(n, d);
    BigInteger[] fl = oracleDivMod(n, d);
    Fiber f = fiber();
    Con q = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, cn, cd,
        INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-quot-runs", q != null);
    check(tag + "-quot", decodeInteger(q).equals(tq[0]));
    Con r = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.REM, cn, cd,
        INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-rem-runs", r != null);
    check(tag + "-rem", decodeInteger(r).equals(tq[1]));
    Con v = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.DIV, cn, cd,
        INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-div-runs", v != null);
    check(tag + "-div", decodeInteger(v).equals(fl[0]));
    Con m = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.MOD, cn, cd,
        INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-mod-runs", m != null);
    check(tag + "-mod", decodeInteger(m).equals(fl[1]));
    Fiber f1 = fiber();
    check(tag + "-quotrem-runs",
        IntegerFastOps.evalPairToScratch(f1, IntegerFastOps.QUOT_REM, cn, cd,
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-quotrem-q", decodeInteger(f1.r[0]).equals(tq[0]));
    check(tag + "-quotrem-r", decodeInteger(f1.r[1]).equals(tq[1]));
    // Flooring pair on the same objects right after the truncating pair
    // (exercises the quotRem derive) and on fresh objects (exercises the
    // cold shortcut legs).
    Fiber f2 = fiber();
    check(tag + "-divmod-derived-runs",
        IntegerFastOps.evalPairToScratch(f2, IntegerFastOps.DIV_MOD, cn, cd,
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-divmod-derived-q", decodeInteger(f2.r[0]).equals(fl[0]));
    check(tag + "-divmod-derived-r", decodeInteger(f2.r[1]).equals(fl[1]));
    Fiber f3 = fiber();
    check(tag + "-divmod-cold-runs",
        IntegerFastOps.evalPairToScratch(f3, IntegerFastOps.DIV_MOD,
            conInteger(n), conInteger(d), INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-divmod-cold-q", decodeInteger(f3.r[0]).equals(fl[0]));
    check(tag + "-divmod-cold-r", decodeInteger(f3.r[1]).equals(fl[1]));
  }

  /** Regression: one hardware division per IS/IS pair, exact on every edge. */
  private static void singleDivisionPairs() {
    for (long x = -70; x <= 70; x++) {
      for (long y = -70; y <= 70; y++) {
        if (y == 0) {
          continue;
        }
        checkAllSix("divshort-grid-" + x + "x" + y,
            BigInteger.valueOf(x), BigInteger.valueOf(y));
      }
    }
    long[] edges = {0L, 1L, -1L, 2L, -2L, 127L, -128L, 255L, -256L,
        Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1};
    for (long x : edges) {
      for (long y : edges) {
        if (y == 0) {
          continue;
        }
        checkAllSix("divshort-edge", BigInteger.valueOf(x), BigInteger.valueOf(y));
      }
    }
    ok("divshort-single-division-pairs");
  }

  /** Positive (+): mixed single-word magnitudes (IS vs one-limb IP/IN). */
  private static void singleWordMixed() {
    BigInteger[] mags = {
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(63).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.TWO),
        BigInteger.valueOf(7),
    };
    BigInteger[] dens = {
        BigInteger.ONE, BigInteger.valueOf(-1),
        BigInteger.TWO, BigInteger.valueOf(-2),
        BigInteger.valueOf(7), BigInteger.valueOf(-7),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE).negate(),
    };
    for (BigInteger mag : mags) {
      for (boolean neg : new boolean[] {false, true}) {
        BigInteger n = neg ? mag.negate() : mag;
        for (BigInteger d : dens) {
          checkAllSix("divshort-word", n, d);
        }
      }
    }
    // Long.MIN_VALUE dividends and divisors (unsigned 2^63 magnitude).
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    for (BigInteger d : dens) {
      checkAllSix("divshort-minb", min, d);
      checkAllSix("divshort-bymin", BigInteger.valueOf(123456789L), min);
    }
    checkAllSix("divshort-minb-minb", min, min);
    checkAllSix("divshort-minb-negmin", min, min.negate());
    ok("divshort-single-word-mixed");
  }

  /** Positive (+): canonical packs (MIN_VALUE is IS; 2^63 is one-limb IP). */
  private static void canonicalPacks() {
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    BigInteger two63 = BigInteger.ONE.shiftLeft(63);
    Object q = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.QUOT,
        conInteger(min), conInteger(BigInteger.ONE.negate()), INFO_IS, INFO_IP, INFO_IN);
    check("divshort-minneg1-quot-ip", q instanceof Con.R1
        && ((Con.R1) q).info.tag == 2 && decodeInteger(q).equals(two63));
    Object v = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.QUOT,
        conInteger(min), conInteger(BigInteger.ONE), INFO_IS, INFO_IP, INFO_IN);
    check("divshort-min1-quot-is", v instanceof Con.W1
        && ((Con.W1) v).w0 == Long.MIN_VALUE);
    Object t = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.QUOT,
        conInteger(two63.negate()), conInteger(BigInteger.ONE.negate()),
        INFO_IS, INFO_IP, INFO_IN);
    check("divshort-neg63-neg1-ip", t instanceof Con.R1
        && ((Con.R1) t).info.tag == 2 && decodeInteger(t).equals(two63));
    BigInteger neg63m1 = two63.negate().subtract(BigInteger.ONE);
    Object u = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.QUOT,
        conInteger(neg63m1), conInteger(BigInteger.ONE), INFO_IS, INFO_IP, INFO_IN);
    check("divshort-neg63m1-quot-in", u instanceof Con.R1
        && ((Con.R1) u).info.tag == 3 && decodeInteger(u).equals(neg63m1));
    Object w = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.REM,
        conInteger(neg63m1), conInteger(BigInteger.ONE), INFO_IS, INFO_IP, INFO_IN);
    check("divshort-neg63m1-rem-zero", w instanceof Con.W1
        && ((Con.W1) w).w0 == 0L);
    ok("divshort-canonical-packs");
  }

  /** Positive (+): magnitude shortcuts (|a| < |b| and |a| == |b|, all signs). */
  private static void magnitudeShortcuts() {
    // Wide dividend below a wider divisor (2..4 limbs, every sign mix).
    for (int al = 2; al <= 4; al++) {
      for (int bl = al + 1; bl <= 5; bl++) {
        BigInteger a = wideValue(100 + al * 10 + bl, al, true);
        BigInteger b = wideValue(200 + al * 10 + bl, bl, true);
        checkAllSix("divshort-lt-" + al + "x" + bl, a, b);
        checkAllSix("divshort-lt-neg-" + al + "x" + bl, a.negate(), b);
        checkAllSix("divshort-lt-negb-" + al + "x" + bl, a, b.negate());
        checkAllSix("divshort-lt-negn-" + al + "x" + bl, a.negate(), b.negate());
      }
    }
    // Small dividend below a wide divisor (IS vs multi-limb, both signs).
    BigInteger[] smalls = {BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(-1),
        BigInteger.valueOf(123456789L), BigInteger.valueOf(-987654321L),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE)};
    BigInteger[] bigs = {wideValue(300, 2, true), wideValue(301, 3, true),
        wideValue(302, 2, true).negate(), wideValue(303, 4, true)};
    for (BigInteger a : smalls) {
      for (BigInteger b : bigs) {
        checkAllSix("divshort-smallwide", a, b);
        checkAllSix("divshort-smallwide-neg", a, b.negate());
      }
    }
    // Equal magnitudes (2..4 limbs, same and opposite signs).
    for (int limbs = 2; limbs <= 4; limbs++) {
      BigInteger a = wideValue(400 + limbs, limbs, true);
      checkAllSix("divshort-eq-" + limbs, a, a);
      checkAllSix("divshort-eq-neg-" + limbs, a.negate(), a);
      checkAllSix("divshort-eq-negb-" + limbs, a, a.negate());
      checkAllSix("divshort-eq-negn-" + limbs, a.negate(), a.negate());
      checkAllSix("divshort-eq-off-" + limbs, a, a.subtract(BigInteger.ONE));
      checkAllSix("divshort-eq-offneg-" + limbs, a, a.subtract(BigInteger.ONE).negate());
    }
    // Larger dividends still answer exactly (decline to the BigNat chain).
    checkAllSix("divshort-gt-5x2", wideValue(500, 5, true), wideValue(501, 2, true));
    checkAllSix("divshort-gt-3x1w", wideValue(502, 3, true), wideValue(503, 1, false));
    ok("divshort-magnitude-shortcuts");
  }

  /** Negative (-): zero divisors decline with registers untouched. */
  private static void divZeroDeclines() {
    Object n = conInteger(wideValue(7000, 3, true));
    Object z = conInteger(BigInteger.ZERO);
    Object sentinel = new Object();
    int[] ops = {IntegerFastOps.QUOT, IntegerFastOps.REM,
        IntegerFastOps.DIV, IntegerFastOps.MOD};
    for (int op : ops) {
      Fiber f = fiber();
      f.r[0] = sentinel;
      check("divshort-divzero-single-" + op,
          IntegerFastOps.evalBinaryOrNull(f, op, n, z, INFO_IS, INFO_IP, INFO_IN) == null);
      check("divshort-divzero-single-reg-" + op, f.r[0] == sentinel);
    }
    Fiber fq = fiber();
    fq.r[0] = sentinel;
    fq.r[1] = sentinel;
    check("divshort-divzero-quotrem",
        !IntegerFastOps.evalPairToScratch(fq, IntegerFastOps.QUOT_REM, n, z,
            INFO_IS, INFO_IP, INFO_IN));
    check("divshort-divzero-quotrem-reg", fq.r[0] == sentinel && fq.r[1] == sentinel);
    Fiber fd = fiber();
    fd.r[0] = sentinel;
    fd.r[1] = sentinel;
    check("divshort-divzero-divmod",
        !IntegerFastOps.evalPairToScratch(fd, IntegerFastOps.DIV_MOD, n, z,
            INFO_IS, INFO_IP, INFO_IN));
    check("divshort-divzero-divmod-reg", fd.r[0] == sentinel && fd.r[1] == sentinel);
    ok("divshort-divzero-declines");
  }

  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "divshort-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("RtsIntegerDivShortCheck: thunk info read");
    }

    @Override
    public int run(int label, Fiber ff) {
      throw new AssertionError("RtsIntegerDivShortCheck: thunk entered");
    }
  }

  /** Negative (-): unevaluated, malformed, and unknown-op inputs decline. */
  private static void refusalShapes() {
    Object good = conInteger(wideValue(7100, 3, true));
    Thunk thunk = new Thunk(new NeverRun().entry());
    Fiber f = fiber();
    check("divshort-thunk-single",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, thunk, good,
            INFO_IS, INFO_IP, INFO_IN) == null);
    check("divshort-thunk-pair",
        !IntegerFastOps.evalPairToScratch(f, IntegerFastOps.DIV_MOD, good, thunk,
            INFO_IS, INFO_IP, INFO_IN));
    Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
    Object badCon = new Con.W1(bad, 5L);
    Object badBig = new Con.R1(bad, BigNatOps.fromBigInteger(BigInteger.valueOf(42)));
    check("divshort-malformed-single",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.DIV, good, badCon,
            INFO_IS, INFO_IP, INFO_IN) == null);
    check("divshort-malformed-pair",
        !IntegerFastOps.evalPairToScratch(f, IntegerFastOps.QUOT_REM, good, badBig,
            INFO_IS, INFO_IP, INFO_IN));
    check("divshort-unknown-binop",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.GCD, good, good,
            INFO_IS, INFO_IP, INFO_IN) == null);
    check("divshort-unknown-pairop",
        !IntegerFastOps.evalPairToScratch(f, 7, good, good,
            INFO_IS, INFO_IP, INFO_IN));
    ok("divshort-refusals-fail-closed");
  }

  /** Positive (+): perf smoke — warms the new lanes, prints ns/op, no threshold. */
  private static void perfSmoke() {
    Object[] divN = new Object[16];
    Object[] divD = new Object[16];
    BigInteger[] mags = {BigInteger.valueOf(123456789L),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        wideValue(8000, 3, true), wideValue(8001, 2, true)};
    for (int i = 0; i < 16; i++) {
      BigInteger n = mags[i % mags.length];
      BigInteger d = mags[(i + 1) % mags.length];
      if ((i % 3) == 0) {
        n = n.negate();
      }
      if ((i % 4) == 0) {
        d = d.negate();
      }
      divN[i] = conInteger(n);
      divD[i] = conInteger(d);
    }
    Fiber f = fiber();
    int reps = 20000;
    long t0 = System.nanoTime();
    for (int k = 0; k < reps; k++) {
      for (int i = 0; i < 16; i++) {
        if (!IntegerFastOps.evalPairToScratch(f, IntegerFastOps.QUOT_REM,
            divN[i], divD[i], INFO_IS, INFO_IP, INFO_IN)) {
          throw new AssertionError("RtsIntegerDivShortCheck: smoke quotrem declined");
        }
      }
    }
    long t1 = System.nanoTime();
    for (int k = 0; k < reps; k++) {
      for (int i = 0; i < 16; i++) {
        if (IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.DIV,
            divN[i], divD[i], INFO_IS, INFO_IP, INFO_IN) == null) {
          throw new AssertionError("RtsIntegerDivShortCheck: smoke div declined");
        }
      }
    }
    long t2 = System.nanoTime();
    System.out.println("perf divshort-quotrem-ns-per-op " + ((t1 - t0) / (reps * 16)));
    System.out.println("perf divshort-div-ns-per-op " + ((t2 - t1) / (reps * 16)));
    ok("divshort-perf-smoke-completes");
  }

  public static void main(String[] args) {
    singleDivisionPairs();
    singleWordMixed();
    canonicalPacks();
    magnitudeShortcuts();
    divZeroDeclines();
    refusalShapes();
    perfSmoke();
    System.out.println("RtsIntegerDivShortCheck: all checks passed");
  }
}
