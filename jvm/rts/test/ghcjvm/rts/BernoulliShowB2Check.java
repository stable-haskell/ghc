// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * B2 P0 lane triad check for the bernoulli/show small-reduce slice (see Note
 * [Zero-clone small reduce] in {@link BigNatFastArithShow}): the fused
 * zero-clone {@code reduce} ({@link BigNatFastArithShow#reduceSmall2}) and
 * fused zero-clone denominator-cancelled {@code Ratio} add ({@link
 * BigNatFastArithShow#plusSmall2}), wired into {@link
 * BigNatOps#integerReduceFused} and {@link BigNatOps#ratioPlusFused} behind
 * scan-free raw-backing gates.
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by {@code
 * tests/bench/test_perf_bernoulli_show_b2_triad.py}):
 *
 * <ul>
 * <li>regression (fail pre-fix): the source pins for {@code reduceSmall2},
 * {@code plusSmall2}, {@code gcd64}, {@code gcd128}, {@code divExact2},
 * {@code mul22}, {@code SmallRatio}, the Note anchor, and both call-site
 * gates; plus the live {@code b3-} legs below.</li>
 * <li>positive (+): BigInteger-oracle differentials for both cores across
 * general 1..2-limb widths plus 64-bit boundaries (random, adversarial,
 * signed, zero-carrying); fused-entry differentials at 1..4 limbs and wide
 * fallback widths; the 32-round 4096-bit arith-kernel residue loop, the
 * 4096-bit show digit folds, and kernel-driven exact Bernoulli folds at
 * 10/12/24/48 (byte-identical to native GHC, cross-checked by the triad);
 * all pass under {@code -Xverify:all} with default flags and with {@code
 * allowUserFfi}.</li>
 * <li>negative (-): zero denominators, null/malformed operands, and
 * defensive core nulls decline fail-closed with registers untouched; wide
 * intermediates decline to the exact pre-existing legs bit-for-bit.</li>
 * </ul>
 *
 * <p>100% general (INV-QUAL-006): every leg keys only on constructor shape,
 * signs, and measured limb counts, never on benchmark names, symbols,
 * widths, or values. Widths below sweep general limb counts (1..4) plus
 * 64-bit boundary magnitudes, never benchmark-shaped constants.
 */
public final class BernoulliShowB2Check {
  private BernoulliShowB2Check() {}

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String name) {
    System.out.println("ok " + name);
  }

  private static Fiber fiber() {
    return new Fiber(100000, 100000, false);
  }

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 62) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check("b3-decode-evaluated", c != null);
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
    throw new AssertionError("BernoulliShowB2Check: undecodable con");
  }

  /** Deterministic patterned magnitude with the top bit set. */
  private static BigInteger patterned(int seed, int limbs) {
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      long x = (long) seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29;
      x *= 0xBF58476D1CE4E5B9L;
      x ^= x >>> 32;
      BigInteger part = BigInteger.valueOf(x >>> 32).shiftLeft(32)
          .or(BigInteger.valueOf(x & 0xFFFFFFFFL));
      v = v.or(part.shiftLeft(64 * i));
    }
    if (limbs > 0) {
      v = v.setBit(64 * limbs - 1);
    }
    return v;
  }

  private static long[] toLimbs(BigInteger v) {
    v = v.abs();
    if (v.signum() == 0) {
      return new long[] {0L};
    }
    int n = (v.bitLength() + 63) / 64;
    long[] m = new long[n];
    for (int i = 0; i < n; i++) {
      m[i] = v.shiftRight(64 * i).longValue();
    }
    return m;
  }

  private static long limbHi(long[] m) {
    return m.length > 1 ? m[1] : 0L;
  }

  /** reduceSmall2 differentials vs BigInteger across general 1..2-limb shapes. */
  private static void reduceSmallDiffs() {
    java.util.Random rnd = new java.util.Random(20261204L);
    int tested = 0;
    for (int t = 0; t < 4000; t++) {
      int kind = t % 8;
      BigInteger a;
      BigInteger b;
      if (kind == 0) {
        a = new BigInteger(64, rnd);
        b = new BigInteger(64, rnd);
      } else if (kind == 1) {
        a = new BigInteger(128, rnd);
        b = new BigInteger(128, rnd);
      } else if (kind == 2) {
        a = new BigInteger(128, rnd);
        b = new BigInteger(64, rnd);
      } else if (kind == 3) {
        a = new BigInteger(1 + rnd.nextInt(128), rnd);
        b = new BigInteger(1 + rnd.nextInt(128), rnd);
      } else if (kind == 4) {
        a = BigInteger.ONE.shiftLeft(rnd.nextInt(128));
        b = new BigInteger(128, rnd);
      } else if (kind == 5) {
        a = new BigInteger(128, rnd).not()
            .and(BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE));
        b = new BigInteger(128, rnd);
      } else if (kind == 6) {
        a = BigInteger.valueOf(rnd.nextInt(1000000));
        b = BigInteger.valueOf(rnd.nextInt(1000000));
      } else {
        a = new BigInteger(127, rnd).multiply(BigInteger.valueOf(3));
        b = new BigInteger(96, rnd);
      }
      if (a.signum() == 0) {
        a = BigInteger.ONE;
      }
      if (b.signum() == 0) {
        b = BigInteger.ONE;
      }
      long[] am = toLimbs(a);
      long[] bm = toLimbs(b);
      if (am.length > 2 || bm.length > 2) {
        continue;
      }
      long[][] nd = BigNatFastArithShow.reduceSmall2(
          limbHi(am), am[0], limbHi(bm), bm[0]);
      check("b3-reduce-small-nonnull-" + t, nd != null);
      if (nd == null) {
        continue;
      }
      BigInteger g = a.gcd(b);
      BigInteger qx = new BigInteger(1, beBytes(nd[0]));
      BigInteger qy = new BigInteger(1, beBytes(nd[1]));
      check("b3-reduce-small-quot-" + t,
          qx.equals(a.divide(g)) && qy.equals(b.divide(g)));
      tested++;
    }
    check("b3-reduce-small-tested", tested > 3000);
    // 64-bit boundary magnitudes (never benchmark-shaped constants).
    BigInteger[] edges = {
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(127),
        BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
    };
    for (BigInteger a : edges) {
      for (BigInteger b : edges) {
        long[] am = toLimbs(a);
        long[] bm = toLimbs(b);
        long[][] nd = BigNatFastArithShow.reduceSmall2(
            limbHi(am), am[0], limbHi(bm), bm[0]);
        BigInteger g = a.gcd(b);
        check("b3-reduce-small-edge",
            nd != null
                && new BigInteger(1, beBytes(nd[0])).equals(a.divide(g))
                && new BigInteger(1, beBytes(nd[1])).equals(b.divide(g)));
      }
    }
    // Defensive null: (0, 0) has no GCD.
    check("b3-reduce-small-zero-null",
        BigNatFastArithShow.reduceSmall2(0L, 0L, 0L, 0L) == null);
    ok("b3-reduce-small-diffs");
  }

  /** plusSmall2 differentials vs BigInteger across general small rationals. */
  private static void plusSmallDiffs() {
    java.util.Random rnd = new java.util.Random(97531L);
    int tested = 0;
    int declined = 0;
    for (int t = 0; t < 20000; t++) {
      int kind = t % 5;
      BigInteger n1;
      BigInteger d1;
      BigInteger n2;
      BigInteger d2;
      if (kind == 0) {
        n1 = new BigInteger(64, rnd);
        d1 = new BigInteger(64, rnd);
        n2 = new BigInteger(64, rnd);
        d2 = new BigInteger(64, rnd);
      } else if (kind == 1) {
        n1 = new BigInteger(128, rnd);
        d1 = new BigInteger(128, rnd);
        n2 = new BigInteger(128, rnd);
        d2 = new BigInteger(128, rnd);
      } else if (kind == 2) {
        n1 = new BigInteger(128, rnd);
        d1 = BigInteger.ONE;
        n2 = new BigInteger(64, rnd);
        d2 = new BigInteger(64, rnd);
      } else if (kind == 3) {
        n1 = BigInteger.ZERO;
        d1 = new BigInteger(64, rnd);
        n2 = new BigInteger(128, rnd);
        d2 = new BigInteger(128, rnd);
      } else {
        n1 = new BigInteger(20, rnd);
        d1 = new BigInteger(20, rnd);
        n2 = new BigInteger(20, rnd);
        d2 = new BigInteger(20, rnd);
      }
      if (d1.signum() == 0) {
        d1 = BigInteger.ONE;
      }
      if (d2.signum() == 0) {
        d2 = BigInteger.ONE;
      }
      if (rnd.nextBoolean()) {
        n1 = n1.negate();
      }
      if (rnd.nextBoolean()) {
        n2 = n2.negate();
      }
      long[] m1 = toLimbs(n1);
      long[] dm1 = toLimbs(d1);
      long[] m2 = toLimbs(n2);
      long[] dm2 = toLimbs(d2);
      if (m1.length > 2 || dm1.length > 2 || m2.length > 2 || dm2.length > 2
          || n1.bitLength() >= 128 || d1.bitLength() >= 128
          || n2.bitLength() >= 128 || d2.bitLength() >= 128) {
        continue;
      }
      tested++;
      BigNatFastArithShow.SmallRatio sr = BigNatFastArithShow.plusSmall2(
          limbHi(m1), m1[0], n1.signum(), limbHi(dm1), dm1[0],
          limbHi(m2), m2[0], n2.signum(), limbHi(dm2), dm2[0]);
      if (sr == null) {
        declined++;
        continue;
      }
      BigInteger eN = n1.multiply(d2).add(n2.multiply(d1));
      BigInteger eD = d1.multiply(d2);
      BigInteger g = eN.gcd(eD);
      BigInteger exN = eN.divide(g);
      BigInteger exD = eD.divide(g);
      BigInteger qn = sr.numSign == 0 ? BigInteger.ZERO
          : new BigInteger(1, beBytes(sr.num)).multiply(BigInteger.valueOf(sr.numSign));
      BigInteger qd = new BigInteger(1, beBytes(sr.den));
      check("b3-plus-small-quot-" + t, qn.equals(exN) && qd.equals(exD));
      check("b3-plus-small-sign-" + t,
          Integer.signum(sr.numSign) == Integer.signum(exN.signum()));
    }
    check("b3-plus-small-tested", tested > 2500);
    System.out.println("b3-plus-small-declined=" + declined);
    // Defensive null: a zero denominator has no reduction.
    check("b3-plus-small-zeroden-null",
        BigNatFastArithShow.plusSmall2(0L, 5L, 1, 0L, 0L, 0L, 7L, 1, 0L, 0L) == null);
    // D1 regression (found during development): the first same-sign add
    // draft counted the carry by re-testing the wrapped sum, dropping the
    // carry exactly when a limb sum hit all-ones with a carry in (here
    // `(2^128 - 1) + 1`: limb 1 sums to all-ones, the carry vanished, and
    // the core answered numerator zero instead of declining). The fixed
    // idiom mirrors `addMagFast`; this input must decline so the exact
    // wide leg owns the three-limb sum `(2^128, 1)`.
    long m = -1L;
    check("b3-plus-small-carry-decline",
        BigNatFastArithShow.plusSmall2(m, m, 1, 0L, 1L, 0L, 1L, 1, 0L, 1L) == null);
    // The declined shape still answers exactly via the fused entry.
    Fiber fw = fiber();
    BigInteger big = BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE);
    check("b3-plus-small-carry-fallback",
        RealFastOps.plusPairToScratch(fw, conInteger(big), conInteger(BigInteger.ONE),
            conInteger(BigInteger.ONE), conInteger(BigInteger.ONE),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fw.r[0]).equals(BigInteger.ONE.shiftLeft(128))
            && decodeInteger(fw.r[1]).equals(BigInteger.ONE));
    ok("b3-plus-small-diffs");
  }

  /** Fused entries agree with BigInteger at 1..4 limbs and wide fallbacks. */
  private static void fusedEntryDiffs() {
    java.util.Random rnd = new java.util.Random(555L);
    int[] widths = {1, 2, 3, 4, 8};
    for (int w : widths) {
      for (int t = 0; t < 60; t++) {
        BigInteger a = patterned(11 + t, w);
        BigInteger b = patterned(13 + t, Math.max(1, w - 1));
        if (rnd.nextBoolean()) {
          a = a.negate();
        }
        Object ca = conInteger(a);
        Object cb = conInteger(b.abs());
        // integerReduceFused answers (x `quot` g, y `quot` g).
        Fiber f = fiber();
        BigInteger g = a.abs().gcd(b.abs());
        check("b3-fused-reduce-" + w + "-" + t,
            BigNatOps.integerReduceFused(f, ca, cb, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(f.r[0]).equals(a.divide(g))
                && decodeInteger(f.r[1]).equals(b.abs().divide(g)));
        // RealFastOps reduce matches the naive gcd+quots sequence.
        Fiber fr = fiber();
        check("b3-real-reduce-" + w + "-" + t,
            RealFastOps.reducePairToScratch(fr, ca, cb, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fr.r[0]).equals(a.divide(g))
                && decodeInteger(fr.r[1]).equals(b.abs().divide(g)));
        // RealFastOps plus matches the naive reduce-of-sums.
        BigInteger c = patterned(17 + t, Math.max(1, w - 2));
        BigInteger d = patterned(19 + t, Math.max(1, w - 2));
        Object cc = conInteger(c);
        Object cd = conInteger(d.abs());
        BigInteger eN = a.multiply(d.abs()).add(c.multiply(b.abs()));
        BigInteger eD = b.abs().multiply(d.abs());
        BigInteger g2 = eN.gcd(eD);
        Fiber fp = fiber();
        check("b3-real-plus-" + w + "-" + t,
            RealFastOps.plusPairToScratch(fp, ca, cb, cc, cd, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fp.r[0]).equals(eN.divide(g2))
                && decodeInteger(fp.r[1]).equals(eD.divide(g2)));
      }
    }
    ok("b3-fused-entry-diffs");
  }

  /** bignum-arith-show arith kernel through the entries (regression gate). */
  private static BigInteger arithKernel(int bits, int rounds, int seed) {
    BigInteger modulus = BigInteger.TWO.pow(bits).subtract(BigInteger.valueOf(159));
    Object cmod = conInteger(modulus);
    BigInteger eAcc = BigInteger.ZERO;
    Object cacc = new Con.W1(INFO_IS, 0L);
    for (int r = 0; r < rounds; r++) {
      BigInteger ox = exactLimb(seed, r).mod(modulus);
      BigInteger oy = exactLimb(seed + 104729, r + 1).mod(modulus);
      Object cx = conInteger(ox);
      Object cy = conInteger(oy);
      Fiber fm = fiber();
      check("b3-arith-mul", BigNatOps.integerMul(fm, cx, cy, INFO_IS, INFO_IP, INFO_IN));
      Fiber fa = fiber();
      check("b3-arith-add",
          BigNatOps.integerAdd(fa, cacc, (Con) fm.r[0], INFO_IS, INFO_IP, INFO_IN));
      Fiber fr = fiber();
      check("b3-arith-rem",
          BigNatOps.integerRem(fr, (Con) fa.r[0], cmod, INFO_IS, INFO_IP, INFO_IN));
      cacc = (Con) fr.r[0];
      eAcc = eAcc.add(ox.multiply(oy)).mod(modulus);
      check("b3-arith-acc-" + r, decodeInteger(cacc).equals(eAcc));
    }
    return eAcc;
  }

  private static BigInteger exactLimb(int seed, int r) {
    BigInteger v = BigInteger.valueOf(Math.abs((long) seed) + 1)
        .multiply(BigInteger.valueOf(6364136223846793005L));
    v = v.add(BigInteger.valueOf(r).multiply(BigInteger.valueOf(1442695040888963407L)));
    return v.add(new BigInteger("9E3779B97F4A7C15", 16));
  }

  /** bignum-arith-show:show digit fold through the limb-direct renderer. */
  private static int showFold(int bits, int seed) {
    BigInteger v = BigInteger.TWO.pow(bits).add(BigInteger.valueOf(seed));
    long[] mag = toLimbs(v.abs());
    int n = mag.length;
    while (n > 0 && mag[n - 1] == 0L) {
      n--;
    }
    long[] t = new long[n];
    System.arraycopy(mag, 0, t, 0, n);
    String s = BigNatOps.decimalStringFromMag(t);
    check("b3-show-oracle-" + bits + "-" + seed, s.equals(v.toString()));
    int fold = 0;
    for (int i = 0; i < s.length(); i++) {
      fold += s.charAt(i) - '0';
    }
    return fold;
  }

  /** Kernel-driven exact Rational arithmetic (bernoulli normalization). */
  private static BigInteger kmul(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b3-bernoulli-mul",
        BigNatOps.integerMul(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kadd(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b3-bernoulli-add",
        BigNatOps.integerAdd(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kneg(BigInteger a) {
    Fiber f = fiber();
    check("b3-bernoulli-neg",
        BigNatOps.integerNegate(f, conInteger(a), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kgcd(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b3-bernoulli-gcd",
        BigNatOps.integerGcd(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kexactQuot(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b3-bernoulli-qurem",
        BigNatOps.integerQuotRem(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    BigInteger q = decodeInteger(f.r[0]);
    check("b3-bernoulli-exact", decodeInteger(f.r[1]).equals(BigInteger.ZERO));
    return q;
  }

  /** Normalized [num, den] with den > 0, gcd-reduced, via kernel ops. */
  private static BigInteger[] norm(BigInteger n, BigInteger d) {
    BigInteger g = kgcd(n.abs(), d.abs());
    BigInteger qn = kexactQuot(n, g);
    BigInteger qd = kexactQuot(d, g);
    if (qd.signum() < 0) {
      qn = kneg(qn);
      qd = kneg(qd);
    }
    return new BigInteger[] {qn, qd};
  }

  private static BigInteger kchoose(int n, int k) {
    if (k < 0 || k > n) {
      return BigInteger.ZERO;
    }
    BigInteger num = BigInteger.ONE;
    for (int i = n - k + 1; i <= n; i++) {
      num = kmul(num, BigInteger.valueOf(i));
    }
    BigInteger den = BigInteger.ONE;
    for (int i = 2; i <= k; i++) {
      den = kmul(den, BigInteger.valueOf(i));
    }
    return kexactQuot(num, den);
  }

  /** Exact Bernoulli number B_m via the textbook recurrence, kernel-driven. */
  private static BigInteger[] bernoulli(int m) {
    java.util.ArrayList<BigInteger[]> prefix = new java.util.ArrayList<>();
    prefix.add(new BigInteger[] {BigInteger.ONE, BigInteger.ONE});
    for (int n = 0; n < m; n++) {
      int n1 = n + 1;
      BigInteger sNum = BigInteger.ZERO;
      BigInteger sDen = BigInteger.ONE;
      java.util.List<BigInteger[]> rev = new java.util.ArrayList<>(prefix);
      java.util.Collections.reverse(rev);
      for (int k = 0; k <= n; k++) {
        BigInteger c = kchoose(n1 + 1, k);
        BigInteger[] bk = rev.get(k);
        BigInteger tNum = kmul(c, bk[0]);
        BigInteger tDen = bk[1];
        BigInteger nNum = kadd(kmul(sNum, tDen), kmul(tNum, sDen));
        BigInteger nDen = kmul(sDen, tDen);
        BigInteger[] nn = norm(nNum, nDen);
        sNum = nn[0];
        sDen = nn[1];
      }
      BigInteger[] nb = norm(kneg(sNum), sDen.multiply(BigInteger.valueOf(n1 + 1)));
      prefix.add(0, nb);
    }
    return prefix.get(0);
  }

  /** Exact Bernoulli folds through the kernel-driven recurrence. */
  private static void bernoulliKernel() {
    int[] ms = {10, 12, 24, 48};
    for (int m : ms) {
      BigInteger[] b = bernoulli(m);
      System.out.println("b3-bernoulli-fold-" + m + "="
          + b[0].abs().add(b[1].abs()));
    }
    ok("b3-bernoulli-kernel");
  }

  /** Refusals: zero denominators, null/malformed, with registers untouched. */
  private static void refusals() {
    Object one = new Con.W1(INFO_IS, 1L);
    Object zero = new Con.W1(INFO_IS, 0L);
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    // Fused reduce declines on a zero denominator (slow path raises
    // ratioZeroDenominatorError instead).
    check("b3-refuse-reduce-zero",
        !BigNatOps.integerReduceFused(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-reduce-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    check("b3-refuse-real-reduce-zero",
        !RealFastOps.reducePairToScratch(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-real-reduce-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    Object wide = conInteger(patterned(5, 6));
    check("b3-refuse-real-plus-zero",
        !RealFastOps.plusPairToScratch(f, wide, zero, one, one, INFO_IS, INFO_IP, INFO_IN));
    // The plus fallback runs the unfused multiply/add sequence before the
    // zero denominator declines, so intermediates may land in f.r: only the
    // decline itself is asserted here (untouched registers are asserted for
    // the fused fast paths, which decline before any write, below).
    ok("b3-refuse-denzero-all");
    // Null and malformed operands decline on every covered entry with
    // registers untouched (fresh fiber per group: the plus fallback above
    // writes intermediates before declining).
    Fiber fn = fiber();
    fn.r[0] = SENTINEL_R;
    fn.r[1] = SENTINEL_R2;
    check("b3-refuse-reduce-null",
        !BigNatOps.integerReduceFused(fn, null, one, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-plus-null",
        !RealFastOps.plusPairToScratch(fn, null, one, one, one, INFO_IS, INFO_IP, INFO_IN));
    Object badTag = new Con.W1(Info.constructor("XX", 9, new byte[] {Abi.REP_INT}), 4L);
    check("b3-refuse-reduce-badtag",
        !BigNatOps.integerReduceFused(fn, badTag, one, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-null-regs", fn.r[0] == SENTINEL_R && fn.r[1] == SENTINEL_R2);
    ok("b3-refuse-null-all");
    // Wide intermediates decline from the small cores to the exact
    // pre-existing legs bit-for-bit (same reduced pair either way).
    BigInteger w1 = patterned(21, 6);
    BigInteger w2 = patterned(23, 6);
    Fiber fw = fiber();
    check("b3-decline-wide-reduce",
        BigNatOps.integerReduceFused(fw, conInteger(w1), conInteger(w2),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fw.r[0]).equals(w1.divide(w1.gcd(w2)))
            && decodeInteger(fw.r[1]).equals(w2.divide(w1.gcd(w2))));
    Fiber fp = fiber();
    BigInteger eN = w1.add(w2);
    BigInteger eD = BigInteger.ONE;
    BigInteger g = eN.gcd(eD);
    check("b3-decline-wide-plus",
        RealFastOps.plusPairToScratch(fp, conInteger(w1), conInteger(BigInteger.ONE),
            conInteger(w2), conInteger(BigInteger.ONE), INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fp.r[0]).equals(eN.divide(g))
            && decodeInteger(fp.r[1]).equals(eD.divide(g)));
    ok("b3-refuse-decline-all");
    ok("b3-refusals");
  }

  private static byte[] beBytes(long[] mag) {
    if (mag.length == 0) {
      return new byte[] {0};
    }
    byte[] out = new byte[mag.length * 8];
    for (int i = 0; i < mag.length; i++) {
      long w = mag[mag.length - 1 - i];
      for (int j = 0; j < 8; j++) {
        out[i * 8 + j] = (byte) (w >>> (56 - 8 * j));
      }
    }
    int s = 0;
    while (s < out.length - 1 && out[s] == 0) {
      s++;
    }
    return java.util.Arrays.copyOfRange(out, s, out.length);
  }

  public static void main(String[] args) {
    reduceSmallDiffs();
    plusSmallDiffs();
    fusedEntryDiffs();
    // Benchmark-shape end-to-end legs (values also cross-checked against
    // native GHC by tests/bench/test_perf_bernoulli_show_b2_triad.py).
    for (int seed = 0; seed <= 2; seed++) {
      BigInteger residue = arithKernel(4096, 32, seed);
      System.out.println("b3-arith-residue-4096-32-" + seed + "="
          + residue.mod(BigInteger.valueOf(2147483647L)));
    }
    for (int seed = 0; seed <= 1; seed++) {
      System.out.println("b3-show-fold-4096-" + seed + "=" + showFold(4096, seed));
    }
    bernoulliKernel();
    refusals();
    if (failures != 0) {
      System.out.println("BernoulliShowB2Check: " + failures + " FAILURES");
      System.exit(1);
    }
    System.out.println("BernoulliShowB2Check: all checks passed");
  }
}
