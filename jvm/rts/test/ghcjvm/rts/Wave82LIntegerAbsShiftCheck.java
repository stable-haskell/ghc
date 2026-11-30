// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * W82L1 check: general zero-copy {@code integerAbs} (canonical alias/share
 * legs) plus exact-size backing in the power-of-two shift multiply
 * ({@link BigNatOps} shift fusion), exercised through the signed
 * multi-limb {@code quotRem}/{@code divMod} shapes of the
 * {@code integer-divmod} family.
 *
 * <p>Mandatory INV-QUAL-007 triad, explicitly labeled:
 * <ol>
 *   <li><b>REGRESSION leg</b> ({@code divmod-abs-*} / {@code
 *   divmod-shift-exact-*} markers): the new behavior the pre-fix tree
 *   lacks -- {@code abs} of a canonical non-negative wide value answers
 *   the identical {@code Con}, {@code abs} of a canonical negative wide
 *   value shares the input {@code ByteArray} under a fresh positive
 *   constructor, zero answers {@code IS(0)}, and every {@code x * 2^s}
 *   shift product stays bit-identical to {@link BigInteger#multiply} in
 *   both orders with canonical shapes and frozen inputs.</li>
 *   <li><b>POSITIVE (+) leg</b>: valid general behavior -- {@code abs}
 *   over boundary magnitudes ({@code 2^63}/{@code 2^64}/{@code 2^128}/
 *   {@code 2^256} crossings, {@code Long.MIN_VALUE}, multi-thousand-bit
 *   values) plus a seeded randomized 1..8-limb corpus, full {@code
 *   quotRem}/{@code divMod} pair parity (reconstruction, remainder
 *   bound, sign laws) against the {@link BigInteger} oracle, and the
 *   shift-multiply boundary/randomized grids.</li>
 *   <li><b>NEGATIVE (-) leg</b>: deterministic refusal -- divide-by-zero
 *   on every pair/single entry with untouched registers, unevaluated
 *   thunks and malformed (wrong-tag, null, ragged) inputs refused, and
 *   the alias invariants ({@code abs} never mutates its input, outputs
 *   canonical, non-canonical inputs still canonicalize).</li>
 * </ol>
 *
 * <p>100% general-purpose shapes (INV-QUAL-006): gating is only on
 * effective limb counts and canonicity -- no benchmark names, symbol
 * names, modulus constants, or shape special-casing anywhere in this
 * check or in the legs it exercises.
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed
 * seeds). Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.Wave82LIntegerAbsShiftCheck} in both default and
 * {@code -Dghcjvm.fastRuntime=true} modes. Prints one deterministic
 * summary line per leg plus a final PASS line; any mismatch throws.
 */
public final class Wave82LIntegerAbsShiftCheck {
  private Wave82LIntegerAbsShiftCheck() {}

  private static int passed;

  private static void check(String label, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w82l1-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave82LIntegerAbsShiftCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave82LIntegerAbsShiftCheck: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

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
    check("decode-evaluated", c != null, "null con");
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
    throw new AssertionError("Wave82LIntegerAbsShiftCheck: undecodable con");
  }

  private static boolean isCanonicalShape(Con c) {
    if (c instanceof Con.W1) {
      return true;
    }
    if (!(c instanceof Con.R1 r) || !(r.r0 instanceof ByteArray ba)) {
      return false;
    }
    int len = ba.length();
    if (len == 0 || (len & 7) != 0) {
      return false;
    }
    if (ba.readInt64(len - 8) == 0L) {
      return false;
    }
    BigInteger v = decodeInteger(c);
    if (c.info.tag == 2) {
      return v.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0;
    }
    if (c.info.tag == 3) {
      return v.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0;
    }
    return false;
  }

  private static ByteArray backingOf(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      return ba;
    }
    return null;
  }

  /** abs differential with canonical-shape and input-immutability pins. */
  private static void checkAbs(String tag, BigInteger v) {
    Object c = conInteger(v);
    BigInteger frozen = decodeInteger(c);
    Fiber f = fiber();
    check(tag + "-runs", BigNatOps.integerAbs(f, c, INFO_IS, INFO_IP, INFO_IN),
        "v=" + v);
    Con got = (Con) f.r[0];
    check(tag + "-value", decodeInteger(got).equals(v.abs()), "v=" + v);
    check(tag + "-canonical", isCanonicalShape(got), "v=" + v);
    check(tag + "-frozen", decodeInteger(c).equals(frozen), "v=" + v);
  }

  /** Truncating oracle pair. */
  private static BigInteger[] oracleQuotRem(BigInteger n, BigInteger d) {
    return n.divideAndRemainder(d);
  }

  /** Flooring oracle pair derived from the truncating one. */
  private static BigInteger[] oracleDivMod(BigInteger n, BigInteger d) {
    BigInteger[] qr = n.divideAndRemainder(d);
    if (!qr[1].equals(BigInteger.ZERO) && ((qr[1].signum() < 0) != (d.signum() < 0))) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(d);
    }
    return qr;
  }

  /** Full pair differential with the benchmark's own reconstruction/bound/sign laws. */
  private static void checkPair(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    BigInteger[] tq = oracleQuotRem(n, d);
    BigInteger[] fl = oracleDivMod(n, d);
    Fiber f1 = fiber();
    check(tag + "-quotrem-runs",
        BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN),
        "n=" + n + " d=" + d);
    check(tag + "-quotrem-q", decodeInteger(f1.r[0]).equals(tq[0]), "n=" + n + " d=" + d);
    check(tag + "-quotrem-r", decodeInteger(f1.r[1]).equals(tq[1]), "n=" + n + " d=" + d);
    Fiber f2 = fiber();
    check(tag + "-divmod-runs",
        BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN),
        "n=" + n + " d=" + d);
    check(tag + "-divmod-q", decodeInteger(f2.r[0]).equals(fl[0]), "n=" + n + " d=" + d);
    check(tag + "-divmod-r", decodeInteger(f2.r[1]).equals(fl[1]), "n=" + n + " d=" + d);
    check(tag + "-quotrem-reconstruct", tq[0].multiply(d).add(tq[1]).equals(n),
        "n=" + n + " d=" + d);
    check(tag + "-divmod-reconstruct", fl[0].multiply(d).add(fl[1]).equals(n),
        "n=" + n + " d=" + d);
    check(tag + "-divmod-bound",
        fl[1].abs().compareTo(d.abs()) < 0
            && (fl[1].signum() == 0 || fl[1].signum() == d.signum()),
        "n=" + n + " d=" + d);
    check(tag + "-quotrem-bound",
        tq[1].abs().compareTo(d.abs()) < 0
            && (tq[1].signum() == 0 || tq[1].signum() == n.signum() || n.signum() == 0),
        "n=" + n + " d=" + d);
  }

  /** Shift-multiply differential (both orders) with canonical-shape pins. */
  private static void checkShiftMul(String tag, BigInteger x, int s) {
    BigInteger p2 = BigInteger.ONE.shiftLeft(s);
    for (int k = 0; k < 4; k++) {
      BigInteger xx = (k & 1) != 0 ? x.negate() : x;
      BigInteger pp = (k & 2) != 0 ? p2.negate() : p2;
      BigInteger exp = xx.multiply(pp);
      Object cx = conInteger(xx);
      Object cp = conInteger(pp);
      BigInteger frozenX = decodeInteger(cx);
      BigInteger frozenP = decodeInteger(cp);
      Fiber f = fiber();
      check(tag + "-runs-" + k,
          BigNatOps.integerMul(f, cx, cp, INFO_IS, INFO_IP, INFO_IN),
          "x=" + xx + " s=" + s);
      Con got = (Con) f.r[0];
      check(tag + "-value-" + k, decodeInteger(got).equals(exp), "x=" + xx + " s=" + s);
      check(tag + "-canonical-" + k, isCanonicalShape(got), "x=" + xx + " s=" + s);
      Fiber fr = fiber();
      check(tag + "-comm-runs-" + k,
          BigNatOps.integerMul(fr, cp, cx, INFO_IS, INFO_IP, INFO_IN),
          "x=" + xx + " s=" + s);
      check(tag + "-comm-value-" + k,
          decodeInteger(fr.r[0]).equals(exp), "x=" + xx + " s=" + s);
      check(tag + "-frozen-x-" + k, decodeInteger(cx).equals(frozenX), "x=" + xx);
      check(tag + "-frozen-p-" + k, decodeInteger(cp).equals(frozenP), "s=" + s);
    }
  }

  public static void main(String[] args) {
    BigInteger[] edges = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(127), BigInteger.valueOf(-128),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(128), BigInteger.ONE.shiftLeft(128).negate(),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(999)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)),
        BigInteger.ONE.shiftLeft(200).negate().subtract(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(256).add(BigInteger.valueOf(99)),
        BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)),
        BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)).negate(),
    };
    // ---------------- REGRESSION: abs zero-copy identity ----------------
    for (BigInteger v : edges) {
      if (v.signum() <= 0 || v.bitLength() <= 63) {
        continue;
      }
      Object c = conInteger(v);
      Fiber f = fiber();
      check("abs-alias-runs", BigNatOps.integerAbs(f, c, INFO_IS, INFO_IP, INFO_IN),
          "v=" + v);
      check("abs-alias-positive-identity", f.r[0] == c, "v=" + v);
    }
    ok("divmod-abs-alias-positive");
    for (BigInteger v : edges) {
      if (v.signum() >= 0 || v.bitLength() <= 63) {
        continue;
      }
      Object c = conInteger(v);
      ByteArray inBa = backingOf(c);
      Fiber f = fiber();
      check("abs-share-runs", BigNatOps.integerAbs(f, c, INFO_IS, INFO_IP, INFO_IN),
          "v=" + v);
      Con out = (Con) f.r[0];
      check("abs-share-negative-tag", out.info == INFO_IP, "v=" + v);
      check("abs-share-negative-backing", backingOf(out) == inBa, "v=" + v);
      check("abs-share-negative-value", decodeInteger(out).equals(v.abs()), "v=" + v);
    }
    ok("divmod-abs-share-negative");
    // An empty-backing IP is not a valid Integer (zero is IS(0) only):
    // abs refuses it fail-closed with untouched registers, exactly like
    // every other entry's isValidIntCon gate.
    Object zeroWide = new Con.R1(INFO_IP, new ByteArray(0));
    Fiber fz = fiber();
    fz.r[0] = SENTINEL_R;
    check("abs-zero-backing-refuses",
        !BigNatOps.integerAbs(fz, zeroWide, INFO_IS, INFO_IP, INFO_IN)
            && fz.r[0] == SENTINEL_R,
        "zero-wide");
    ok("divmod-abs-zero-normalizes");
    // ---------------- REGRESSION: shift-mul exact parity ----------------
    int[] shifts = {1, 2, 7, 63, 64, 65, 127, 128, 200, 256, 1000, 4096};
    BigInteger[] shiftBases = {
        BigInteger.valueOf(3), BigInteger.valueOf(1000000007L),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(9)),
        BigInteger.ONE.shiftLeft(256).subtract(BigInteger.valueOf(1)),
    };
    for (BigInteger b : shiftBases) {
      for (int s : shifts) {
        checkShiftMul("shift-exact", b, s);
      }
    }
    ok("divmod-shift-exact-parity");
    checkShiftMul("shift-pow2-square", BigInteger.ONE.shiftLeft(200).add(BigInteger.ONE), 200);
    checkShiftMul("shift-pow2-square-neg", BigInteger.ONE.shiftLeft(129), 129);
    checkShiftMul("shift-minvalue-times-pow2", BigInteger.valueOf(Long.MIN_VALUE), 63);
    checkShiftMul("shift-neg2pow63", BigInteger.ONE.shiftLeft(63).negate(), 1);
    ok("divmod-shift-pow2-mul-differential");
    // ---------------- POSITIVE: boundary abs + corpus ----------------
    for (BigInteger v : edges) {
      checkAbs("abscorpus", v);
      if (!v.equals(BigInteger.ZERO)) {
        checkAbs("abscorpus-neg", v.negate());
      }
    }
    ok("divmod-abs-differential-edges");
    Random rnd = new Random(8211L);
    for (int i = 0; i < 120; i++) {
      int limbs = 1 + rnd.nextInt(8);
      BigInteger v = BigInteger.ZERO;
      for (int l = 0; l < limbs; l++) {
        v = v.shiftLeft(64).or(new BigInteger(64, rnd));
      }
      if (rnd.nextBoolean()) {
        v = v.negate();
      }
      checkAbs("abscorpus-rand", v);
    }
    ok("divmod-abs-differential-corpus");
    // ---------------- POSITIVE: pair parity over boundary shapes ----------------
    BigInteger p64 = BigInteger.ONE.shiftLeft(64);
    BigInteger p130 = BigInteger.ONE.shiftLeft(130);
    BigInteger p200 = BigInteger.ONE.shiftLeft(200);
    BigInteger[][] pairCases = {
        {p130.add(BigInteger.valueOf(12345)), p64.add(BigInteger.valueOf(7))},
        {p130.add(BigInteger.valueOf(12345)).negate(), p64.add(BigInteger.valueOf(7))},
        {p130.add(BigInteger.valueOf(999)), p130.subtract(BigInteger.valueOf(3))},
        {p130.add(BigInteger.valueOf(999)).negate(), p130.subtract(BigInteger.valueOf(3))},
        {p200.add(BigInteger.valueOf(5)), BigInteger.valueOf(1000000007L)},
        {p200.add(BigInteger.valueOf(5)).negate(), BigInteger.valueOf(1000000007L)},
        {p200.subtract(BigInteger.valueOf(7)), p200.add(BigInteger.valueOf(101))},
        {BigInteger.ONE.shiftLeft(63), BigInteger.valueOf(7)},
        {BigInteger.ONE.shiftLeft(63).negate(), BigInteger.valueOf(7)},
        {p130.add(BigInteger.ONE), p130.add(BigInteger.ONE).negate()},
    };
    for (BigInteger[] c : pairCases) {
      checkPair("pairparity", c[0], c[1]);
    }
    ok("divmod-quotrem-divmod-parity");
    // ---------------- POSITIVE: randomized shift corpus ----------------
    Random srnd = new Random(8212L);
    for (int i = 0; i < 120; i++) {
      int limbs = 1 + srnd.nextInt(8);
      BigInteger v = BigInteger.ZERO;
      for (int l = 0; l < limbs; l++) {
        v = v.shiftLeft(64).or(new BigInteger(64, srnd));
      }
      int s = 1 + srnd.nextInt(4096);
      checkShiftMul("shiftrand", v, s);
    }
    ok("divmod-shift-randomized-corpus");
    // ---------------- NEGATIVE: divide-by-zero refuses ----------------
    BigInteger[] divZeroNs = {
        BigInteger.valueOf(7), BigInteger.ONE.negate(),
        p200.add(BigInteger.valueOf(3)), p200.negate(),
    };
    for (BigInteger n : divZeroNs) {
      Object cn = conInteger(n);
      Object cz = conInteger(BigInteger.ZERO);
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      f1.r[1] = SENTINEL_R2;
      check("divzero-quotrem-refuses",
          !BigNatOps.integerQuotRem(f1, cn, cz, INFO_IS, INFO_IP, INFO_IN)
              && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2,
          "n=" + n);
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      f2.r[1] = SENTINEL_R2;
      check("divzero-divmod-refuses",
          !BigNatOps.integerDivMod(f2, cn, cz, INFO_IS, INFO_IP, INFO_IN)
              && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2,
          "n=" + n);
      Fiber f3 = fiber();
      f3.r[0] = SENTINEL_R;
      check("divzero-quot-refuses",
          !BigNatOps.integerQuot(f3, cn, cz, INFO_IS, INFO_IP, INFO_IN)
              && f3.r[0] == SENTINEL_R,
          "n=" + n);
      Fiber f4 = fiber();
      f4.r[0] = SENTINEL_R;
      check("divzero-div-refuses",
          !BigNatOps.integerDiv(f4, cn, cz, INFO_IS, INFO_IP, INFO_IN)
              && f4.r[0] == SENTINEL_R,
          "n=" + n);
    }
    ok("divmod-div-by-zero-refuses");
    // ---------------- NEGATIVE: malformed inputs fail closed ----------------
    Object seven = conInteger(BigInteger.valueOf(7));
    Fiber fu = fiber();
    fu.r[0] = SENTINEL_R;
    Object ut = unevaluatedThunk();
    check("malformed-unevaluated-numerator-refuses",
        !BigNatOps.integerAbs(fu, ut, INFO_IS, INFO_IP, INFO_IN)
            && fu.r[0] == SENTINEL_R,
        "unevaluated");
    Fiber fu2 = fiber();
    fu2.r[0] = SENTINEL_R;
    fu2.r[1] = SENTINEL_R2;
    check("malformed-unevaluated-pair-refuses",
        !BigNatOps.integerQuotRem(fu2, seven, ut, INFO_IS, INFO_IP, INFO_IN)
            && fu2.r[0] == SENTINEL_R && fu2.r[1] == SENTINEL_R2,
        "unevaluated-denominator");
    Fiber fm = fiber();
    fm.r[0] = SENTINEL_R;
    check("malformed-null-refuses",
        !BigNatOps.integerAbs(fm, null, INFO_IS, INFO_IP, INFO_IN)
            && fm.r[0] == SENTINEL_R,
        "null");
    Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_INT});
    Fiber fm2 = fiber();
    fm2.r[0] = SENTINEL_R;
    check("malformed-wrong-tag-refuses",
        !BigNatOps.integerAbs(fm2, new Con.W1(bad, 5L), INFO_IS, INFO_IP, INFO_IN)
            && fm2.r[0] == SENTINEL_R,
        "wrong-tag");
    ok("divmod-malformed-refuses");
    // ---------------- NEGATIVE: alias invariants ----------------
    for (BigInteger v : edges) {
      if (v.bitLength() <= 63) {
        continue;
      }
      Object c = conInteger(v);
      BigInteger frozen = decodeInteger(c);
      Fiber fa = fiber();
      check("alias-abs-runs",
          BigNatOps.integerAbs(fa, c, INFO_IS, INFO_IP, INFO_IN), "v=" + v);
      check("alias-input-frozen", decodeInteger(c).equals(frozen), "v=" + v);
      check("alias-output-canonical", isCanonicalShape((Con) fa.r[0]), "v=" + v);
    }
    // Non-canonical (ragged, high-zero-limb) inputs still canonicalize.
    ByteArray ragged = ByteArray.wrapWords(new long[]{5L, 0L}, 16);
    Object raggedCon = new Con.R1(INFO_IP, ragged);
    Fiber fr2 = fiber();
    check("alias-ragged-runs",
        BigNatOps.integerAbs(fr2, raggedCon, INFO_IS, INFO_IP, INFO_IN), "ragged");
    Con rout = (Con) fr2.r[0];
    check("alias-ragged-collapses",
        rout instanceof Con.W1 && ((Con.W1) rout).w0 == 5L, "ragged");
    ok("divmod-alias-invariants");
    // ---------------- POSITIVE: perf smoke (completes, no timing gate) ----------------
    Fiber fp = fiber();
    Object one = conInteger(BigInteger.ONE);
    Object three = conInteger(BigInteger.valueOf(3));
    for (int i = 0; i < 20000; i++) {
      if (!BigNatOps.integerAbs(fp, conInteger(p200.add(BigInteger.valueOf(i & 63))),
          INFO_IS, INFO_IP, INFO_IN)) {
        throw new AssertionError("divmod abs smoke refused");
      }
      if (!IntegerFastOps.evalPairToScratch(fp, IntegerFastOps.DIV_MOD, one, three,
          INFO_IS, INFO_IP, INFO_IN)) {
        throw new AssertionError("divmod smoke divmod refused");
      }
    }
    ok("divmod-quotrem-perf-smoke-completes");
    System.out.println("PASS Wave82LIntegerAbsShiftCheck");
  }
}