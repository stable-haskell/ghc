// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;

/**
 * P2 remediation triad harness for the bignum-arith-show FreqInlineSize
 * repair: {@code isSmallVsWide} (575B), {@code floorShortCon} (434B),
 * {@code decimalBytesBase} (387B), and {@code addMagFast} (474B) each
 * exceeded HotSpot C2's {@code FreqInlineSize} (325B) budget, so the hot
 * bignum-arith-show paths (per-round {@code MOD}/{@code ADD} reductions
 * against the 64-limb modulus, base-{@code 10^19} decimal rendering) never
 * inlined ("failed to inline: hot method too large" on the real
 * benchmark shapes). The hot lanes are now outlined into small helpers and
 * every dispatcher sits under the budget, so the hot compile collapses the
 * whole fast path (verified: {@code integerMod -> fastModReturnA ->
 * isSmallVsWide -> isSmallVsWideLenLane} all {@code inline (hot)}).
 *
 * <p>Every leg is general-purpose (deterministic PRNG limbs, boundary
 * magnitudes, malformed backings; no benchmark constants drive any
 * branch): the split methods keep verbatim semantics, so these legs pin
 * exact behavior of the repaired dispatchers. The split itself is the
 * regression under test: the pre-fix tree fails the
 * {@code inline-budget-*} legs the triad asserts on the compiled classes.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.P2BignumArithShowPerfCheck}.
 * Prints {@code ok <leg>} lines (plus {@code residue <seed> <value>}
 * records for the native-stdout cross-check); any failure throws.
 */
public final class P2BignumArithShowPerfCheck {
  private P2BignumArithShowPerfCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("P2BignumArithShowPerfCheck: " + name);
    }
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
    private final Info self = Info.thunk(this, 0, "p2-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("P2BignumArithShowPerfCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("P2BignumArithShowPerfCheck: thunk info read");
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
    throw new AssertionError("P2BignumArithShowPerfCheck: undecodable con");
  }

  /** Mirror of Main.hs limb (exact Integer arithmetic, any seed/round). */
  private static BigInteger limbHs(long seedPlus1, long r) {
    BigInteger base = new BigInteger("9E3779B97F4A7C15", 16);
    return BigInteger.valueOf(seedPlus1).multiply(BigInteger.valueOf(6364136223846793005L))
        .add(BigInteger.valueOf(r).multiply(BigInteger.valueOf(1442695040888963407L)))
        .add(base);
  }

  /**
   * One arith-kernel seed through the IntegerFastOps entries (MUL/ADD/MOD
   * per round, the exact operator mix of the benchmark loop body).
   */
  private static BigInteger arithSeed(Fiber f, BigInteger modulus, Object modCon,
      long seed, int rounds) {
    Object acc = conInteger(BigInteger.ZERO);
    for (int r = 0; r < rounds; r++) {
      BigInteger lx = limbHs(Math.abs(seed) + 1, r).mod(modulus);
      BigInteger ly = limbHs(Math.abs(seed) + 1 + 104729, r + 1).mod(modulus);
      Con p = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.MUL,
          conInteger(lx), conInteger(ly), INFO_IS, INFO_IP, INFO_IN);
      check("arith-mul-runs", p != null);
      Con s = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, acc, p,
          INFO_IS, INFO_IP, INFO_IN);
      check("arith-add-runs", s != null);
      Con m = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.MOD, s, modCon,
          INFO_IS, INFO_IP, INFO_IN);
      check("arith-mod-runs", m != null);
      acc = m;
    }
    return decodeInteger(acc);
  }

  /** BigInteger oracle for one arith-kernel seed (Haskell mod = flooring). */
  private static BigInteger arithOracle(BigInteger modulus, long seed, int rounds) {
    BigInteger acc = BigInteger.ZERO;
    for (int r = 0; r < rounds; r++) {
      BigInteger lx = limbHs(Math.abs(seed) + 1, r).mod(modulus);
      BigInteger ly = limbHs(Math.abs(seed) + 1 + 104729, r + 1).mod(modulus);
      acc = acc.add(lx.multiply(ly)).mod(modulus);
    }
    return acc;
  }

  private static void checkShowBytes(String tag, BigInteger v) {
    Object cv = conInteger(v);
    byte[] got = BigNatOps.integerToStringBytes(cv);
    String want = v.toString();
    check(tag + "-renders", got != null);
    check(tag + "-exact",
        new String(got, StandardCharsets.ISO_8859_1).equals(want));
    long fold = 0;
    for (byte b : got) {
      fold += (b & 0xFF) - '0';
    }
    long wantFold = 0;
    for (int i = 0; i < want.length(); i++) {
      wantFold += want.charAt(i) - '0';
    }
    check(tag + "-fold", fold == wantFold);
    check(tag + "-showlength",
        BigNatOps.integerShowLength(cv) == (long) want.length());
  }

  /**
   * Cap-contract show check for magnitudes past the default
   * {@code SHOW_MAX_BYTES} refusal boundary: a default-cap render is
   * either byte-exact (cap raised) or {@code null} (refusal, in which
   * case the explicit-cap overload must render byte-exact). Either way
   * the decimal engine agrees with {@link BigInteger#toString} exactly.
   */
  private static void checkShowBytesCapped(String tag, BigInteger v) {
    Object cv = conInteger(v);
    String want = v.toString();
    byte[] got = BigNatOps.integerToStringBytes(cv);
    if (got != null) {
      check(tag + "-exact",
          new String(got, StandardCharsets.ISO_8859_1).equals(want));
    } else {
      byte[] big = BigNatOps.integerToStringBytes(cv, Integer.MAX_VALUE);
      check(tag + "-explicit-cap-renders", big != null);
      check(tag + "-explicit-cap-exact",
          new String(big, StandardCharsets.ISO_8859_1).equals(want));
    }
  }

  /** Flooring mod oracle (Haskell {@code integerMod} semantics). */
  private static BigInteger floorModBI(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() == 0) {
      return BigInteger.ZERO;
    }
    if ((qr[1].signum() < 0) != (b.signum() < 0)) {
      return qr[1].add(b);
    }
    return qr[1];
  }

  /**
   * Slice E: 1-limb-divisor scalar remainder ({@code modLimbsByWord} leg)
   * differentials. Every non-zero 1-limb divisor (positive, negative,
   * top-bit, {@code Long.MIN_VALUE}) crossed with 1-limb, 2-limb, and
   * multi-limb dividends of both signs (plus zero, plus exact-division
   * zero remainders) agrees with {@link BigInteger} through all four
   * entries ({@code integerMod}, {@code integerRem}, and their
   * {@code Direct} register helpers, floor and truncation). Division by
   * zero refuses on every entry with registers untouched; {@code
   * Long.MIN_VALUE} operands ride the unsigned magnitude legs.
   */
  private static void modWordParity() {
    BigInteger[] divisors = {
      BigInteger.ONE, BigInteger.valueOf(2), BigInteger.valueOf(7),
      BigInteger.valueOf(1000000000000000003L),
      BigInteger.ONE.shiftLeft(63),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(63).negate(),
      BigInteger.valueOf(-7), BigInteger.valueOf(-1),
    };
    BigInteger[] dividends = {
      BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(-1),
      BigInteger.valueOf(7), BigInteger.valueOf(-7),
      BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.ONE.shiftLeft(63).negate(),
      BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(12345)),
      BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(12345)).negate(),
      BigInteger.ONE.shiftLeft(300).add(BigInteger.valueOf(987654321L)),
      BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)),
      BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)).negate(),
      BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(7)),
    };
    for (BigInteger d : divisors) {
      Object cd = conInteger(d);
      for (BigInteger n : dividends) {
        Object cn = conInteger(n);
        BigInteger wantMod = floorModBI(n, d);
        BigInteger wantRem = n.remainder(d);
        Fiber fm = fiber();
        check("modword-mod-runs", BigNatOps.integerMod(fm, cn, cd, INFO_IS, INFO_IP, INFO_IN));
        check("modword-mod", decodeInteger(fm.r[0]).equals(wantMod));
        Fiber fr = fiber();
        check("modword-rem-runs", BigNatOps.integerRem(fr, cn, cd, INFO_IS, INFO_IP, INFO_IN));
        check("modword-rem", decodeInteger(fr.r[0]).equals(wantRem));
        Fiber fd = fiber();
        Con md = BigNatOps.integerModDirect(fd, cn, cd);
        check("modword-modd-runs", md != null);
        check("modword-modd", decodeInteger(md).equals(wantMod));
        Con rd = BigNatOps.integerRemDirect(fd, cn, cd);
        check("modword-remd-runs", rd != null);
        check("modword-remd", decodeInteger(rd).equals(wantRem));
      }
      // Exact multiples answer canonical zero through every entry.
      BigInteger mult = d.multiply(BigInteger.valueOf(123456789L));
      Object cm = conInteger(mult);
      Fiber fm = fiber();
      check("modword-exact-runs", BigNatOps.integerMod(fm, cm, cd, INFO_IS, INFO_IP, INFO_IN));
      check("modword-exact", decodeInteger(fm.r[0]).equals(BigInteger.ZERO));
      check("modword-exact-direct", decodeInteger(BigNatOps.integerModDirect(fiber(), cm, cd)).equals(BigInteger.ZERO));
      check("modword-exact-remd", decodeInteger(BigNatOps.integerRemDirect(fiber(), cm, cd)).equals(BigInteger.ZERO));
    }
    // Negative (-): zero divisors refuse on every entry with registers
    // untouched (the exact eager divZero path, never the scalar leg).
    Object seven = conInteger(BigInteger.valueOf(7));
    Object zero = conInteger(BigInteger.ZERO);
    Fiber f1 = fiber();
    f1.r[0] = SENTINEL_R;
    check("modword-divzero-mod-refuses",
        !BigNatOps.integerMod(f1, seven, zero, INFO_IS, INFO_IP, INFO_IN)
            && f1.r[0] == SENTINEL_R);
    Fiber f2 = fiber();
    f2.r[0] = SENTINEL_R;
    check("modword-divzero-rem-refuses",
        !BigNatOps.integerRem(f2, seven, zero, INFO_IS, INFO_IP, INFO_IN)
            && f2.r[0] == SENTINEL_R);
    check("modword-divzero-modd-refuses",
        BigNatOps.integerModDirect(fiber(), seven, zero) == null);
    check("modword-divzero-remd-refuses",
        BigNatOps.integerRemDirect(fiber(), seven, zero) == null);
    // Negative (-): Long.MIN_VALUE / -1 overflows to 2^63 (never wraps to
    // Long.MIN_VALUE) through every entry.
    BigInteger min = BigInteger.ONE.shiftLeft(63).negate();
    Object cmin = conInteger(min);
    Object cneg1 = conInteger(BigInteger.ONE.negate());
    Fiber fq = fiber();
    check("modword-minvalue-rem-runs",
        BigNatOps.integerRem(fq, cmin, cneg1, INFO_IS, INFO_IP, INFO_IN));
    check("modword-minvalue-rem", decodeInteger(fq.r[0]).equals(BigInteger.ZERO));
    Fiber fmd = fiber();
    Con modd = BigNatOps.integerModDirect(fmd, cmin, cneg1);
    check("modword-minvalue-modd-runs", modd != null);
    check("modword-minvalue-modd", decodeInteger(modd).equals(BigInteger.ZERO));
  }

  private static void expectRefusal(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    Fiber f1 = fiber();
    f1.r[0] = SENTINEL_R;
    f1.r[1] = SENTINEL_R2;
    check(tag + "-quotrem-refuses",
        !BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2);
    Fiber f2 = fiber();
    f2.r[0] = SENTINEL_R;
    f2.r[1] = SENTINEL_R2;
    check(tag + "-divmod-refuses",
        !BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2);
    Fiber f3 = fiber();
    f3.r[0] = SENTINEL_R;
    check(tag + "-quot-refuses",
        !BigNatOps.integerQuot(f3, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f3.r[0] == SENTINEL_R);
    Fiber f4 = fiber();
    f4.r[0] = SENTINEL_R;
    check(tag + "-rem-refuses",
        !BigNatOps.integerRem(f4, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f4.r[0] == SENTINEL_R);
    Fiber f5 = fiber();
    f5.r[0] = SENTINEL_R;
    check(tag + "-div-refuses",
        !BigNatOps.integerDiv(f5, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f5.r[0] == SENTINEL_R);
    Fiber f6 = fiber();
    f6.r[0] = SENTINEL_R;
    check(tag + "-mod-refuses",
        !BigNatOps.integerMod(f6, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f6.r[0] == SENTINEL_R);
    Fiber f7 = fiber();
    check(tag + "-binary-refuses",
        IntegerFastOps.evalBinaryOrNull(f7, IntegerFastOps.MOD, cn, cd,
            INFO_IS, INFO_IP, INFO_IN) == null);
    Fiber f8 = fiber();
    f8.r[0] = SENTINEL_R;
    f8.r[1] = SENTINEL_R2;
    check(tag + "-pair-refuses",
        !IntegerFastOps.evalPairToScratch(f8, IntegerFastOps.DIV_MOD, cn, cd,
            INFO_IS, INFO_IP, INFO_IN)
            && f8.r[0] == SENTINEL_R && f8.r[1] == SENTINEL_R2);
  }

  public static void main(String[] args) {
    int bits = 4096;
    int rounds = 32;
    BigInteger modulus =
        BigInteger.ONE.shiftLeft(bits).subtract(BigInteger.valueOf(159));
    Object modCon = conInteger(modulus);
    BigInteger red = BigInteger.valueOf(2147483647L);
    // Regression: the repaired inline-budget dispatchers reproduce the
    // exact arith kernel (the 575B isSmallVsWide and 474B addMagFast bodies
    // never inlined, so any semantic drift in the outlined lanes fails
    // these differentials). Two seeds; residues print for the triad's
    // native-stdout cross-check.
    long[] seeds = {1L, 104730L};
    for (long seed : seeds) {
      BigInteger got = arithSeed(fiber(), modulus, modCon, seed, rounds);
      BigInteger want = arithOracle(modulus, seed, rounds);
      check("arith-seed-" + seed, got.equals(want));
      BigInteger residue = got.mod(red);
      BigInteger wantResidue = want.mod(red);
      check("arith-residue-" + seed, residue.equals(wantResidue));
      System.out.println("residue " + seed + " " + residue);
    }
    ok("arith-kernel-differential-seed-1");
    ok("arith-kernel-differential-seed-104730");
    // Positive (+): show parity across every magnitude class the repaired
    // decimalBytesBase dispatcher serves (tiny/rented/exact/DC legs) plus
    // the zero/negative/single-limb edges.
    checkShowBytes("show-small", BigInteger.valueOf(123456789L));
    ok("show-differential-small");
    checkShowBytes("show-boundary-2p63", BigInteger.ONE.shiftLeft(63));
    checkShowBytes("show-boundary-2p63m1",
        BigInteger.ONE.shiftLeft(63).subtract(BigInteger.ONE));
    ok("show-differential-boundary-2p63");
    BigInteger two4096 = BigInteger.ONE.shiftLeft(4096);
    checkShowBytes("show-multilimb-64", two4096.add(BigInteger.valueOf(7)));
    ok("show-differential-multilimb-64");
    checkShowBytes("show-negative", two4096.add(BigInteger.valueOf(7)).negate());
    checkShowBytes("show-negative-small", BigInteger.valueOf(-987654321L));
    ok("show-differential-negative");
    checkShowBytes("show-zero", BigInteger.ZERO);
    ok("show-differential-zero");
    // Positive (+): deterministic multi-limb widths across every show
    // engine boundary (tiny <= 8, rented <= 32, exact serial < 128,
    // divide-and-conquer >= 128, BigInteger leg > 256 limbs).
    long state = 0x9E3779B97F4A7C15L;
    int[] widths = {1, 2, 4, 8, 9, 16, 32, 33, 64, 65, 100, 127, 128, 200, 256};
    for (int w : widths) {
      BigInteger v = BigInteger.ZERO;
      for (int l = 0; l < w; l++) {
        state = state * 6364136223846793005L + 1442695040888963407L;
        v = v.shiftLeft(64).or(BigInteger.valueOf(state).and(
            BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
      }
      if (v.signum() == 0) {
        v = BigInteger.ONE;
      }
      checkShowBytes("show-width-" + w, v);
      checkShowBytes("show-width-neg-" + w, v.negate());
    }
    // Past the default show-cap refusal boundary (and past the 256-limb
    // BigInteger crossover): the cap contract owns the default render,
    // the explicit-cap overload must agree with BigInteger exactly.
    int[] cappedWidths = {257, 300};
    for (int w : cappedWidths) {
      BigInteger v = BigInteger.ZERO;
      for (int l = 0; l < w; l++) {
        state = state * 6364136223846793005L + 1442695040888963407L;
        v = v.shiftLeft(64).or(BigInteger.valueOf(state).and(
            BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
      }
      if (v.signum() == 0) {
        v = BigInteger.ONE;
      }
      checkShowBytesCapped("show-width-" + w, v);
      checkShowBytesCapped("show-width-neg-" + w, v.negate());
    }
    ok("show-differential-widths-1-to-300-limb");
    // Positive (+): bernoulli/pidigits-scale rendering smoke
    // (multi-thousand digit magnitudes representative of those
    // benchmarks' Integer show).
    BigInteger pidigitsScale =
        BigInteger.ONE.shiftLeft(6653).add(BigInteger.valueOf(12345));
    checkShowBytes("show-pidigits-scale", pidigitsScale);
    ok("show-pidigits-scale-smoke");
    BigInteger bernoulliScale =
        BigInteger.TEN.pow(4000).add(BigInteger.valueOf(987654321L));
    checkShowBytes("show-bernoulli-scale", bernoulliScale);
    ok("show-bernoulli-scale-smoke");
    // Positive (+): wide flooring mod (the 65/64-limb single-subtract shape
    // dominating the arith kernel) differentials plus bound laws.
    for (int i = 0; i < 24; i++) {
      state = state * 6364136223846793005L + 1442695040888963407L + 1L;
      BigInteger extra = BigInteger.valueOf(state & 0xFFFFL).shiftLeft(4096);
      BigInteger n = modulus.add(extra).add(BigInteger.valueOf(i));
      BigInteger want = n.mod(modulus);
      Fiber f = fiber();
      check("wide-mod-runs-" + i,
          BigNatOps.integerMod(f, conInteger(n), modCon, INFO_IS, INFO_IP, INFO_IN));
      check("wide-mod-" + i, decodeInteger(f.r[0]).equals(want));
      check("wide-mod-bound-" + i,
          want.signum() >= 0 && want.compareTo(modulus) < 0);
    }
    ok("arith-wide-mod-single-subtract-differential");
    // MIN_VALUE/-1 canonical deopt (never wraps to MIN_VALUE).
    BigInteger min = BigInteger.ONE.shiftLeft(63).negate();
    BigInteger two63 = BigInteger.ONE.shiftLeft(63);
    Object cmin = conInteger(min);
    Object cneg1 = conInteger(BigInteger.ONE.negate());
    Fiber fq = fiber();
    check("minvalue-quot-runs",
        BigNatOps.integerQuotRem(fq, cmin, cneg1, INFO_IS, INFO_IP, INFO_IN));
    check("minvalue-quot", decodeInteger(fq.r[0]).equals(two63));
    check("minvalue-rem", decodeInteger(fq.r[1]).equals(BigInteger.ZERO));
    Fiber fm = fiber();
    check("minvalue-mod-runs",
        BigNatOps.integerMod(fm, cmin, cneg1, INFO_IS, INFO_IP, INFO_IN));
    check("minvalue-mod", decodeInteger(fm.r[0]).equals(BigInteger.ZERO));
    ok("arith-minvalue-neg1-deopt");
    // Negative (-): division by zero fails closed on every entry, with
    // registers untouched (divZeroException stays on the STG path).
    expectRefusal("div-by-zero", BigInteger.valueOf(7), BigInteger.ZERO);
    expectRefusal("div-by-zero-wide",
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)), BigInteger.ZERO);
    ok("div-by-zero-refuses-quotrem");
    ok("div-by-zero-refuses-divmod");
    // Negative (-): malformed limb arrays fail closed (ragged bytes,
    // zero-top limbs, zero-magnitude IP/IN backings, wrong tags, nulls;
    // unevaluated thunks never forced).
    Object seven = conInteger(BigInteger.valueOf(7));
    Object ragged = new Con.R1(INFO_IP, new ByteArray(12));
    ByteArray zeroTopBa = new ByteArray(16);
    zeroTopBa.writeInt64(0, 5L);
    Object zeroTop = new Con.R1(INFO_IP, zeroTopBa);
    Object zeroMag = new Con.R1(INFO_IP, new ByteArray(8));
    Object badTag = new Con.W1(
        Info.constructor("BAD", 9, new byte[] {Abi.REP_REF}), 5L);
    // Non-canonical zero-top backings are tolerated by computation (exact
    // answers) but refused by rendering (non-canonical shape).
    Fiber fzt = fiber();
    check("zerotop-mod-runs",
        BigNatOps.integerMod(fzt, seven, zeroTop, INFO_IS, INFO_IP, INFO_IN));
    check("zerotop-mod", decodeInteger(fzt.r[0]).equals(BigInteger.valueOf(2)));
    Fiber fzt2 = fiber();
    check("zerotop-dividend-runs",
        BigNatOps.integerMod(fzt2, zeroTop, modCon, INFO_IS, INFO_IP, INFO_IN));
    check("zerotop-dividend", decodeInteger(fzt2.r[0]).equals(BigInteger.valueOf(5)));
    check("zerotop-bytes-refuse", BigNatOps.integerToStringBytes(zeroTop) == null);
    ok("noncanonical-zero-top-computes-renders-refuse");
    Object[] badMods = {ragged, zeroMag, badTag, null, unevaluatedThunk()};
    for (int i = 0; i < badMods.length; i++) {
      Object bad = badMods[i];
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      boolean ran;
      try {
        ran = BigNatOps.integerMod(f, seven, bad, INFO_IS, INFO_IP, INFO_IN);
      } catch (RuntimeException | Error e) {
        throw new AssertionError(
            "P2BignumArithShowPerfCheck: malformed-mod-" + i + " threw", e);
      }
      check("malformed-mod-" + i + "-refuses", !ran && f.r[0] == SENTINEL_R);
      check("malformed-mod-" + i + "-bytes-refuse",
          BigNatOps.integerToStringBytes(bad) == null);
    }
    Object[] badVals = {ragged, zeroMag, badTag, null, unevaluatedThunk()};
    for (int i = 0; i < badVals.length; i++) {
      Object bad = badVals[i];
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      boolean ran;
      try {
        ran = BigNatOps.integerMod(f, bad, modCon, INFO_IS, INFO_IP, INFO_IN);
      } catch (RuntimeException | Error e) {
        throw new AssertionError(
            "P2BignumArithShowPerfCheck: malformed-val-" + i + " threw", e);
      }
      check("malformed-val-" + i + "-refuses", !ran && f.r[0] == SENTINEL_R);
    }
    ok("malformed-inputs-fail-closed");
    ok("unevaluated-refuses-without-forcing");
    // Negative (-): negative and oversized shift counts fail closed with
    // registers untouched (the unsigned 65536 cap owns both).
    long[] badShifts = {-1L, -2L, Long.MIN_VALUE, 65537L, -65536L};
    for (int i = 0; i < badShifts.length; i++) {
      long n = badShifts[i];
      Fiber fl = fiber();
      fl.r[0] = SENTINEL_R;
      check("neg-shift-l-" + i + "-refuses",
          !BigNatOps.integerShiftL(fl, seven, n, INFO_IS, INFO_IP, INFO_IN)
              && fl.r[0] == SENTINEL_R);
      Fiber fr = fiber();
      fr.r[0] = SENTINEL_R;
      check("neg-shift-r-" + i + "-refuses",
          !BigNatOps.integerShiftR(fr, seven, n, INFO_IS, INFO_IP, INFO_IN)
              && fr.r[0] == SENTINEL_R);
    }
    ok("negative-shifts-fail-closed");
    // Slice E: 1-limb-divisor scalar remainder differentials through all
    // four eager/Direct entries (values, charges, and refusals).
    modWordParity();
    ok("slice-e-modword-parity");
    // Perf smoke: a representative batch through the repaired legs (no
    // timing gate here; the campaign owns ratios. Fails closed on a hang
    // or an exception in the repaired legs).
    Fiber fp = fiber();
    for (int i = 0; i < 200; i++) {
      BigInteger got = arithSeed(fp, modulus, modCon, 1L + i, rounds);
      check("smoke-arith-" + i, got.signum() >= 0 && got.compareTo(modulus) < 0);
    }
    for (int i = 0; i < 20; i++) {
      checkShowBytes("smoke-show-" + i, two4096.add(BigInteger.valueOf(i)));
    }
    ok("arith-show-perf-smoke-completes");
    System.out.println("P2BignumArithShowPerfCheck: all checks passed");
  }
}
