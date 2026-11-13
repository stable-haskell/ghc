// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;

/**
 * Wave 10-3 checks for {@link BigNatOps}: the warm-arithmetic fast paths over
 * evaluated {@code Integer}/{@code Natural}/{@code BigNat#} constructors.
 *
 * <ul>
 *   <li>Limb-direct Knuth Algorithm D unsigned division
 *       ({@code quotRemMag}) wired into all six {@code Integer} division
 *       operations and the three {@code Natural} ones, across every sign
 *       combination, normalization edge, and 1/2/3/33/65/130-limb shape.</li>
 *   <li>Limb-direct shifts ({@code bigNatShiftL/R}, {@code integerShiftL/R},
 *       {@code naturalShiftL/R}) including negative arithmetic shift-right
 *       floor semantics and unsigned 64-bit boundary shifts.</li>
 *   <li>Limb-direct {@code 10^19}-chunk {@code show} rendering with C#
 *       sharing, precedence, lazy-tail, and large-bit fallback parity.</li>
 *   <li>Raised schoolbook cap (128 limbs): 65-limb squaring/multiplication
 *       and overflowing small-word add/sub/mul/sqr stay limb-direct.</li>
 * </ul>
 *
 * <p>Every arithmetic expectation is checked against a {@link BigInteger}
 * oracle. Zero divisors, malformed carriers, and lazy/blackholed thunks
 * decline with registers untouched and (for unevaluated thunks) unforced.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave10IntegerPathsCheck}.
 * Prints one deterministic summary line; any failure throws.
 */
public final class Wave10IntegerPathsCheck {
  private Wave10IntegerPathsCheck() {}

  private static int checks;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave10IntegerPathsCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_NS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
  private static final Info INFO_NB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_CONS = Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info INFO_CHAR = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD});

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w10-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave10IntegerPathsCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave10IntegerPathsCheck: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

  private static Thunk blackholedThunk() {
    // W14-4: the W14-1 `int state` field is gone (multiplexed slot); stage
    // BLACKHOLE through the test-claim hook, which installs the
    // waiter-less contended marker that decodes as BLACKHOLE with no owner.
    Thunk t = unevaluatedThunk();
    if (!t.tryClaimForTest()) {
      throw new AssertionError("Wave10IntegerPathsCheck: cannot stage BLACKHOLE");
    }
    return t;
  }

  private static Thunk indirectionTo(Object v) {
    Thunk t = new Thunk(new NeverRun().entry());
    t.publish(v);
    return t;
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

  private static Object conNatural(BigInteger v) {
    if (v.bitLength() <= 64) {
      return new Con.W1(INFO_NS, v.longValue());
    }
    return new Con.R1(INFO_NB, BigNatOps.fromBigInteger(v));
  }

  /** Raw (possibly untrimmed) limb array, little-endian. */
  private static ByteArray raw(long... limbs) {
    ByteArray out = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      out.writeInt64(i << 3, limbs[i]);
    }
    return out;
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("Wave10IntegerPathsCheck: not an Integer: " + o);
  }

  private static BigInteger decodeNatural(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigNatOps.unsignedWordToBigInteger(w.w0);
    }
    if (c instanceof Con.R1 r && c.info.tag == 2 && r.r0 instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("Wave10IntegerPathsCheck: not a Natural: " + o);
  }

  private static BigInteger decodeBigNat(ByteArray ba) {
    return BigNatOps.toBigInteger(ba);
  }

  private static void checkInteger(String name, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 63) {
      check(name + "-canon-is", c instanceof Con.W1 && c.info.tag == 1);
    } else if (want.signum() > 0) {
      check(name + "-canon-ip", c instanceof Con.R1 && c.info.tag == 2);
    } else {
      check(name + "-canon-in", c instanceof Con.R1 && c.info.tag == 3);
    }
    check(name, decodeInteger(got).equals(want));
  }

  private static void checkNatural(String name, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 64) {
      check(name + "-canon-ns", c instanceof Con.W1 && c.info.tag == 1);
    } else {
      check(name + "-canon-nb", c instanceof Con.R1 && c.info.tag == 2);
    }
    check(name, decodeNatural(got).equals(want));
  }

  private static void armSentinels(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    f.w[0] = SENTINEL_W;
    f.w[1] = SENTINEL_W2;
  }

  private static void checkUntouched(String name, Fiber f) {
    check(name + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(name + "-r1-untouched", f.r[1] == SENTINEL_R2);
    check(name + "-w0-untouched", f.w[0] == SENTINEL_W);
    check(name + "-w1-untouched", f.w[1] == SENTINEL_W2);
    // Every refusal site runs on a fresh fiber, so an unchanged allocation
    // counter reads back as zero: refusal must neither touch registers nor charge.
    check(name + "-alloc-untouched", f.allocCounter.get() == 0L);
  }

  private static BigInteger[] divModFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(b);
    }
    return new BigInteger[] {q, r};
  }

  // -------------------------------------------- division: six-op family

  private static final BigInteger MODULUS = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));

  private static void checkDivPair(String tag, Object ca, Object cb, BigInteger a, BigInteger b) {
    BigInteger[] tr = a.divideAndRemainder(b);
    BigInteger[] fl = divModFloor(a, b);
    Fiber f = fiber();
    check(tag + "-quot", BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-quot", f.r[0], tr[0]);
    f = fiber();
    check(tag + "-rem", BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-rem", f.r[0], tr[1]);
    f = fiber();
    check(tag + "-div", BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-div", f.r[0], fl[0]);
    f = fiber();
    check(tag + "-mod", BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-mod", f.r[0], fl[1]);
    f = fiber();
    check(tag + "-quotrem", BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-quotrem-q", f.r[0], tr[0]);
    checkInteger(tag + "-quotrem-r", f.r[1], tr[1]);
    f = fiber();
    check(tag + "-divmod", BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-divmod-q", f.r[0], fl[0]);
    checkInteger(tag + "-divmod-r", f.r[1], fl[1]);
  }

  private static void checkDivRefused(String tag, Object ca, Object cb) {
    Fiber f = fiber();
    armSentinels(f);
    check(tag + "-quot", !BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-quot", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-rem", !BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-rem", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-div", !BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-div", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-mod", !BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-mod", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-quotrem", !BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-quotrem", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-divmod", !BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-divmod", f);
  }

  /** Fixed magnitudes spanning 1-limb, 2-limb, 3-limb, 33-limb and 65-limb shapes. */
  private static List<BigInteger> divMagnitudes() {
    List<BigInteger> out = new ArrayList<>();
    out.add(BigInteger.ONE);
    out.add(BigInteger.valueOf(2));
    out.add(BigInteger.valueOf(42));
    out.add(BigInteger.ONE.shiftLeft(63));
    out.add(BigInteger.ONE.shiftLeft(63).add(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(64));
    out.add(BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(12345)));
    out.add(BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(7)));
    out.add(BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(129).add(BigInteger.valueOf(3)));
    out.add(BigInteger.ONE.shiftLeft(192).add(BigInteger.valueOf(5)));
    out.add(BigInteger.ONE.shiftLeft(2048).add(BigInteger.valueOf(99)));
    out.add(BigInteger.TWO.pow(4096));
    out.add(BigInteger.TWO.pow(4096).add(BigInteger.valueOf(7)));
    out.add(MODULUS);
    out.add(MODULUS.subtract(BigInteger.valueOf(100)));
    out.add(MODULUS.add(BigInteger.valueOf(5)));
    out.add(BigInteger.TWO.pow(4096).subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(8320).add(BigInteger.valueOf(13)));
    return out;
  }

  /** All four sign combinations of one magnitude pair, plus zero handling. */
  private static void checkAllSigns(String tag, BigInteger ma, BigInteger mb) {
    BigInteger[] as = {ma, ma.negate()};
    BigInteger[] bs = {mb, mb.negate()};
    for (int i = 0; i < 2; i++) {
      for (int j = 0; j < 2; j++) {
        BigInteger a = as[i];
        BigInteger b = bs[j];
        if (i == 1 && ma.signum() == 0) {
          continue;
        }
        if (j == 1 && mb.signum() == 0) {
          continue;
        }
        checkDivPair(tag + "-s" + i + j, conInteger(a), conInteger(b), a, b);
      }
    }
  }

  /** Near-equal magnitudes across all sign combinations (the old shortcut gap). */
  private static void nearEqualSigns() {
    BigInteger[] bases = {
        BigInteger.ONE.shiftLeft(70).add(BigInteger.valueOf(11)),
        MODULUS,
        BigInteger.TWO.pow(4096),
        BigInteger.ONE.shiftLeft(8320).add(BigInteger.ONE),
    };
    BigInteger[] deltas = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(2),
        BigInteger.valueOf(159), BigInteger.valueOf(1000000),
    };
    for (int i = 0; i < bases.length; i++) {
      for (int k = 0; k < deltas.length; k++) {
        checkAllSigns("ne-" + i + "-" + k, bases[i], bases[i].subtract(deltas[k]));
        checkAllSigns("ne-rev-" + i + "-" + k, bases[i].subtract(deltas[k]), bases[i]);
      }
    }
  }

  /** Exact multiples, powers of two +/- 1, and high-bit divisors. */
  private static void adversarialDiv() {
    // Exact multiples: zero remainder on every sign combination.
    BigInteger v = BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(17));
    for (long k : new long[] {1L, 2L, 3L, 7L, 1000003L}) {
      checkAllSigns("mult-" + k, v.multiply(BigInteger.valueOf(k)), v);
    }
    // Powers of two +/- 1 on both sides (normalization stress).
    BigInteger[] corners = new BigInteger[14];
    int ci = 0;
    for (int b : new int[] {63, 64, 65, 127, 128, 129, 2048}) {
      corners[ci++] = BigInteger.ONE.shiftLeft(b).subtract(BigInteger.ONE);
      corners[ci++] = BigInteger.ONE.shiftLeft(b).add(BigInteger.ONE);
    }
    for (int i = 0; i < corners.length; i++) {
      for (int j = 0; j < corners.length; j++) {
        checkAllSigns("corner-" + i + "-" + j, corners[i], corners[j]);
      }
    }
    // High-bit single-limb divisors and all-ones magnitudes.
    BigInteger[] highs = {
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(63),
        new BigInteger("FFFFFFFFFFFFFFFF", 16),
        new BigInteger("80000000000000008000000000000000", 16),
        new BigInteger("FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF", 16),
        new BigInteger("100000000000000010000000000000001", 16),
    };
    BigInteger[] nums = {
        BigInteger.ONE.shiftLeft(65).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(128).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(200).subtract(BigInteger.ONE),
        BigInteger.TWO.pow(4096).subtract(BigInteger.ONE),
    };
    for (int i = 0; i < highs.length; i++) {
      for (int j = 0; j < nums.length; j++) {
        checkAllSigns("high-" + i + "-" + j, nums[j], highs[i]);
        checkAllSigns("high-rev-" + i + "-" + j, highs[i], nums[j]);
      }
    }
  }

  /** Deterministic pseudo-random division sweep with reconstruction + sign laws. */
  private static void randomDivSweep() {
    Random rnd = new Random(1003001L);
    List<BigInteger> mags = new ArrayList<>(divMagnitudes());
    for (int t = 0; t < 24; t++) {
      int bits = 1 + rnd.nextInt(4480);
      BigInteger m = new BigInteger(bits, rnd);
      if (m.signum() == 0) {
        m = BigInteger.ONE;
      }
      // Bias some divisors to normalized (high-bit-set) shapes.
      if ((t & 1) == 0) {
        m = m.setBit(m.bitLength() - 1);
      }
      mags.add(m);
    }
    int pairs = 0;
    for (int i = 0; i < mags.size() && pairs < 200; i += 2) {
      for (int j = 1; j < mags.size() && pairs < 200; j += 3) {
        BigInteger ma = mags.get(i);
        BigInteger mb = mags.get(j);
        checkAllSigns("rnd-" + pairs, ma, mb);
        // Direct unsigned quotRemMag oracle check on the magnitudes.
        long[] ua = limbsOf(mb.signum() == 0 ? BigInteger.ONE : ma);
        long[] va = limbsOf(mb.signum() == 0 ? BigInteger.ONE : mb);
        checkQuotRemMag("rnd-mag-" + pairs, ua, va);
        pairs++;
      }
    }
  }

  private static long[] limbsOf(BigInteger v) {
    BigInteger mag = v.abs();
    if (mag.signum() == 0) {
      return new long[0];
    }
    int n = (mag.bitLength() + 63) / 64;
    long[] out = new long[n];
    BigInteger unsigned = mag;
    BigInteger mask = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    for (int i = 0; i < n; i++) {
      out[i] = unsigned.and(mask).longValue();
      unsigned = unsigned.shiftRight(64);
    }
    return out;
  }

  private static void checkQuotRemMag(String tag, long[] u, long[] v) {
    BigInteger bu = limbsToBig(u);
    BigInteger bv = limbsToBig(v);
    if (bv.signum() == 0) {
      return;
    }
    BigInteger[] want = bu.divideAndRemainder(bv);
    long[][] got = BigNatOps.quotRemMag(u.clone(), u.length, v.clone(), v.length);
    check(tag + "-q", limbsToBig(got[0]).equals(want[0]));
    check(tag + "-r", limbsToBig(got[1]).equals(want[1]));
  }

  private static BigInteger limbsToBig(long[] limbs) {
    BigInteger out = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      out = out.shiftLeft(64).add(BigNatOps.unsignedWordToBigInteger(limbs[i]));
    }
    return out;
  }

  // -------------------------------------------- Natural division sweep

  private static void checkNatDivPair(String tag, Object ca, Object cb, BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    Fiber f = fiber();
    check(tag + "-quot", BigNatOps.naturalQuot(f, ca, cb, INFO_NS, INFO_NB));
    checkNatural(tag + "-quot", f.r[0], qr[0]);
    f = fiber();
    check(tag + "-rem", BigNatOps.naturalRem(f, ca, cb, INFO_NS, INFO_NB));
    checkNatural(tag + "-rem", f.r[0], qr[1]);
    f = fiber();
    check(tag + "-quotrem", BigNatOps.naturalQuotRem(f, ca, cb, INFO_NS, INFO_NB));
    checkNatural(tag + "-quotrem-q", f.r[0], qr[0]);
    checkNatural(tag + "-quotrem-r", f.r[1], qr[1]);
  }

  private static void naturalDivSweep() {
    List<BigInteger> vals = new ArrayList<>();
    vals.add(BigInteger.ZERO);
    vals.add(BigInteger.ONE);
    vals.add(BigInteger.valueOf(42));
    vals.add(BigInteger.ONE.shiftLeft(63));
    vals.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    vals.add(BigInteger.ONE.shiftLeft(64));
    vals.add(BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(9)));
    vals.add(BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
    vals.add(BigInteger.ONE.shiftLeft(192).subtract(BigInteger.ONE));
    vals.add(MODULUS);
    vals.add(BigInteger.TWO.pow(4096));
    vals.add(BigInteger.ONE.shiftLeft(8320).add(BigInteger.valueOf(13)));
    Object zero = conNatural(BigInteger.ZERO);
    for (int i = 0; i < vals.size(); i++) {
      for (int j = 0; j < vals.size(); j++) {
        BigInteger a = vals.get(i);
        BigInteger b = vals.get(j);
        Object ca = conNatural(a);
        Object cb = conNatural(b);
        String tag = "natdiv-" + i + "-" + j;
        if (b.signum() == 0) {
          Fiber f = fiber();
          armSentinels(f);
          check(tag + "-quot", !BigNatOps.naturalQuot(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched(tag + "-quot", f);
          f = fiber();
          armSentinels(f);
          check(tag + "-rem", !BigNatOps.naturalRem(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched(tag + "-rem", f);
          f = fiber();
          armSentinels(f);
          check(tag + "-quotrem", !BigNatOps.naturalQuotRem(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched(tag + "-quotrem", f);
        } else {
          checkNatDivPair(tag, ca, cb, a, b);
        }
      }
      Fiber f = fiber();
      armSentinels(f);
      check("natdiv-zero-" + i + "-quot",
          !BigNatOps.naturalQuot(f, conNatural(vals.get(i)), zero, INFO_NS, INFO_NB));
      checkUntouched("natdiv-zero-" + i + "-quot", f);
    }
  }

  // -------------------------------------------- shifts

  private static void checkBigNatShift(String tag, ByteArray av, long n) {
    BigInteger mag = decodeBigNat(av);
    BigInteger wantL = mag.shiftLeft((int) n);
    BigInteger wantR = mag.shiftRight((int) n);
    Fiber f = fiber();
    check(tag + "-shl", BigNatOps.bigNatShiftL(f, av, n));
    check(tag + "-shl-val", decodeBigNat((ByteArray) f.r[0]).equals(wantL));
    f = fiber();
    check(tag + "-shr", BigNatOps.bigNatShiftR(f, av, n));
    check(tag + "-shr-val", decodeBigNat((ByteArray) f.r[0]).equals(wantR));
  }

  private static void bigNatShifts() {
    ByteArray[] mags = {
        new ByteArray(0),
        raw(1L),
        raw(0x8000000000000000L),
        raw(0xFFFFFFFFFFFFFFFFL),
        raw(0x123456789ABCDEF0L, 0x8000000000000001L),
        raw(0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL),
        BigNatOps.fromBigInteger(BigInteger.TWO.pow(2048).add(BigInteger.valueOf(7))),
        BigNatOps.fromBigInteger(BigInteger.TWO.pow(4096)),
    };
    long[] counts = {0L, 1L, 7L, 63L, 64L, 65L, 127L, 128L, 129L, 4096L};
    for (int i = 0; i < mags.length; i++) {
      for (int k = 0; k < counts.length; k++) {
        checkBigNatShift("bshift-" + i + "-" + k, mags[i], counts[k]);
      }
    }
    // Zero shift aliases the input; empty input stays empty.
    Fiber f = fiber();
    ByteArray one = raw(5L);
    check("bshift-alias-l", BigNatOps.bigNatShiftL(f, one, 0L));
    check("bshift-alias-l-obj", f.r[0] == one);
    f = fiber();
    check("bshift-alias-r", BigNatOps.bigNatShiftR(f, one, 0L));
    check("bshift-alias-r-obj", f.r[0] == one);
    f = fiber();
    check("bshift-empty-l", BigNatOps.bigNatShiftL(f, new ByteArray(0), 65L));
    check("bshift-empty-l-val", ((ByteArray) f.r[0]).length() == 0);
    // Past-the-end right shift is zero; oversized counts decline cleanly.
    f = fiber();
    check("bshift-past-end", BigNatOps.bigNatShiftR(f, raw(7L), 65L));
    check("bshift-past-end-val", ((ByteArray) f.r[0]).length() == 0);
    f = fiber();
    armSentinels(f);
    check("bshift-huge-l", !BigNatOps.bigNatShiftL(f, raw(1L), 0x1_0000_0000L));
    checkUntouched("bshift-huge-l", f);
    f = fiber();
    armSentinels(f);
    check("bshift-huge-r", !BigNatOps.bigNatShiftR(f, raw(1L), 0xFFFF_FFFF_FFFF_FFFFL));
    checkUntouched("bshift-huge-r", f);
  }

  private static void checkIntShift(String tag, BigInteger v, long n) {
    Object c = conInteger(v);
    BigInteger wantL = v.shiftLeft((int) n);
    BigInteger wantR = v.shiftRight((int) n);
    Fiber f = fiber();
    check(tag + "-shl", BigNatOps.integerShiftL(f, c, n, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-shl", f.r[0], wantL);
    f = fiber();
    check(tag + "-shr", BigNatOps.integerShiftR(f, c, n, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-shr", f.r[0], wantR);
  }

  private static void integerShifts() {
    BigInteger[] vals = {
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE).negate(),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(3)),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(3)).negate(),
        BigInteger.TWO.pow(4096),
        BigInteger.TWO.pow(4096).negate(),
        BigInteger.TWO.pow(4096).subtract(BigInteger.ONE).negate(),
        MODULUS.negate(),
    };
    long[] counts = {0L, 1L, 7L, 63L, 64L, 65L, 100L, 4096L};
    for (int i = 0; i < vals.length; i++) {
      for (int k = 0; k < counts.length; k++) {
        checkIntShift("ishift-" + i + "-" + k, vals[i], counts[k]);
      }
    }
    // Negative arithmetic shift right floors: -5 >> 1 == -3, -1 >> 4096 == -1.
    Fiber f = fiber();
    check("ishift-floor", BigNatOps.integerShiftR(f,
        conInteger(BigInteger.valueOf(-5)), 1L, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("ishift-floor", f.r[0], BigInteger.valueOf(-3));
    f = fiber();
    check("ishift-floor-one", BigNatOps.integerShiftR(f,
        conInteger(BigInteger.ONE.negate()), 4096L, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("ishift-floor-one", f.r[0], BigInteger.ONE.negate());
    f = fiber();
    check("ishift-floor-big", BigNatOps.integerShiftR(f,
        conInteger(BigInteger.TWO.pow(4096).negate()), 4095L, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("ishift-floor-big", f.r[0], BigInteger.valueOf(-2));
    // Oversized counts decline with registers untouched.
    f = fiber();
    armSentinels(f);
    check("ishift-huge-l",
        !BigNatOps.integerShiftL(f, conInteger(BigInteger.ONE), 65537L, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("ishift-huge-l", f);
    f = fiber();
    armSentinels(f);
    check("ishift-huge-r",
        !BigNatOps.integerShiftR(f, conInteger(BigInteger.ONE), 0xFFFF_FFFF_FFFF_FFFFL,
            INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("ishift-huge-r", f);
  }

  private static void naturalShifts() {
    BigInteger[] vals = {
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(3)),
        BigInteger.TWO.pow(4096),
    };
    long[] counts = {0L, 1L, 63L, 64L, 65L, 4096L};
    for (int i = 0; i < vals.length; i++) {
      for (int k = 0; k < counts.length; k++) {
        Object c = conNatural(vals[i]);
        BigInteger wantL = vals[i].shiftLeft((int) counts[k]);
        BigInteger wantR = vals[i].shiftRight((int) counts[k]);
        Fiber f = fiber();
        check("nshift-" + i + "-" + k + "-shl",
            BigNatOps.naturalShiftL(f, c, counts[k], INFO_NS, INFO_NB));
        checkNatural("nshift-" + i + "-" + k + "-shl", f.r[0], wantL);
        f = fiber();
        check("nshift-" + i + "-" + k + "-shr",
            BigNatOps.naturalShiftR(f, c, counts[k], INFO_NS, INFO_NB));
        checkNatural("nshift-" + i + "-" + k + "-shr", f.r[0], wantR);
      }
    }
    Fiber f = fiber();
    armSentinels(f);
    check("nshift-huge", !BigNatOps.naturalShiftL(f, conNatural(BigInteger.ONE), 65537L,
        INFO_NS, INFO_NB));
    checkUntouched("nshift-huge", f);
  }

  // -------------------------------------------- show

  private static String readChars(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 400000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2)) {
        throw new AssertionError("Wave10IntegerPathsCheck: not a (:) cell");
      }
      Con c = BigNatOps.unwrapEvaluatedCon(((Con.R2) cell).ref(0));
      if (!(c instanceof Con.W1)) {
        throw new AssertionError("Wave10IntegerPathsCheck: not a C# cell");
      }
      sb.append((char) c.word(0));
      cur = ((Con.R2) cell).ref(1);
    }
    throw new AssertionError("Wave10IntegerPathsCheck: char spine too long");
  }

  private static void checkShow(String tag, BigInteger v) {
    String want = v.toString();
    Thunk tail = unevaluatedThunk();
    Fiber f = fiber();
    if (v.signum() >= 0) {
      check(tag + "-tostr", BigNatOps.integerToString(f, conInteger(v), tail, INFO_CONS, INFO_CHAR));
      check(tag + "-tostr-digits", readChars(f.r[0], tail).equals(want));
      check(tag + "-tostr-tail", tail.stateAcquire() == Thunk.UNEVALUATED);
    } else {
      f = fiber();
      armSentinels(f);
      check(tag + "-tostr-neg", !BigNatOps.integerToString(f, conInteger(v), tail,
          INFO_CONS, INFO_CHAR));
      checkUntouched(tag + "-tostr-neg", f);
    }
    for (long p : new long[] {0L, 6L, 7L, 100L}) {
      Thunk tail2 = unevaluatedThunk();
      f = fiber();
      check(tag + "-prec-" + p,
          BigNatOps.cshowsPrec2(f, p, conInteger(v), tail2, INFO_CONS, INFO_CHAR));
      String got = readChars(f.r[0], tail2);
      boolean paren = v.signum() < 0 && p > 6;
      String wantP = paren ? "(" + want + ")" : want;
      check(tag + "-prec-digits-" + p, got.equals(wantP));
      check(tag + "-prec-tail-" + p, tail2.stateAcquire() == Thunk.UNEVALUATED);
    }
    // At most one C# closure per digit value is allocated per call.
    Thunk tail3 = unevaluatedThunk();
    f = fiber();
    check(tag + "-shared", BigNatOps.cshowsPrec2(f, 0L, conInteger(v), tail3,
        INFO_CONS, INFO_CHAR));
    Map<Con, Boolean> chars = new IdentityHashMap<>();
    Object cur = f.r[0];
    while (cur != tail3) {
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      chars.put(BigNatOps.unwrapEvaluatedCon(((Con.R2) cell).ref(0)), Boolean.TRUE);
      cur = ((Con.R2) cell).ref(1);
    }
    check(tag + "-shared-n", chars.size() <= 11);
    check(tag + "-shared-tail", tail3.stateAcquire() == Thunk.UNEVALUATED);
  }

  private static void showSweep() {
    checkShow("show-zero", BigInteger.ZERO);
    checkShow("show-one", BigInteger.ONE);
    checkShow("show-negone", BigInteger.ONE.negate());
    checkShow("show-42", BigInteger.valueOf(42));
    checkShow("show-neg42", BigInteger.valueOf(-42));
    checkShow("show-max", BigInteger.valueOf(Long.MAX_VALUE));
    checkShow("show-min", BigInteger.valueOf(Long.MIN_VALUE));
    checkShow("show-2p63", BigInteger.ONE.shiftLeft(63));
    checkShow("show-2p64m1", BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    checkShow("show-2p64", BigInteger.ONE.shiftLeft(64));
    checkShow("show-2p64m1neg", BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE).negate());
    for (long seed : new long[] {0L, 7L, 12345L}) {
      BigInteger v = BigInteger.TWO.pow(4096).add(BigInteger.valueOf(seed));
      check("show-2p4096-len-" + seed, v.toString().length() == 1234);
      checkShow("show-2p4096-" + seed, v);
      checkShow("show-neg2p4096-" + seed, v.negate());
    }
    checkShow("show-modulus", MODULUS);
    checkShow("show-negmodulus", MODULUS.negate());
    // 130-limb show stays exact (BigInteger leg past the 128-limb chunk cap).
    checkShow("show-130", BigInteger.ONE.shiftLeft(8320).add(BigInteger.valueOf(13)));
    checkShow("show-neg130", BigInteger.ONE.shiftLeft(8320).add(BigInteger.valueOf(13)).negate());
    // 200-limb show stays exact (below the 2048-byte fallback cutoff).
    checkShow("show-200", BigInteger.ONE.shiftLeft(12800).add(BigInteger.valueOf(17)));
    // Beyond 2048 bytes both show legs decline with registers untouched.
    BigInteger huge = BigInteger.ONE.shiftLeft(20000).add(BigInteger.ONE);
    Object chuge = conInteger(huge);
    Thunk tail = unevaluatedThunk();
    Fiber f = fiber();
    armSentinels(f);
    check("show-huge-tostr", !BigNatOps.integerToString(f, chuge, tail, INFO_CONS, INFO_CHAR));
    checkUntouched("show-huge-tostr", f);
    check("show-huge-tail", tail.stateAcquire() == Thunk.UNEVALUATED);
    f = fiber();
    armSentinels(f);
    check("show-huge-prec", !BigNatOps.cshowsPrec2(f, 0L, chuge, tail, INFO_CONS, INFO_CHAR));
    checkUntouched("show-huge-prec", f);
    // Non-canonical zero-padded 2056-byte magnitudes (raw backing > 2048
    // bytes, trimmed eff == 1 with low limb 1) must refuse on both show legs
    // with registers AND allocation counter untouched.
    long[] paddedLimbs = new long[257];
    paddedLimbs[0] = 1L;
    Object[] paddedCons = {
        new Con.R1(INFO_IP, raw(paddedLimbs)),
        new Con.R1(INFO_IN, raw(paddedLimbs)),
    };
    String[] paddedTags = {"show-pad-ip", "show-pad-in"};
    for (int i = 0; i < paddedCons.length; i++) {
      Thunk ptail = unevaluatedThunk();
      f = fiber();
      armSentinels(f);
      check(paddedTags[i] + "-tostr",
          !BigNatOps.integerToString(f, paddedCons[i], ptail, INFO_CONS, INFO_CHAR));
      checkUntouched(paddedTags[i] + "-tostr", f);
      check(paddedTags[i] + "-tostr-tail", ptail.stateAcquire() == Thunk.UNEVALUATED);
      for (long p : new long[] {0L, 7L}) {
        Thunk ptail2 = unevaluatedThunk();
        f = fiber();
        armSentinels(f);
        check(paddedTags[i] + "-prec-" + p,
            !BigNatOps.cshowsPrec2(f, p, paddedCons[i], ptail2, INFO_CONS, INFO_CHAR));
        checkUntouched(paddedTags[i] + "-prec-" + p, f);
        check(paddedTags[i] + "-prec-tail-" + p, ptail2.stateAcquire() == Thunk.UNEVALUATED);
      }
    }
  }

  // -------------------------------------------- mul/sqr/add overflow legs

  private static void checkArithTriple(String tag, Object ca, Object cb, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check(tag + "-add", BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-add", f.r[0], a.add(b));
    f = fiber();
    check(tag + "-sub", BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-sub", f.r[0], a.subtract(b));
    f = fiber();
    check(tag + "-mul", BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-mul", f.r[0], a.multiply(b));
    f = fiber();
    check(tag + "-sqr-a", BigNatOps.integerSqr(f, ca, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-sqr-a", f.r[0], a.multiply(a));
  }

  private static void arithOverflow() {
    BigInteger max = BigInteger.valueOf(Long.MAX_VALUE);
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    BigInteger[][] pairs = {
        {max, BigInteger.ONE},
        {max, max},
        {min, BigInteger.ONE.negate()},
        {min, min},
        {max, min},
        {BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63)},
        {BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
            BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)},
        {BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(3)),
            BigInteger.valueOf(6364136223846793005L)},
        {BigInteger.TWO.pow(2048), BigInteger.TWO.pow(2048)},
        {MODULUS, MODULUS},
        {BigInteger.TWO.pow(4096), BigInteger.valueOf(7)},
    };
    for (int i = 0; i < pairs.length; i++) {
      checkArithTriple("ovf-" + i, conInteger(pairs[i][0]), conInteger(pairs[i][1]),
          pairs[i][0], pairs[i][1]);
    }
    // Natural overflow legs: carry out of 64 bits lands in NB.
    BigInteger all = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    Fiber f = fiber();
    check("novf-add", BigNatOps.naturalAdd(f, conNatural(all), conNatural(BigInteger.ONE),
        INFO_NS, INFO_NB));
    checkNatural("novf-add", f.r[0], BigInteger.ONE.shiftLeft(64));
    f = fiber();
    check("novf-mul", BigNatOps.naturalMul(f, conNatural(all), conNatural(all),
        INFO_NS, INFO_NB));
    checkNatural("novf-mul", f.r[0], all.multiply(all));
    f = fiber();
    check("novf-sqr", BigNatOps.naturalSqr(f, conNatural(MODULUS), INFO_NS, INFO_NB));
    checkNatural("novf-sqr", f.r[0], MODULUS.multiply(MODULUS));
    f = fiber();
    check("novf-sqr-small", BigNatOps.naturalSqr(f, conNatural(all), INFO_NS, INFO_NB));
    checkNatural("novf-sqr-small", f.r[0], all.multiply(all));
  }

  // -------------------------------------------- refusal parity

  private static void zeroDivisors() {
    Object zero = conInteger(BigInteger.ZERO);
    Object one = conInteger(BigInteger.ONE);
    checkDivRefused("zdiv-is", one, zero);
    Object nzero = conNatural(BigInteger.ZERO);
    Object none = conNatural(BigInteger.ONE);
    Fiber f = fiber();
    armSentinels(f);
    check("zdiv-ns", !BigNatOps.naturalQuot(f, none, nzero, INFO_NS, INFO_NB));
    checkUntouched("zdiv-ns", f);
    ByteArray[] zeros = {new ByteArray(0), raw(0L), raw(0L, 0L)};
    ByteArray[] dividends = {new ByteArray(0), raw(42L),
        BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(4096))};
    for (int zi = 0; zi < zeros.length; zi++) {
      for (int ai = 0; ai < dividends.length; ai++) {
        String tag = "zdiv-bn-" + zi + "-" + ai;
        f = fiber();
        armSentinels(f);
        check(tag + "-quot", !BigNatOps.bigNatQuot(f, dividends[ai], zeros[zi]));
        checkUntouched(tag + "-quot", f);
        f = fiber();
        armSentinels(f);
        check(tag + "-rem", !BigNatOps.bigNatRem(f, dividends[ai], zeros[zi]));
        checkUntouched(tag + "-rem", f);
        f = fiber();
        armSentinels(f);
        check(tag + "-quotrem", !BigNatOps.bigNatQuotRem(f, dividends[ai], zeros[zi]));
        checkUntouched(tag + "-quotrem", f);
      }
    }
  }

  private static void lazyRefusals() {
    Object good = conInteger(BigInteger.valueOf(42));
    Object big = conInteger(MODULUS);
    Object[] bads = {unevaluatedThunk(), blackholedThunk()};
    for (int k = 0; k < bads.length; k++) {
      Object bad = bads[k];
      checkDivRefused("lazy-" + k, bad, good);
      checkDivRefused("lazy-rev-" + k, good, bad);
      checkDivRefused("lazy-big-" + k, bad, big);
      Fiber f = fiber();
      armSentinels(f);
      check("lazy-shl-" + k, !BigNatOps.integerShiftL(f, bad, 3L,
          INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("lazy-shl-" + k, f);
      f = fiber();
      armSentinels(f);
      check("lazy-shr-" + k, !BigNatOps.integerShiftR(f, bad, 3L,
          INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("lazy-shr-" + k, f);
      f = fiber();
      armSentinels(f);
      check("lazy-sqr-" + k, !BigNatOps.integerSqr(f, bad, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("lazy-sqr-" + k, f);
      f = fiber();
      armSentinels(f);
      check("lazy-show-" + k, !BigNatOps.cshowsPrec2(f, 0L, bad, new Object(),
          INFO_CONS, INFO_CHAR));
      checkUntouched("lazy-show-" + k, f);
      if (bad instanceof Thunk t && t.stateAcquire() == Thunk.UNEVALUATED) {
        check("lazy-unforced-" + k, t.payload() == null);
      }
    }
    // The unlifted BigNat lanes take ByteArray carriers directly (never
    // Thunks), so an empty dividend shift exercises the no-force path.
    Fiber f = fiber();
    check("lazy-bn-empty", BigNatOps.bigNatShiftR(f, new ByteArray(0), 1L));
    check("lazy-bn-empty-val", ((ByteArray) f.r[0]).length() == 0);
  }

  public static void main(String[] args) {
    nearEqualSigns();
    adversarialDiv();
    randomDivSweep();
    naturalDivSweep();
    bigNatShifts();
    integerShifts();
    naturalShifts();
    showSweep();
    arithOverflow();
    zeroDivisors();
    lazyRefusals();

    System.out.println("Wave10IntegerPathsCheck: " + checks + " checks passed");
  }
}
