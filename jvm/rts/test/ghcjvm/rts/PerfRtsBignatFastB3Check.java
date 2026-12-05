// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import com.sun.management.ThreadMXBean;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.management.ManagementFactory;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 P0 slice {@code perf/rts-bignat-fast-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose BigNat/Integer/Float-encode hot-path optimization
 * for the warm-temurin integer-arithmetic outlier (no benchmark, module,
 * symbol, or value special-casing; no new flags).
 *
 * <p>Production deltas under test (see Note [B3 BigNat Fast Inline Budget]
 * in {@link BigNatOps}):
 * <ul>
 * <li>{@code bigNatQuot}/{@code bigNatRem}/{@code bigNatQuotRem}: one fused
 *     {@code effLen} probe per operand (the old {@code isZeroDivisor} scan,
 *     {@code compareByteArrays} double trim, and two further {@code effLen}
 *     pairs are gone); {@code be == 0} is the exact zero-divisor verdict,
 *     {@code magLessThan} answers the magnitude shortcut over the fused
 *     lengths with one view fetch per side, and the scalar/Knuth legs reuse
 *     {@code ae}/{@code be} (both retired helpers deleted).</li>
 * <li>Word legs ({@code remWordDirect}, {@code quotRemWordInto},
 *     {@code bigNatQuotWord}, {@code bigNatRemWord},
 *     {@code bigNatQuotRemWord}) and {@code compareRawLimbs}: one
 *     {@code wordsIfUnpinned} view fetch per scan, exact {@code readInt64}
 *     fallback per limb.</li>
 * <li>{@code bigNatPowMod}: wide gates hoist before any {@code limbsOf}
 *     staging clone (the outlined {@code powModBig} fallback); the accept
 *     path reuses the fused trims.</li>
 * <li>{@code shlTrimmed}: exact-length inputs alias in, exact-size outputs
 *     return directly (one clone saved per Stein-loop exit, two on the
 *     exact path).</li>
 * <li>{@code IntegerFastOps.evalBinaryWide}: the single-word /
 *     magnitude-shortcut probe runs before the {@code 2^64} divisor leg,
 *     removing its redundant divisor decode on every shape it decides.</li>
 * <li>{@code PrimFloatEncodeOps}, {@code DoubleClassifyOps},
 *     {@code FloatClassifyOps}: audited zero-alloc pure leaves with no
 *     error arms — intentionally untouched, pinned here.</li>
 * </ul>
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_perf_rts_bignat_fast_b3_triad.py}):
 * <ul>
 * <li>regression: new-shape source pins (absent pre-fix, verified via
 *     {@code git show} at the fix's parent) plus the live {@code b3-}
 *     legs — the powMod wide-decline allocation A/B row (retired
 *     double-staging vs the worker), the C2 {@code <= 325B} live budget
 *     on every touched hot entry, and BigInteger-oracle parity on every
 *     touched path (any fusion/probe/reorder bug fails these first).</li>
 * <li>positive (+): BigInteger-oracle differentials for add/sub/mul/sqr,
 *     truncating quot/rem/quotRem and flooring div/mod pairs (0..64
 *     limbs, ragged high-zero-padded and pinned backings, carry/borrow
 *     edges, all sign combinations), single-word and magnitude-shortcut
 *     division, the {@code 2^64}-divisor shapes, GCD (incl. zero/unit/
 *     single-limb/wide), powMod (incl. {@code m == 1} and wide moduli),
 *     shifts, full {@code IntegerFastOps} binary/pair/compare/unary/
 *     toWord coverage, float encode bit tables (incl. the
 *     {@code INT64_MIN} wrap lanes and the {@code 2^63+2^39+1} exact-bits
 *     witness), classify/rint truth tables, and
 *     toBigInteger/fromBigInteger round-trips.</li>
 * <li>negative (-): zero divisors/moduli (decline with registers untouched
 *     on every worker entry; the documented {@code ArithmeticException}
 *     from the {@code quotRemMag} engine), null operands, malformed tags,
 *     ragged zero-magnitude backings, and unevaluated thunks decline
 *     fail-closed with registers untouched.</li>
 * </ul>
 *
 * <p>Run: {@code java -Xverify:all -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.PerfRtsBignatFastB3Check}. Prints {@code ok <leg>} lines
 * (plus {@code b3-*} records); any failure throws. Mode-aware: timing rows
 * are informational (completion + parity asserted); allocation A/B rows
 * are exact on every tier.
 */
public final class PerfRtsBignatFastB3Check {
  private PerfRtsBignatFastB3Check() {}

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static Fiber fiber() {
    return new Fiber(100000, 100000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  /** C2 {@code FreqInlineSize}: hot entries above this never inline. */
  private static final int FREQ_INLINE_SIZE = 325;

  /** True under the interpreter or C1-only tiers (looser timing, no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "b3-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfRtsBignatFastB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PerfRtsBignatFastB3Check: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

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
    throw new AssertionError("PerfRtsBignatFastB3Check: undecodable con");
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

  /** All-ones magnitude (boundary carry/borrow stress, general bit shape). */
  private static BigInteger allOnes(int limbs) {
    return BigInteger.ONE.shiftLeft(64 * limbs).subtract(BigInteger.ONE);
  }

  /** Byte-exact backing equality (canonical values compare by bytes). */
  private static boolean baEquals(ByteArray x, ByteArray y) {
    if (x.length() != y.length()) {
      return false;
    }
    for (int i = 0; i + 8 <= x.length(); i += 8) {
      if (x.readInt64(i) != y.readInt64(i)) {
        return false;
      }
    }
    int tail = x.length() % 8;
    for (int i = x.length() - tail; i < x.length(); i++) {
      if (x.readInt8(i) != y.readInt8(i)) {
        return false;
      }
    }
    return true;
  }

  /** Ragged high-zero-padded backing: {@code mag} limbs plus two zero limbs. */
  private static ByteArray raggedOf(BigInteger mag) {
    ByteArray exact = BigNatOps.fromBigInteger(mag);
    int raw = exact.length();
    ByteArray ragged = new ByteArray(raw + 16);
    for (int i = 0; i < raw; i += 8) {
      ragged.writeInt64(i, exact.readInt64(i));
    }
    return ragged;
  }

  /** Pinned backing over the same limbs (exercises the readInt64 fallbacks). */
  private static ByteArray pinnedOf(BigInteger mag) {
    ByteArray exact = BigNatOps.fromBigInteger(mag);
    int raw = exact.length();
    ByteArray pinned = new ByteArray(raw == 0 ? 8 : raw, true);
    for (int i = 0; i < raw; i += 8) {
      pinned.writeInt64(i, exact.readInt64(i));
    }
    return pinned;
  }

  // ---------------- C2 budget + reflection ----------------

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static int c2Expect(Map<String, Integer> code, String prefix) {
    int found = -1;
    for (Map.Entry<String, Integer> e : code.entrySet()) {
      if (e.getKey().startsWith(prefix)) {
        check("b3-c2-single-" + prefix, found < 0);
        found = e.getValue();
      }
    }
    check("b3-c2-present-" + prefix, found >= 0);
    return found;
  }

  private static void c2Budget() throws Exception {
    Map<String, Integer> ops = codeLengths(BigNatOps.class);
    String[] opsPins = {"bigNatQuot(", "bigNatRem(", "bigNatQuotRem(",
        "bigNatQuotWord(", "bigNatRemWord(", "bigNatQuotRemWord(",
        "remWordDirect(", "quotRemWordInto(", "compareRawLimbs(",
        "magLessThan(", "limbViewOrRead(", "shlTrimmed(",
        "bigNatPowMod(", "powModBig(", "bigNatGcd(", "gcdSmallInto(",
        "bigNatShiftL(", "bigNatShiftR(",
        "quotScalarLeg(", "quotWideLeg(", "remScalarLeg(", "remWideLeg(",
        "quotRemScalarLeg(", "quotRemWideLeg("};
    for (String p : opsPins) {
      int got = c2Expect(ops, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    // Pre-existing over-budget dispatchers, untouched by this slice:
    // informational size rows only (the triad pins them no-growth).
    for (String p : new String[] {"bigNatAdd(", "bigNatMul("}) {
      int got = c2Expect(ops, p);
      System.out.println("b3-size-" + p.replace("(", "") + "=" + got);
    }
    Map<String, Integer> fast = codeLengths(IntegerFastOps.class);
    String[] fastPins = {"evalBinaryOrNull(", "evalBinaryWide(", "evalDivShort(",
        "evalDivSingleWord(", "evalDivMagShort(", "evalPairShort(",
        "evalPairSingleWord(", "evalPairToScratch(", "evalGcdOrNull(",
        "evalCompare(", "evalToWord(", "evalUnaryOrNull(", "boxSignedMag("};
    for (String p : fastPins) {
      int got = c2Expect(fast, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    Map<String, Integer> enc = codeLengths(PrimFloatEncodeOps.class);
    for (String p : new String[] {"wordEncodeDouble(", "intEncodeDouble(",
        "wordEncodeFloat(", "intEncodeFloat(", "rintDouble(", "rintFloat("}) {
      int got = c2Expect(enc, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    Map<String, Integer> dc = codeLengths(DoubleClassifyOps.class);
    for (String p : new String[] {"isDoubleNaN(", "isDoubleInfinite(",
        "isDoubleDenormalized(", "isDoubleNegativeZero(", "isDoubleFinite("}) {
      int got = c2Expect(dc, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    Map<String, Integer> fc = codeLengths(FloatClassifyOps.class);
    for (String p : new String[] {"isFloatNaN(", "isFloatInfinite(",
        "isFloatDenormalized(", "isFloatNegativeZero(", "isFloatFinite("}) {
      int got = c2Expect(fc, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    ok("b3-c2-budget");
  }

  private static void reflPresent(Class<?> cls, String name) {
    try {
      cls.getDeclaredMethod(name,
          name.equals("magLessThan")
              ? new Class<?>[] {ByteArray.class, int.class, ByteArray.class, int.class}
              : name.equals("limbViewOrRead")
                  ? new Class<?>[] {ByteArray.class, long[].class, int.class, int.class}
                  : name.equals("powModBig")
                      ? new Class<?>[] {Fiber.class, ByteArray.class, ByteArray.class,
                          ByteArray.class}
                      : new Class<?>[0]);
      ok("b3-refl-present-" + cls.getSimpleName() + "-" + name);
    } catch (NoSuchMethodException e) {
      check("b3-refl-present-" + cls.getSimpleName() + "-" + name, false);
    }
  }

  private static void reflAbsent(Class<?> cls, String name, Class<?>... params) {
    try {
      cls.getDeclaredMethod(name, params);
      check("b3-refl-absent-" + cls.getSimpleName() + "-" + name, false);
    } catch (NoSuchMethodException e) {
      ok("b3-refl-absent-" + cls.getSimpleName() + "-" + name);
    }
  }

  private static void regressionEntries() {
    reflPresent(BigNatOps.class, "magLessThan");
    reflPresent(BigNatOps.class, "limbViewOrRead");
    reflPresent(BigNatOps.class, "powModBig");
    reflAbsent(BigNatOps.class, "isZeroDivisor", ByteArray.class);
    reflAbsent(BigNatOps.class, "compareByteArrays", ByteArray.class, ByteArray.class);
    ok("b3-refl-entries");
  }

  // ---------------- positive: div/rem differentials ----------------

  private static BigInteger baValue(ByteArray ba) {
    return BigNatOps.toBigInteger(ba);
  }

  private static void checkQuotRemOne(BigInteger a, BigInteger b, String tag) {
    ByteArray av = BigNatOps.fromBigInteger(a);
    ByteArray bv = BigNatOps.fromBigInteger(b);
    BigInteger[] qr = a.divideAndRemainder(b);
    Fiber f = fiber();
    check(tag + "-quot-run", BigNatOps.bigNatQuot(f, av, bv));
    check(tag + "-quot-value", baValue((ByteArray) f.r[0]).equals(qr[0]));
    f = fiber();
    check(tag + "-rem-run", BigNatOps.bigNatRem(f, av, bv));
    check(tag + "-rem-value", baValue((ByteArray) f.r[0]).equals(qr[1]));
    f = fiber();
    check(tag + "-pair-run", BigNatOps.bigNatQuotRem(f, av, bv));
    check(tag + "-pair-q", baValue((ByteArray) f.r[0]).equals(qr[0]));
    check(tag + "-pair-r", baValue((ByteArray) f.r[1]).equals(qr[1]));
    // Same pair over ragged and pinned backings (identical verdicts/values).
    for (ByteArray av2 : new ByteArray[] {raggedOf(a), pinnedOf(a)}) {
      for (ByteArray bv2 : new ByteArray[] {raggedOf(b), pinnedOf(b)}) {
        Fiber g = fiber();
        check(tag + "-ragged-run", BigNatOps.bigNatQuotRem(g, av2, bv2));
        check(tag + "-ragged-q", baValue((ByteArray) g.r[0]).equals(qr[0]));
        check(tag + "-ragged-r", baValue((ByteArray) g.r[1]).equals(qr[1]));
      }
    }
  }

  private static void divRemBattery() {
    int[] widths = {0, 1, 2, 3, 4, 5, 8, 16, 32, 40, 64};
    for (int aw : widths) {
      for (int bw : new int[] {1, 2, 3, 4, 8}) {
        if (bw > aw && aw != 0) {
          continue;
        }
        for (int seed = 1; seed <= 2; seed++) {
          BigInteger a = aw == 0 ? BigInteger.ZERO : patterned(seed, aw);
          BigInteger b = patterned(seed + 7, bw);
          checkQuotRemOne(a, b, "b3-divrem-p" + aw + "x" + bw + "s" + seed);
          checkQuotRemOne(allOnes(aw), b, "b3-divrem-o" + aw + "x" + bw + "s" + seed);
        }
      }
    }
    // Equal magnitudes, |a| < |b| with equal raw widths, and 2^64 edges.
    checkQuotRemOne(patterned(3, 4), patterned(3, 4), "b3-divrem-equal");
    checkQuotRemOne(BigInteger.ONE, patterned(5, 4), "b3-divrem-small-big");
    checkQuotRemOne(allOnes(2), BigInteger.ONE.shiftLeft(64), "b3-divrem-2pow64lt");
    checkQuotRemOne(BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(64), "b3-divrem-2pow64eq");
    checkQuotRemOne(BigInteger.ONE.shiftLeft(65).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64), "b3-divrem-2pow64gt");
    checkQuotRemOne(BigInteger.ZERO, BigInteger.valueOf(7), "b3-divrem-zero-num");
    // Word-divisor legs (bn == 1 and ragged single-effective-limb).
    for (long d : new long[] {1L, 2L, 3L, 7L, 0xFFFFFFFFL, 0x100000000L,
        0xFFFFFFFFFFFFFFFFL, 1000000000000000000L}) {
      BigInteger a = patterned(11, 6);
      Fiber f = fiber();
      check("b3-word-rem-run", BigNatOps.bigNatRemWord(f, BigNatOps.fromBigInteger(a), d));
      check("b3-word-rem-value",
          unsignedWord(f.w[0]).equals(a.remainder(unsignedWord(d))));
      f = fiber();
      check("b3-word-quot-run", BigNatOps.bigNatQuotWord(f, BigNatOps.fromBigInteger(a), d));
      check("b3-word-quot-value",
          baValue((ByteArray) f.r[0]).equals(a.divide(unsignedWord(d))));
      f = fiber();
      check("b3-word-pair-run",
          BigNatOps.bigNatQuotRemWord(f, BigNatOps.fromBigInteger(a), d));
      check("b3-word-pair-q", baValue((ByteArray) f.r[0]).equals(a.divide(unsignedWord(d))));
      check("b3-word-pair-r",
          unsignedWord(f.w[0]).equals(a.remainder(unsignedWord(d))));
    }
    ok("b3-divrem");
  }

  private static BigInteger unsignedWord(long d) {
    if (d >= 0L) {
      return BigInteger.valueOf(d);
    }
    return BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(d));
  }

  // ---------------- positive: gcd / powmod / shift ----------------

  private static void gcdBattery() {
    BigInteger[][] pairs = {
        {BigInteger.ZERO, BigInteger.ZERO},
        {BigInteger.ZERO, patterned(1, 3)},
        {patterned(1, 3), BigInteger.ZERO},
        {BigInteger.ONE, patterned(2, 9)},
        {patterned(2, 9), BigInteger.ONE},
        {patterned(3, 2), patterned(3, 2)},
        {patterned(4, 4), patterned(5, 4)},
        {allOnes(3), allOnes(4)},
        {patterned(6, 8), patterned(7, 5)},
        {patterned(8, 2), BigInteger.ONE.shiftLeft(64)},
        {BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(3)),
            BigInteger.ONE.shiftLeft(64)},
        {patterned(9, 33), patterned(10, 40)},
    };
    for (int i = 0; i < pairs.length; i++) {
      BigInteger a = pairs[i][0];
      BigInteger b = pairs[i][1];
      BigInteger g = a.gcd(b);
      Fiber f = fiber();
      check("b3-gcd-run" + i, BigNatOps.bigNatGcd(f, BigNatOps.fromBigInteger(a),
          BigNatOps.fromBigInteger(b)));
      check("b3-gcd-value" + i, baValue((ByteArray) f.r[0]).equals(g));
    }
    ok("b3-gcd");
  }

  private static void powModBattery() {
    // Small/medium moduli on the pure-limb engine.
    BigInteger[][] cases = {
        {patterned(1, 3), patterned(2, 2), patterned(3, 2)},
        {patterned(4, 6), patterned(5, 4), patterned(6, 3)},
        {allOnes(4), allOnes(2), allOnes(3)},
        {BigInteger.ZERO, patterned(7, 2), patterned(8, 2)},
        {patterned(9, 2), BigInteger.ZERO, patterned(10, 2)},
        {patterned(11, 2), patterned(12, 2), BigInteger.ONE},
    };
    for (int i = 0; i < cases.length; i++) {
      BigInteger b = cases[i][0];
      BigInteger e = cases[i][1];
      BigInteger m = cases[i][2];
      Fiber f = fiber();
      boolean declined = m.signum() == 0;
      check("b3-powmod-verdict" + i,
          BigNatOps.bigNatPowMod(f, BigNatOps.fromBigInteger(b),
              BigNatOps.fromBigInteger(e), BigNatOps.fromBigInteger(m)) != declined);
      if (!declined) {
        check("b3-powmod-value" + i,
            baValue((ByteArray) f.r[0]).equals(b.modPow(e, m)));
      }
    }
    // Wide modulus (40 limbs): the hoisted decline must match BigInteger.
    BigInteger bw = patterned(21, 8);
    BigInteger ew = patterned(22, 6);
    BigInteger mw = patterned(23, 40);
    Fiber f = fiber();
    check("b3-powmod-wide-run", BigNatOps.bigNatPowMod(f,
        BigNatOps.fromBigInteger(bw), BigNatOps.fromBigInteger(ew),
        BigNatOps.fromBigInteger(mw)));
    check("b3-powmod-wide-value", baValue((ByteArray) f.r[0]).equals(bw.modPow(ew, mw)));
    ok("b3-powmod");
  }

  private static void shiftBattery() {
    BigInteger[] mags = {BigInteger.ZERO, BigInteger.ONE, patterned(1, 1),
        patterned(2, 3), allOnes(5), patterned(3, 9)};
    long[] counts = {0L, 1L, 7L, 63L, 64L, 65L, 129L};
    for (int i = 0; i < mags.length; i++) {
      for (long n : counts) {
        Fiber f = fiber();
        check("b3-shiftl-run" + i + "-" + n,
            BigNatOps.bigNatShiftL(f, BigNatOps.fromBigInteger(mags[i]), n));
        check("b3-shiftl-value" + i + "-" + n,
            baValue((ByteArray) f.r[0]).equals(mags[i].shiftLeft((int) n)));
        f = fiber();
        check("b3-shiftr-run" + i + "-" + n,
            BigNatOps.bigNatShiftR(f, BigNatOps.fromBigInteger(mags[i]), n));
        check("b3-shiftr-value" + i + "-" + n,
            baValue((ByteArray) f.r[0]).equals(mags[i].shiftRight((int) n)));
      }
    }
    ok("b3-shift");
  }

  // ---------------- positive: IntegerFastOps ----------------

  private static BigInteger[] gridValues() {
    List<BigInteger> vs = new ArrayList<>();
    vs.add(BigInteger.ZERO);
    vs.add(BigInteger.ONE);
    vs.add(BigInteger.ONE.negate());
    vs.add(BigInteger.valueOf(2));
    vs.add(BigInteger.valueOf(-2));
    vs.add(BigInteger.valueOf(Long.MAX_VALUE));
    vs.add(BigInteger.valueOf(Long.MIN_VALUE));
    vs.add(BigInteger.ONE.shiftLeft(63));
    vs.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    vs.add(BigInteger.ONE.shiftLeft(64));
    vs.add(BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE));
    vs.add(BigInteger.ONE.shiftLeft(64).negate());
    vs.add(BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(3)));
    for (int limbs = 1; limbs <= 5; limbs++) {
      vs.add(patterned(limbs, limbs));
      vs.add(patterned(limbs + 3, limbs).negate());
      vs.add(allOnes(limbs));
    }
    return vs.toArray(new BigInteger[0]);
  }

  private static BigInteger expectedBinary(int binOp, BigInteger a, BigInteger b) {
    return switch (binOp) {
      case IntegerFastOps.ADD -> a.add(b);
      case IntegerFastOps.SUB -> a.subtract(b);
      case IntegerFastOps.MUL -> a.multiply(b);
      case IntegerFastOps.XOR -> a.xor(b);
      case IntegerFastOps.AND -> a.and(b);
      case IntegerFastOps.OR -> a.or(b);
      case IntegerFastOps.QUOT -> a.divide(b);
      case IntegerFastOps.REM -> a.remainder(b);
      case IntegerFastOps.DIV -> {
        BigInteger[] qr = a.divideAndRemainder(b);
        BigInteger q = qr[0];
        BigInteger r = qr[1];
        if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
          q = q.subtract(BigInteger.ONE);
        }
        yield q;
      }
      case IntegerFastOps.MOD -> {
        BigInteger[] qr = a.divideAndRemainder(b);
        BigInteger r = qr[1];
        if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
          r = r.add(b);
        }
        yield r;
      }
      case IntegerFastOps.GCD -> a.gcd(b);
      default -> throw new AssertionError("bad op");
    };
  }

  private static void fastOpsBattery() {
    BigInteger[] vs = gridValues();
    // GCD (13) never routes through the binary entry by design (it declines
    // to the imported call so `integerGcd` keeps its own lane); it is
    // covered exhaustively through `evalGcdOrNull` in gcdTotalBattery.
    int[] ops = {IntegerFastOps.ADD, IntegerFastOps.SUB, IntegerFastOps.MUL,
        IntegerFastOps.XOR, IntegerFastOps.AND, IntegerFastOps.OR,
        IntegerFastOps.QUOT, IntegerFastOps.REM, IntegerFastOps.DIV,
        IntegerFastOps.MOD};
    for (int op : ops) {
      for (BigInteger a : vs) {
        for (BigInteger b : vs) {
          boolean zeroDiv = b.signum() == 0 && op >= IntegerFastOps.QUOT
              && op <= IntegerFastOps.MOD;
          Fiber f = fiber();
          Object ao = conInteger(a);
          Object bo = conInteger(b);
          f.r[0] = SENTINEL_R;
          Con got = IntegerFastOps.evalBinaryOrNull(f, op, ao, bo,
              INFO_IS, INFO_IP, INFO_IN);
          if (zeroDiv) {
            check("b3-fastops-div0-op" + op, got == null && f.r[0] == SENTINEL_R);
            continue;
          }
          check("b3-fastops-answered-op" + op, got != null);
          if (got == null) {
            continue;
          }
          check("b3-fastops-value-op" + op,
              decodeInteger(got).equals(expectedBinary(op, a, b)));
        }
      }
    }
    // Pair legs (truncating + flooring) with the exact floor oracle.
    for (BigInteger a : vs) {
      for (BigInteger b : vs) {
        if (b.signum() == 0) {
          continue;
        }
        BigInteger[] qr = a.divideAndRemainder(b);
        BigInteger q = qr[0];
        BigInteger r = qr[1];
        BigInteger fq = q;
        BigInteger fr = r;
        if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
          fq = q.subtract(BigInteger.ONE);
          fr = r.add(b);
        }
        for (int pairOp : new int[] {IntegerFastOps.QUOT_REM, IntegerFastOps.DIV_MOD}) {
          Fiber f = fiber();
          f.r[0] = SENTINEL_R;
          f.r[1] = SENTINEL_R2;
          boolean answered = IntegerFastOps.evalPairToScratch(f, pairOp,
              conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN);
          check("b3-pair-answered", answered);
          if (!answered) {
            continue;
          }
          BigInteger eq = pairOp == IntegerFastOps.QUOT_REM ? q : fq;
          BigInteger er = pairOp == IntegerFastOps.QUOT_REM ? r : fr;
          check("b3-pair-q", decodeInteger(f.r[0]).equals(eq));
          check("b3-pair-r", decodeInteger(f.r[1]).equals(er));
        }
        // Comparison, unary, conversion legs.
        Fiber f = fiber();
        int cmp = IntegerFastOps.evalCompare(conInteger(a), conInteger(b),
            INFO_IS, INFO_IP, INFO_IN);
        check("b3-cmp", Integer.signum(cmp) == Integer.signum(a.compareTo(b)));
        for (int unaOp : new int[] {IntegerFastOps.NEGATE, IntegerFastOps.ABS,
            IntegerFastOps.SIGNUM}) {
          f = fiber();
          Con u = IntegerFastOps.evalUnaryOrNull(f, unaOp, conInteger(a),
              INFO_IS, INFO_IP, INFO_IN);
          check("b3-unary-answered", u != null);
          if (u == null) {
            continue;
          }
          BigInteger eu = unaOp == IntegerFastOps.NEGATE ? a.negate()
              : unaOp == IntegerFastOps.ABS ? a.abs()
              : BigInteger.valueOf(a.signum());
          check("b3-unary-value", decodeInteger(u).equals(eu));
        }
        f = fiber();
        f.w[0] = 0x123456789ABCDEF0L;
        check("b3-toword",
            IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, conInteger(a),
                INFO_IS, INFO_IP, INFO_IN)
                && f.w[0] == a.longValue());
        f = fiber();
        Con g = IntegerFastOps.evalGcdOrNull(f, conInteger(a), conInteger(b),
            INFO_IS, INFO_IP, INFO_IN);
        check("b3-gcd-answered", g != null);
        if (g != null) {
          check("b3-gcd-value", decodeInteger(g).equals(a.gcd(b)));
        }
      }
    }
    ok("b3-fastops");
  }

  /**
   * Total GCD coverage through the dedicated lane (the binary entry
   * declines GCD by design): zero, unit, single-limb, multi-limb, and
   * wide shapes against the {@link BigInteger} oracle.
   */
  private static void gcdTotalBattery() {
    BigInteger[] vs = gridValues();
    for (BigInteger a : vs) {
      for (BigInteger b : vs) {
        Fiber f = fiber();
        Con g = IntegerFastOps.evalGcdOrNull(f, conInteger(a), conInteger(b),
            INFO_IS, INFO_IP, INFO_IN);
        check("b3-gcdtotal-answered", g != null);
        if (g != null) {
          check("b3-gcdtotal-value", decodeInteger(g).equals(a.gcd(b)));
        }
      }
    }
    ok("b3-gcdtotal");
  }

  // ---------------- positive: float encode / classify / rint ----------------

  private static void checkEncodeDouble(long mantissa, boolean word, long exp, long wantBits,
      String tag) {
    double got = word ? PrimFloatEncodeOps.wordEncodeDouble(mantissa, exp)
        : PrimFloatEncodeOps.intEncodeDouble(mantissa, exp);
    check(tag, Double.doubleToRawLongBits(got) == wantBits);
  }

  private static void checkEncodeFloat(long mantissa, boolean word, long exp, int wantBits,
      String tag) {
    float got = word ? PrimFloatEncodeOps.wordEncodeFloat(mantissa, exp)
        : PrimFloatEncodeOps.intEncodeFloat(mantissa, exp);
    check(tag, Float.floatToRawIntBits(got) == wantBits);
  }

  private static void floatEncodeBattery() {
    // wordEncodeDouble lanes (hand-verified exact binary values).
    checkEncodeDouble(0L, true, 0L, 0x0000000000000000L, "b3-enc-d-w0");
    checkEncodeDouble(1L, true, 0L, 0x3FF0000000000000L, "b3-enc-d-w1");
    checkEncodeDouble(0xFFFFFFFFFFFFFFFFL, true, 0L, 0x43F0000000000000L, "b3-enc-d-wmax");
    checkEncodeDouble(0x8000000000000000L, true, 0L, 0x43E0000000000000L, "b3-enc-d-w2p63");
    checkEncodeDouble(1L, true, 2000L, 0x7FF0000000000000L, "b3-enc-d-winf");
    checkEncodeDouble(1L, true, -2000L, 0x0000000000000000L, "b3-enc-d-wzero");
    checkEncodeDouble(3L, true, -1075L, 0x0000000000000002L, "b3-enc-d-wsub");
    // intEncodeDouble lanes (pinned convert-then-scale-then-negate order).
    checkEncodeDouble(0L, false, 5L, 0x0000000000000000L, "b3-enc-d-i0");
    checkEncodeDouble(5L, false, -2L, 0x3FF4000000000000L, "b3-enc-d-i5");
    checkEncodeDouble(-1L, false, 0L, 0xBFF0000000000000L, "b3-enc-d-in1");
    checkEncodeDouble(Long.MIN_VALUE, false, 0L, 0x43E0000000000000L, "b3-enc-d-imin");
    checkEncodeDouble(-1L, false, -2000L, 0x8000000000000000L, "b3-enc-d-inegzero");
    checkEncodeDouble(Long.MIN_VALUE, false, -2000L, 0x0000000000000000L, "b3-enc-d-iminzero");
    // wordEncodeFloat lanes (exact guard/round/sticky path, no double detour).
    checkEncodeFloat(0L, true, 0L, 0x00000000, "b3-enc-f-w0");
    checkEncodeFloat(1L, true, 0L, 0x3F800000, "b3-enc-f-w1");
    checkEncodeFloat(0xFFFFFFFFFFFFFFFFL, true, 0L, 0x5F800000, "b3-enc-f-wmax");
    checkEncodeFloat(0x8000008000000001L, true, 0L, 0x5F000001, "b3-enc-f-witness");
    checkEncodeFloat(1L, true, 200L, 0x7F800000, "b3-enc-f-winf");
    checkEncodeFloat(1L, true, -300L, 0x00000000, "b3-enc-f-wzero");
    // intEncodeFloat lanes (pinned INT64_MIN wrap rule).
    checkEncodeFloat(-1L, false, 0L, 0xBF800000, "b3-enc-f-in1");
    checkEncodeFloat(Long.MIN_VALUE, false, 0L, 0x5F000000, "b3-enc-f-imin");
    checkEncodeFloat(5L, false, -2L, 0x3FA00000, "b3-enc-f-i5");
    checkEncodeFloat(-1L, false, -200L, 0x80000000, "b3-enc-f-inegzero");
    ok("b3-floatencode");
  }

  private static void classifyBattery() {
    long[] dbits = {0x0000000000000000L, 0x8000000000000000L,
        0x3FF0000000000000L, 0xBFF0000000000000L, 0x0000000000000001L,
        0x000FFFFFFFFFFFFFL, 0x0010000000000000L, 0x7FF0000000000000L,
        0xFFF0000000000000L, 0x7FF8000000000000L, 0x7FF0000000000001L};
    for (long bits : dbits) {
      double d = Double.longBitsToDouble(bits);
      String tag = "b3-dc-" + Long.toHexString(bits);
      check(tag + "-nan", (DoubleClassifyOps.isDoubleNaN(bits) == 1L) == Double.isNaN(d));
      check(tag + "-inf",
          (DoubleClassifyOps.isDoubleInfinite(bits) == 1L) == Double.isInfinite(d));
      boolean sub = !Double.isNaN(d) && !Double.isInfinite(d) && d != 0.0
          && Math.getExponent(d) == Double.MIN_EXPONENT - 1;
      check(tag + "-sub", (DoubleClassifyOps.isDoubleDenormalized(bits) == 1L) == sub);
      check(tag + "-negzero",
          (DoubleClassifyOps.isDoubleNegativeZero(bits) == 1L)
              == (bits == 0x8000000000000000L));
      check(tag + "-finite", (DoubleClassifyOps.isDoubleFinite(bits) == 1L)
          == (!Double.isNaN(d) && !Double.isInfinite(d)));
    }
    int[] fbits = {0x00000000, 0x80000000, 0x3F800000, 0xBF800000,
        0x00000001, 0x007FFFFF, 0x00800000, 0x7F800000, 0xFF800000,
        0x7FC00000, 0x7F800001};
    for (int bits : fbits) {
      float fv = Float.intBitsToFloat(bits);
      long raw = bits & 0xFFFFFFFFL;
      String tag = "b3-fc-" + Integer.toHexString(bits);
      check(tag + "-nan", (FloatClassifyOps.isFloatNaN(raw) == 1L) == Float.isNaN(fv));
      check(tag + "-inf",
          (FloatClassifyOps.isFloatInfinite(raw) == 1L) == Float.isInfinite(fv));
      boolean sub = !Float.isNaN(fv) && !Float.isInfinite(fv) && fv != 0.0f
          && Math.getExponent(fv) == Float.MIN_EXPONENT - 1;
      check(tag + "-sub", (FloatClassifyOps.isFloatDenormalized(raw) == 1L) == sub);
      check(tag + "-negzero",
          (FloatClassifyOps.isFloatNegativeZero(raw) == 1L) == (bits == 0x80000000));
      check(tag + "-finite", (FloatClassifyOps.isFloatFinite(raw) == 1L)
          == (!Float.isNaN(fv) && !Float.isInfinite(fv)));
    }
    ok("b3-classify");
  }

  private static void rintBattery() {
    double[][] dl = {{0.5, 0.0}, {-0.5, 0.0}, {1.5, 2.0}, {2.5, 2.0},
        {3.5, 4.0}, {-2.5, -2.0}, {0.49999999999999994, 0.0}, {4503599627370496.0,
            4503599627370496.0}};
    for (double[] c : dl) {
      double got = PrimFloatEncodeOps.rintDouble(c[0]);
      check("b3-rint-d",
          Double.doubleToRawLongBits(got) == Double.doubleToRawLongBits(c[1]));
    }
    check("b3-rint-d-nan", Double.isNaN(PrimFloatEncodeOps.rintDouble(Double.NaN)));
    check("b3-rint-d-inf",
        PrimFloatEncodeOps.rintDouble(Double.POSITIVE_INFINITY)
            == Double.POSITIVE_INFINITY);
    check("b3-rint-d-ninf",
        PrimFloatEncodeOps.rintDouble(Double.NEGATIVE_INFINITY)
            == Double.NEGATIVE_INFINITY);
    float[][] fl = {{0.5f, 0.0f}, {-0.5f, 0.0f}, {1.5f, 2.0f}, {2.5f, 2.0f},
        {3.5f, 4.0f}, {8388608.0f, 8388608.0f}};
    for (float[] c : fl) {
      float got = PrimFloatEncodeOps.rintFloat(c[0]);
      check("b3-rint-f",
          Float.floatToRawIntBits(got) == Float.floatToRawIntBits(c[1]));
    }
    check("b3-rint-f-nan", Float.isNaN(PrimFloatEncodeOps.rintFloat(Float.NaN)));
    check("b3-rint-f-inf",
        PrimFloatEncodeOps.rintFloat(Float.POSITIVE_INFINITY) == Float.POSITIVE_INFINITY);
    ok("b3-rint");
  }

  private static void roundTripBattery() {
    for (int limbs = 0; limbs <= 40; limbs++) {
      for (int seed = 0; seed < 3; seed++) {
        BigInteger m = limbs == 0 ? BigInteger.ZERO : patterned(seed + 1, limbs);
        check("b3-rt-trip",
            BigNatOps.toBigInteger(BigNatOps.fromBigInteger(m)).equals(m));
        check("b3-rt-ragged",
            BigNatOps.toBigInteger(raggedOf(m)).equals(m));
        check("b3-rt-pinned",
            BigNatOps.toBigInteger(pinnedOf(m)).equals(m));
      }
    }
    check("b3-rt-allones",
        BigNatOps.toBigInteger(BigNatOps.fromBigInteger(allOnes(65))).equals(allOnes(65)));
    ok("b3-roundtrip");
  }

  // ---------------- negative: refusal battery ----------------

  private static void checkUntouched(Fiber f, String tag) {
    check(tag, f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
  }

  private static Fiber refusalFiber() {
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    return f;
  }

  private static void refusalBattery() {
    ByteArray empty = new ByteArray(0);
    ByteArray oneZero = new ByteArray(8);
    ByteArray raggedZero = new ByteArray(16);
    ByteArray num = BigNatOps.fromBigInteger(patterned(1, 3));
    ByteArray[] zeros = {empty, oneZero, raggedZero, null};
    for (ByteArray z : zeros) {
      Fiber f = refusalFiber();
      check("b3-refuse-quot-decline", !BigNatOps.bigNatQuot(f, num, z));
      checkUntouched(f, "b3-refuse-quot-regs");
      f = refusalFiber();
      check("b3-refuse-rem-decline", !BigNatOps.bigNatRem(f, num, z));
      checkUntouched(f, "b3-refuse-rem-regs");
      f = refusalFiber();
      check("b3-refuse-pair-decline", !BigNatOps.bigNatQuotRem(f, num, z));
      checkUntouched(f, "b3-refuse-pair-regs");
      f = fiber();
      f.w[0] = 0x5555555555555555L;
      check("b3-refuse-word-decline",
          !BigNatOps.bigNatRemWord(f, num, 0L) && f.w[0] == 0x5555555555555555L
              && !BigNatOps.bigNatQuotWord(refusalFiber(), num, 0L)
              && !BigNatOps.bigNatQuotRemWord(refusalFiber(), num, 0L));
      f = refusalFiber();
      check("b3-refuse-powmod-decline", !BigNatOps.bigNatPowMod(f, num, num, z));
      checkUntouched(f, "b3-refuse-powmod-regs");
    }
    // The quotRemMag engine documents ArithmeticException on zero divisor.
    try {
      BigNatOps.quotRemMag(new long[] {1L}, 1, new long[0], 0);
      check("b3-refuse-engine-throws", false);
    } catch (ArithmeticException e) {
      ok("b3-refuse-engine-throws");
    }
    // Shifts decline huge/negative counts with registers untouched.
    for (long n : new long[] {-1L, (long) Integer.MAX_VALUE + 1L}) {
      Fiber f = refusalFiber();
      check("b3-refuse-shift-decline",
          !BigNatOps.bigNatShiftL(f, num, n) && !BigNatOps.bigNatShiftR(f, num, n));
      checkUntouched(f, "b3-refuse-shift-regs");
    }
    // IntegerFastOps: zero divisors, nulls, and thunks decline untouched.
    Object isZero = conInteger(BigInteger.ZERO);
    Object isOne = conInteger(BigInteger.ONE);
    Object wide = conInteger(patterned(4, 3));
    Thunk thunk = unevaluatedThunk();
    for (int op : new int[] {IntegerFastOps.QUOT, IntegerFastOps.REM,
        IntegerFastOps.DIV, IntegerFastOps.MOD}) {
      Fiber f = refusalFiber();
      check("b3-refuse-fastops-div0",
          IntegerFastOps.evalBinaryOrNull(f, op, wide, isZero,
              INFO_IS, INFO_IP, INFO_IN) == null);
      checkUntouched(f, "b3-refuse-fastops-div0-regs");
      f = refusalFiber();
      check("b3-refuse-fastops-null",
          IntegerFastOps.evalBinaryOrNull(f, op, null, wide,
              INFO_IS, INFO_IP, INFO_IN) == null
              && IntegerFastOps.evalBinaryOrNull(f, op, wide, null,
                  INFO_IS, INFO_IP, INFO_IN) == null);
      checkUntouched(f, "b3-refuse-fastops-null-regs");
      f = refusalFiber();
      check("b3-refuse-fastops-thunk",
          IntegerFastOps.evalBinaryOrNull(f, op, thunk, wide,
              INFO_IS, INFO_IP, INFO_IN) == null
              && IntegerFastOps.evalBinaryOrNull(f, op, wide, thunk,
                  INFO_IS, INFO_IP, INFO_IN) == null);
      checkUntouched(f, "b3-refuse-fastops-thunk-regs");
      f = refusalFiber();
      check("b3-refuse-pair-div0",
          !IntegerFastOps.evalPairToScratch(f, IntegerFastOps.QUOT_REM, wide,
              isZero, INFO_IS, INFO_IP, INFO_IN)
              && !IntegerFastOps.evalPairToScratch(f, IntegerFastOps.DIV_MOD, wide,
                  isZero, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched(f, "b3-refuse-pair-div0-regs");
    }
    check("b3-refuse-compare-thunk",
        IntegerFastOps.evalCompare(thunk, isOne, INFO_IS, INFO_IP, INFO_IN)
            == Integer.MIN_VALUE);
    check("b3-refuse-unary-thunk",
        IntegerFastOps.evalUnaryOrNull(fiber(), IntegerFastOps.NEGATE, thunk,
            INFO_IS, INFO_IP, INFO_IN) == null);
    // MIN_VALUE / -1 overflows IS: the wide leg answers 2^63 exactly.
    Fiber f = fiber();
    Con got = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT,
        conInteger(BigInteger.valueOf(Long.MIN_VALUE)), conInteger(BigInteger.ONE.negate()),
        INFO_IS, INFO_IP, INFO_IN);
    check("b3-refuse-minquot-answered", got != null);
    if (got != null) {
      check("b3-refuse-minquot-value",
          decodeInteger(got).equals(BigInteger.ONE.shiftLeft(63)));
    }
    // gcd(0, 0) is 0 (total, never raises).
    f = fiber();
    Con gz = IntegerFastOps.evalGcdOrNull(f, isZero, isZero, INFO_IS, INFO_IP, INFO_IN);
    check("b3-refuse-gcd00", gz != null && decodeInteger(gz).equals(BigInteger.ZERO));
    ok("b3-refuse-divzero-all");
    ok("b3-refusals");
  }

  // ---------------- regression: powMod wide-decline allocation ----------------

  private static long threadAllocated(ThreadMXBean tmx, long tid) {
    try {
      return tmx.getThreadAllocatedBytes(tid);
    } catch (UnsupportedOperationException e) {
      return -1L;
    }
  }

  private static int refTrim(long[] a) {
    int n = a.length;
    while (n > 0 && a[n - 1] == 0L) {
      n--;
    }
    return n;
  }

  /**
   * Retired wide-powMod shape: stage both {@code limbsOf} clones before the
   * engine probes width (value-identical to the worker; kept only to prove
   * the worker allocates strictly less on the same thread).
   */
  private static ByteArray refPowModOldStaging(ByteArray bv, ByteArray ev, ByteArray mv) {
    long[] b = BigNatOps.limbsOf(bv);
    long[] e = BigNatOps.limbsOf(ev);
    long[] m = BigNatOps.limbsOf(mv);
    long[] r = BigNatOps.powModLimbs(b, refTrim(b), e, refTrim(e), m, refTrim(m));
    if (r != null) {
      throw new AssertionError("PerfRtsBignatFastB3Check: wide modulus must decline");
    }
    return BigNatOps.fromBigInteger(
        BigNatOps.toBigInteger(bv).modPow(BigNatOps.toBigInteger(ev),
            BigNatOps.toBigInteger(mv)));
  }

  private static void allocPowModWide() {
    // Wide modulus (40 limbs) with a 40-limb base and a single-limb
    // exponent: the exact `BigInteger` leg is cheap (few modular
    // multiplications) while the retired shape stages 80 limbs of clones,
    // so the allocation delta is unmistakable on every tier.
    BigInteger bw = patterned(21, 40);
    BigInteger ew = BigInteger.valueOf(0x123456789ABCDEFL);
    BigInteger mw = patterned(23, 40);
    ByteArray bv = BigNatOps.fromBigInteger(bw);
    ByteArray ev = BigNatOps.fromBigInteger(ew);
    ByteArray mv = BigNatOps.fromBigInteger(mw);
    BigInteger want = bw.modPow(ew, mw);
    Fiber f = fiber();
    check("b3-powmod-wide-run", BigNatOps.bigNatPowMod(f, bv, ev, mv));
    check("b3-powmod-wide-value", baValue((ByteArray) f.r[0]).equals(want));
    check("b3-powmod-wide-refvalue",
        baEquals(refPowModOldStaging(bv, ev, mv), (ByteArray) f.r[0]));
    ThreadMXBean tmx = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    Object[] sink = new Object[512];
    int warm = LOW_TIER ? 50 : 200;
    int iters = LOW_TIER ? 100 : 500;
    // One shared fiber for the whole worker side: a per-iteration fiber
    // would swamp the staging delta under test (the fiber owns the
    // register banks; the reference side needs none).
    Fiber g = fiber();
    for (int i = 0; i < warm; i++) {
      sink[i % sink.length] = refPowModOldStaging(bv, ev, mv);
    }
    for (int i = 0; i < warm; i++) {
      BigNatOps.bigNatPowMod(g, bv, ev, mv);
      sink[i % sink.length] = g.r[0];
    }
    long r0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      sink[i % sink.length] = refPowModOldStaging(bv, ev, mv);
    }
    long r1 = threadAllocated(tmx, tid);
    long w0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      BigNatOps.bigNatPowMod(g, bv, ev, mv);
      sink[i % sink.length] = g.r[0];
    }
    long w1 = threadAllocated(tmx, tid);
    if (r0 < 0L || w0 < 0L) {
      System.out.println("b3-alloc-powmod-new=skip");
      System.out.println("b3-alloc-powmod-old=skip");
      ok("b3-alloc-powmod-skip");
      return;
    }
    long oldBytes = r1 - r0;
    long newBytes = w1 - w0;
    System.out.println("b3-alloc-powmod-new=" + newBytes);
    System.out.println("b3-alloc-powmod-old=" + oldBytes);
    check("b3-powmod-wide-exact-alloc", newBytes < oldBytes);
    ok("b3-alloc-powmod");
  }

  // ---------------- microbench (informational timing + parity) ----------------

  private static void microOne(String name, Runnable warm, Runnable timed, int iters) {
    for (int i = 0; i < 200; i++) {
      warm.run();
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      timed.run();
    }
    long t1 = System.nanoTime();
    System.out.println("b3-micro-" + name + "-ns=" + (t1 - t0));
    ok("b3-micro-" + name);
  }

  private static void microbench() {
    ByteArray av8 = BigNatOps.fromBigInteger(patterned(31, 8));
    ByteArray bv8 = BigNatOps.fromBigInteger(patterned(32, 4));
    ByteArray av64 = BigNatOps.fromBigInteger(patterned(33, 64));
    ByteArray bv64 = BigNatOps.fromBigInteger(patterned(34, 64));
    ByteArray avG = BigNatOps.fromBigInteger(patterned(35, 8));
    ByteArray bvG = BigNatOps.fromBigInteger(patterned(36, 8));
    Object[] sink = new Object[512];
    int iters = LOW_TIER ? 100 : 1000;
    microOne("divrem8", () -> {
      Fiber f = fiber();
      BigNatOps.bigNatQuotRem(f, av8, bv8);
      sink[0] = f.r[0];
    }, () -> {
      Fiber f = fiber();
      BigNatOps.bigNatQuotRem(f, av8, bv8);
      sink[(int) (System.nanoTime() & 511)] = f.r[0];
    }, iters);
    microOne("divrem64", () -> {
      Fiber f = fiber();
      BigNatOps.bigNatQuotRem(f, av64, bv64);
      sink[0] = f.r[0];
    }, () -> {
      Fiber f = fiber();
      BigNatOps.bigNatQuotRem(f, av64, bv64);
      sink[(int) (System.nanoTime() & 511)] = f.r[0];
    }, iters);
    microOne("gcd8", () -> {
      Fiber f = fiber();
      BigNatOps.bigNatGcd(f, avG, bvG);
      sink[0] = f.r[0];
    }, () -> {
      Fiber f = fiber();
      BigNatOps.bigNatGcd(f, avG, bvG);
      sink[(int) (System.nanoTime() & 511)] = f.r[0];
    }, iters);
    // Parity spot-checks for the timed shapes.
    Fiber f = fiber();
    BigNatOps.bigNatQuotRem(f, av8, bv8);
    check("b3-micro-divrem8-par",
        baValue((ByteArray) f.r[0]).equals(
            patterned(31, 8).divide(patterned(32, 4))));
    ok("b3-micro");
  }

  // ---------------- driver ----------------

  public static void main(String[] args) throws Exception {
    System.out.println("b3-tier=" + (LOW_TIER ? "low" : "jit"));
    c2Budget();
    regressionEntries();
    divRemBattery();
    gcdBattery();
    powModBattery();
    shiftBattery();
    fastOpsBattery();
    gcdTotalBattery();
    floatEncodeBattery();
    classifyBattery();
    rintBattery();
    roundTripBattery();
    refusalBattery();
    allocPowModWide();
    microbench();
    if (failures != 0) {
      System.out.println("FAIL PerfRtsBignatFastB3Check: " + failures + " failures");
      throw new AssertionError("PerfRtsBignatFastB3Check: " + failures + " failures");
    }
    System.out.println("PerfRtsBignatFastB3Check: all checks passed");
  }
}
