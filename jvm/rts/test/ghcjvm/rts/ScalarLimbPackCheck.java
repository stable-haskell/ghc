// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * Triad for eff-gated over-width limb reads in the {@code <=4}-limb
 * add/sub/mul kernels ({@code addSameSign4} / {@code subMag4} /
 * {@code mulMagFast} {@code <=2}-by-{@code <=2} leg) and the
 * {@code limbOf} view-length shortcut: limbs at or past an operand's
 * probe-measured effective length answer virtual zero without a
 * speculative backing derivation. Every result is checked against a
 * {@link BigInteger} oracle for value, canonical {@code IS}/{@code IP}/
 * {@code IN} shape, exact backing length, single-constructor charging,
 * and input immutability.
 *
 * <p>Regression shape: an operand whose backing array is longer than
 * its logical length carries a sentinel word past the length; pre-fix
 * the kernels read it as a limb (value failure), post-fix the eff gate
 * answers zero. The {@code -1} scalar-word leg is the legitimate
 * magnitude-reuse contract ({@code negateValid} shares the backing in
 * a fresh opposite-tag Con) and is pinned as identity, NOT no-alias;
 * the neighbouring carry cases pin fresh ownership where reuse is
 * not legitimate.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.ScalarLimbPackCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class ScalarLimbPackCheck {
  private ScalarLimbPackCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("ScalarLimbPackCheck: " + name);
    }
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    Info info = Info.constructor(name, tag, reps, sems);
    int ptrs = 0;
    for (String s : sems) {
      if (s.equals("lifted") || s.equals("unlifted") || s.equals("boxed")) {
        ptrs++;
      }
    }
    int sizeWords = HeapClosureOps.constructorSizeWords(info);
    int nonptrWords = sizeWords - HeapClosureOps.HEADER_WORDS - ptrs;
    info.attachHeapInfo(new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(),
        Info.constrNativeType(ptrs, nonptrWords), tag - 1, ptrs, nonptrWords,
        HeapClosureOps.fieldOffsets(info)));
    return info;
  }

  private static long bytes(Info info) {
    return 8L * HeapClosureOps.constructorSizeWords(info);
  }

  private static final BigInteger IS_MAX = BigInteger.valueOf(Long.MAX_VALUE);
  private static final BigInteger IS_MIN = BigInteger.valueOf(Long.MIN_VALUE);

  private static Object carrier(int sign, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(Arrays.copyOf(limbs, limbs.length), limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  private static Object pinnedCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3, true);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /** Logical limbs plus one past-length sentinel word in the backing. */
  private static Object sentinelCarrier(int sign, long sentinel, long... limbs) {
    long[] words = Arrays.copyOf(limbs, limbs.length + 1);
    words[limbs.length] = sentinel;
    ByteArray ba = ByteArray.wrapWords(words, limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  private static BigInteger magOf(long... limbs) {
    BigInteger mag = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      mag = mag.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(limbs[i])));
    }
    return mag;
  }

  private static BigInteger signedMag(int sign, long... limbs) {
    BigInteger mag = magOf(limbs);
    return sign < 0 ? mag.negate() : mag;
  }

  private static int effOf(BigInteger want) {
    return want.signum() == 0 ? 0 : (want.abs().bitLength() + 63) / 64;
  }

  private static int effOfLimbs(long... limbs) {
    return effOf(magOf(limbs));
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
    throw new AssertionError("ScalarLimbPackCheck: undecodable con");
  }

  private static void checkResult(String tag, Object got, BigInteger want, Fiber f,
      long before) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(tag + "-con", c != null);
    long debit = before - f.allocCounter.get();
    if (want.compareTo(IS_MIN) >= 0 && want.compareTo(IS_MAX) <= 0) {
      check(tag + "-canon-is", c instanceof Con.W1 && c.info.tag == 1);
      check(tag + "-debit-is", debit == bytes(INFO_IS));
    } else if (want.signum() > 0) {
      check(tag + "-canon-ip", c instanceof Con.R1 && c.info.tag == 2);
      check(tag + "-debit-ip", debit == bytes(INFO_IP));
      checkExactBacking(tag, c, want);
    } else {
      check(tag + "-canon-in", c instanceof Con.R1 && c.info.tag == 3);
      check(tag + "-debit-in", debit == bytes(INFO_IN));
      checkExactBacking(tag, c, want);
    }
    check(tag + "-val", decodeInteger(got).equals(want));
  }

  private static void checkExactBacking(String tag, Con c, BigInteger want) {
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    int eff = effOf(want);
    check(tag + "-exact-len", ba.length() == (eff << 3));
    long[] canon = ba.canonicalBigNatWordsOrNull();
    if (canon != null) {
      check(tag + "-canon-len", canon.length == eff);
    }
  }

  private static long[] snapshot(Object carrierObj) {
    Con c = BigNatOps.unwrapEvaluatedCon(carrierObj);
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    long[] w = ba.wordsIfUnpinned();
    if (w != null) {
      return Arrays.copyOf(w, w.length);
    }
    long[] out = new long[ba.length() >>> 3];
    for (int i = 0; i < out.length; i++) {
      out[i] = ba.readInt64(i << 3);
    }
    return out;
  }

  private static ByteArray backingOf(Object carrierObj) {
    return (ByteArray) ((Con.R1) BigNatOps.unwrapEvaluatedCon(carrierObj)).r0;
  }

  private static void checkNoAlias(String tag, Object got, Object... inputs) {
    Con rc = BigNatOps.unwrapEvaluatedCon(got);
    if (!(rc instanceof Con.R1)) {
      return;
    }
    long[] canon = backingOf(got).canonicalBigNatWordsOrNull();
    if (canon == null) {
      return;
    }
    for (Object in : inputs) {
      check(tag + "-no-alias", canon != backingOf(in).wordsIfUnpinned()
          && backingOf(got) != backingOf(in));
    }
  }

  private static void addCase(String tag, Object a, Object b, BigInteger want) {
    long[] aBefore = snapshot(a);
    long[] bBefore = snapshot(b);
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check(tag + "-add-runs", BigNatOps.integerAdd(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    checkResult(tag, f.r[0], want, f, before);
    check(tag + "-a-untouched", Arrays.equals(aBefore, snapshot(a)));
    check(tag + "-b-untouched", Arrays.equals(bBefore, snapshot(b)));
    checkNoAlias(tag, f.r[0], a, b);
  }

  private static void addCase(String tag, int aSign, long[] aLimbs, int bSign, long[] bLimbs) {
    addCase(tag, carrier(aSign, aLimbs), carrier(bSign, bLimbs),
        signedMag(aSign, aLimbs).add(signedMag(bSign, bLimbs)));
  }

  private static void mulCase(String tag, Object a, Object b, BigInteger want) {
    long[] aBefore = snapshot(a);
    long[] bBefore = snapshot(b);
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check(tag + "-mul-runs", BigNatOps.integerMul(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    checkResult(tag, f.r[0], want, f, before);
    check(tag + "-a-untouched", Arrays.equals(aBefore, snapshot(a)));
    check(tag + "-b-untouched", Arrays.equals(bBefore, snapshot(b)));
    checkNoAlias(tag, f.r[0], a, b);
  }

  private static void mulCase(String tag, int aSign, long[] aLimbs, int bSign, long[] bLimbs) {
    mulCase(tag, carrier(aSign, aLimbs), carrier(bSign, bLimbs),
        signedMag(aSign, aLimbs).multiply(signedMag(bSign, bLimbs)));
  }

  private static void scalarWordCase(String tag, long scalar, int bSign, long[] bLimbs) {
    Object b = carrier(bSign, bLimbs);
    long[] bBefore = snapshot(b);
    Con bc = BigNatOps.unwrapEvaluatedCon(b);
    BigInteger want = BigInteger.valueOf(scalar).multiply(signedMag(bSign, bLimbs));
    Fiber f = fiber();
    long before = f.allocCounter.get();
    Con got = BigNatOps.integerMulScalarWord(f, scalar, bc, bSign, effOfLimbs(bLimbs),
        INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-ran", got != null);
    checkResult(tag, got, want, f, before);
    check(tag + "-b-untouched", Arrays.equals(bBefore, snapshot(b)));
    checkNoAlias(tag, got, b);
  }

  private static final long SENTINEL = 0x5EED5EED5EED5EEDL;

  /** Regression: past-length sentinel words must never read as limbs. */
  private static void regressionOverWidth() {
    // Same-sign add: eff-2 operand reads limbs 2..3 speculatively;
    // pre-fix limb 2 was the sentinel backing word.
    Object a = sentinelCarrier(1, SENTINEL, 5L, 1L);
    addCase("reg-add-sentinel", a, carrier(1, 7L, 1L),
        signedMag(1, 5L, 1L).add(signedMag(1, 7L, 1L)));
    // Opposite-sign add (subMag4): sentinel minuend, eff-1 subtrahend.
    addCase("reg-sub-sentinel", sentinelCarrier(1, SENTINEL, 0L, 1L), carrier(-1, 1L),
        signedMag(1, 0L, 1L).add(signedMag(-1, 1L)));
    // <=2x<=2 multiply: eff-1 operand's limb 1 must be virtual zero.
    mulCase("reg-mul-sentinel", sentinelCarrier(1, SENTINEL, -1L), carrier(1, -1L, -1L),
        signedMag(1, -1L).multiply(signedMag(1, -1L, -1L)));
    ok("limb-eff-regression");
  }

  /** Identity: -1 legitimately reuses the magnitude backing; +1 aliases. */
  private static void negateIdentity() {
    Object b = carrier(1, -1L, -1L, -1L);
    Con bc = BigNatOps.unwrapEvaluatedCon(b);
    ByteArray inBa = backingOf(b);
    {
      Fiber f = fiber();
      long before = f.allocCounter.get();
      Con got = BigNatOps.integerMulScalarWord(f, -1L, bc, 1, 3,
          INFO_IS, INFO_IP, INFO_IN);
      check("id-neg-ran", got != null);
      checkResult("id-neg", got, signedMag(1, -1L, -1L, -1L).negate(), f, before);
      check("id-neg-fresh-con", got != bc && got instanceof Con.R1 r && r.r0 == inBa);
      check("id-neg-same-backing", backingOf(got) == inBa);
    }
    {
      Fiber f = fiber();
      long before = f.allocCounter.get();
      Con got = BigNatOps.integerMulScalarWord(f, 1L, bc, 1, 3,
          INFO_IS, INFO_IP, INFO_IN);
      check("id-plus-alias", got == bc);
      check("id-plus-nodebit", f.allocCounter.get() == before);
    }
    ok("limb-eff-negate-identity");
  }

  /** Positive: carry-producing shapes require fresh result ownership. */
  private static void carryFreshOwnership() {
    // 3 * (2^192 - 1): eff-4 carry product, fresh backing (no reuse leg).
    scalarWordCase("pos-sw-3-carry-fresh", 3L, 1, new long[] {-1L, -1L, -1L});
    scalarWordCase("pos-sw-2-carry", 0xFFFFFFFFL, 1, new long[] {-1L, -1L});
    scalarWordCase("pos-sw-1-carry", -2L, -1, new long[] {-1L});
    // Carry-out add to eff 5 from two eff-4 maxima: fresh backing.
    addCase("pos-add-eff5-carry", 1, new long[] {-1L, -1L, -1L, -1L}, 1,
        new long[] {-1L, -1L, -1L, -1L});
    ok("limb-eff-carry-fresh");
  }

  /** Positive grid: eff buckets 1..4 across add/sub/mul, pinned fallbacks. */
  private static void positiveGrid() {
    long[][] shapes = {
        {7L, 1L}, {-1L, -1L}, {3L, 5L}, {0L, 1L},
        {-1L, -1L, -1L}, {5L, 0L, 1L}, {0L, 0L, 0L, 3L}, {5L, 9L, 13L, 17L},
        {-1L, -1L, -1L, -1L},
    };
    int k = 0;
    for (long[] sa : shapes) {
      for (long[] sb : shapes) {
        addCase("pos-add-" + k, 1, sa, 1, sb);
        addCase("pos-addsub-" + k, 1, sa, -1, sb);
        mulCase("pos-mul-" + k, 1, sa, -1, sb);
        k++;
      }
    }
    ok("limb-eff-positive-grid");
    // Pinned operands (no live view) ride the exact fallback below eff.
    long[] pa = {5L, 1L};
    long[] pb = {9L, 3L, 1L};
    addCase("pos-add-pinned", pinnedCarrier(1, pa), carrier(1, pb),
        signedMag(1, pa).add(signedMag(1, pb)));
    addCase("pos-sub-pinned", carrier(1, pb), pinnedCarrier(-1, pa),
        signedMag(1, pb).add(signedMag(-1, pa)));
    mulCase("pos-mul-pinned", pinnedCarrier(1, pa), carrier(-1, pb),
        signedMag(1, pa).multiply(signedMag(-1, pb)));
    // Scalar-word legs at bEff 1..4 (general carry loop), no-carry shapes.
    scalarWordCase("pos-sw-1-nocarry", 5L, 1, new long[] {7L});
    scalarWordCase("pos-sw-2-nocarry", 3L, -1, new long[] {0x100000000L, 1L});
    scalarWordCase("pos-sw-3-nocarry", 2L, -1, new long[] {5L, 9L, 1L});
    scalarWordCase("pos-sw-3-min", Long.MIN_VALUE, 1, new long[] {3L, 0L, 1L});
    scalarWordCase("pos-sw-4", 3L, -1, new long[] {-1L, -1L, -1L, -1L});
    ok("limb-eff-positive-fallbacks");
  }

  private static final Object SENTINEL_R = new Object();

  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "limb-eff-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("ScalarLimbPackCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("ScalarLimbPackCheck: thunk info read");
    }
  }

  /** Negative: refusal leaves registers/charging untouched; zero legs. */
  private static void negativeAndBoundaries() {
    Object thunk = new Thunk(new NeverRun().entry());
    Object wide3 = carrier(1, 5L, 0L, 1L);
    Object wide4 = carrier(-1, -1L, -1L, -1L, -1L);
    for (int leg = 0; leg < 4; leg++) {
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      boolean ran = switch (leg) {
        case 0 -> BigNatOps.integerMul(f, thunk, wide3, INFO_IS, INFO_IP, INFO_IN);
        case 1 -> BigNatOps.integerMul(f, wide3, thunk, INFO_IS, INFO_IP, INFO_IN);
        case 2 -> BigNatOps.integerAdd(f, wide4, thunk, INFO_IS, INFO_IP, INFO_IN);
        default -> BigNatOps.integerAdd(f, thunk, wide4, INFO_IS, INFO_IP, INFO_IN);
      };
      check("neg-thunk-refused-" + leg, !ran);
      check("neg-thunk-r0-" + leg, f.r[0] == SENTINEL_R);
      check("neg-thunk-nodebit-" + leg, f.allocCounter.get() == 0L);
    }
    {
      Fiber f = fiber();
      long before = f.allocCounter.get();
      Con got = BigNatOps.integerMulScalarWord(f, 0L,
          BigNatOps.unwrapEvaluatedCon(wide3), 1, 3, INFO_IS, INFO_IP, INFO_IN);
      checkResult("neg-sw-zero", got, BigInteger.ZERO, f, before);
    }
    ok("limb-eff-negative");
  }

  public static void main(String[] args) {
    regressionOverWidth();
    negateIdentity();
    carryFreshOwnership();
    positiveGrid();
    negativeAndBoundaries();
    ok("scalar-limb-pack");
  }
}
