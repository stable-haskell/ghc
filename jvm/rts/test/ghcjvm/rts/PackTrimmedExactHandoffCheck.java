// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * Behavioral triad for the {@code packTrimmed} exact-handoff pack path under
 * {@code addSameSign4} and {@code tryMulLimbsCon}'s {@code <= 2}-by-{@code <= 2}
 * leg: every result is differentially checked against a {@link BigInteger}
 * oracle for value, canonical {@code IS}/{@code IP}/{@code IN} shape
 * (including the {@code -2^63} and high-bit single-limb boundaries), exact
 * canonical backing length for wide results, single-constructor charging,
 * and input immutability/no aliasing. The regression shapes are the trimmed
 * products whose pre-fix staging paid a second trimmed copy in
 * {@code packTrimmed}; refusal shapes pin the untouched-register fallback.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.PackTrimmedExactHandoffCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class PackTrimmedExactHandoffCheck {
  private PackTrimmedExactHandoffCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("PackTrimmedExactHandoffCheck: " + name);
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

  /** Wide IP/IN carrier over trimmed little-endian limbs (forces the limb leg). */
  private static Object carrier(int sign, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(Arrays.copyOf(limbs, limbs.length), limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  private static Object isCon(long v) {
    return new Con.W1(INFO_IS, v);
  }

  /** Raw possibly-untrimmed carrier, for non-canonical valid inputs. */
  private static Object rawCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  private static int effOf(BigInteger want) {
    return want.signum() == 0 ? 0 : (want.abs().bitLength() + 63) / 64;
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
    throw new AssertionError("PackTrimmedExactHandoffCheck: undecodable con");
  }

  /** Value, canonical shape, exact backing, and single-constructor charge. */
  private static void checkResult(String tag, Object got, BigInteger want, Fiber f, long before) {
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
    // The canonical zero-volatile view is switchpoint-gated; when it is live
    // it must prove the exact-length shape, otherwise the byte length above
    // (and the decoded value) carry the assertion.
    long[] canon = ba.canonicalBigNatWordsOrNull();
    if (canon != null) {
      check(tag + "-canon-len", canon.length == eff);
      check(tag + "-view-identity", ba.wordsIfUnpinned() == canon);
    }
  }

  private static final Object SENTINEL_R = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "pack-trimmed-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PackTrimmedExactHandoffCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PackTrimmedExactHandoffCheck: thunk info read");
    }
  }

  private static long[] snapshot(Object carrierObj) {
    Con c = BigNatOps.unwrapEvaluatedCon(carrierObj);
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    long[] w = ba.wordsIfUnpinned();
    return w == null ? null : Arrays.copyOf(w, w.length);
  }

  private static BigInteger magOf(long... limbs) {
    BigInteger mag = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      mag = mag.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(limbs[i])));
    }
    return mag;
  }

  private static void mulCase(String tag, int aSign, long[] aLimbs, int bSign, long[] bLimbs,
      int[] buckets) {
    Object a = carrier(aSign, aLimbs);
    Object b = carrier(bSign, bLimbs);
    long[] aBefore = snapshot(a);
    long[] bBefore = snapshot(b);
    BigInteger want = magOf(aLimbs).multiply(magOf(bLimbs));
    if (aSign * bSign < 0) {
      want = want.negate();
    }
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check(tag + "-mul-runs",
        BigNatOps.integerMul(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    checkResult(tag, f.r[0], want, f, before);
    check(tag + "-a-untouched", Arrays.equals(aBefore, snapshot(a)));
    check(tag + "-b-untouched", Arrays.equals(bBefore, snapshot(b)));
    Con rc = BigNatOps.unwrapEvaluatedCon(f.r[0]);
    if (rc instanceof Con.R1) {
      long[] canon = ((ByteArray) ((Con.R1) rc).r0).canonicalBigNatWordsOrNull();
      long[] aWords = ((ByteArray) ((Con.R1) BigNatOps.unwrapEvaluatedCon(a)).r0)
          .wordsIfUnpinned();
      long[] bWords = ((ByteArray) ((Con.R1) BigNatOps.unwrapEvaluatedCon(b)).r0)
          .wordsIfUnpinned();
      check(tag + "-no-input-alias", canon != aWords && canon != bWords);
    }
    int eff = effOf(want);
    if (eff >= 1 && eff <= 4) {
      buckets[eff]++;
    }
  }

  private static void addCase(String tag, int aSign, long[] aLimbs, int bSign, long[] bLimbs,
      int[] buckets) {
    Object a = carrier(aSign, aLimbs);
    Object b = carrier(bSign, bLimbs);
    long[] aBefore = snapshot(a);
    long[] bBefore = snapshot(b);
    BigInteger av = aSign > 0 ? magOf(aLimbs) : magOf(aLimbs).negate();
    BigInteger bv = bSign > 0 ? magOf(bLimbs) : magOf(bLimbs).negate();
    BigInteger want = av.add(bv);
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check(tag + "-add-runs",
        BigNatOps.integerAdd(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    checkResult(tag, f.r[0], want, f, before);
    check(tag + "-a-untouched", Arrays.equals(aBefore, snapshot(a)));
    check(tag + "-b-untouched", Arrays.equals(bBefore, snapshot(b)));
    int eff = effOf(want);
    if (eff >= 1 && eff <= 5) {
      buckets[eff]++;
    }
  }

  /** Trimmed 2x2 products (eff 1..4): the shapes that paid the staging copy. */
  private static void regressionTrimmedProducts() {
    int[] buckets = new int[6];
    // eff1 IS: small x small through wide carriers.
    mulCase("reg-eff1-is", 1, new long[] {3L}, 1, new long[] {5L}, buckets);
    // eff1 IP: high-bit single limb (2^32-1)*(2^31+2^30) stays one limb >= 2^63.
    mulCase("reg-eff1-ip", 1, new long[] {0xFFFFFFFFL}, 1,
        new long[] {0xC0000000L}, buckets);
    // eff1 IN: negative high-bit single limb.
    mulCase("reg-eff1-in", -1, new long[] {0xFFFFFFFFL}, 1,
        new long[] {0xC0000000L}, buckets);
    // eff2 IP/IN: (2^64-1)^2 (1x1 leg, q1 only).
    mulCase("reg-eff2-ip", 1, new long[] {-1L}, 1, new long[] {-1L}, buckets);
    mulCase("reg-eff2-in", 1, new long[] {-1L}, -1, new long[] {-1L}, buckets);
    // eff3: (2^64+7)^2 = 2^128 + 14*2^64 + 49.
    mulCase("reg-eff3", 1, new long[] {7L, 1L}, 1, new long[] {7L, 1L}, buckets);
    // eff2 via 2x1: (2^64+7)*(2^32-1) has bitLength 96.
    mulCase("reg-eff2-2x1", -1, new long[] {7L, 1L}, 1, new long[] {0xFFFFFFFFL}, buckets);
    // eff4: (2^128-1)^2.
    mulCase("reg-eff4", 1, new long[] {-1L, -1L}, 1, new long[] {-1L, -1L}, buckets);
    for (int eff = 1; eff <= 4; eff++) {
      check("reg-mul-eff" + eff + "-covered", buckets[eff] > 0);
    }
    ok("pack-trimmed-regression");
  }

  /** General grid: 1..2-limb mul cross product and same-sign adds (eff 2..5). */
  private static void positiveGrid() {
    long[][] shapes = {
        {3L}, {5L}, {0xFFFFFFFFL}, {-1L}, {Long.MIN_VALUE}, {0xC0000000L},
        {7L, 1L}, {0L, 1L}, {-1L, -1L}, {3L, 5L}, {0x123456789ABCDEFL, 0x0FEDCBA987654321L},
    };
    int[] mulBuckets = new int[6];
    int k = 0;
    for (long[] sa : shapes) {
      for (long[] sb : shapes) {
        for (int s = 0; s < 4; s++) {
          int aSign = (s & 1) == 0 ? 1 : -1;
          int bSign = (s & 2) == 0 ? 1 : -1;
          mulCase("pos-mul-" + k, aSign, sa, bSign, sb, mulBuckets);
          k++;
        }
      }
    }
    for (int eff = 1; eff <= 4; eff++) {
      check("pos-mul-eff" + eff + "-covered", mulBuckets[eff] > 0);
    }
    ok("pack-trimmed-positive-mul");
    // Same-sign adds over <=4-limb shapes ride addSameSign4; eff5 needs the
    // carry-out of a 4-limb max sum. Opposite-sign adds cover subMag4.
    long[][] addShapes = {
        {7L, 1L}, {-1L, -1L}, {3L, 5L}, {0L, 1L},
        {-1L, -1L, -1L, -1L}, {1L, 0L, 0L, 0L}, {0L, 0L, 0L, 3L}, {5L, 9L, 13L, 17L},
    };
    int[] addBuckets = new int[6];
    k = 0;
    for (long[] sa : addShapes) {
      for (long[] sb : addShapes) {
        addCase("pos-add-same-" + k, 1, sa, 1, sb, addBuckets);
        addCase("pos-add-neg-" + k, -1, sa, -1, sb, addBuckets);
        addCase("pos-add-opp-" + k, 1, sa, -1, sb, addBuckets);
        k++;
      }
    }
    for (int eff = 2; eff <= 5; eff++) {
      check("pos-add-eff" + eff + "-covered", addBuckets[eff] > 0);
    }
    ok("pack-trimmed-positive-add");
  }

  /** Boundaries, zero, non-canonical inputs, and untouched-register refusal. */
  private static void negativeAndBoundaries() {
    int[] buckets = new int[6];
    // -2^63 exactly: IS(Long.MIN_VALUE), never an IN single limb.
    {
      Fiber f = fiber();
      long before = f.allocCounter.get();
      check("neg-min63-runs", BigNatOps.integerAdd(f,
          isCon(Long.MIN_VALUE + 1), isCon(-1L), INFO_IS, INFO_IP, INFO_IN));
      checkResult("neg-min63", f.r[0], IS_MIN, f, before);
    }
    // +2^63 exactly: IP single limb with the high bit set, exact length 1.
    mulCase("neg-pos2^63", 1, new long[] {0xFFFFFFFFL}, 1,
        new long[] {0x80000001L}, buckets);
    // Zero magnitude through the wide leg answers charged IS(0).
    mulCaseZero();
    // Non-canonical padded carriers canonicalize and trim in the result.
    {
      Object a = rawCarrier(1, 5L, 0L, 0L);
      Object b = carrier(1, 7L, 1L);
      BigInteger want = BigInteger.valueOf(5).multiply(magOf(7L, 1L));
      Fiber f = fiber();
      long before = f.allocCounter.get();
      check("neg-padded-runs", BigNatOps.integerMul(f, a, b, INFO_IS, INFO_IP, INFO_IN));
      checkResult("neg-padded", f.r[0], want, f, before);
    }
    // Unevaluated operands refuse with registers and charging untouched.
    Object thunk = new Thunk(new NeverRun().entry());
    Object wide = carrier(1, 7L, 1L);
    for (int leg = 0; leg < 2; leg++) {
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      boolean ran = leg == 0
          ? BigNatOps.integerMul(f, thunk, wide, INFO_IS, INFO_IP, INFO_IN)
          : BigNatOps.integerAdd(f, wide, thunk, INFO_IS, INFO_IP, INFO_IN);
      check("neg-thunk-refused-" + leg, !ran);
      check("neg-thunk-r0-" + leg, f.r[0] == SENTINEL_R);
      check("neg-thunk-nodebit-" + leg, f.allocCounter.get() == 0L);
    }
    ok("pack-trimmed-negative");
  }

  private static void mulCaseZero() {
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check("neg-zero-runs", BigNatOps.integerMul(f, carrier(1, 7L, 1L), isCon(0L),
        INFO_IS, INFO_IP, INFO_IN));
    checkResult("neg-zero", f.r[0], BigInteger.ZERO, f, before);
    f = fiber();
    before = f.allocCounter.get();
    check("neg-zero-left-runs", BigNatOps.integerMul(f, isCon(0L), carrier(-1, 7L, 1L),
        INFO_IS, INFO_IP, INFO_IN));
    checkResult("neg-zero-left", f.r[0], BigInteger.ZERO, f, before);
  }

  public static void main(String[] args) {
    regressionTrimmedProducts();
    positiveGrid();
    negativeAndBoundaries();
    ok("pack-trimmed-exact-handoff");
  }
}
