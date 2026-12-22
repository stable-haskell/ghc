// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * Behavioral triad for {@link BigNatOps#evalPositiveWideMulAddOrNull}
 * ({@code (a * b) + c} over canonical positive {@code IP} factors of at
 * most two limbs and a non-negative canonical {@code IS}/{@code IP}
 * addend of at most four limbs): every hit is differentially checked
 * against a {@link BigInteger} oracle for value, canonical {@code IP}
 * shape, exact backing length, input immutability/no aliasing, and the
 * exact unfused {@code MUL}-then-{@code ADD} sequential charge; every
 * doubt (null, thunk, wrong carrier or tag object, negative or
 * {@code IN}, non-canonical or over-wide backing) must decline with
 * {@code null} and no register or allocation-counter effect.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.FusedPositiveWideMulAddCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class FusedPositiveWideMulAddCheck {
  private FusedPositiveWideMulAddCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("FusedPositiveWideMulAddCheck: " + name);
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
  private static final Info INFO_IP_OTHER =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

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

  /** Wide IP/IN carrier over trimmed little-endian limbs. */
  private static Object carrier(int sign, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(Arrays.copyOf(limbs, limbs.length), limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  private static Object carrierWith(Info info, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(Arrays.copyOf(limbs, limbs.length), limbs.length << 3);
    return new Con.R1(info, ba);
  }

  private static Object isCon(long v) {
    return new Con.W1(INFO_IS, v);
  }

  /** Raw possibly-untrimmed carrier, for non-canonical-input pins. */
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
    throw new AssertionError("FusedPositiveWideMulAddCheck: undecodable con");
  }

  private static BigInteger magOf(long... limbs) {
    BigInteger mag = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      mag = mag.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(limbs[i])));
    }
    return mag;
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "fused-mul-add-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("FusedPositiveWideMulAddCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("FusedPositiveWideMulAddCheck: thunk info read");
    }
  }

  private static final Object SENTINEL_R = new Object();

  private static long[] snapshot(Object carrierObj) {
    Con c = BigNatOps.unwrapEvaluatedCon(carrierObj);
    if (!(c instanceof Con.R1 r) || !(r.r0 instanceof ByteArray ba)) {
      return null;
    }
    long[] w = ba.wordsIfUnpinned();
    return w == null ? null : Arrays.copyOf(w, w.length);
  }

  /** Exact logical debit of the unfused integerMul-then-integerAdd sequence. */
  private static long sequentialDebit(Object a, Object b, Object c) {
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check("seq-mul-runs", BigNatOps.integerMul(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    long debit = before - f.allocCounter.get();
    Object product = f.r[0];
    before = f.allocCounter.get();
    check("seq-add-runs", BigNatOps.integerAdd(f, product, c, INFO_IS, INFO_IP, INFO_IN));
    return debit + (before - f.allocCounter.get());
  }

  private static void hitCase(String tag, Object a, Object b, Object c, int[] buckets) {
    long[] aBefore = snapshot(a);
    long[] bBefore = snapshot(b);
    long[] cBefore = snapshot(c);
    BigInteger want = decodeInteger(a).multiply(decodeInteger(b)).add(decodeInteger(c));
    long sequential = sequentialDebit(a, b, c);
    Fiber f = fiber();
    long before = f.allocCounter.get();
    Con got = BigNatOps.evalPositiveWideMulAddOrNull(f, a, b, c, INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-hit", got != null);
    check(tag + "-debit-matches-sequential", before - f.allocCounter.get() == sequential);
    check(tag + "-canon-ip", got instanceof Con.R1 && got.info.tag == 2);
    check(tag + "-val", decodeInteger(got).equals(want));
    ByteArray ba = (ByteArray) ((Con.R1) got).r0;
    int eff = effOf(want);
    check(tag + "-exact-len", ba.length() == (eff << 3));
    long[] resultWords = ba.wordsIfUnpinned();
    long[] aWords = ((ByteArray) ((Con.R1) BigNatOps.unwrapEvaluatedCon(a)).r0)
        .wordsIfUnpinned();
    long[] bWords = ((ByteArray) ((Con.R1) BigNatOps.unwrapEvaluatedCon(b)).r0)
        .wordsIfUnpinned();
    if (resultWords != null) {
      check(tag + "-no-factor-alias", resultWords != aWords && resultWords != bWords);
    }
    check(tag + "-a-untouched", Arrays.equals(aBefore, snapshot(a)));
    check(tag + "-b-untouched", Arrays.equals(bBefore, snapshot(b)));
    check(tag + "-c-untouched", Arrays.equals(cBefore, snapshot(c)));
    if (eff >= 1 && eff <= 5) {
      buckets[eff]++;
    }
  }

  private static Object ipFactor(String tag, long[] limbs) {
    check(tag + "-factor-ip", limbs.length >= 1 && limbs.length <= 2);
    return carrier(1, limbs);
  }

  /** Cross-carry beyond four limbs and trimmed-product shapes. */
  private static void regressionCrossCarry() {
    int[] buckets = new int[6];
    // (2^128-1)^2 + (2^256-1): carry out of limb 3 into a fifth limb.
    hitCase("reg-carry5-max",
        carrier(1, -1L, -1L), carrier(1, -1L, -1L), carrier(1, -1L, -1L, -1L, -1L), buckets);
    // (2^128-1)^2 + 3*2^192: product top limb is 2^64-2, plus 3 carries out.
    hitCase("reg-carry5-top",
        carrier(1, -1L, -1L), carrier(1, -1L, -1L), carrier(1, 0L, 0L, 0L, 3L), buckets);
    // Trimmed 1x1 product (2^63)^2 = 2^126, eff 2, plus zero addend: the
    // wide-plus-zero alias leg charges only the multiply.
    hitCase("reg-eff2-zero-addend",
        carrier(1, Long.MIN_VALUE), carrier(1, Long.MIN_VALUE), isCon(0L), buckets);
    check("reg-eff5-covered", buckets[5] > 0);
    check("reg-eff2-covered", buckets[2] > 0);
    ok("fused-mul-add-regression");
  }

  /** General grid: canonical IP factors cross non-negative addends. */
  private static void positiveGrid() {
    long[][] factors = {
        {Long.MIN_VALUE}, {-1L}, {0L, 1L}, {7L, 1L}, {-1L, -1L}, {3L, 5L},
        {0x123456789ABCDEFL, 0x0FEDCBA987654321L},
    };
    Object[] addends = {
        isCon(0L), isCon(5L), isCon(Long.MAX_VALUE),
        carrier(1, Long.MIN_VALUE), carrier(1, -1L, -1L),
        carrier(1, -1L, -1L, -1L, -1L), carrier(1, 0L, 0L, 0L, 3L),
        carrier(1, 5L, 9L, 13L, 17L),
    };
    // Pin the fixture magnitudes against the BigInteger oracle limbs.
    check("fixture-mag", magOf(-1L, -1L).equals(
        BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE)));
    int[] buckets = new int[6];
    int k = 0;
    for (long[] fa : factors) {
      for (long[] fb : factors) {
        for (Object c : addends) {
          hitCase("pos-" + k, ipFactor("pos-" + k, fa), ipFactor("pos-" + k, fb), c, buckets);
          k++;
        }
      }
    }
    for (int eff = 2; eff <= 5; eff++) {
      check("pos-eff" + eff + "-covered", buckets[eff] > 0);
    }
    ok("fused-mul-add-positive");
  }

  private static void decline(String tag, Object a, Object b, Object c) {
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    long before = f.allocCounter.get();
    Con got = BigNatOps.evalPositiveWideMulAddOrNull(f, a, b, c, INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-declines", got == null);
    check(tag + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(tag + "-nodebit", f.allocCounter.get() == before);
  }

  /** Every doubt declines untouched: nulls, thunks, tags, signs, widths. */
  private static void negativeDeclines() {
    Object goodA = carrier(1, 7L, 1L);
    Object goodB = carrier(1, Long.MIN_VALUE);
    Object goodC = carrier(1, 5L, 9L, 13L, 17L);
    Object thunk = new Thunk(new NeverRun().entry());
    decline("neg-null-a", null, goodB, goodC);
    decline("neg-null-b", goodA, null, goodC);
    decline("neg-null-c", goodA, goodB, null);
    decline("neg-thunk-a", thunk, goodB, goodC);
    decline("neg-thunk-b", goodA, thunk, goodC);
    decline("neg-thunk-c", goodA, goodB, thunk);
    decline("neg-in-factor-a", carrier(-1, 7L, 1L), goodB, goodC);
    decline("neg-in-factor-b", goodA, carrier(-1, Long.MIN_VALUE), goodC);
    decline("neg-in-addend", goodA, goodB, carrier(-1, 7L, 1L));
    decline("neg-is-factor", isCon(5L), goodB, goodC);
    decline("neg-is-factor-b", goodA, isCon(5L), goodC);
    decline("neg-neg-is-addend", goodA, goodB, isCon(-5L));
    decline("neg-wide-factor", carrier(1, 1L, 0L, 1L), goodB, goodC);
    decline("neg-wide-addend", goodA, goodB, carrier(1, 1L, 0L, 0L, 0L, 1L));
    decline("neg-padded-factor", rawCarrier(1, -1L, 0L), goodB, goodC);
    decline("neg-padded-addend", goodA, goodB, rawCarrier(1, 5L, 9L, 0L));
    decline("neg-noncanonical-factor", carrier(1, 5L), goodB, goodC);
    decline("neg-noncanonical-factor-b", goodA, carrier(1, 5L), goodC);
    decline("neg-noncanonical-addend", goodA, goodB, carrier(1, 5L));
    // Wrong tag object: same tag 2, different descriptor identity.
    decline("neg-other-ip-info", carrierWith(INFO_IP_OTHER, 7L, 1L), goodB, goodC);
    decline("neg-other-ip-addend", goodA, goodB, carrierWith(INFO_IP_OTHER, 7L, 1L));
    // Spoofed carriers: descriptor and carrier class disagree.
    decline("neg-w1-as-ip", new Con.W1(INFO_IP, 5L), goodB, goodC);
    decline("neg-r1-as-is", carrierWith(INFO_IS, 7L, 1L), goodB, goodC);
    decline("neg-w1-ip-addend", goodA, goodB, new Con.W1(INFO_IP, 5L));
    // Null and swapped descriptors decline before any operand is read.
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    check("neg-null-is-info", BigNatOps.evalPositiveWideMulAddOrNull(
        f, goodA, goodB, goodC, null, INFO_IP, INFO_IN) == null);
    check("neg-null-ip-info", BigNatOps.evalPositiveWideMulAddOrNull(
        f, goodA, goodB, goodC, INFO_IS, null, INFO_IN) == null);
    check("neg-swapped-infos", BigNatOps.evalPositiveWideMulAddOrNull(
        f, goodA, goodB, goodC, INFO_IP, INFO_IS, INFO_IN) == null);
    check("neg-info-r0-untouched", f.r[0] == SENTINEL_R);
    check("neg-info-nodebit", f.allocCounter.get() == 0L);
    ok("fused-mul-add-negative");
  }

  public static void main(String[] args) {
    regressionCrossCarry();
    positiveGrid();
    negativeDeclines();
    ok("fused-positive-wide-mul-add");
  }
}
