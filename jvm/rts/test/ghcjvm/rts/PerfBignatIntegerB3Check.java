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
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * B3I P0 triad for small/multi-limb {@code BigNat}/{@code Integer} fast
 * arithmetic, division, GCD, and show (INV-QUAL-007: the {@code +} /
 * {@code -} / regression triad lives here plus
 * {@code tests/bench/test_perf_bignat_integer_b3_triad.py}).
 *
 * <p>B3I repairs (INV-QUAL-006: 100% general, zero benchmark/symbol/width/
 * value special-casing, zero new flags):
 * <ul>
 * <li>{@code BigNatOps.addSmall}: exact-size result via the outlined {@code
 * addSmallPack} cold leg (the old {@code new long[5]} over-alloc forced a
 * second trim+copy inside {@code pack} on every sub-4-limb add); the hot
 * straight-line kernel shrinks {@code 280B -> 260B} and stays under the
 * C2 {@code FreqInlineSize} budget.</li>
 * <li>{@code BigNatOps.subSmall}: exact-size result via the outlined {@code
 * subSmallPack} cold leg (the old {@code new long[4]} over-alloc forced a
 * second trim+copy inside {@code pack} whenever {@code an < 4});
 * {@code 481B -> 467B}.</li>
 * <li>{@code BigNatOps.bigNatMul}/{@code bigNatSqr}: the 1-limb legs ride
 * the shared outlined {@code mul11Into} (sub-{@code 2^64} products answer
 * one limb so {@code pack} wraps with zero copy instead of
 * trimming+copying the 2-slot array); {@code bigNatMul 430B -> 398B},
 * {@code bigNatSqr 347B -> 346B}.</li>
 * <li>{@code BigNatOps.bigNatGcd}: the 3-4 limb leg rides the outlined
 * {@code gcd34} helper with exact-length staging into the owned Stein
 * core ({@code gcdLimbsOwned} consumes its inputs, so the second {@code
 * Arrays.copyOf} pair of the borrowed {@code gcdLimbsPure} leg is
 * skipped: two fewer staging copies per gcd); {@code bigNatGcd 459B ->
 * 374B}.</li>
 * <li>{@code IntegerFastOps.isExactlyTwoPow63}: single-decode (one {@code
 * limbsDirect} fetch plus one trim walk instead of two fetches plus one
 * walk).</li>
 * <li>{@code BigNatFastArithShow.deriveFloorFromTrunc}: the {@code q+1}
 * increment source and the {@code b - r} minuend copy through the shared
 * {@code copyViewOrFill} helper (one intrinsified arraycopy on a live
 * view instead of {@code n} guarded per-limb reads); {@code 596B ->
 * 568B}.</li>
 * </ul>
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_perf_bignat_integer_b3_triad.py}):
 * <ul>
 * <li>regression (fail pre-fix): the B3I source pins (absent at the fix's
 * parent commit) plus the live {@code b3i-} legs: exact-size allocation
 * A/B rows (reference old-shape staging vs the worker, measured on the
 * same thread so the mode-independent delta is exact), the carry-out
 * reproducer (a carry into position {@code m < 4} packs {@code s_m},
 * never the index-4 spill), the C2 {@code <= 325B} budget on the pinned
 * hot entries, and BigInteger-oracle parity on every touched path.</li>
 * <li>positive (+): BigInteger-oracle differentials for add/sub/mul/sqr,
 * truncating and flooring quotRem/divMod (1..64 limbs, carry/borrow
 * edges, all sign combinations), raw {@code BigNat#} add/sub over
 * canonical and non-canonical backings (the {@code integerAdd} fast
 * paths route around {@code addSmall}, so the raw entries are driven
 * directly, carry-out regression shape included), same-length wide
 * direct division (neighbor {@code BigNatSameLenWideDirectCheck}
 * shape), pow/shift/
 * powMod, 3-4 limb owned GCD plus wide GCD (neighbor {@code
 * IntegerGcdFastPathCheck}/{@code RtsBigIntOpsOptCheck} shapes),
 * single-word and magnitude-shortcut division (neighbor {@code
 * RtsIntegerDivShortCheck} shape), full {@code IntegerFastOps}
 * add/sub/mul/quot/rem/div/mod/gcd/compare/unary/toWord/pair coverage,
 * exact {@code Ratio}-style {@code integerReduceFused} normalization
 * (the {@code bernoulli} shape), and decimal show digit formatting. All
 * pass under {@code -Xverify:all} with default flags and with {@code
 * -Xint}.</li>
 * <li>negative (-): zero divisors/moduli (decline with registers
 * untouched on every worker entry; {@code ArithmeticException} from the
 * {@code quotRemMag} engine, which is its documented contract),
 * negative/huge shifts, negative/out-of-range indices and lengths,
 * negative/huge exponents, zero-magnitude/wrong-tag/non-canonical
 * backings, null operands, and unevaluated thunks decline fail-closed
 * with registers untouched.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.PerfBignatIntegerB3Check}. Prints {@code ok <leg>} lines
 * (plus {@code b3i-*} records); any failure throws.
 */
public final class PerfBignatIntegerB3Check {
  private PerfBignatIntegerB3Check() {}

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

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "b3i-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfBignatIntegerB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PerfBignatIntegerB3Check: thunk info read");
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
    check("b3i-decode-evaluated", c != null);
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
    throw new AssertionError("PerfBignatIntegerB3Check: undecodable con");
  }

  /** Canonical-form pin: IS exactly when the value fits signed 64 bits. */
  private static void checkCanonical(String label, Object o, BigInteger v) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check(label + "-evaluated", c != null);
    boolean fits = v.bitLength() <= 63;
    boolean isSmall = c instanceof Con.W1 && c.info != null && c.info.tag == 1;
    check(label + "-canonical", fits == isSmall);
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

  // ---------------- C2 budget ----------------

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
        check("b3i-c2-single-" + prefix, found < 0);
        found = e.getValue();
      }
    }
    check("b3i-c2-present-" + prefix, found >= 0);
    return found;
  }

  private static void c2Budget() throws Exception {
    Map<String, Integer> ops = codeLengths(BigNatOps.class);
    Map<String, Integer> show = codeLengths(BigNatFastArithShow.class);
    Map<String, Integer> fast = codeLengths(IntegerFastOps.class);
    String[] opsPins = {"addSmall(", "mul11Into(", "addSmallPack(", "subSmallPack(",
        "gcd34(", "gcdWordUnsigned(", "integerMul(", "integerMulDirect(",
        "integerAddDirect(", "integerSubDirect(", "integerReduceFused(",
        "ratioPlusFused(", "deriveDivModFromQuotRem(", "gcdPair(", "quot128("};
    for (String p : opsPins) {
      int got = c2Expect(ops, p);
      System.out.println("b3i-c2-" + p.replace("(", "") + "=" + got);
      check("b3i-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    String[] showPins = {"quotRemWide1(", "quotRemTruncSmall(", "packExact(",
        "signEffOf(", "reduceSmall2(", "copyViewOrFill("};
    for (String p : showPins) {
      int got = c2Expect(show, p);
      System.out.println("b3i-c2-" + p.replace("(", "") + "=" + got);
      check("b3i-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    String[] fastPins = {"evalBinaryOrNull(", "evalGcdOrNull(", "evalDivShort(",
        "evalDivSingleWord(", "evalPairSingleWord(", "evalDivMagShort(",
        "evalPairWide(", "evalCompare(", "evalPairToScratch(", "evalToWord(",
        "evalUnaryOrNull(", "boxSignedMag("};
    for (String p : fastPins) {
      int got = c2Expect(fast, p);
      System.out.println("b3i-c2-" + p.replace("(", "") + "=" + got);
      check("b3i-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    ok("b3i-c2-budget");
  }

  // ---------------- regression: exact-size allocation ----------------

  private static long threadAllocated(ThreadMXBean tmx, long tid) {
    try {
      return tmx.getThreadAllocatedBytes(tid);
    } catch (UnsupportedOperationException e) {
      return -1L;
    }
  }

  /**
   * Reference old-shape 1-4 limb add staging (the retired {@code new
   * long[5]} + trim+copy): value-identical to {@link BigNatOps#addSmall},
   * kept only to prove the worker allocates strictly less on the same
   * thread (mode-independent: allocation counts do not depend on the
   * execution mode).
   */
  private static ByteArray refAddOld(ByteArray av, int an, ByteArray bv, int bn) {
    long a0 = limbAtRef(av, an, 0);
    long a1 = limbAtRef(av, an, 1);
    long a2 = limbAtRef(av, an, 2);
    long a3 = limbAtRef(av, an, 3);
    long b0 = limbAtRef(bv, bn, 0);
    long b1 = limbAtRef(bv, bn, 1);
    long b2 = limbAtRef(bv, bn, 2);
    long b3 = limbAtRef(bv, bn, 3);
    long s0 = a0 + b0;
    long c = Long.compareUnsigned(s0, a0) < 0 ? 1L : 0L;
    long s1 = a1 + b1;
    long c1 = Long.compareUnsigned(s1, a1) < 0 ? 1L : 0L;
    s1 += c;
    c = c1 + (Long.compareUnsigned(s1, c) < 0 ? 1L : 0L);
    long s2 = a2 + b2;
    c1 = Long.compareUnsigned(s2, a2) < 0 ? 1L : 0L;
    s2 += c;
    c = c1 + (Long.compareUnsigned(s2, c) < 0 ? 1L : 0L);
    long s3 = a3 + b3;
    c1 = Long.compareUnsigned(s3, a3) < 0 ? 1L : 0L;
    s3 += c;
    c = c1 + (Long.compareUnsigned(s3, c) < 0 ? 1L : 0L);
    long[] wide = new long[] {s0, s1, s2, s3, c};
    int n = Math.max(an, bn) + 1;
    while (n > 0 && wide[n - 1] == 0L) {
      n--;
    }
    if (n == 0) {
      return new ByteArray(0);
    }
    return ByteArray.wrapWords(Arrays.copyOf(wide, n), n << 3);
  }

  private static long limbAtRef(ByteArray a, int n, int i) {
    return i < n ? a.readInt64(i << 3) : 0L;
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
    return true;
  }

  private static void allocAdd1() {
    ByteArray av = BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE));
    ByteArray bv = BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(7)));
    int an = av.length() >>> 3;
    int bn = bv.length() >>> 3;
    check("b3i-add1-refvalue",
        baEquals(refAddOld(av, an, bv, bn), BigNatOps.addSmall(av, an, bv, bn)));
    ThreadMXBean tmx = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    Object[] sink = new Object[2000];
    int warm = 2000;
    int iters = 2000;
    for (int i = 0; i < warm; i++) {
      sink[i % sink.length] = refAddOld(av, an, bv, bn);
    }
    for (int i = 0; i < warm; i++) {
      sink[i % sink.length] = BigNatOps.addSmall(av, an, bv, bn);
    }
    long r0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      sink[i % sink.length] = refAddOld(av, an, bv, bn);
    }
    long r1 = threadAllocated(tmx, tid);
    long w0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      sink[i % sink.length] = BigNatOps.addSmall(av, an, bv, bn);
    }
    long w1 = threadAllocated(tmx, tid);
    if (r0 < 0L || w0 < 0L) {
      System.out.println("b3i-alloc-add1-new=skip");
      System.out.println("b3i-alloc-add1-old=skip");
      ok("b3i-alloc-add1-skip");
      return;
    }
    long oldBytes = r1 - r0;
    long newBytes = w1 - w0;
    System.out.println("b3i-alloc-add1-new=" + newBytes);
    System.out.println("b3i-alloc-add1-old=" + oldBytes);
    check("b3i-add1-exact-alloc", newBytes < oldBytes);
    ok("b3i-alloc-add1");
  }

  private static void allocMul1() {
    // Sub-2^64 product of two 1-limb backings: the old 2-slot shape pays a
    // trim+copy, the outlined worker answers one limb. Both sides run the
    // same bare `bigNatMul` entry so the delta is exactly the fix.
    BigInteger a = BigInteger.ONE.shiftLeft(40).add(BigInteger.valueOf(12345));
    BigInteger b = BigInteger.ONE.shiftLeft(20).add(BigInteger.valueOf(999));
    ByteArray av = BigNatOps.fromBigInteger(a);
    ByteArray bv = BigNatOps.fromBigInteger(b);
    long a0 = av.readInt64(0);
    long b0 = bv.readInt64(0);
    Fiber f = fiber();
    check("b3i-mul1-answers",
        BigNatOps.bigNatMul(f, av, bv)
            && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.multiply(b)));
    check("b3i-mul1-refvalue",
        BigNatOps.toBigInteger(BigNatOps.pack(BigNatOps.mul11(a0, b0), 2))
            .equals(a.multiply(b)));
    ThreadMXBean tmx = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    Object[] sink = new Object[2000];
    int warm = 2000;
    int iters = 2000;
    for (int i = 0; i < warm; i++) {
      sink[i % sink.length] = BigNatOps.pack(BigNatOps.mul11(a0, b0), 2);
    }
    for (int i = 0; i < warm; i++) {
      BigNatOps.bigNatMul(f, av, bv);
      sink[i % sink.length] = f.r[0];
    }
    long r0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      sink[i % sink.length] = BigNatOps.pack(BigNatOps.mul11(a0, b0), 2);
    }
    long r1 = threadAllocated(tmx, tid);
    long w0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      BigNatOps.bigNatMul(f, av, bv);
      sink[i % sink.length] = f.r[0];
    }
    long w1 = threadAllocated(tmx, tid);
    if (r0 < 0L || w0 < 0L) {
      System.out.println("b3i-alloc-mul1-new=skip");
      System.out.println("b3i-alloc-mul1-old=skip");
      ok("b3i-alloc-mul1-skip");
      return;
    }
    long oldBytes = r1 - r0;
    long newBytes = w1 - w0;
    System.out.println("b3i-alloc-mul1-new=" + newBytes);
    System.out.println("b3i-alloc-mul1-old=" + oldBytes);
    check("b3i-mul1-exact-alloc", newBytes < oldBytes);
    ok("b3i-alloc-mul1");
  }

  private static void allocGcd34() {
    BigInteger a = patterned(911, 4);
    BigInteger b = patterned(913, 4);
    ByteArray av = BigNatOps.fromBigInteger(a);
    ByteArray bv = BigNatOps.fromBigInteger(b);
    Fiber f = fiber();
    check("b3i-gcd34-answers",
        BigNatOps.bigNatGcd(f, av, bv)
            && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.gcd(b)));
    long av0 = av.readInt64(0);
    long av1 = av.readInt64(8);
    long av2 = av.readInt64(16);
    long av3 = av.readInt64(24);
    long bv0 = bv.readInt64(0);
    long bv1 = bv.readInt64(8);
    long bv2 = bv.readInt64(16);
    long bv3 = bv.readInt64(24);
    // The old shape staged fresh over-long arrays per call and copied them
    // again inside the borrowed core; the worker stages exact arrays into
    // the owned core. Both sides stage per call so the delta is the fix.
    check("b3i-gcd34-refvalue",
        Arrays.equals(BigNatOps.gcdLimbsPure(
                new long[] {av0, av1, av2, av3}, 4,
                new long[] {bv0, bv1, bv2, bv3}, 4),
            BigNatOps.gcdLimbsPure(
                BigNatOps.bigIntegerToLimbs(a), 4,
                BigNatOps.bigIntegerToLimbs(b), 4)));
    ThreadMXBean tmx = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    Object[] sink = new Object[500];
    int warm = 500;
    int iters = 500;
    for (int i = 0; i < warm; i++) {
      sink[i % sink.length] = BigNatOps.gcdLimbsPure(
          new long[] {av0, av1, av2, av3}, 4, new long[] {bv0, bv1, bv2, bv3}, 4);
    }
    for (int i = 0; i < warm; i++) {
      BigNatOps.bigNatGcd(f, av, bv);
      sink[i % sink.length] = f.r[0];
    }
    long r0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      sink[i % sink.length] = BigNatOps.gcdLimbsPure(
          new long[] {av0, av1, av2, av3}, 4, new long[] {bv0, bv1, bv2, bv3}, 4);
    }
    long r1 = threadAllocated(tmx, tid);
    long w0 = threadAllocated(tmx, tid);
    for (int i = 0; i < iters; i++) {
      BigNatOps.bigNatGcd(f, av, bv);
      sink[i % sink.length] = f.r[0];
    }
    long w1 = threadAllocated(tmx, tid);
    if (r0 < 0L || w0 < 0L) {
      System.out.println("b3i-alloc-gcd34-new=skip");
      System.out.println("b3i-alloc-gcd34-old=skip");
      ok("b3i-alloc-gcd34-skip");
      return;
    }
    long oldBytes = r1 - r0;
    long newBytes = w1 - w0;
    System.out.println("b3i-alloc-gcd34-new=" + newBytes);
    System.out.println("b3i-alloc-gcd34-old=" + oldBytes);
    check("b3i-gcd34-owned-alloc", newBytes < oldBytes);
    ok("b3i-alloc-gcd34");
  }

  // ---------------- positive: add/sub ----------------

  private static void addSub() {
    int[] limbWidths = {1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 32, 48, 64};
    List<BigInteger> bases = new ArrayList<>();
    for (int w : limbWidths) {
      bases.add(patterned(101, w));
      bases.add(patterned(303, w).add(BigInteger.ONE));
      bases.add(allOnes(w));
    }
    long[] edges = {63, 64, 65, 127, 128, 191, 192, 255, 256, 511, 512, 1023, 1024, 4096};
    for (long k : edges) {
      bases.add(BigInteger.ONE.shiftLeft((int) k));
      bases.add(BigInteger.ONE.shiftLeft((int) k).subtract(BigInteger.ONE));
      bases.add(BigInteger.ONE.shiftLeft((int) k).add(BigInteger.ONE));
    }
    bases.add(BigInteger.ZERO);
    bases.add(BigInteger.ONE);
    bases.add(BigInteger.ONE.negate());
    bases.add(BigInteger.valueOf(Long.MAX_VALUE));
    bases.add(BigInteger.valueOf(Long.MIN_VALUE));
    bases.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    bases.add(BigInteger.ONE.shiftLeft(64));
    BigInteger[] signs = {BigInteger.ONE, BigInteger.ONE.negate(), BigInteger.ZERO};
    for (BigInteger b : bases) {
      for (BigInteger s1 : signs) {
        for (BigInteger s2 : signs) {
          BigInteger a = s1.signum() == 0 ? BigInteger.ZERO
              : (s1.signum() > 0 ? b : b.negate());
          BigInteger c = s2.signum() == 0 ? BigInteger.ZERO
              : (s2.signum() > 0 ? b.add(BigInteger.valueOf(7))
                  : b.add(BigInteger.valueOf(7)).negate());
          Fiber f1 = fiber();
          check("b3i-add-" + b.bitLength() + "-" + s1 + "-" + s2,
              BigNatOps.integerAdd(f1, conInteger(a), conInteger(c),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f1.r[0]).equals(a.add(c)));
          checkCanonical("b3i-add-canon", f1.r[0], a.add(c));
          Fiber f2 = fiber();
          check("b3i-sub-" + b.bitLength() + "-" + s1 + "-" + s2,
              BigNatOps.integerSub(f2, conInteger(a), conInteger(c),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f2.r[0]).equals(a.subtract(c)));
          checkCanonical("b3i-sub-canon", f2.r[0], a.subtract(c));
        }
      }
    }
    ok("b3i-add-sub");
  }

  // ---------------- positive: mul/sqr ----------------

  private static BigInteger evalMul(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b3i-mul-answers",
        BigNatOps.integerMul(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    BigInteger got = decodeInteger(f.r[0]);
    checkCanonical("b3i-mul-canon", f.r[0], got);
    return got;
  }

  private static void mul() {
    int[] limbWidths = {1, 2, 3, 4, 5, 7, 8, 12, 16, 24, 32, 48, 64};
    for (int w : limbWidths) {
      BigInteger a = patterned(401, w);
      BigInteger b = patterned(403, Math.max(1, w / 2 + 1));
      check("b3i-mul-" + w, evalMul(a, b).equals(a.multiply(b)));
      check("b3i-mul-neg-" + w, evalMul(a.negate(), b).equals(a.negate().multiply(b)));
      check("b3i-mul-ones-" + w, evalMul(allOnes(w), allOnes(w)).equals(
          allOnes(w).multiply(allOnes(w))));
      check("b3i-mul-zero-" + w, evalMul(a, BigInteger.ZERO).equals(BigInteger.ZERO));
    }
    long[] spots = {0L, 1L, -1L, 2L, -2L, 127L, -128L, 255L, -256L,
        Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1};
    for (long x : spots) {
      for (long y : spots) {
        check("b3i-mul-spot-" + x + "-" + y,
            evalMul(BigInteger.valueOf(x), BigInteger.valueOf(y))
                .equals(BigInteger.valueOf(x).multiply(BigInteger.valueOf(y))));
      }
    }
    ok("b3i-mul");
  }

  private static void sqr() {
    int[] limbWidths = {1, 2, 3, 4, 5, 8, 12, 16, 24, 32, 48, 64};
    for (int w : limbWidths) {
      for (BigInteger a : new BigInteger[] {patterned(501, w), allOnes(w), BigInteger.ZERO}) {
        Fiber f = fiber();
        BigNatOps.bigNatSqr(f, BigNatOps.fromBigInteger(a.abs()));
        BigInteger got = BigNatOps.toBigInteger((ByteArray) f.r[0]);
        check("b3i-sqr-" + w + "-" + a.bitLength(), got.equals(a.abs().multiply(a.abs())));
      }
      BigInteger v = patterned(503, w);
      Fiber fi = fiber();
      check("b3i-sqr-int-" + w,
          BigNatOps.integerMul(fi, conInteger(v), conInteger(v), INFO_IS, INFO_IP, INFO_IN)
              && decodeInteger(fi.r[0]).equals(v.multiply(v)));
    }
    ok("b3i-sqr");
  }

  // ---------------- positive: raw BigNat# add/sub ----------------

  /** Raw backing of {@code n} limbs (low limbs first, high limbs zero). */
  private static ByteArray rawLimbs(int n, long... limbs) {
    ByteArray out = new ByteArray(n << 3);
    for (int i = 0; i < limbs.length && i < n; i++) {
      out.writeInt64(i << 3, limbs[i]);
    }
    return out;
  }

  /** Unsigned value of low limbs (general bit soup, never benchmark data). */
  private static BigInteger limbsValue(long... limbs) {
    BigInteger v = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      v = v.shiftLeft(64).or(BigInteger.valueOf(limbs[i] >>> 32).shiftLeft(32)
          .or(BigInteger.valueOf(limbs[i] & 0xFFFFFFFFL)));
    }
    return v;
  }

  private static void rawAddSub() {
    // Direct BigNat# entry coverage. The integerAdd/integerSub batteries
    // above route wide operands through doAddLimbsCon and never reach
    // addSmall/subSmall, so raw backings -- canonical and non-canonical
    // (high-zero limbs, ragged raw lengths) -- are driven here instead,
    // with carry/borrow chains across every top index.
    long[] spots = {0L, 1L, 2L, 7L, 127L, 255L, 0xFFFFFFFFFFFFFFFEL,
        0xFFFFFFFFFFFFFFFFL, Long.MAX_VALUE, Long.MIN_VALUE};
    long[] tops = {0L, 1L, 0xFFFFFFFFFFFFFFFFL};
    int cases = 0;
    for (long a0 : spots) {
      for (long b0 : spots) {
        for (long a1 : tops) {
          for (long b1 : tops) {
            for (int ax : new int[] {2, 4}) {
              for (int bx : new int[] {2, 4}) {
                ByteArray av = rawLimbs(ax, a0, a1);
                ByteArray bv = rawLimbs(bx, b0, b1);
                BigInteger xa = limbsValue(a0, a1);
                BigInteger xb = limbsValue(b0, b1);
                Fiber f = fiber();
                check("b3i-rawadd-fires-" + cases, BigNatOps.bigNatAdd(f, av, bv));
                ByteArray got = (ByteArray) f.r[0];
                check("b3i-rawadd-" + cases,
                    BigNatOps.toBigInteger(got).equals(xa.add(xb)));
                check("b3i-rawadd-canon-" + cases,
                    canonicalBacking(got, xa.add(xb)));
                Fiber g = fiber();
                boolean ok = BigNatOps.bigNatSub(g, av, bv);
                if (xa.compareTo(xb) < 0) {
                  check("b3i-rawsub-refuses-" + cases, !ok);
                } else {
                  check("b3i-rawsub-fires-" + cases, ok);
                  ByteArray d = (ByteArray) g.r[0];
                  check("b3i-rawsub-" + cases,
                      BigNatOps.toBigInteger(d).equals(xa.subtract(xb)));
                  check("b3i-rawsub-canon-" + cases,
                      canonicalBacking(d, xa.subtract(xb)));
                }
                cases++;
              }
            }
          }
        }
      }
    }
    // B3I carry-out regression (exact reproducer of the defect the first
    // B3I cut shipped): a carry into position m < 4 must land at index m
    // from s_m, never from the index-4 spill. The old mis-pack answered
    // zero here (top limb read the spill carry instead of s_2).
    ByteArray full2 = rawLimbs(2, 0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL);
    ByteArray one1 = rawLimbs(1, 1L);
    Fiber f = fiber();
    check("b3i-carry-regress-fires", BigNatOps.bigNatAdd(f, full2, one1));
    check("b3i-carry-regress-value",
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ONE.shiftLeft(128)));
    check("b3i-carry-regress-shape",
        ((ByteArray) f.r[0]).length() == 24
            && ((ByteArray) f.r[0]).readInt64(16) == 1L);
    // One-limb overflow and exact-4-limb spill pins.
    Fiber f1 = fiber();
    check("b3i-carry-1limb",
        BigNatOps.bigNatAdd(f1, rawLimbs(1, 0xFFFFFFFFFFFFFFFFL), rawLimbs(1, 1L))
            && BigNatOps.toBigInteger((ByteArray) f1.r[0])
                .equals(BigInteger.ONE.shiftLeft(64)));
    ByteArray max4 = rawLimbs(4, 0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL,
        0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL);
    Fiber f4 = fiber();
    check("b3i-carry-4limb",
        BigNatOps.bigNatAdd(f4, max4, rawLimbs(1, 1L))
            && BigNatOps.toBigInteger((ByteArray) f4.r[0])
                .equals(BigInteger.ONE.shiftLeft(256)));
    ok("b3i-raw-addsub");
  }

  /** Canonical backing pin: zero is empty, nonzero has a nonzero top limb. */
  private static boolean canonicalBacking(ByteArray got, BigInteger want) {
    int n = got.length() >>> 3;
    if (want.signum() == 0) {
      return n == 0;
    }
    return n > 0 && got.readInt64((n - 1) << 3) != 0L;
  }

  // ---------------- positive: divmod ----------------

  private static void divmod() {
    int[] limbWidths = {1, 2, 3, 4, 5, 8, 12, 16, 24, 32, 40, 64};
    for (int w : limbWidths) {
      BigInteger a = patterned(1701, w);
      BigInteger b = patterned(1703, Math.max(1, w / 2 + 1));
      for (BigInteger x : new BigInteger[] {a, a.negate(), a.add(BigInteger.ONE)}) {
        for (BigInteger y : new BigInteger[] {b, b.negate(), BigInteger.ONE,
            BigInteger.ONE.negate(), BigInteger.valueOf(2)}) {
          BigInteger[] tq = x.divideAndRemainder(y);
          Fiber f1 = fiber();
          check("b3i-quotrem-" + w,
              BigNatOps.integerQuotRem(f1, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f1.r[0]).equals(tq[0])
                  && decodeInteger(f1.r[1]).equals(tq[1]));
          BigInteger fq = tq[0];
          BigInteger fr = tq[1];
          if (!fr.equals(BigInteger.ZERO) && ((fr.signum() < 0) != (y.signum() < 0))) {
            fq = fq.subtract(BigInteger.ONE);
            fr = fr.add(y);
          }
          Fiber f2 = fiber();
          check("b3i-divmod-" + w,
              BigNatOps.integerDivMod(f2, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f2.r[0]).equals(fq)
                  && decodeInteger(f2.r[1]).equals(fr));
          check("b3i-recon-" + w, fq.multiply(y).add(fr).equals(x));
          Fiber f3 = fiber();
          check("b3i-quot-" + w,
              BigNatOps.integerQuot(f3, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f3.r[0]).equals(tq[0]));
          Fiber f4 = fiber();
          check("b3i-rem-" + w,
              BigNatOps.integerRem(f4, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f4.r[0]).equals(tq[1]));
          Fiber f5 = fiber();
          check("b3i-div-" + w,
              BigNatOps.integerDiv(f5, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f5.r[0]).equals(fq));
          Fiber f6 = fiber();
          check("b3i-mod-" + w,
              BigNatOps.integerMod(f6, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f6.r[0]).equals(fr));
        }
      }
    }
    // Same-length wide direct division (neighbor BigNatSameLenWideDirect
    // shape): `an == bn` at every width, both orders, both signs.
    int[] wideSame = {2, 3, 4, 5, 6, 8, 12, 16, 24, 32, 48, 64};
    for (int w : wideSame) {
      BigInteger u = patterned(1711, w);
      BigInteger v = patterned(1713, w);
      BigInteger hi = u.max(v).add(BigInteger.ONE);
      BigInteger lo = u.min(v);
      for (BigInteger x : new BigInteger[] {hi, hi.negate(), lo, lo.negate()}) {
        for (BigInteger y : new BigInteger[] {lo.add(BigInteger.ONE),
            lo.add(BigInteger.ONE).negate(), hi, hi.negate()}) {
          if (y.equals(BigInteger.ZERO)) {
            continue;
          }
          BigInteger[] tq = x.divideAndRemainder(y);
          Fiber f = fiber();
          check("b3i-samelen-" + w,
              BigNatOps.integerQuotRem(f, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f.r[0]).equals(tq[0])
                  && decodeInteger(f.r[1]).equals(tq[1]));
        }
      }
    }
    // Boundary carriers: all-ones dividends over small and wide divisors.
    for (int w : new int[] {1, 2, 3, 4, 8, 16, 32, 64}) {
      BigInteger o = allOnes(w);
      for (BigInteger y : new BigInteger[] {BigInteger.valueOf(3),
          BigInteger.valueOf(7), allOnes(Math.max(1, w / 2)), o}) {
        BigInteger[] tq = o.divideAndRemainder(y);
        Fiber f = fiber();
        check("b3i-ones-div-" + w,
            BigNatOps.integerQuotRem(f, conInteger(o), conInteger(y),
                INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(f.r[0]).equals(tq[0])
                && decodeInteger(f.r[1]).equals(tq[1]));
      }
    }
    ok("b3i-divmod");
  }

  // ---------------- positive: gcd ----------------

  private static void gcd() {
    int[] limbWidths = {1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 32, 48, 64};
    List<BigInteger> vals = new ArrayList<>();
    for (int w : limbWidths) {
      vals.add(patterned(701, w));
      vals.add(patterned(703, w).add(BigInteger.ONE));
      vals.add(allOnes(w));
    }
    vals.add(BigInteger.ZERO);
    vals.add(BigInteger.ONE);
    vals.add(BigInteger.ONE.negate());
    vals.add(BigInteger.valueOf(Long.MIN_VALUE));
    vals.add(BigInteger.ONE.shiftLeft(63));
    vals.add(BigInteger.ONE.shiftLeft(64));
    for (BigInteger a : vals) {
      for (BigInteger b : vals) {
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        BigInteger g = a.gcd(b);
        Fiber f = fiber();
        check("b3i-gcd-" + a.bitLength() + "-" + b.bitLength(),
            BigNatOps.integerGcd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(f.r[0]).equals(g));
        checkCanonical("b3i-gcd-canon", f.r[0], g);
        if (!a.equals(BigInteger.ZERO) && !b.equals(BigInteger.ZERO)) {
          ByteArray av = BigNatOps.fromBigInteger(a.abs());
          ByteArray bv = BigNatOps.fromBigInteger(b.abs());
          Fiber fb = fiber();
          check("b3i-bignat-gcd-" + a.bitLength() + "-" + b.bitLength(),
              BigNatOps.bigNatGcd(fb, av, bv)
                  && BigNatOps.toBigInteger((ByteArray) fb.r[0]).equals(g.abs()));
        }
        // Fast-path entry: same oracle, canonical non-negative pack.
        Con fast = IntegerFastOps.evalGcdOrNull(fiber(), ca, cb, INFO_IS, INFO_IP, INFO_IN);
        check("b3i-fast-gcd-" + a.bitLength() + "-" + b.bitLength(),
            fast != null && decodeInteger(fast).equals(g));
      }
    }
    // gcd(0, 0) answers zero (total, never raises).
    Fiber fz = fiber();
    check("b3i-gcd-00",
        BigNatOps.integerGcd(fz, conInteger(BigInteger.ZERO),
            conInteger(BigInteger.ZERO), INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fz.r[0]).equals(BigInteger.ZERO));
    // 3-4 limb owned-leg edges: zero and unit cofactors at width 3..4.
    for (int w : new int[] {3, 4}) {
      BigInteger u = patterned(707, w);
      for (BigInteger v : new BigInteger[] {BigInteger.ONE, BigInteger.valueOf(2),
          allOnes(w - 1), u}) {
        ByteArray av = BigNatOps.fromBigInteger(u);
        ByteArray bv = BigNatOps.fromBigInteger(v);
        Fiber f = fiber();
        check("b3i-gcd34-" + w,
            BigNatOps.bigNatGcd(f, av, bv)
                && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(u.gcd(v)));
      }
    }
    ok("b3i-gcd");
  }

  // ---------------- positive: IntegerFastOps ----------------

  private static BigInteger fastBinary(int op, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    Con got = IntegerFastOps.evalBinaryOrNull(f, op, conInteger(a), conInteger(b),
        INFO_IS, INFO_IP, INFO_IN);
    check("b3i-fastbin-answers-" + op, got != null);
    BigInteger v = decodeInteger(got);
    checkCanonical("b3i-fastbin-canon", got, v);
    return v;
  }

  private static void integerFastOps() {
    long[] edges = {0L, 1L, -1L, 2L, -2L, 127L, -128L, 255L, -256L,
        Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, 1L << 63};
    for (long x : edges) {
      for (long y : edges) {
        BigInteger a = BigInteger.valueOf(x);
        BigInteger b = BigInteger.valueOf(y);
        check("b3i-fadd-" + x + "-" + y, fastBinary(IntegerFastOps.ADD, a, b).equals(a.add(b)));
        check("b3i-fsub-" + x + "-" + y,
            fastBinary(IntegerFastOps.SUB, a, b).equals(a.subtract(b)));
        check("b3i-fmul-" + x + "-" + y,
            fastBinary(IntegerFastOps.MUL, a, b).equals(a.multiply(b)));
        check("b3i-fxor-" + x + "-" + y, fastBinary(IntegerFastOps.XOR, a, b).equals(a.xor(b)));
        check("b3i-fand-" + x + "-" + y, fastBinary(IntegerFastOps.AND, a, b).equals(a.and(b)));
        check("b3i-for-" + x + "-" + y, fastBinary(IntegerFastOps.OR, a, b).equals(a.or(b)));
        if (!b.equals(BigInteger.ZERO)) {
          BigInteger[] tq = a.divideAndRemainder(b);
          check("b3i-fquot-" + x + "-" + y,
              fastBinary(IntegerFastOps.QUOT, a, b).equals(tq[0]));
          check("b3i-frem-" + x + "-" + y,
              fastBinary(IntegerFastOps.REM, a, b).equals(tq[1]));
          BigInteger fq = tq[0];
          BigInteger fr = tq[1];
          if (!fr.equals(BigInteger.ZERO) && ((fr.signum() < 0) != (b.signum() < 0))) {
            fq = fq.subtract(BigInteger.ONE);
            fr = fr.add(b);
          }
          check("b3i-fdiv-" + x + "-" + y, fastBinary(IntegerFastOps.DIV, a, b).equals(fq));
          check("b3i-fmod-" + x + "-" + y, fastBinary(IntegerFastOps.MOD, a, b).equals(fr));
        }
      }
    }
    // Wide operands through the pure-limb delegation (overflow and
    // multi-limb shapes the small leg declines).
    int[] limbWidths = {2, 3, 4, 5, 8, 12, 16, 32, 64};
    for (int w : limbWidths) {
      BigInteger a = patterned(801, w);
      BigInteger b = patterned(803, Math.max(1, w / 2));
      check("b3i-fwide-add-" + w, fastBinary(IntegerFastOps.ADD, a, b).equals(a.add(b)));
      check("b3i-fwide-sub-" + w,
          fastBinary(IntegerFastOps.SUB, a, b).equals(a.subtract(b)));
      check("b3i-fwide-mul-" + w,
          fastBinary(IntegerFastOps.MUL, a, b).equals(a.multiply(b)));
      BigInteger[] tq = a.divideAndRemainder(b);
      check("b3i-fwide-quot-" + w, fastBinary(IntegerFastOps.QUOT, a, b).equals(tq[0]));
      check("b3i-fwide-rem-" + w, fastBinary(IntegerFastOps.REM, a, b).equals(tq[1]));
      Con gw = IntegerFastOps.evalGcdOrNull(fiber(), conInteger(a),
          conInteger(b), INFO_IS, INFO_IP, INFO_IN);
      check("b3i-fwide-gcd-" + w, gw != null && decodeInteger(gw).equals(a.gcd(b)));
    }
    // Long.MIN_VALUE edges: magnitude 2^63 takes the wide single-limb pack.
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    check("b3i-fmin-neg", fastBinary(IntegerFastOps.ADD, min, BigInteger.ONE)
        .equals(min.add(BigInteger.ONE)));
    check("b3i-fmin-mul", fastBinary(IntegerFastOps.MUL, min, BigInteger.valueOf(2))
        .equals(min.multiply(BigInteger.valueOf(2))));
    Con gmin = IntegerFastOps.evalGcdOrNull(fiber(), conInteger(min),
        conInteger(BigInteger.ZERO), INFO_IS, INFO_IP, INFO_IN);
    check("b3i-fmin-gcd", gmin != null && decodeInteger(gmin).equals(min.abs()));
    // Unary: negate/abs/signum with exact MIN_VALUE semantics.
    Object[][] unaCases = {
        {BigInteger.ZERO, BigInteger.ZERO, BigInteger.ZERO, BigInteger.ZERO},
        {BigInteger.valueOf(7), BigInteger.valueOf(-7), BigInteger.valueOf(7), BigInteger.ONE},
        {BigInteger.valueOf(-7), BigInteger.valueOf(7), BigInteger.valueOf(7),
            BigInteger.ONE.negate()},
        {min, BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63),
            BigInteger.ONE.negate()},
        {patterned(809, 5), patterned(809, 5).negate(), patterned(809, 5), BigInteger.ONE},
        {patterned(809, 5).negate(), patterned(809, 5), patterned(809, 5),
            BigInteger.ONE.negate()},
    };
    for (Object[] c : unaCases) {
      BigInteger v = (BigInteger) c[0];
      Object cv = conInteger(v);
      Fiber f = fiber();
      Con neg = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.NEGATE, cv,
          INFO_IS, INFO_IP, INFO_IN);
      check("b3i-fneg-" + v.bitLength(), neg != null && decodeInteger(neg).equals(c[1]));
      Con abs = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.ABS, cv,
          INFO_IS, INFO_IP, INFO_IN);
      check("b3i-fabs-" + v.bitLength(), abs != null && decodeInteger(abs).equals(c[2]));
      Con sig = IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.SIGNUM, cv,
          INFO_IS, INFO_IP, INFO_IN);
      check("b3i-fsignum-" + v.bitLength(), sig != null && decodeInteger(sig).equals(c[3]));
    }
    // compare: three-way over signs, words, and wide magnitudes.
    List<BigInteger> cmpVals = new ArrayList<>();
    for (long e : new long[] {0L, 1L, -1L, Long.MAX_VALUE, Long.MIN_VALUE}) {
      cmpVals.add(BigInteger.valueOf(e));
    }
    for (int w : new int[] {1, 2, 3, 4, 8, 16, 32, 64}) {
      cmpVals.add(patterned(811, w));
      cmpVals.add(patterned(811, w).negate());
      cmpVals.add(allOnes(w));
    }
    for (BigInteger a : cmpVals) {
      for (BigInteger b : cmpVals) {
        int want = a.compareTo(b);
        int got = IntegerFastOps.evalCompare(conInteger(a), conInteger(b),
            INFO_IS, INFO_IP, INFO_IN);
        check("b3i-fcmp-" + a.bitLength() + "-" + b.bitLength(),
            Integer.signum(got) == Integer.signum(want) && (got == 0) == (want == 0));
      }
    }
    // toWord: identical low-64-bit two's-complement truncation.
    for (BigInteger a : cmpVals) {
      Fiber f = fiber();
      check("b3i-ftoword-" + a.bitLength(),
          IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, conInteger(a),
              INFO_IS, INFO_IP, INFO_IN)
              && f.w[0] == a.longValue());
      Fiber fi = fiber();
      check("b3i-ftoint-" + a.bitLength(),
          IntegerFastOps.evalToWord(fi, IntegerFastOps.TO_INT, conInteger(a),
              INFO_IS, INFO_IP, INFO_IN)
              && fi.w[0] == a.longValue());
    }
    // Pairs through the scratch entries (truncating and flooring).
    for (int w : new int[] {1, 2, 3, 4, 8, 16, 32, 64}) {
      BigInteger a = patterned(813, w);
      BigInteger b = patterned(815, Math.max(1, w / 2 + 1));
      for (BigInteger x : new BigInteger[] {a, a.negate()}) {
        for (BigInteger y : new BigInteger[] {b, b.negate()}) {
          BigInteger[] tq = x.divideAndRemainder(y);
          Fiber f = fiber();
          check("b3i-fpair-qr-" + w,
              IntegerFastOps.evalPairToScratch(f, IntegerFastOps.QUOT_REM,
                  conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f.r[0]).equals(tq[0])
                  && decodeInteger(f.r[1]).equals(tq[1]));
          BigInteger fq = tq[0];
          BigInteger fr = tq[1];
          if (!fr.equals(BigInteger.ZERO) && ((fr.signum() < 0) != (y.signum() < 0))) {
            fq = fq.subtract(BigInteger.ONE);
            fr = fr.add(y);
          }
          Fiber g = fiber();
          check("b3i-fpair-dm-" + w,
              IntegerFastOps.evalPairToScratch(g, IntegerFastOps.DIV_MOD,
                  conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(g.r[0]).equals(fq)
                  && decodeInteger(g.r[1]).equals(fr));
        }
      }
    }
    ok("b3i-fastops");
  }

  // ---------------- positive: show ----------------

  private static void show() {
    List<BigInteger> vals = new ArrayList<>();
    int[] limbWidths = {1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 32, 48, 64};
    for (int w : limbWidths) {
      vals.add(patterned(1801, w));
      vals.add(allOnes(w));
    }
    vals.add(BigInteger.ZERO);
    vals.add(BigInteger.ONE);
    vals.add(BigInteger.valueOf(10).pow(18).subtract(BigInteger.ONE));
    vals.add(BigInteger.valueOf(10).pow(18));
    vals.add(BigInteger.valueOf(10).pow(19).subtract(BigInteger.ONE));
    vals.add(BigInteger.valueOf(10).pow(19));
    vals.add(BigInteger.valueOf(10).pow(19).add(BigInteger.ONE));
    vals.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    vals.add(BigInteger.ONE.shiftLeft(64));
    vals.add(BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(3)));
    for (BigInteger v : vals) {
      long[] mag = BigNatOps.bigIntegerToLimbs(v);
      String got = BigNatOps.decimalStringFromMag(mag);
      check("b3i-show-" + v.bitLength(), got.equals(v.toString()));
      byte[] bytes = BigNatOps.decimalBytesFromMag(mag);
      StringBuilder sb = new StringBuilder(bytes.length);
      for (byte by : bytes) {
        sb.append((char) (by & 0xFF));
      }
      check("b3i-show-bytes-" + v.bitLength(), sb.toString().equals(v.toString()));
      int fold = 0;
      for (int i = 0; i < got.length(); i++) {
        fold += got.charAt(i) - '0';
      }
      System.out.println("b3i-show-fold-" + v.bitLength() + "-" + (v.testBit(0) ? 1 : 0)
          + "=" + fold);
    }
    // Signed Integer show through the workers: sign, zero, wide negatives.
    for (BigInteger v : new BigInteger[] {BigInteger.ZERO, BigInteger.ONE,
        BigInteger.ONE.negate(), BigInteger.valueOf(Long.MIN_VALUE),
        patterned(1803, 9).negate(), allOnes(5).negate()}) {
      BigInteger mag = v.signum() < 0 ? v.negate() : v;
      String digits = BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(mag));
      String want = (v.signum() < 0 ? "-" : "") + mag.toString();
      check("b3i-show-int-" + v.bitLength(), digits.equals(mag.toString())
          && want.equals(v.toString()));
    }
    check("b3i-show-zero", BigNatOps.decimalStringFromMag(new long[0]).equals("0"));
    ok("b3i-show");
  }

  // ---------------- positive: pow/shift/reduce ----------------

  private static void powShift() {
    for (long b : new long[] {0L, 1L, 2L, 3L, -2L, 10L, 123456789L}) {
      for (int e = 0; e <= 12; e++) {
        BigInteger want = BigInteger.valueOf(b).pow(e);
        Fiber f = fiber();
        check("b3i-pow-" + b + "-" + e,
            BigNatOps.integerPowInt(f, conInteger(BigInteger.valueOf(b)), e,
                INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(f.r[0]).equals(want));
      }
    }
    BigInteger pb = BigInteger.valueOf(3);
    Fiber fp = fiber();
    check("b3i-pow-wide",
        BigNatOps.integerPowInt(fp, conInteger(pb), 200, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fp.r[0]).equals(pb.pow(200)));
    // powMod oracle (small and 64-limb shapes).
    BigInteger base = patterned(901, 2);
    BigInteger mod = patterned(903, 3);
    Fiber fm = fiber();
    check("b3i-powmod",
        BigNatOps.bigNatPowMod(fm, BigNatOps.fromBigInteger(base),
            BigNatOps.fromBigInteger(BigInteger.valueOf(65537)),
            BigNatOps.fromBigInteger(mod))
            && BigNatOps.toBigInteger((ByteArray) fm.r[0])
                .equals(base.modPow(BigInteger.valueOf(65537), mod)));
    Fiber fi = fiber();
    check("b3i-powmod-int",
        BigNatOps.integerPowMod(fi, conInteger(base),
            conInteger(BigInteger.valueOf(65537)), conInteger(mod),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fi.r[0]).equals(base.modPow(BigInteger.valueOf(65537), mod)));
    // Shifts with exact arithmetic-shift semantics (floor for negatives).
    List<BigInteger> svals = new ArrayList<>();
    for (int w : new int[] {1, 2, 3, 4, 8, 16, 32, 64}) {
      svals.add(patterned(905, w));
      svals.add(patterned(905, w).negate());
    }
    svals.add(BigInteger.ZERO);
    for (BigInteger v : svals) {
      for (long n : new long[] {0L, 1L, 7L, 63L, 64L, 65L, 127L, 1000L}) {
        Fiber fl = fiber();
        check("b3i-shiftl-" + v.bitLength() + "-" + n,
            BigNatOps.integerShiftL(fl, conInteger(v), n, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fl.r[0]).equals(v.shiftLeft((int) n)));
        Fiber fr = fiber();
        check("b3i-shiftr-" + v.bitLength() + "-" + n,
            BigNatOps.integerShiftR(fr, conInteger(v), n, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fr.r[0]).equals(v.shiftRight((int) n)));
      }
    }
    ok("b3i-pow-shift");
  }

  private static void reduce() {
    // Exact Ratio-style normalization (the bernoulli recurrence shape):
    // reduce(num, den) answers the divided pair with a positive denominator.
    int[] limbWidths = {1, 2, 3, 4, 5, 8, 12, 16, 24, 32, 48, 64};
    for (int w : limbWidths) {
      BigInteger n = patterned(951, w);
      BigInteger d = patterned(953, Math.max(1, w / 2 + 1));
      for (BigInteger x : new BigInteger[] {n, n.negate(), BigInteger.ZERO}) {
        for (BigInteger y : new BigInteger[] {d, d.negate()}) {
          // The fused entry keeps operand signs (no denominator
          // normalization): the pair is the exact divided magnitudes with
          // the input signs, bit-identical to the naive sequence.
          BigInteger g = x.gcd(y);
          BigInteger rn = x.divide(g);
          BigInteger rd = y.divide(g);
          Fiber f = fiber();
          check("b3i-reduce-" + w,
              BigNatOps.integerReduceFused(f, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f.r[0]).equals(rn)
                  && decodeInteger(f.r[1]).equals(rd));
        }
      }
    }
    ok("b3i-reduce");
  }

  // ---------------- negative ----------------

  private static void refusals() {
    Object one = new Con.W1(INFO_IS, 1L);
    Object zero = new Con.W1(INFO_IS, 0L);
    ByteArray bzero = new ByteArray(0);
    ByteArray bpos = BigNatOps.fromBigInteger(BigInteger.valueOf(42));
    // Zero divisors decline with registers untouched (never raise here).
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    check("b3i-refuse-quot-zero", !BigNatOps.integerQuot(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-rem-zero", !BigNatOps.integerRem(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-div-zero", !BigNatOps.integerDiv(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-mod-zero", !BigNatOps.integerMod(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-qr-zero",
        !BigNatOps.integerQuotRem(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-dm-zero",
        !BigNatOps.integerDivMod(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-bquot-zero", !BigNatOps.bigNatQuot(f, bpos, bzero));
    check("b3i-refuse-brem-zero", !BigNatOps.bigNatRem(f, bpos, bzero));
    check("b3i-refuse-bqr-zero", !BigNatOps.bigNatQuotRem(f, bpos, bzero));
    check("b3i-refuse-remword-zero", !BigNatOps.bigNatRemWord(f, bpos, 0L));
    check("b3i-refuse-quotword-zero", !BigNatOps.bigNatQuotWord(f, bpos, 0L));
    check("b3i-refuse-qrword-zero", !BigNatOps.bigNatQuotRemWord(f, bpos, 0L));
    check("b3i-refuse-powmod-zero", !BigNatOps.bigNatPowMod(f,
        new ByteArray(8), new ByteArray(8), new ByteArray(0)));
    check("b3i-refuse-ipowmod-zero", !BigNatOps.integerPowMod(f, one, one, zero,
        INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    ok("b3i-refuse-divzero-all");
    // The quotRemMag engine contract: a zero divisor throws
    // ArithmeticException deterministically (fail-closed, never silent).
    boolean threwEmpty = false;
    try {
      BigNatOps.quotRemMag(new long[] {1L}, 1, new long[0], 0);
    } catch (ArithmeticException e) {
      threwEmpty = "quotRemMag: zero divisor".equals(e.getMessage());
    }
    check("b3i-refuse-engine-empty", threwEmpty);
    boolean threwZero = false;
    try {
      BigNatOps.quotRemMag(new long[] {1L}, 1, new long[] {0L}, 1);
    } catch (ArithmeticException e) {
      threwZero = "quotRemMag: zero divisor".equals(e.getMessage());
    }
    check("b3i-refuse-engine-zero", threwZero);
    ok("b3i-refuse-engine-throws");
    // Null operands and unevaluated thunks decline without forcing.
    check("b3i-refuse-null-add", !BigNatOps.integerAdd(f, null, one, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-null-mul", !BigNatOps.integerMul(f, one, null, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-null-qr",
        !BigNatOps.integerQuotRem(f, null, null, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-null-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    check("b3i-refuse-thunk-add",
        !BigNatOps.integerAdd(f, unevaluatedThunk(), one, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-thunk-gcd",
        IntegerFastOps.evalGcdOrNull(fiber(), unevaluatedThunk(), one,
            INFO_IS, INFO_IP, INFO_IN) == null);
    check("b3i-refuse-thunk-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    ok("b3i-refuse-null-all");
    // Malformed: zero-magnitude IP, wrong tag, ragged high-zero backing.
    Object zeroMag = new Con.R1(INFO_IP, new ByteArray(0));
    Object badTag = new Con.W1(Info.constructor("XX", 9, new byte[] {Abi.REP_INT}), 4L);
    Object ragged = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {5L, 0L}, 16));
    for (Object bad : new Object[] {zeroMag, badTag}) {
      Fiber g = fiber();
      g.r[0] = SENTINEL_R;
      check("b3i-refuse-malformed-add",
          !BigNatOps.integerAdd(g, bad, one, INFO_IS, INFO_IP, INFO_IN));
      check("b3i-refuse-malformed-regs", g.r[0] == SENTINEL_R);
      check("b3i-refuse-malformed-gcd",
          IntegerFastOps.evalGcdOrNull(fiber(), bad, one, INFO_IS, INFO_IP, INFO_IN) == null);
      check("b3i-refuse-malformed-bin",
          IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.ADD, bad, one,
              INFO_IS, INFO_IP, INFO_IN) == null);
    }
    // Ragged trailing-zero backings are tolerated (canonicalized downstream).
    Fiber h = fiber();
    check("b3i-ragged-tolerated",
        BigNatOps.integerAdd(h, ragged, one, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(h.r[0]).equals(BigInteger.valueOf(6)));
    ok("b3i-refuse-malformed-all");
    // Raw-level borrow refusal: a < b declines with registers untouched.
    Fiber u = fiber();
    u.r[0] = SENTINEL_R;
    check("b3i-refuse-rawsub",
        !BigNatOps.bigNatSubUnsafe(u, rawLimbs(1, 1L), rawLimbs(2, 5L, 7L)));
    check("b3i-refuse-rawsub-regs", u.r[0] == SENTINEL_R);
    // Negative and huge shifts decline; negative/out-of-range indices decline.
    Fiber s = fiber();
    s.r[0] = SENTINEL_R;
    s.r[1] = SENTINEL_R2;
    check("b3i-refuse-neg-shiftL",
        !BigNatOps.integerShiftL(s, one, -1L, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-neg-shiftR",
        !BigNatOps.integerShiftR(s, one, -64L, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-huge-shift",
        !BigNatOps.integerShiftL(s, one, 65537L, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-huge-shiftR",
        !BigNatOps.integerShiftR(s, one, Long.MAX_VALUE, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-shift-regs", s.r[0] == SENTINEL_R);
    Fiber ix = fiber();
    check("b3i-refuse-neg-index", !BigNatOps.bigNatIndex(ix, bpos, -1L));
    check("b3i-refuse-big-index", !BigNatOps.bigNatIndex(ix, bpos, 100L));
    // Negative/huge exponents and zero moduli decline.
    check("b3i-refuse-neg-pow",
        !BigNatOps.integerPowInt(s, one, -2L, INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-huge-pow",
        !BigNatOps.integerPowInt(s, one, (long) Integer.MAX_VALUE + 1L,
            INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-neg-pow-regs", s.r[0] == SENTINEL_R && s.r[1] == SENTINEL_R2);
    check("b3i-refuse-negexp-powmod",
        !BigNatOps.integerPowMod(s, one, new Con.W1(INFO_IS, -1L), one,
            INFO_IS, INFO_IP, INFO_IN));
    // Fast-path division entries decline on zero divisors (divZeroError runs).
    Fiber fd = fiber();
    fd.r[0] = SENTINEL_R;
    fd.r[1] = SENTINEL_R2;
    check("b3i-refuse-fast-bin",
        IntegerFastOps.evalBinaryOrNull(fd, IntegerFastOps.QUOT, one, zero,
            INFO_IS, INFO_IP, INFO_IN) == null);
    check("b3i-refuse-fast-pair",
        !IntegerFastOps.evalPairToScratch(fd, IntegerFastOps.DIV_MOD, one, zero,
            INFO_IS, INFO_IP, INFO_IN));
    check("b3i-refuse-fast-regs", fd.r[0] == SENTINEL_R && fd.r[1] == SENTINEL_R2);
    ok("b3i-refuse-negative-all");
    ok("b3i-refusals");
  }

  public static void main(String[] args) throws Exception {
    c2Budget();
    allocAdd1();
    allocMul1();
    allocGcd34();
    addSub();
    rawAddSub();
    mul();
    sqr();
    divmod();
    gcd();
    integerFastOps();
    show();
    powShift();
    reduce();
    refusals();
    if (failures != 0) {
      System.out.println("PerfBignatIntegerB3Check: " + failures + " FAILURES");
      System.exit(1);
    }
    System.out.println("PerfBignatIntegerB3Check: all checks passed");
  }
}
