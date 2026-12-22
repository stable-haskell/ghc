// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;
import java.util.Random;

/**
 * Composition triad for the chained wide lanes
 * {@link BigNatOps#evalTwoProductsOrNull} (leg 1: raw signed products
 * plus bias, producing a canonical two-limb {@code IP}) feeding
 * {@link BigNatOps#evalPositiveWideMulAddOrNull} (leg 2: settled
 * two-limb factors plus a non-negative addend of at most four limbs).
 * This pins the shape the measured profile actually
 * exercises (1279 of 1280 leg-1 results canonical positive two-limb,
 * every one taken by the leg-2 lane, both VMs, both seeds): leg 1
 * and leg 2 are differentially checked against a {@link BigInteger}
 * oracle for value, canonical shape, input immutability, and the
 * exact sequential charge of each leg; declines at either stage
 * (signed-128 overflow, {@code IN}/padded/over-wide intermediate,
 * null descriptors) must leave registers, fuel, direct ledger, and
 * the allocation counter untouched so the caller falls back before
 * any effect. The seeded sweep uses generic values only; no
 * workload constants appear anywhere in this check.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.BigNatWideChainCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class BigNatWideChainCheck {
  private BigNatWideChainCheck() {}

  private static int passed = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("BigNatWideChainCheck: " + name);
    }
    passed++;
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg + " (" + passed + ")");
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

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Con isCon(long v) {
    return new Con.W1(INFO_IS, v);
  }

  /** Wide IP/IN carrier over trimmed little-endian limbs. */
  private static Con carrier(int sign, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(Arrays.copyOf(limbs, limbs.length), limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /** Raw possibly-untrimmed carrier, for non-canonical-input pins. */
  private static Con rawCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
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
    throw new AssertionError("BigNatWideChainCheck: undecodable con");
  }

  private static long[] snapshot(Object carrierObj) {
    Con c = BigNatOps.unwrapEvaluatedCon(carrierObj);
    if (!(c instanceof Con.R1 r) || !(r.r0 instanceof ByteArray ba)) {
      return null;
    }
    long[] w = ba.wordsIfUnpinned();
    return w == null ? null : Arrays.copyOf(w, w.length);
  }

  private static ByteArray backing(Con c) {
    check("backing-r1", c instanceof Con.R1 && ((Con.R1) c).r0 instanceof ByteArray);
    return (ByteArray) ((Con.R1) c).r0;
  }

  /** Sequential MUL MUL ADD ADD charge of leg 1 on a reset counter. */
  private static long sequentialLeg1Charge(Fiber seq, Con a1, Con b1, Con a2, Con b2, Con bias) {
    AllocationCounterOps.setCurrent(seq, 0L);
    Con p1 = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.MUL, a1, b1, INFO_IS, INFO_IP, INFO_IN);
    Con p2 = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.MUL, a2, b2, INFO_IS, INFO_IP, INFO_IN);
    check("seq-leg1-muls", p1 != null && p2 != null);
    Con s = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.ADD, p2, p1, INFO_IS, INFO_IP, INFO_IN);
    check("seq-leg1-add", s != null);
    Con r = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.ADD, s, bias, INFO_IS, INFO_IP, INFO_IN);
    check("seq-leg1-bias-add", r != null);
    return AllocationCounterOps.readCurrent(seq);
  }

  /** Sequential MUL then ADD charge of leg 2 on a reset counter. */
  private static long sequentialLeg2Charge(Fiber seq, Con a, Con b, Con c) {
    AllocationCounterOps.setCurrent(seq, 0L);
    Con p = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.MUL, a, b, INFO_IS, INFO_IP, INFO_IN);
    check("seq-leg2-mul", p != null);
    Con r = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.ADD, p, c, INFO_IS, INFO_IP, INFO_IN);
    check("seq-leg2-add", r != null);
    return AllocationCounterOps.readCurrent(seq);
  }

  /**
   * One chained round: leg 1 must land a canonical positive two-limb
   * IP with the exact sequential leg-1 charge; leg 2 over two such
   * intermediates plus addend {@code c} must match the oracle value
   * and the exact sequential leg-2 charge, leaving both
   * intermediates bit-identical and unaliased by the result.
   */
  private static void chainRound(String tag, Random rng, Con c, BigInteger cVal) {
    Fiber packFiber = fiber();
    long x1 = (rng.nextLong() >>> 1) | (1L << 62);
    long x2 = (rng.nextLong() >>> 1) | (1L << 62);
    long y1 = (rng.nextLong() >>> 30) | (1L << 32);
    long y2 = (rng.nextLong() >>> 30) | (1L << 32);
    long bias = rng.nextLong() >>> 24;
    Con b1 = isCon(y1);
    Con b2 = isCon(y2);
    Con biasCon = isCon(bias);
    BigInteger want1 = BigInteger.valueOf(x1).multiply(BigInteger.valueOf(y1))
        .add(BigInteger.valueOf(x2).multiply(BigInteger.valueOf(y2)))
        .add(BigInteger.valueOf(bias));
    // Fixture pin: the seeded ranges force a canonical wide2 result.
    check(tag + "-fixture-wide2",
        want1.compareTo(BigInteger.ONE.shiftLeft(94)) >= 0
            && want1.compareTo(BigInteger.ONE.shiftLeft(128)) < 0);

    Fiber f = fiber();
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    Con mid1 = BigNatOps.evalTwoProductsOrNull(
        f, x1, b1, x2, b2, biasCon, INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-leg1-hit", mid1 != null);
    check(tag + "-leg1-epilogue-untouched",
        f.r[0] == sentinel && f.fuel == fuel && f.jvmDirectCharge == direct);
    check(tag + "-leg1-val", decodeInteger(mid1).equals(want1));
    check(tag + "-leg1-ip", mid1.info == INFO_IP);
    check(tag + "-leg1-wide2", backing(mid1).length() == 16);
    long leg1Charge = AllocationCounterOps.readCurrent(f);
    Con sx1 = BigNatOps.packInteger(packFiber, BigInteger.valueOf(x1), INFO_IS, INFO_IP, INFO_IN);
    Con sx2 = BigNatOps.packInteger(packFiber, BigInteger.valueOf(x2), INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-leg1-charge",
        leg1Charge == sequentialLeg1Charge(fiber(), sx1, b1, sx2, b2, biasCon));

    long x3 = (rng.nextLong() >>> 1) | (1L << 62);
    long x4 = (rng.nextLong() >>> 1) | (1L << 62);
    long y3 = (rng.nextLong() >>> 30) | (1L << 32);
    long y4 = (rng.nextLong() >>> 30) | (1L << 32);
    long bias2 = rng.nextLong() >>> 24;
    BigInteger want2 = BigInteger.valueOf(x3).multiply(BigInteger.valueOf(y3))
        .add(BigInteger.valueOf(x4).multiply(BigInteger.valueOf(y4)))
        .add(BigInteger.valueOf(bias2));
    check(tag + "-fixture-wide2-b",
        want2.compareTo(BigInteger.ONE.shiftLeft(94)) >= 0
            && want2.compareTo(BigInteger.ONE.shiftLeft(128)) < 0);
    Con mid2 = BigNatOps.evalTwoProductsOrNull(
        fiber(), x3, isCon(y3), x4, isCon(y4), isCon(bias2), INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-leg1b-hit-wide2",
        mid2 != null && mid2.info == INFO_IP && backing(mid2).length() == 16);
    check(tag + "-leg1b-val", decodeInteger(mid2).equals(want2));

    long[] mid1Before = snapshot(mid1);
    long[] mid2Before = snapshot(mid2);
    long[] cBefore = snapshot(c);
    BigInteger want = want1.multiply(want2).add(cVal);
    Fiber f2 = fiber();
    AllocationCounterOps.setCurrent(f2, 0L);
    f2.r[0] = sentinel;
    long fuel2 = f2.fuel;
    long direct2 = f2.jvmDirectCharge;
    Con got = BigNatOps.evalPositiveWideMulAddOrNull(
        f2, mid1, mid2, c, INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-leg2-hit", got != null);
    check(tag + "-leg2-epilogue-untouched",
        f2.r[0] == sentinel && f2.fuel == fuel2 && f2.jvmDirectCharge == direct2);
    check(tag + "-leg2-val", decodeInteger(got).equals(want));
    check(tag + "-leg2-charge",
        AllocationCounterOps.readCurrent(f2)
            == sequentialLeg2Charge(fiber(), mid1, mid2, c));
    check(tag + "-mid1-untouched", Arrays.equals(mid1Before, snapshot(mid1)));
    check(tag + "-mid2-untouched", Arrays.equals(mid2Before, snapshot(mid2)));
    check(tag + "-addend-untouched", Arrays.equals(cBefore, snapshot(c)));
    if (got instanceof Con.R1) {
      long[] resultWords = backing(got).wordsIfUnpinned();
      if (resultWords != null) {
        check(tag + "-no-intermediate-alias",
            resultWords != backing(mid1).wordsIfUnpinned()
                && resultWords != backing(mid2).wordsIfUnpinned());
      }
    }
  }

  private static Con addendFor(Random rng, int eff) {
    if (eff == 0) {
      return isCon(0L);
    }
    long[] limbs = new long[eff];
    for (int i = 0; i < eff; i++) {
      limbs[i] = rng.nextLong();
    }
    limbs[eff - 1] = limbs[eff - 1] != 0L ? limbs[eff - 1] : -1L;
    if (eff == 1) {
      // Canonical one-limb IP: magnitude at or above 2^63.
      limbs[0] |= Long.MIN_VALUE;
    }
    return carrier(1, limbs);
  }

  private static BigInteger magOf(long... limbs) {
    BigInteger mag = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      mag = mag.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(limbs[i])));
    }
    return mag;
  }

  /** Positive: seeded chain rounds across every addend width 0..4. */
  private static void positiveChain() {
    Random rng = new Random(20261223L);
    for (int round = 0; round < 128; round++) {
      int eff = round % 5;
      Con c;
      BigInteger cVal;
      if (round % 7 == 3) {
        long v = rng.nextLong() >>> 1;
        c = isCon(v);
        cVal = BigInteger.valueOf(v);
      } else {
        c = addendFor(rng, eff);
        cVal = eff == 0 ? BigInteger.ZERO : magOf(topLimbs(c, eff));
      }
      chainRound("pos-" + round + "-eff" + eff, rng, c, cVal);
    }
    ok("wide-chain-positive");
  }

  /** Limbs of a carrier addend as built by {@link #addendFor}. */
  private static long[] topLimbs(Con c, int eff) {
    long[] snap = snapshot(c);
    check("addend-snapshot", snap != null && snap.length >= eff);
    return Arrays.copyOf(snap, eff);
  }

  /**
   * Regression shape pin: (2^63-1)^2 + (2^63-1) through leg 1 is a
   * canonical two-limb IP; squared through leg 2 with the all-ones
   * four-limb addend it carries out to a fifth limb. This is the
   * exact intermediate-escape shape (wide2 result consumed by the
   * wide mul-add lane) counted 1279/1280 per seed per VM in the
   * measured profile; any future fused lane must reproduce its
   * value, shape, and charge bit-for-bit.
   */
  private static void regressionShape() {
    long m = Long.MAX_VALUE;
    BigInteger bm = BigInteger.valueOf(m);
    BigInteger wantMid = bm.multiply(bm).add(bm);
    Con mid = BigNatOps.evalTwoProductsOrNull(
        fiber(), m, isCon(m), 0L, isCon(0L), isCon(m), INFO_IS, INFO_IP, INFO_IN);
    check("reg-mid-hit", mid != null);
    check("reg-mid-wide2", mid.info == INFO_IP && backing(mid).length() == 16);
    check("reg-mid-val", decodeInteger(mid).equals(wantMid));
    Con maxAddend = carrier(1, -1L, -1L, -1L, -1L);
    Con got = BigNatOps.evalPositiveWideMulAddOrNull(
        fiber(), mid, mid, maxAddend, INFO_IS, INFO_IP, INFO_IN);
    check("reg-leg2-hit", got != null);
    check("reg-carry5-val",
        decodeInteger(got).equals(wantMid.multiply(wantMid)
            .add(BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE))));
    check("reg-carry5-len", backing(got).length() == 40);
    ok("wide-chain-regression");
  }

  private static void declineLeg1(String tag, Fiber f, long x1, Object b1,
      long x2, Object b2, Object bias, Info is, Info ip, Info in) {
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    Con got = BigNatOps.evalTwoProductsOrNull(f, x1, b1, x2, b2, bias, is, ip, in);
    check(tag + "-declines", got == null);
    check(tag + "-untouched",
        f.r[0] == sentinel && f.fuel == fuel && f.jvmDirectCharge == direct
            && AllocationCounterOps.readCurrent(f) == 0L);
  }

  private static void declineLeg2(String tag, Object a, Object b, Object c) {
    Fiber f = fiber();
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    Con got = BigNatOps.evalPositiveWideMulAddOrNull(f, a, b, c, INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-declines", got == null);
    check(tag + "-untouched",
        f.r[0] == sentinel && f.fuel == fuel && f.jvmDirectCharge == direct
            && AllocationCounterOps.readCurrent(f) == 0L);
  }

  /** Negative: every stage-boundary doubt declines before any effect. */
  private static void negativeDeclines() {
    // Leg 1 signed-128 overflow: MIN*MIN + MIN*MIN = 2^127.
    declineLeg1("neg-leg1-overflow", fiber(),
        Long.MIN_VALUE, isCon(Long.MIN_VALUE),
        Long.MIN_VALUE, isCon(Long.MIN_VALUE), isCon(0L), INFO_IS, INFO_IP, INFO_IN);
    // Leg 1 null descriptor declines before operands are read.
    declineLeg1("neg-leg1-null-info", fiber(),
        3L, isCon(4L), 5L, isCon(6L), isCon(7L), null, INFO_IP, INFO_IN);
    Con good = carrier(1, 7L, 1L);
    Con goodWide = carrier(1, -1L, -1L);
    Con addend = carrier(1, 5L, 9L, 13L, 17L);
    // Leg 2 over an IN intermediate (leg-1 negative results decline).
    declineLeg2("neg-leg2-in-factor", carrier(-1, 7L, 1L), goodWide, addend);
    // Leg 2 over a padded two-limb intermediate (zero top limb).
    declineLeg2("neg-leg2-padded-factor", rawCarrier(1, -1L, 0L), goodWide, addend);
    // Leg 2 over an over-wide three-limb factor.
    declineLeg2("neg-leg2-wide-factor", carrier(1, 1L, 0L, 1L), good, addend);
    // Leg 2 over a one-limb non-canonical IP factor (below 2^63).
    declineLeg2("neg-leg2-noncanon-factor", carrier(1, 5L), goodWide, addend);
    ok("wide-chain-negative");
  }

  /**
   * Exact sequential charge of leg1 + identity mod + leg2 on one counter.
   * Precondition: a multi-limb modulus, where the sequential identity
   * remainder returns the dividend object uncharged; a one-limb modulus
   * boxes instead (see the regression in {@link #negativeFused()}).
   */
  private static long sequentialFusedCharge(Fiber seq, long x1, Con b1, long x2, Con b2,
      Con bias, Con modulus, Con other, Con addend) {
    AllocationCounterOps.setCurrent(seq, 0L);
    Con mid = BigNatOps.evalTwoProductsOrNull(
        seq, x1, b1, x2, b2, bias, INFO_IS, INFO_IP, INFO_IN);
    check("seq-fused-leg1", mid != null);
    long afterLeg1 = AllocationCounterOps.readCurrent(seq);
    Con modded = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.MOD, mid, modulus, INFO_IS, INFO_IP, INFO_IN);
    check("seq-fused-mod-identity", modded == mid);
    check("seq-fused-mod-charge0", AllocationCounterOps.readCurrent(seq) == afterLeg1);
    Con p = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.MUL, mid, other, INFO_IS, INFO_IP, INFO_IN);
    check("seq-fused-mul", p != null);
    Con r = IntegerFastOps.evalBinaryOrNull(
        seq, IntegerFastOps.ADD, p, addend, INFO_IS, INFO_IP, INFO_IN);
    check("seq-fused-add", r != null);
    return AllocationCounterOps.readCurrent(seq);
  }

  /** One fused round: leg-1 registers through identity mod into leg 2. */
  private static void fusedRound(String tag, Random rng, Con c, BigInteger cVal, Con modulus) {
    long x1 = (rng.nextLong() >>> 1) | (1L << 62);
    long x2 = (rng.nextLong() >>> 1) | (1L << 62);
    long y1 = (rng.nextLong() >>> 30) | (1L << 32);
    long y2 = (rng.nextLong() >>> 30) | (1L << 32);
    long bias = rng.nextLong() >>> 24;
    Con b1 = isCon(y1);
    Con b2 = isCon(y2);
    Con biasCon = isCon(bias);
    BigInteger want1 = BigInteger.valueOf(x1).multiply(BigInteger.valueOf(y1))
        .add(BigInteger.valueOf(x2).multiply(BigInteger.valueOf(y2)))
        .add(BigInteger.valueOf(bias));
    check(tag + "-fixture-wide2",
        want1.compareTo(BigInteger.ONE.shiftLeft(94)) >= 0
            && want1.compareTo(BigInteger.ONE.shiftLeft(128)) < 0);
    long x3 = (rng.nextLong() >>> 1) | (1L << 62);
    long x4 = (rng.nextLong() >>> 1) | (1L << 62);
    long y3 = (rng.nextLong() >>> 30) | (1L << 32);
    long y4 = (rng.nextLong() >>> 30) | (1L << 32);
    long bias2 = rng.nextLong() >>> 24;
    BigInteger wantOther = BigInteger.valueOf(x3).multiply(BigInteger.valueOf(y3))
        .add(BigInteger.valueOf(x4).multiply(BigInteger.valueOf(y4)))
        .add(BigInteger.valueOf(bias2));
    Con other = BigNatOps.evalTwoProductsOrNull(
        fiber(), x3, isCon(y3), x4, isCon(y4), isCon(bias2), INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-other-wide2",
        other != null && other.info == INFO_IP && backing(other).length() == 16);
    Fiber f = fiber();
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    Con got = BigNatOps.evalTwoProductsModWideMulAddOrNull(
        f, x1, b1, x2, b2, biasCon, other, c, modulus, INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-hit", got != null);
    check(tag + "-untouched-epilogue",
        f.r[0] == sentinel && f.fuel == fuel && f.jvmDirectCharge == direct);
    check(tag + "-val", decodeInteger(got).equals(want1.multiply(wantOther).add(cVal)));
    check(tag + "-charge",
        AllocationCounterOps.readCurrent(f)
            == sequentialFusedCharge(fiber(), x1, b1, x2, b2, biasCon, modulus, other, c));
  }

  /** Positive: seeded fused rounds over addend widths and modulus widths. */
  private static void positiveFused() {
    Random rng = new Random(20261224L);
    for (int round = 0; round < 64; round++) {
      int eff = round % 5;
      Con c;
      BigInteger cVal;
      if (round % 7 == 3) {
        long v = rng.nextLong() >>> 1;
        c = isCon(v);
        cVal = BigInteger.valueOf(v);
      } else {
        c = addendFor(rng, eff);
        cVal = eff == 0 ? BigInteger.ZERO : magOf(topLimbs(c, eff));
      }
      Con modulus;
      if (round % 3 == 0) {
        modulus = carrier(1, 0L, 0L, 1L);
      } else if (round % 3 == 1) {
        modulus = carrier(1, 0L, 0L, 0L, 1L);
      } else {
        // Two-limb modulus above every seeded leg-1 value (< 2^128):
        // (2^64-1, 2^64-1) is the largest canonical two-limb IP.
        modulus = carrier(1, -1L, -1L);
      }
      fusedRound("fpos-" + round + "-eff" + eff, rng, c, cVal, modulus);
    }
    ok("wide-chain-fused-positive");
  }

  /** Regression: the measured escape shape through the fused entry. */
  private static void regressionFused() {
    long m = Long.MAX_VALUE;
    BigInteger bm = BigInteger.valueOf(m);
    BigInteger wantMid = bm.multiply(bm).add(bm);
    Con mid = BigNatOps.evalTwoProductsOrNull(
        fiber(), m, isCon(m), 0L, isCon(0L), isCon(m), INFO_IS, INFO_IP, INFO_IN);
    check("freg-mid-wide2", mid != null && backing(mid).length() == 16);
    Con maxAddend = carrier(1, -1L, -1L, -1L, -1L);
    Con modulus = carrier(1, 0L, 0L, 1L);
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 0L);
    Con got = BigNatOps.evalTwoProductsModWideMulAddOrNull(
        f, m, isCon(m), 0L, isCon(0L), isCon(m), mid, maxAddend, modulus,
        INFO_IS, INFO_IP, INFO_IN);
    check("freg-hit", got != null);
    check("freg-val", decodeInteger(got).equals(wantMid.multiply(wantMid)
        .add(BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE))));
    check("freg-len40", backing(got).length() == 40);
    check("freg-charge", AllocationCounterOps.readCurrent(f)
        == sequentialFusedCharge(fiber(), m, isCon(m), 0L, isCon(0L), isCon(m),
            modulus, mid, maxAddend));
    ok("wide-chain-fused-regression");
  }

  /** Pinned carrier (no unpinned words view; reads must fall back). */
  private static Con pinnedCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3, true);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /**
   * Over-capacity carrier: logical {@code limbs} with one garbage word
   * physically beyond the effective length (drifting backing). Reads
   * bounded by the effective limb count must ignore the extra word.
   */
  private static Con driftCarrier(int sign, long garbage, long... limbs) {
    long[] w = Arrays.copyOf(limbs, limbs.length + 1);
    w[limbs.length] = garbage;
    ByteArray ba = ByteArray.wrapWords(w, limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /** One deterministic fused round against explicit BigInteger values. */
  private static void fusedDeterministic(String tag, long x1, Con b1, long x2, Con b2,
      Con bias, Con other, BigInteger otherVal, Con addend, BigInteger addendVal,
      Con modulus, BigInteger want1) {
    check(tag + "-fixture-ip1",
        want1.compareTo(BigInteger.ONE.shiftLeft(63)) >= 0
            && want1.compareTo(BigInteger.ONE.shiftLeft(128)) < 0);
    Fiber f = fiber();
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    long[] otherBefore = snapshot(other);
    long[] addendBefore = snapshot(addend);
    Con got = BigNatOps.evalTwoProductsModWideMulAddOrNull(
        f, x1, b1, x2, b2, bias, other, addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    check(tag + "-hit", got != null);
    check(tag + "-untouched-epilogue",
        f.r[0] == sentinel && f.fuel == fuel && f.jvmDirectCharge == direct);
    check(tag + "-val", decodeInteger(got).equals(want1.multiply(otherVal).add(addendVal)));
    check(tag + "-charge", AllocationCounterOps.readCurrent(f)
        == sequentialFusedCharge(fiber(), x1, b1, x2, b2, bias, modulus, other, addend));
    if (otherBefore != null) {
      check(tag + "-other-untouched", Arrays.equals(otherBefore, snapshot(other)));
    }
    if (addendBefore != null) {
      check(tag + "-addend-untouched", Arrays.equals(addendBefore, snapshot(addend)));
    }
  }

  /**
   * Boundary positives the seeded sweeps cannot reach: one-limb leg-1
   * factor against a multi-limb modulus (seeded values are always
   * two-limb; a one-limb modulus is the negative regression in
   * {@link #negativeFused()}), modulus exactly one above the leg-1
   * value, one-limb IP and one-limb IN biases, negative leg-1
   * products, pinned carriers (no words view), over-capacity
   * drifting carriers, and the 1024-limb modulus bound.
   */
  private static void boundaryFused() {
    long m = Long.MAX_VALUE;
    BigInteger bm = BigInteger.valueOf(m);
    BigInteger midVal = bm.multiply(bm).add(bm);
    Con otherWide = carrier(1, -1L, -1L);
    BigInteger otherWideVal = BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE);
    Con mod3 = carrier(1, 0L, 0L, 1L);
    // One-limb leg-1 factor: v == 2^63 exactly, multi-limb modulus
    // 2^64 (the one-limb-modulus shape is the negative regression in
    // negativeFused: its sequential identity remainder is boxed).
    fusedDeterministic("fbnd-one-limb-factor", 1L << 62, isCon(2L), 0L, isCon(0L), isCon(0L),
        otherWide, otherWideVal, isCon(0L), BigInteger.ZERO,
        carrier(1, 0L, 1L), BigInteger.ONE.shiftLeft(63));
    // Modulus exactly v+1 (two-limb boundary hi == m1, lo == m0 - 1).
    Con midPlus1 = BigNatOps.packInteger(fiber(), midVal.add(BigInteger.ONE),
        INFO_IS, INFO_IP, INFO_IN);
    Con maxAddend = carrier(1, -1L, -1L, -1L, -1L);
    BigInteger maxAddendVal = BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE);
    fusedDeterministic("fbnd-mod-plus1", m, isCon(m), 0L, isCon(0L), isCon(m),
        otherWide, otherWideVal, maxAddend, maxAddendVal, midPlus1, midVal);
    // One-limb IP bias (2^63) and one-limb IN bias (-(2^64 - 1)).
    fusedDeterministic("fbnd-bias-ip", m, isCon(m), 0L, isCon(0L),
        carrier(1, Long.MIN_VALUE), otherWide, otherWideVal, isCon(7L),
        BigInteger.valueOf(7L), mod3,
        bm.multiply(bm).add(BigInteger.ONE.shiftLeft(63)));
    fusedDeterministic("fbnd-bias-in", m, isCon(m), 0L, isCon(0L),
        carrier(-1, -1L), otherWide, otherWideVal, isCon(7L),
        BigInteger.valueOf(7L), mod3,
        bm.multiply(bm).subtract(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
    // Negative leg-1 products whose sum stays a canonical IP.
    BigInteger negWant1 = BigInteger.valueOf(-(1L << 62))
        .multiply(BigInteger.valueOf(1L << 33))
        .add(bm.multiply(BigInteger.valueOf(1L << 33)));
    fusedDeterministic("fbnd-neg-products", -(1L << 62), isCon(1L << 33),
        m, isCon(1L << 33), isCon(0L), otherWide, otherWideVal, isCon(0L),
        BigInteger.ZERO, mod3, negWant1);
    // Pinned other/modulus and drifting addend (garbage beyond eff).
    fusedDeterministic("fbnd-pinned-drift", m, isCon(m), 0L, isCon(0L), isCon(m),
        pinnedCarrier(1, -1L, -1L), otherWideVal,
        driftCarrier(1, 0x0123456789ABCDEFL, 5L, 9L, 13L, 17L),
        magOf(5L, 9L, 13L, 17L), pinnedCarrier(1, 0L, 0L, 1L), midVal);
    // Modulus at the 1024-limb bound: identity by width alone.
    long[] wideMod = new long[1024];
    wideMod[1023] = 1L;
    fusedDeterministic("fbnd-mod-1024", m, isCon(m), 0L, isCon(0L), isCon(m),
        otherWide, otherWideVal, isCon(0L), BigInteger.ZERO, carrier(1, wideMod), midVal);
    ok("wide-chain-fused-boundary");
  }

  private static void declineFused(String tag, long x1, Object b1, long x2, Object b2,
      Object bias, Object other, Object addend, Object modulus, Info is, Info ip, Info in) {
    Fiber f = fiber();
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    Con got = BigNatOps.evalTwoProductsModWideMulAddOrNull(
        f, x1, b1, x2, b2, bias, other, addend, modulus, is, ip, in);
    check(tag + "-declines", got == null);
    check(tag + "-untouched",
        f.r[0] == sentinel && f.fuel == fuel && f.jvmDirectCharge == direct
            && AllocationCounterOps.readCurrent(f) == 0L);
  }

  /** Negative: every fused-entry doubt declines before any effect. */
  private static void negativeFused() {
    Con other = carrier(1, -1L, -1L);
    Con addend = carrier(1, 5L, 9L, 13L, 17L);
    Con modulus = carrier(1, 0L, 0L, 1L);
    long m = Long.MAX_VALUE;
    // Non-identity: one-limb positive modulus far below the leg-1 value.
    declineFused("fneg-mod-too-small", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, isCon(7L), INFO_IS, INFO_IP, INFO_IN);
    // Zero divisor: decline (divZeroError stays on the fallback leg).
    declineFused("fneg-mod-zero", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, isCon(0L), INFO_IS, INFO_IP, INFO_IN);
    // Negative modulus (IN): floor mod is not the identity here.
    declineFused("fneg-mod-negative", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, carrier(-1, -1L, -1L, -1L), INFO_IS, INFO_IP, INFO_IN);
    // Non-canonical modulus: padded top limb / one-limb IP below 2^63.
    declineFused("fneg-mod-padded", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, rawCarrier(1, -1L, 0L), INFO_IS, INFO_IP, INFO_IN);
    declineFused("fneg-mod-noncanon", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, carrier(1, 5L), INFO_IS, INFO_IP, INFO_IN);
    // Modulus exactly equal to the leg-1 value: v < m fails.
    Con equalModulus = BigNatOps.packInteger(fiber(),
        BigInteger.valueOf(m).multiply(BigInteger.valueOf(m)).add(BigInteger.valueOf(m)),
        INFO_IS, INFO_IP, INFO_IN);
    declineFused("fneg-mod-equal", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, equalModulus, INFO_IS, INFO_IP, INFO_IN);
    // Negative leg-1 result: hi < 0 declines.
    declineFused("fneg-leg1-negative", -m, isCon(m), 0L, isCon(0L), isCon(-m),
        other, addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    // Small IS leg-1 result: sequential wide lane declines it too.
    declineFused("fneg-leg1-is-result", 3L, isCon(4L), 5L, isCon(6L), isCon(7L),
        other, addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    // Signed-128 overflow in leg 1.
    declineFused("fneg-leg1-overflow", Long.MIN_VALUE, isCon(Long.MIN_VALUE),
        Long.MIN_VALUE, isCon(Long.MIN_VALUE), isCon(0L),
        other, addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    // Other factor not a canonical positive IP of at most two limbs.
    declineFused("fneg-other-in", m, isCon(m), 0L, isCon(0L), isCon(m),
        carrier(-1, -1L, -1L), addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    declineFused("fneg-other-wide3", m, isCon(m), 0L, isCon(0L), isCon(m),
        carrier(1, 1L, 0L, 1L), addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    // Addend over-wide.
    declineFused("fneg-addend-wide5", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, carrier(1, 1L, 2L, 3L, 4L, 5L), modulus, INFO_IS, INFO_IP, INFO_IN);
    // Null descriptor declines before operands are read.
    declineFused("fneg-null-info", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, modulus, null, INFO_IP, INFO_IN);
    // Positive IS modulus: below every admitted leg-1 value (>= 2^63).
    declineFused("fneg-mod-is", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, isCon(Long.MAX_VALUE), INFO_IS, INFO_IP, INFO_IN);
    // Ragged modulus backing (byte length not a limb multiple).
    declineFused("fneg-mod-ragged", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, new Con.R1(INFO_IP, new ByteArray(12)), INFO_IS, INFO_IP, INFO_IN);
    // Modulus one limb past the 1024 bound declines (bounded growth).
    long[] hugeMod = new long[1025];
    hugeMod[1024] = 1L;
    declineFused("fneg-mod-1025", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, carrier(1, hugeMod), INFO_IS, INFO_IP, INFO_IN);
    // Modulus exactly one below the leg-1 value (v > m).
    BigInteger midVal = BigInteger.valueOf(m).multiply(BigInteger.valueOf(m))
        .add(BigInteger.valueOf(m));
    Con midMinus1 = BigNatOps.packInteger(fiber(), midVal.subtract(BigInteger.ONE),
        INFO_IS, INFO_IP, INFO_IN);
    declineFused("fneg-mod-below", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, midMinus1, INFO_IS, INFO_IP, INFO_IN);
    // One-limb factor equal to its one-limb modulus (v == m fails).
    declineFused("fneg-null-modulus", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, addend, null, INFO_IS, INFO_IP, INFO_IN);
    declineFused("fneg-one-limb-equal-mod", 1L << 62, isCon(2L), 0L, isCon(0L), isCon(0L),
        other, addend, carrier(1, Long.MIN_VALUE), INFO_IS, INFO_IP, INFO_IN);
    // Regression: one-limb factor strictly below a one-limb modulus
    // (v == 2^63 < m == 2^63 + 1) is a sequential identity remainder,
    // but the single-word MOD lane boxes it: fresh object, +48 charge.
    // The fused lane must decline uncharged (multi-limb moduli only).
    {
      Con oneLimbModulus = carrier(1, Long.MIN_VALUE | 1L);
      Fiber seq = fiber();
      AllocationCounterOps.setCurrent(seq, 0L);
      Con mid = BigNatOps.evalTwoProductsOrNull(
          seq, 1L << 62, isCon(2L), 0L, isCon(0L), isCon(0L), INFO_IS, INFO_IP, INFO_IN);
      check("fneg-one-limb-mod-mid", mid != null && backing(mid).length() == 8
          && decodeInteger(mid).equals(BigInteger.ONE.shiftLeft(63)));
      long afterLeg1 = AllocationCounterOps.readCurrent(seq);
      Con modded = IntegerFastOps.evalBinaryOrNull(
          seq, IntegerFastOps.MOD, mid, oneLimbModulus, INFO_IS, INFO_IP, INFO_IN);
      check("fneg-one-limb-mod-seq-value", modded != null
          && decodeInteger(modded).equals(BigInteger.ONE.shiftLeft(63)));
      check("fneg-one-limb-mod-seq-boxed", modded != mid);
      check("fneg-one-limb-mod-seq-charge",
          AllocationCounterOps.readCurrent(seq) == afterLeg1 - 48L
              && AllocationCounterOps.readCurrent(seq) < afterLeg1);
      declineFused("fneg-one-limb-mod", 1L << 62, isCon(2L), 0L, isCon(0L), isCon(0L),
          other, addend, oneLimbModulus, INFO_IS, INFO_IP, INFO_IN);
    }
    // Zero leg-1 result declines (wide lane requires a positive IP).
    declineFused("fneg-leg1-zero", 0L, isCon(4L), 0L, isCon(6L), isCon(0L),
        other, addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    // Non-canonical one-limb IP bias (magnitude below 2^63) declines.
    declineFused("fneg-bias-noncanon", m, isCon(m), 0L, isCon(0L), carrier(1, 5L),
        other, addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    // Other factor as IS, and negative addends, decline.
    declineFused("fneg-other-is", m, isCon(m), 0L, isCon(0L), isCon(m),
        isCon(5L), addend, modulus, INFO_IS, INFO_IP, INFO_IN);
    declineFused("fneg-addend-in", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, carrier(-1, 5L, 9L), modulus, INFO_IS, INFO_IP, INFO_IN);
    declineFused("fneg-addend-neg-is", m, isCon(m), 0L, isCon(0L), isCon(m),
        other, isCon(-3L), modulus, INFO_IS, INFO_IP, INFO_IN);
    ok("wide-chain-fused-negative");
  }

  // A seven-operation trial used to bypass three tail transfers.
  // At fuel 8 the last transfer must bounce through the ordinary path.
  private static void transferBudget() {
    long m = Long.MAX_VALUE;
    Con other = carrier(1, 0L, 1L);
    Con modulus = carrier(1, 0L, 0L, 1L);
    Con zero = isCon(0L);
    for (long initial : new long[] {8, -1, 0, 7, 9, 10, 11, 63, Long.MAX_VALUE}) {
      Fiber f = fiber();
      AllocationCounterOps.setCurrent(f, 0L);
      f.fuel = initial;
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = BigNatOps.tryTwoProductsModWideMulAddOrNull(
          f, m, isCon(m), 0L, zero, isCon(m), other, zero, modulus, INFO_IS, INFO_IP, INFO_IN);
      if (initial <= 10) {
        check("fuel-bounce-" + initial, got == null && f.fuel == initial
            && AllocationCounterOps.readCurrent(f) == 0L);
      } else {
        BigInteger bm = BigInteger.valueOf(m);
        check("fuel-hit-" + initial, got != null && f.fuel == initial - 10
            && decodeInteger(got).equals(bm.multiply(bm).add(bm).shiftLeft(64))
            && AllocationCounterOps.readCurrent(f) == sequentialFusedCharge(
                fiber(), m, isCon(m), 0L, zero, isCon(m), modulus, other, zero));
      }
      check("fuel-register-" + initial, f.r[0] == sentinel);
    }
    for (int mode = 0; mode < 3; mode++) {
      Fiber f = fiber();
      AllocationCounterOps.setCurrent(f, 0L);
      f.fuel = 20;
      f.debugStepping = mode == 0;
      f.pollFlags = mode == 1 ? 1 : 0;
      Con declined = BigNatOps.tryTwoProductsModWideMulAddOrNull(
          f, m, isCon(m), 0L, zero, isCon(m), other, zero, mode == 2 ? zero : modulus,
          INFO_IS, INFO_IP, INFO_IN);
      check("fuel-decline-" + mode, declined == null && f.fuel == 20
          && AllocationCounterOps.readCurrent(f) == 0L);
    }
    ok("wide-chain-fuel");
  }

  public static void main(String[] args) {
    transferBudget();
    regressionShape();
    positiveChain();
    negativeDeclines();
    regressionFused();
    positiveFused();
    boundaryFused();
    negativeFused();
    ok("big-nat-wide-chain");
  }
}
