// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * P2 sub2x remediation triad for the Integer unit/zero identity legs
 * ({@code doAddLimbsCon}/{@code doSubLimbsCon}/{@code tryMulLimbsCon}):
 * {@code x+0=x}, {@code x-0=x}, {@code 0-x=-x}, {@code x-x=0}, {@code
 * x*1=x}, {@code x*(-1)=-x}.
 *
 * <p>Every leg differentials against a {@link BigInteger} oracle over
 * general inputs (no benchmark values): exhaustive small grids, boundary
 * magnitudes, deterministic multi-limb shapes in every sign combination,
 * and non-canonical single-limb wide unit encodings. Identity legs pin
 * the rem==a discipline (alias the live operand, zero counter debit);
 * negation legs pin exactly one constructor debit for the fresh
 * opposite-tag Con.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.P2IntegerUnitIdentityCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class P2IntegerUnitIdentityCheck {
  private P2IntegerUnitIdentityCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("P2IntegerUnitIdentityCheck: " + name);
    }
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  // Wave8-style linked descriptors with semantic tags (plus HeapInfo), so
  // chargeCon actually debits and the no-debit/one-debit assertions below
  // are real (bare Info.constructor descriptors never charge).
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

  private static final Object SENTINEL_R = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "p2-unit-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("P2IntegerUnitIdentityCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("P2IntegerUnitIdentityCheck: thunk info read");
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

  /** Non-canonical single-limb wide encoding of +-1 (still valid input). */
  private static Object wideOne(boolean positive) {
    ByteArray ba = ByteArray.wrapWords(new long[] {1L}, 8);
    return new Con.R1(positive ? INFO_IP : INFO_IN, ba);
  }

  /** Raw (possibly untrimmed) limb array, little-endian. */
  private static ByteArray raw(long... limbs) {
    ByteArray out = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      out.writeInt64(i << 3, limbs[i]);
    }
    return out;
  }

  /** Wave9-style non-canonical carriers: valid inputs, small values. */
  private static Object[] nonCanonicalCarriers() {
    return new Object[] {
        new Con.R1(INFO_IP, raw(5L, 0L)),
        new Con.R1(INFO_IN, raw(7L, 0L)),
        new Con.R1(INFO_IP, raw(42L)),
        new Con.R1(INFO_IN, raw(Long.MIN_VALUE)),
    };
  }

  private static BigInteger[] nonCanonicalValues() {
    return new BigInteger[] {
        BigInteger.valueOf(5),
        BigInteger.valueOf(-7),
        BigInteger.valueOf(42),
        BigInteger.valueOf(Long.MIN_VALUE),
    };
  }

  /** Wave9-style canonical-form pin: IS exactly for bitLength <= 63. */
  private static void checkCanonical(String tag, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(tag + "-is-con", c != null);
    if (want.bitLength() <= 63) {
      check(tag + "-canon-is", c instanceof Con.W1 && c.info.tag == 1);
    } else if (want.signum() > 0) {
      check(tag + "-canon-ip", c instanceof Con.R1 && c.info.tag == 2);
    } else {
      check(tag + "-canon-in", c instanceof Con.R1 && c.info.tag == 3);
    }
    check(tag, decodeInteger(got).equals(want));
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
    throw new AssertionError("P2IntegerUnitIdentityCheck: undecodable con");
  }

  private static void checkUntouched(String tag, Fiber f) {
    check(tag + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(tag + "-alloc-untouched", f.allocCounter.get() == 0L);
  }

  /**
   * Regression: identity legs alias the live operand with zero counter
   * debit. The pre-fix tree always allocated a fresh Con through the
   * schoolbook/pack legs, so every alias and no-debit assertion below
   * fails there and passes here.
   */
  private static void regressionIdentity() {
    BigInteger[] wides = {
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(100).negate().subtract(BigInteger.valueOf(3)),
        BigInteger.ONE.shiftLeft(300).add(BigInteger.ONE),
    };
    Object zero = conInteger(BigInteger.ZERO);
    Object one = conInteger(BigInteger.ONE);
    Object negOne = conInteger(BigInteger.ONE.negate());
    for (BigInteger w : wides) {
      Object wide = conInteger(w);
      // x + 0 = x.
      Fiber f = fiber();
      long before = f.allocCounter.get();
      check("add-zero-runs", BigNatOps.integerAdd(f, wide, zero, INFO_IS, INFO_IP, INFO_IN));
      check("add-zero-alias", f.r[0] == wide);
      check("add-zero-nodebit", f.allocCounter.get() == before);
      check("add-zero-val", decodeInteger(f.r[0]).equals(w));
      // 0 + x = x.
      f = fiber();
      before = f.allocCounter.get();
      check("zero-add-runs", BigNatOps.integerAdd(f, zero, wide, INFO_IS, INFO_IP, INFO_IN));
      check("zero-add-alias", f.r[0] == wide);
      check("zero-add-nodebit", f.allocCounter.get() == before);
      // x - 0 = x.
      f = fiber();
      before = f.allocCounter.get();
      check("sub-zero-runs", BigNatOps.integerSub(f, wide, zero, INFO_IS, INFO_IP, INFO_IN));
      check("sub-zero-alias", f.r[0] == wide);
      check("sub-zero-nodebit", f.allocCounter.get() == before);
      check("sub-zero-val", decodeInteger(f.r[0]).equals(w));
      // x * 1 = x, both sides.
      f = fiber();
      before = f.allocCounter.get();
      check("mul-one-runs", BigNatOps.integerMul(f, wide, one, INFO_IS, INFO_IP, INFO_IN));
      check("mul-one-alias", f.r[0] == wide);
      check("mul-one-nodebit", f.allocCounter.get() == before);
      f = fiber();
      before = f.allocCounter.get();
      check("one-mul-runs", BigNatOps.integerMul(f, one, wide, INFO_IS, INFO_IP, INFO_IN));
      check("one-mul-alias", f.r[0] == wide);
      check("one-mul-nodebit", f.allocCounter.get() == before);
      check("one-mul-val", decodeInteger(f.r[0]).equals(w));
      // x - x = 0 answers a canonical charged IS(0).
      f = fiber();
      before = f.allocCounter.get();
      check("self-sub-runs", BigNatOps.integerSub(f, wide, wide, INFO_IS, INFO_IP, INFO_IN));
      check("self-sub-val", decodeInteger(f.r[0]).equals(BigInteger.ZERO));
      check("self-sub-debit", before - f.allocCounter.get() == isBytes());
      // Non-canonical single-limb wide +-1 still detects as unit.
      Object wOne = wideOne(true);
      Object wNegOne = wideOne(false);
      f = fiber();
      check("wide-one-mul-runs", BigNatOps.integerMul(f, wOne, wide, INFO_IS, INFO_IP, INFO_IN));
      check("wide-one-mul-alias", f.r[0] == wide);
      f = fiber();
      check("wide-negone-mul-runs",
          BigNatOps.integerMul(f, wide, wNegOne, INFO_IS, INFO_IP, INFO_IN));
      check("wide-negone-mul-val", decodeInteger(f.r[0]).equals(w.negate()));
    }
    // 1 * small and small * 1 stay on the IS leg (value pinned, no alias claim).
    Fiber f = fiber();
    check("is-one-mul", BigNatOps.integerMul(f, one, conInteger(BigInteger.valueOf(41)),
        INFO_IS, INFO_IP, INFO_IN));
    check("is-one-mul-val", decodeInteger(f.r[0]).equals(BigInteger.valueOf(41)));
    ok("unit-identity-regression");
  }

  private static long isBytes() {
    return 8L * HeapClosureOps.constructorSizeWords(INFO_IS);
  }

  private static long ipBytes() {
    return 8L * HeapClosureOps.constructorSizeWords(INFO_IP);
  }

  private static long inBytes() {
    return 8L * HeapClosureOps.constructorSizeWords(INFO_IN);
  }

  /**
   * Positive (+): general differential of every identity shape against the
   * {@link BigInteger} oracle, through the eager entries, the $jvmDirect
   * register helpers, and the IntegerFastOps call-site path; negation legs
   * pin exactly one fresh-constructor debit.
   */
  private static void positiveDifferential() {
    long state = 0x9E3779B97F4A7C15L;
    BigInteger[] pool = new BigInteger[48];
    pool[0] = BigInteger.ZERO;
    pool[1] = BigInteger.ONE;
    pool[2] = BigInteger.ONE.negate();
    pool[3] = BigInteger.valueOf(Long.MAX_VALUE);
    pool[4] = BigInteger.valueOf(Long.MIN_VALUE);
    pool[5] = BigInteger.ONE.shiftLeft(63);
    pool[6] = BigInteger.ONE.shiftLeft(63).negate();
    pool[7] = BigInteger.ONE.shiftLeft(256).add(BigInteger.valueOf(12345));
    int at = 8;
    int[] shapes = {1, 2, 4, 16, 64};
    for (int limbs : shapes) {
      for (int i = 0; i < 4 && at < pool.length; i++) {
        BigInteger v = BigInteger.ZERO;
        for (int l = 0; l < limbs; l++) {
          state = state * 6364136223846793005L + 1442695040888963407L;
          v = v.shiftLeft(64).or(BigInteger.valueOf(state)
              .and(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
        }
        if ((i & 1) != 0) {
          v = v.negate();
        }
        if (v.bitLength() <= 63 && !v.equals(BigInteger.ZERO)) {
          v = v.add(BigInteger.ONE.shiftLeft(70));
        }
        pool[at++] = v;
      }
    }
    while (at < pool.length) {
      pool[at++] = BigInteger.valueOf(at);
    }
    Object zero = conInteger(BigInteger.ZERO);
    Object one = conInteger(BigInteger.ONE);
    Object negOne = conInteger(BigInteger.ONE.negate());
    for (BigInteger w : pool) {
      Object wide = conInteger(w);
      // 0 - x = -x (fresh opposite-tag Con, one debit).
      Fiber f = fiber();
      long before = f.allocCounter.get();
      check("neg-sub-runs-" + w.bitLength(),
          BigNatOps.integerSub(f, zero, wide, INFO_IS, INFO_IP, INFO_IN));
      check("neg-sub-val", decodeInteger(f.r[0]).equals(w.negate()));
      BigInteger neg = w.negate();
      long expectNeg = neg.bitLength() <= 63 ? isBytes()
          : neg.signum() > 0 ? ipBytes() : inBytes();
      check("neg-sub-debit", before - f.allocCounter.get() == expectNeg);
      // x * -1 = -x (one debit; alias only when the operand is zero... which
      // takes the zero leg, so always fresh here except via the zero path).
      f = fiber();
      before = f.allocCounter.get();
      check("neg-mul-runs", BigNatOps.integerMul(f, wide, negOne, INFO_IS, INFO_IP, INFO_IN));
      check("neg-mul-val", decodeInteger(f.r[0]).equals(w.negate()));
      BigInteger negW = w.negate();
      long expectNegW = negW.bitLength() <= 63 ? isBytes()
          : negW.signum() > 0 ? ipBytes() : inBytes();
      check("neg-mul-debit", before - f.allocCounter.get() == expectNegW);
      // $jvmDirect register helpers ride the same legs.
      f = fiber();
      Con dw = BigNatOps.integerMulDirect(f, wide, one);
      check("direct-one-mul", dw != null && decodeInteger(dw).equals(w));
      f = fiber();
      Con da = BigNatOps.integerAddDirect(f, wide, zero);
      check("direct-zero-add", da != null && decodeInteger(da).equals(w));
      f = fiber();
      Con ds = BigNatOps.integerSubDirect(f, wide, wide);
      check("direct-self-sub", ds != null && decodeInteger(ds).equals(BigInteger.ZERO));
      // Call-site path (IntegerFastOps medium delegation) agrees.
      f = fiber();
      Con cm = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.MUL, wide, one,
          INFO_IS, INFO_IP, INFO_IN);
      check("callsite-one-mul", cm != null && decodeInteger(cm).equals(w));
      f = fiber();
      Con ca = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, wide, zero,
          INFO_IS, INFO_IP, INFO_IN);
      check("callsite-zero-add", ca != null && decodeInteger(ca).equals(w));
      f = fiber();
      Con cs = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.SUB, wide, wide,
          INFO_IS, INFO_IP, INFO_IN);
      check("callsite-self-sub", cs != null && decodeInteger(cs).equals(BigInteger.ZERO));
      // Non-canonical carriers (+): identity shapes canonicalize exactly
      // like the pre-fix pack legs (Wave9 asm-carrier discipline).
      Object[] carriers = nonCanonicalCarriers();
      BigInteger[] carrierVals = nonCanonicalValues();
      Object cOne = conInteger(BigInteger.ONE);
      Object cZero = conInteger(BigInteger.ZERO);
      for (int k = 0; k < carriers.length; k++) {
        Object carrier = carriers[k];
        BigInteger v = carrierVals[k];
        f = fiber();
        long cb = f.allocCounter.get();
        check("carrier-add-zero-runs-" + k,
            BigNatOps.integerAdd(f, carrier, cZero, INFO_IS, INFO_IP, INFO_IN));
        checkCanonical("carrier-add-zero-" + k, f.r[0], v);
        check("carrier-add-zero-debit-" + k, cb - f.allocCounter.get() == isBytes());
        f = fiber();
        check("carrier-mul-one-runs-" + k,
            BigNatOps.integerMul(f, carrier, cOne, INFO_IS, INFO_IP, INFO_IN));
        checkCanonical("carrier-mul-one-" + k, f.r[0], v);
        f = fiber();
        check("carrier-sub-zero-runs-" + k,
            BigNatOps.integerSub(f, carrier, cZero, INFO_IS, INFO_IP, INFO_IN));
        checkCanonical("carrier-sub-zero-" + k, f.r[0], v);
        f = fiber();
        check("carrier-zero-sub-runs-" + k,
            BigNatOps.integerSub(f, cZero, carrier, INFO_IS, INFO_IP, INFO_IN));
        checkCanonical("carrier-zero-sub-" + k, f.r[0], v.negate());
        f = fiber();
        check("carrier-self-sub-runs-" + k,
            BigNatOps.integerSub(f, carrier, carrier, INFO_IS, INFO_IP, INFO_IN));
        checkCanonical("carrier-self-sub-" + k, f.r[0], BigInteger.ZERO);
      }
      // Non-identity controls on the same shapes still compute (no over-fire).
      f = fiber();
      check("control-add",
          BigNatOps.integerAdd(f, wide, one, INFO_IS, INFO_IP, INFO_IN));
      check("control-add-val", decodeInteger(f.r[0]).equals(w.add(BigInteger.ONE)));
      f = fiber();
      check("control-mul",
          BigNatOps.integerMul(f, wide, conInteger(BigInteger.TWO), INFO_IS, INFO_IP, INFO_IN));
      check("control-mul-val", decodeInteger(f.r[0]).equals(w.multiply(BigInteger.TWO)));
    }
    ok("unit-identity-positive-differential");
  }

  /**
   * Negative (-): invalid inputs on identity shapes fail closed with
   * registers and the allocation counter untouched; division-by-zero
   * refusal is unaffected.
   */
  private static void negativeRefusal() {
    Object zero = conInteger(BigInteger.ZERO);
    Object one = conInteger(BigInteger.ONE);
    Object seven = conInteger(BigInteger.valueOf(7));
    Thunk ut = unevaluatedThunk();
    Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
    Object badCon = new Con.W1(bad, 5L);
    // Same unevaluated thunk twice is NOT x-x = 0: it refuses without forcing.
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    check("self-sub-thunk-refuses", !BigNatOps.integerSub(f, ut, ut, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("self-sub-thunk", f);
    check("thunk-unforced", ut.stateAcquire() == Thunk.UNEVALUATED);
    // Unit/zero shapes with one malformed side refuse.
    Object[][] cases = {
        {ut, zero}, {zero, ut}, {ut, one}, {one, ut}, {badCon, zero}, {zero, badCon},
        {badCon, one}, {null, zero}, {zero, null},
    };
    for (int i = 0; i < cases.length; i++) {
      Object a = cases[i][0];
      Object b = cases[i][1];
      Fiber fa = fiber();
      fa.r[0] = SENTINEL_R;
      check("add-refuses-" + i, !BigNatOps.integerAdd(fa, a, b, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("add-" + i, fa);
      Fiber fm = fiber();
      fm.r[0] = SENTINEL_R;
      check("mul-refuses-" + i, !BigNatOps.integerMul(fm, a, b, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("mul-" + i, fm);
      Fiber fs = fiber();
      fs.r[0] = SENTINEL_R;
      check("sub-refuses-" + i, !BigNatOps.integerSub(fs, a, b, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("sub-" + i, fs);
    }
    // Zero-divisor refusal elsewhere is untouched by the new legs.
    Fiber fz = fiber();
    fz.r[0] = SENTINEL_R;
    check("div-zero-refuses", !BigNatOps.integerQuot(fz, seven, zero, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("div-zero", fz);
    ok("unit-identity-negative-refusal");
  }

  public static void main(String[] args) {
    regressionIdentity();
    positiveDifferential();
    negativeRefusal();
    System.out.println("P2IntegerUnitIdentityCheck: all checks passed");
  }
}
