// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * P2 remediation triad harness for the charge speculation snapshot
 * (Batch 69 Slot 11): {@code BigNatOps.chargeCon} and {@code
 * AllocationCharge.chargeAfterSuccess} consulted {@code
 * RtsSwitchPoints.isSingleFiberUnbounded()} on every charged constructor.
 * In the interpreter one handle invocation costs hundreds of nanoseconds
 * while tens of thousands of constructors charge per benchmark seed, so
 * the per-charge probe dominated warm execution. Both leaves now consult
 * the per-fiber snapshot refreshed on every {@code false -> true}
 * nursery-buffering transition (see Note [Charge speculation snapshot] in
 * {@link Fiber}).
 *
 * <p>Every leg differentials buffered against atomic accounting with
 * general inputs (no benchmark values): zero, {@code Long.MIN_VALUE},
 * sign edges, and multi-limb magnitudes must land identical totals in
 * both lanes, and division-by-zero, unevaluated-thunk, and malformed
 * inputs must refuse fail-closed with registers untouched.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.SpecSnapshotChargeCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class SpecSnapshotChargeCheck {
  private SpecSnapshotChargeCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("SpecSnapshotChargeCheck: " + name);
    }
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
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
    throw new AssertionError("SpecSnapshotChargeCheck: undecodable con");
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "snap-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("SpecSnapshotChargeCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("SpecSnapshotChargeCheck: thunk info read");
    }
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    // Regression: an armed fiber buffers (snapshot true, no per-charge
    // handle probe); the counter stays put while the buffer grows.
    Fiber f1 = fiber();
    AllocationCounterOps.enterNurseryBuffering(f1);
    check("snap-armed", f1.singleUnboundedSnap);
    long before = AllocationCounterOps.readCurrent(f1);
    AllocationCharge.chargeAfterSuccess(f1, 100L);
    check("snap-armed-buffers",
        f1.unchargedAllocBytes == 100L
            && AllocationCounterOps.readCurrent(f1) == before - 100L);
    ok("snap-armed-buffers");
    // Positive: an unarmed fiber keeps the legacy atomic lane bit-for-bit.
    Fiber f2 = fiber();
    check("snap-default-false", !f2.singleUnboundedSnap);
    long before2 = AllocationCounterOps.readCurrent(f2);
    AllocationCharge.chargeAfterSuccess(f2, 100L);
    check("snap-unarmed-atomic",
        f2.unchargedAllocBytes == 0L
            && AllocationCounterOps.readCurrent(f2) == before2 - 100L);
    ok("snap-unarmed-atomic");
    // Positive: buffered and atomic lanes land identical totals on edge
    // values (zero, minBound, sign edges, multi-limb) through the real
    // Integer entries, and decode identically.
    BigInteger[] edges = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)).negate(),
        BigInteger.valueOf(2).pow(4096).subtract(BigInteger.valueOf(159)),
    };
    Object zero = conInteger(BigInteger.ZERO);
    for (BigInteger v : edges) {
      Object cv = conInteger(v);
      Fiber fa = fiber();
      AllocationCounterOps.enterNurseryBuffering(fa);
      long ra = AllocationCounterOps.readCurrent(fa);
      check("snap-add-runs-" + v.bitLength(),
          BigNatOps.integerAdd(fa, zero, cv, INFO_IS, INFO_IP, INFO_IN));
      Object outA = fa.r[0];
      AllocationCounterOps.exitNurseryBuffering(fa);
      long da = ra - AllocationCounterOps.readCurrent(fa);
      Fiber fb = fiber();
      long rb = AllocationCounterOps.readCurrent(fb);
      check("snap-add-runs-atomic-" + v.bitLength(),
          BigNatOps.integerAdd(fb, zero, cv, INFO_IS, INFO_IP, INFO_IN));
      Object outB = fb.r[0];
      long db = rb - AllocationCounterOps.readCurrent(fb);
      check("snap-edge-equal-" + v.bitLength(),
          decodeInteger(outA).equals(v) && decodeInteger(outB).equals(v) && da == db);
    }
    ok("snap-edge-values-buffered-equal");
    // Positive: quotRem/divMod pairs agree across lanes on mixed signs.
    BigInteger[] pairs = {
        BigInteger.valueOf(7), BigInteger.valueOf(-7),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.ONE.shiftLeft(130),
        BigInteger.ONE.shiftLeft(130).negate().subtract(BigInteger.ONE),
    };
    BigInteger[] dens = {
        BigInteger.valueOf(3), BigInteger.valueOf(-3),
        BigInteger.valueOf(-1), BigInteger.valueOf(5),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.ONE),
    };
    for (BigInteger n : pairs) {
      for (BigInteger d : dens) {
        Object cn = conInteger(n);
        Object cd = conInteger(d);
        BigInteger[] tq = n.divideAndRemainder(d);
        BigInteger[] fl = divModFloor(n, d);
        Fiber fa = fiber();
        AllocationCounterOps.enterNurseryBuffering(fa);
        check("snap-pair-quotrem",
            BigNatOps.integerQuotRem(fa, cn, cd, INFO_IS, INFO_IP, INFO_IN));
        Object aq = fa.r[0];
        Object ar = fa.r[1];
        check("snap-pair-divmod",
            BigNatOps.integerDivMod(fa, cn, cd, INFO_IS, INFO_IP, INFO_IN));
        Object dq = fa.r[0];
        Object dm = fa.r[1];
        AllocationCounterOps.exitNurseryBuffering(fa);
        check("snap-pair-values",
            decodeInteger(aq).equals(tq[0]) && decodeInteger(ar).equals(tq[1])
                && decodeInteger(dq).equals(fl[0]) && decodeInteger(dm).equals(fl[1]));
      }
    }
    ok("snap-pair-values-agree");
    // Negative: post-flip staleness stays accounting-invisible. Invalidate
    // the global guard after arming; the armed fiber keeps buffering with
    // preserved sums while a newly armed fiber takes the atomic lane.
    RtsSwitchPoints.resetForTests();
    Fiber g1 = fiber();
    AllocationCounterOps.enterNurseryBuffering(g1);
    check("snap-pre-flip", g1.singleUnboundedSnap);
    long rg1 = AllocationCounterOps.readCurrent(g1);
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    AllocationCharge.chargeAfterSuccess(g1, 64L);
    Fiber g2 = fiber();
    AllocationCounterOps.enterNurseryBuffering(g2);
    check("snap-post-flip-false", !g2.singleUnboundedSnap);
    long rg2 = AllocationCounterOps.readCurrent(g2);
    AllocationCharge.chargeAfterSuccess(g2, 64L);
    AllocationCounterOps.exitNurseryBuffering(g1);
    check("snap-post-flip-sums-preserved",
        rg1 - AllocationCounterOps.readCurrent(g1) == 64L
            && rg2 - AllocationCounterOps.readCurrent(g2) == 64L);
    ok("snap-post-flip-sums-preserved");
    RtsSwitchPoints.resetForTests();
    // Negative: division by zero refuses with registers untouched.
    Object seven = conInteger(BigInteger.valueOf(7));
    Object zzero = conInteger(BigInteger.ZERO);
    Fiber h1 = fiber();
    AllocationCounterOps.enterNurseryBuffering(h1);
    h1.r[0] = SENTINEL_R;
    h1.r[1] = SENTINEL_R2;
    check("snap-divzero-refuses",
        !BigNatOps.integerQuotRem(h1, seven, zzero, INFO_IS, INFO_IP, INFO_IN)
            && h1.r[0] == SENTINEL_R && h1.r[1] == SENTINEL_R2);
    Fiber h2 = fiber();
    AllocationCounterOps.enterNurseryBuffering(h2);
    h2.r[0] = SENTINEL_R;
    h2.r[1] = SENTINEL_R2;
    check("snap-divmod-zero-refuses",
        !BigNatOps.integerDivMod(h2, seven, zzero, INFO_IS, INFO_IP, INFO_IN)
            && h2.r[0] == SENTINEL_R && h2.r[1] == SENTINEL_R2);
    ok("snap-divzero-refuses");
    // Negative: unevaluated thunks never force and leave registers alone.
    Thunk ut = new Thunk(new NeverRun().entry());
    Fiber h3 = fiber();
    AllocationCounterOps.enterNurseryBuffering(h3);
    h3.r[0] = SENTINEL_R;
    h3.r[1] = SENTINEL_R2;
    check("snap-unevaluated-refuses",
        !BigNatOps.integerDivMod(h3, ut, seven, INFO_IS, INFO_IP, INFO_IN)
            && h3.r[0] == SENTINEL_R && h3.r[1] == SENTINEL_R2);
    Fiber h4 = fiber();
    h4.r[0] = SENTINEL_R;
    check("snap-null-refuses",
        !BigNatOps.integerQuotRem(h4, null, seven, INFO_IS, INFO_IP, INFO_IN)
            && h4.r[0] == SENTINEL_R);
    Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
    Fiber h5 = fiber();
    h5.r[0] = SENTINEL_R;
    h5.r[1] = SENTINEL_R2;
    check("snap-malformed-refuses",
        !BigNatOps.integerQuotRem(h5, new Con.W1(bad, 5L), seven,
            INFO_IS, INFO_IP, INFO_IN)
            && h5.r[0] == SENTINEL_R && h5.r[1] == SENTINEL_R2);
    ok("snap-unevaluated-refuses");
    ok("snap-malformed-refuses");
    System.out.println("SpecSnapshotChargeCheck: all checks passed");
  }

  /** Flooring oracle pair derived from the truncating one (single division). */
  private static BigInteger[] divModFloor(BigInteger n, BigInteger d) {
    BigInteger[] qr = n.divideAndRemainder(d);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (!r.equals(BigInteger.ZERO) && ((r.signum() < 0) != (d.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(d);
    }
    return new BigInteger[] {q, r};
  }
}
