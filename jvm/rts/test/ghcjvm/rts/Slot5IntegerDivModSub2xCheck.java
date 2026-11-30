// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Slot 5 sub-2x checks for the general same-length {@code Integer}
 * divMod fast path (see Note [General same-length divMod fast path] in
 * {@link BigNatOps}): single-decode {@code an == bn} quotRem/divMod with
 * the alias, exact, and single-subtract pairs plus the flooring
 * opposite-sign adjustments, all gated only on effective limb counts and
 * canonicity.
 *
 * <p>Every differential runs against the {@link BigInteger} oracle with
 * canonical-shape and input-immutability pins; {@code |q| &gt;= 2}
 * same-length shapes decline to the general Knuth legs and stay exact.
 * Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Slot5IntegerDivModSub2xCheck}.
 */
public final class Slot5IntegerDivModSub2xCheck {
  private Slot5IntegerDivModSub2xCheck() {}

  private static int checks;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Slot5IntegerDivModSub2xCheck: " + name);
    }
    checks++;
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("Slot5IntegerDivModSub2xCheck: " + name + " " + detail);
    }
    checks++;
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "slot5-sub2x-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Slot5IntegerDivModSub2xCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Slot5IntegerDivModSub2xCheck: thunk info read");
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
    throw new AssertionError("Slot5IntegerDivModSub2xCheck: undecodable con");
  }

  private static boolean isCanonicalShape(Con c) {
    if (c instanceof Con.W1) {
      return true;
    }
    if (!(c instanceof Con.R1 r) || !(r.r0 instanceof ByteArray ba)) {
      return false;
    }
    int len = ba.length();
    if (len == 0 || (len & 7) != 0) {
      return false;
    }
    if (ba.readInt64(len - 8) == 0L) {
      return false;
    }
    BigInteger v = decodeInteger(c);
    if (c.info.tag == 2) {
      return v.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0;
    }
    if (c.info.tag == 3) {
      return v.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0;
    }
    return false;
  }

  private static ByteArray backingOf(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      return ba;
    }
    return null;
  }

  private static byte[] backingBytes(Object o) {
    ByteArray ba = backingOf(o);
    if (ba == null) {
      return new byte[0];
    }
    int len = ba.length();
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = ba.readInt8(i);
    }
    return out;
  }

  /** Truncating oracle pair. */
  private static BigInteger[] oracleQuotRem(BigInteger n, BigInteger d) {
    return n.divideAndRemainder(d);
  }

  /** Flooring oracle pair derived from the truncating one. */
  private static BigInteger[] oracleDivMod(BigInteger n, BigInteger d) {
    BigInteger[] qr = n.divideAndRemainder(d);
    if (!qr[1].equals(BigInteger.ZERO) && ((qr[1].signum() < 0) != (d.signum() < 0))) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(d);
    }
    return qr;
  }

  /** Full pair differential with reconstruction/bound/sign laws and frozen inputs. */
  private static void checkPair(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    BigInteger frozenN = decodeInteger(cn);
    BigInteger frozenD = decodeInteger(cd);
    byte[] frozenNb = backingBytes(cn);
    byte[] frozenDb = backingBytes(cd);
    BigInteger[] tq = oracleQuotRem(n, d);
    BigInteger[] fl = oracleDivMod(n, d);
    Fiber f1 = fiber();
    check(tag + "-quotrem-runs",
        BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN), "n=" + n + " d=" + d);
    check(tag + "-quotrem-q", decodeInteger(f1.r[0]).equals(tq[0]), "n=" + n + " d=" + d);
    check(tag + "-quotrem-r", decodeInteger(f1.r[1]).equals(tq[1]), "n=" + n + " d=" + d);
    check(tag + "-quotrem-canonical-q",
        isCanonicalShape((Con) f1.r[0]), "n=" + n + " d=" + d);
    check(tag + "-quotrem-canonical-r",
        isCanonicalShape((Con) f1.r[1]), "n=" + n + " d=" + d);
    Fiber f2 = fiber();
    check(tag + "-divmod-runs",
        BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN), "n=" + n + " d=" + d);
    check(tag + "-divmod-q", decodeInteger(f2.r[0]).equals(fl[0]), "n=" + n + " d=" + d);
    check(tag + "-divmod-r", decodeInteger(f2.r[1]).equals(fl[1]), "n=" + n + " d=" + d);
    check(tag + "-divmod-canonical-q",
        isCanonicalShape((Con) f2.r[0]), "n=" + n + " d=" + d);
    check(tag + "-divmod-canonical-r",
        isCanonicalShape((Con) f2.r[1]), "n=" + n + " d=" + d);
    check(tag + "-quotrem-reconstruct", tq[0].multiply(d).add(tq[1]).equals(n),
        "n=" + n + " d=" + d);
    check(tag + "-divmod-reconstruct", fl[0].multiply(d).add(fl[1]).equals(n),
        "n=" + n + " d=" + d);
    check(tag + "-divmod-bound",
        fl[1].abs().compareTo(d.abs()) < 0
            && (fl[1].signum() == 0 || fl[1].signum() == d.signum()),
        "n=" + n + " d=" + d);
    check(tag + "-quotrem-bound",
        tq[1].abs().compareTo(d.abs()) < 0
            && (tq[1].signum() == 0 || tq[1].signum() == n.signum() || n.signum() == 0),
        "n=" + n + " d=" + d);
    check(tag + "-frozen-n", decodeInteger(cn).equals(frozenN), "n=" + n + " d=" + d);
    check(tag + "-frozen-d", decodeInteger(cd).equals(frozenD), "n=" + n + " d=" + d);
    check(tag + "-frozen-nb", java.util.Arrays.equals(backingBytes(cn), frozenNb),
        "n=" + n + " d=" + d);
    check(tag + "-frozen-db", java.util.Arrays.equals(backingBytes(cd), frozenDb),
        "n=" + n + " d=" + d);
  }

  /** Canonical same-length smaller-dividend pairs must alias the input remainder. */
  private static void checkAlias(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    Fiber f1 = fiber();
    check(tag + "-quotrem-runs",
        BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN), "n=" + n + " d=" + d);
    check(tag + "-quotrem-remainder-identity", f1.r[1] == cn, "n=" + n + " d=" + d);
    check(tag + "-quotrem-quotient-zero",
        decodeInteger(f1.r[0]).equals(BigInteger.ZERO), "n=" + n + " d=" + d);
    Fiber f2 = fiber();
    check(tag + "-divmod-runs",
        BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN), "n=" + n + " d=" + d);
    BigInteger[] fl = oracleDivMod(n, d);
    check(tag + "-divmod-q", decodeInteger(f2.r[0]).equals(fl[0]), "n=" + n + " d=" + d);
    check(tag + "-divmod-r", decodeInteger(f2.r[1]).equals(fl[1]), "n=" + n + " d=" + d);
  }

  /** Zero divisor refuses on every pair entry with untouched registers. */
  private static void checkDivZero(String tag, BigInteger n, Object dz) {
    Object cn = conInteger(n);
    Fiber f1 = fiber();
    f1.r[0] = SENTINEL_R;
    f1.r[1] = SENTINEL_R2;
    check(tag + "-quotrem-refuses",
        !BigNatOps.integerQuotRem(f1, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2,
        "n=" + n);
    Fiber f2 = fiber();
    f2.r[0] = SENTINEL_R;
    f2.r[1] = SENTINEL_R2;
    check(tag + "-divmod-refuses",
        !BigNatOps.integerDivMod(f2, cn, dz, INFO_IS, INFO_IP, INFO_IN)
            && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2,
        "n=" + n);
  }

  /** Malformed inputs refuse fail-closed with untouched registers. */
  private static void checkMalformed(String tag, Object bad) {
    Object good = conInteger(BigInteger.valueOf(7));
    Object[][] roles = {{bad, good}, {good, bad}};
    for (int k = 0; k < roles.length; k++) {
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      f1.r[1] = SENTINEL_R2;
      check(tag + "-quotrem-refuses-" + k,
          !BigNatOps.integerQuotRem(f1, roles[k][0], roles[k][1], INFO_IS, INFO_IP, INFO_IN)
              && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2,
          tag);
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      f2.r[1] = SENTINEL_R2;
      check(tag + "-divmod-refuses-" + k,
          !BigNatOps.integerDivMod(f2, roles[k][0], roles[k][1], INFO_IS, INFO_IP, INFO_IN)
              && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2,
          tag);
    }
  }

  public static void main(String[] args) {
    // ---------------- REGRESSION: exact same-length pairs ----------------
    int[] limbBits = {63, 64, 65, 127, 128, 129, 191, 192, 193, 255, 256, 257, 319, 320, 384};
    long[] deltas = {-2L, -1L, 0L, 1L, 2L, 7L, 123456789L};
    for (int k : limbBits) {
      BigInteger base = BigInteger.ONE.shiftLeft(k);
      for (long dn : deltas) {
        for (long dd : deltas) {
          for (int s = 0; s < 4; s++) {
            BigInteger n = base.add(BigInteger.valueOf(dn));
            BigInteger d = base.add(BigInteger.valueOf(dd));
            if (d.signum() == 0) {
              d = BigInteger.ONE;
            }
            if ((s & 1) != 0) {
              n = n.negate();
            }
            if ((s & 2) != 0) {
              d = d.negate();
            }
            if (n.bitLength() <= 63 && d.bitLength() <= 63) {
              continue;
            }
            checkPair("exact", n, d);
          }
        }
      }
    }
    ok("sub2x-samelen-exact-pairs");

    // ---------------- REGRESSION: alias identity on canonical cmp<0 ----------------
    BigInteger[] aliasNs = {
        BigInteger.ONE.shiftLeft(128).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(192).add(BigInteger.valueOf(99)),
        BigInteger.ONE.shiftLeft(256).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(320).add(BigInteger.valueOf(13)),
    };
    BigInteger[] aliasDs = {
        BigInteger.ONE.shiftLeft(191).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(11)),
        BigInteger.ONE.shiftLeft(300).add(BigInteger.valueOf(17)),
        BigInteger.ONE.shiftLeft(383).add(BigInteger.valueOf(19)),
    };
    for (int i = 0; i < aliasNs.length; i++) {
      checkAlias("alias", aliasNs[i], aliasDs[i]);
      checkAlias("alias-neg", aliasNs[i].negate(), aliasDs[i].negate());
    }
    ok("sub2x-samelen-alias-identity");

    // ---------------- REGRESSION: padded backing repacks canonically ----------------
    {
      BigInteger paddedValue =
          BigInteger.valueOf(5L).add(BigInteger.valueOf(7L).shiftLeft(64));
      ByteArray padded = ByteArray.wrapWords(
          new long[] {5L, 7L, 0L}, 24);
      Object cn = new Con.R1(INFO_IP, padded);
      Object cd = conInteger(BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(11)));
      Fiber f = fiber();
      check("repack-runs",
          BigNatOps.integerQuotRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN));
      check("repack-value", decodeInteger(f.r[1]).equals(paddedValue));
      check("repack-canonical", isCanonicalShape((Con) f.r[1]));
      check("repack-fresh", f.r[1] != cn);
      check("repack-input-frozen", decodeInteger(cn).equals(paddedValue));
      Fiber f2 = fiber();
      check("repack-divmod-runs",
          BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN));
      check("repack-divmod-value", decodeInteger(f2.r[1]).equals(paddedValue));
    }
    ok("sub2x-samelen-repack-padded");

    // ---------------- REGRESSION: flooring opposite-sign adjustments ----------------
    checkPair("floor-opp-gt", BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(9)).negate(),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(7)));
    checkPair("floor-opp-lt", BigInteger.ONE.shiftLeft(100).negate(),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(7)));
    checkPair("floor-opp-lt2", BigInteger.ONE.shiftLeft(100),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(7)).negate());
    ok("sub2x-samelen-floor-adjust");

    // ---------------- REGRESSION: extreme edges ----------------
    checkPair("minvalue", BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-1));
    checkPair("minvalue-1", BigInteger.valueOf(Long.MIN_VALUE), BigInteger.ONE);
    checkPair("minvalue-self", BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MIN_VALUE));
    checkPair("maxvalue", BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(-1));
    ok("sub2x-samelen-minvalue-edges");

    // ---------------- POSITIVE: seeded corpus across limb counts ----------------
    Random rnd = new Random(0x5B2L);
    for (int i = 0; i < 1500; i++) {
      int nb = 1 + rnd.nextInt(420);
      int db = 1 + rnd.nextInt(420);
      BigInteger n = new BigInteger(nb, rnd);
      BigInteger d = new BigInteger(db, rnd);
      if (rnd.nextBoolean()) {
        n = n.negate();
      }
      if (rnd.nextBoolean()) {
        d = d.negate();
      }
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      if (n.signum() == 0) {
        n = BigInteger.ONE;
      }
      checkPair("corpus", n, d);
    }
    ok("sub2x-samelen-differential-edges");
    ok("sub2x-samelen-differential-corpus");

    // ---------------- POSITIVE: |q| >= 2 declines to the Knuth legs ----------------
    checkPair("decline64", BigInteger.ONE.shiftLeft(200).multiply(BigInteger.valueOf(3))
        .add(BigInteger.valueOf(5)), BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(7)));
    checkPair("decline128", BigInteger.ONE.shiftLeft(300).multiply(BigInteger.valueOf(17))
        .add(BigInteger.valueOf(3)), BigInteger.ONE.shiftLeft(300).add(BigInteger.ONE));
    checkPair("decline4096", BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159))
        .multiply(BigInteger.valueOf(5)).add(BigInteger.valueOf(11)),
        BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)));
    checkPair("arith-modulus", BigInteger.valueOf(123456789L),
        BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)));
    checkPair("arith-modulus-wide", BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159))
        .add(BigInteger.valueOf(12345L)),
        BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)));
    ok("sub2x-samelen-decline-knuth");

    // ---------------- POSITIVE: warm perf smoke ----------------
    {
      List<Object[]> workload = new ArrayList<>();
      for (int i = 0; i < 2000; i++) {
        int k = 1 + ((1 + i) % 256);
        BigInteger mag = BigInteger.ONE.shiftLeft(k);
        BigInteger span = mag.shiftLeft(1).add(BigInteger.ONE);
        BigInteger nv = BigInteger.valueOf(1103515245L + (long) i * 12345L)
            .mod(span).subtract(mag);
        BigInteger dv = BigInteger.valueOf(8L * 1103515245L + (long) (3 * i + 1) * 12345L)
            .mod(span).subtract(mag);
        if (dv.signum() == 0) {
          dv = BigInteger.ONE;
        }
        workload.add(new Object[] {conInteger(nv), conInteger(dv)});
      }
      for (int w = 0; w < 12; w++) {
        for (Object[] p : workload) {
          BigNatOps.integerQuotRem(fiber(), p[0], p[1], INFO_IS, INFO_IP, INFO_IN);
        }
      }
      long t0 = System.nanoTime();
      int reps = 10;
      for (int r = 0; r < reps; r++) {
        for (Object[] p : workload) {
          BigNatOps.integerQuotRem(fiber(), p[0], p[1], INFO_IS, INFO_IP, INFO_IN);
        }
      }
      long dt = System.nanoTime() - t0;
      System.out.println("POSITIVE+: warm quotRem mix " + (dt / 1e6 / reps)
          + " ms/run (" + (dt / (double) (reps * workload.size())) + " ns/pair)");
    }
    ok("sub2x-samelen-perf-smoke-completes");

    // ---------------- NEGATIVE: zero divisors refuse ----------------
    Object zeroIS = new Con.W1(INFO_IS, 0L);
    Object zeroIPE = new Con.R1(INFO_IP, new ByteArray(0));
    Object zeroINE = new Con.R1(INFO_IN, new ByteArray(0));
    BigInteger[] divZeroNs = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(-7),
        BigInteger.ONE.shiftLeft(200), BigInteger.ONE.shiftLeft(200).negate(),
    };
    for (BigInteger n : divZeroNs) {
      checkDivZero("divzero-is", n, zeroIS);
      checkDivZero("divzero-ipe", n, zeroIPE);
      checkDivZero("divzero-ine", n, zeroINE);
    }
    ok("sub2x-div-by-zero-refuses");

    // ---------------- NEGATIVE: malformed inputs refuse ----------------
    Object zeroLimbs = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {0L, 0L}, 16));
    Object emptyIP = new Con.R1(INFO_IP, new ByteArray(0));
    Info badTag = Info.constructor("BAD", 9, new byte[] {Abi.REP_INT});
    Object badW1 = new Con.W1(badTag, 5L);
    checkMalformed("zero-limbs", zeroLimbs);
    checkMalformed("empty-ip", emptyIP);
    checkMalformed("bad-tag", badW1);
    checkMalformed("null", null);
    checkMalformed("thunk", unevaluatedThunk());
    ok("sub2x-malformed-refuses");

    // ---------------- NEGATIVE: input immutability across the lane ----------------
    {
      BigInteger n = BigInteger.ONE.shiftLeft(256).subtract(BigInteger.valueOf(1103515245L));
      BigInteger d = BigInteger.ONE.shiftLeft(256).subtract(BigInteger.valueOf(9L * 1103515245L));
      Object cn = conInteger(n);
      Object cd = conInteger(d);
      byte[] nb = backingBytes(cn);
      byte[] db = backingBytes(cd);
      Fiber f = fiber();
      check("immut-runs",
          BigNatOps.integerQuotRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN)
              && BigNatOps.integerDivMod(f, cn, cd, INFO_IS, INFO_IP, INFO_IN));
      check("immut-n", java.util.Arrays.equals(backingBytes(cn), nb));
      check("immut-d", java.util.Arrays.equals(backingBytes(cd), db));
      check("immut-values",
          decodeInteger(cn).equals(n) && decodeInteger(cd).equals(d));
    }
    ok("sub2x-input-immutability");

    System.out.println("Slot5IntegerDivModSub2xCheck: PASS checks=" + checks);
  }
}
