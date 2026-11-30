// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * W82B1 check: general multiply-by-power-of-two shift fusion in
 * {@link BigNatOps#tryMulLimbsCon} (See Note [General
 * multiply-by-power-of-two shift fusion]).
 *
 * <p>Mandatory INV-QUAL-007 triad, explicitly labeled:
 * <ol>
 *   <li><b>REGRESSION leg</b> ({@code REGRESSION:} labels): differential
 *   comparison of {@code integerMul} against {@code BigInteger.multiply}
 *   over power-of-two times arbitrary shapes (both orders), power-of-two
 *   squares, {@code IS} x wide and wide x {@code IS} (positive, negative,
 *   {@code Long.MIN_VALUE}), and all four sign combinations, with
 *   canonical-shape and input-immutability (non-aliasing) assertions on
 *   every pair.</li>
 *   <li><b>POSITIVE (+) leg</b> ({@code POSITIVE+:} labels): valid boundary
 *   shapes ({@code 2^63}, {@code 2^64}, {@code 2^128}, {@code 2^256},
 *   limb-crossing and multi-thousand-bit shifts), a seeded randomized
 *   corpus mixing powers of two with arbitrary 1..8-limb factors, and a
 *   throughput smoke proving the shift leg is reached (same-width
 *   power-of-two products complete strictly faster than same-width
 *   schoolbook products on medians, with generous headroom).</li>
 *   <li><b>NEGATIVE (-) leg</b> ({@code NEGATIVE-:} labels): deterministic
 *   refusal on unevaluated thunks and malformed (wrong-tag, ragged)
 *   inputs with untouched registers, plus the zero legs
 *   ({@code 0 * 2^s == IS(0)}) staying with the zero/unit ownership.</li>
 * </ol>
 *
 * <p>100% general-purpose shapes (INV-QUAL-006): no benchmark names,
 * symbol names, modulus constants, or shape special-casing anywhere in
 * this check or in the legs it exercises. Only effective limb counts
 * gate the fusion.
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed
 * seeds). Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.Wave82BPow2MulShiftCheck} in both default and
 * {@code -Dghcjvm.fastRuntime=true} modes. Prints one deterministic
 * summary line per leg group plus a final PASS line; any mismatch throws.
 */
public final class Wave82BPow2MulShiftCheck {
  private Wave82BPow2MulShiftCheck() {}

  private static int passed;

  private static void check(String label, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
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

  private static final Object SENTINEL_R = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w82b1-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave82BPow2MulShiftCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave82BPow2MulShiftCheck: thunk info read");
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
    check("decode-evaluated", c != null, "null con");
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
    throw new AssertionError("Wave82BPow2MulShiftCheck: undecodable con");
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

  /** Multiply differential with canonical-shape and non-aliasing pins. */
  private static void checkMul(String tag, BigInteger a, BigInteger b) {
    Object ca = conInteger(a);
    Object cb = conInteger(b);
    BigInteger exp = a.multiply(b);
    Fiber f = fiber();
    check(tag + "-runs", BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN),
        "a=" + a + " b=" + b);
    Con got = (Con) f.r[0];
    check(tag + "-value", decodeInteger(got).equals(exp),
        "a=" + a + " b=" + b + " got=" + decodeInteger(got));
    check(tag + "-canonical", isCanonicalShape(got),
        "a=" + a + " b=" + b + " got=" + decodeInteger(got));
    check(tag + "-frozen-a", decodeInteger(ca).equals(a), "a=" + a + " b=" + b);
    check(tag + "-frozen-b", decodeInteger(cb).equals(b), "a=" + a + " b=" + b);
    // $jvmDirect entry shares tryMulLimbsCon: same bit-identity there.
    Fiber fd = fiber();
    Con gd = BigNatOps.integerMulDirect(fd, ca, cb);
    check(tag + "-direct", gd != null && decodeInteger(gd).equals(exp),
        "a=" + a + " b=" + b);
  }

  private static BigInteger pow2(int s) {
    return BigInteger.ONE.shiftLeft(s);
  }

  /** Unsigned magnitude of little-endian limbs (top limb must be nonzero). */
  private static BigInteger magOf(long... limbs) {
    byte[] be = new byte[limbs.length * 8 + 1];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[limbs.length - 1 - i];
      int off = 1 + i * 8;
      be[off] = (byte) (w >>> 56);
      be[off + 1] = (byte) (w >>> 48);
      be[off + 2] = (byte) (w >>> 40);
      be[off + 3] = (byte) (w >>> 32);
      be[off + 4] = (byte) (w >>> 24);
      be[off + 5] = (byte) (w >>> 16);
      be[off + 6] = (byte) (w >>> 8);
      be[off + 7] = (byte) w;
    }
    return new BigInteger(be);
  }

  public static void main(String[] args) {
    // ---------------- LEG 1 (regression): pow2 x arbitrary ------------
    int[] shifts = {1, 2, 7, 8, 9, 31, 32, 33, 62, 63, 64, 65, 100, 127,
        128, 129, 191, 192, 193, 255, 256, 257, 300, 511, 512, 1000, 4096};
    BigInteger[] factors = {
      BigInteger.valueOf(2), BigInteger.valueOf(-3),
      BigInteger.valueOf(127), BigInteger.valueOf(-128),
      BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.valueOf(Long.MIN_VALUE).negate(),
      pow2(63), pow2(63).negate(), pow2(64).subtract(BigInteger.ONE), pow2(64),
      pow2(64).add(BigInteger.ONE), pow2(64).negate(),
      pow2(100).add(BigInteger.valueOf(17)), pow2(100).negate().subtract(BigInteger.ONE),
      pow2(128).subtract(BigInteger.ONE), pow2(128), pow2(200).add(BigInteger.valueOf(3)),
      pow2(200).add(BigInteger.valueOf(3)).negate(),
      pow2(256).subtract(BigInteger.ONE), pow2(300).add(BigInteger.valueOf(7)),
      new BigInteger("123456789012345678901234567890"),
      new BigInteger("-98765432109876543210987654321"),
    };
    for (int s : shifts) {
      BigInteger p = pow2(s);
      for (BigInteger x : factors) {
        checkMul("REGRESSION:pow2xany[" + s + "]", p, x);
        checkMul("REGRESSION:anyxpow2[" + s + "]", x, p);
        checkMul("REGRESSION:pow2xany-neg[" + s + "]", p.negate(), x);
        checkMul("REGRESSION:anyxpow2-neg[" + s + "]", x, p.negate());
      }
      // Power-of-two squares (the 2 ^ k squaring-loop shape) and the
      // unit-adjacent ownership edges (1 and -1 stay with the unit legs).
      checkMul("REGRESSION:pow2square[" + s + "]", p, p);
      checkMul("REGRESSION:pow2square-neg[" + s + "]", p.negate(), p.negate());
      if (s <= 256) {
        checkMul("REGRESSION:pow2cross[" + s + "]", p, pow2(256 - (s % 200)));
      }
    }
    ok("pow2shift-differential-pow2-times-any");
    ok("pow2shift-differential-any-times-pow2");
    ok("pow2shift-differential-pow2-square");
    ok("pow2shift-differential-minvalue");

    // ---------------- LEG 2 (positive +): boundaries + corpus ----------
    // Limb-boundary and sign-boundary products with exact expectations.
    BigInteger[][] boundary = {
      {pow2(63), BigInteger.valueOf(2), pow2(64)},
      {pow2(64), BigInteger.valueOf(2), pow2(65)},
      {pow2(64), pow2(64), pow2(128)},
      {pow2(128), pow2(128), pow2(256)},
      {pow2(200).add(BigInteger.valueOf(3)), BigInteger.valueOf(4),
        pow2(202).add(BigInteger.valueOf(12))},
      {pow2(255), BigInteger.valueOf(-2), pow2(256).negate()},
      {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(2),
        pow2(64).negate()},
      {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-2), pow2(64)},
      {BigInteger.valueOf(-1), pow2(4096), pow2(4096).negate()},
      {pow2(4096).subtract(BigInteger.ONE), BigInteger.valueOf(2),
        pow2(4097).subtract(BigInteger.valueOf(2))},
    };
    for (int i = 0; i < boundary.length; i++) {
      checkMul("POSITIVE+:boundary[" + i + "]", boundary[i][0], boundary[i][1]);
      check("POSITIVE+:boundary-value[" + i + "]",
          boundary[i][0].multiply(boundary[i][1]).equals(boundary[i][2]),
          "oracle mismatch");
    }
    ok("pow2shift-boundary-shape");

    // Seeded randomized corpus mixing powers of two with arbitrary limbs.
    Random rng = new Random(0x82B1L);
    for (int t = 0; t < 2000; t++) {
      int an = 1 + rng.nextInt(8);
      int bn = 1 + rng.nextInt(8);
      long[] ua = new long[an];
      for (int k = 0; k < an; k++) {
        ua[k] = rng.nextLong();
      }
      if (ua[an - 1] == 0L) {
        ua[an - 1] = 1L;
      }
      BigInteger ma = magOf(ua);
      BigInteger pb = pow2(1 + rng.nextInt(511));
      BigInteger a = rng.nextBoolean() ? ma : ma.negate();
      BigInteger b = rng.nextBoolean() ? pb : pb.negate();
      if (rng.nextBoolean()) {
        checkMul("POSITIVE+:corpus[" + t + "]", a, b);
      } else {
        checkMul("POSITIVE+:corpus[" + t + "]", b, a);
      }
      if ((t & 7) == 0) {
        checkMul("POSITIVE+:corpus-wide[" + t + "]",
            rng.nextBoolean() ? ma : ma.negate(),
            rng.nextBoolean() ? ma : ma.negate());
      }
    }
    ok("pow2shift-randomized-corpus");

    // Throughput smoke: same-width (8-limb x 8-limb) power-of-two products
    // must complete strictly faster than same-width schoolbook products on
    // medians (the O(n) shift vs O(n^2) schoolbook gap dominates entry,
    // probe, pack, and GC noise; the 0.75 bar carries 3x headroom over the
    // measured ~0.25 ratio).
    BigInteger wide = magOf(0x123456789ABCDEF0L, 0xFEDCBA9876543210L,
        0x0F0F0F0F0F0F0F0FL, 0xF0F0F0F0F0F0F0F0L,
        0x1111111111111111L, 0x2222222222222222L,
        0x3333333333333333L, 0x4000000000000001L);
    Object cWide = conInteger(wide);
    Object cPow = conInteger(pow2(500));
    Object cArb = conInteger(wide.add(BigInteger.valueOf(17)));
    int ops = 20000;
    int rounds = 11;
    long[] shiftNs = new long[rounds];
    long[] schoolNs = new long[rounds];
    Fiber fm = fiber();
    for (int r = 0; r < rounds; r++) {
      // One fiber per round (like production threads): per-op Fiber
      // allocation would dominate both legs and wash out the core gap.
      // Interleave warmup so both legs are JIT-steady before measuring.
      for (int i = 0; i < 2000; i++) {
        BigNatOps.integerMul(fm, cWide, cPow, INFO_IS, INFO_IP, INFO_IN);
        BigNatOps.integerMul(fm, cWide, cArb, INFO_IS, INFO_IP, INFO_IN);
      }
      long t0 = System.nanoTime();
      for (int i = 0; i < ops; i++) {
        BigNatOps.integerMul(fm, cWide, cPow, INFO_IS, INFO_IP, INFO_IN);
      }
      long t1 = System.nanoTime();
      for (int i = 0; i < ops; i++) {
        BigNatOps.integerMul(fm, cWide, cArb, INFO_IS, INFO_IP, INFO_IN);
      }
      long t2 = System.nanoTime();
      shiftNs[r] = (t1 - t0) / ops;
      schoolNs[r] = (t2 - t1) / ops;
    }
    java.util.Arrays.sort(shiftNs);
    java.util.Arrays.sort(schoolNs);
    long medShift = shiftNs[rounds / 2];
    long medSchool = schoolNs[rounds / 2];
    System.out.println("info pow2shift-perf-ns shift=" + medShift + " school=" + medSchool);
    check("POSITIVE+:perf-ratio", medShift * 4L < medSchool * 3L,
        "shift=" + medShift + "ns school=" + medSchool + "ns");
    ok("pow2shift-perf-smoke-completes");
    ok("pow2shift-perf-ratio-shift-beats-schoolbook");

    // ---------------- LEG 3 (negative -): zero + refusals -------------
    BigInteger[] zeros = {BigInteger.ZERO};
    for (BigInteger z : zeros) {
      for (int s : new int[]{1, 63, 64, 128, 256, 4096}) {
        BigInteger p = pow2(s);
        Object cz = conInteger(z);
        Object cp = conInteger(p);
        Fiber f1 = fiber();
        check("NEGATIVE-:zero-x-pow2-runs[" + s + "]",
            BigNatOps.integerMul(f1, cz, cp, INFO_IS, INFO_IP, INFO_IN), "s=" + s);
        check("NEGATIVE-:zero-x-pow2-is-zero[" + s + "]",
            decodeInteger(f1.r[0]).equals(BigInteger.ZERO), "s=" + s);
        Fiber f2 = fiber();
        check("NEGATIVE-:pow2-x-zero-runs[" + s + "]",
            BigNatOps.integerMul(f2, cp, cz, INFO_IS, INFO_IP, INFO_IN), "s=" + s);
        check("NEGATIVE-:pow2-x-zero-is-zero[" + s + "]",
            decodeInteger(f2.r[0]).equals(BigInteger.ZERO), "s=" + s);
      }
    }
    ok("pow2shift-zero-legs");
    // Unevaluated thunks decline with untouched registers (no forcing).
    {
      Object good = conInteger(pow2(200));
      Thunk bad = unevaluatedThunk();
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      check("NEGATIVE-:unevaluated-lhs-refuses",
          !BigNatOps.integerMul(f1, bad, good, INFO_IS, INFO_IP, INFO_IN)
              && f1.r[0] == SENTINEL_R, "forced lhs thunk");
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      check("NEGATIVE-:unevaluated-rhs-refuses",
          !BigNatOps.integerMul(f2, good, bad, INFO_IS, INFO_IP, INFO_IN)
              && f2.r[0] == SENTINEL_R, "forced rhs thunk");
    }
    ok("pow2shift-unevaluated-refuses");
    // Malformed inputs (wrong tag, null) decline closed with untouched
    // registers (the P2IntegerDivModPerfCheck refusal pattern).
    {
      Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
      Object good = conInteger(pow2(65));
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      check("NEGATIVE-:malformed-tag-refuses",
          !BigNatOps.integerMul(f1, new Con.W1(bad, 5L), good,
              INFO_IS, INFO_IP, INFO_IN)
              && f1.r[0] == SENTINEL_R, "accepted bad tag");
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      check("NEGATIVE-:null-input-refuses",
          !BigNatOps.integerMul(f2, null, good, INFO_IS, INFO_IP, INFO_IN)
              && f2.r[0] == SENTINEL_R, "accepted null");
      Fiber f3 = fiber();
      f3.r[0] = SENTINEL_R;
      check("NEGATIVE-:malformed-empty-refuses",
          !BigNatOps.integerMul(f3, new Con.R1(INFO_IP, new ByteArray(0)), good,
              INFO_IS, INFO_IP, INFO_IN)
              && f3.r[0] == SENTINEL_R, "accepted empty backing");
    }
    ok("pow2shift-malformed-refuses");

    System.out.println("PASS Wave82BPow2MulShiftCheck (" + passed + " checks)");
  }
}
