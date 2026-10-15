// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Focused INTDIV checks (Goal 0024, INTDIV-EDGE-001): all 24 integral kinds of
 * {@link VecIntegralOps#quot}/{@link VecIntegralOps#rem} against an independent
 * {@link BigInteger} oracle, plus the frozen edge order (exact-kind/null
 * rejection first, any-zero-divisor scan before any result, signed MIN/-1
 * width wrap, fresh immutable carriers).
 *
 * <p>Row contract (mirrored by the vector fixture and scalar model): lane 0 is
 * MIN/1; lanes 1..min(3,N-1) continue [MIN/2, MAX/-1 (signed) or MAX/MAX
 * (unsigned), 0/1]; lane N-1 is always varying; every other lane follows
 * x=wrap(3a+7i+(odd?0x51:0)), y=nz(wrap(3b+5i+1+(odd?0x23:0))).
 */
public final class VecIntegralCheck {
  private VecIntegralCheck() {}

  private static int checks;

  private static final VecCarrier.Kind[] INTEGRAL = {
    VecCarrier.Kind.I8x16, VecCarrier.Kind.I8x32, VecCarrier.Kind.I8x64,
    VecCarrier.Kind.I16x8, VecCarrier.Kind.I16x16, VecCarrier.Kind.I16x32,
    VecCarrier.Kind.I32x4, VecCarrier.Kind.I32x8, VecCarrier.Kind.I32x16,
    VecCarrier.Kind.I64x2, VecCarrier.Kind.I64x4, VecCarrier.Kind.I64x8,
    VecCarrier.Kind.W8x16, VecCarrier.Kind.W8x32, VecCarrier.Kind.W8x64,
    VecCarrier.Kind.W16x8, VecCarrier.Kind.W16x16, VecCarrier.Kind.W16x32,
    VecCarrier.Kind.W32x4, VecCarrier.Kind.W32x8, VecCarrier.Kind.W32x16,
    VecCarrier.Kind.W64x2, VecCarrier.Kind.W64x4, VecCarrier.Kind.W64x8,
  };

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static BigInteger modOf(int bits) {
    return BigInteger.ONE.shiftLeft(bits);
  }

  /** Canonical lane value as an exact integer (signed or unsigned per kind). */
  private static BigInteger laneValue(VecCarrier.Kind kind, long lane) {
    if (kind.signed || kind.elemBits < 64 || lane >= 0) {
      return BigInteger.valueOf(lane);
    }
    return BigInteger.valueOf(lane).add(modOf(64));
  }

  /** Independent truncated-division oracle, wrapped to the lane width. */
  private static long oracleQuot(VecCarrier.Kind kind, long x, long y) {
    BigInteger q = laneValue(kind, x).divide(laneValue(kind, y));
    return wrap(kind, q);
  }

  private static long oracleRem(VecCarrier.Kind kind, long x, long y) {
    BigInteger r = laneValue(kind, x).remainder(laneValue(kind, y));
    return wrap(kind, r);
  }

  private static long wrap(VecCarrier.Kind kind, BigInteger v) {
    if (kind.elemBits == 64) {
      return v.longValue();
    }
    BigInteger m = modOf(kind.elemBits);
    BigInteger r = v.mod(m);
    if (kind.signed && r.compareTo(modOf(kind.elemBits - 1)) >= 0) {
      r = r.subtract(m);
    }
    return r.longValue();
  }

  private static long laneMin(VecCarrier.Kind kind) {
    if (!kind.signed) {
      return 0L;
    }
    return kind.elemBits == 64 ? Long.MIN_VALUE : -1L << (kind.elemBits - 1);
  }

  private static long laneMax(VecCarrier.Kind kind) {
    if (!kind.signed) {
      return kind.elemBits == 64 ? -1L : (1L << kind.elemBits) - 1L;
    }
    return kind.elemBits == 64 ? Long.MAX_VALUE : (1L << (kind.elemBits - 1)) - 1L;
  }

  /** Fills row-set lanes for (a,b); returns {xs, ys}. */
  private static long[][] rows(VecCarrier.Kind kind, long a, long b) {
    int n = kind.lanes;
    long[] xs = new long[n];
    long[] ys = new long[n];
    long min = laneMin(kind);
    long max = laneMax(kind);
    long[][] boundary = {
      {min, 1L},
      {min, 2L},
      {max, kind.signed ? -1L : max},
      {0L, 1L},
    };
    int nb = Math.min(4, n - 1);
    for (int i = 0; i < nb; i++) {
      xs[i] = VecCarrier.canonical(kind, boundary[i][0]);
      ys[i] = VecCarrier.canonical(kind, boundary[i][1]);
    }
    for (int i = nb; i < n; i++) {
      long odd = (i & 1) == 1 ? 1L : 0L;
      xs[i] = VecCarrier.canonical(kind, 3L * a + 7L * i + odd * 0x51L);
      long y0 = VecCarrier.canonical(kind, 3L * b + 5L * i + 1L + odd * 0x23L);
      ys[i] = y0 == 0L ? 1L : y0;
    }
    return new long[][] {xs, ys};
  }

  private static boolean isMinDivNeg1(VecCarrier.Kind kind, long x, long y) {
    return kind.signed && x == laneMin(kind) && y == -1L;
  }

  private static void verifyRows(VecCarrier.Kind kind, long a, long b, String tag) {
    long[][] r = rows(kind, a, b);
    VecCarrier x = VecCarrier.of(kind, r[0]);
    VecCarrier y = VecCarrier.of(kind, r[1]);
    long[] xBefore = x.lanes();
    long[] yBefore = y.lanes();
    VecCarrier q = VecIntegralOps.quot(kind, x, y);
    VecCarrier rem = VecIntegralOps.rem(kind, x, y);
    String p = "intdiv-" + kind.name() + "-" + tag;
    check(p + "-quot-kind", q.kind() == kind);
    check(p + "-rem-kind", rem.kind() == kind);
    check(p + "-fresh", q != x && q != y && rem != x && rem != y && q != rem);
    boolean xSame = java.util.Arrays.equals(xBefore, x.lanes());
    boolean ySame = java.util.Arrays.equals(yBefore, y.lanes());
    check(p + "-immutable", xSame && ySame);
    int n = kind.lanes;
    for (int i = 0; i < n; i++) {
      long xi = x.lane(i);
      long yi = y.lane(i);
      long qi = q.lane(i);
      long ri = rem.lane(i);
      long eq = oracleQuot(kind, xi, yi);
      long er = oracleRem(kind, xi, yi);
      if (qi != eq) {
        throw new AssertionError(p + " quot lane " + i + ": got " + qi + " want " + eq);
      }
      if (ri != er) {
        throw new AssertionError(p + " rem lane " + i + ": got " + ri + " want " + er);
      }
      BigInteger m = modOf(kind.elemBits);
      BigInteger lhs = laneValue(kind, qi).multiply(laneValue(kind, yi))
          .add(laneValue(kind, ri)).mod(m);
      if (!lhs.equals(laneValue(kind, xi).mod(m))) {
        throw new AssertionError(p + " identity lane " + i);
      }
      if (!isMinDivNeg1(kind, xi, yi)) {
        BigInteger exact = laneValue(kind, qi).multiply(laneValue(kind, yi))
            .add(laneValue(kind, ri));
        if (!exact.equals(laneValue(kind, xi))) {
          throw new AssertionError(p + " exact-identity lane " + i);
        }
      }
      // Remainder sign follows the dividend (zero remainder is neutral).
      if (kind.signed && ri != 0L && (ri < 0L) != (xi < 0L) && xi != 0L) {
        throw new AssertionError(p + " rem-sign lane " + i);
      }
    }
    checks++;
    System.out.println("ok " + p + "-lanes-" + n);
  }

  private static void minDivNeg1(VecCarrier.Kind kind) {
    int n = kind.lanes;
    long[] xs = new long[n];
    long[] ys = new long[n];
    java.util.Arrays.fill(xs, laneMin(kind));
    java.util.Arrays.fill(ys, -1L);
    VecCarrier x = VecCarrier.of(kind, xs);
    VecCarrier y = VecCarrier.of(kind, ys);
    VecCarrier q = VecIntegralOps.quot(kind, x, y);
    VecCarrier r = VecIntegralOps.rem(kind, x, y);
    for (int i = 0; i < n; i++) {
      if (q.lane(i) != laneMin(kind) || r.lane(i) != 0L) {
        throw new AssertionError("intdiv-" + kind.name() + "-minm1 lane " + i);
      }
    }
    checks++;
    System.out.println("ok intdiv-" + kind.name() + "-minm1");
  }

  private static void zeroDivisor(VecCarrier.Kind kind, int zeroLane) {
    int n = kind.lanes;
    long[] xs = new long[n];
    long[] ys = new long[n];
    for (int i = 0; i < n; i++) {
      xs[i] = VecCarrier.canonical(kind, i + 3L);
      ys[i] = 1L;
    }
    if (zeroLane >= 0) {
      ys[zeroLane] = 0L;
    } else {
      java.util.Arrays.fill(ys, 0L);
    }
    VecCarrier x = VecCarrier.of(kind, xs);
    VecCarrier y = VecCarrier.of(kind, ys);
    String p = "intdiv-" + kind.name() + "-zero-" + (zeroLane < 0 ? "all" : zeroLane);
    boolean qThrows = false;
    try {
      VecIntegralOps.quot(kind, x, y);
    } catch (ArithmeticException expected) {
      qThrows = true;
    }
    check(p + "-quot", qThrows);
    boolean rThrows = false;
    try {
      VecIntegralOps.rem(kind, x, y);
    } catch (ArithmeticException expected) {
      rThrows = true;
    }
    check(p + "-rem", rThrows);
  }

  private static void expectIAE(String name, Runnable body) {
    boolean threw = false;
    try {
      body.run();
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check(name, threw);
  }

  private static void rejections() {
    VecCarrier v16 = VecCarrier.broadcast(VecCarrier.Kind.I8x16, 3L);
    VecCarrier w16 = VecCarrier.broadcast(VecCarrier.Kind.I8x16, 2L);
    VecCarrier v32 = VecCarrier.broadcast(VecCarrier.Kind.I8x32, 3L);
    VecCarrier u16 = VecCarrier.broadcast(VecCarrier.Kind.W8x16, 2L);
    VecCarrier f32 = VecCarrier.broadcast(VecCarrier.Kind.F32x4, 0L);
    expectIAE("intdiv-reject-null-expected", () -> VecIntegralOps.quot(null, v16, w16));
    expectIAE("intdiv-reject-null-expected-rem", () -> VecIntegralOps.rem(null, v16, w16));
    expectIAE("intdiv-reject-float-expected",
        () -> VecIntegralOps.quot(VecCarrier.Kind.F32x4, f32, f32));
    expectIAE("intdiv-reject-float-expected64",
        () -> VecIntegralOps.rem(VecCarrier.Kind.F64x2, f32, f32));
    expectIAE("intdiv-reject-null-left",
        () -> VecIntegralOps.quot(VecCarrier.Kind.I8x16, null, w16));
    expectIAE("intdiv-reject-null-right",
        () -> VecIntegralOps.rem(VecCarrier.Kind.I8x16, v16, null));
    expectIAE("intdiv-reject-noncarrier-left",
        () -> VecIntegralOps.quot(VecCarrier.Kind.I8x16, "v", w16));
    expectIAE("intdiv-reject-noncarrier-right",
        () -> VecIntegralOps.rem(VecCarrier.Kind.I8x16, v16, new long[16]));
    expectIAE("intdiv-reject-left-kind",
        () -> VecIntegralOps.quot(VecCarrier.Kind.I8x32, v16, v32));
    expectIAE("intdiv-reject-right-kind",
        () -> VecIntegralOps.rem(VecCarrier.Kind.I8x32, v32, v16));
    expectIAE("intdiv-reject-signedness",
        () -> VecIntegralOps.quot(VecCarrier.Kind.I8x16, v16, u16));
    expectIAE("intdiv-reject-float-operand",
        () -> VecIntegralOps.rem(VecCarrier.Kind.I8x16, v16, f32));
    // Precedence: kind rejection wins over the zero-divisor scan.
    long[] zs = new long[VecCarrier.Kind.I8x32.lanes];
    java.util.Arrays.fill(zs, 0L);
    VecCarrier z32 = VecCarrier.of(VecCarrier.Kind.I8x32, zs);
    expectIAE("intdiv-reject-before-zero",
        () -> VecIntegralOps.quot(VecCarrier.Kind.I8x32, v16, z32));
    long[] z16 = new long[16];
    VecCarrier zz16 = VecCarrier.of(VecCarrier.Kind.I8x16, z16);
    expectIAE("intdiv-reject-null-expected-before-zero",
        () -> VecIntegralOps.rem(null, zz16, zz16));
  }

  public static void main(String[] args) {
    check("intdiv-kind-count-24", INTEGRAL.length == 24);
    for (VecCarrier.Kind kind : INTEGRAL) {
      verifyRows(kind, 29L, -11L, "small");
      verifyRows(kind, -517L, 104729L, "wide");
      int n = kind.lanes;
      zeroDivisor(kind, 0);
      zeroDivisor(kind, n - 1);
      if (n > 2) {
        zeroDivisor(kind, n / 2);
      }
      zeroDivisor(kind, -1);
      if (kind.signed) {
        minDivNeg1(kind);
      }
    }
    rejections();
    System.out.println("vec-integral-checks " + checks);
  }
}
