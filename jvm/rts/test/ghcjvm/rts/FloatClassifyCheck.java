// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Deterministic boundary lattice for {@link FloatClassifyOps}: both signs
 * of +0/-0, min/max subnormal, min normal, max finite, +inf/-inf, quiet
 * and signaling NaNs, and mid-range normals, checked per predicate with
 * independent expected values (no shared helper with the ops).
 *
 * <p><b>RED-UNVERIFIED.</b> Source-only slice: the coordinator builds and
 * runs this check in the integration batch; no run result is claimed here.
 *
 * <p>Deterministic harness only: pure bit tests, no sleeps, no wall-clock,
 * no real waits. Style mirrors {@code TimerBlockerCheck} ({@code ok}/
 * {@code FAIL} lines, deterministic summary line, exit 1 on failure).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.rts.FloatClassifyCheck}.
 */
public final class FloatClassifyCheck {
  private FloatClassifyCheck() {}

  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  /** One lattice row: raw low-32 bits plus expected [nan, inf, denorm, negzero, finite]. */
  private static final class Row {
    final int bits;
    final long nan;
    final long inf;
    final long denorm;
    final long negzero;
    final long finite;

    Row(int bits, long nan, long inf, long denorm, long negzero, long finite) {
      this.bits = bits;
      this.nan = nan;
      this.inf = inf;
      this.denorm = denorm;
      this.negzero = negzero;
      this.finite = finite;
    }
  }

  private static final Row[] LATTICE = {
    new Row(0x00000000, 0, 0, 0, 0, 1), // +0
    new Row(0x80000000, 0, 0, 0, 1, 1), // -0
    new Row(0x00000001, 0, 0, 1, 0, 1), // min subnormal
    new Row(0x007FFFFF, 0, 0, 1, 0, 1), // max subnormal
    new Row(0x80000001, 0, 0, 1, 0, 1), // min subnormal, negative
    new Row(0x807FFFFF, 0, 0, 1, 0, 1), // max subnormal, negative
    new Row(0x00800000, 0, 0, 0, 0, 1), // min normal
    new Row(0x80800000, 0, 0, 0, 0, 1), // min normal, negative
    new Row(0x7F7FFFFF, 0, 0, 0, 0, 1), // max finite
    new Row(0xFF7FFFFF, 0, 0, 0, 0, 1), // max finite, negative
    new Row(0x7F800000, 0, 1, 0, 0, 0), // +inf
    new Row(0xFF800000, 0, 1, 0, 0, 0), // -inf
    new Row(0x7FC00000, 1, 0, 0, 0, 0), // quiet NaN
    new Row(0xFFC00000, 1, 0, 0, 0, 0), // quiet NaN, negative
    new Row(0x7FA00000, 1, 0, 0, 0, 0), // signaling NaN (quiet bit clear)
    new Row(0xFFA00000, 1, 0, 0, 0, 0), // signaling NaN, negative
    new Row(0x3F800000, 0, 0, 0, 0, 1), // 1.0
    new Row(0xBF800000, 0, 0, 0, 0, 1), // -1.0
    new Row(0x40200000, 0, 0, 0, 0, 1), // 2.5
    new Row(0x3F000000, 0, 0, 0, 0, 1), // 0.5
  };

  private static String hex(int bits) {
    String s = Integer.toHexString(bits);
    while (s.length() < 8) {
      s = "0" + s;
    }
    return s;
  }

  private static void nanLattice() {
    for (Row r : LATTICE) {
      long got = FloatClassifyOps.isFloatNaN(r.bits & 0xFFFFFFFFL);
      check("t1: nan " + hex(r.bits) + " -> " + r.nan,
          got == r.nan, "got=" + got + " want=" + r.nan);
    }
  }

  private static void infiniteLattice() {
    for (Row r : LATTICE) {
      long got = FloatClassifyOps.isFloatInfinite(r.bits & 0xFFFFFFFFL);
      check("t2: inf " + hex(r.bits) + " -> " + r.inf,
          got == r.inf, "got=" + got + " want=" + r.inf);
    }
  }

  private static void denormalizedLattice() {
    for (Row r : LATTICE) {
      long got = FloatClassifyOps.isFloatDenormalized(r.bits & 0xFFFFFFFFL);
      check("t3: denorm " + hex(r.bits) + " -> " + r.denorm,
          got == r.denorm, "got=" + got + " want=" + r.denorm);
    }
  }

  private static void negativeZeroLattice() {
    for (Row r : LATTICE) {
      long got = FloatClassifyOps.isFloatNegativeZero(r.bits & 0xFFFFFFFFL);
      check("t4: negzero " + hex(r.bits) + " -> " + r.negzero,
          got == r.negzero, "got=" + got + " want=" + r.negzero);
    }
  }

  private static void finiteLattice() {
    for (Row r : LATTICE) {
      long got = FloatClassifyOps.isFloatFinite(r.bits & 0xFFFFFFFFL);
      check("t5: finite " + hex(r.bits) + " -> " + r.finite,
          got == r.finite, "got=" + got + " want=" + r.finite);
    }
  }

  /** Upper 32 bits of rawBits are ignored by every predicate. */
  private static void highBitsIgnored() {
    long hi = 0xDEADBEEFL << 32;
    check("t6: nan ignores high bits",
        FloatClassifyOps.isFloatNaN(hi | 0x7FC00000L) == 1L
            && FloatClassifyOps.isFloatNaN(hi | 0x3F800000L) == 0L, "");
    check("t6: inf ignores high bits",
        FloatClassifyOps.isFloatInfinite(hi | 0x7F800000L) == 1L
            && FloatClassifyOps.isFloatInfinite(hi | 0x3F800000L) == 0L, "");
    check("t6: denorm ignores high bits",
        FloatClassifyOps.isFloatDenormalized(hi | 0x00000001L) == 1L
            && FloatClassifyOps.isFloatDenormalized(hi | 0x00800000L) == 0L, "");
    check("t6: negzero ignores high bits",
        FloatClassifyOps.isFloatNegativeZero(hi | 0x80000000L) == 1L
            && FloatClassifyOps.isFloatNegativeZero(hi | 0x00000000L) == 0L, "");
    check("t6: finite ignores high bits",
        FloatClassifyOps.isFloatFinite(hi | 0x3F800000L) == 1L
            && FloatClassifyOps.isFloatFinite(hi | 0x7F800000L) == 0L, "");
  }

  /** Every predicate returns exactly 0L or 1L on every lattice row. */
  private static void returnDomain() {
    for (Row r : LATTICE) {
      long raw = r.bits & 0xFFFFFFFFL;
      long[] got = {
        FloatClassifyOps.isFloatNaN(raw),
        FloatClassifyOps.isFloatInfinite(raw),
        FloatClassifyOps.isFloatDenormalized(raw),
        FloatClassifyOps.isFloatNegativeZero(raw),
        FloatClassifyOps.isFloatFinite(raw),
      };
      boolean ok = true;
      for (long v : got) {
        ok &= (v == 0L || v == 1L);
      }
      check("t7: domain01 " + hex(r.bits), ok, "got=" + java.util.Arrays.toString(got));
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    nanLattice();
    infiniteLattice();
    denormalizedLattice();
    negativeZeroLattice();
    finiteLattice();
    highBitsIgnored();
    returnDomain();
    System.out.println("floatclassify-checks " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
