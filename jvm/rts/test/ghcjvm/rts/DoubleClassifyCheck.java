// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Deterministic boundary lattice for {@link DoubleClassifyOps}: both signs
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
 * ghcjvm.rts.DoubleClassifyCheck}.
 */
public final class DoubleClassifyCheck {
  private DoubleClassifyCheck() {}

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

  /** One lattice row: raw 64 bits plus expected [nan, inf, denorm, negzero, finite]. */
  private static final class Row {
    final long bits;
    final long nan;
    final long inf;
    final long denorm;
    final long negzero;
    final long finite;

    Row(long bits, long nan, long inf, long denorm, long negzero, long finite) {
      this.bits = bits;
      this.nan = nan;
      this.inf = inf;
      this.denorm = denorm;
      this.negzero = negzero;
      this.finite = finite;
    }
  }

  private static final Row[] LATTICE = {
    new Row(0x0000000000000000L, 0, 0, 0, 0, 1), // +0
    new Row(0x8000000000000000L, 0, 0, 0, 1, 1), // -0
    new Row(0x0000000000000001L, 0, 0, 1, 0, 1), // min subnormal
    new Row(0x000FFFFFFFFFFFFFL, 0, 0, 1, 0, 1), // max subnormal
    new Row(0x8000000000000001L, 0, 0, 1, 0, 1), // min subnormal, negative
    new Row(0x800FFFFFFFFFFFFFL, 0, 0, 1, 0, 1), // max subnormal, negative
    new Row(0x0010000000000000L, 0, 0, 0, 0, 1), // min normal
    new Row(0x8010000000000000L, 0, 0, 0, 0, 1), // min normal, negative
    new Row(0x7FEFFFFFFFFFFFFFL, 0, 0, 0, 0, 1), // max finite
    new Row(0xFFEFFFFFFFFFFFFFL, 0, 0, 0, 0, 1), // max finite, negative
    new Row(0x7FF0000000000000L, 0, 1, 0, 0, 0), // +inf
    new Row(0xFFF0000000000000L, 0, 1, 0, 0, 0), // -inf
    new Row(0x7FF8000000000000L, 1, 0, 0, 0, 0), // quiet NaN
    new Row(0xFFF8000000000000L, 1, 0, 0, 0, 0), // quiet NaN, negative
    new Row(0x7FF0000000000001L, 1, 0, 0, 0, 0), // signaling NaN (quiet bit clear)
    new Row(0xFFF0000000000001L, 1, 0, 0, 0, 0), // signaling NaN, negative
    new Row(0x3FF0000000000000L, 0, 0, 0, 0, 1), // 1.0
    new Row(0xBFF0000000000000L, 0, 0, 0, 0, 1), // -1.0
    new Row(0x4004000000000000L, 0, 0, 0, 0, 1), // 2.5
    new Row(0x3FE0000000000000L, 0, 0, 0, 0, 1), // 0.5
  };

  private static String hex(long bits) {
    String s = Long.toHexString(bits);
    while (s.length() < 16) {
      s = "0" + s;
    }
    return s;
  }

  private static void nanLattice() {
    for (Row r : LATTICE) {
      long got = DoubleClassifyOps.isDoubleNaN(r.bits);
      check("t1: nan " + hex(r.bits) + " -> " + r.nan,
          got == r.nan, "got=" + got + " want=" + r.nan);
    }
  }

  private static void infiniteLattice() {
    for (Row r : LATTICE) {
      long got = DoubleClassifyOps.isDoubleInfinite(r.bits);
      check("t2: inf " + hex(r.bits) + " -> " + r.inf,
          got == r.inf, "got=" + got + " want=" + r.inf);
    }
  }

  private static void denormalizedLattice() {
    for (Row r : LATTICE) {
      long got = DoubleClassifyOps.isDoubleDenormalized(r.bits);
      check("t3: denorm " + hex(r.bits) + " -> " + r.denorm,
          got == r.denorm, "got=" + got + " want=" + r.denorm);
    }
  }

  private static void negativeZeroLattice() {
    for (Row r : LATTICE) {
      long got = DoubleClassifyOps.isDoubleNegativeZero(r.bits);
      check("t4: negzero " + hex(r.bits) + " -> " + r.negzero,
          got == r.negzero, "got=" + got + " want=" + r.negzero);
    }
  }

  private static void finiteLattice() {
    for (Row r : LATTICE) {
      long got = DoubleClassifyOps.isDoubleFinite(r.bits);
      check("t5: finite " + hex(r.bits) + " -> " + r.finite,
          got == r.finite, "got=" + got + " want=" + r.finite);
    }
  }

  /**
   * The full 64 bits are significant: classifications that a low-32-bit
   * reader would miss (the upper 32 bits carry the binary64 exponent).
   */
  private static void upperBitsSignificant() {
    check("t6: nan reads upper bits",
        DoubleClassifyOps.isDoubleNaN(0x7FF8000000000000L) == 1L
            && DoubleClassifyOps.isDoubleNaN(0x0000000000000000L) == 0L, "");
    check("t6: inf reads upper bits",
        DoubleClassifyOps.isDoubleInfinite(0x7FF0000000000000L) == 1L
            && DoubleClassifyOps.isDoubleInfinite(0x000000007FF00000L) == 0L, "");
    check("t6: denorm reads upper bits",
        DoubleClassifyOps.isDoubleDenormalized(0x0000000000000001L) == 1L
            && DoubleClassifyOps.isDoubleDenormalized(0x0010000000000000L) == 0L, "");
    check("t6: negzero reads upper bits",
        DoubleClassifyOps.isDoubleNegativeZero(0x8000000000000000L) == 1L
            && DoubleClassifyOps.isDoubleNegativeZero(0x0000000080000000L) == 0L, "");
    check("t6: finite reads upper bits",
        DoubleClassifyOps.isDoubleFinite(0x3FF0000000000000L) == 1L
            && DoubleClassifyOps.isDoubleFinite(0x7FF0000000000000L) == 0L, "");
  }

  /** Every predicate returns exactly 0L or 1L on every lattice row. */
  private static void returnDomain() {
    for (Row r : LATTICE) {
      long[] got = {
        DoubleClassifyOps.isDoubleNaN(r.bits),
        DoubleClassifyOps.isDoubleInfinite(r.bits),
        DoubleClassifyOps.isDoubleDenormalized(r.bits),
        DoubleClassifyOps.isDoubleNegativeZero(r.bits),
        DoubleClassifyOps.isDoubleFinite(r.bits),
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
    upperBitsSignificant();
    returnDomain();
    System.out.println("doubleclassify-checks " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
