// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Per-shape vector min/max edge checks (Goal 0024, MINMAX-INT-001 and
 * MINMAX-FP-001).
 *
 * <p>Every check calls the real {@link VecMinMaxOps#minMax} helper with the
 * exact frozen signature {@code minMax(Kind, boolean, Object, Object)}. The
 * helper is adopted by Main; this file declares no stub and compiles against
 * the adopted helper at integration (frozen reference SHA
 * {@code 3d57773fdd3f...}; method shapes and Kinds match the reviewed ABI).
 *
 * <p>Contract under test: integer lanes compare per lane with signed order
 * for {@code Int} kinds and unsigned order for {@code Word} kinds with exact
 * canonical results; float lanes map either-NaN to NaN
 * (classification-only, first-NaN-operand deterministic), select {@code -0}
 * for minimum and {@code +0} for maximum on mixed zeros, and otherwise
 * select the exact smaller/larger bits with ties taking the shared value.
 * Expected bits below were frozen from the committed scalar oracle semantics
 * (comparison-selected scalar lanes per MINMAX-FP-001).
 *
 * <p>Float structure is per-kind loops over all six float shapes
 * ({@code F32x4/F32x8/F32x16/F64x2/F64x4/F64x8}) with no 6x copy-paste:
 * tiled 16-lane edge tables (ordering, all four signed-zero combinations
 * both operand orders, infinities, NaN lanes in x, y, and both positions
 * (a fourth y-NaN-against-infinity lane on F32), MAX/MIN boundaries,
 * subnormals, ties) checked for min and max with normal,
 * swapped-operand, and repeat (determinism) observations folded into one
 * check per group. Integer coverage and validation are preserved verbatim
 * from the prior slice; the broadcast 30-kind dispatch is likewise
 * preserved. Deterministic, single-threaded.
 *
 * <p>Prior-slice relationship (extend, never weaken): all integer rows, the
 * broadcast {@code minmax-kind-*} rows (60), and the four
 * {@code minmax-reject-*} rows are preserved verbatim; the width-specific
 * float rows ({@code minmax-f32-min/max/swapped/nan/nan-repeat},
 * {@code minmax-f64-basic-min/max/zeros/zeros-max/inf-min/inf-max/nan}, 12)
 * are superseded by per-kind loops that run the identical lanes and
 * expected bits on the original kinds (the F64 NaN row additionally gains
 * the previously unchecked max direction; the F64 lane-5 b operand is
 * corrected from the prior {@code 0xC0A0000000000000} (which decodes as
 * {@code -2048.0}, an f32/f64 width confusion) to true {@code -5.0}
 * {@code 0xC014000000000000} with matching min/max expectations) and
 * extend the same patterns to the remaining float shapes (notably
 * {@code F32x4} non-NaN detail plus {@code F32x16/F64x4/F64x8}, which
 * previously carried broadcast-only or no float-detail coverage).
 *
 * <p>Check budget: int 37 + float edge 42 + broadcast 60 + validation 4
 * = 143.
 *
 * <p>Failure handling follows the committed {@code NandResumeCheck} pattern:
 * every check prints {@code ok}/{@code FAIL} with a first-mismatch detail,
 * failures accumulate instead of aborting at the first one, and
 * {@code main} exits 1 when any check fails.
 */
public final class VecMinMaxCheck {
  private VecMinMaxCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static final VecCarrier.Kind[] FP_KINDS = {
      VecCarrier.Kind.F32x4, VecCarrier.Kind.F32x8, VecCarrier.Kind.F32x16,
      VecCarrier.Kind.F64x2, VecCarrier.Kind.F64x4, VecCarrier.Kind.F64x8};

  private static VecCarrier vec(VecCarrier.Kind k, long... raw) {
    return VecCarrier.of(k, raw);
  }

  private static void expect(String name, VecCarrier.Kind k,
      VecCarrier r, long... want) {
    long[] lanes = r.lanes();
    boolean ok = r.kind() == k && lanes.length == want.length;
    String detail = "";
    if (r.kind() != k) {
      detail = "kind " + r.kind();
    } else if (lanes.length != want.length) {
      detail = "arity " + lanes.length + " want " + want.length;
    } else {
      for (int i = 0; i < want.length; i++) {
        long w = VecCarrier.canonical(k, want[i]);
        if (lanes[i] != w) {
          ok = false;
          detail = "lane " + i + " got " + Long.toHexString(lanes[i])
              + " want " + Long.toHexString(w);
          break;
        }
      }
    }
    check(name, ok, detail);
  }

  private static void intRows() {
    // Preserved verbatim from the prior slice.
    // I8x16: signed order incl. extrema, negative vs zero, and a tie.
    VecCarrier.Kind k = VecCarrier.Kind.I8x16;
    long[] a = new long[16];
    long[] b = new long[16];
    a[0] = -128; b[0] = 127;
    a[1] = -1; b[1] = 0;
    a[2] = 5; b[2] = 5;
    a[3] = 127; b[3] = -128;
    VecCarrier va = vec(k, a);
    VecCarrier vb = vec(k, b);
    long[] wantMin = new long[16];
    long[] wantMax = new long[16];
    wantMin[0] = -128; wantMax[0] = 127;
    wantMin[1] = -1; wantMax[1] = 0;
    wantMin[2] = 5; wantMax[2] = 5;
    wantMin[3] = -128; wantMax[3] = 127;
    expect("minmax-i8-min", k, VecMinMaxOps.minMax(k, false, va, vb), wantMin);
    expect("minmax-i8-max", k, VecMinMaxOps.minMax(k, true, va, vb), wantMax);
    // Order-independence: swapped operands select the same lanes.
    expect("minmax-i8-min-swapped", k,
        VecMinMaxOps.minMax(k, false, vb, va), wantMin);

    // W8x16: unsigned order; high-bit lanes exceed every low-bit lane.
    VecCarrier.Kind w = VecCarrier.Kind.W8x16;
    long[] wa = new long[16];
    long[] wb = new long[16];
    wa[0] = 0xFF; wb[0] = 0x01;
    wa[1] = 0x80; wb[1] = 0x7F;
    wa[2] = 0; wb[2] = 0xFF;
    VecCarrier vwa = vec(w, wa);
    VecCarrier vwb = vec(w, wb);
    long[] wMin = new long[16];
    long[] wMax = new long[16];
    wMin[0] = 0x01; wMax[0] = 0xFF;
    wMin[1] = 0x7F; wMax[1] = 0x80;
    wMin[2] = 0; wMax[2] = 0xFF;
    expect("minmax-w8-min", w, VecMinMaxOps.minMax(w, false, vwa, vwb), wMin);
    expect("minmax-w8-max", w, VecMinMaxOps.minMax(w, true, vwa, vwb), wMax);

    // I16/W16, I32/W32, I64/W64 extrema pairs on the narrowest widths.
    intPair(VecCarrier.Kind.I16x8, -32768L, 32767L, -32768L, 32767L);
    intPair(VecCarrier.Kind.W16x8, 0L, 0xFFFFL, 0L, 0xFFFFL);
    intPair(VecCarrier.Kind.I32x4, -2147483648L, 2147483647L,
        -2147483648L, 2147483647L);
    intPair(VecCarrier.Kind.W32x4, 0L, 0xFFFFFFFFL, 0L, 0xFFFFFFFFL);
    intPair(VecCarrier.Kind.I64x2, Long.MIN_VALUE, Long.MAX_VALUE,
        Long.MIN_VALUE, Long.MAX_VALUE);
    intPair(VecCarrier.Kind.W64x2, 0L, 0xFFFFFFFFFFFFFFFFL,
        0L, 0xFFFFFFFFFFFFFFFFL);
    // High-bit unsigned lanes beat low-bit lanes at 16/32/64 bits.
    intPair(VecCarrier.Kind.W16x8, 0x8000L, 0x7FFFL, 0x7FFFL, 0x8000L);
    intPair(VecCarrier.Kind.W32x4, 0x80000000L, 0x7FFFFFFFL,
        0x7FFFFFFFL, 0x80000000L);
    intPair(VecCarrier.Kind.W64x2, 0xFFFFFFFFFFFFFFFEL, 3L,
        3L, 0xFFFFFFFFFFFFFFFEL);
    // Signed negatives stay below zero at every width.
    intPair(VecCarrier.Kind.I16x8, -1L, 0L, -1L, 0L);
    intPair(VecCarrier.Kind.I32x4, -1L, 0L, -1L, 0L);
    intPair(VecCarrier.Kind.I64x2, -1L, 0L, -1L, 0L);
    // Ties select the shared value.
    intTie(VecCarrier.Kind.I32x4, -7L);
    intTie(VecCarrier.Kind.W32x4, 0x80000001L);
    intTie(VecCarrier.Kind.I64x2, Long.MIN_VALUE);
    intTie(VecCarrier.Kind.W64x2, 0x8000000000000001L);
  }

  /**
   * Min/max over an alternating-order lane pair with frozen expected
   * selections (both operand orders must select the same lane value).
   * Preserved verbatim from the prior slice.
   */
  private static void intPair(VecCarrier.Kind k, long a0, long b0,
      long wantMinLane, long wantMaxLane) {
    int n = k.lanes;
    long[] a = new long[n];
    long[] b = new long[n];
    for (int i = 0; i < n; i++) {
      // Alternate operand order per lane so both orders are covered.
      a[i] = (i % 2 == 0) ? a0 : b0;
      b[i] = (i % 2 == 0) ? b0 : a0;
    }
    long[] wantMin = new long[n];
    long[] wantMax = new long[n];
    java.util.Arrays.fill(wantMin, wantMinLane);
    java.util.Arrays.fill(wantMax, wantMaxLane);
    String tag = k.name() + "-" + Long.toHexString(a0) + "-" + Long.toHexString(b0);
    expect("minmax-" + tag + "-min", k,
        VecMinMaxOps.minMax(k, false, vec(k, a), vec(k, b)), wantMin);
    expect("minmax-" + tag + "-max", k,
        VecMinMaxOps.minMax(k, true, vec(k, a), vec(k, b)), wantMax);
  }

  private static void intTie(VecCarrier.Kind k, long v) {
    // Preserved verbatim from the prior slice.
    VecCarrier b = VecCarrier.broadcast(k, v);
    expect("minmax-" + k.name() + "-tie-min", k,
        VecMinMaxOps.minMax(k, false, b, b), b.lanes());
    expect("minmax-" + k.name() + "-tie-max", k,
        VecMinMaxOps.minMax(k, true, b, b), b.lanes());
  }

  // F32 16-lane edge table. Lanes 0-7 preserve the prior F32x8 lanes and
  // lanes 8-11 the prior F32x4 NaN lanes bit-for-bit; lanes 12-15 add
  // MAX/MIN boundaries, subnormal orderings, and -inf/+inf.
  private static final long[] F32_EA = {
      0x40000000L, // 0: 2.0
      0xC0A00000L, // 1: -5.0
      0x80000000L, // 2: -0 (mixed zeros -> min -0, max +0)
      0x00000000L, // 3: +0 (same-sign +0 pair)
      0x80000000L, // 4: -0 (same-sign -0 pair)
      0x7F800000L, // 5: +inf
      0xFF800000L, // 6: -inf
      0x40E00000L, // 7: 7.0 tie
      0x7FC12345L, // 8: NaN (x-NaN)
      0x3F800000L, // 9: 1.0 (y-NaN)
      0x7FC00001L, // 10: NaN (both NaN)
      0xFF800000L, // 11: -inf (y-NaN)
      0x7F7FFFFFL, // 12: +MAX
      0x00000001L, // 13: min subnormal (vs +0)
      0x007FFFFFL, // 14: max subnormal (vs min normal)
      0xFF800000L, // 15: -inf (vs +inf)
  };
  private static final long[] F32_EB = {
      0x40400000L, 0xC0000000L, 0x00000000L, 0x00000000L,
      0x80000000L, 0x40A00000L, 0xC0A00000L, 0x40E00000L,
      0x3F800000L, 0xFFC00001L, 0x7F800001L, 0x7FC00000L,
      0xFF7FFFFFL, 0x00000000L, 0x00800000L, 0x7F800000L,
  };
  // 0 marks a NaN lane asserted classification-only via F32_ENAN.
  private static final long[] F32_EMIN = {
      0x40000000L, 0xC0A00000L, 0x80000000L, 0x00000000L,
      0x80000000L, 0x40A00000L, 0xFF800000L, 0x40E00000L,
      0L, 0L, 0L, 0L,
      0xFF7FFFFFL, 0x00000000L, 0x007FFFFFL, 0xFF800000L,
  };
  private static final long[] F32_EMAX = {
      0x40400000L, 0xC0000000L, 0x00000000L, 0x00000000L,
      0x80000000L, 0x7F800000L, 0xC0A00000L, 0x40E00000L,
      0L, 0L, 0L, 0L,
      0x7F7FFFFFL, 0x00000001L, 0x00800000L, 0x7F800000L,
  };
  private static final boolean[] F32_ENAN = {
      false, false, false, false, false, false, false, false,
      true, true, true, true, false, false, false, false,
  };

  // F64 16-lane edge table. Lanes 0-1 preserve the prior basic lanes,
  // lanes 2-3 the prior zero lanes, lane 4 the prior -inf/+inf lane, and
  // lanes 6-7 the prior NaN lanes bit-for-bit; lane 5 keeps the prior
  // +inf lane with its b operand corrected from 0xC0A0000000000000
  // (-2048.0, a width confusion) to true -5.0 0xC014000000000000.
  // Lanes 8-15 add MAX/MIN boundaries, subnormal orderings, ties,
  // negative ordering, zero-vs-finite, swapped mixed zeros, and a
  // both-NaN lane.
  private static final long[] F64_EA = {
      0x4000000000000000L, // 0: 2.0
      0x8000000000000000L, // 1: -0 (mixed zeros)
      0x0000000000000000L, // 2: +0 (same-sign +0 pair)
      0x8000000000000000L, // 3: -0 (same-sign -0 pair)
      0xFFF0000000000000L, // 4: -inf (vs +inf)
      0x7FF0000000000000L, // 5: +inf (vs -5)
      0x7FF8123456789ABCL, // 6: NaN payload (x-NaN)
      0x3FF0000000000000L, // 7: 1.0 (y-NaN)
      0x7FEFFFFFFFFFFFFFL, // 8: +MAX (vs -MAX)
      0x0000000000000001L, // 9: min subnormal (vs +0)
      0x000FFFFFFFFFFFFFL, // 10: max subnormal (vs min normal)
      0x401C000000000000L, // 11: 7.0 tie
      0xC014000000000000L, // 12: -5.0 (vs -2)
      0x8000000000000000L, // 13: -0 (vs -5)
      0x0000000000000000L, // 14: +0 (swapped mixed zeros)
      0x7FF0000000000001L, // 15: NaN (both NaN)
  };
  private static final long[] F64_EB = {
      0x4008000000000000L, 0x0000000000000000L,
      0x0000000000000000L, 0x8000000000000000L,
      0x7FF0000000000000L, 0xC014000000000000L,
      0x3FF0000000000000L, 0xFFF8000000000001L,
      0xFFEFFFFFFFFFFFFFL, 0x0000000000000000L,
      0x0010000000000000L, 0x401C000000000000L,
      0xC000000000000000L, 0xC014000000000000L,
      0x8000000000000000L, 0xFFF8000000000002L,
  };
  private static final long[] F64_EMIN = {
      0x4000000000000000L, 0x8000000000000000L,
      0x0000000000000000L, 0x8000000000000000L,
      0xFFF0000000000000L, 0xC014000000000000L,
      0L, 0L,
      0xFFEFFFFFFFFFFFFFL, 0x0000000000000000L,
      0x000FFFFFFFFFFFFFL, 0x401C000000000000L,
      0xC014000000000000L, 0xC014000000000000L,
      0x8000000000000000L, 0L,
  };
  private static final long[] F64_EMAX = {
      0x4008000000000000L, 0x0000000000000000L,
      0x0000000000000000L, 0x8000000000000000L,
      0x7FF0000000000000L, 0x7FF0000000000000L,
      0L, 0L,
      0x7FEFFFFFFFFFFFFFL, 0x0000000000000001L,
      0x0010000000000000L, 0x401C000000000000L,
      0xC000000000000000L, 0x8000000000000000L,
      0x0000000000000000L, 0L,
  };
  private static final boolean[] F64_ENAN = {
      false, false, false, false, false, false, true, true,
      false, false, false, false, false, false, false, true,
  };

  private static String fpDetail(VecCarrier.Kind k, long[] lanes,
      long[] want, boolean[] nan, int off, String tag) {
    boolean f32 = k.elemBits == 32;
    for (int i = 0; i < lanes.length; i++) {
      if (nan[off + i]) {
        boolean isNan;
        if (f32) {
          isNan = Float.isNaN(Float.intBitsToFloat((int) lanes[i]));
        } else {
          isNan = Double.isNaN(Double.longBitsToDouble(lanes[i]));
        }
        if (!isNan) {
          return tag + " lane " + (off + i) + " not NaN: "
              + Long.toHexString(lanes[i]);
        }
      } else {
        long w = f32 ? (want[off + i] & 0xFFFF_FFFFL) : want[off + i];
        if (lanes[i] != w) {
          return tag + " lane " + (off + i) + " got "
              + Long.toHexString(lanes[i]) + " want " + Long.toHexString(w);
        }
      }
    }
    return "";
  }

  /**
   * Float edge rows for every float kind x min/max. The 16-lane width
   * table is tiled across {@code 16/N} vectors so every shape covers all 16
   * edge lanes. Each group folds three observations into one check: the
   * natural operand order, the swapped operand order (same selection: min
   * and max are order-symmetric under MINMAX-FP-001 with NaN lanes staying
   * NaN), and a repeat call (first-NaN determinism / purity).
   */
  private static void fpEdgePerKind() {
    for (VecCarrier.Kind k : FP_KINDS) {
      boolean f32 = k.elemBits == 32;
      long[] ea = f32 ? F32_EA : F64_EA;
      long[] eb = f32 ? F32_EB : F64_EB;
      long[] emin = f32 ? F32_EMIN : F64_EMIN;
      long[] emax = f32 ? F32_EMAX : F64_EMAX;
      boolean[] enan = f32 ? F32_ENAN : F64_ENAN;
      int n = k.lanes;
      int groups = ea.length / n;
      for (int g = 0; g < groups; g++) {
        long[] a = new long[n];
        long[] b = new long[n];
        for (int i = 0; i < n; i++) {
          a[i] = ea[g * n + i];
          b[i] = eb[g * n + i];
        }
        VecCarrier va = vec(k, a);
        VecCarrier vb = vec(k, b);
        VecCarrier rMin = VecMinMaxOps.minMax(k, false, va, vb);
        VecCarrier rMinSwap = VecMinMaxOps.minMax(k, false, vb, va);
        VecCarrier rMinAgain = VecMinMaxOps.minMax(k, false, va, vb);
        String detailMin = rMin.kind() != k ? "min kind " + rMin.kind() : "";
        if (detailMin.isEmpty()) {
          detailMin = fpDetail(k, rMin.lanes(), emin, enan, g * n, "min");
        }
        if (detailMin.isEmpty()) {
          detailMin =
              fpDetail(k, rMinSwap.lanes(), emin, enan, g * n, "min-swap");
        }
        if (detailMin.isEmpty()
            && !java.util.Arrays.equals(rMin.lanes(), rMinAgain.lanes())) {
          detailMin = "min-repeat diverged";
        }
        check("minmax-edge-" + k.name() + "-min-g" + g,
            detailMin.isEmpty(), detailMin);
        VecCarrier rMax = VecMinMaxOps.minMax(k, true, va, vb);
        VecCarrier rMaxSwap = VecMinMaxOps.minMax(k, true, vb, va);
        VecCarrier rMaxAgain = VecMinMaxOps.minMax(k, true, va, vb);
        String detailMax = rMax.kind() != k ? "max kind " + rMax.kind() : "";
        if (detailMax.isEmpty()) {
          detailMax = fpDetail(k, rMax.lanes(), emax, enan, g * n, "max");
        }
        if (detailMax.isEmpty()) {
          detailMax =
              fpDetail(k, rMaxSwap.lanes(), emax, enan, g * n, "max-swap");
        }
        if (detailMax.isEmpty()
            && !java.util.Arrays.equals(rMax.lanes(), rMaxAgain.lanes())) {
          detailMax = "max-repeat diverged";
        }
        check("minmax-edge-" + k.name() + "-max-g" + g,
            detailMax.isEmpty(), detailMax);
      }
    }
  }

  private static void allKinds() {
    // Preserved verbatim from the prior slice.
    // Every one of the 30 kinds x min/max over broadcast extrema pairs,
    // mirroring the per-name Kind dispatch the 60 concrete primops use.
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      long[] bounds = switch (k) {
        case I8x16, I8x32, I8x64 -> new long[] {-128L, 127L};
        case I16x8, I16x16, I16x32 -> new long[] {-32768L, 32767L};
        case I32x4, I32x8, I32x16 -> new long[] {-2147483648L, 2147483647L};
        case I64x2, I64x4, I64x8 -> new long[] {Long.MIN_VALUE, Long.MAX_VALUE};
        case W8x16, W8x32, W8x64 -> new long[] {0L, 0xFFL};
        case W16x8, W16x16, W16x32 -> new long[] {0L, 0xFFFFL};
        case W32x4, W32x8, W32x16 -> new long[] {0L, 0xFFFFFFFFL};
        case W64x2, W64x4, W64x8 -> new long[] {0L, 0xFFFFFFFFFFFFFFFFL};
        case F32x4, F32x8, F32x16 -> new long[] {0xBF800000L, 0x3F800000L};
        case F64x2, F64x4, F64x8 -> new long[] {
            0xBFF0000000000000L, 0x3FF0000000000000L};
      };
      VecCarrier vlo = VecCarrier.broadcast(k, bounds[0]);
      VecCarrier vhi = VecCarrier.broadcast(k, bounds[1]);
      boolean minOk = VecMinMaxOps.minMax(k, false, vlo, vhi).equals(vlo)
          && VecMinMaxOps.minMax(k, false, vhi, vlo).equals(vlo);
      check("minmax-kind-" + k.name() + "-min", minOk,
          minOk ? "" : "broadcast min mismatch");
      boolean maxOk = VecMinMaxOps.minMax(k, true, vlo, vhi).equals(vhi)
          && VecMinMaxOps.minMax(k, true, vhi, vlo).equals(vhi);
      check("minmax-kind-" + k.name() + "-max", maxOk,
          maxOk ? "" : "broadcast max mismatch");
    }
  }

  private static void validation() {
    // Preserved verbatim from the prior slice.
    VecCarrier v = VecCarrier.broadcast(VecCarrier.Kind.I32x4, 1L);
    VecCarrier w = VecCarrier.broadcast(VecCarrier.Kind.I32x8, 1L);
    boolean nullKind = false;
    try {
      VecMinMaxOps.minMax(null, false, v, v);
    } catch (IllegalArgumentException expected) {
      nullKind = true;
    }
    check("minmax-reject-null-kind", nullKind, "null kind accepted");
    boolean mismatch = false;
    try {
      VecMinMaxOps.minMax(VecCarrier.Kind.I32x4, true, v, w);
    } catch (IllegalArgumentException expected) {
      mismatch = true;
    }
    check("minmax-reject-kind-mismatch", mismatch, "mismatched kinds accepted");
    boolean nonCarrier = false;
    try {
      VecMinMaxOps.minMax(VecCarrier.Kind.I32x4, false, v, 7L);
    } catch (IllegalArgumentException expected) {
      nonCarrier = true;
    }
    check("minmax-reject-non-carrier", nonCarrier, "non-carrier accepted");
    boolean nullOperand = false;
    try {
      VecMinMaxOps.minMax(VecCarrier.Kind.I32x4, false, null, v);
    } catch (IllegalArgumentException expected) {
      nullOperand = true;
    }
    check("minmax-reject-null-operand", nullOperand, "null operand accepted");
  }

  public static void main(String[] args) {
    intRows();
    fpEdgePerKind();
    allKinds();
    validation();
    System.out.println("VecMinMaxCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
