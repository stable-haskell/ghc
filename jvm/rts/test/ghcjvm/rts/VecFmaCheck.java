// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Per-shape vector-FMA edge checks (Goal 0024, FMA-EDGE-001).
 *
 * <p>Every check calls the real {@link VecFmaOps#fma} helper with the exact
 * frozen signature {@code fma(Kind, FmaOp, Object, Object, Object)}. The
 * helper is adopted by Main; this file declares no stub and compiles against
 * the adopted helper at integration (frozen reference SHA
 * {@code 827e959e0030...}; method shapes and Kinds match the reviewed ABI).
 *
 * <p>Contract under test: all four formulas ({@code FMADD x*y+z},
 * {@code FMSUB x*y-z}, {@code FNMADD -x*y+z}, {@code FNMSUB -x*y-z}) use a
 * genuine single-rounding fused operation per lane ({@code Math.fma} for both
 * widths); non-NaN result bits are exact, including signed zeros, infinities,
 * min/max boundaries, and subnormals; NaN results (input NaN, {@code inf*0},
 * {@code inf-inf}) are classification-only. Expected bits below were frozen
 * from the committed scalar oracle semantics (scalar fused primops, IEEE
 * single rounding); every edge lane is exactly representable or
 * classification-obvious so no rounding simulation is needed to re-derive it.
 *
 * <p>Structure is per-kind loops over all six float shapes
 * ({@code F32x4/F32x8/F32x16/F64x2/F64x4/F64x8}) with no 6x copy-paste:
 * formulas (fused-proof + exact + signed-zero lanes cycled to fill N),
 * tiled 16-lane edge tables (infinities, signed zeros, three NaN payloads per
 * width in x/y/z positions, MAX/MIN boundaries, subnormals), broadcast
 * dispatch, and validation. Deterministic, single-threaded.
 *
 * <p>Prior-slice relationship (extend, never weaken): the broadcast
 * {@code fma-kind-*} rows (24) and the six {@code fma-reject-*} rows are
 * preserved verbatim; the width-specific formula rows ({@code fma-fmadd-f32},
 * ..., 8), the {@code fma-f64-edge/nan/inf} rows (3), and the width-specific
 * {@code fma-edge-*} rows (4) are superseded by per-kind loops that run the
 * identical lanes and expected bits on the original kinds and extend the same
 * patterns to the remaining float shapes (notably {@code F32x8/F32x16/F64x8},
 * which previously carried broadcast-only coverage).
 *
 * <p>Check budget: formulas 24 + edge 84 + broadcast 24 + validation 6 = 138.
 *
 * <p>Failure handling follows the committed {@code NandResumeCheck} pattern:
 * every check prints {@code ok}/{@code FAIL} with a first-mismatch detail,
 * failures accumulate instead of aborting at the first one, and
 * {@code main} exits 1 when any check fails.
 */
public final class VecFmaCheck {
  private VecFmaCheck() {}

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

  // Fused-proof constants (preserved bit-for-bit from the prior slice).
  // Float: (2^24-1)^2 = 2^48-2^25+1, so x*y+ZNEG / x*y-ZPOS is exactly +1
  // and the negated forms exactly -1. Double: (2^53-1)^2 = 2^106-2^54+1.
  private static final int F_BIG = 0x4B7FFFFF; // 16777215.0f
  private static final int F_ZPOS = 0x577FFFFE; // 2^48-2^25
  private static final int F_ZNEG = 0xD77FFFFE; // -(2^48-2^25)
  private static final long D_BIG = 0x433FFFFFFFFFFFFFL; // 2^53-1
  private static final long D_ZPOS = 0x468FFFFFFFFFFFFEL; // 2^106-2^54
  private static final long D_ZNEG = 0xC68FFFFFFFFFFFFEL; // -(2^106-2^54)

  private static final VecCarrier.Kind[] FLOAT_KINDS = {
      VecCarrier.Kind.F32x4, VecCarrier.Kind.F32x8, VecCarrier.Kind.F32x16,
      VecCarrier.Kind.F64x2, VecCarrier.Kind.F64x4, VecCarrier.Kind.F64x8};

  /**
   * Formula rows for every float kind x every op. Each lane cycles one of
   * four patterns: simple exact (2*3+/-4), fused proof (BIG*BIG+Z = +/-1),
   * exact +0 cancellation (1*1-1), and -0 (signed-zero products/sums). For
   * {@code F32x4} the four lanes are exactly the prior formula lanes; for
   * {@code F64x2} the first two lanes are exactly the prior formula lanes.
   */
  private static void formulasPerKind() {
    VecFmaOps.FmaOp[] ops = VecFmaOps.FmaOp.values();
    for (VecCarrier.Kind k : FLOAT_KINDS) {
      boolean f32 = k.elemBits == 32;
      long two = f32 ? 0x40000000L : 0x4000000000000000L;
      long three = f32 ? 0x40400000L : 0x4008000000000000L;
      long four = f32 ? 0x40800000L : 0x4010000000000000L;
      long one = f32 ? 0x3F800000L : 0x3FF0000000000000L;
      long negOne = f32 ? 0xBF800000L : 0xBFF0000000000000L;
      long five = f32 ? 0x40A00000L : 0x4014000000000000L;
      long p0 = 0L;
      long n0 = f32 ? 0x80000000L : 0x8000000000000000L;
      long ten = f32 ? 0x41200000L : 0x4024000000000000L;
      long negTwo = f32 ? 0xC0000000L : 0xC000000000000000L;
      long negTen = f32 ? 0xC1200000L : 0xC024000000000000L;
      long big = f32 ? (F_BIG & 0xFFFF_FFFFL) : D_BIG;
      long zpos = f32 ? (F_ZPOS & 0xFFFF_FFFFL) : D_ZPOS;
      long zneg = f32 ? (F_ZNEG & 0xFFFF_FFFFL) : D_ZNEG;
      // Indexed by op ordinal: FMADD, FMSUB, FNMADD, FNMSUB.
      long[] zf = {zneg, zpos, zpos, zneg};
      long[] zc = {negOne, one, one, negOne};
      long[] x3 = {n0, n0, p0, p0};
      long[] z3 = {n0, p0, n0, p0};
      long[] want0 = {ten, two, negTwo, negTen};
      long[] want1 = {one, one, negOne, negOne};
      int n = k.lanes;
      for (int o = 0; o < ops.length; o++) {
        long[] x = new long[n];
        long[] y = new long[n];
        long[] z = new long[n];
        long[] w = new long[n];
        for (int i = 0; i < n; i++) {
          int p = i % 4;
          if (p == 0) {
            x[i] = two;
            y[i] = three;
            z[i] = four;
            w[i] = want0[o];
          } else if (p == 1) {
            x[i] = big;
            y[i] = big;
            z[i] = zf[o];
            w[i] = want1[o];
          } else if (p == 2) {
            x[i] = one;
            y[i] = one;
            z[i] = zc[o];
            w[i] = p0;
          } else {
            x[i] = x3[o];
            y[i] = five;
            z[i] = z3[o];
            w[i] = n0;
          }
        }
        VecCarrier r = VecFmaOps.fma(k, ops[o],
            VecCarrier.of(k, x), VecCarrier.of(k, y), VecCarrier.of(k, z));
        long[] lanes = r.lanes();
        boolean ok = r.kind() == k;
        String detail = ok ? "" : "kind " + r.kind();
        for (int i = 0; ok && i < n; i++) {
          if (lanes[i] != w[i]) {
            ok = false;
            detail = "lane " + i + " got " + Long.toHexString(lanes[i])
                + " want " + Long.toHexString(w[i]);
          }
        }
        check("fma-formula-" + k.name() + "-" + ops[o].name(), ok, detail);
      }
    }
  }

  // F32 16-lane edge table. Lanes 0-3 preserve the prior F32x4 edge triple
  // bit-for-bit (NaN lanes assert classification-only via F32_NAN).
  private static final long[] F32_EX = {
      0x7F800000L, // 0: +inf; inf*0 -> NaN
      0x7FC12345L, // 1: quiet-NaN payload; input NaN -> NaN
      0x00000001L, // 2: min subnormal; x0.5 halfway underflow -> +0/-0
      0x80000000L, // 3: -0; signed-zero lane
      0x7F800000L, // 4: +inf; inf*finite -> +/-inf
      0xFF800000L, // 5: -inf; inf-inf -> NaN on add-forms
      0x40000000L, // 6: 2.0; z-lane NaN dominates
      0x3F800000L, // 7: 1.0; y-lane NaN dominates
      0x7F7FFFFFL, // 8: +MAX; x1 exact
      0x7F7FFFFFL, // 9: +MAX; x2 overflows to inf
      0x00800000L, // 10: min normal; halves to exact subnormal 0x00400000
      0x007FFFFFL, // 11: max subnormal; x1 exact
      0x00000000L, // 12: +0; zero*zero signs
      0x40400000L, // 13: 3.0; finite*zero signs
      0xFF7FFFFFL, // 14: -MAX; x1 exact
      0x3FC00000L, // 15: 1.5; exact 1.5*2-3 cancellation
  };
  private static final long[] F32_EY = {
      0x00000000L, 0x3F800000L, 0x3F000000L, 0x40A00000L,
      0x40000000L, 0x40000000L, 0x40400000L, 0x7F800001L,
      0x3F800000L, 0x40000000L, 0x3F000000L, 0x3F800000L,
      0x00000000L, 0x00000000L, 0x3F800000L, 0x40000000L,
  };
  private static final long[] F32_EZ = {
      0x3F800000L, 0x3F800000L, 0x00000000L, 0x80000000L,
      0x3F800000L, 0x7F800000L, 0xFFC00001L, 0x00000000L,
      0x00000000L, 0x00000000L, 0x00000000L, 0x00000000L,
      0x00000000L, 0x80000000L, 0x00000000L, 0xC0400000L,
  };
  // Expected bits per op (rows FMADD, FMSUB, FNMADD, FNMSUB); 0 marks a
  // NaN lane whose payload is asserted classification-only via F32_NAN.
  private static final long[][] F32_WANT = {
      {0L, 0L, 0x00000000L, 0x80000000L,
          0x7F800000L, 0L, 0L, 0L,
          0x7F7FFFFFL, 0x7F800000L, 0x00400000L, 0x007FFFFFL,
          0x00000000L, 0x00000000L, 0xFF7FFFFFL, 0x00000000L},
      {0L, 0L, 0x00000000L, 0x00000000L,
          0x7F800000L, 0xFF800000L, 0L, 0L,
          0x7F7FFFFFL, 0x7F800000L, 0x00400000L, 0x007FFFFFL,
          0x00000000L, 0x00000000L, 0xFF7FFFFFL, 0x40C00000L},
      {0L, 0L, 0x80000000L, 0x00000000L,
          0xFF800000L, 0x7F800000L, 0L, 0L,
          0xFF7FFFFFL, 0xFF800000L, 0x80400000L, 0x807FFFFFL,
          0x00000000L, 0x80000000L, 0x7F7FFFFFL, 0xC0C00000L},
      {0L, 0L, 0x80000000L, 0x00000000L,
          0xFF800000L, 0L, 0L, 0L,
          0xFF7FFFFFL, 0xFF800000L, 0x80400000L, 0x807FFFFFL,
          0x80000000L, 0x00000000L, 0x7F7FFFFFL, 0x00000000L},
  };
  private static final boolean[][] F32_NAN = {
      {true, true, false, false, false, true, true, true,
          false, false, false, false, false, false, false, false},
      {true, true, false, false, false, false, true, true,
          false, false, false, false, false, false, false, false},
      {true, true, false, false, false, false, true, true,
          false, false, false, false, false, false, false, false},
      {true, true, false, false, false, true, true, true,
          false, false, false, false, false, false, false, false},
  };

  // F64 16-lane edge table. Lanes 0-3 preserve the prior F64x4 edge lanes,
  // lanes 4-5 the prior F64x2 NaN lanes, and lanes 6-7 the prior F64x2
  // infinity lanes; each is extended here from its single prior op to all
  // four ops with exact (non-NaN) or classification-only (NaN) expectations.
  private static final long[] F64_EX = {
      0x8000000000000000L, // 0: -0; signed-zero lane
      0x7FF0000000000000L, // 1: +inf; inf*finite -> +/-inf
      0x7FF8123456789ABCL, // 2: NaN payload; input NaN -> NaN
      0x3FF0000000000000L, // 3: 1.0; exact 1*1-1
      0xFFF0000000000000L, // 4: -inf; -inf+inf -> NaN on add-forms
      0x7FF0000000000000L, // 5: +inf; inf*0 -> NaN
      0x7FF0000000000000L, // 6: +inf; inf-inf -> NaN on add-forms
      0xFFF0000000000000L, // 7: -inf; -inf*finite -> -/+inf
      0x7FEFFFFFFFFFFFFFL, // 8: +MAX; x1 exact
      0x7FEFFFFFFFFFFFFFL, // 9: +MAX; x2 overflows to inf
      0x0010000000000000L, // 10: min normal; halves to exact subnormal
      0x0000000000000001L, // 11: min subnormal; x1 exact
      0x0000000000000001L, // 12: min subnormal; halfway underflow -> +0/-0
      0x4000000000000000L, // 13: 2.0; y-lane NaN dominates
      0xFFEFFFFFFFFFFFFFL, // 14: -MAX; x1 exact
      0x4000000000000000L, // 15: 2.0; z-lane NaN dominates
  };
  private static final long[] F64_EY = {
      0x4014000000000000L, 0x4000000000000000L,
      0x3FF0000000000000L, 0x3FF0000000000000L,
      0x3FF0000000000000L, 0x0000000000000000L,
      0x3FF0000000000000L, 0x4000000000000000L,
      0x3FF0000000000000L, 0x4000000000000000L,
      0x3FE0000000000000L, 0x3FF0000000000000L,
      0x3FE0000000000000L, 0x7FF0000000000001L,
      0x3FF0000000000000L, 0x4008000000000000L,
  };
  private static final long[] F64_EZ = {
      0x8000000000000000L, 0x0000000000000000L,
      0x0000000000000000L, 0xBFF0000000000000L,
      0x7FF0000000000000L, 0x3FF0000000000000L,
      0xFFF0000000000000L, 0x0000000000000000L,
      0x0000000000000000L, 0x0000000000000000L,
      0x0000000000000000L, 0x0000000000000000L,
      0x0000000000000000L, 0x4008000000000000L,
      0x0000000000000000L, 0xFFF8000000000001L,
  };
  private static final long[][] F64_WANT = {
      {0x8000000000000000L, 0x7FF0000000000000L, 0L, 0x0000000000000000L,
          0L, 0L, 0L, 0xFFF0000000000000L,
          0x7FEFFFFFFFFFFFFFL, 0x7FF0000000000000L,
          0x0008000000000000L, 0x0000000000000001L,
          0x0000000000000000L, 0L, 0xFFEFFFFFFFFFFFFFL, 0L},
      {0x0000000000000000L, 0x7FF0000000000000L, 0L, 0x4000000000000000L,
          0xFFF0000000000000L, 0L, 0x7FF0000000000000L, 0xFFF0000000000000L,
          0x7FEFFFFFFFFFFFFFL, 0x7FF0000000000000L,
          0x0008000000000000L, 0x0000000000000001L,
          0x0000000000000000L, 0L, 0xFFEFFFFFFFFFFFFFL, 0L},
      {0x0000000000000000L, 0xFFF0000000000000L, 0L, 0xC000000000000000L,
          0x7FF0000000000000L, 0L, 0xFFF0000000000000L, 0x7FF0000000000000L,
          0xFFEFFFFFFFFFFFFFL, 0xFFF0000000000000L,
          0x8008000000000000L, 0x8000000000000001L,
          0x8000000000000000L, 0L, 0x7FEFFFFFFFFFFFFFL, 0L},
      {0x0000000000000000L, 0xFFF0000000000000L, 0L, 0x0000000000000000L,
          0L, 0L, 0L, 0x7FF0000000000000L,
          0xFFEFFFFFFFFFFFFFL, 0xFFF0000000000000L,
          0x8008000000000000L, 0x8000000000000001L,
          0x8000000000000000L, 0L, 0x7FEFFFFFFFFFFFFFL, 0L},
  };
  private static final boolean[][] F64_NAN = {
      {false, false, true, false, true, true, true, false,
          false, false, false, false, false, true, false, true},
      {false, false, true, false, false, true, false, false,
          false, false, false, false, false, true, false, true},
      {false, false, true, false, false, true, false, false,
          false, false, false, false, false, true, false, true},
      {false, false, true, false, true, true, true, false,
          false, false, false, false, false, true, false, true},
  };

  /**
   * Edge rows for every float kind x every op. The 16-lane width table is
   * tiled across {@code 16/N} vectors so every shape covers all 16 edge
   * lanes (F32x4/F32x8/F32x16 run 4/2/1 groups; F64x2/F64x4/F64x8 run
   * 8/4/2 groups). NaN lanes assert classification-only; all other lanes
   * assert exact bits.
   */
  private static void edgePerKind() {
    VecFmaOps.FmaOp[] ops = VecFmaOps.FmaOp.values();
    for (VecCarrier.Kind k : FLOAT_KINDS) {
      boolean f32 = k.elemBits == 32;
      long[] ex = f32 ? F32_EX : F64_EX;
      long[] ey = f32 ? F32_EY : F64_EY;
      long[] ez = f32 ? F32_EZ : F64_EZ;
      long[][] want = f32 ? F32_WANT : F64_WANT;
      boolean[][] nan = f32 ? F32_NAN : F64_NAN;
      int n = k.lanes;
      int groups = ex.length / n;
      for (int o = 0; o < ops.length; o++) {
        for (int g = 0; g < groups; g++) {
          long[] x = new long[n];
          long[] y = new long[n];
          long[] z = new long[n];
          for (int i = 0; i < n; i++) {
            x[i] = ex[g * n + i];
            y[i] = ey[g * n + i];
            z[i] = ez[g * n + i];
          }
          VecCarrier r = VecFmaOps.fma(k, ops[o],
              VecCarrier.of(k, x), VecCarrier.of(k, y), VecCarrier.of(k, z));
          long[] lanes = r.lanes();
          boolean ok = r.kind() == k;
          String detail = ok ? "" : "kind " + r.kind();
          for (int i = 0; ok && i < n; i++) {
            int t = g * n + i;
            if (nan[o][t]) {
              boolean isNan;
              if (f32) {
                isNan = Float.isNaN(Float.intBitsToFloat((int) lanes[i]));
              } else {
                isNan = Double.isNaN(Double.longBitsToDouble(lanes[i]));
              }
              if (!isNan) {
                ok = false;
                detail = "lane " + t + " not NaN: "
                    + Long.toHexString(lanes[i]);
              }
            } else if (lanes[i] != want[o][t]) {
              ok = false;
              detail = "lane " + t + " got " + Long.toHexString(lanes[i])
                  + " want " + Long.toHexString(want[o][t]);
            }
          }
          check("fma-edge-" + k.name() + "-" + ops[o].name() + "-g" + g,
              ok, detail);
        }
      }
    }
  }

  private static void allKinds() {
    // Every float kind x every op over exact broadcast triples, mirroring
    // the per-name Kind dispatch the 24 concrete primops will use.
    // Preserved verbatim from the prior slice (names and expectations).
    VecCarrier.Kind[] kinds = {VecCarrier.Kind.F32x4, VecCarrier.Kind.F32x8,
        VecCarrier.Kind.F32x16, VecCarrier.Kind.F64x2, VecCarrier.Kind.F64x4,
        VecCarrier.Kind.F64x8};
    VecFmaOps.FmaOp[] ops = VecFmaOps.FmaOp.values();
    for (VecCarrier.Kind k : kinds) {
      boolean f32 = k.elemBits == 32;
      long b2 = f32 ? 0x40000000L : 0x4000000000000000L;
      long b3 = f32 ? 0x40400000L : 0x4008000000000000L;
      long b4 = f32 ? 0x40800000L : 0x4010000000000000L;
      long[] want = f32
          ? new long[] {0x41200000L, 0x40000000L, 0xC0000000L, 0xC1200000L}
          : new long[] {0x4024000000000000L, 0x4000000000000000L,
              0xC000000000000000L, 0xC024000000000000L};
      for (int o = 0; o < ops.length; o++) {
        VecCarrier r = VecFmaOps.fma(k, ops[o],
            VecCarrier.broadcast(k, b2), VecCarrier.broadcast(k, b3),
            VecCarrier.broadcast(k, b4));
        VecCarrier wantV = VecCarrier.broadcast(k, want[o]);
        boolean ok = r.equals(wantV);
        String detail = "";
        if (!ok) {
          detail = "got " + java.util.Arrays.toString(r.lanes())
              + " want " + java.util.Arrays.toString(wantV.lanes());
        }
        check("fma-kind-" + k.name() + "-" + ops[o].name(), ok, detail);
      }
    }
  }

  private static void validation() {
    // Preserved verbatim from the prior slice.
    VecCarrier v = VecCarrier.broadcast(VecCarrier.Kind.F32x4, 0x3F800000L);
    VecCarrier w = VecCarrier.broadcast(VecCarrier.Kind.F32x8, 0x3F800000L);
    VecCarrier i = VecCarrier.broadcast(VecCarrier.Kind.I32x4, 1L);
    boolean nullKind = false;
    try {
      VecFmaOps.fma(null, VecFmaOps.FmaOp.FMADD, v, v, v);
    } catch (IllegalArgumentException expected) {
      nullKind = true;
    }
    check("fma-reject-null-kind", nullKind, "null kind accepted");
    boolean intKind = false;
    try {
      VecFmaOps.fma(VecCarrier.Kind.I32x4, VecFmaOps.FmaOp.FMADD, i, i, i);
    } catch (IllegalArgumentException expected) {
      intKind = true;
    }
    check("fma-reject-int-kind", intKind, "int kind accepted");
    boolean nullOp = false;
    try {
      VecFmaOps.fma(VecCarrier.Kind.F32x4, null, v, v, v);
    } catch (IllegalArgumentException expected) {
      nullOp = true;
    }
    check("fma-reject-null-op", nullOp, "null op accepted");
    boolean mismatch = false;
    try {
      VecFmaOps.fma(VecCarrier.Kind.F32x4, VecFmaOps.FmaOp.FMADD, v, w, v);
    } catch (IllegalArgumentException expected) {
      mismatch = true;
    }
    check("fma-reject-kind-mismatch", mismatch, "mismatched kinds accepted");
    boolean nonCarrier = false;
    try {
      VecFmaOps.fma(VecCarrier.Kind.F32x4, VecFmaOps.FmaOp.FMADD, v, "x", v);
    } catch (IllegalArgumentException expected) {
      nonCarrier = true;
    }
    check("fma-reject-non-carrier", nonCarrier, "non-carrier accepted");
    boolean nullOperand = false;
    try {
      VecFmaOps.fma(VecCarrier.Kind.F32x4, VecFmaOps.FmaOp.FMADD, v, v, null);
    } catch (IllegalArgumentException expected) {
      nullOperand = true;
    }
    check("fma-reject-null-operand", nullOperand, "null operand accepted");
  }

  public static void main(String[] args) {
    formulasPerKind();
    edgePerKind();
    allKinds();
    validation();
    System.out.println("VecFmaCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
