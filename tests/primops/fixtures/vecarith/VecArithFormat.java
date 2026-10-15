// SPDX-License-Identifier: Apache-2.0
/**
 * Pure JVM-leg formatter and observation grid for the Goal 0024 SIMD-ARITH
 * scalar-model differential (frozen edge policy ARITH-FP-EDGE-001).
 *
 * <p>Frozen edge policy ARITH-FP-EDGE-001:
 *
 * <ul>
 *   <li>Non-NaN lanes (including +0, -0, +Inf, -Inf, subnormals and every
 *   finite value) compare as EXACT unsigned bit patterns. No tolerances,
 *   no normalization: signed zeros stay distinct.</li>
 *   <li>NaN lanes compare by CLASSIFICATION ONLY ({@code isNaN} on the
 *   actual result bits at the lane's element width). Payload and sign bits
 *   are hardware-defined and documented target-defined; no NaN
 *   payload/sign promise is made.</li>
 *   <li>Negation carries NO all-backend raw-bit parity claim for NaN lanes:
 *   native backends lower vector negation differently (x86 sign-bit XOR vs
 *   LLVM -0-minus-operand), so NaN negation agrees on classification only.
 *   Non-NaN negation is bit-exact.</li>
 *   <li>Raw STORAGE is always exact: carriers hold canonical raw bits and
 *   storage operations never convert through floating values.</li>
 * </ul>
 *
 * <p>The differential driver ({@code VecArithJvmDriver}, {@code
 * VecArithEdgeJvmDriver}; coordinator heavy) classifies the ACTUAL
 * compiled-entry result bits per element width through {@link
 * #formatLane}. It NEVER calls the imported scalar {@code isNanEntry} to
 * label vector output: doing so would mask a finite/garbage vector result
 * at a scalar-expected NaN case. Operand/grid definitions are shared with
 * the scalar model; the output truth is never shared.
 *
 * <p>No dependencies on the RTS or compiler modules: this file compiles
 * standalone and self-tests ({@code --selftest}) with {@code javac} plus a
 * sandbox JVM.
 */
public final class VecArithFormat {
  private VecArithFormat() {}

  /** Lane counts in pinned ALL_VECTOR_TYPES order (kinds 0..29). */
  static final int[] LANES = {
      16, 8, 4, 2, 32, 16, 8, 4, 64, 32, 16, 8,
      16, 8, 4, 2, 32, 16, 8, 4, 64, 32, 16, 8,
      4, 2, 8, 4, 16, 8,
  };

  /**
   * Width classes in pinned kind order: 0 = I8, 1 = I16, 2 = I32, 3 = I64,
   * 4 = W8, 5 = W16, 6 = W32, 7 = W64, 8 = F32, 9 = F64.
   */
  static final int[] WCLASS = {
      0, 1, 2, 3, 0, 1, 2, 3, 0, 1, 2, 3,
      4, 5, 6, 7, 4, 5, 6, 7, 4, 5, 6, 7,
      8, 9, 8, 9, 8, 9,
  };

  /** Width class constants for {@link #formatLane}. */
  public static final int W_F32 = 8;

  /** Width class constants for {@link #formatLane}. */
  public static final int W_F64 = 9;

  /** Main observation grid: n = op*100000 + kind*100 + lane, 0..402963. */
  public static final int GRID_MAX = 402963;

  /** Exact size of the main validity grid (asserted by {@code --selftest}). */
  public static final int GRID_VALID = 1680;

  /** Case-selector count: sel 0..9 traverses the full 10-case corpus. */
  public static final int EDGE_SELS = 10;

  /**
   * Focused edge grid: n = sel*1000 + tier*100 + lane, sel 0..9, tiers
   * 0..5 in pinned FP-kind order (FloatX4, DoubleX2, FloatX8, DoubleX4,
   * FloatX16, DoubleX8). Every tier visits the full corpus across sels.
   */
  public static final int EDGE_MAX = 9515;

  /**Bounce grid base: m = 10000 + n, 10000..19515. */
  public static final int BOUNCE_BASE = 10000;

  /** Bounce grid top (inclusive). */
  public static final int BOUNCE_MAX = 19515;

  /** Edge valid lines per grid (edge grid and bounce grid each). */
  public static final int EDGE_VALID_EACH = 420;

  /** Edge tier lane counts ({@code {4, 2, 8, 4, 16, 8}}). */
  static final int[] EDGE_LANES = {4, 2, 8, 4, 16, 8};

  /** Edge tier width classes (F32, F64, F32, F64, F32, F64). */
  static final int[] EDGE_WCLASS = {W_F32, W_F64, W_F32, W_F64, W_F32, W_F64};

  public static int opOf(int n) {
    return n / 100000;
  }

  public static int kindOf(int n) {
    return (n % 100000) / 100;
  }

  public static int laneOf(int n) {
    return n % 100;
  }

  /**
   * 1 iff n names a real (op, kind, lane) triple of this slice, mirroring
   * {@code VecArithScalar.validEntry} exactly (plus/minus/times all 30
   * kinds, divide the 6 float/double kinds, negate the 18 signed kinds).
   */
  public static boolean validEntry(int n) {
    int op = opOf(n);
    int kind = kindOf(n);
    int lane = laneOf(n);
    if (op < 0 || op > 4 || kind < 0 || kind > 29 || lane < 0 || lane >= LANES[kind]) {
      return false;
    }
    if (op == 3 && kind < 24) {
      return false;
    }
    if (op == 4 && kind > 11 && kind < 24) {
      return false;
    }
    return true;
  }

  public static int edgeSelOf(int n) {
    return n / 1000;
  }

  public static int edgeTierOf(int n) {
    return (n % 1000) / 100;
  }

  public static int edgeLaneOf(int n) {
    return n % 100;
  }

  /** 1 iff n names a real (sel, tier, lane) edge triple (sel 0..9, tiers 0..5). */
  public static boolean validEdge(int n) {
    int sel = edgeSelOf(n);
    int tier = edgeTierOf(n);
    int lane = edgeLaneOf(n);
    return sel >= 0 && sel <= 9 && tier >= 0 && tier <= 5 && lane >= 0 && lane < EDGE_LANES[tier];
  }

  /** 1 iff m names a real bounce triple (10000 + edge grid). */
  public static boolean validBounce(int m) {
    return m >= BOUNCE_BASE && validEdge(m - BOUNCE_BASE);
  }

  /**
   * Formats ACTUAL compiled-entry result bits: the NaN token iff the lane
   * is NaN at its element width (F32 reads the low 32 bits, F64 all 64),
   * else the exact unsigned decimal of the 64-bit pattern. Integer lanes
   * are never NaN. No tolerances, no normalization.
   */
  public static String formatLane(int wclass, long bits) {
    if (wclass == W_F32) {
      if (Float.isNaN(Float.intBitsToFloat((int) bits))) {
        return "NaN";
      }
      return Long.toUnsignedString(bits);
    }
    if (wclass == W_F64) {
      if (Double.isNaN(Double.longBitsToDouble(bits))) {
        return "NaN";
      }
      return Long.toUnsignedString(bits);
    }
    return Long.toUnsignedString(bits);
  }

  /** Formats an actual edge-tier result lane (per-tier F32/F64 width). */
  public static String formatEdgeLane(int tier, long bits) {
    return formatLane(EDGE_WCLASS[tier], bits);
  }

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  /**
   * Standalone pins: grid mechanics (exact 1680 with per-op subcounts, edge
   * 420+420), formatter edges per width (including -Inf/-subnormal/sNaN
   * patterns), per-tier lane boundaries, the selector-design property
   * (every tier traverses the full 10-case corpus across sels; narrow
   * F64x2 provably needs the selector), and the IEEE identities behind the
   * focused edge-operand design (0/0 NaN, 1/+Inf +0, min-normal/2
   * +subnormal, 1/+0 +Inf, 3/2 1.5, 1/-0 -Inf, -min-normal/2 -subnormal,
   * 1/-Inf -0, qNaN/2 NaN, sNaN/2 NaN, all exact/class-only). These verify
   * the DESIGN on the JVM; compiled output truth stays in the heavy
   * differential.
   */
  private static void selftest() {
    int valid = 0;
    int[] perOp = new int[5];
    for (int n = 0; n <= GRID_MAX; n++) {
      if (validEntry(n)) {
        valid++;
        perOp[opOf(n)]++;
      }
    }
    check("grid-valid-1680", valid == GRID_VALID);
    check("grid-plus-462", perOp[0] == 462);
    check("grid-minus-462", perOp[1] == 462);
    check("grid-times-462", perOp[2] == 462);
    check("grid-divide-42", perOp[3] == 42);
    check("grid-negate-252", perOp[4] == 252);
    check("grid-rejects-op5", !validEntry(500000));
    check("grid-rejects-kind30", !validEntry(3000));
    check("grid-rejects-div-int", !validEntry(300000));
    check("grid-rejects-neg-word", !validEntry(401200));
    check("grid-rejects-lane-overflow", !validEntry(16));
    int edge = 0;
    for (int n = 0; n <= EDGE_MAX; n++) {
      if (validEdge(n)) {
        edge++;
      }
    }
    int bounce = 0;
    for (int m = BOUNCE_BASE; m <= BOUNCE_MAX; m++) {
      if (validBounce(m)) {
        bounce++;
      }
    }
    check("edge-valid-420", edge == EDGE_VALID_EACH);
    check("bounce-valid-420", bounce == EDGE_VALID_EACH);
    check("edge-rejects-tier6", !validEdge(600));
    check("edge-rejects-sel10", !validEdge(10000));
    check("edge-tier0-top-lane3", validEdge(3) && !validEdge(4));
    check("edge-tier1-top-lane1", validEdge(101) && !validEdge(102));
    check("edge-tier2-top-lane7", validEdge(207) && !validEdge(208));
    check("edge-tier3-top-lane3", validEdge(303) && !validEdge(304));
    check("edge-tier4-top-lane15", validEdge(415) && !validEdge(416));
    check("edge-tier5-top-lane7", validEdge(507) && !validEdge(508));
    check("edge-sel9-tier5-top-lane7", validEdge(9507) && !validEdge(9508));
    check("edge-sel9-tier1-narrow-top-lane1", validEdge(9101) && !validEdge(9102));
    // Selector design (mirrors VecArithEdges.selCase): case (i + s) % 10;
    // every tier must traverse the full 10-case corpus across sels.
    for (int t = 0; t < 6; t++) {
      boolean[] seen = new boolean[10];
      for (int s = 0; s < 10; s++) {
        for (int i = 0; i < EDGE_LANES[t]; i++) {
          seen[(i + s) % 10] = true;
        }
      }
      boolean full = true;
      for (int c = 0; c < 10; c++) {
        full &= seen[c];
      }
      check("edge-tier" + t + "-covers-full-corpus", full);
    }
    // Wide tier covers the corpus in every single selector observation;
    // narrow F64x2 provably needs the selector (one observation holds 2).
    boolean wideFull = true;
    for (int s = 0; s < 10; s++) {
      boolean[] seen = new boolean[10];
      for (int i = 0; i < EDGE_LANES[4]; i++) {
        seen[(i + s) % 10] = true;
      }
      for (int c = 0; c < 10; c++) {
        wideFull &= seen[c];
      }
    }
    check("edge-tier4-every-sel-full", wideFull);
    boolean[] narrowSel0 = new boolean[10];
    for (int i = 0; i < EDGE_LANES[1]; i++) {
      narrowSel0[(i + 0) % 10] = true;
    }
    int narrowCount = 0;
    for (int c = 0; c < 10; c++) {
      narrowCount += narrowSel0[c] ? 1 : 0;
    }
    check("edge-tier1-sel0-not-full", narrowCount == 2);
    // Formatter edges (exact tokens, no normalization).
    check("fmt-f32-nan", formatLane(W_F32, 0x7FC00000L).equals("NaN"));
    check("fmt-f32-nan-neg-payload", formatLane(W_F32, 0xFFC00001L).equals("NaN"));
    check("fmt-f32-snan-bits", formatLane(W_F32, 0x7F800001L).equals("NaN"));
    check("fmt-f32-poszero", formatLane(W_F32, 0x00000000L).equals("0"));
    check("fmt-f32-negzero", formatLane(W_F32, 0x80000000L).equals("2147483648"));
    check("fmt-f32-posinf", formatLane(W_F32, 0x7F800000L).equals("2139095040"));
    check("fmt-f32-neginf", formatLane(W_F32, 0xFF800000L).equals("4286578688"));
    check("fmt-f32-negsubnormal", formatLane(W_F32, 0x80400000L).equals("2151677952"));
    check("fmt-f32-1.5", formatLane(W_F32, 0x3FC00000L).equals("1069547520"));
    check("fmt-f64-nan", formatLane(W_F64, 0x7FF8000000000000L).equals("NaN"));
    check("fmt-f64-nan-payload", formatLane(W_F64, 0xFFF0000000000001L).equals("NaN"));
    check("fmt-f64-snan-bits", formatLane(W_F64, 0x7FF0000000000001L).equals("NaN"));
    check("fmt-f64-negzero", formatLane(W_F64, 0x8000000000000000L).equals("9223372036854775808"));
    check("fmt-f64-posinf", formatLane(W_F64, 0x7FF0000000000000L).equals("9218868437227405312"));
    check("fmt-f64-neginf", formatLane(W_F64, 0xFFF0000000000000L).equals("18442240474082181120"));
    check("fmt-f64-negsubnormal",
        formatLane(W_F64, 0x8008000000000000L).equals("9225623836668461056"));
    check("fmt-i64-max", formatLane(3, 0xFFFFFFFFFFFFFFFFL).equals("18446744073709551615"));
    check("fmt-i64-min", formatLane(3, 0x8000000000000000L).equals("9223372036854775808"));
    check("fmt-w8", formatLane(4, 255L).equals("255"));
    check("fmt-edge-tier0-nan", formatEdgeLane(0, 0x7FC00000L).equals("NaN"));
    check("fmt-edge-tier0-neginf", formatEdgeLane(0, 0xFF800000L).equals("4286578688"));
    check("fmt-edge-tier1-subnormal", formatEdgeLane(1, 0x0008000000000000L).equals("2251799813685248"));
    check("fmt-edge-tier1-negsubnormal",
        formatEdgeLane(1, 0x8008000000000000L).equals("9225623836668461056"));
    check("fmt-edge-tier4-negzero", formatEdgeLane(4, 0x80000000L).equals("2147483648"));
    check("fmt-edge-tier5-nan", formatEdgeLane(5, 0xFFF8000000000000L).equals("NaN"));
    // Edge-operand design identities (IEEE 754, exact on this JVM).
    float fNaN = Float.intBitsToFloat(0) / Float.intBitsToFloat(0);
    check("edge-f32-zero-zero-nan", Float.isNaN(fNaN));
    float fZero = 1.0f / Float.intBitsToFloat(0x7F800000);
    check("edge-f32-one-inf-poszero", Float.floatToRawIntBits(fZero) == 0x00000000);
    float fSub = Float.intBitsToFloat(0x00800000) / 2.0f;
    check("edge-f32-minnormal-half-subnormal", Float.floatToRawIntBits(fSub) == 0x00400000);
    float fInf = 1.0f / Float.intBitsToFloat(0);
    check("edge-f32-one-zero-inf", Float.floatToRawIntBits(fInf) == 0x7F800000);
    float fSes = 3.0f / 2.0f;
    check("edge-f32-three-half", Float.floatToRawIntBits(fSes) == 0x3FC00000);
    float fNegInf = 1.0f / Float.intBitsToFloat(0x80000000);
    check("edge-f32-one-negzero-neginf", Float.floatToRawIntBits(fNegInf) == 0xFF800000);
    float fNegSub = Float.intBitsToFloat(0x80800000) / 2.0f;
    check("edge-f32-negminnormal-half-negsubnormal",
        Float.floatToRawIntBits(fNegSub) == 0x80400000);
    float fNegZero = 1.0f / Float.intBitsToFloat(0xFF800000);
    check("edge-f32-one-neginf-negzero", Float.floatToRawIntBits(fNegZero) == 0x80000000);
    float fQNaN = Float.intBitsToFloat(0x7FC00000) / 2.0f;
    check("edge-f32-qnan-half-nan", Float.isNaN(fQNaN));
    float fSNaN = Float.intBitsToFloat(0x7F800001) / 2.0f;
    check("edge-f32-snan-half-nan", Float.isNaN(fSNaN));
    double dNaN = Double.longBitsToDouble(0L) / Double.longBitsToDouble(0L);
    check("edge-f64-zero-zero-nan", Double.isNaN(dNaN));
    double dZero = 1.0 / Double.longBitsToDouble(0x7FF0000000000000L);
    check("edge-f64-one-inf-poszero", Double.doubleToRawLongBits(dZero) == 0L);
    double dSub = Double.longBitsToDouble(0x0010000000000000L) / 2.0;
    check("edge-f64-minnormal-half-subnormal",
        Double.doubleToRawLongBits(dSub) == 0x0008000000000000L);
    double dInf = 1.0 / Double.longBitsToDouble(0L);
    check("edge-f64-one-zero-inf",
        Double.doubleToRawLongBits(dInf) == 0x7FF0000000000000L);
    double dSes = 3.0 / 2.0;
    check("edge-f64-three-half", Double.doubleToRawLongBits(dSes) == 0x3FF8000000000000L);
    double dNegInf = 1.0 / Double.longBitsToDouble(0x8000000000000000L);
    check("edge-f64-one-negzero-neginf",
        Double.doubleToRawLongBits(dNegInf) == 0xFFF0000000000000L);
    double dNegSub = Double.longBitsToDouble(0x8010000000000000L) / 2.0;
    check("edge-f64-negminnormal-half-negsubnormal",
        Double.doubleToRawLongBits(dNegSub) == 0x8008000000000000L);
    double dNegZero = 1.0 / Double.longBitsToDouble(0xFFF0000000000000L);
    check("edge-f64-one-neginf-negzero",
        Double.doubleToRawLongBits(dNegZero) == 0x8000000000000000L);
    double dQNaN = Double.longBitsToDouble(0x7FF8000000000000L) / 2.0;
    check("edge-f64-qnan-half-nan", Double.isNaN(dQNaN));
    double dSNaN = Double.longBitsToDouble(0x7FF0000000000001L) / 2.0;
    check("edge-f64-snan-half-nan", Double.isNaN(dSNaN));
    System.out.println("vecarith-format-checks " + checks);
  }

  public static void main(String[] args) {
    if (args.length == 1 && args[0].equals("--selftest")) {
      selftest();
      return;
    }
    System.err.println("usage: VecArithFormat --selftest");
    System.exit(2);
  }
}
