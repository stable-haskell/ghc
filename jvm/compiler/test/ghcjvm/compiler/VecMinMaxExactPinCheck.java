// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Runnable-now pins for the minmax-exact scalar expectations (Goal 0028,
 * MINMAX-FP-001).
 *
 * <p>{@link VecMinMaxExactCheck} is the independent expectation oracle for
 * the staged {@link VecMinMaxExactHaskellCheck} consumer, but nothing
 * executes it until the shared wiring lands. This check closes that gap
 * with no producer dependency: every expectation below is hand-derived from
 * the committed {@code VecMinMaxSelected.hs} builder arms plus
 * MINMAX-FP-001 (either-operand-NaN implies NaN with canonical bits on the
 * bits selection; mixed +0/-0 implies -0 bits for min and +0 bits for max;
 * otherwise exact smaller/larger bits; ties select the shared value), and
 * asserted against the oracle. Derivations ride each pin; a transcription
 * slip fails loudly.
 *
 * <p>Structure: input-word spots corroborate the "shared by construction"
 * input table for the security-critical FP edge rows (all FP builders are
 * byte-identical across widths, audited at authoring); FP pins assert exact
 * MINMAX-FP-001 selections; geometry pins assert the flat case map against
 * the fixture's committed worker comments; integer identities assert tie
 * and order properties over every int/word lane; FP structural sweeps assert
 * the selection, mixed-zero, and NaN-flag properties over every FP lane;
 * and the {@code matches} verdict is probed positive and negative. No
 * native-vector-parity claim is made: FP zero/NaN rows are target-defined
 * legs, still exact-pinned here, never weakened.
 *
 * <p>Check budget: input 9 + FP pins 32 + geometry 17 + int tie 24 +
 * int order 24 + FP select 6 + FP zero 6 + FP nanflag 6 + matches 4 = 128.
 *
 * <p>Failure handling follows the committed {@code NandResumeCheck} pattern:
 * every check prints {@code ok}/{@code FAIL} with a first-mismatch detail,
 * failures accumulate instead of aborting at the first one, and {@code main}
 * exits 1 when any check fails. Deterministic, single-threaded.
 */
public final class VecMinMaxExactPinCheck {
  private VecMinMaxExactPinCheck() {}

  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void expectPin(String name, int shape, int op, int c, int lane,
      long wantBits, boolean wantNan) {
    VecMinMaxExactCheck.Exp e = VecMinMaxExactCheck.expected(shape, op, c, lane);
    boolean ok = e.bits() == wantBits && e.nan() == wantNan;
    check(name, ok, ok ? "" : "got bits=" + Long.toHexString(e.bits())
        + " nan=" + e.nan() + " want bits=" + Long.toHexString(wantBits)
        + " nan=" + wantNan);
  }

  private static void inputSpots() {
    // Hand-derived from the committed bSel arms (plusWord#/timesWord# over
    // the lane index); each literal shows the arm arithmetic.
    check("input-f32a-c3-lane1",
        VecMinMaxExactCheck.bitsA(24, 3, 1) == 0xBF800010L,
        "0xBF800000+1*0x10");
    check("input-f32b-c3-lane1",
        VecMinMaxExactCheck.bitsB(24, 3, 1) == 0x40400100L,
        "0x40400000+1*0x100");
    check("input-f32b-c4-lane1",
        VecMinMaxExactCheck.bitsB(24, 4, 1) == 0x7FC00001L,
        "0x7FC00000+1 (odd lane NaN)");
    check("input-f32a-c5-lane2",
        VecMinMaxExactCheck.bitsA(24, 5, 2) == 0x7FC00002L,
        "0x7FC00000+2");
    check("input-f32b-c5-lane2",
        VecMinMaxExactCheck.bitsB(24, 5, 2) == 0xFFC00002L,
        "0xFFC00000+2");
    check("input-f64a-c3-lane1",
        VecMinMaxExactCheck.bitsA(27, 3, 1) == 0xBFF0000000010000L,
        "0xBFF0000000000000+1*0x10000");
    check("input-f64b-c6-lane1",
        VecMinMaxExactCheck.bitsB(27, 6, 1) == 0x3FF0000000000001L,
        "0x3FF0000000000000+1");
    check("input-i32a-c0-lane3",
        VecMinMaxExactCheck.bitsA(6, 0, 3) == 2L,
        "-7+3*3 (I32x4)");
    check("input-w8b-c1-lane0",
        VecMinMaxExactCheck.bitsB(12, 1, 0) == 0xFFL,
        "wordMax on B even lanes (W8X16)");
  }

  private static void fpPins() {
    int min = VecMinMaxExactCheck.OP_MIN;
    int max = VecMinMaxExactCheck.OP_MAX;
    // FloatX4 (shape 24). c1/c2 mixed zeros both orders; c2 infinities;
    // c3 NaN-in-A (+ finite-order lane 1); c4 NaN-in-B; c5 both-NaN;
    // c6 inf-vs-finite; c7 ties; c0 finite order.
    expectPin("fp-f32-min-c1-l0", 24, min, 1, 0, 0x80000000L, false);
    expectPin("fp-f32-max-c1-l0", 24, max, 1, 0, 0x0L, false);
    expectPin("fp-f32-min-c1-l1", 24, min, 1, 1, 0x80000000L, false);
    expectPin("fp-f32-max-c1-l1", 24, max, 1, 1, 0x0L, false);
    expectPin("fp-f32-min-c2-l2", 24, min, 2, 2, 0xFF800000L, false);
    expectPin("fp-f32-max-c2-l2", 24, max, 2, 2, 0x7F800000L, false);
    expectPin("fp-f32-min-c3-l0", 24, min, 3, 0, 0x7FC00000L, true);
    expectPin("fp-f32-max-c3-l0", 24, max, 3, 0, 0x7FC00000L, true);
    expectPin("fp-f32-min-c3-l1", 24, min, 3, 1, 0xBF800010L, false);
    expectPin("fp-f32-max-c3-l1", 24, max, 3, 1, 0x40400100L, false);
    expectPin("fp-f32-min-c4-l1", 24, min, 4, 1, 0x7FC00000L, true);
    expectPin("fp-f32-max-c5-l0", 24, max, 5, 0, 0x7FC00000L, true);
    expectPin("fp-f32-min-c6-l0", 24, min, 6, 0, 0x3F800000L, false);
    expectPin("fp-f32-max-c6-l0", 24, max, 6, 0, 0x7F800000L, false);
    expectPin("fp-f32-min-c6-l1", 24, min, 6, 1, 0xFF800000L, false);
    expectPin("fp-f32-max-c6-l1", 24, max, 6, 1, 0x3F800001L, false);
    expectPin("fp-f32-min-c7-l2", 24, min, 7, 2, 0x40000642L, false);
    expectPin("fp-f32-max-c7-l2", 24, max, 7, 2, 0x40000642L, false);
    expectPin("fp-f32-min-c0-l0", 24, min, 0, 0, 0xC0400000L, false);
    expectPin("fp-f32-max-c0-l0", 24, max, 0, 0, 0x3F800000L, false);
    // DoubleX2 (shape 27): same classes over the committed double arms.
    expectPin("fp-f64-min-c1-l0", 27, min, 1, 0, 0x8000000000000000L, false);
    expectPin("fp-f64-max-c1-l0", 27, max, 1, 0, 0x0L, false);
    expectPin("fp-f64-min-c2-l2", 27, min, 2, 2, 0xFFF0000000000000L, false);
    expectPin("fp-f64-max-c2-l2", 27, max, 2, 2, 0x7FF0000000000000L, false);
    expectPin("fp-f64-min-c3-l0", 27, min, 3, 0, 0x7FF8000000000000L, true);
    expectPin("fp-f64-min-c3-l1", 27, min, 3, 1, 0xBFF0000000010000L, false);
    expectPin("fp-f64-max-c3-l1", 27, max, 3, 1, 0x4008000100000000L, false);
    expectPin("fp-f64-min-c5-l1", 27, min, 5, 1, 0x7FF8000000000000L, true);
    expectPin("fp-f64-max-c7-l1", 27, max, 7, 1, 0x4000000000010000L, false);
    expectPin("fp-f64-min-c6-l1", 27, min, 6, 1, 0xFFF0000000000000L, false);
    expectPin("fp-f64-max-c6-l1", 27, max, 6, 1, 0x3FF0000000000001L, false);
    expectPin("fp-f64-max-c1-l1", 27, max, 1, 1, 0x0L, false);
  }

  private static void geometry() {
    check("geom-total", VecMinMaxExactCheck.totalCases() == 8064,
        "totalCases " + VecMinMaxExactCheck.totalCases());
    // Integer spots from the committed worker comments.
    check("geom-w0", VecMinMaxExactCheck.workerBase(0) == 0, "wMinInt8X16");
    check("geom-w1", VecMinMaxExactCheck.workerBase(1) == 128, "wMaxInt8X16");
    check("geom-w2", VecMinMaxExactCheck.workerBase(2) == 256, "wMinInt8X32");
    // All 12 FP workers from the committed worker comments (6720-8063).
    int[] bases = {6720, 6784, 6848, 6976, 7104, 7360,
        7616, 7648, 7680, 7744, 7808, 7936};
    String[] names = {"wMinFloatX4", "wMaxFloatX4", "wMinFloatX8", "wMaxFloatX8",
        "wMinFloatX16", "wMaxFloatX16", "wMinDoubleX2", "wMaxDoubleX2",
        "wMinDoubleX4", "wMaxDoubleX4", "wMinDoubleX8", "wMaxDoubleX8"};
    for (int k = 0; k < 12; k++) {
      int w = 48 + k;
      int got = VecMinMaxExactCheck.workerBase(w);
      check("geom-w" + w, got == bases[k], names[k] + " got " + got);
    }
    VecMinMaxExactCheck.Shape last =
        VecMinMaxExactCheck.SHAPES.get(VecMinMaxExactCheck.SHAPES.size() - 1);
    check("geom-end", VecMinMaxExactCheck.workerBase(59) + last.cases() * last.lanes() * 2 == 8064,
        "last worker must end at 8064");
  }

  private static long extend(long w, VecMinMaxExactCheck.Elem elem, int bits) {
    return switch (elem) {
      case INT -> switch (bits) {
        case 8 -> (long) (byte) w;
        case 16 -> (long) (short) w;
        case 32 -> (long) (int) w;
        default -> w;
      };
      case WORD -> switch (bits) {
        case 8 -> w & 0xFFL;
        case 16 -> w & 0xFFFFL;
        case 32 -> w & 0xFFFFFFFFL;
        default -> w;
      };
      default -> throw new IllegalArgumentException("not an int shape");
    };
  }

  private static void intIdentities() {
    // Case 2 is the tie case (A == B on every int/word lane): min and max
    // must select the shared extended value with no NaN flag.
    for (int shape = 0; shape < 24; shape++) {
      VecMinMaxExactCheck.Shape sh = VecMinMaxExactCheck.SHAPES.get(shape);
      boolean ok = true;
      String detail = "";
      for (int lane = 0; lane < sh.lanes(); lane++) {
        long shared = extend(VecMinMaxExactCheck.bitsA(shape, 2, lane),
            sh.elem(), sh.elemBits());
        VecMinMaxExactCheck.Exp eMin =
            VecMinMaxExactCheck.expected(shape, 0, 2, lane);
        VecMinMaxExactCheck.Exp eMax =
            VecMinMaxExactCheck.expected(shape, 1, 2, lane);
        if (eMin.nan() || eMax.nan() || eMin.bits() != shared || eMax.bits() != shared) {
          ok = false;
          detail = "lane " + lane + " shared=" + shared;
          break;
        }
      }
      check("int-tie-" + sh.suffix(), ok, detail);
    }
    // Order property over every int/word lane: min <= max in the lane
    // order (signed for Int, unsigned for Word).
    for (int shape = 0; shape < 24; shape++) {
      VecMinMaxExactCheck.Shape sh = VecMinMaxExactCheck.SHAPES.get(shape);
      boolean ok = true;
      String detail = "";
      outer:
      for (int c = 0; c < sh.cases(); c++) {
        for (int lane = 0; lane < sh.lanes(); lane++) {
          VecMinMaxExactCheck.Exp eMin =
              VecMinMaxExactCheck.expected(shape, 0, c, lane);
          VecMinMaxExactCheck.Exp eMax =
              VecMinMaxExactCheck.expected(shape, 1, c, lane);
          if (eMin.nan() || eMax.nan()) {
            ok = false;
            detail = "c" + c + " lane " + lane + " int NaN flag";
            break outer;
          }
          boolean ordered = sh.elem() == VecMinMaxExactCheck.Elem.INT
              ? eMin.bits() <= eMax.bits()
              : Long.compareUnsigned(eMin.bits(), eMax.bits()) <= 0;
          if (!ordered) {
            ok = false;
            detail = "c" + c + " lane " + lane + " min > max";
            break outer;
          }
        }
      }
      check("int-order-" + sh.suffix(), ok, detail);
    }
  }

  private static void fpStructure() {
    for (int shape = 24; shape < 30; shape++) {
      VecMinMaxExactCheck.Shape sh = VecMinMaxExactCheck.SHAPES.get(shape);
      boolean f32 = sh.elem() == VecMinMaxExactCheck.Elem.FLOAT;
      long mask = f32 ? 0xFFFFFFFFL : 0xFFFFFFFFFFFFFFFFL;
      // Selection: a non-NaN winner is exactly one of the two inputs.
      boolean okSel = true;
      String detailSel = "";
      outerSel:
      for (int op = 0; op < 2; op++) {
        for (int c = 0; c < sh.cases(); c++) {
          for (int lane = 0; lane < sh.lanes(); lane++) {
            VecMinMaxExactCheck.Exp e =
                VecMinMaxExactCheck.expected(shape, op, c, lane);
            if (!e.nan()) {
              long a = VecMinMaxExactCheck.bitsA(shape, c, lane) & mask;
              long b = VecMinMaxExactCheck.bitsB(shape, c, lane) & mask;
              if (e.bits() != a && e.bits() != b) {
                okSel = false;
                detailSel = "op" + op + " c" + c + " lane" + lane;
                break outerSel;
              }
            }
          }
        }
      }
      check("fp-select-" + sh.suffix(), okSel, detailSel);
      // Mixed-zero rule: {+0,-0} selects -0 for min and +0 for max.
      boolean okZero = true;
      String detailZero = "";
      int zeroLanes = 0;
      long negZero = f32 ? 0x80000000L : 0x8000000000000000L;
      outerZero:
      for (int c = 0; c < sh.cases(); c++) {
        for (int lane = 0; lane < sh.lanes(); lane++) {
          long a = VecMinMaxExactCheck.bitsA(shape, c, lane) & mask;
          long b = VecMinMaxExactCheck.bitsB(shape, c, lane) & mask;
          boolean mixed = (a == 0L && b == negZero) || (a == negZero && b == 0L);
          if (mixed) {
            zeroLanes++;
            VecMinMaxExactCheck.Exp eMin =
                VecMinMaxExactCheck.expected(shape, 0, c, lane);
            VecMinMaxExactCheck.Exp eMax =
                VecMinMaxExactCheck.expected(shape, 1, c, lane);
            if (eMin.nan() || eMax.nan()
                || eMin.bits() != negZero || eMax.bits() != 0L) {
              okZero = false;
              detailZero = "c" + c + " lane" + lane;
              break outerZero;
            }
          }
        }
      }
      if (zeroLanes == 0) {
        okZero = false;
        detailZero = "no mixed-zero lanes (vacuous)";
      }
      check("fp-zero-" + sh.suffix(), okZero, detailZero);
      // NaN flag iff either input classifies NaN (both ops).
      boolean okNan = true;
      String detailNan = "";
      int nanLanes = 0;
      outerNan:
      for (int op = 0; op < 2; op++) {
        for (int c = 0; c < sh.cases(); c++) {
          for (int lane = 0; lane < sh.lanes(); lane++) {
            long a = VecMinMaxExactCheck.bitsA(shape, c, lane);
            long b = VecMinMaxExactCheck.bitsB(shape, c, lane);
            boolean eitherNan = f32
                ? Float.isNaN(Float.intBitsToFloat((int) a))
                    || Float.isNaN(Float.intBitsToFloat((int) b))
                : Double.isNaN(Double.longBitsToDouble(a))
                    || Double.isNaN(Double.longBitsToDouble(b));
            VecMinMaxExactCheck.Exp e =
                VecMinMaxExactCheck.expected(shape, op, c, lane);
            if (e.nan() != eitherNan) {
              okNan = false;
              detailNan = "op" + op + " c" + c + " lane" + lane;
              break outerNan;
            }
            if (eitherNan) {
              nanLanes++;
            }
          }
        }
      }
      if (nanLanes == 0) {
        okNan = false;
        detailNan = "no NaN lanes (vacuous)";
      }
      check("fp-nanflag-" + sh.suffix(), okNan, detailNan);
    }
  }

  private static void matchesProbe() {
    // Positive: the true observation always matches (both float widths
    // covered; double shares the verdict path).
    for (int shape : new int[] {24, 27}) {
      VecMinMaxExactCheck.Shape sh = VecMinMaxExactCheck.SHAPES.get(shape);
      boolean ok = true;
      String detail = "";
      outer:
      for (int op = 0; op < 2; op++) {
        for (int c = 0; c < sh.cases(); c++) {
          for (int lane = 0; lane < sh.lanes(); lane++) {
            VecMinMaxExactCheck.Exp e =
                VecMinMaxExactCheck.expected(shape, op, c, lane);
            if (!VecMinMaxExactCheck.matches(shape, op, c, lane, e.bits(), e.nan())) {
              ok = false;
              detail = "op" + op + " c" + c + " lane" + lane;
              break outer;
            }
          }
        }
      }
      check("matches-pos-" + sh.suffix(), ok, detail);
    }
    // Negative: a flipped NaN flag never matches.
    boolean okFlag = true;
    String detailFlag = "";
    outerFlag:
    for (int op = 0; op < 2; op++) {
      for (int c = 0; c < 8; c++) {
        for (int lane = 0; lane < 4; lane++) {
          VecMinMaxExactCheck.Exp e =
              VecMinMaxExactCheck.expected(24, op, c, lane);
          if (VecMinMaxExactCheck.matches(24, op, c, lane, e.bits(), !e.nan())) {
            okFlag = false;
            detailFlag = "op" + op + " c" + c + " lane" + lane;
            break outerFlag;
          }
        }
      }
    }
    check("matches-neg-flag", okFlag, detailFlag);
    // Negative: wrong non-NaN bits never match.
    boolean okBits = true;
    String detailBits = "";
    outerBits:
    for (int op = 0; op < 2; op++) {
      for (int c = 0; c < 8; c++) {
        for (int lane = 0; lane < 4; lane++) {
          VecMinMaxExactCheck.Exp e =
              VecMinMaxExactCheck.expected(24, op, c, lane);
          if (!e.nan()
              && VecMinMaxExactCheck.matches(24, op, c, lane, e.bits() ^ 1L, false)) {
            okBits = false;
            detailBits = "op" + op + " c" + c + " lane" + lane;
            break outerBits;
          }
        }
      }
    }
    check("matches-neg-bits", okBits, detailBits);
  }

  public static void main(String[] args) {
    inputSpots();
    fpPins();
    geometry();
    intIdentities();
    fpStructure();
    matchesProbe();
    System.out.println("VecMinMaxExactPinCheck: " + passed + " passed, "
        + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
