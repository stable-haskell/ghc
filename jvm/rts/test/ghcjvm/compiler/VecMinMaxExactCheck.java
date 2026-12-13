// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.List;

/**
 * MINMAX exact-acceptance check, lineage FP 01a13f53-cede. Predeclared
 * scalar expectations for all 60 vector min/max names over the 30 shapes
 * (Int8x16/32/64, Int16x8/16/32, Int32x4/8/16, Int64x2/4/8, Word8x16/32/64,
 * Word16x8/16/32, Word32x4/8/16, Word64x2/4/8, FloatX4/8/16,
 * DoubleX2/4/8), selected per shape/op/case/lane as bits-or-NaN.
 *
 * <p>Input rows are emitted from the same case table as
 * {@code VecMinMaxSelected.hs} (shared by construction; the independent
 * leg is this scalar expectation path versus the vector primop path).
 * Integer shapes use 4 cases, float/double shapes 8 cases including
 * mixed-zero (both orders), NaN-in-A, NaN-in-B, NaN-in-both, and
 * infinities rows.
 *
 * <p>MINMAX-FP-001 (frozen, preserved exactly): either-operand-NaN
 * implies NaN (payload/sign classification-only, canonical bits on the
 * bits selection); mixed +0/-0 implies -0.0 bits for min and +0.0 bits
 * for max; otherwise exact smaller/larger finite/infinite bits; ties
 * select the shared value. No native-vector-parity claim is made here:
 * float vector min/max are backend-undefined for signed-zero/NaN inputs,
 * so edge rows are target-defined legs.
 *
 * <p>STRUCT pack/unpack and the producer route are integrator execution
 * dependencies, not part of this file.
 */
public final class VecMinMaxExactCheck {
  private VecMinMaxExactCheck() {}

  /** Element family of a shape. */
  public enum Elem { INT, WORD, FLOAT, DOUBLE }

  /** One vector shape in fixture order. */
  public record Shape(String suffix, Elem elem, int elemBits, int lanes, int cases) {}

  /** The 30 shapes in fixture order; op order per shape is min then max. */
  public static final List<Shape> SHAPES = List.of(
      new Shape("Int8X16", Elem.INT, 8, 16, 4),
      new Shape("Int8X32", Elem.INT, 8, 32, 4),
      new Shape("Int8X64", Elem.INT, 8, 64, 4),
      new Shape("Int16X8", Elem.INT, 16, 8, 4),
      new Shape("Int16X16", Elem.INT, 16, 16, 4),
      new Shape("Int16X32", Elem.INT, 16, 32, 4),
      new Shape("Int32X4", Elem.INT, 32, 4, 4),
      new Shape("Int32X8", Elem.INT, 32, 8, 4),
      new Shape("Int32X16", Elem.INT, 32, 16, 4),
      new Shape("Int64X2", Elem.INT, 64, 2, 4),
      new Shape("Int64X4", Elem.INT, 64, 4, 4),
      new Shape("Int64X8", Elem.INT, 64, 8, 4),
      new Shape("Word8X16", Elem.WORD, 8, 16, 4),
      new Shape("Word8X32", Elem.WORD, 8, 32, 4),
      new Shape("Word8X64", Elem.WORD, 8, 64, 4),
      new Shape("Word16X8", Elem.WORD, 16, 8, 4),
      new Shape("Word16X16", Elem.WORD, 16, 16, 4),
      new Shape("Word16X32", Elem.WORD, 16, 32, 4),
      new Shape("Word32X4", Elem.WORD, 32, 4, 4),
      new Shape("Word32X8", Elem.WORD, 32, 8, 4),
      new Shape("Word32X16", Elem.WORD, 32, 16, 4),
      new Shape("Word64X2", Elem.WORD, 64, 2, 4),
      new Shape("Word64X4", Elem.WORD, 64, 4, 4),
      new Shape("Word64X8", Elem.WORD, 64, 8, 4),
      new Shape("FloatX4", Elem.FLOAT, 32, 4, 8),
      new Shape("FloatX8", Elem.FLOAT, 32, 8, 8),
      new Shape("FloatX16", Elem.FLOAT, 32, 16, 8),
      new Shape("DoubleX2", Elem.DOUBLE, 64, 2, 8),
      new Shape("DoubleX4", Elem.DOUBLE, 64, 4, 8),
      new Shape("DoubleX8", Elem.DOUBLE, 64, 8, 8)
  );

  public static final int OP_MIN = 0;
  public static final int OP_MAX = 1;

  public static final int CANON_FLOAT_BITS = 0x7FC00000;
  public static final long CANON_DOUBLE_BITS = 0x7FF8000000000000L;

  /** Total flat entry cases over all 60 workers. */
  public static int totalCases() {
    int total = 0;
    for (Shape sh : SHAPES) {
      total += 2 * sh.cases() * sh.lanes() * 2;
    }
    return total;
  }

  /** Flat entry base of worker {@code worker} (0-59, shape-major, min-then-max). */
  public static int workerBase(int worker) {
    int base = 0;
    for (int w = 0; w < worker; w++) {
      Shape sh = SHAPES.get(w / 2);
      base += sh.cases() * sh.lanes() * 2;
    }
    return base;
  }

  /** Lane selector: {@code lane * 2 + kind} (kind 0 bits, kind 1 NaN flag). */
  public static int selIndex(int lane, int kind) {
    return lane * 2 + kind;
  }

  private static long intMinOf(int bits) {
    return switch (bits) {
      case 8 -> 0x80L;
      case 16 -> 0x8000L;
      case 32 -> 0x80000000L;
      default -> 0x8000000000000000L;
    };
  }

  private static long intMaxOf(int bits) {
    return switch (bits) {
      case 8 -> 0x7FL;
      case 16 -> 0x7FFFL;
      case 32 -> 0x7FFFFFFFL;
      default -> 0x7FFFFFFFFFFFFFFFL;
    };
  }

  private static long wordMaxOf(int bits) {
    return switch (bits) {
      case 8 -> 0xFFL;
      case 16 -> 0xFFFFL;
      case 32 -> 0xFFFFFFFFL;
      default -> 0xFFFFFFFFFFFFFFFFL;
    };
  }

  /** Predeclared operand-A input word for a shape/case/lane. */
  public static long bitsA(int shape, int c, int lane) {
    Shape sh = SHAPES.get(shape);
    return switch (sh.elem()) {
      case INT -> switch (c) {
        case 0 -> -7L + 3L * lane;
        case 1 -> (lane & 1) == 0 ? intMinOf(sh.elemBits()) : intMaxOf(sh.elemBits());
        case 2 -> -7L + 3L * lane;
        default -> (lane + 1L) * 0x9E3779B9L;
      };
      case WORD -> switch (c) {
        case 0 -> 1L + 3L * lane;
        case 1 -> (lane & 1) == 0 ? 0L : wordMaxOf(sh.elemBits());
        case 2 -> 1L + 3L * lane;
        default -> (lane + 1L) * 0x9E3779B9L;
      };
      case FLOAT -> floatBitsA(c, lane);
      case DOUBLE -> doubleBitsA(c, lane);
    };
  }

  /** Predeclared operand-B input word for a shape/case/lane. */
  public static long bitsB(int shape, int c, int lane) {
    Shape sh = SHAPES.get(shape);
    return switch (sh.elem()) {
      case INT -> switch (c) {
        case 0 -> 11L - 5L * lane;
        case 1 -> (lane & 1) == 0 ? intMaxOf(sh.elemBits()) : intMinOf(sh.elemBits());
        case 2 -> -7L + 3L * lane;
        default -> (lane + 3L) * 0x85EBCA6BL;
      };
      case WORD -> switch (c) {
        case 0 -> 64L - 5L * lane;
        case 1 -> (lane & 1) == 0 ? wordMaxOf(sh.elemBits()) : 0L;
        case 2 -> 1L + 3L * lane;
        default -> (lane + 3L) * 0x85EBCA6BL;
      };
      case FLOAT -> floatBitsB(c, lane);
      case DOUBLE -> doubleBitsB(c, lane);
    };
  }

  private static long floatBitsA(int c, int lane) {
    return switch (c) {
      case 0 -> 0x3F800000L + 0x1234L * lane;
      case 1 -> (lane & 1) == 0 ? 0x0L : 0x80000000L;
      case 2 -> switch (lane & 3) {
        case 0 -> 0x0L;
        case 1 -> 0x80000000L;
        case 2 -> 0x7F800000L;
        default -> 0xFF800000L;
      };
      case 3 -> (lane & 1) == 0 ? 0x7FC00000L + lane : 0xBF800000L + 0x10L * lane;
      case 4 -> 0x3F800000L + 0x200L * lane;
      case 5 -> 0x7FC00000L + lane;
      case 6 -> (lane & 1) == 0 ? 0x7F800000L : 0xFF800000L;
      default -> 0x40000000L + 0x321L * lane;
    };
  }

  private static long floatBitsB(int c, int lane) {
    return switch (c) {
      case 0 -> 0xC0400000L + 0x1111L * lane;
      case 1 -> (lane & 1) == 0 ? 0x80000000L : 0x0L;
      case 2 -> switch (lane & 3) {
        case 0 -> 0x80000000L;
        case 1 -> 0x0L;
        case 2 -> 0xFF800000L;
        default -> 0x7F800000L;
      };
      case 3 -> 0x40400000L + 0x100L * lane;
      case 4 -> (lane & 1) == 0 ? 0xC0400000L + 0x100L * lane : 0x7FC00000L + lane;
      case 5 -> 0xFFC00000L + lane;
      case 6 -> 0x3F800000L + lane;
      default -> 0x40000000L + 0x321L * lane;
    };
  }
  private static long doubleBitsA(int c, int lane) {
    return switch (c) {
      case 0 -> 0x3FF0000000000000L + 0x100000000L * lane;
      case 1 -> (lane & 1) == 0 ? 0x0L : 0x8000000000000000L;
      case 2 -> switch (lane & 3) {
        case 0 -> 0x0L;
        case 1 -> 0x8000000000000000L;
        case 2 -> 0x7FF0000000000000L;
        default -> 0xFFF0000000000000L;
      };
      case 3 -> (lane & 1) == 0 ? 0x7FF8000000000000L + lane : 0xBFF0000000000000L + 0x10000L * lane;
      case 4 -> 0x3FF0000000000000L + 0x100000000L * lane;
      case 5 -> 0x7FF8000000000000L + lane;
      case 6 -> (lane & 1) == 0 ? 0x7FF0000000000000L : 0xFFF0000000000000L;
      default -> 0x4000000000000000L + 0x10000L * lane;
    };
  }

  private static long doubleBitsB(int c, int lane) {
    return switch (c) {
      case 0 -> 0xC008000000000000L + 0x100000000L * lane;
      case 1 -> (lane & 1) == 0 ? 0x8000000000000000L : 0x0L;
      case 2 -> switch (lane & 3) {
        case 0 -> 0x8000000000000000L;
        case 1 -> 0x0L;
        case 2 -> 0xFFF0000000000000L;
        default -> 0x7FF0000000000000L;
      };
      case 3 -> 0x4008000000000000L + 0x100000000L * lane;
      case 4 -> (lane & 1) == 0 ? 0xC008000000000000L + 0x100000000L * lane : 0x7FF8000000000000L + lane;
      case 5 -> 0xFFF8000000000000L + lane;
      case 6 -> 0x3FF0000000000000L + lane;
      default -> 0x4000000000000000L + 0x10000L * lane;
    };
  }

  /** Expected selection for a shape/op/case/lane: bits plus NaN flag. */
  public record Exp(long bits, boolean nan) {}

  /**
   * Predeclared scalar expectation: signed order for Int, unsigned for
   * Word, MINMAX-FP-001 for Float/Double. Integer expectations are the
   * winning sign/zero-extended scalar; float expectations are exact
   * winner bits with NaN reported via the flag (canonical bits).
   */
  public static Exp expected(int shape, int op, int c, int lane) {
    Shape sh = SHAPES.get(shape);
    boolean isMin = op == OP_MIN;
    long wa = bitsA(shape, c, lane);
    long wb = bitsB(shape, c, lane);
    return switch (sh.elem()) {
      case INT -> {
        long a = signExtend(wa, sh.elemBits());
        long b = signExtend(wb, sh.elemBits());
        long w = isMin ? Math.min(a, b) : Math.max(a, b);
        yield new Exp(w, false);
      }
      case WORD -> {
        long a = zeroExtend(wa, sh.elemBits());
        long b = zeroExtend(wb, sh.elemBits());
        int cmp = Long.compareUnsigned(a, b);
        long w = isMin ? (cmp <= 0 ? a : b) : (cmp >= 0 ? a : b);
        yield new Exp(w, false);
      }
      case FLOAT -> {
        int ai = (int) wa;
        int bi = (int) wb;
        float af = Float.intBitsToFloat(ai);
        float bf = Float.intBitsToFloat(bi);
        if (Float.isNaN(af) || Float.isNaN(bf)) {
          yield new Exp(CANON_FLOAT_BITS, true);
        }
        if (isMixedZero32(ai, bi)) {
          yield new Exp(isMin ? 0x80000000L : 0x0L, false);
        }
        int w = af < bf ? (isMin ? ai : bi) : af > bf ? (isMin ? bi : ai) : ai;
        yield new Exp(Integer.toUnsignedLong(w), false);
      }
      case DOUBLE -> {
        double ad = Double.longBitsToDouble(wa);
        double bd = Double.longBitsToDouble(wb);
        if (Double.isNaN(ad) || Double.isNaN(bd)) {
          yield new Exp(CANON_DOUBLE_BITS, true);
        }
        if (isMixedZero64(wa, wb)) {
          yield new Exp(isMin ? 0x8000000000000000L : 0x0L, false);
        }
        long w = ad < bd ? (isMin ? wa : wb) : ad > bd ? (isMin ? wb : wa) : wa;
        yield new Exp(w, false);
      }
    };
  }

  private static long signExtend(long w, int bits) {
    return switch (bits) {
      case 8 -> (long) (byte) w;
      case 16 -> (long) (short) w;
      case 32 -> (long) (int) w;
      default -> w;
    };
  }

  private static long zeroExtend(long w, int bits) {
    return switch (bits) {
      case 8 -> w & 0xFFL;
      case 16 -> w & 0xFFFFL;
      case 32 -> w & 0xFFFFFFFFL;
      default -> w;
    };
  }

  private static boolean isMixedZero32(int ai, int bi) {
    return (ai == 0 && bi == 0x80000000) || (ai == 0x80000000 && bi == 0);
  }

  private static boolean isMixedZero64(long a, long b) {
    return (a == 0L && b == 0x8000000000000000L) || (a == 0x8000000000000000L && b == 0L);
  }

  /**
   * Exact verdict for one observed selection: the NaN flag must match,
   * and non-NaN selections must equal the predeclared bits exactly.
   */
  public static boolean matches(int shape, int op, int c, int lane, long actualBits, boolean actualNan) {
    Exp e = expected(shape, op, c, lane);
    if (e.nan()) {
      return actualNan && actualBits == e.bits();
    }
    return !actualNan && actualBits == e.bits();
  }

  /** Coverage summary over the 60 workers (no execution of fixtures). */
  public static void main(String[] args) {
    System.out.println("shapes=" + SHAPES.size() + " workers=" + (SHAPES.size() * 2)
        + " totalCases=" + totalCases());
    for (int w = 0; w < SHAPES.size() * 2; w++) {
      Shape sh = SHAPES.get(w / 2);
      String op = (w % 2 == 0) ? "min" : "max";
      int base = workerBase(w);
      int n = sh.cases() * sh.lanes() * 2;
      System.out.println(op + sh.suffix() + ": cases " + base + "-" + (base + n - 1));
    }
  }
}
