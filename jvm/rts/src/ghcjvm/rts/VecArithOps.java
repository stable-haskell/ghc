// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Lane-wise SIMD vector arithmetic over the frozen F-VEC {@link VecCarrier}
 * seam (Goal 0024 SIMD-ARITH slice): the 5 templates {@code VecAddOp}
 * ({@code plus#}), {@code VecSubOp} ({@code minus#}), {@code VecMulOp}
 * ({@code times#}), {@code VecDivOp} ({@code divide#}), {@code VecNegOp}
 * ({@code negate#}), 114 concrete primops total.
 *
 * <p>Operands ride the single reference lane as opaque {@link VecCarrier}
 * objects; results are FRESH carriers built via {@link VecCarrier#of} (inputs
 * are never mutated). Lane semantics are exactly the frozen contract:
 *
 * <ul>
 *   <li>Signed/unsigned int lanes: Java {@code long} arithmetic, then {@link
 *   VecCarrier#canonical} truncate-and-re-extend (wrap modulo
 *   2<sup>elemBits</sup>); negation likewise.</li>
 *   <li>Float lanes: {@link Float#intBitsToFloat}, the IEEE 754 binary32
 *   operation, {@link Float#floatToRawIntBits} back to raw bits.</li>
 *   <li>Double lanes: {@link Double#longBitsToDouble}, the IEEE 754 binary64
 *   operation, {@link Double#doubleToRawLongBits} back.</li>
 * </ul>
 *
 * <p>Lanes are converted through Java {@code float}/{@code double} only as
 * the computation itself requires; STORAGE is always raw bits in the fresh
 * carrier, never a widened Java floating value. {@code divide#} is
 * float/double only and IEEE 754 total: division by zero yields infinities
 * or NaN, never a failure shape.
 *
 * <p>Differential rule (scalar-model, coordinator-run heavy): lane-wise
 * against the pinned-GHC scalar reference; NON-NaN lanes (including +0, -0,
 * +Inf, -Inf) are BIT-EXACT; NaN lanes compare {@code isNaN} ONLY
 * (payload/sign are hardware-defined, documented target-defined). No Vector
 * API is used anywhere (scalarized baseline; see Note [W278 Hoisted Vec
 * Lane Canonicalization]).
 *
 * <p>Fail-closed: every entry takes the concrete primop's expected {@link
 * VecCarrier.Kind} (a fixed NAMED enum constant per concrete name, bound by
 * the emitter; never an ordinal). Foreign (non-carrier) operands, {@code
 * null}, a {@code null} expected kind, operands whose kind differs from the
 * expected kind, kind mismatches, {@code divide#} on int/word kinds, and
 * {@code negate#} on unsigned kinds all refuse with {@link
 * IllegalArgumentException} before any lane is read. Integer {@code
 * quot#}/{@code rem#}, FMA, MINMAX, and vector memory operations are OUT of
 * this slice (held on edge freezes).
 */
public final class VecArithOps {
  private VecArithOps() {}

  private static VecCarrier carrier(Object operand, String op) {
    if (operand instanceof VecCarrier c) {
      return c;
    }
    throw carrierFail(op, operand);
  }

  /** Cold non-carrier refusal (never on a hot lane loop). */
  private static IllegalArgumentException carrierFail(String op, Object operand) {
    String what = operand == null ? "null" : operand.getClass().getName();
    return new IllegalArgumentException("vecarith " + op + ": not a VecCarrier: " + what);
  }

  private static void sameKind(String op, VecCarrier x, VecCarrier y) {
    if (x.kind() != y.kind()) {
      throw sameKindFail(op, x, y);
    }
  }

  /** Cold kind-mismatch refusal (never on a hot lane loop). */
  private static IllegalArgumentException sameKindFail(String op, VecCarrier x, VecCarrier y) {
    return new IllegalArgumentException(
        "vecarith " + op + ": kind mismatch " + x.kind() + " vs " + y.kind());
  }

  private static void expectKind(String op, VecCarrier.Kind expected, VecCarrier actual) {
    if (expected == null) {
      throw expectNullFail(op);
    }
    if (actual.kind() != expected) {
      throw expectKindFail(op, expected, actual);
    }
  }

  /** Cold null-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException expectNullFail(String op) {
    return new IllegalArgumentException("vecarith " + op + ": expected kind is null");
  }

  /** Cold expected-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException expectKindFail(
      String op, VecCarrier.Kind expected, VecCarrier actual) {
    return new IllegalArgumentException(
        "vecarith " + op + ": expected " + expected + " but got " + actual.kind());
  }

  /** Cold integer divide refusal (never on a hot lane loop). */
  private static IllegalArgumentException divIntFail(VecCarrier.Kind kind) {
    return new IllegalArgumentException(
        "vecarith divide#: " + kind + " is not a float/double vector");
  }

  /** Cold unsigned negate refusal (never on a hot lane loop). */
  private static IllegalArgumentException negUnsignedFail(VecCarrier.Kind kind) {
    return new IllegalArgumentException("vecarith negate#: " + kind + " is unsigned");
  }

  /*
   * Note [W278 Hoisted Vec Lane Canonicalization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The lane loops below dispatch directly on the operand category selected
   * once per call (binary32 / binary64 / signed int / unsigned int) instead
   * of a lane-interface call per lane, and the int canonicalization
   * constants are hoisted out of the loop: signed lanes
   * truncate-and-re-extend via `(v << shift) >> shift` and unsigned lanes
   * via `v & mask`, both bit-identical to {@link VecCarrier#canonical} for
   * every elemBits (64-bit lanes use shift 0 / mask -1L, the passthrough).
   * Float lanes keep the exact IEEE op plus raw-bits round trip. Results,
   * refusal shapes, and lane bounds are unchanged; only per-lane dispatch
   * and the per-lane canonical switch are gone (INV-QUAL-006: no kind- or
   * workload-specific casing; the category split is the frozen contract).
   */
  private static final int OP_ADD = 0;
  private static final int OP_SUB = 1;
  private static final int OP_MUL = 2;
  private static final int OP_DIV = 3;

  private static VecCarrier binaryLanes(int op, VecCarrier xc, VecCarrier yc) {
    VecCarrier.Kind kind = xc.kind();
    long[] out = new long[kind.lanes];
    if (kind.isFloat) {
      if (kind.elemBits == 32) {
        for (int i = 0; i < out.length; i++) {
          float a = Float.intBitsToFloat((int) xc.lane(i));
          float b = Float.intBitsToFloat((int) yc.lane(i));
          float r = switch (op) {
            case OP_ADD -> a + b;
            case OP_SUB -> a - b;
            case OP_MUL -> a * b;
            case OP_DIV -> a / b;
            default -> throw new AssertionError("vecarith op " + op);
          };
          out[i] = Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
        }
      } else {
        for (int i = 0; i < out.length; i++) {
          double a = Double.longBitsToDouble(xc.lane(i));
          double b = Double.longBitsToDouble(yc.lane(i));
          double r = switch (op) {
            case OP_ADD -> a + b;
            case OP_SUB -> a - b;
            case OP_MUL -> a * b;
            case OP_DIV -> a / b;
            default -> throw new AssertionError("vecarith op " + op);
          };
          out[i] = Double.doubleToRawLongBits(r);
        }
      }
    } else if (kind.signed) {
      int shift = 64 - kind.elemBits;
      for (int i = 0; i < out.length; i++) {
        long a = xc.lane(i), b = yc.lane(i);
        long raw = switch (op) {
          case OP_ADD -> a + b;
          case OP_SUB -> a - b;
          case OP_MUL -> a * b;
          case OP_DIV -> throw divIntFail(kind);
          default -> throw new AssertionError("vecarith op " + op);
        };
        out[i] = (raw << shift) >> shift;
      }
    } else {
      long mask = kind.elemBits == 64 ? -1L : (1L << kind.elemBits) - 1L;
      for (int i = 0; i < out.length; i++) {
        long a = xc.lane(i), b = yc.lane(i);
        long raw = switch (op) {
          case OP_ADD -> a + b;
          case OP_SUB -> a - b;
          case OP_MUL -> a * b;
          case OP_DIV -> throw divIntFail(kind);
          default -> throw new AssertionError("vecarith op " + op);
        };
        out[i] = raw & mask;
      }
    }
    return VecCarrier.wrap(kind, out);
  }

  private static VecCarrier unaryLanes(VecCarrier xc) {
    VecCarrier.Kind kind = xc.kind();
    long[] out = new long[kind.lanes];
    if (kind.isFloat) {
      // Raw sign-bit flip, never Java unary minus: negation is exact for
      // every non-NaN lane either way, but the JLS permits arithmetic to
      // canonicalize NaN payloads, while GHC's LLVM fneg is a pure sign
      // flip. XOR keeps signaling/quiet NaN payloads and signed zeros
      // bit-exact on every JVM (W305).
      if (kind.elemBits == 32) {
        for (int i = 0; i < out.length; i++) {
          out[i] = (xc.lane(i) ^ 0x8000_0000L) & 0xFFFF_FFFFL;
        }
      } else {
        for (int i = 0; i < out.length; i++) {
          out[i] = xc.lane(i) ^ 0x8000_0000_0000_0000L;
        }
      }
    } else {
      int shift = 64 - kind.elemBits;
      long mask = kind.elemBits == 64 ? -1L : (1L << kind.elemBits) - 1L;
      for (int i = 0; i < out.length; i++) {
        long v = -xc.lane(i);
        out[i] = kind.signed ? (v << shift) >> shift : v & mask;
      }
    }
    return VecCarrier.wrap(kind, out);
  }

  private static VecCarrier binary(
      String op, VecCarrier.Kind expected, Object x, Object y, int opCode) {
    VecCarrier xc = carrier(x, op);
    VecCarrier yc = carrier(y, op);
    expectKind(op, expected, xc);
    expectKind(op, expected, yc);
    // Implied by the two expected-kind gates above; retained as an explicit
    // x-vs-y invariant before any lane is read.
    sameKind(op, xc, yc);
    return binaryLanes(opCode, xc, yc);
  }

  /**
   * Lane-wise {@code plus#} over all 30 vector kinds (30 concrete primops).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier add(VecCarrier.Kind expected, Object x, Object y) {
    return binary("plus#", expected, x, y, OP_ADD);
  }

  /**
   * Lane-wise {@code minus#} over all 30 vector kinds (30 concrete primops).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier sub(VecCarrier.Kind expected, Object x, Object y) {
    return binary("minus#", expected, x, y, OP_SUB);
  }

  /**
   * Lane-wise {@code times#} over all 30 vector kinds (30 concrete primops).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier mul(VecCarrier.Kind expected, Object x, Object y) {
    return binary("times#", expected, x, y, OP_MUL);
  }

  /**
   * Lane-wise {@code divide#} over the 6 float/double vector kinds (6
   * concrete primops). IEEE 754 total: division by zero yields infinities or
   * NaN; int/word carriers refuse (no integer division in this slice).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier div(VecCarrier.Kind expected, Object x, Object y) {
    VecCarrier xc = carrier(x, "divide#");
    VecCarrier yc = carrier(y, "divide#");
    expectKind("divide#", expected, xc);
    expectKind("divide#", expected, yc);
    sameKind("divide#", xc, yc);
    if (!xc.kind().isFloat) {
      throw divIntFail(xc.kind());
    }
    // The int arms of binaryLanes refuse OP_DIV defensively; the guard
    // above owns the refusal, so they are unreachable from here.
    return binaryLanes(OP_DIV, xc, yc);
  }

  /**
   * Lane-wise {@code negate#} over the 18 signed (int + float/double)
   * vector kinds (18 concrete primops). Unsigned carriers refuse.
   * The operand must already be the expected kind.
   */
  public static VecCarrier neg(VecCarrier.Kind expected, Object x) {
    VecCarrier xc = carrier(x, "negate#");
    expectKind("negate#", expected, xc);
    if (!xc.kind().signed && !xc.kind().isFloat) {
      throw negUnsignedFail(xc.kind());
    }
    return unaryLanes(xc);
  }
}
