// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_Float;
import static java.lang.constant.ConstantDescs.CD_Long;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.function.BiConsumer;
import java.util.function.Consumer;

/**
 * Shared bytecode helpers for the per-family emitters (SPEC-GEN S2b, R2).
 *
 * <p>Moved verbatim from {@code Primops} (method bodies at base
 * {@code aed0816d}, minus the {@code SPECS.put} wrapper each helper carried):
 * the word-lane emitter factories ({@code binary}/{@code unary}/
 * {@code shift}/compares), the narrowing and float helpers, and the exact-int
 * helper. The factories return the {@link Primops.Emitter} the old helpers
 * registered; {@code Primops} keeps the corresponding {@code Spec} shapes
 * (name/arity/reps) and looks the emitter up from the owning family. Shared
 * descriptors used by several families ({@code JJ_J} et al, {@code CD_MATH},
 * {@code CD_FIBER}) live here; family-unique descriptors stay private in the
 * family class.
 *
 * <p>Frozen: signature changes need an ADR or operator decision (R6 contract
 * discipline).
 */
public final class EmitterSupport {
  private EmitterSupport() {}

  /*
   * Note [Constant-Divisor and Width Preconditions]
   *
   * <p>The width and constant-divisor emitters below are shared by every
   * sized and magic-division family, so an out-of-contract input here would
   * miscompile every call site identically. Each entry point enforces its
   * contract up front (before touching the {@link CodeBuilder}, so a
   * refusal never leaves half-emitted bytecode): {@link #narrow} accepts
   * only widths {@code 1..64}; {@link #magicFor} accepts only {@link
   * #isMagicDivisor} divisors (nonzero, not {@code Long.MIN_VALUE});
   * {@link #emitQuotConstStack} additionally refuses a zero divisor (a
   * zero constant divisor must keep the raising {@code ldiv}/{@code lrem}
   * emitter so division by zero raises instead of miscomputing); and
   * {@link #emitQuotWordPow2}/{@link #emitRemWordPow2} accept only {@link
   * #isPow2Divisor} divisors. All in-tree callers already satisfy these
   * contracts (widths are the fixed family sets, divisors are guarded at
   * the {@code tryConstDiv} admission), so the guards change no valid
   * emission; they fail future or unexpected callers closed with an
   * attributed message instead of silent wrong code or a bare
   * {@link ArithmeticException}.
   */

  public static final MethodTypeDesc JJ_J = MethodTypeDesc.of(CD_long, CD_long, CD_long);
  public static final MethodTypeDesc JJ_I = MethodTypeDesc.of(CD_int, CD_long, CD_long);
  /*
   * Note [B3 Arith Descriptor and Constant Sharing]
   *
   * <p>The Int/Word/Float/Double lanes used to build these single-word
   * descriptors per family (WordFamily and Word64Ops each carried private
   * {@code J_I}/{@code J_J} duplicates) and to spell the same tiny ALU
   * idioms inline in every family (the pool-free {@code x ^ -1}, the
   * two-long swap, the pool-free small {@code 1L << i}). This slice hoists
   * exactly those shared facts here: two descriptors plus three stack
   * idioms. Every call site emits byte-identical code except the two
   * {@code ldc2_w -1L} spellings in IntFamily, which become the
   * constant-pool-free {@code iconst_m1}/{@code i2l} form WordFamily
   * already used (bit-exact: {@code i2l} sign-extends {@code -1} to
   * {@code -1L}). No per-emission descriptor allocation remains on these
   * lanes; no flag, no benchmark, symbol, or constant recognition.
   */
  /** Single {@code long} to {@code int}: {@code bitCount} et al. */
  public static final MethodTypeDesc J_I = MethodTypeDesc.of(CD_int, CD_long);
  /** Single {@code long} to {@code long}: {@code reverse} et al. */
  public static final MethodTypeDesc J_J = MethodTypeDesc.of(CD_long, CD_long);
  public static final MethodTypeDesc J_D = MethodTypeDesc.of(CD_double, CD_long);
  public static final MethodTypeDesc D_J = MethodTypeDesc.of(CD_long, CD_double);
  public static final MethodTypeDesc D_D = MethodTypeDesc.of(CD_double, CD_double);
  public static final MethodTypeDesc I_F = MethodTypeDesc.of(CD_float, CD_int);
  public static final MethodTypeDesc F_I = MethodTypeDesc.of(CD_int, CD_float);
  public static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");
  /** AR-7 / AS-6: Int# → Java int must not silently truncate via {@code l2i}. */
  public static final MethodTypeDesc MT_TO_INT_EXACT =
      MethodTypeDesc.of(CD_int, CD_long);
  /** Shared by the exception, MVar and STM families (raise/try paths, TVar descriptors). */
  public static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  /** Two word-lane operands, one word-lane result. */
  public static Primops.Emitter binary(Consumer<CodeBuilder> op) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      op.accept(cb);
      cb.lstore(r[0]);
    };
  }

  /** One word-lane operand, one word-lane result. */
  public static Primops.Emitter unary(Consumer<CodeBuilder> op) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      op.accept(cb);
      cb.lstore(r[0]);
    };
  }

  /** Shift: the count is {@code Int#}; the JVM takes an int. */
  public static Primops.Emitter shift(Consumer<CodeBuilder> op) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.l2i();
      op.accept(cb);
      cb.lstore(r[0]);
    };
  }

  /** A comparison yielding Int# 1 when {@code branch} jumps and 0 otherwise. */
  public static Primops.Emitter compare(
      BiConsumer<CodeBuilder, int[]> load, BiConsumer<CodeBuilder, Label> branch) {
    return (cb, a, r) -> {
      Label yes = cb.newLabel();
      Label done = cb.newLabel();
      load.accept(cb, a);
      branch.accept(cb, yes);
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(yes);
      cb.lconst_1();
      cb.labelBinding(done);
      cb.lstore(r[0]);
    };
  }

  public static Primops.Emitter signedCompare(BiConsumer<CodeBuilder, Label> branch) {
    return compare((cb, a) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lcmp();
    }, branch);
  }

  public static Primops.Emitter unsignedCompare(BiConsumer<CodeBuilder, Label> branch) {
    return compare((cb, a) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "compareUnsigned", JJ_I);
    }, branch);
  }

  /** {@code nanIsGreater} picks dcmpg, so an unordered result fails a less-than test. */
  public static Primops.Emitter doubleCompare(
      boolean nanIsGreater, BiConsumer<CodeBuilder, Label> branch) {
    return compare((cb, a) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      if (nanIsGreater) {
        cb.dcmpg();
      } else {
        cb.dcmpl();
      }
    }, branch);
  }

  public static Primops.Emitter doubleBinary(Consumer<CodeBuilder> op) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      op.accept(cb);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    };
  }

  /*
   * Note [B3 Outlined Cold Refusals]
   *
   * <p>Every helper below builds exactly one pre-slice refusal message
   * (same text, same exception type). The construction (string formatting
   * plus the exception object) lives here — in cold helpers — so the hot
   * emitters that raise them stay small enough for C2 {@code FreqInlineSize}
   * inlining. No message text changes; only the construction site moves.
   */

  /** B3: outlined cold refusal for an out-of-contract width (see Note [B3 Outlined Cold Refusals]). */
  private static IllegalArgumentException refuseNarrow(int bits) {
    return new IllegalArgumentException(
        "narrow: width " + bits + " outside 1..64 (see Note [Constant-Divisor and Width Preconditions])");
  }

  /** B3: outlined cold refusal for a non-magic divisor (see Note [B3 Outlined Cold Refusals]). */
  private static IllegalArgumentException refuseMagic(long d) {
    return new IllegalArgumentException(
        "magicFor: divisor " + d + " must satisfy isMagicDivisor (nonzero, not Long.MIN_VALUE)"
            + " (see Note [Constant-Divisor and Width Preconditions])");
  }

  /** B3: outlined cold refusal for a zero constant divisor (see Note [B3 Outlined Cold Refusals]). */
  private static IllegalArgumentException refuseQuotZero() {
    return new IllegalArgumentException(
        "emitQuotConstStack: zero divisor must keep the raising ldiv emitter"
            + " so division by zero raises (see Note [Constant-Divisor and Width Preconditions])");
  }

  /** B3: outlined cold refusal for a non-power-of-two word divisor (see Note [B3 Outlined Cold Refusals]). */
  private static IllegalArgumentException refusePow2(String method, long d) {
    return new IllegalArgumentException(
        method + ": divisor " + d + " must satisfy isPow2Divisor"
            + " (see Note [Constant-Divisor and Width Preconditions])");
  }

  /*
   * Note [B3 Hoisted Narrow Masks and Indexed Small-Constant Pushes]
   *
   * <p>The unsigned {@code narrow} mask {@code (1L << bits) - 1} is a pure
   * function of the 6-bit width, so one 65-entry table serves every
   * sized family with an indexed load instead of a per-emission shift and
   * subtract on the hot path (index 64 is unused — width 64 returns before
   * masking — but keeps the table total). The small-constant pushes below
   * used linear {@code ==} chains; the int lanes now switch on the value
   * so {@code javac} emits a tableswitch/lookupswitch (one indexed jump)
   * instead of up to seven compares. The long-lane pushes keep their
   * two-pattern chains deliberately: Java switches do not accept
   * {@code long}, and two compares are already the minimal shape. Every
   * arm emits byte-identical code to the pre-slice chain; no flag, no
   * benchmark, symbol, or constant recognition.
   */
  /** B3: unsigned narrow mask by width (see Note [B3 Hoisted Narrow Masks and Indexed Small-Constant Pushes]). */
  private static final long[] NARROW_MASKS = buildNarrowMasks();

  private static long[] buildNarrowMasks() {
    long[] masks = new long[65];
    for (int bits = 1; bits <= 64; bits++) {
      masks[bits] = bits == 64 ? -1L : (1L << bits) - 1;
    }
    return masks;
  }

  /**
   * Re-establishes the canonical form of a {@code bits}-wide value on the stack.
   * See Note [Constant-Divisor and Width Preconditions].
   */
  public static void narrow(CodeBuilder cb, int bits, boolean signed) {
    if (bits < 1 || bits > 64) {
      throw refuseNarrow(bits);
    }
    if (bits == 64) {
      return;
    }
    if (signed) {
      cb.bipush(64 - bits);
      cb.lshl();
      cb.bipush(64 - bits);
      cb.lshr();
    } else {
      // B3: indexed mask load (see Note [B3 Hoisted Narrow Masks and Indexed
      // Small-Constant Pushes]); bit-exact with the old shift/subtract.
      cb.ldc(NARROW_MASKS[bits]);
      cb.land();
    }
  }

  /** {@code op}, then the canonical form of its {@code bits}-wide result. */
  public static Consumer<CodeBuilder> narrowed(Consumer<CodeBuilder> op, int bits, boolean signed) {
    return op.andThen(cb -> narrow(cb, bits, signed));
  }

  // ---------------------------------------- W43 slice 23 canonical loads
  //
  // CodeBuilder.ldc always routes through the constant pool (ldc/ldc_w
  // for ints/floats, ldc2_w for longs/doubles), even for values with a
  // single-byte push (iconst_*, lconst_*, fconst_*, dconst_*). These
  // helpers canonicalize purely by value: no name, lane, or workload
  // constant participates, and every fallback emits exactly the ldc
  // the direct call would have emitted.
  //
  // <p>FP matching is on raw bits, not = : -0.0 compares equal to
  // +0.0 but carries the sign bit (0x80000000 / 0x8000000000000000),
  // so only the exact +0.0 patterns take fconst_0 / dconst_0 and
  // -0.0 keeps its bit-exact ldc (sign-bit preservation).

  /**
   * Push an int constant with the shortest single-byte form when one exists.
   * B3: indexed switch (see Note [B3 Hoisted Narrow Masks and Indexed
   * Small-Constant Pushes]); every arm is byte-identical to the old chain.
   */
  public static void pushInt(CodeBuilder cb, int v) {
    switch (v) {
      case -1 -> cb.iconst_m1();
      case 0 -> cb.iconst_0();
      case 1 -> cb.iconst_1();
      case 2 -> cb.iconst_2();
      case 3 -> cb.iconst_3();
      case 4 -> cb.iconst_4();
      case 5 -> cb.iconst_5();
      default -> {
        if (v >= Byte.MIN_VALUE && v <= Byte.MAX_VALUE) {
          cb.bipush(v);
          return;
        }
        if (v >= Short.MIN_VALUE && v <= Short.MAX_VALUE) {
          cb.sipush(v);
          return;
        }
        cb.ldc(v);
      }
    }
  }

  /** Push a long constant with the shortest single-byte form when one exists. */
  public static void pushLong(CodeBuilder cb, long v) {
    if (v == 0L) {
      cb.lconst_0();
      return;
    }
    if (v == 1L) {
      cb.lconst_1();
      return;
    }
    cb.ldc(v);
  }

  /** Push a double constant from raw bits, preserving the -0.0 sign bit. */
  public static void pushDoubleBits(CodeBuilder cb, long bits) {
    if (bits == 0x0000000000000000L) {
      cb.dconst_0();
      return;
    }
    if (bits == 0x3FF0000000000000L) {
      cb.dconst_1();
      return;
    }
    cb.ldc(Double.longBitsToDouble(bits));
  }

  /** Push a double constant, preserving the -0.0 sign bit. */
  public static void pushDouble(CodeBuilder cb, double v) {
    pushDoubleBits(cb, Double.doubleToRawLongBits(v));
  }

  /**
   * Push a float constant from raw bits, preserving the -0.0 sign bit.
   * B3: indexed switch (see Note [B3 Hoisted Narrow Masks and Indexed
   * Small-Constant Pushes]); every arm is byte-identical to the old chain.
   */
  public static void pushFloatBits(CodeBuilder cb, int bits) {
    switch (bits) {
      case 0x00000000 -> cb.fconst_0();
      case 0x3F800000 -> cb.fconst_1();
      case 0x40000000 -> cb.fconst_2();
      default -> cb.ldc(Float.intBitsToFloat(bits));
    }
  }

  /** Push a float constant, preserving the -0.0 sign bit. */
  public static void pushFloat(CodeBuilder cb, float v) {
    pushFloatBits(cb, Float.floatToRawIntBits(v));
  }

  /**
   * Bitwise NOT of the stack-top long ({@code x ^ -1}) with the
   * constant-pool-free {@code -1} spelling (see Note [B3 Arith Descriptor
   * and Constant Sharing]): {@code iconst_m1}/{@code i2l} is 3 bytes with
   * no {@code ldc2_w} entry, bit-exact over all 64 bits.
   */
  public static void bitwiseNot(CodeBuilder cb) {
    cb.iconst_m1();
    cb.i2l();
    cb.lxor();
  }

  /** Swaps the two top longs: {@code [.., a, b]} to {@code [.., b, a]}. */
  public static void swapTopLongs(CodeBuilder cb) {
    cb.dup2_x2();
    cb.pop2();
  }

  /**
   * Pushes the single-bit long {@code 1L << i} with the shortest
   * constant-pool-free form for the small iconst range: {@code lconst_1}
   * for bit 0, {@code iconst_n}/{@code i2l} for bits 1-2 (values 2 and 4).
   * Wider bits keep the single {@code ldc2_w}; every form pushes exactly
   * one long, so the unrolled pdep loops keep their stack shape.
   */
  public static void pushBitLong(CodeBuilder cb, int i) {
    if (i == 0) {
      cb.lconst_1();
    } else if (i == 1) {
      cb.iconst_2();
      cb.i2l();
    } else if (i == 2) {
      cb.iconst_4();
      cb.i2l();
    } else {
      cb.ldc(1L << i);
    }
  }

  public static Primops.Emitter order(BiConsumer<CodeBuilder, Label> branch, boolean unsigned) {
    if (unsigned) {
      return unsignedCompare(branch);
    } else {
      return signedCompare(branch);
    }
  }

  public static void loadFloat(CodeBuilder cb, int slot) {
    cb.lload(slot);
    cb.l2i();
    cb.invokestatic(CD_Float, "intBitsToFloat", I_F);
  }

  public static void storeFloat(CodeBuilder cb, int slot) {
    cb.invokestatic(CD_Float, "floatToRawIntBits", F_I);
    cb.i2l();
    cb.ldc(0xFFFF_FFFFL);
    cb.land();
    cb.lstore(slot);
  }

  public static Primops.Emitter floatBinary(Consumer<CodeBuilder> op) {
    return (cb, a, r) -> {
      loadFloat(cb, a[0]);
      loadFloat(cb, a[1]);
      op.accept(cb);
      storeFloat(cb, r[0]);
    };
  }

  /** As {@link #doubleCompare}, with fcmpg and fcmpl. */
  public static Primops.Emitter floatCompare(
      boolean nanIsGreater, BiConsumer<CodeBuilder, Label> branch) {
    return compare((cb, a) -> {
      loadFloat(cb, a[0]);
      loadFloat(cb, a[1]);
      if (nanIsGreater) {
        cb.fcmpg();
      } else {
        cb.fcmpl();
      }
    }, branch);
  }

  /**
   * Converts an unsigned 64-bit word to the nearest float or double. A word
   * with its high bit set is halved with its low bit kept as a sticky bit,
   * converted, and doubled, which rounds as a direct conversion would.
   */
  public static void unsignedToFloating(CodeBuilder cb, int slot, boolean toDouble) {
    Label high = cb.newLabel();
    Label done = cb.newLabel();
    cb.lload(slot);
    cb.lconst_0();
    cb.lcmp();
    cb.iflt(high);
    cb.lload(slot);
    if (toDouble) {
      cb.l2d();
    } else {
      cb.l2f();
    }
    cb.goto_(done);
    cb.labelBinding(high);
    cb.lload(slot);
    cb.iconst_1();
    cb.lushr();
    cb.lload(slot);
    cb.lconst_1();
    cb.land();
    cb.lor();
    if (toDouble) {
      cb.l2d();
      cb.ldc(2.0d);
      cb.dmul();
    } else {
      cb.l2f();
      // W43 slice 23: 2.0f has the single-byte fconst_2 (no pool
      // entry); 2.0d above keeps its ldc (no dconst_2 exists).
      cb.fconst_2();
      cb.fmul();
    }
    cb.labelBinding(done);
  }

  /** Load a long local and narrow with {@link Math#toIntExact(long)}. */
  public static void emitExactInt(CodeBuilder cb, int longSlot) {
    cb.lload(longSlot);
    cb.invokestatic(CD_MATH, "toIntExact", MT_TO_INT_EXACT);
  }

  // ---------------------------------------------------------- W19-1 magic division
  //
  // Constant-divisor quot/rem/div/mod without ldiv/lrem (Hacker's Delight 2e
  // ch. 10, Granlund-Montgomery): the power-of-two shift and the magic
  // multiplier + shift are compile-time facts, so the emitted sequence is a
  // straight-line multiplyHigh/shift/add chain with no idiv/ldiv stall.
  // quot is truncating (Java ldiv semantics); div is flooring
  // (Math.floorDiv semantics); rem/mod follow from the quotient with one
  // multiply-subtract plus, for flooring, a branch-free sign correction.
  // Unsigned word division is specialised for powers of two only
  // (shift/mask); every other constant keeps the
  // divideUnsigned/remainderUnsigned emitter. Divisors 0, 1, -1 and
  // Long.MIN_VALUE need no magic: 0 keeps the raising ldiv/lrem emitter
  // (fail-closed: quotInt# by zero must raise divZero), 1 is the identity,
  // -1 is negation (wraps for MIN_VALUE exactly like ldiv), and MIN_VALUE
  // is an equality select.

  /** Magic multiplier and right shift for one signed constant divisor. */
  public record MagicDiv(long magic, int shift) {}

  /**
   * True for the signed constant divisors handled by the magic path: every
   * nonzero divisor except Long.MIN_VALUE (powers of two go through the
   * shift chain, the rest through {@link Math#multiplyHigh}).
   */
  public static boolean isMagicDivisor(long d) {
    return d != 0 && d != Long.MIN_VALUE;
  }

  /** True for the constant word divisors handled here: powers of two only. */
  public static boolean isPow2Divisor(long d) {
    return d != 0 && Long.bitCount(d) == 1;
  }

  /**
   * Magic number and shift for {@code d} (Hacker's Delight 2e Fig. 10-1,
   * generalized to 64 bits: the 2^31 constants become 2^63 and every
   * division/comparison is unsigned). Requires {@code d != 0} and
   * {@code d != Long.MIN_VALUE}; powers of two must not reach here (they use
   * the shift chain). The loop always runs on {@code |d|} with the
   * positive-divisor numerator, so {@code m} is an unsigned 64-bit magic
   * for {@code |d|} and the use site negates afterwards for negative
   * divisors (exact: trunc(n,-ad) = -trunc(n,ad) for ad &gt;= 2; d = +/-1
   * never reach here). Folding the sign into {@code m} instead would break
   * the {@code multiplyHigh} addend, which assumes an unsigned magic.
   * See Note [Constant-Divisor and Width Preconditions].
   */
  public static MagicDiv magicFor(long d) {
    if (!isMagicDivisor(d)) {
      throw refuseMagic(d);
    }
    long ad = d < 0 ? -d : d;
    long two63 = 1L << 63;
    long t = two63;
    long anc = t - 1 - Long.remainderUnsigned(t, ad);
    long p = 63;
    long q1 = Long.divideUnsigned(two63, anc);
    long r1 = two63 - q1 * anc;
    long q2 = Long.divideUnsigned(two63, ad);
    long r2 = two63 - q2 * ad;
    for (;;) {
      p = p + 1;
      q1 += q1;
      r1 += r1;
      if (Long.compareUnsigned(r1, anc) >= 0) {
        q1 += 1;
        r1 -= anc;
      }
      q2 += q2;
      r2 += r2;
      if (Long.compareUnsigned(r2, ad) >= 0) {
        q2 += 1;
        r2 -= ad;
      }
      long delta = ad - r2;
      int c = Long.compareUnsigned(q1, delta);
      if (c > 0 || (c == 0 && r1 != 0)) {
        break;
      }
    }
    long m = q2 + 1;
    return new MagicDiv(m, (int) (p - 64));
  }

  /**
   * Truncating quotient of the stack-top dividend by constant {@code d}
   * (Java {@code /} semantics, including {@code MIN_VALUE / -1} wrapping).
   * Consumes the stack-top long, pushes the quotient; {@code numSlot} must
   * hold the same dividend (reloaded for the m&lt;0 addend and the
   * truncation fixup). Never emits ldiv; {@code multiplyHigh} is
   * commutative so no operand swap is needed.
   * See Note [Constant-Divisor and Width Preconditions].
   */
  public static void emitQuotConstStack(CodeBuilder cb, int numSlot, long d) {
    if (d == 0) {
      throw refuseQuotZero();
    }
    if (d == 1) {
      return;
    }
    if (d == -1) {
      cb.lneg();
      return;
    }
    if (d == Long.MIN_VALUE) {
      // quot(n, MIN) is 1 iff n == MIN else 0.
      Label isMin = cb.newLabel();
      Label done = cb.newLabel();
      cb.dup2();
      cb.ldc(Long.MIN_VALUE);
      cb.lcmp();
      cb.ifeq(isMin);
      cb.pop2();
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(isMin);
      cb.pop2();
      cb.lconst_1();
      cb.labelBinding(done);
      return;
    }
    long ad = d < 0 ? -d : d;
    if (Long.bitCount(ad) == 1) {
      int k = Long.numberOfTrailingZeros(ad);
      // Bias rounds toward zero: add (ad-1) to negative dividends only.
      // The dup2 copy is consumed by the comparison; both arms leave exactly
      // one long ([n] or [n + bias]) for the shift.
      Label nonNeg = cb.newLabel();
      cb.dup2();
      cb.lconst_0();
      cb.lcmp();
      cb.ifge(nonNeg);
      cb.ldc(ad - 1);
      cb.ladd();
      cb.labelBinding(nonNeg);
      cb.bipush(k);
      cb.lshr();
      if (d < 0) {
        cb.lneg();
      }
      return;
    }
    MagicDiv ms = magicFor(d);
    // [n] -> [n, m] -> [hi]; multiplyHigh is commutative.
    cb.ldc(ms.magic());
    cb.invokestatic(CD_MATH, "multiplyHigh", JJ_J);
    if (ms.magic() < 0) {
      cb.lload(numSlot);
      cb.ladd();
    }
    if (ms.shift() != 0) {
      cb.bipush(ms.shift());
      cb.lshr();
    }
    // Truncation fixup: q -= (n >> 63), i.e. add one for negative dividends.
    cb.lload(numSlot);
    cb.bipush(63);
    cb.lshr();
    cb.lsub();
    if (d < 0) {
      cb.lneg();
    }
  }

  /**
   * Slot form of constant-divisor quot. Loads the dividend from
   * {@code numSlot}, stores the quotient to {@code resSlot}.
   */
  public static void emitQuotIntConst(CodeBuilder cb, int numSlot, long d, int resSlot) {
    cb.lload(numSlot);
    emitQuotConstStack(cb, numSlot, d);
    cb.lstore(resSlot);
  }

  /**
   * Slot form of constant-divisor rem: {@code r = n - quot(n,d)*d}.
   * {@code tmpSlot} is a scratch long slot.
   */
  public static void emitRemIntConst(CodeBuilder cb, int numSlot, long d, int resSlot, int tmpSlot) {
    emitQuotIntConst(cb, numSlot, d, tmpSlot);
    cb.lload(numSlot);
    cb.lload(tmpSlot);
    cb.ldc(d);
    cb.lmul();
    cb.lsub();
    cb.lstore(resSlot);
  }

  /**
   * Slot form of constant-divisor quotRem: truncating pair from one magic
   * quotient plus a multiply-subtract.
   */
  public static void emitQuotRemIntConst(
      CodeBuilder cb, int numSlot, long d, int qSlot, int rSlot) {
    emitQuotIntConst(cb, numSlot, d, qSlot);
    cb.lload(numSlot);
    cb.lload(qSlot);
    cb.ldc(d);
    cb.lmul();
    cb.lsub();
    cb.lstore(rSlot);
  }

  /**
   * Slot form of constant-divisor flooring div (Math.floorDiv semantics).
   * {@code tmpQ}, {@code tmpR} and {@code tmpA} are scratch long slots.
   */
  public static void emitDivIntConst(
      CodeBuilder cb, int numSlot, long d, int resSlot, int tmpQ, int tmpR, int tmpA) {
    emitQuotIntConst(cb, numSlot, d, tmpQ);
    cb.lload(numSlot);
    cb.lload(tmpQ);
    cb.ldc(d);
    cb.lmul();
    cb.lsub();
    cb.lstore(tmpR);
    floorAdjustInPlace(cb, tmpQ, tmpR, d, tmpA);
    cb.lload(tmpQ);
    cb.lstore(resSlot);
  }

  /**
   * Slot form of constant-divisor flooring mod (Math.floorMod semantics).
   * Scratch slots as in {@link #emitDivIntConst}.
   */
  public static void emitModIntConst(
      CodeBuilder cb, int numSlot, long d, int resSlot, int tmpQ, int tmpR, int tmpA) {
    emitQuotIntConst(cb, numSlot, d, tmpQ);
    cb.lload(numSlot);
    cb.lload(tmpQ);
    cb.ldc(d);
    cb.lmul();
    cb.lsub();
    cb.lstore(tmpR);
    floorAdjustInPlace(cb, tmpQ, tmpR, d, tmpA);
    cb.lload(tmpR);
    cb.lstore(resSlot);
  }

  /** Shared flooring fixup: adjusts the (q, r) pair held in slot pair. */
  private static void floorAdjustInPlace(CodeBuilder cb, int qSlot, int rSlot, long d, int tmpA) {
    cb.lload(rSlot);
    cb.lload(rSlot);
    cb.lneg();
    cb.lor();
    cb.bipush(63);
    cb.lushr();
    cb.lload(rSlot);
    cb.ldc(d);
    cb.lxor();
    cb.bipush(63);
    cb.lushr();
    cb.land();
    cb.lstore(tmpA);
    cb.lload(qSlot);
    cb.lload(tmpA);
    cb.lsub();
    cb.lstore(qSlot);
    cb.lload(rSlot);
    cb.lload(tmpA);
    cb.ldc(d);
    cb.lmul();
    cb.ladd();
    cb.lstore(rSlot);
  }

  /**
   * Slot form of unsigned word quot by a power-of-two constant:
   * {@code q = n >>> k}. The divisor must satisfy {@link #isPow2Divisor}.
   * See Note [Constant-Divisor and Width Preconditions].
   */
  public static void emitQuotWordPow2(CodeBuilder cb, int numSlot, long d, int resSlot) {
    if (!isPow2Divisor(d)) {
      throw refusePow2("emitQuotWordPow2", d);
    }
    cb.lload(numSlot);
    cb.bipush(Long.numberOfTrailingZeros(d));
    cb.lushr();
    cb.lstore(resSlot);
  }

  /**
   * Slot form of unsigned word rem by a power-of-two constant:
   * {@code r = n & (d - 1)}. The divisor must satisfy {@link #isPow2Divisor}.
   * See Note [Constant-Divisor and Width Preconditions].
   */
  public static void emitRemWordPow2(CodeBuilder cb, int numSlot, long d, int resSlot) {
    if (!isPow2Divisor(d)) {
      throw refusePow2("emitRemWordPow2", d);
    }
    cb.lload(numSlot);
    cb.ldc(d - 1);
    cb.land();
    cb.lstore(resSlot);
  }
}
