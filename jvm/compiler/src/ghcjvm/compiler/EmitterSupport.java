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

  public static final MethodTypeDesc JJ_J = MethodTypeDesc.of(CD_long, CD_long, CD_long);
  public static final MethodTypeDesc JJ_I = MethodTypeDesc.of(CD_int, CD_long, CD_long);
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

  /** Re-establishes the canonical form of a {@code bits}-wide value on the stack. */
  public static void narrow(CodeBuilder cb, int bits, boolean signed) {
    if (bits == 64) {
      return;
    }
    if (signed) {
      cb.bipush(64 - bits);
      cb.lshl();
      cb.bipush(64 - bits);
      cb.lshr();
    } else {
      cb.ldc((1L << bits) - 1);
      cb.land();
    }
  }

  /** {@code op}, then the canonical form of its {@code bits}-wide result. */
  public static Consumer<CodeBuilder> narrowed(Consumer<CodeBuilder> op, int bits, boolean signed) {
    return op.andThen(cb -> narrow(cb, bits, signed));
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
      cb.ldc(2.0f);
      cb.fmul();
    }
    cb.labelBinding(done);
  }

  /** Load a long local and narrow with {@link Math#toIntExact(long)}. */
  public static void emitExactInt(CodeBuilder cb, int longSlot) {
    cb.lload(longSlot);
    cb.invokestatic(CD_MATH, "toIntExact", MT_TO_INT_EXACT);
  }
}
