// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_Long;
import static java.lang.constant.ConstantDescs.CD_Float;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.HashMap;
import java.util.Map;
import java.util.function.Consumer;

/**
 * The primops of the Goal 0022 subset and their bytecode.
 *
 * <p>Every argument and result is a word-lane value in a {@code long} local
 * slot. {@code Double#} values are raw IEEE-754 bits; an emitter converts at
 * its boundary. Comparisons yield {@code Int#} 1 or 0. Division by zero is
 * not defined by GHC for these primops and is not handled here.
 *
 * <p>Canonical forms (Goal 0005 P02, P03): an {@code Int8#}, {@code Int16#} or
 * {@code Int32#} is sign-extended to 64 bits and a {@code Word8#},
 * {@code Word16#} or {@code Word32#} zero-extended, so every narrow result is
 * narrowed again; {@code Int64#} and {@code Word64#} are {@code Int#} and
 * {@code Word#}. A {@code Float#} is its raw IEEE-754 binary32 bits,
 * zero-extended, which makes the bit casts identities.
 */
public final class Primops {
  private Primops() {}

  /** Emits code that reads {@code args} slots and writes {@code results} slots. */
  @FunctionalInterface
  public interface Emitter {
    void emit(CodeBuilder cb, int[] args, int[] results);
  }

  public record Spec(int arity, int results, Emitter emitter) {}

  private static final Map<String, Spec> SPECS = new HashMap<>();

  private static final MethodTypeDesc JJ_J = MethodTypeDesc.of(CD_long, CD_long, CD_long);
  private static final MethodTypeDesc JJ_I = MethodTypeDesc.of(CD_int, CD_long, CD_long);
  private static final MethodTypeDesc J_D = MethodTypeDesc.of(CD_double, CD_long);
  private static final MethodTypeDesc D_J = MethodTypeDesc.of(CD_long, CD_double);
  private static final MethodTypeDesc D_D = MethodTypeDesc.of(CD_double, CD_double);
  private static final MethodTypeDesc I_F = MethodTypeDesc.of(CD_float, CD_int);
  private static final MethodTypeDesc F_I = MethodTypeDesc.of(CD_int, CD_float);
  private static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");

  public static boolean supported(String name) {
    return SPECS.containsKey(name);
  }

  public static Spec spec(String name) {
    Spec s = SPECS.get(name);
    if (s == null) {
      throw new IllegalArgumentException("unsupported primop " + name);
    }
    return s;
  }

  private static void binary(String name, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      op.accept(cb);
      cb.lstore(r[0]);
    }));
  }

  private static void unary(String name, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      op.accept(cb);
      cb.lstore(r[0]);
    }));
  }

  /** Shift: the count is a word, the JVM takes an int. */
  private static void shift(String name, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.l2i();
      op.accept(cb);
      cb.lstore(r[0]);
    }));
  }

  /** Leaves an int on the stack that the comparison's branch tests. */
  @FunctionalInterface
  private interface Loader {
    void load(CodeBuilder cb, int[] args);
  }

  @FunctionalInterface
  private interface BranchOp {
    void jump(CodeBuilder cb, Label target);
  }

  /** A comparison yielding Int# 1 when {@code branch} jumps and 0 otherwise. */
  private static void compare(String name, Loader load, BranchOp branch) {
    SPECS.put(name, new Spec(2, 1, (cb, a, r) -> {
      Label yes = cb.newLabel();
      Label done = cb.newLabel();
      load.load(cb, a);
      branch.jump(cb, yes);
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(yes);
      cb.lconst_1();
      cb.labelBinding(done);
      cb.lstore(r[0]);
    }));
  }

  private static void signedCompare(String name, BranchOp branch) {
    compare(name, (cb, a) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lcmp();
    }, branch);
  }

  private static void unsignedCompare(String name, BranchOp branch) {
    compare(name, (cb, a) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "compareUnsigned", JJ_I);
    }, branch);
  }

  /** {@code nanIsGreater} picks dcmpg, so an unordered result fails a less-than test. */
  private static void doubleCompare(String name, boolean nanIsGreater, BranchOp branch) {
    compare(name, (cb, a) -> {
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

  private static void doubleBinary(String name, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      op.accept(cb);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
  }

  /** Re-establishes the canonical form of a {@code bits}-wide value on the stack. */
  private static void narrow(CodeBuilder cb, int bits, boolean signed) {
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
  private static Consumer<CodeBuilder> narrowed(Consumer<CodeBuilder> op, int bits, boolean signed) {
    return op.andThen(cb -> narrow(cb, bits, signed));
  }

  private static void order(String name, BranchOp branch, boolean unsigned) {
    if (unsigned) {
      unsignedCompare(name, branch);
    } else {
      signedCompare(name, branch);
    }
  }

  private static void loadFloat(CodeBuilder cb, int slot) {
    cb.lload(slot);
    cb.l2i();
    cb.invokestatic(CD_Float, "intBitsToFloat", I_F);
  }

  private static void storeFloat(CodeBuilder cb, int slot) {
    cb.invokestatic(CD_Float, "floatToRawIntBits", F_I);
    cb.i2l();
    cb.ldc(0xFFFF_FFFFL);
    cb.land();
    cb.lstore(slot);
  }

  private static void floatBinary(String name, Consumer<CodeBuilder> op) {
    SPECS.put(name, new Spec(2, 1, (cb, a, r) -> {
      loadFloat(cb, a[0]);
      loadFloat(cb, a[1]);
      op.accept(cb);
      storeFloat(cb, r[0]);
    }));
  }

  /** As {@link #doubleCompare}, with fcmpg and fcmpl. */
  private static void floatCompare(String name, boolean nanIsGreater, BranchOp branch) {
    compare(name, (cb, a) -> {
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
  private static void unsignedToFloating(CodeBuilder cb, int slot, boolean toDouble) {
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

  /**
   * One width of the sized integer primops, named as GHC 9.14 names them:
   * {@code IntN#} when {@code signed}, otherwise {@code WordN#}.
   */
  private static void sized(int bits, boolean signed) {
    String base = signed ? "Int" : "Word";
    String type = base + bits;
    String lower = signed ? "int" : "word";
    binary("plus" + type + "#", narrowed(CodeBuilder::ladd, bits, signed));
    binary("sub" + type + "#", narrowed(CodeBuilder::lsub, bits, signed));
    binary("times" + type + "#", narrowed(CodeBuilder::lmul, bits, signed));
    if (signed) {
      binary("quot" + type + "#", narrowed(CodeBuilder::ldiv, bits, true));
      binary("rem" + type + "#", narrowed(CodeBuilder::lrem, bits, true));
      unary("negate" + type + "#", narrowed(CodeBuilder::lneg, bits, true));
    } else if (bits == 64) {
      binary("quotWord64#", cb -> cb.invokestatic(CD_Long, "divideUnsigned", JJ_J));
      binary("remWord64#", cb -> cb.invokestatic(CD_Long, "remainderUnsigned", JJ_J));
    } else {
      // Zero-extended operands are non-negative, so signed division is exact.
      binary("quot" + type + "#", CodeBuilder::ldiv);
      binary("rem" + type + "#", CodeBuilder::lrem);
    }
    if (bits == 64) {
      String prefix = signed ? "uncheckedIShift" : "uncheckedShift";
      shift(prefix + "L64#", CodeBuilder::lshl);
      shift(prefix + "RL64#", CodeBuilder::lushr);
      if (signed) {
        shift(prefix + "RA64#", CodeBuilder::lshr);
      } else {
        binary("and64#", CodeBuilder::land);
        binary("or64#", CodeBuilder::lor);
        binary("xor64#", CodeBuilder::lxor);
        unary("not64#", cb -> {
          cb.ldc(-1L);
          cb.lxor();
        });
      }
    } else if (signed) {
      shift("uncheckedShiftL" + type + "#", narrowed(CodeBuilder::lshl, bits, true));
      shift("uncheckedShiftRA" + type + "#", CodeBuilder::lshr);
      // A logical shift sees the N-bit pattern: zero-extend, shift, sign-extend.
      SPECS.put("uncheckedShiftRL" + type + "#", new Spec(2, 1, (cb, a, r) -> {
        cb.lload(a[0]);
        narrow(cb, bits, false);
        cb.lload(a[1]);
        cb.l2i();
        cb.lushr();
        narrow(cb, bits, true);
        cb.lstore(r[0]);
      }));
    } else {
      shift("uncheckedShiftL" + type + "#", narrowed(CodeBuilder::lshl, bits, false));
      shift("uncheckedShiftRL" + type + "#", CodeBuilder::lushr);
      binary("and" + type + "#", CodeBuilder::land);
      binary("or" + type + "#", CodeBuilder::lor);
      binary("xor" + type + "#", CodeBuilder::lxor);
      unary("not" + type + "#", narrowed(cb -> {
        cb.ldc(-1L);
        cb.lxor();
      }, bits, false));
    }
    // Canonical IntN# order as signed longs, and so do zero-extended WordN# below 64 bits.
    boolean unsigned = !signed && bits == 64;
    signedCompare("eq" + type + "#", CodeBuilder::ifeq);
    signedCompare("ne" + type + "#", CodeBuilder::ifne);
    order("lt" + type + "#", CodeBuilder::iflt, unsigned);
    order("le" + type + "#", CodeBuilder::ifle, unsigned);
    order("gt" + type + "#", CodeBuilder::ifgt, unsigned);
    order("ge" + type + "#", CodeBuilder::ifge, unsigned);
    unary(lower + "To" + type + "#", narrowed(cb -> {}, bits, signed));
    unary(lower + bits + "To" + base + "#", cb -> {});
    unary(lower + bits + "To" + (signed ? "Word" : "Int") + bits + "#", narrowed(cb -> {}, bits, !signed));
    if (bits < 64) {
      unary("narrow" + bits + base + "#", narrowed(cb -> {}, bits, signed));
    }
  }

  static {
    // Int#
    binary("+#", CodeBuilder::ladd);
    binary("-#", CodeBuilder::lsub);
    binary("*#", CodeBuilder::lmul);
    binary("quotInt#", CodeBuilder::ldiv);
    binary("remInt#", CodeBuilder::lrem);
    binary("andI#", CodeBuilder::land);
    binary("orI#", CodeBuilder::lor);
    binary("xorI#", CodeBuilder::lxor);
    unary("negateInt#", CodeBuilder::lneg);
    unary("notI#", cb -> {
      cb.ldc(-1L);
      cb.lxor();
    });
    shift("uncheckedIShiftL#", CodeBuilder::lshl);
    shift("uncheckedIShiftRA#", CodeBuilder::lshr);
    shift("uncheckedIShiftRL#", CodeBuilder::lushr);
    signedCompare("==#", CodeBuilder::ifeq);
    signedCompare("/=#", CodeBuilder::ifne);
    signedCompare("<#", CodeBuilder::iflt);
    signedCompare("<=#", CodeBuilder::ifle);
    signedCompare(">#", CodeBuilder::ifgt);
    signedCompare(">=#", CodeBuilder::ifge);
    SPECS.put("quotRemInt#", new Spec(2, 2, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.ldiv();
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lrem();
      cb.lstore(r[1]);
    }));

    // Word#
    binary("plusWord#", CodeBuilder::ladd);
    binary("minusWord#", CodeBuilder::lsub);
    binary("timesWord#", CodeBuilder::lmul);
    binary("quotWord#", cb -> cb.invokestatic(CD_Long, "divideUnsigned", JJ_J));
    binary("remWord#", cb -> cb.invokestatic(CD_Long, "remainderUnsigned", JJ_J));
    binary("and#", CodeBuilder::land);
    binary("or#", CodeBuilder::lor);
    binary("xor#", CodeBuilder::lxor);
    unary("not#", cb -> {
      cb.ldc(-1L);
      cb.lxor();
    });
    shift("uncheckedShiftL#", CodeBuilder::lshl);
    shift("uncheckedShiftRL#", CodeBuilder::lushr);
    signedCompare("eqWord#", CodeBuilder::ifeq);
    signedCompare("neWord#", CodeBuilder::ifne);
    unsignedCompare("ltWord#", CodeBuilder::iflt);
    unsignedCompare("leWord#", CodeBuilder::ifle);
    unsignedCompare("gtWord#", CodeBuilder::ifgt);
    unsignedCompare("geWord#", CodeBuilder::ifge);
    SPECS.put("quotRemWord#", new Spec(2, 2, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "divideUnsigned", JJ_J);
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "remainderUnsigned", JJ_J);
      cb.lstore(r[1]);
    }));

    // Conversions and Char#: a Char# is a word-lane code point. `chr#` does not
    // range-check, and GHC orders Char# unsigned (StgToCmm/Prim.hs: MO_U_Lt,
    // MO_U_Le, MO_U_Gt, MO_U_Ge), so a Char# with its top bit set sorts above
    // every code point.
    unary("int2Word#", cb -> {});
    unary("word2Int#", cb -> {});
    unary("chr#", cb -> {});
    unary("ord#", cb -> {});
    signedCompare("eqChar#", CodeBuilder::ifeq);
    signedCompare("neChar#", CodeBuilder::ifne);
    unsignedCompare("ltChar#", CodeBuilder::iflt);
    unsignedCompare("leChar#", CodeBuilder::ifle);
    unsignedCompare("gtChar#", CodeBuilder::ifgt);
    unsignedCompare("geChar#", CodeBuilder::ifge);

    // Double#. NaN compares false except under /=.
    doubleBinary("+##", CodeBuilder::dadd);
    doubleBinary("-##", CodeBuilder::dsub);
    doubleBinary("*##", CodeBuilder::dmul);
    doubleBinary("/##", CodeBuilder::ddiv);
    doubleCompare("==##", false, CodeBuilder::ifeq);
    doubleCompare("/=##", false, CodeBuilder::ifne);
    doubleCompare("<##", true, CodeBuilder::iflt);
    doubleCompare("<=##", true, CodeBuilder::ifle);
    doubleCompare(">##", false, CodeBuilder::ifgt);
    doubleCompare(">=##", false, CodeBuilder::ifge);
    SPECS.put("negateDouble#", new Spec(1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.dneg();
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    SPECS.put("int2Double#", new Spec(1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.l2d();
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    SPECS.put("double2Int#", new Spec(1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.d2l();
      cb.lstore(r[0]);
    }));
    // Math.sqrt is correctly rounded (its specification); fabs clears the sign bit, as C fabs does.
    SPECS.put("sqrtDouble#", new Spec(1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", J_D);
      cb.invokestatic(CD_MATH, "sqrt", D_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    unary("fabsDouble#", cb -> {
      cb.ldc(Long.MAX_VALUE);
      cb.land();
    });
    SPECS.put("word2Double#", new Spec(1, 1, (cb, a, r) -> {
      unsignedToFloating(cb, a[0], true);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", D_J);
      cb.lstore(r[0]);
    }));
    unary("castDoubleToWord64#", cb -> {});
    unary("castWord64ToDouble#", cb -> {});

    // Float#. NaN compares false except under /=. sqrtFloat# is not lowered.
    floatBinary("plusFloat#", CodeBuilder::fadd);
    floatBinary("minusFloat#", CodeBuilder::fsub);
    floatBinary("timesFloat#", CodeBuilder::fmul);
    floatBinary("divideFloat#", CodeBuilder::fdiv);
    floatCompare("eqFloat#", false, CodeBuilder::ifeq);
    floatCompare("neFloat#", false, CodeBuilder::ifne);
    floatCompare("ltFloat#", true, CodeBuilder::iflt);
    floatCompare("leFloat#", true, CodeBuilder::ifle);
    floatCompare("gtFloat#", false, CodeBuilder::ifgt);
    floatCompare("geFloat#", false, CodeBuilder::ifge);
    SPECS.put("negateFloat#", new Spec(1, 1, (cb, a, r) -> {
      loadFloat(cb, a[0]);
      cb.fneg();
      storeFloat(cb, r[0]);
    }));
    unary("fabsFloat#", cb -> {
      cb.ldc(0x7FFF_FFFFL);
      cb.land();
    });
    SPECS.put("int2Float#", new Spec(1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.l2f();
      storeFloat(cb, r[0]);
    }));
    SPECS.put("word2Float#", new Spec(1, 1, (cb, a, r) -> {
      unsignedToFloating(cb, a[0], false);
      storeFloat(cb, r[0]);
    }));
    unary("castFloatToWord32#", cb -> {});
    unary("castWord32ToFloat#", cb -> {});

    // Sized integers: Int8# to Int64#, Word8# to Word64#.
    for (int bits : new int[] {8, 16, 32, 64}) {
      sized(bits, true);
      sized(bits, false);
    }
  }
}
