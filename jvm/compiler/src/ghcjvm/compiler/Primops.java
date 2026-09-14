// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_Long;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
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

    // Conversions and Char#: a Char# is a word-lane code point.
    unary("int2Word#", cb -> {});
    unary("word2Int#", cb -> {});
    unary("chr#", cb -> {});
    unary("ord#", cb -> {});
    signedCompare("eqChar#", CodeBuilder::ifeq);
    signedCompare("neChar#", CodeBuilder::ifne);
    signedCompare("ltChar#", CodeBuilder::iflt);
    signedCompare("leChar#", CodeBuilder::ifle);
    signedCompare("gtChar#", CodeBuilder::ifgt);
    signedCompare("geChar#", CodeBuilder::ifge);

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
  }
}
