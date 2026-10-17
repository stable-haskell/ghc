// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import ghcjvm.compiler.IntFamily;
import ghcjvm.compiler.Primops;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;

/**
 * Retained product API writer for IR v0: lowers a finished
 * {@link IrV0.IrFunc} worker to one static {@code (long) -> long} method
 * body. This is the only file of the API-writer slice that touches the
 * product bytecode writer ({@link ClassFile}); transport and builder
 * files stay bytecode-free.
 *
 * <p>Every {@code PrimAddInt} node is emitted through the reference
 * {@link IntFamily} {@code +#} emitter (the {@code lload}/{@code lload}/
 * {@code ladd}/{@code lstore} sequence), never a locally reimplemented
 * add. {@code Param}/{@code ConstI64} nodes move through long locals.
 *
 * <p>Fail-closed: the function is first replayed through a fresh
 * {@link IrV0.Builder} in index order, so every builder refusal
 * (R3/R5/R6/R7/R8/R9/R11/R13) still binds this path even though the
 * record constructor is public. The single-method shape additionally
 * requires at most one param (index 0, the method argument); anything
 * else, an unknown opcode, or a missing {@code +#} emitter is refused
 * with {@link IrV0.Refused}.
 */
public final class IrBodyEmitter {
  private IrBodyEmitter() {}

  /**
   * Emits the method body of {@code func} into {@code cb}: the method
   * argument (slot 0) feeds param 0, node {@code i} lands in long local
   * {@code 2 + 2 * i}, and the root local is returned.
   */
  public static void emitBody(CodeBuilder cb, IrV0.IrFunc func) {
    if (cb == null || func == null) {
      throw new IrV0.Refused("emitter null body or function");
    }
    Primops.Emitter add = new IntFamily().emitters().get("+#");
    if (add == null) {
      throw new IrV0.Refused("emitter reference +# emitter missing");
    }
    // Replay through the builder: re-enforces every builder refusal on
    // this path (the record constructor alone cannot be trusted).
    IrV0.Builder check = new IrV0.Builder();
    int params = 0;
    for (IrV0.Node n : func.nodes()) {
      if (n == null) {
        throw new IrV0.Refused("emitter null node");
      }
      switch (n.opcode()) {
        case IrV0.OP_PARAM -> {
          if (n.imm() != (long) (int) n.imm()) {
            throw new IrV0.Refused("emitter param index out of int range");
          }
          check.param((int) n.imm());
          params++;
        }
        case IrV0.OP_CONST_I64 -> check.constI64(n.imm());
        case IrV0.OP_PRIM_ADD_INT -> {
          int[] ops = n.operands();
          if (ops.length != 2) {
            throw new IrV0.Refused("emitter PrimAddInt needs 2 operands");
          }
          check.primAddInt(ops[0], ops[1]);
        }
        default -> throw new IrV0.Refused("emitter unknown opcode " + n.opcode());
      }
    }
    IrV0.IrFunc validated = check.finish(func.name(), func.root());
    if (!validated.equals(func)) {
      throw new IrV0.Refused("emitter function mismatch after rebuild");
    }
    if (params > 1) {
      throw new IrV0.Refused(
          "emitter (long)->long body takes at most one param, got " + params);
    }
    for (int i = 0; i < func.nodes().size(); i++) {
      IrV0.Node n = func.nodes().get(i);
      int slot = slot(i);
      switch (n.opcode()) {
        case IrV0.OP_PARAM -> {
          cb.lload(0);
          cb.lstore(slot);
        }
        case IrV0.OP_CONST_I64 -> {
          cb.ldc(n.imm());
          cb.lstore(slot);
        }
        case IrV0.OP_PRIM_ADD_INT -> {
          int[] ops = n.operands();
          add.emit(cb, new int[] {slot(ops[0]), slot(ops[1])}, new int[] {slot});
        }
        default -> throw new IrV0.Refused("emitter unknown opcode " + n.opcode());
      }
    }
    cb.lload(slot(func.root()));
    cb.lreturn();
  }

  /**
   * Builds one class (owner {@code owner}) holding a single
   * {@code public static (long) -> long} method {@code methodName} whose
   * body is {@link #emitBody}. The method name must satisfy the T1 name
   * grammar (1..64 chars, {@code [A-Za-z_$][A-Za-z0-9_$]*}).
   */
  public static byte[] emitClass(IrV0.IrFunc func, ClassDesc owner, String methodName) {
    if (owner == null) {
      throw new IrV0.Refused("emitter null class owner");
    }
    checkMethodName(methodName);
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
    return ClassFile.of().build(owner,
        clb -> clb.withMethodBody(methodName, mt,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> emitBody(cb, func)));
  }

  /**
   * Builds one runnable class (owner {@code owner}): the worker method
   * {@code op} plus {@code public static void main(String[])} printing
   * {@code op(41L)} (the plusOne demonstration constant). This is the
   * observable composition of a natively lowered worker through the
   * retained API writer; production admission still uses the validated
   * reference route.
   */
  public static byte[] emitProgram(IrV0.IrFunc func, ClassDesc owner) {
    if (owner == null) {
      throw new IrV0.Refused("emitter null class owner");
    }
    MethodTypeDesc mt =
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
    return ClassFile.of().build(owner, clb -> {
      clb.withMethodBody("op", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> emitBody(cb, func));
      clb.withMethodBody("main",
          MethodTypeDesc.of(ConstantDescs.CD_void,
              ConstantDescs.CD_String.arrayType()),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            cb.getstatic(ClassDesc.of("java.lang.System"), "out",
                ClassDesc.of("java.io.PrintStream"));
            cb.ldc(41L);
            cb.invokestatic(owner, "op", mt);
            cb.invokevirtual(ClassDesc.of("java.io.PrintStream"), "println",
                MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_long));
            cb.return_();
          });
    });
  }

  /** Long local for node {@code i}: slot 0..1 holds the argument. */
  private static int slot(int node) {
    return 2 + 2 * node;
  }

  private static void checkMethodName(String name) {
    if (name == null || name.isEmpty() || name.length() > 64) {
      throw new IrV0.Refused("emitter bad method name");
    }
    if (!isNameStart(name.charAt(0))) {
      throw new IrV0.Refused("emitter bad method name `" + name + "`");
    }
    for (int i = 1; i < name.length(); i++) {
      char c = name.charAt(i);
      if (!isNameStart(c) && !(c >= '0' && c <= '9')) {
        throw new IrV0.Refused("emitter bad method name `" + name + "`");
      }
    }
  }

  private static boolean isNameStart(char c) {
    return c >= 'A' && c <= 'Z'
        || c >= 'a' && c <= 'z'
        || c == '_' || c == '$';
  }
}
