// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Handler-owned, one-CX-per-dispatch lowering for the two adopted NAND primops.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code keySet}/{@code
 * Set.of}); the result-lane shapes are hoisted statics (no per-emit
 * {@code List.of}); and the refusing emitters keep their exact {@code
 * IllegalStateException} contract (NAND must be emitted by Codegen).
 */
public final class NandFamily implements PrimopFamilySpi {
  private static final String ADDR = "fetchNandWordAddr#";
  private static final String ARRAY = "fetchNandIntArray#";
  private static final ClassDesc CD_NAND_RESUME = ClassDesc.of("ghcjvm.rts.NandResume");
  // Keep family class initialization independent of Codegen's static fields:
  // Codegen constructs/registers families while its own primop tables initialize.
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final MethodTypeDesc MT_FRAME = MethodTypeDesc.of(CD_INFO);
  private static final MethodTypeDesc MT_CLEAR_BANK = MethodTypeDesc.of(CD_void);

  private static final Map<String, Handler> HANDLERS = Map.of(
      ADDR, (op, k, m, ctx) -> emit(op, k, m, ctx, false),
      ARRAY, (op, k, m, ctx) -> emit(op, k, m, ctx, true));
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      ADDR, refusing(ADDR), ARRAY, refusing(ARRAY));

  // B3 prim-misc static registries and lane shapes: the S3 gates and the
  // handler query these per instantiation/emission, so fresh per-call
  // sets/lists would allocate with zero information.
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();
  private static final Set<String> CODEGEN_OWNED = HANDLERS.keySet();
  private static final List<Rep> WORD_RESULTS = List.of(Rep.WORD);
  private static final List<Rep> INT_RESULTS = List.of(Rep.INT);

  private static Primops.Emitter refusing(String name) {
    return (cb, args, results) -> {
      throw new IllegalStateException(name.concat(" must be emitted by Codegen"));
    };
  }

  @Override
  public String id() {
    return "nand";
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  /**
   * Fail-closed op/arg-list read: a null op, a null arg list, or a null
   * op identity refuses with the handler's arity diagnostic instead of
   * throwing a raw {@link NullPointerException}. The guard resolves
   * before any frame push, so refusals still emit no bytes.
   */
  private static List<Arg> requireOpArgs(OpE op, String name) throws Codegen.Failure {
    if (op == null || op.args() == null || op.op() == null || op.op().name() == null
        || op.resultReps() == null) {
      throw new Codegen.Failure(name + " has an invalid argument or result shape");
    }
    return op.args();
  }

  private static void emit(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx, boolean array)
      throws Codegen.Failure {
    String name = array ? ARRAY : ADDR;
    List<Arg> args = requireOpArgs(op, name);
    // The normalized JSTG OpE carries only physical result lanes. State# is
    // present in the Spec's logical shape, but Reader/Admission elide it from
    // resultReps before this handler sees the operation.
    List<Rep> results = array ? INT_RESULTS : WORD_RESULTS;
    int arity = array ? 4 : 3;
    if (!op.op().name().equals(name) || args.size() != arity
        || !op.resultReps().equals(results)) {
      throw new Codegen.Failure(name + " has an invalid argument or result shape");
    }

    Codegen.Val carrier = value(ctx, args.get(0), m, name + " carrier");
    if (!carrier.ref() || carrier.local() == null) {
      throw new Codegen.Failure(name + " expects a reference-lane carrier local");
    }
    int operandIndex = array ? 2 : 1;
    Codegen.Val operand = value(ctx, args.get(operandIndex), m, name + " operand");
    if (operand.ref() || (operand.local() == null && operand.word() == null)) {
      throw new Codegen.Failure(name + " expects a word-lane operand");
    }
    if (array) {
      Codegen.Val index = value(ctx, args.get(1), m, name + " index");
      if (index.ref() || (index.local() == null && index.word() == null)) {
        throw new Codegen.Failure(name + " expects a word-lane array index");
      }
    }
    Arg state = args.get(arity - 1);
    if (!(state instanceof VarArg va) || m.locals.containsKey(va.id().key())
        || (va.id().isLocal() && !m.zeroWidth.contains(va.id().key()))) {
      throw new Codegen.Failure(name + " expects a zero-width State# argument");
    }

    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    ctx.pushReturnFrameIfNeeded(k, m);

    CodeBuilder cb = m.cb;
    // The retry descriptor exposes only its carrier reference. Remove all
    // unrelated/stale result refs before setting that exact live extent.
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    ctx.load(carrier, cb);
    cb.aastore();

    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    ctx.load(operand, cb);
    cb.lastore();

    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_1();
    if (array) {
      Codegen.Val index = ctx.argVal(args.get(1), m);
      ctx.load(index, cb);
    } else {
      cb.lconst_0();
    }
    cb.lastore();

    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_2();
    cb.lconst_0(); // A permitted initial witness guess; failures replace it.
    cb.lastore();

    cb.aload(1);
    cb.invokestatic(CD_NAND_RESUME, array ? "arrayFrame" : "addrFrame", MT_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    cb.ldc(Abi.CONTINUE);
    cb.ireturn();
  }

  private static Codegen.Val value(CodegenCtx ctx, Arg arg, Codegen.Method m, String what)
      throws Codegen.Failure {
    if (arg == null) {
      throw new Codegen.Failure(what + " has no runtime value");
    }
    Codegen.Val value = ctx.argVal(arg, m);
    if (value.local() == null && value.word() == null) {
      throw new Codegen.Failure(what + " has no runtime value");
    }
    return value;
  }
}
