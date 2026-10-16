// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code heapclosure} family check: frozen {@code closureSize#} handler
 * shape, the guard battery, emitted-classfile call-shape pins, live
 * tail/non-tail/fault execution through the dispatcher, and the
 * constructor-allocation charge pins for both {@code allocate} branches
 * (fixed-shape and N) plus charge absence outside {@code allocate}.
 *
 * <p>Modes: default (no arguments) pins the production {@link
 * HeapClosureFamily} handler through test-local shapes plus real emission
 * and execution (green before coordinator registration); {@code registered}
 * proves live {@code Primops.spec} shape and emitter identity (red until the
 * coordinator-owned registration lands — the failing-first leg).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test> ghcjvm.compiler.HeapClosureEmitCheck
 * [registered]}.
 */
public final class HeapClosureEmitCheck {
  private HeapClosureEmitCheck() {}

  private static final HeapClosureFamily FAMILY = new HeapClosureFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("closureSize#");
  private static final String OP = "closureSize#";
  private static final Ident CLOSURE = ident("closure");
  private static final Ident EXTRA = ident("extra");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("HeapClosureEmitCheck: " + name);
    }
    checks++;
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE operation(List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", OP, null, null, null, null, null), args, results, null);
  }

  private static OpE operation() {
    return operation(List.of(new VarArg(CLOSURE)), List.of(Rep.INT));
  }

  /** The discriminator value: Word8#/Addr#/Word8# measures 4 words. */
  private static Con triple() {
    Info info = Info.constructor("HC.Triple", 1,
        new byte[] {ghcjvm.rts.Abi.REP_WORD8, ghcjvm.rts.Abi.REP_REF, ghcjvm.rts.Abi.REP_WORD8},
        new String[] {"word8", "addr", "word8"});
    return Con.make(info, new long[] {7, 9},
        new Object[] {Addr.staticBytes(new byte[] {0x41})});
  }

  private static void guards() {
    check("family id", FAMILY.id().equals("heapclosure"));
    check("handler keys", FAMILY.handlers().keySet().equals(Set.of(OP)));
    check("emitter keys", FAMILY.emitters().keySet().equals(Set.of(OP)));
    check("codegen owned", FAMILY.codegenOwned().equals(Set.of(OP)));
    check("no control effects", FAMILY.controlEffects().isEmpty());
    check("handler present", HANDLER != null);
    Primops.Emitter emitter = FAMILY.emitters().get(OP);
    Primops.Spec spec = new Primops.Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.INT), emitter);
    check("spec shape", spec.arity() == 1 && spec.results() == 1
        && spec.argSlots() == 1 && spec.resultSlots() == 1
        && spec.argIsRef(0) && !spec.resultIsRef(0)
        && spec.argReps().equals(List.of(Rep.LIFTED))
        && spec.resultReps().equals(List.of(Rep.INT)));
    try {
      emitter.emit(null, new int[] {4}, new int[] {5});
      throw new AssertionError("plain closureSize emitter accepted");
    } catch (IllegalStateException expected) {
      check("plain emitter refuses",
          expected.getMessage().contains("must be emitted by Codegen"));
    }
    try {
      FAMILY.handlers().put(OP, HANDLER);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    try {
      FAMILY.emitters().put(OP, emitter);
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("heapclosure-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean closureRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(CLOSURE.key(), new Codegen.Local(4, closureRef));
    m.next = 5;
    return m;
  }

  private static void handlerGuards() throws Exception {
    Codegen cg = codegen("Guard");
    CodegenCtx ctx = context(cg);
    Codegen.Method m = method(cg, null, true);
    for (List<Arg> bad : List.of(List.<Arg>of(),
        List.<Arg>of(new VarArg(CLOSURE), new VarArg(EXTRA)))) {
      try {
        HANDLER.lower(operation(bad, List.of(Rep.INT)), new Codegen.Tail(), m, ctx);
        throw new AssertionError("arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("arity refusal " + bad.size(),
            expected.getMessage().contains("one argument"));
      }
    }
    try {
      HANDLER.lower(operation(), new Codegen.Tail(), method(cg, null, false), ctx);
      throw new AssertionError("word-lane closure admitted");
    } catch (Codegen.Failure expected) {
      check("reference-lane refusal",
          expected.getMessage().contains("reference local"));
    }
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method newBlock = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    newBlock.setAccessible(true);
    return (Codegen.BlockSpec) newBlock.invoke(cg, kind, name);
  }

  private static void loadRef(CodeBuilder cb, int register, int local) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(register);
    cb.aaload();
    cb.astore(local);
  }

  /**
   * Non-tail join: double {@code f.w[0]} in place and return, proving the
   * join ran with the delivered value (4 becomes 8).
   */
  private static void joinBody(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.iconst_0();
    cb.laload();
    cb.dup2();
    cb.ladd();
    cb.lstore(4);
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.iconst_0();
    cb.lload(4);
    cb.lastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Generated(Code code, byte[] bytes) {}

  private static Generated emit(boolean tail) throws Exception {
    String module = tail ? "HeapClosureTail" : "HeapClosureNonTail";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 0;
    entry.refArgs = 1;
    entry.formalArity = 1;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-size continuation");
      outer.wordArgs = 1;
      outer.refArgs = 0;
      outer.body = HeapClosureEmitCheck::joinBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(), List.of(Rep.INT));
    }
    entry.body = cb -> {
      loadRef(cb, 0, 4);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of()
        .build(ClassDesc.ofInternalName(Codegen.classNameOf("heapclosure-test", module)), clb -> {
          try {
            build.invoke(cg, clb);
          } catch (IllegalAccessException | InvocationTargetException failed) {
            throw new IllegalStateException(failed);
          }
        });
    ProbeLoader loader = new ProbeLoader();
    Class<?> generated = loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check("generated classfile verifies " + tail, errors.isEmpty());
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(mm -> mm.code().stream()).flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance).filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/HeapClosureOps"))
        .toList();
    check("one exact helper invocation " + tail, calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals("closureSize")
        && calls.getFirst().method().type().stringValue()
            .equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"));
    return new Generated((Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]), bytes);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(HeapClosureEmitCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void execution(boolean tail) throws Exception {
    Generated generated = emit(tail);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = triple();
    f.next = generated.code().info(0);
    check("generated size returns DONE " + tail, Dispatcher.run(f) == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("generated size value " + tail, f.w[0] == (tail ? 4 : 8));
    check("generated size clears refs " + tail, f.r[0] == null);
  }

  private static void faultLeg() throws Exception {
    Generated generated = emit(true);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = new Object();
    f.next = generated.code().info(0);
    check("non-conductor faults", Dispatcher.run(f) == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("closureSize#")
        && f.faultMessage().contains("REFUSED"));
  }

  // ---- constructor-allocation charge legs (allocate N + fixed-shape) ----

  private static Ident conIdent(String key) {
    return new Ident(key, "constructor", "charge-test", "ChargeProbe", "data", key, null, 0);
  }

  private static LitArg intLit(long value) {
    return new LitArg(new Lit("number", "int", Long.toString(value), null, null, null, null, null));
  }

  private static List<Instruction> methodInstructions(byte[] bytes, String method) {
    return ClassFile.of().parse(bytes).methods().stream()
        .filter(mm -> mm.methodName().stringValue().equals(method))
        .flatMap(mm -> mm.code().stream())
        .flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance)
        .map(Instruction.class::cast)
        .toList();
  }

  private static List<Instruction> allInstructions(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(mm -> mm.code().stream())
        .flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance)
        .map(Instruction.class::cast)
        .toList();
  }

  private static boolean isALoad(Instruction in, int slot) {
    return in instanceof LoadInstruction load
        && load.opcode().name().startsWith("ALOAD")
        && load.slot() == slot;
  }

  private static boolean isIntConst(Instruction in, int value) {
    return in instanceof ConstantInstruction c && c.constantValue().equals(value);
  }

  private static boolean isLongConst(Instruction in, long value) {
    return in instanceof ConstantInstruction c && c.constantValue().equals(value);
  }

  private static boolean isConsField(Instruction in) {
    return in instanceof FieldInstruction f
        && f.opcode() == Opcode.GETFIELD
        && f.name().stringValue().equals("cons")
        && f.type().stringValue().equals("[Lghcjvm/rts/Info;");
  }

  private static boolean isInvoke(
      Instruction in, Opcode opcode, String owner, String name, String type) {
    return in instanceof InvokeInstruction call
        && call.opcode() == opcode
        && call.method().owner().asInternalName().equals(owner)
        && call.method().name().stringValue().equals(name)
        && call.method().type().stringValue().equals(type);
  }

  private static boolean isCharge(Instruction in) {
    return isInvoke(in, Opcode.INVOKESTATIC, "ghcjvm/rts/AllocationCharge", "chargeAfterSuccess",
        "(Lghcjvm/rts/Fiber;J)V");
  }

  private static byte[] emitAllocateProbe(Ident conId, List<Rep> fieldReps, String shape, String module)
      throws Exception {
    Ident tycon = conIdent("charge-test.Ty");
    Constructor con = new Constructor(conId, tycon, 1, fieldReps.size(), fieldReps, null);
    Doc doc = new Doc("charge-test", module, List.of(), List.of(), Map.of(conId.key(), con),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    Codegen cg = new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 0;
    entry.refArgs = 1;
    entry.formalArity = 1;
    entry.body = cb -> {
      loadRef(cb, 0, 4);
      try {
        Codegen.Method m = method(cg, cb, true);
        List<Arg> args = fieldReps.stream()
            .map(r -> r.isRef() ? (Arg) new VarArg(CLOSURE) : intLit(7))
            .toList();
        Method allocate = Codegen.class.getDeclaredMethod(
            "allocate", Ident.class, List.class, Codegen.Method.class);
        allocate.setAccessible(true);
        allocate.invoke(cg, conId, args, m);
      } catch (ReflectiveOperationException failure) {
        throw new IllegalStateException(failure);
      }
      cb.pop();
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of()
        .build(ClassDesc.ofInternalName(Codegen.classNameOf("charge-test", module)), clb -> {
          try {
            build.invoke(cg, clb);
          } catch (IllegalAccessException | InvocationTargetException failed) {
            throw new IllegalStateException(failed);
          }
        });
    ProbeLoader loader = new ProbeLoader();
    loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption
        .of(ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check("charge probe verifies " + shape, errors.isEmpty());
    return bytes;
  }

  private static void chargeLeg(String shape, String initOwner, String initType, List<Rep> fieldReps)
      throws Exception {
    Ident conId = conIdent("charge-test.Probe" + shape);
    byte[] bytes = emitAllocateProbe(conId, fieldReps, shape, "Charge" + shape);
    List<Instruction> body = methodInstructions(bytes, "b0");
    int site = -1;
    int sites = 0;
    for (int i = 0; i < body.size(); i++) {
      if (isInvoke(body.get(i), Opcode.INVOKESPECIAL, initOwner, "<init>", initType)) {
        site = i;
        sites++;
      }
    }
    check("one allocate site " + shape, sites == 1);
    check("fiber operand first " + shape, isALoad(body.get(site + 1), 1));
    check("charge reads cons element " + shape, isALoad(body.get(site + 2), 0)
        && isConsField(body.get(site + 3))
        && isIntConst(body.get(site + 4), 0)
        && body.get(site + 5).opcode() == Opcode.AALOAD);
    check("charge measures words " + shape,
        isInvoke(body.get(site + 6), Opcode.INVOKESTATIC, "ghcjvm/rts/HeapClosureOps",
            "constructorSizeWords", "(Lghcjvm/rts/Info;)I"));
    check("charge scales bytes " + shape,
        body.get(site + 7).opcode() == Opcode.I2L
            && isLongConst(body.get(site + 8), 8L)
            && body.get(site + 9).opcode() == Opcode.LMUL);
    check("charge debits last " + shape, isCharge(body.get(site + 10))
        && body.get(site + 11).opcode() == Opcode.POP);
    check("single charge call " + shape, allInstructions(bytes).stream().filter(
        HeapClosureEmitCheck::isCharge).count() == 1);
  }

  private static void chargeAbsenceLeg() throws Exception {
    // No non-allocate allocation path exists in this check, so absence is
    // pinned on the already-observed closureSize# emission: its full class
    // bytes, including the <init> link-time cons/statics wiring, must carry
    // no constructor charge.
    Generated generated = emit(true);
    check("no charge outside allocate",
        allInstructions(generated.bytes()).stream().noneMatch(HeapClosureEmitCheck::isCharge));
    List<Instruction> init = methodInstructions(generated.bytes(), "<init>");
    check("link-time init observed uncharged",
        !init.isEmpty() && init.stream().noneMatch(HeapClosureEmitCheck::isCharge));
  }

  private static void registeredMode() {
    check("registered supported", Primops.supported(OP));
    Primops.Spec spec = Primops.spec(OP);
    check("registered shape", spec.arity() == 1 && spec.results() == 1
        && spec.argReps().equals(List.of(Rep.LIFTED))
        && spec.resultReps().equals(List.of(Rep.INT))
        && spec.emitter() == FAMILY.emitters().get(OP)
        && !Primops.isControlEffect(OP));
    System.out.println("heapclosure-registered " + checks);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length > 1 || (args.length == 1 && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: HeapClosureEmitCheck [registered]");
    }
    guards();
    handlerGuards();
    execution(true);
    execution(false);
    faultLeg();
    chargeLeg("W1R1", "ghcjvm/rts/Con$W1R1", "(Lghcjvm/rts/Info;JLjava/lang/Object;)V",
        List.of(Rep.INT, Rep.LIFTED));
    chargeLeg("N", "ghcjvm/rts/Con$ConN", "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V",
        List.of(Rep.INT, Rep.INT, Rep.LIFTED));
    chargeAbsenceLeg();
    if (args.length == 1) {
      registeredMode();
      return;
    }
    System.out.println("heapclosure-emit-checks " + checks);
  }
}
