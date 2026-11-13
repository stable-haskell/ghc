// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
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
import ghcjvm.rts.HeapAddrOps;
import ghcjvm.rts.Info;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code heapaddr} family check: frozen {@code anyToAddr#} /
 * {@code addrToAny#} handler shapes, the guard battery, emitted-classfile
 * call-shape pins, and live tail/non-tail/fault execution through the
 * dispatcher.
 *
 * <p>Modes: default (no arguments) pins the production {@link
 * HeapAddrFamily} handlers through test-local shapes plus real emission
 * and execution (green before coordinator registration); {@code registered}
 * proves live {@code Primops.spec} shapes and emitter identity (red until
 * the coordinator-owned registration lands — the failing-first leg).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test> ghcjvm.compiler.HeapAddrFamilyCheck
 * [registered]}.
 */
public final class HeapAddrFamilyCheck {
  private HeapAddrFamilyCheck() {}

  private static final HeapAddrFamily FAMILY = new HeapAddrFamily();
  private static final Handler ANY_HANDLER = FAMILY.handlers().get("anyToAddr#");
  private static final Handler TO_ANY_HANDLER = FAMILY.handlers().get("addrToAny#");
  private static final String ANY_OP = "anyToAddr#";
  private static final String TO_ANY_OP = "addrToAny#";
  private static final Ident VALUE = ident("value");
  private static final Ident STATE = ident("state");
  private static final Ident EXTRA = ident("extra");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("HeapAddrFamilyCheck: " + name);
    }
    checks++;
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE anyOperation(List<Arg> args) {
    return new OpE(new Op("primop", ANY_OP, null, null, null, null, null),
        args, List.of(Rep.VOID, Rep.ADDR), null);
  }

  private static OpE anyOperation() {
    return anyOperation(List.of(new VarArg(VALUE), new VarArg(STATE)));
  }

  private static OpE toAnyOperation(List<Arg> args) {
    return new OpE(new Op("primop", TO_ANY_OP, null, null, null, null, null),
        args, List.of(Rep.BOXED), null);
  }

  private static OpE toAnyOperation() {
    return toAnyOperation(List.of(new VarArg(VALUE)));
  }

  private static final Info BOX_INFO =
      Info.constructor("HeapAddrFamilyCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static void guards() {
    check("family id", FAMILY.id().equals("heapaddr"));
    check("handler keys", FAMILY.handlers().keySet().equals(Set.of(ANY_OP, TO_ANY_OP)));
    check("emitter keys", FAMILY.emitters().keySet().equals(Set.of(ANY_OP, TO_ANY_OP)));
    check("codegen owned", FAMILY.codegenOwned().equals(Set.of(ANY_OP, TO_ANY_OP)));
    check("no control effects", FAMILY.controlEffects().isEmpty());
    check("any handler present", ANY_HANDLER != null);
    check("toAny handler present", TO_ANY_HANDLER != null);
    // Test-local shapes (coordinator wires the identical production Specs):
    // anyToAddr# (LIFTED,VOID)->(VOID,ADDR); addrToAny# (ADDR)->boxed-levpoly.
    Primops.Spec anySpec = new Primops.Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.ADDR),
        FAMILY.emitters().get(ANY_OP));
    check("any spec shape", anySpec.arity() == 2 && anySpec.results() == 2
        && anySpec.argSlots() == 1 && anySpec.resultSlots() == 1
        && anySpec.argIsRef(0) && !anySpec.argIsRef(1)
        && !anySpec.resultIsRef(0) && anySpec.resultIsRef(1));
    Primops.Spec toAnySpec = new Primops.Spec(1, 1,
        List.of(Rep.ADDR), List.of(Rep.BOXED), FAMILY.emitters().get(TO_ANY_OP));
    check("toAny spec shape", toAnySpec.arity() == 1 && toAnySpec.results() == 1
        && toAnySpec.argSlots() == 1 && toAnySpec.resultSlots() == 1
        && toAnySpec.argIsRef(0) && toAnySpec.resultIsRef(0));
    for (String op : List.of(ANY_OP, TO_ANY_OP)) {
      try {
        FAMILY.emitters().get(op).emit(null, new int[] {4}, new int[] {5});
        throw new AssertionError("plain heapaddr emitter accepted: " + op);
      } catch (IllegalStateException expected) {
        check("plain emitter refuses " + op,
            expected.getMessage().contains("must be emitted by Codegen"));
      }
    }
    try {
      FAMILY.handlers().put(ANY_OP, ANY_HANDLER);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    try {
      FAMILY.emitters().put(ANY_OP, FAMILY.emitters().get(ANY_OP));
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("heapaddr-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean valueRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(VALUE.key(), new Codegen.Local(4, valueRef));
    m.next = 5;
    return m;
  }

  private static void handlerGuards() throws Exception {
    Codegen cg = codegen("Guard");
    CodegenCtx ctx = context(cg);
    Codegen.Method m = method(cg, null, true);
    // anyToAddr#: exactly the value plus the zero-width State# token.
    for (List<Arg> bad : List.of(List.<Arg>of(),
        List.<Arg>of(new VarArg(VALUE)),
        List.<Arg>of(new VarArg(VALUE), new VarArg(STATE), new VarArg(EXTRA)))) {
      try {
        ANY_HANDLER.lower(anyOperation(bad), new Codegen.Tail(), m, ctx);
        throw new AssertionError("any arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("any arity refusal " + bad.size(),
            expected.getMessage().contains("two arguments"));
      }
    }
    try {
      ANY_HANDLER.lower(anyOperation(), new Codegen.Tail(), method(cg, null, false), ctx);
      throw new AssertionError("word-lane any value admitted");
    } catch (Codegen.Failure expected) {
      check("any reference-lane refusal",
          expected.getMessage().contains("reference local"));
    }
    // addrToAny#: exactly the address.
    for (List<Arg> bad : List.of(List.<Arg>of(),
        List.<Arg>of(new VarArg(VALUE), new VarArg(EXTRA)))) {
      try {
        TO_ANY_HANDLER.lower(toAnyOperation(bad), new Codegen.Tail(), m, ctx);
        throw new AssertionError("toAny arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("toAny arity refusal " + bad.size(),
            expected.getMessage().contains("one argument"));
      }
    }
    try {
      TO_ANY_HANDLER.lower(toAnyOperation(), new Codegen.Tail(), method(cg, null, false), ctx);
      throw new AssertionError("word-lane toAny address admitted");
    } catch (Codegen.Failure expected) {
      check("toAny reference-lane refusal",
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
   * Non-tail join: mark {@code f.w[0]} so the test proves the join ran,
   * leaving the delivered reference in {@code f.r[0]} untouched.
   */
  private static void joinBody(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.iconst_0();
    cb.lconst_1();
    cb.lastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Generated(Code code) {}

  private static Generated emit(String op, boolean tail) throws Exception {
    String module = (op.equals(ANY_OP) ? "HeapAddrAny" : "HeapAddrToAny")
        + (tail ? "Tail" : "NonTail");
    Handler handler = op.equals(ANY_OP) ? ANY_HANDLER : TO_ANY_HANDLER;
    OpE operation = op.equals(ANY_OP) ? anyOperation() : toAnyOperation();
    Rep delivered = op.equals(ANY_OP) ? Rep.ADDR : Rep.BOXED;
    String helper = op.equals(ANY_OP) ? "anyToAddr" : "addrToAny";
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
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-roundtrip continuation");
      outer.wordArgs = 0;
      outer.refArgs = 1;
      outer.body = HeapAddrFamilyCheck::joinBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(), List.of(delivered));
    }
    entry.body = cb -> {
      loadRef(cb, 0, 4);
      try {
        handler.lower(operation, continuation, method(cg, cb, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of()
        .build(ClassDesc.ofInternalName(Codegen.classNameOf("heapaddr-test", module)), clb -> {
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
    check("generated classfile verifies " + module, errors.isEmpty());
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(mm -> mm.code().stream()).flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance).filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/HeapAddrOps"))
        .toList();
    check("one exact helper invocation " + module, calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals(helper)
        && calls.getFirst().method().type().stringValue()
            .equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"));
    return new Generated((Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]));
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(HeapAddrFamilyCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void executionAny(boolean tail) throws Exception {
    Generated generated = emit(ANY_OP, tail);
    Con original = box("roundtrip");
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = original;
    f.next = generated.code().info(0);
    check("generated any returns DONE " + tail, Dispatcher.run(f) == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("generated any delivers managed " + tail,
        f.r[0] instanceof Addr addr && addr.profile() == Addr.Profile.MANAGED
            && addr.token == 0L && HeapAddrOps.toValue(addr) == original);
    if (!tail) {
      check("generated any join ran", f.w[0] == 1L);
    }
  }

  private static void executionToAny(boolean tail) throws Exception {
    Generated generated = emit(TO_ANY_OP, tail);
    Con original = box("inverse");
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = HeapAddrOps.fromValue(original);
    f.next = generated.code().info(0);
    check("generated toAny returns DONE " + tail, Dispatcher.run(f) == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("generated toAny delivers original " + tail, f.r[0] == original);
    if (!tail) {
      check("generated toAny join ran", f.w[0] == 1L);
    }
  }

  private static void faultLegs() throws Exception {
    Generated anyGen = emit(ANY_OP, true);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = 5L;
    f.next = anyGen.code().info(0);
    check("numeric any faults", Dispatcher.run(f) == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("anyToAddr#")
        && f.faultMessage().contains("REFUSED"));
    Generated toAnyGen = emit(TO_ANY_OP, true);
    Fiber g = new Fiber(1000, 1000, true);
    g.pushInfo(Stop.frame(0, 1));
    g.r[0] = Addr.pure(0L);
    g.next = toAnyGen.code().info(0);
    check("pure toAny faults", Dispatcher.run(g) == Abi.FAULT
        && g.faultMessage() != null && g.faultMessage().contains("addrToAny#")
        && g.faultMessage().contains("REFUSED"));
    Fiber h = new Fiber(1000, 1000, true);
    h.pushInfo(Stop.frame(0, 1));
    h.r[0] = "not-an-addr";
    h.next = toAnyGen.code().info(0);
    check("non-carrier toAny faults", Dispatcher.run(h) == Abi.FAULT
        && h.faultMessage() != null && h.faultMessage().contains("addrToAny#")
        && h.faultMessage().contains("REFUSED"));
  }

  private static void registeredMode() {
    check("any registered supported", Primops.supported(ANY_OP));
    Primops.Spec anySpec = Primops.spec(ANY_OP);
    check("any registered shape", anySpec.arity() == 2 && anySpec.results() == 2
        && anySpec.argReps().equals(List.of(Rep.LIFTED, Rep.VOID))
        && anySpec.resultReps().equals(List.of(Rep.VOID, Rep.ADDR))
        && anySpec.emitter() == FAMILY.emitters().get(ANY_OP)
        && !Primops.isControlEffect(ANY_OP));
    // Bare `a` is lifted-kind (genprimopcode alphaTyVarSpec), and the
    // contract pins anyToAddr# input lifted-only: no argRepPoly arm (the
    // old A1 bare-var rule is explicitly not copied into new rows).
    check("any value lifted-only", !Primops.argRepPoly(ANY_OP, 0));
    check("toAny registered supported", Primops.supported(TO_ANY_OP));
    Primops.Spec toAnySpec = Primops.spec(TO_ANY_OP);
    check("toAny registered shape", toAnySpec.arity() == 1 && toAnySpec.results() == 1
        && toAnySpec.argReps().equals(List.of(Rep.ADDR))
        && toAnySpec.resultReps().equals(List.of(Rep.BOXED))
        && toAnySpec.emitter() == FAMILY.emitters().get(TO_ANY_OP)
        && !Primops.isControlEffect(TO_ANY_OP));
    check("toAny result levpoly", Primops.resultRepPoly(TO_ANY_OP, 0));
    System.out.println("heapaddr-registered " + checks);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length > 1 || (args.length == 1 && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: HeapAddrFamilyCheck [registered]");
    }
    guards();
    handlerGuards();
    executionAny(true);
    executionAny(false);
    executionToAny(true);
    executionToAny(false);
    faultLegs();
    if (args.length == 1) {
      registeredMode();
      return;
    }
    System.out.println("heapaddr-emit-checks " + checks);
  }
}
