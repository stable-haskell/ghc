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
import ghcjvm.rts.Code;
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
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code allocationcounter} family check: frozen handler shapes for
 * {@code setThreadAllocationCounter#} and {@code
 * setOtherThreadAllocationCounter#}, the guard battery, emitted-classfile
 * call-shape pins, and live tail/non-tail/fault execution through the
 * dispatcher.
 *
 * <p>Modes: default (no arguments) pins the production {@link
 * AllocationCounterFamily} handlers through test-local shapes plus real
 * emission and execution (green before coordinator registration); {@code
 * registered} proves live {@code Primops.spec} shapes and emitter identity
 * (red until the coordinator-owned registration lands — the failing-first
 * leg).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test> ghcjvm.compiler.AllocationCounterFamilyCheck
 * [registered]}.
 */
public final class AllocationCounterFamilyCheck {
  private AllocationCounterFamilyCheck() {}

  private static final AllocationCounterFamily FAMILY = new AllocationCounterFamily();
  private static final String SELF = AllocationCounterFamily.SET_CURRENT;
  private static final String OTHER = AllocationCounterFamily.SET_OTHER;
  private static final Handler SELF_HANDLER = FAMILY.handlers().get(SELF);
  private static final Handler OTHER_HANDLER = FAMILY.handlers().get(OTHER);
  private static final Ident VALUE = ident("value");
  private static final Ident HOLDER = ident("holder");
  private static final Ident EXTRA = ident("extra");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("AllocationCounterFamilyCheck: " + name);
    }
    checks++;
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE selfOp(List<Arg> args) {
    return new OpE(new Op("primop", SELF, null, null, null, null, null), args,
        List.of(Rep.VOID), null);
  }

  private static OpE otherOp(List<Arg> args) {
    return new OpE(new Op("primop", OTHER, null, null, null, null, null), args,
        List.of(Rep.VOID), null);
  }

  private static void guards() {
    check("family id", FAMILY.id().equals("allocationcounter"));
    check("handler keys", FAMILY.handlers().keySet().equals(Set.of(SELF, OTHER)));
    check("emitter keys", FAMILY.emitters().keySet().equals(Set.of(SELF, OTHER)));
    check("codegen owned", FAMILY.codegenOwned().equals(Set.of(SELF, OTHER)));
    check("no control effects", FAMILY.controlEffects().isEmpty());
    check("self handler present", SELF_HANDLER != null);
    check("other handler present", OTHER_HANDLER != null);
    Primops.Spec selfSpec = new Primops.Spec(2, 1,
        List.of(Rep.INT64, Rep.VOID), List.of(Rep.VOID), FAMILY.emitters().get(SELF));
    check("self spec shape", selfSpec.arity() == 2 && selfSpec.results() == 1
        && selfSpec.argSlots() == 1 && selfSpec.resultSlots() == 0
        && !selfSpec.argIsRef(0) && selfSpec.argReps().equals(List.of(Rep.INT64, Rep.VOID))
        && selfSpec.resultReps().equals(List.of(Rep.VOID)));
    Primops.Spec otherSpec = new Primops.Spec(3, 1,
        List.of(Rep.INT64, Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID),
        FAMILY.emitters().get(OTHER));
    check("other spec shape", otherSpec.arity() == 3 && otherSpec.results() == 1
        && otherSpec.argSlots() == 2 && otherSpec.resultSlots() == 0
        && !otherSpec.argIsRef(0) && otherSpec.argIsRef(1)
        && otherSpec.argReps().equals(List.of(Rep.INT64, Rep.UNLIFTED, Rep.VOID))
        && otherSpec.resultReps().equals(List.of(Rep.VOID)));
    for (String op : List.of(SELF, OTHER)) {
      try {
        FAMILY.emitters().get(op).emit(null, new int[] {4}, new int[0]);
        throw new AssertionError("plain " + op + " emitter accepted");
      } catch (IllegalStateException expected) {
        check("plain emitter refuses " + op,
            expected.getMessage().contains("must be emitted by Codegen"));
      }
    }
    try {
      FAMILY.handlers().put(SELF, SELF_HANDLER);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
    try {
      FAMILY.emitters().put(SELF, FAMILY.emitters().get(SELF));
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("allocationcounter-test", name, List.of(), List.of(), Map.of(), Map.of(),
        Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(
      Codegen cg, CodeBuilder cb, boolean valueWord, boolean withHolder, boolean holderRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(VALUE.key(), new Codegen.Local(4, !valueWord));
    m.next = 6;
    if (withHolder) {
      m.locals.put(HOLDER.key(), new Codegen.Local(6, holderRef));
      m.next = 7;
    }
    return m;
  }

  private static void handlerGuards() throws Exception {
    Codegen cg = codegen("Guard");
    CodegenCtx ctx = context(cg);
    for (List<Arg> bad : List.of(List.<Arg>of(),
        List.<Arg>of(new VarArg(VALUE), new VarArg(EXTRA)))) {
      try {
        SELF_HANDLER.lower(selfOp(bad), new Codegen.Tail(), method(cg, null, true, false, true),
            ctx);
        throw new AssertionError("self arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("self arity refusal " + bad.size(),
            expected.getMessage().contains("one argument"));
      }
    }
    for (List<Arg> bad : List.of(List.<Arg>of(), List.<Arg>of(new VarArg(VALUE)),
        List.<Arg>of(new VarArg(VALUE), new VarArg(HOLDER), new VarArg(EXTRA)))) {
      try {
        OTHER_HANDLER.lower(otherOp(bad), new Codegen.Tail(), method(cg, null, true, true, true),
            ctx);
        throw new AssertionError("other arity admitted: " + bad.size());
      } catch (Codegen.Failure expected) {
        check("other arity refusal " + bad.size(),
            expected.getMessage().contains("two arguments"));
      }
    }
    try {
      SELF_HANDLER.lower(selfOp(List.of(new VarArg(VALUE))), new Codegen.Tail(),
          method(cg, null, false, false, true), ctx);
      throw new AssertionError("self ref-lane value admitted");
    } catch (Codegen.Failure expected) {
      check("self word-lane refusal", expected.getMessage().contains("word local"));
    }
    try {
      OTHER_HANDLER.lower(otherOp(List.of(new VarArg(VALUE), new VarArg(HOLDER))),
          new Codegen.Tail(), method(cg, null, true, true, false), ctx);
      throw new AssertionError("other word-lane holder admitted");
    } catch (Codegen.Failure expected) {
      check("other reference-lane refusal",
          expected.getMessage().contains("reference local"));
    }
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method newBlock = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    newBlock.setAccessible(true);
    return (Codegen.BlockSpec) newBlock.invoke(cg, kind, name);
  }

  private static void loadWord(CodeBuilder cb, int register, int local) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.ldc(register);
    cb.laload();
    cb.lstore(local);
  }

  private static void loadRef(CodeBuilder cb, int register, int local) {
    cb.aload(1);
    cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(register);
    cb.aaload();
    cb.astore(local);
  }

  /** VOID non-tail join: nothing to deliver, just return. */
  private static void joinBody(CodeBuilder cb) {
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Generated(Code code) {}

  private static Generated emit(String op, boolean tail) throws Exception {
    boolean self = op.equals(SELF);
    String module = (self ? "AllocSelf" : "AllocOther") + (tail ? "Tail" : "NonTail");
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 1;
    entry.refArgs = self ? 0 : 1;
    entry.formalArity = self ? 1 : 2;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-set continuation");
      outer.wordArgs = 0;
      outer.refArgs = 0;
      outer.body = AllocationCounterFamilyCheck::joinBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(), List.of());
    }
    Handler handler = self ? SELF_HANDLER : OTHER_HANDLER;
    List<Arg> args = self
        ? List.of(new VarArg(VALUE))
        : List.of(new VarArg(VALUE), new VarArg(HOLDER));
    entry.body = cb -> {
      loadWord(cb, 0, 4);
      if (!self) {
        loadRef(cb, 0, 6);
      }
      try {
        handler.lower(self ? selfOp(args) : otherOp(args), continuation,
            method(cg, cb, true, !self, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("allocationcounter-test", module)), clb -> {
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
    check("generated classfile verifies " + op + " " + tail, errors.isEmpty());
    String helper = self ? "setCurrent" : "setOther";
    String descriptor = self
        ? "(Lghcjvm/rts/Fiber;J)I"
        : "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)I";
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(mm -> mm.code().stream()).flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance).filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName()
            .equals("ghcjvm/rts/AllocationCounterOps"))
        .toList();
    check("one exact helper invocation " + op + " " + tail, calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals(helper)
        && calls.getFirst().method().type().stringValue().equals(descriptor));
    return new Generated((Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]));
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(AllocationCounterFamilyCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static void executionSelf(boolean tail) throws Exception {
    Generated generated = emit(SELF, tail);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 0));
    f.w[0] = 1234L;
    f.next = generated.code().info(0);
    check("self set returns DONE " + tail, Dispatcher.run(f) == Abi.DONE
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("self set installs " + tail, f.allocCounter.get() == 1234L);
  }

  private static void executionOther(boolean tail) throws Exception {
    Generated generated = emit(OTHER, tail);
    // Cross-package holder minting: newRoot is RTS-internal, so assign the
    // public scheduler/id fields directly (ThreadId.forFiber's documented
    // allocator-owned precondition) instead.
    ghcjvm.rts.Scheduler s = new ghcjvm.rts.Scheduler(1);
    Fiber current = new Fiber(1000, 1000, true);
    current.scheduler = s;
    current.id = 1;
    Fiber peer = new Fiber(1000, 1000, true);
    peer.scheduler = s;
    peer.id = 2;
    Object targetRef = new Object();
    peer.r[0] = targetRef;
    current.pushInfo(Stop.frame(0, 0));
    current.w[0] = 777L;
    current.r[0] = ghcjvm.rts.ThreadId.forFiber(peer);
    current.next = generated.code().info(0);
    check("other set returns DONE " + tail, Dispatcher.run(current) == Abi.DONE
        && current.stackDepthWords() == 0 && current.stackDepthRefs() == 0);
    check("other set installs " + tail, peer.allocCounter.get() == 777L);
    check("other set spares current " + tail, current.allocCounter.get() == 0L);
    check("other set clears holder " + tail, current.r[0] == null);
    check("other set spares target registers " + tail, peer.r[0] == targetRef);
  }

  private static void faultLeg() throws Exception {
    Generated generated = emit(OTHER, true);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 0));
    f.w[0] = 5L;
    f.r[0] = new Object();
    f.next = generated.code().info(0);
    check("foreign carrier faults", Dispatcher.run(f) == Abi.FAULT
        && f.faultMessage() != null
        && f.faultMessage().contains("setOtherThreadAllocationCounter#")
        && f.faultMessage().contains("REFUSED"));
    check("fault touches no counter", f.allocCounter.get() == 0L);
  }

  private static void registeredMode() {
    check("registered self supported", Primops.supported(SELF));
    Primops.Spec self = Primops.spec(SELF);
    check("registered self shape", self.arity() == 2 && self.results() == 1
        && self.argReps().equals(List.of(Rep.INT64, Rep.VOID))
        && self.resultReps().equals(List.of(Rep.VOID))
        && self.emitter() == FAMILY.emitters().get(SELF)
        && !Primops.isControlEffect(SELF));
    check("registered other supported", Primops.supported(OTHER));
    Primops.Spec other = Primops.spec(OTHER);
    check("registered other shape", other.arity() == 3 && other.results() == 1
        && other.argReps().equals(List.of(Rep.INT64, Rep.UNLIFTED, Rep.VOID))
        && other.resultReps().equals(List.of(Rep.VOID))
        && other.emitter() == FAMILY.emitters().get(OTHER)
        && !Primops.isControlEffect(OTHER));
    System.out.println("allocationcounter-registered " + checks);
  }

  public static void main(String[] args) throws Throwable {
    checks = 0;
    if (args.length > 1 || (args.length == 1 && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: AllocationCounterFamilyCheck [registered]");
    }
    guards();
    handlerGuards();
    executionSelf(true);
    executionSelf(false);
    executionOther(true);
    executionOther(false);
    faultLeg();
    if (args.length == 1) {
      registeredMode();
      return;
    }
    System.out.println("allocationcounter-emit-checks " + checks);
  }
}
