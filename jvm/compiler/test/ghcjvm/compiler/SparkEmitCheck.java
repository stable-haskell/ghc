// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.SparkPool;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.classfile.instruction.StoreInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Focused spark-primop slice check (compiler-side prep; runtime seam staged).
 *
 * <p>Modes: {@code family} (default) drives the production {@link
 * SparkFamily} emitters directly (frozen shapes, not live wiring): exact
 * emitter keys and empty claims, probe verification, exact helper-call
 * descriptors, the scheduler-pool/capability field chain, the {@code
 * getSpark#} once/branch/False shape, and stub execution on
 * scheduler-attached fibers (laziness, identity, flag/payload, cap-lane
 * routing). {@code registered} proves live {@code Primops.spec} shapes,
 * control-effect flags, and handler absence (codegen-owned none);
 * pre-wiring it fails on the first spec with {@code unsupported primop},
 * which is the failing-first red for the integrator.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.compiler.SparkEmitCheck [family|registered]}.
 */
public final class SparkEmitCheck {
  private static int checks;

  private SparkEmitCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_OBJECT_ARR = CD_OBJECT.arrayType();
  private static final ClassDesc CD_POOL = ClassDesc.of("ghcjvm.rts.SparkPool");
  private static final ClassDesc CD_SPARK = ClassDesc.of("ghcjvm.rts.SparkPool$Spark");
  private static final ClassDesc CD_SPARK_OPS = ClassDesc.of("ghcjvm.rts.SparkPrimopOps");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_CON_C0 = ClassDesc.of("ghcjvm.rts.Con$C0");
  private static final ClassDesc CD_LONG = ClassDesc.of("java.lang.Long");
  private static final MethodTypeDesc MT_LONG_VALUE_OF =
      MethodTypeDesc.of(CD_LONG, ConstantDescs.CD_long);

  private static byte[] stubs(SparkFamily family) {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.SparkEmitterProbe");
    return ClassFile.of().build(owner, clb -> {
      clb.withMethodBody("parProbe",
          MethodTypeDesc.of(ConstantDescs.CD_long, CD_OBJECT, CD_FIBER, CD_OBJECT),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            family.emitters().get("par#").emit(cb, new int[] {2}, new int[] {3});
            cb.lload(3);
            cb.lreturn();
          });
      clb.withMethodBody("sparkProbe",
          MethodTypeDesc.of(CD_OBJECT, CD_OBJECT, CD_FIBER, CD_OBJECT),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            family.emitters().get("spark#").emit(cb, new int[] {2}, new int[] {3});
            cb.aload(3);
            cb.areturn();
          });
      clb.withMethodBody("numSparksProbe",
          MethodTypeDesc.of(ConstantDescs.CD_long, CD_OBJECT, CD_FIBER),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            family.emitters().get("numSparks#").emit(cb, new int[0], new int[] {2});
            cb.lload(2);
            cb.lreturn();
          });
      // Long flag at slot 2 (occupies 2-3), payload reference at slot 4.
      clb.withMethodBody("getSparkProbe",
          MethodTypeDesc.of(CD_OBJECT_ARR, CD_OBJECT, CD_FIBER),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            family.emitters().get("getSpark#").emit(cb, new int[0], new int[] {2, 4});
            cb.ldc(2);
            cb.anewarray(CD_OBJECT);
            cb.dup();
            cb.iconst_0();
            cb.lload(2);
            cb.invokestatic(CD_LONG, "valueOf", MT_LONG_VALUE_OF);
            cb.aastore();
            cb.dup();
            cb.iconst_1();
            cb.aload(4);
            cb.aastore();
            cb.areturn();
          });
    });
  }

  private static List<Instruction> instructions(byte[] bytes, String name) {
    return ClassFile.of().parse(bytes).methods().stream()
        .filter(m -> m.methodName().stringValue().equals(name))
        .flatMap(m -> m.code().stream()).flatMap(body -> body.elementStream())
        .filter(Instruction.class::isInstance).map(Instruction.class::cast).toList();
  }

  /** The ForkEmitCheck shape, generalized with the result slot. */
  private static void checkCall(List<Instruction> code, String name, String method,
      MethodTypeDesc type, List<Integer> slots, int storeSlot) {
    List<InvokeInstruction> calls = code.stream().filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
    check(name + " one helper call", calls.size() == 1);
    if (calls.size() != 1) {
      return;
    }
    InvokeInstruction call = calls.getFirst();
    check(name + " exact static descriptor", call.opcode() == Opcode.INVOKESTATIC
        && call.method().owner().asSymbol().equals(CD_SPARK_OPS)
        && call.method().name().stringValue().equals(method)
        && call.typeSymbol().equals(type));
    int callIndex = code.indexOf(call);
    List<Integer> loaded = code.subList(0, callIndex).stream()
        .filter(LoadInstruction.class::isInstance).map(LoadInstruction.class::cast)
        .map(LoadInstruction::slot).toList();
    check(name + " exact load order", loaded.equals(slots));
    check(name + " result stored after call", callIndex + 1 < code.size()
        && code.get(callIndex + 1) instanceof StoreInstruction store
        && store.slot() == storeSlot);
  }

  /** The calling fiber's shared pool and capability, read exactly once each. */
  private static void checkFieldChain(List<Instruction> code, String name) {
    List<FieldInstruction> gets = code.stream().filter(FieldInstruction.class::isInstance)
        .map(FieldInstruction.class::cast)
        .filter(f -> f.opcode() == Opcode.GETFIELD).toList();
    check(name + " scheduler read once", gets.stream()
        .filter(f -> f.field().name().stringValue().equals("scheduler")).count() == 1);
    check(name + " shared pool read once", gets.stream()
        .filter(f -> f.field().name().stringValue().equals("sparks")).count() == 1);
    check(name + " capability read once", gets.stream()
        .filter(f -> f.field().name().stringValue().equals("capId")).count() == 1);
  }

  private static void checkGetSpark(List<Instruction> code) {
    List<InvokeInstruction> calls = code.stream().filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
    List<InvokeInstruction> seam = calls.stream()
        .filter(c -> c.opcode() == Opcode.INVOKESTATIC
            && c.method().owner().asSymbol().equals(CD_SPARK_OPS))
        .toList();
    check("getSpark one seam call", seam.size() == 1);
    if (seam.size() != 1) {
      return;
    }
    InvokeInstruction call = seam.getFirst();
    check("getSpark exact static descriptor",
        call.method().name().stringValue().equals("getSpark")
            && call.typeSymbol().equals(
                MethodTypeDesc.of(CD_SPARK, CD_POOL, ConstantDescs.CD_int)));
    int callIndex = code.indexOf(call);
    List<Integer> loaded = code.subList(0, callIndex).stream()
        .filter(LoadInstruction.class::isInstance).map(LoadInstruction.class::cast)
        .map(LoadInstruction::slot).toList();
    check("getSpark exact load order", loaded.equals(List.of(1, 1)));
    List<InvokeInstruction> falseInfo = calls.stream()
        .filter(c -> c.opcode() == Opcode.INVOKESTATIC
            && c.method().owner().asSymbol().equals(CD_INFO)
            && c.method().name().stringValue().equals("constructor"))
        .toList();
    check("getSpark one False info call", falseInfo.size() == 1
        && falseInfo.getFirst().typeSymbol().equals(MethodTypeDesc.of(CD_INFO,
            ConstantDescs.CD_String, ConstantDescs.CD_int,
            ConstantDescs.CD_byte.arrayType())));
    List<InvokeInstruction> ctors = calls.stream()
        .filter(c -> c.opcode() == Opcode.INVOKESPECIAL).toList();
    check("getSpark one False allocation", ctors.size() == 1
        && ctors.getFirst().method().owner().asSymbol().equals(CD_CON_C0)
        && ctors.getFirst().method().name().stringValue().equals("<init>"));
    long thunkGets = code.stream().filter(FieldInstruction.class::isInstance)
        .map(FieldInstruction.class::cast)
        .filter(f -> f.opcode() == Opcode.GETFIELD
            && f.field().owner().asSymbol().equals(CD_SPARK)
            && f.field().name().stringValue().equals("thunk"))
        .count();
    check("getSpark returns .thunk", thunkGets == 1);
    check("getSpark null branch",
        code.stream().filter(i -> i.opcode() == Opcode.IFNONNULL).count() == 1);
    check("getSpark empty flag arm",
        code.stream().filter(i -> i.opcode() == Opcode.LCONST_0).count() == 1);
    check("getSpark live flag arm",
        code.stream().filter(i -> i.opcode() == Opcode.LCONST_1).count() == 1);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(SparkEmitCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /** Never-entered body for sparked thunks (mirrors the SparkPrimopCheck stub). */
  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during spark-emit check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Thunk liveThunk(String name) {
    return new Thunk(Info.thunk(new FailCode(), 0, name));
  }

  private static Fiber attachedFiber(Scheduler scheduler, int cap) {
    Fiber fiber = new Fiber(1000, 1000, true);
    fiber.capId = cap;
    fiber.scheduler = scheduler;
    fiber.asyncHarness = scheduler.caps.get(cap).async;
    return fiber;
  }

  private static void exec(Class<?> probe) throws Exception {
    Method par = probe.getMethod("parProbe", Object.class, Fiber.class, Object.class);
    Method spark = probe.getMethod("sparkProbe", Object.class, Fiber.class, Object.class);
    Method numSparks = probe.getMethod("numSparksProbe", Object.class, Fiber.class);
    Method getSpark = probe.getMethod("getSparkProbe", Object.class, Fiber.class);
    Object dummy = new Object();

    Scheduler one = new Scheduler(1);
    try {
      Fiber fiber = attachedFiber(one, 0);
      Thunk live = liveThunk("emit-par");
      check("exec par returns one", (long) (Long) par.invoke(null, dummy, fiber, live) == 1L);
      check("exec par pushes shared pool", one.sparks.pending(0) == 1);
      check("exec par does not force", live.stateAcquire() == Thunk.UNEVALUATED);
      Con valued = new Con.C0(Info.constructor("VALUED", 1, new byte[0]));
      check("exec par dud returns one", (long) (Long) par.invoke(null, dummy, fiber, valued) == 1L);
      check("exec par dud pushes nothing", one.sparks.pending(0) == 1);
      check("exec spark returns argument", spark.invoke(null, dummy, fiber, live) == live);
      check("exec spark pushes shared pool", one.sparks.pending(0) == 2);
      check("exec spark dud returns argument",
          spark.invoke(null, dummy, fiber, valued) == valued);
      check("exec spark dud pushes nothing", one.sparks.pending(0) == 2);
      check("exec numSparks counts local pool",
          (long) (Long) numSparks.invoke(null, dummy, fiber) == 2L);
      Object[] found = (Object[]) getSpark.invoke(null, dummy, fiber);
      check("exec getSpark live flag", (long) (Long) found[0] == 1L);
      check("exec getSpark returns .thunk, never the Spark",
          found[1] == live && !(found[1] instanceof SparkPool.Spark));
      Object[] drained = (Object[]) getSpark.invoke(null, dummy, fiber);
      check("exec getSpark second live flag", (long) (Long) drained[0] == 1L);
      check("exec numSparks drained", (long) (Long) numSparks.invoke(null, dummy, fiber) == 0L);
    } finally {
      one.shutdown();
    }

    Scheduler empty = new Scheduler(1);
    try {
      Fiber fiber = attachedFiber(empty, 0);
      Object[] none = (Object[]) getSpark.invoke(null, dummy, fiber);
      check("exec getSpark empty flag", (long) (Long) none[0] == 0L);
      check("exec getSpark empty payload is False",
          none[1] instanceof Con con && con.tag() == 1);
      check("exec getSpark empty payload is not the Spark",
          !(none[1] instanceof SparkPool.Spark));
    } finally {
      empty.shutdown();
    }

    Scheduler two = new Scheduler(2);
    try {
      Fiber fiber = attachedFiber(two, 1);
      Thunk live = liveThunk("emit-cap");
      par.invoke(null, dummy, fiber, live);
      check("exec pool lane follows capId",
          two.sparks.pending(1) == 1 && two.sparks.pending(0) == 0);
    } finally {
      two.shutdown();
    }
  }

  private static void familyMode() throws Exception {
    SparkFamily family = new SparkFamily();
    check("family identity", family.id().equals("spark"));
    check("exact ordinary emitters", family.emitters().keySet()
        .equals(Set.of("par#", "spark#", "getSpark#", "numSparks#")));
    check("no handlers", family.handlers().isEmpty());
    check("no codegen-owned names", family.codegenOwned().isEmpty());
    check("no control effects", family.controlEffects().isEmpty());
    byte[] bytes = stubs(family);
    check("classfile verifies", ClassFile.of().verify(bytes).isEmpty());
    List<Instruction> parCode = instructions(bytes, "parProbe");
    checkCall(parCode, "par", "par",
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_POOL, ConstantDescs.CD_int, CD_OBJECT),
        List.of(1, 1, 2), 3);
    checkFieldChain(parCode, "par");
    List<Instruction> sparkCode = instructions(bytes, "sparkProbe");
    checkCall(sparkCode, "spark", "spark",
        MethodTypeDesc.of(CD_OBJECT, CD_POOL, ConstantDescs.CD_int, CD_OBJECT),
        List.of(1, 1, 2), 3);
    checkFieldChain(sparkCode, "spark");
    List<Instruction> numCode = instructions(bytes, "numSparksProbe");
    checkCall(numCode, "numSparks", "numSparks",
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_POOL, ConstantDescs.CD_int),
        List.of(1, 1), 2);
    checkFieldChain(numCode, "numSparks");
    List<Instruction> getCode = instructions(bytes, "getSparkProbe");
    checkFieldChain(getCode, "getSpark");
    checkGetSpark(getCode);
    exec(new ProbeLoader().define(bytes));
    System.out.println("spark-emit-check PASS " + checks);
  }

  private static void specShape(String name, int arity, int results,
      List<Rep> args, List<Rep> outs) {
    Primops.Spec spec = Primops.spec(name);
    check("registered-" + name + "-shape", spec.arity() == arity && spec.results() == results
        && spec.argReps().equals(args) && spec.resultReps().equals(outs));
  }

  private static void registeredMode() throws Exception {
    // Pre-wiring the first spec throws IllegalArgumentException("unsupported
    // primop ..."), which is the failing-first red.
    check("registered-supported", Primops.supported("par#") && Primops.supported("spark#")
        && Primops.supported("getSpark#") && Primops.supported("numSparks#"));
    specShape("par#", 1, 1, List.of(Rep.LIFTED), List.of(Rep.INT));
    specShape("spark#", 2, 2, List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED));
    specShape("getSpark#", 1, 3, List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT, Rep.LIFTED));
    specShape("numSparks#", 1, 2, List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT));
    check("registered-no-control", !Primops.isControlEffect("par#")
        && !Primops.isControlEffect("spark#") && !Primops.isControlEffect("getSpark#")
        && !Primops.isControlEffect("numSparks#"));
    Field handlersField = Codegen.class.getDeclaredField("HANDLERS");
    handlersField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Handler> handlers = (Map<String, Handler>) handlersField.get(null);
    check("registered-no-handlers", !handlers.containsKey("par#")
        && !handlers.containsKey("spark#") && !handlers.containsKey("getSpark#")
        && !handlers.containsKey("numSparks#"));
    System.out.println("spark-emit-registered PASS " + checks);
  }

  public static void main(String[] args) throws Exception {
    String mode = args.length == 0 ? "family" : args[0];
    if (mode.equals("family")) {
      familyMode();
    } else if (mode.equals("registered")) {
      registeredMode();
    } else {
      throw new IllegalArgumentException("mode: family|registered");
    }
  }
}
