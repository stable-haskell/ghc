// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.Weak;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Compiler-intrinsics audit check for {@code ghc-internal:GHC.Internal.ForeignPtr}
 * (lane {@code compiler-intrinsics-audit}).
 *
 * <p>Covers the add-finalizer fast path in {@link ForeignPtrIntrinsic}:
 * emission outcomes (every gated worker fires, every malformed shape refuses
 * silently), the emitted bytecode shape (exactly one {@code
 * ForeignPtrOps.addConcFinalizer} call per positive probe), execution of the
 * emitted probes through the real RTS, and the wrapper-status regression:
 * a non-{@code RETURN} dispatcher status from {@code addConcFinalizer}
 * (a {@code mkWeak#} {@code FAULT} after the CAS already committed) must
 * return verbatim, never be converted to {@code RETURN}.
 *
 * <p>Run: {@code java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.compiler.ForeignPtrWrapperStatusCheck}.
 */
public final class ForeignPtrWrapperStatusCheck {
  private ForeignPtrWrapperStatusCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ------------------------------------------------------- canonical fixtures

  private static final String UNIT = "ghc-internal";
  private static final String MODULE = "GHC.Internal.ForeignPtr";
  private static final String TYPES_MODULE = "GHC.Internal.Types";
  private static final String TUPLE_MODULE = "GHC.Internal.Tuple";

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  private static final ClassDesc CD_OBJECT_ARR = ConstantDescs.CD_Object.arrayType();
  private static final int FALLBACK_RET = 12345;

  private static final Class<?> CODEGEN_C;
  private static final Class<?> METHOD_C;
  private static final Class<?> LOCALFUNCTIONS_C;
  private static final Constructor<?> CODEGEN_CTOR;
  private static final Constructor<?> METHOD_CTOR;
  private static final Method BIND_M;
  private static final Method EMIT_M;
  private static final Object LOCALFUNCTIONS_NONE;
  private static final Field CONS_F;
  private static final Field STATICS_F;
  private static final Field CLASSNAME_F;

  static {
    try {
      CODEGEN_C = Class.forName("ghcjvm.compiler.Codegen");
      METHOD_C = Class.forName("ghcjvm.compiler.Codegen$Method");
      LOCALFUNCTIONS_C = Class.forName("ghcjvm.compiler.LocalFunctions");
      CODEGEN_CTOR =
          CODEGEN_C.getDeclaredConstructor(Admission.class, Doc.class, Map.class);
      CODEGEN_CTOR.setAccessible(true);
      METHOD_CTOR =
          METHOD_C.getDeclaredConstructor(
              CODEGEN_C, CodeBuilder.class, Map.class, Map.class, LOCALFUNCTIONS_C);
      METHOD_CTOR.setAccessible(true);
      BIND_M = METHOD_C.getDeclaredMethod("bind", Binder.class);
      BIND_M.setAccessible(true);
      Field noneF = LOCALFUNCTIONS_C.getDeclaredField("NONE");
      noneF.setAccessible(true);
      LOCALFUNCTIONS_NONE = noneF.get(null);
      CONS_F = CODEGEN_C.getDeclaredField("cons");
      CONS_F.setAccessible(true);
      STATICS_F = CODEGEN_C.getDeclaredField("statics");
      STATICS_F.setAccessible(true);
      CLASSNAME_F = CODEGEN_C.getDeclaredField("className");
      CLASSNAME_F.setAccessible(true);
      EMIT_M =
          Class.forName("ghcjvm.compiler.ForeignPtrIntrinsic")
              .getMethod(
                  "emitFastPathIfApplicable",
                  CODEGEN_C,
                  Ident.class,
                  Closure.class,
                  METHOD_C);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static String ctorKey(String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", UNIT);
    return Json.render(id);
  }

  private static Ident ctorIdent(String module, String name) {
    return new Ident(ctorKey(module, name), "constructor", UNIT, module, "d", name, null, -1);
  }

  private static Ident fnIdent(String name) {
    return new Ident("fw-fn-" + name, "value", UNIT, MODULE, "v", name, null, 0);
  }

  private static Ident localIdent(String name, int ord) {
    return new Ident("fw-" + name, "value", null, null, "v", name, null, ord);
  }

  private static void putCtor(
      Map<String, ghcjvm.compiler.Jstg.Constructor> ctors,
      String module,
      String name,
      List<Rep> fieldReps) {
    ctors.put(
        ctorKey(module, name),
        new ghcjvm.compiler.Jstg.Constructor(
            ctorIdent(module, name), ctorIdent(module, name + "#ty"), 1, fieldReps.size(),
            fieldReps, null));
  }

  /** Synthetic document with exactly the 9 gated constructors. */
  private static Doc foreignPtrDoc(String unit, String module, boolean withoutCFin) {
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    putCtor(ctors, MODULE, "PlainForeignPtr", List.of(Rep.UNLIFTED));
    putCtor(ctors, MODULE, "MallocPtr", List.of(Rep.UNLIFTED, Rep.UNLIFTED));
    putCtor(ctors, MODULE, "HaskellFinalizers", List.of(Rep.LIFTED));
    putCtor(ctors, MODULE, "NoFinalizers", List.of());
    if (!withoutCFin) {
      putCtor(ctors, MODULE, "CFinalizers", List.of(Rep.LIFTED));
    }
    putCtor(ctors, MODULE, "ForeignPtr", List.of(Rep.LIFTED));
    putCtor(ctors, TYPES_MODULE, ":", List.of(Rep.LIFTED, Rep.LIFTED));
    putCtor(ctors, TYPES_MODULE, "[]", List.of());
    putCtor(ctors, TUPLE_MODULE, "()", List.of());
    return new Doc(
        unit,
        module,
        List.of(),
        List.of(),
        ctors,
        Map.of(),
        Map.of(),
        new Interface("0", Map.of()));
  }

  private static Closure workerClosure(
      String jstgName, List<List<Rep>> argRepLists, List<Rep> typeReps, List<Ident> free) {
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argRepLists.size(); i++) {
      formals.add(new Binder(localIdent("a" + i, i), argRepLists.get(i), false));
    }
    Lit lit = new Lit("number", "word", "0", null, null, null, null, null);
    return new Closure("reentrant", "none", free, formals, new LitE(lit), typeReps, false);
  }

  private static Object newCodegen(Doc doc) {
    try {
      return CODEGEN_CTOR.newInstance(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("newCodegen", e);
    }
  }

  private static Object newMethod(Object cg, CodeBuilder cb) {
    try {
      return METHOD_CTOR.newInstance(cg, cb, Map.of(), Map.of(), LOCALFUNCTIONS_NONE);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("newMethod", e);
    }
  }

  private static void bindFormal(Object m, Binder b) {
    try {
      BIND_M.invoke(m, b);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("bind " + b.id(), e);
    }
  }

  private static boolean emit(Object cg, Ident fn, Closure cl, Object m) {
    try {
      return (Boolean) EMIT_M.invoke(null, cg, fn, cl, m);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("emit " + fn.name(), e);
    }
  }

  private static final class Probe {
    final String method;
    final String jstg;
    final Closure closure;
    final boolean expect;

    Probe(String method, String jstg, Closure closure, boolean expect) {
      this.method = method;
      this.jstg = jstg;
      this.closure = closure;
      this.expect = expect;
    }
  }

  private static List<Probe> probes() {
    List<List<Rep>> lifted2 = List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED));
    List<Probe> out = new ArrayList<>();
    // Positive: the worker (void result) and both wrappers (lifted result).
    out.add(new Probe("probeWorker", "$waddForeignPtrConcFinalizer",
        workerClosure("$waddForeignPtrConcFinalizer", lifted2, List.of(), List.of()), true));
    out.add(new Probe("probeWrapper", "addForeignPtrConcFinalizer",
        workerClosure("addForeignPtrConcFinalizer", lifted2, List.of(Rep.LIFTED), List.of()),
        true));
    out.add(new Probe("probeWrapper1", "addForeignPtrConcFinalizer1",
        workerClosure("addForeignPtrConcFinalizer1", lifted2, List.of(Rep.LIFTED), List.of()),
        true));
    // Negatives: each must refuse without emitting.
    out.add(new Probe("negUnknown", "addForeignPtrFinalizer",
        workerClosure("addForeignPtrFinalizer", lifted2, List.of(Rep.LIFTED), List.of()), false));
    out.add(new Probe("negFree", "addForeignPtrConcFinalizer",
        workerClosure("addForeignPtrConcFinalizer", lifted2, List.of(Rep.LIFTED),
            List.of(localIdent("cap", 9))),
        false));
    out.add(new Probe("negArity", "addForeignPtrConcFinalizer",
        workerClosure("addForeignPtrConcFinalizer", List.of(List.of(Rep.LIFTED)),
            List.of(Rep.LIFTED), List.of()),
        false));
    out.add(new Probe("negWorkerResult", "$waddForeignPtrConcFinalizer",
        workerClosure("$waddForeignPtrConcFinalizer", lifted2, List.of(Rep.LIFTED), List.of()),
        false));
    out.add(new Probe("negWrapperVoid", "addForeignPtrConcFinalizer",
        workerClosure("addForeignPtrConcFinalizer", lifted2, List.of(), List.of()), false));
    out.add(new Probe("negLane", "addForeignPtrConcFinalizer",
        workerClosure("addForeignPtrConcFinalizer",
            List.of(List.of(Rep.WORD), List.of(Rep.LIFTED)), List.of(Rep.LIFTED), List.of()),
        false));
    return out;
  }

  private static final class Built {
    final Object cg;
    final String internalName;
    final byte[] bytes;
    final Map<String, Boolean> outcomes;

    Built(Object cg, String internalName, byte[] bytes, Map<String, Boolean> outcomes) {
      this.cg = cg;
      this.internalName = internalName;
      this.bytes = bytes;
      this.outcomes = outcomes;
    }
  }

  private static Built buildProbes(Doc doc, List<Probe> probes) {
    Object cg = newCodegen(doc);
    String internalName;
    try {
      internalName = (String) CLASSNAME_F.get(cg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("className", e);
    }
    ClassDesc thisClass = ClassDesc.ofInternalName(internalName);
    Map<String, Boolean> outcomes = new LinkedHashMap<>();
    MethodTypeDesc probeDesc =
        MethodTypeDesc.of(ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object);
    byte[] bytes =
        ClassFile.of()
            .build(
                thisClass,
                clb -> {
                  clb.withFlags(
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withField(
                      "cons", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withField(
                      "statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withMethodBody(
                      "<init>",
                      MethodTypeDesc.of(
                          ConstantDescs.CD_void, CD_INFO_ARR, CD_OBJECT_ARR),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.aload(0);
                        cb.invokespecial(
                            ConstantDescs.CD_Object,
                            "<init>",
                            MethodTypeDesc.of(ConstantDescs.CD_void));
                        cb.aload(0);
                        cb.aload(1);
                        cb.putfield(thisClass, "cons", CD_INFO_ARR);
                        cb.aload(0);
                        cb.aload(2);
                        cb.putfield(thisClass, "statics", CD_OBJECT_ARR);
                        cb.return_();
                      });
                  for (Probe p : probes) {
                    clb.withMethodBody(p.method, probeDesc, ClassFile.ACC_PUBLIC, cb -> {
                      Object m = newMethod(cg, cb);
                      for (Binder formal : p.closure.args()) {
                        bindFormal(m, formal);
                      }
                      boolean ok = emit(cg, fnIdent(p.jstg), p.closure, m);
                      outcomes.put(p.method, ok);
                      cb.ldc(FALLBACK_RET);
                      cb.ireturn();
                    });
                  }
                });
    return new Built(cg, internalName, bytes, outcomes);
  }

  private static long countInvokes(ClassModel cm, String methodName) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/ForeignPtrOps")
            && inv.method().name().stringValue().equals("addConcFinalizer")) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countBranch(ClassModel cm, String methodName, Opcode op) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof BranchInstruction br && br.opcode() == op) {
          n++;
        }
      }
    }
    return n;
  }

  private static void emissionOutcomes(Built full, List<Probe> probes) {
    for (Probe p : probes) {
      Boolean got = full.outcomes.get(p.method);
      check(
          "emit-" + p.method,
          got != null && got == p.expect,
          "got=" + got + " want=" + p.expect);
    }
  }

  private static void emissionBytecode(Built full) {
    ClassModel cm = ClassFile.of().parse(full.bytes);
    // Every positive probe emits exactly one addConcFinalizer call;
    // every negative probe stays silent.
    for (String m : List.of("probeWorker", "probeWrapper", "probeWrapper1")) {
      check("bytecode-" + m, countInvokes(cm, m) == 1, "invokes=" + countInvokes(cm, m));
    }
    for (String m : List.of("negUnknown", "negFree", "negArity", "negWorkerResult",
        "negWrapperVoid", "negLane")) {
      check("bytecode-" + m + "-silent", countInvokes(cm, m) == 0,
          "invokes=" + countInvokes(cm, m));
    }
    // The worker returns the dispatcher status verbatim (one FALLBACK branch,
    // no RETURN branch); the wrappers convert only RETURN (one FALLBACK
    // branch plus one RETURN branch). The RETURN-branch count is the
    // regression pin: before the fix the wrapper had none.
    check("bytecode-worker-fallback-branch",
        countBranch(cm, "probeWorker", Opcode.IF_ICMPEQ) == 1, "");
    check("bytecode-worker-no-return-branch",
        countBranch(cm, "probeWorker", Opcode.IF_ICMPNE) == 0, "");
    check("bytecode-wrapper-fallback-branch",
        countBranch(cm, "probeWrapper", Opcode.IF_ICMPEQ) == 1, "");
    check("bytecode-wrapper-return-branch",
        countBranch(cm, "probeWrapper", Opcode.IF_ICMPNE) == 1,
        "wrapper must branch on RETURN, not convert every status");
    check("bytecode-wrapper1-return-branch",
        countBranch(cm, "probeWrapper1", Opcode.IF_ICMPNE) == 1,
        "wrapper must branch on RETURN, not convert every status");
  }

  private static final class DefLoader extends ClassLoader {
    DefLoader() {
      super(ForeignPtrWrapperStatusCheck.class.getClassLoader());
    }

    Class<?> define(String binaryName, byte[] bytes) {
      return super.defineClass(binaryName, bytes, 0, bytes.length);
    }
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("const-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk() {
    return new Thunk(new ConstBody("fw-thunk").self);
  }

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  @SuppressWarnings("unchecked")
  private static void executeProbes(Built full) {
    Map<String, Integer> cons;
    Map<String, Integer> statics;
    try {
      cons = (Map<String, Integer>) CONS_F.get(full.cg);
      statics = (Map<String, Integer>) STATICS_F.get(full.cg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("tables", e);
    }
    check("emit-cons-registered", cons.size() == 9, "cons=" + cons.keySet());
    check("emit-statics-registered", statics.size() == 3, "statics=" + statics.keySet());
    Info plainInfo = Info.constructor("fw.PlainForeignPtr", 3, new byte[] {Abi.REP_REF});
    Info mallocInfo =
        Info.constructor("fw.MallocPtr", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info haskInfo = Info.constructor("fw.HaskellFinalizers", 5, new byte[] {Abi.REP_REF});
    Info nofinInfo = Info.constructor("fw.NoFinalizers", 6, new byte[0]);
    Info cfinInfo = Info.constructor("fw.CFinalizers", 7, new byte[] {Abi.REP_REF});
    Info fpInfo = Info.constructor("fw.ForeignPtr", 1, new byte[] {Abi.REP_REF});
    Info consInfo =
        Info.constructor("fw.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info nilInfo = Info.constructor("fw.[]", 1, new byte[0]);
    Info unitInfo = Info.constructor("fw.()", 1, new byte[0]);
    Info finInfo = Info.constructor("fw.fin", 9, new byte[0]);
    Con nilCon = new Con.C0(nilInfo);
    Con nofinCon = new Con.C0(nofinInfo);
    Con unitCon = new Con.C0(unitInfo);
    Con fin = new Con.C0(finInfo);
    Map<String, Info> consByKey = Map.of(
        ctorKey(MODULE, "PlainForeignPtr"), plainInfo,
        ctorKey(MODULE, "MallocPtr"), mallocInfo,
        ctorKey(MODULE, "HaskellFinalizers"), haskInfo,
        ctorKey(MODULE, "NoFinalizers"), nofinInfo,
        ctorKey(MODULE, "CFinalizers"), cfinInfo,
        ctorKey(MODULE, "ForeignPtr"), fpInfo,
        ctorKey(TYPES_MODULE, ":"), consInfo,
        ctorKey(TYPES_MODULE, "[]"), nilInfo,
        ctorKey(TUPLE_MODULE, "()"), unitInfo);
    Map<String, Con> staticsByKey = Map.of(
        ctorKey(TYPES_MODULE, "[]"), nilCon,
        ctorKey(TUPLE_MODULE, "()"), unitCon,
        ctorKey(MODULE, "NoFinalizers"), nofinCon);
    Info[] consArr = new Info[cons.size()];
    for (Map.Entry<String, Integer> e : cons.entrySet()) {
      consArr[e.getValue()] = consByKey.get(e.getKey());
      check("emit-cons-known-" + e.getKey(), consArr[e.getValue()] != null);
    }
    Object[] staticsArr = new Object[statics.size()];
    for (Map.Entry<String, Integer> e : statics.entrySet()) {
      staticsArr[e.getValue()] = staticsByKey.get(e.getKey());
      check("emit-statics-known-" + e.getKey(), staticsArr[e.getValue()] != null);
    }
    Object inst;
    try {
      Class<?> cls =
          new DefLoader().define(full.internalName.replace('/', '.'), full.bytes);
      java.lang.reflect.Constructor<?> ctor =
          cls.getDeclaredConstructor(Info[].class, Object[].class);
      inst = ctor.newInstance((Object) consArr, (Object) staticsArr);
      // Positive: the installed finalizer prepends once and answers RETURN.
      Fiber f0 = freshFiber();
      Con plain = new Con.R1(plainInfo, new MutVar(nofinCon));
      Object workerRet =
          cls.getMethod("probeWorker", Fiber.class, Object.class, Object.class)
              .invoke(inst, f0, plain, fin);
      check("exec-worker-return", Integer.valueOf(Abi.RETURN).equals(workerRet),
          "" + workerRet);
      check("exec-worker-weak", f0.r[0] instanceof Weak, "" + f0.r[0]);
      Fiber f1 = freshFiber();
      Con plain1 = new Con.R1(plainInfo, new MutVar(nofinCon));
      Object wrapperRet =
          cls.getMethod("probeWrapper", Fiber.class, Object.class, Object.class)
              .invoke(inst, f1, plain1, fin);
      check("exec-wrapper-return", Integer.valueOf(Abi.RETURN).equals(wrapperRet),
          "" + wrapperRet);
      check("exec-wrapper-unit", f1.r[0] == unitCon, "" + f1.r[0]);
      Fiber f1b = freshFiber();
      Con plain1b = new Con.R1(plainInfo, new MutVar(nofinCon));
      Object wrapper1Ret =
          cls.getMethod("probeWrapper1", Fiber.class, Object.class, Object.class)
              .invoke(inst, f1b, plain1b, fin);
      check("exec-wrapper1-return", Integer.valueOf(Abi.RETURN).equals(wrapper1Ret),
          "" + wrapper1Ret);
      check("exec-wrapper1-unit", f1b.r[0] == unitCon, "" + f1b.r[0]);
      // Regression: a mkWeak# FAULT after the committed CAS must pass through
      // the wrapper verbatim. The MallocPtr shape below carries a non-heap
      // String key, so the RTS install commits then faults deterministically.
      Fiber f2 = freshFiber();
      Con mallocBad = new Con.R2(mallocInfo, new MutVar(nofinCon), "non-heap-key");
      f2.r[0] = "sentinel";
      Object faultRet =
          cls.getMethod("probeWrapper", Fiber.class, Object.class, Object.class)
              .invoke(inst, f2, mallocBad, fin);
      check("exec-wrapper-fault-passthrough",
          Integer.valueOf(Abi.FAULT).equals(faultRet),
          "got=" + faultRet + " want=" + Abi.FAULT + " (status swallowed to RETURN)");
      check("exec-wrapper-fault-message",
          f2.faultMessage() != null && f2.faultMessage().contains("mkWeak"),
          "" + f2.faultMessage());
      check("exec-wrapper-fault-untouched", "sentinel".equals(f2.r[0]), "" + f2.r[0]);
      // The worker path already returned FAULT verbatim; pin it too.
      Fiber f3 = freshFiber();
      Con mallocBad3 = new Con.R2(mallocInfo, new MutVar(nofinCon), "non-heap-key");
      Object workerFaultRet =
          cls.getMethod("probeWorker", Fiber.class, Object.class, Object.class)
              .invoke(inst, f3, mallocBad3, fin);
      check("exec-worker-fault-passthrough",
          Integer.valueOf(Abi.FAULT).equals(workerFaultRet), "" + workerFaultRet);
      // Fallback execution: unevaluated contents refuse into the marker.
      Thunk stuck = freshThunk();
      Fiber f4 = freshFiber();
      f4.r[0] = "sentinel";
      Object fb =
          cls.getMethod("probeWrapper", Fiber.class, Object.class, Object.class)
              .invoke(inst, f4, stuck, fin);
      check("exec-fallback-return", Integer.valueOf(FALLBACK_RET).equals(fb), "" + fb);
      check("exec-fallback-untouched", "sentinel".equals(f4.r[0]), "" + f4.r[0]);
      check("exec-fallback-unforced", stuck.stateAcquire() == Thunk.UNEVALUATED, "");
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("execute", e);
    }
  }

  private static void docVariantRefusals() {
    // A document without the CFinalizers entry must refuse cleanly.
    List<List<Rep>> lifted2 = List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED));
    List<Probe> noCFin =
        List.of(new Probe("negNoCFin", "addForeignPtrConcFinalizer",
            workerClosure("addForeignPtrConcFinalizer", lifted2, List.of(Rep.LIFTED),
                List.of()),
            false));
    Built reduced = buildProbes(foreignPtrDoc(UNIT, MODULE, true), noCFin);
    emissionOutcomes(reduced, noCFin);
    // A wrong unit or module refuses before touching constructors.
    List<Probe> baseUnit =
        List.of(new Probe("negUnit", "addForeignPtrConcFinalizer",
            workerClosure("addForeignPtrConcFinalizer", lifted2, List.of(Rep.LIFTED),
                List.of()),
            false));
    Built base = buildProbes(foreignPtrDoc("base", MODULE, false), baseUnit);
    emissionOutcomes(base, baseUnit);
    List<Probe> ioModule =
        List.of(new Probe("negModule", "addForeignPtrConcFinalizer",
            workerClosure("addForeignPtrConcFinalizer", lifted2, List.of(Rep.LIFTED),
                List.of()),
            false));
    Built io = buildProbes(foreignPtrDoc(UNIT, "GHC.Internal.ForeignPtr/Inner", false), ioModule);
    emissionOutcomes(io, ioModule);
  }

  // ------------------------------------------------------------------ main

  public static int run() {
    FAILURES.clear();
    checks = 0;
    List<Probe> probes = probes();
    Built full = buildProbes(foreignPtrDoc(UNIT, MODULE, false), probes);
    emissionOutcomes(full, probes);
    emissionBytecode(full);
    executeProbes(full);
    docVariantRefusals();
    System.out.println("foreignptrwrapperstatus-checks " + checks);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (run() != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
