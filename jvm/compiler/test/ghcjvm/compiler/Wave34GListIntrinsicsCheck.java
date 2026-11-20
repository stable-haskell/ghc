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
import ghcjvm.rts.ApStack;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.LinkerCondyBootstrap;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34G checks: evaluated-spine fast paths for {@code GHC.Internal.Base.eqString},
 * {@code GHC.Internal.List.reverse} / {@code reverse1}, and {@code
 * GHC.Internal.List.$wunsafeTake} ({@code json-parse-render} lanes).
 *
 * <p>Covers: (A) synthetic emission probes (exact JSTG formal/result shapes per lane,
 * refusals on arity/rep/free/name/module/unit/missing-constructor surprises,
 * delegation through the production {@code ConcSyncIntrinsic} entry, exactly one
 * allowlisted {@code ThreadObserveOps} call per hit lane, and the two-local
 * {@code ADVANCED} store-back shape of the {@code eqString} preamble); (B) the real
 * frontend docs ({@code GHC.Internal.Base.jstg.json} and {@code
 * GHC.Internal.List.jstg.json} compiled with {@code Main} and verified with {@code
 * Loader}): every emitted class verifies, and the worker methods reference the four
 * new {@code ThreadObserveOps} entries; (C) execution of the new preambles through
 * generated probe classes (DONE returns {@code RETURN} with registers published,
 * NO_PROGRESS and ADVANCED fall through with the documented register effects);
 * (D) direct {@code ThreadObserveOps} unit tests (empty/equal/mismatch/prefix/
 * unicode strings, indirections, unevaluated spine and head thunks proving NEVER
 * forced, raising/suspended bottoms, {@code n <= 0} / {@code n > length} / {@code
 * n > 64} for {@code $wunsafeTake}, {@code allocLimitEnabled} refusals, fuel
 * exhaustion with {@code ADVANCED} resume for {@code eqString}, exact charges and
 * fuel debits, and over-long-spine refusals).
 *
 * <p>Fast-runtime note: these lanes never consult the packaged fast-runtime switch;
 * they are exact on both modes. The harness prints the mode and runs the full suite,
 * so invoke it once per mode (with and without {@code -Dghcjvm.fastRuntime=true}).
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34GListIntrinsicsCheck}.
 */
public final class Wave34GListIntrinsicsCheck {
  private Wave34GListIntrinsicsCheck() {}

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

  private static Path firstExisting(Path... candidates) {
    for (Path c : candidates) {
      if (Files.exists(c)) {
        return c;
      }
    }
    return candidates[candidates.length - 1];
  }

  // ---------------------------------------------------------- JSTG fixtures

  private static final String UNIT = "ghc-internal";
  private static final String LIST_MODULE = "GHC.Internal.List";
  private static final String BASE_MODULE = "GHC.Internal.Base";
  private static final String TYPES_MODULE = "GHC.Internal.Types";

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  private static final ClassDesc CD_OBJECT_ARR = ConstantDescs.CD_Object.arrayType();
  private static final int FALLBACK_RET = 12345;

  private static String ctorKey(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", unit);
    return ghcjvm.rts.Json.render(id);
  }

  private static Ident ctorIdent(String unit, String module, String name) {
    return new Ident(ctorKey(unit, module, name), "constructor", unit, module, "d", name,
        null, -1);
  }

  private static Ident bindKey(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", unit);
    return new Ident(
        ghcjvm.rts.Json.render(id), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident localIdent(String name, int ord) {
    return new Ident("w34g-" + name, "value", null, null, "v", name, null, ord);
  }

  private static void putCtor(
      Map<String, ghcjvm.compiler.Jstg.Constructor> ctors,
      String unit,
      String module,
      String name,
      int tag,
      int repArity,
      List<Rep> fieldReps) {
    ctors.put(
        ctorKey(unit, module, name),
        new ghcjvm.compiler.Jstg.Constructor(
            ctorIdent(unit, module, name), ctorIdent(unit, module, name + "#ty"), tag,
            repArity, fieldReps, null));
  }

  private static Doc modDoc(String unit, String module, boolean withChar,
      boolean withBool, boolean withoutCons) {
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    if (!withoutCons) {
      putCtor(ctors, unit, TYPES_MODULE, ":", 2, 2, List.of(Rep.LIFTED, Rep.LIFTED));
    }
    putCtor(ctors, unit, TYPES_MODULE, "[]", 1, 0, List.of());
    if (withChar) {
      putCtor(ctors, unit, TYPES_MODULE, "C#", 1, 1, List.of(Rep.WORD));
    }
    if (withBool) {
      putCtor(ctors, unit, TYPES_MODULE, "False", 1, 0, List.of());
      putCtor(ctors, unit, TYPES_MODULE, "True", 2, 0, List.of());
    }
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

  private static Closure closure(
      List<List<Rep>> argRepLists, List<Rep> resultReps, List<Ident> free) {
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argRepLists.size(); i++) {
      formals.add(new Binder(localIdent("a" + i, i), argRepLists.get(i), false));
    }
    Lit lit = new Lit("number", "word", "0", null, null, null, null, null);
    return new Closure("reentrant", "none", free, formals, new LitE(lit), resultReps,
        false);
  }

  private static Closure eqStringClosure() {
    return closure(
        List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
        List.of());
  }

  private static Closure reverseClosure() {
    return closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.LIFTED), List.of());
  }

  private static Closure reverse1Closure() {
    return closure(
        List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
        List.of());
  }

  private static Closure takeClosure() {
    return closure(
        List.of(List.of(Rep.INT), List.of(Rep.LIFTED)), List.of(Rep.LIFTED), List.of());
  }

  // ---------------------------------------------------------- emit harness

  private static final Class<?> CODEGEN_C;
  private static final Class<?> METHOD_C;
  private static final Class<?> LOCALFUNCTIONS_C;
  private static final Constructor<?> CODEGEN_CTOR;
  private static final Constructor<?> METHOD_CTOR;
  private static final Method BIND_M;
  private static final Method EMIT_M;
  private static final Method EMIT_VIA_CONC_SYNC_M;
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
          Class.forName("ghcjvm.compiler.ListIntrinsic")
              .getMethod(
                  "emitFastPathIfApplicable",
                  CODEGEN_C,
                  Ident.class,
                  Closure.class,
                  METHOD_C);
      EMIT_VIA_CONC_SYNC_M =
          Class.forName("ghcjvm.compiler.ConcSyncIntrinsic")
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

  private static Object newCodegen(Doc doc) {
    try {
      return CODEGEN_CTOR.newInstance(new Admission(Map.of(doc.module(), doc)), doc,
          Map.of());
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

  private static boolean emitViaConcSync(Object cg, Ident fn, Closure cl, Object m) {
    try {
      return (Boolean) EMIT_VIA_CONC_SYNC_M.invoke(null, cg, fn, cl, m);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("emitViaConcSync " + fn.name(), e);
    }
  }

  private static final class Probe {
    final String method;
    final String module;
    final String jstg;
    final Closure closure;
    final MethodTypeDesc descriptor;
    final boolean expect;

    Probe(String method, String module, String jstg, Closure closure,
        MethodTypeDesc descriptor, boolean expect) {
      this.method = method;
      this.module = module;
      this.jstg = jstg;
      this.closure = closure;
      this.descriptor = descriptor;
      this.expect = expect;
    }

    Ident fn() {
      return bindKey(UNIT, module, jstg);
    }
  }

  private static final MethodTypeDesc EQSTRING_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
  private static final MethodTypeDesc REVERSE_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object);
  private static final MethodTypeDesc REVERSE1_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
  private static final MethodTypeDesc TAKE_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_long, ConstantDescs.CD_Object);

  private static List<Probe> eqStringProbes() {
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeEqString", BASE_MODULE, "eqString", eqStringClosure(),
        EQSTRING_DESC, true));
    out.add(new Probe("negEqArity", BASE_MODULE, "eqString",
        closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.LIFTED), List.of()),
        EQSTRING_DESC, false));
    out.add(new Probe("negEqIntArg", BASE_MODULE, "eqString",
        closure(List.of(List.of(Rep.INT), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of()),
        EQSTRING_DESC, false));
    out.add(new Probe("negEqIntRes", BASE_MODULE, "eqString",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.INT),
            List.of()),
        EQSTRING_DESC, false));
    out.add(new Probe("negEqFree", BASE_MODULE, "eqString",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of(localIdent("cap", 9))),
        EQSTRING_DESC, false));
    out.add(new Probe("negEqUnknown", BASE_MODULE, "eqStrin", eqStringClosure(),
        EQSTRING_DESC, false));
    return out;
  }

  private static List<Probe> reverseProbes() {
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeReverse", LIST_MODULE, "reverse", reverseClosure(),
        REVERSE_DESC, true));
    out.add(new Probe("negRevArity", LIST_MODULE, "reverse", eqStringClosure(),
        REVERSE_DESC, false));
    out.add(new Probe("negRevIntArg", LIST_MODULE, "reverse",
        closure(List.of(List.of(Rep.INT)), List.of(Rep.LIFTED), List.of()),
        REVERSE_DESC, false));
    out.add(new Probe("negRevIntRes", LIST_MODULE, "reverse",
        closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.INT), List.of()),
        REVERSE_DESC, false));
    out.add(new Probe("negRevFree", LIST_MODULE, "reverse",
        closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of(localIdent("cap", 9))),
        REVERSE_DESC, false));
    out.add(new Probe("negRevUnknown", LIST_MODULE, "revers", reverseClosure(),
        REVERSE_DESC, false));
    return out;
  }

  private static List<Probe> reverse1Probes() {
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeReverse1", LIST_MODULE, "reverse1", reverse1Closure(),
        REVERSE1_DESC, true));
    out.add(new Probe("negRev1Arity", LIST_MODULE, "reverse1", reverseClosure(),
        REVERSE1_DESC, false));
    out.add(new Probe("negRev1IntArg", LIST_MODULE, "reverse1",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.INT)), List.of(Rep.LIFTED),
            List.of()),
        REVERSE1_DESC, false));
    out.add(new Probe("negRev1Free", LIST_MODULE, "reverse1",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of(localIdent("cap", 9))),
        REVERSE1_DESC, false));
    out.add(new Probe("negRev1Unknown", LIST_MODULE, "reverse2", reverse1Closure(),
        REVERSE1_DESC, false));
    return out;
  }

  private static List<Probe> takeProbes() {
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeTake", LIST_MODULE, "$wunsafeTake", takeClosure(),
        TAKE_DESC, true));
    out.add(new Probe("negTakeArity", LIST_MODULE, "$wunsafeTake", reverseClosure(),
        TAKE_DESC, false));
    out.add(new Probe("negTakeLiftedN", LIST_MODULE, "$wunsafeTake",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of()),
        TAKE_DESC, false));
    out.add(new Probe("negTakeIntXs", LIST_MODULE, "$wunsafeTake",
        closure(List.of(List.of(Rep.INT), List.of(Rep.INT)), List.of(Rep.LIFTED),
            List.of()),
        TAKE_DESC, false));
    out.add(new Probe("negTakeIntRes", LIST_MODULE, "$wunsafeTake",
        closure(List.of(List.of(Rep.INT), List.of(Rep.LIFTED)), List.of(Rep.INT),
            List.of()),
        TAKE_DESC, false));
    out.add(new Probe("negTakeFree", LIST_MODULE, "$wunsafeTake",
        closure(List.of(List.of(Rep.INT), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of(localIdent("cap", 9))),
        TAKE_DESC, false));
    out.add(new Probe("negTakeUnknown", LIST_MODULE, "$wunsafeTak", takeClosure(),
        TAKE_DESC, false));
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
    byte[] bytes =
        ClassFile.of()
            .build(
                thisClass,
                clb -> {
                  clb.withFlags(
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withSuperclass(CD_CODE);
                  clb.withField(
                      "cons", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withField(
                      "statics", CD_OBJECT_ARR,
                      ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withMethodBody(
                      "<init>",
                      MethodTypeDesc.of(
                          ConstantDescs.CD_void, CD_INFO_ARR, CD_OBJECT_ARR),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.aload(0);
                        cb.invokespecial(
                            CD_CODE, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
                        cb.aload(0);
                        cb.aload(1);
                        cb.putfield(thisClass, "cons", CD_INFO_ARR);
                        cb.aload(0);
                        cb.aload(2);
                        cb.putfield(thisClass, "statics", CD_OBJECT_ARR);
                        cb.return_();
                      });
                  clb.withMethodBody(
                      "run",
                      MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int,
                          CD_FIBER),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.iconst_0();
                        cb.ireturn();
                      });
                  clb.withMethodBody(
                      "info",
                      MethodTypeDesc.of(CD_INFO, ConstantDescs.CD_int),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.aconst_null();
                        cb.areturn();
                      });
                  for (Probe p : probes) {
                    clb.withMethodBody(p.method, p.descriptor, ClassFile.ACC_PUBLIC,
                        cb -> {
                          Object m = newMethod(cg, cb);
                          for (Binder formal : p.closure.args()) {
                            bindFormal(m, formal);
                          }
                          boolean ok = emit(cg, p.fn(), p.closure, m);
                          outcomes.put(p.method, ok);
                          cb.ldc(FALLBACK_RET);
                          cb.ireturn();
                        });
                  }
                });
    return new Built(cg, internalName, bytes, outcomes);
  }

  private static long countInvokes(ClassModel cm, String methodName, String rtsMethod) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/ThreadObserveOps")
            && inv.method().name().stringValue().equals(rtsMethod)) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countGetFieldR(ClassModel cm, String methodName) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof FieldInstruction fi
            && fi.opcode() == Opcode.GETFIELD
            && fi.owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && fi.name().stringValue().equals("r")) {
          n++;
        }
      }
    }
    return n;
  }

  static void emission() {
    Doc baseDoc = modDoc(UNIT, BASE_MODULE, true, true, false);
    List<Probe> eProbes = eqStringProbes();
    Built eFull = buildProbes(baseDoc, eProbes);
    for (Probe p : eProbes) {
      Boolean got = eFull.outcomes.get(p.method);
      check("emit-" + p.method, got != null && got == p.expect, "got=" + got);
    }
    ClassModel eCm = ClassFile.of().parse(eFull.bytes);
    check("bytecode-eqstring-hit",
        countInvokes(eCm, "probeEqString", "eqStringEvaluated") == 1,
        "invokes=" + countInvokes(eCm, "probeEqString", "eqStringEvaluated"));
    // The pair branch stores both suffix locals: two reads of the Fiber r array.
    check("bytecode-eqstring-pair-storeback",
        countGetFieldR(eCm, "probeEqString") == 2,
        "getfield-r=" + countGetFieldR(eCm, "probeEqString"));
    for (Probe p : eProbes) {
      if (!p.expect) {
        check("bytecode-silent-" + p.method,
            countAllObserveInvokes(eCm, p.method) == 0,
            "emitted=" + countAllObserveInvokes(eCm, p.method));
      }
    }
    Doc listDoc = modDoc(UNIT, LIST_MODULE, false, false, false);
    List<Probe> rProbes = reverseProbes();
    List<Probe> r1Probes = reverse1Probes();
    List<Probe> tProbes = takeProbes();
    List<Probe> all = new ArrayList<>();
    all.addAll(rProbes);
    all.addAll(r1Probes);
    all.addAll(tProbes);
    Built lFull = buildProbes(listDoc, all);
    for (Probe p : all) {
      Boolean got = lFull.outcomes.get(p.method);
      check("emit-" + p.method, got != null && got == p.expect, "got=" + got);
    }
    ClassModel lCm = ClassFile.of().parse(lFull.bytes);
    check("bytecode-reverse-hit",
        countInvokes(lCm, "probeReverse", "reverseEvaluated") == 1);
    check("bytecode-reverse1-hit",
        countInvokes(lCm, "probeReverse1", "reverse1Evaluated") == 1);
    check("bytecode-take-hit",
        countInvokes(lCm, "probeTake", "unsafeTakeEvaluated") == 1);
    check("bytecode-reverse-no-storeback",
        countGetFieldR(lCm, "probeReverse") == 0);
    check("bytecode-take-no-storeback", countGetFieldR(lCm, "probeTake") == 0);
    for (Probe p : all) {
      if (!p.expect) {
        check("bytecode-silent-" + p.method,
            countAllObserveInvokes(lCm, p.method) == 0,
            "emitted=" + countAllObserveInvokes(lCm, p.method));
      }
    }
    // Admission gates on the owning module: eqString is unknown on List, and
    // reverse/reverse1/$wunsafeTake are unknown on Base.
    Built eCross = buildProbes(modDoc(UNIT, LIST_MODULE, true, true, false),
        List.of(new Probe("negEqListModule", LIST_MODULE, "eqString", eqStringClosure(),
            EQSTRING_DESC, false)));
    check("emit-neg-eqstring-list-module",
        Boolean.FALSE.equals(eCross.outcomes.get("negEqListModule")));
    Built rCross = buildProbes(modDoc(UNIT, BASE_MODULE, false, false, false),
        List.of(new Probe("negRevBaseModule", BASE_MODULE, "reverse", reverseClosure(),
            REVERSE_DESC, false)));
    check("emit-neg-reverse-base-module",
        Boolean.FALSE.equals(rCross.outcomes.get("negRevBaseModule")));
    // A document without (:) refuses every new lane cleanly.
    Built reducedBase = buildProbes(modDoc(UNIT, BASE_MODULE, true, true, true),
        List.of(new Probe("negNoCons", BASE_MODULE, "eqString", eqStringClosure(),
            EQSTRING_DESC, false)));
    check("emit-no-cons-eqstring",
        Boolean.FALSE.equals(reducedBase.outcomes.get("negNoCons")));
    Built reducedList = buildProbes(modDoc(UNIT, LIST_MODULE, false, false, true),
        List.of(
            new Probe("negNoConsR", LIST_MODULE, "reverse", reverseClosure(),
                REVERSE_DESC, false),
            new Probe("negNoConsT", LIST_MODULE, "$wunsafeTake", takeClosure(),
                TAKE_DESC, false)));
    check("emit-no-cons-reverse",
        Boolean.FALSE.equals(reducedList.outcomes.get("negNoConsR")));
    check("emit-no-cons-take",
        Boolean.FALSE.equals(reducedList.outcomes.get("negNoConsT")));
    // eqString without True/False refuses (boolean result unrepresentable).
    Built noBool = buildProbes(modDoc(UNIT, BASE_MODULE, true, false, false),
        List.of(new Probe("negNoBool", BASE_MODULE, "eqString", eqStringClosure(),
            EQSTRING_DESC, false)));
    check("emit-no-bool-eqstring",
        Boolean.FALSE.equals(noBool.outcomes.get("negNoBool")));
    // A wrong unit refuses before touching constructors.
    Built wrongUnit = buildProbes(modDoc("base", BASE_MODULE, true, true, false),
        List.of(new Probe("negUnit", BASE_MODULE, "eqString", eqStringClosure(),
            EQSTRING_DESC, false)));
    check("emit-wrong-unit", Boolean.FALSE.equals(wrongUnit.outcomes.get("negUnit")));
  }

  static void delegation() {
    // The production call site (ConcSyncIntrinsic, called by Codegen) reaches all
    // four new lanes without any Codegen change.
    record DelegCase(Doc doc, String module, String jstg, Closure closure) {}
    List<DelegCase> cases = List.of(
        new DelegCase(modDoc(UNIT, BASE_MODULE, true, true, false), BASE_MODULE,
            "eqString", eqStringClosure()),
        new DelegCase(modDoc(UNIT, LIST_MODULE, false, false, false), LIST_MODULE,
            "reverse", reverseClosure()),
        new DelegCase(modDoc(UNIT, LIST_MODULE, false, false, false), LIST_MODULE,
            "reverse1", reverse1Closure()),
        new DelegCase(modDoc(UNIT, LIST_MODULE, false, false, false), LIST_MODULE,
            "$wunsafeTake", takeClosure()));
    for (DelegCase c : cases) {
      Object cg = newCodegen(c.doc());
      byte[] bytes =
          ClassFile.of()
              .build(
                  ClassDesc.ofInternalName("w34g/Deleg" + c.jstg().replace('$', 'D')),
                  clb -> {
                    clb.withFlags(
                        ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                    MethodTypeDesc desc = c.jstg().equals("$wunsafeTake") ? TAKE_DESC
                        : c.jstg().equals("reverse") ? REVERSE_DESC
                            : c.jstg().equals("reverse1") ? REVERSE1_DESC : EQSTRING_DESC;
                    clb.withMethodBody("probe", desc, ClassFile.ACC_PUBLIC, cb -> {
                      Object m = newMethod(cg, cb);
                      for (Binder formal : c.closure().args()) {
                        bindFormal(m, formal);
                      }
                      boolean ok = emitViaConcSync(
                          cg, bindKey(UNIT, c.module(), c.jstg()), c.closure(), m);
                      check("delegate-" + c.jstg(), ok);
                      cb.ldc(FALLBACK_RET);
                      cb.ireturn();
                    });
                  });
      check("delegation-" + c.jstg() + "-built", bytes.length > 0);
    }
  }

  static void loaderAcceptance() {
    Built eFull = buildProbes(modDoc(UNIT, BASE_MODULE, true, true, false),
        eqStringProbes().stream().filter(p -> p.expect).toList());
    try {
      ghcjvm.rts.Loader.check(eFull.internalName, eFull.internalName, eFull.bytes);
      check("loader-accepts-eqstring-probes", true);
    } catch (ghcjvm.rts.Loader.Rejected e) {
      check("loader-accepts-eqstring-probes", false, e.getMessage());
    }
    String eText = new String(eFull.bytes, StandardCharsets.ISO_8859_1);
    check("loader-no-listops-ref-eqstring", !eText.contains("ghcjvm/rts/ListOps"),
        "bytes name ListOps");
    check("loader-observe-ref-eqstring", eText.contains("ghcjvm/rts/ThreadObserveOps"));
    List<Probe> hits = new ArrayList<>();
    hits.addAll(reverseProbes().stream().filter(p -> p.expect).toList());
    hits.addAll(reverse1Probes().stream().filter(p -> p.expect).toList());
    hits.addAll(takeProbes().stream().filter(p -> p.expect).toList());
    Built lFull = buildProbes(modDoc(UNIT, LIST_MODULE, false, false, false), hits);
    try {
      ghcjvm.rts.Loader.check(lFull.internalName, lFull.internalName, lFull.bytes);
      check("loader-accepts-list-probes", true);
    } catch (ghcjvm.rts.Loader.Rejected e) {
      check("loader-accepts-list-probes", false, e.getMessage());
    }
    String lText = new String(lFull.bytes, StandardCharsets.ISO_8859_1);
    check("loader-no-listops-ref-list", !lText.contains("ghcjvm/rts/ListOps"),
        "bytes name ListOps");
    check("loader-observe-ref-list", lText.contains("ghcjvm/rts/ThreadObserveOps"));
  }

  // ---------------------------------------------------------- real-doc gate

  private static final class RefHits {
    final List<String> eqString = new ArrayList<>();
    final List<String> eqStringDirect = new ArrayList<>();
    final List<String> reverse = new ArrayList<>();
    final List<String> reverseDirect = new ArrayList<>();
    final List<String> reverse1 = new ArrayList<>();
    final List<String> reverse1Direct = new ArrayList<>();
    final List<String> take = new ArrayList<>();
    final List<String> takeDirect = new ArrayList<>();
    long elem;
    long wlen;
    long append;
    long wspan;
    int classes;
  }

  static void realDocs() throws Exception {
    Path bootDocs = firstExisting(
        Paths.get(".build/boot-archive/docs"),
        Paths.get("../../.build/boot-archive/docs"),
        Paths.get("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/docs"));
    check("real-boot-docs-present", Files.isDirectory(bootDocs), "" + bootDocs);
    System.out.println("info real-boot-docs=" + bootDocs.toAbsolutePath());
    Path baseJson = bootDocs.resolve("GHC.Internal.Base.jstg.json");
    Path listJson = bootDocs.resolve("GHC.Internal.List.jstg.json");
    check("real-base-present", Files.isRegularFile(baseJson), "" + baseJson);
    check("real-list-present", Files.isRegularFile(listJson), "" + listJson);
    Path work = Files.createTempDirectory("w34g-");
    Path outJar = work.resolve("w34g.jar");
    Path bootSlim = work.resolve("boot-slim");
    Files.createDirectory(bootSlim);
    try (var stream = Files.list(bootDocs)) {
      for (Path p : stream.toList()) {
        String n = p.getFileName().toString();
        if (n.equals("GHC.Internal.Base.jstg.json")
            || n.equals("GHC.Internal.List.jstg.json")) {
          continue;
        }
        Files.createSymbolicLink(bootSlim.resolve(n), p.toAbsolutePath());
      }
    }
    List<String> argv = new ArrayList<>();
    argv.add("--opt-jstg=none");
    argv.add("--jar");
    argv.add(outJar.toString());
    argv.add("--boot-docs");
    argv.add(bootSlim.toString());
    argv.add(baseJson.toString());
    argv.add(listJson.toString());
    int status = Main.run(argv.toArray(new String[0]));
    check("real-main-compile", status == 0, "status=" + status);
    check("real-jar-present",
        Files.isRegularFile(outJar) && Files.size(outJar) > 0, "" + outJar);
    RefHits hits = new RefHits();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(outJar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory() || !e.getName().endsWith(".class")) {
          continue;
        }
        byte[] bytes;
        try (var in = jf.getInputStream(e)) {
          bytes = in.readAllBytes();
        }
        String internal = e.getName().substring(0, e.getName().length() - 6);
        try {
          new Loader(Map.of(internal, bytes)).verify(internal, internal);
        } catch (Loader.Rejected r) {
          check("real-verify-" + internal, false, String.valueOf(r));
          continue;
        }
        hits.classes++;
        ClassModel cm = ClassFile.of().parse(bytes);
        for (MethodModel m : cm.methods()) {
          if (m.code().isEmpty()) {
            continue;
          }
          String at = internal + "#" + m.methodName().stringValue();
          for (CodeElement el : m.code().get().elementList()) {
            if (!(el instanceof InvokeInstruction inv)
                || inv.opcode() != Opcode.INVOKESTATIC
                || !inv.method().owner().asInternalName()
                    .equals("ghcjvm/rts/ThreadObserveOps")) {
              continue;
            }
            String rts = inv.method().name().stringValue();
            boolean direct = m.methodName().stringValue().contains("$direct");
            if (rts.equals("eqStringEvaluated") && internal.contains("Base")) {
              hits.eqString.add(at);
              if (direct) {
                hits.eqStringDirect.add(at);
              }
            } else if (rts.equals("reverseEvaluated") && internal.contains("List")) {
              hits.reverse.add(at);
              if (direct) {
                hits.reverseDirect.add(at);
              }
            } else if (rts.equals("reverse1Evaluated") && internal.contains("List")) {
              hits.reverse1.add(at);
              if (direct) {
                hits.reverse1Direct.add(at);
              }
            } else if (rts.equals("unsafeTakeEvaluated") && internal.contains("List")) {
              hits.take.add(at);
              if (direct) {
                hits.takeDirect.add(at);
              }
            } else if (rts.equals("elemThreadId") && internal.contains("List")) {
              hits.elem++;
            } else if (rts.equals("wlenAcc") && internal.contains("List")) {
              hits.wlen++;
            } else if (rts.equals("appendEvaluated") && internal.contains("Base")) {
              hits.append++;
            } else if (rts.equals("wspanEvaluated") && internal.contains("List")) {
              hits.wspan++;
            }
          }
        }
      }
    }
    System.out.println("info real-classes-verified=" + hits.classes);
    System.out.println("info real-eqstring-refs=" + hits.eqString);
    System.out.println("info real-reverse-refs=" + hits.reverse);
    System.out.println("info real-reverse1-refs=" + hits.reverse1);
    System.out.println("info real-take-refs=" + hits.take);
    check("real-classes-nonempty", hits.classes > 0);
    check("real-eqstring-present", !hits.eqString.isEmpty(), "" + hits.eqString);
    check("real-eqstring-direct", !hits.eqStringDirect.isEmpty(),
        "" + hits.eqStringDirect);
    check("real-reverse-present", !hits.reverse.isEmpty(), "" + hits.reverse);
    check("real-reverse1-present", !hits.reverse1.isEmpty(), "" + hits.reverse1);
    check("real-take-present", !hits.take.isEmpty(), "" + hits.take);
    check("real-take-direct", !hits.takeDirect.isEmpty(), "" + hits.takeDirect);
    // Regression: the earlier lanes still fire on the real modules.
    check("real-elem-intact", hits.elem >= 1, "elemThreadId refs=" + hits.elem);
    check("real-wlen-intact", hits.wlen >= 1, "wlenAcc refs=" + hits.wlen);
    check("real-append-intact", hits.append >= 1, "appendEvaluated refs=" + hits.append);
    check("real-wspan-intact", hits.wspan >= 1, "wspanEvaluated refs=" + hits.wspan);
  }

  // ---------------------------------------------------------- RTS fixtures

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34g-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Rt {
    final Info infoCons;
    final Info infoNil;
    final Object nilCon;
    final Info infoChar;
    final Info infoInt;
    final Object trueCon;
    final Object falseCon;

    Rt(Info infoCons, Info infoNil, Object nilCon, Info infoChar, Info infoInt,
        Object trueCon, Object falseCon) {
      this.infoCons = infoCons;
      this.infoNil = infoNil;
      this.nilCon = nilCon;
      this.infoChar = infoChar;
      this.infoInt = infoInt;
      this.trueCon = trueCon;
      this.falseCon = falseCon;
    }
  }

  private static Rt rt() {
    Info infoCons = Info.constructor("GHC.Internal.Types.:", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
    Info infoNil = Info.constructor("GHC.Internal.Types.[]", 1, new byte[0],
        new String[0]);
    Object nilCon = new Con.C0(infoNil);
    Info infoChar = Info.constructor("GHC.Internal.Types.C#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info infoInt = Info.constructor("GHC.Internal.Types.I#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Object trueCon = new Con.C0(
        Info.constructor("GHC.Internal.Types.True", 2, new byte[0], new String[0]));
    Object falseCon = new Con.C0(
        Info.constructor("GHC.Internal.Types.False", 1, new byte[0], new String[0]));
    return new Rt(infoCons, infoNil, nilCon, infoChar, infoInt, trueCon, falseCon);
  }

  private static Fiber freshFiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.fuel = 100000L;
    f.r[0] = "sentinel-r0";
    f.r[1] = "sentinel-r1";
    return f;
  }

  /** Evaluated {@code [Char]} spine over caller-owned boxes (heads shared by reference). */
  private static Object str(Rt x, String s) {
    Object acc = x.nilCon;
    for (int i = s.length() - 1; i >= 0; i--) {
      acc = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) s.charAt(i)), acc);
    }
    return acc;
  }

  /** Read back an evaluated {@code [Char]} spine of {@code Con.W1} heads. */
  private static String readStr(Object list, Rt x) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int guard = 0; guard < 1000; guard++) {
      if (cur == x.nilCon) {
        return sb.toString();
      }
      if (!(cur instanceof Con.R2 c) || c.info != x.infoCons) {
        throw new AssertionError("readStr: non-cons cell "
            + (cur == null ? "null" : cur.getClass().getName()));
      }
      if (!(c.r0 instanceof Con.W1 w)) {
        throw new AssertionError("readStr: non-word head");
      }
      sb.append((char) w.w0);
      cur = c.r1;
    }
    throw new AssertionError("readStr: overlong spine");
  }

  private static String safeRead(Object list, Rt x) {
    try {
      return readStr(list, x);
    } catch (AssertionError e) {
      return "<unreadable: " + e.getMessage() + ">";
    }
  }

  private static Thunk freshThunk(String tag) {
    return new Thunk(new ConstBody(tag).self);
  }

  private static Thunk publishedValue(Object value) {
    Thunk t = freshThunk("w34g-indir");
    t.publish(value);
    return t;
  }

  private static Thunk raisingThunk(String tag) {
    Thunk t = freshThunk(tag);
    t.publishRaise(new HsException(
        HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow()));
    return t;
  }

  private static Thunk suspendedThunk(String tag) {
    Thunk t = freshThunk(tag);
    t.publishApStack(new ApStack(List.of()));
    return t;
  }

  /** Status codes of the guarded lanes (mirrors the {@code ListOps} protocol). */
  private static final int NO_PROGRESS = 0;
  private static final int ADVANCED = 1;
  private static final int DONE = 2;

  private static final class DefLoader extends ClassLoader {
    DefLoader() {
      super(Wave34GListIntrinsicsCheck.class.getClassLoader());
    }

    Class<?> define(String binaryName, byte[] bytes) {
      return super.defineClass(binaryName, bytes, 0, bytes.length);
    }
  }

  @SuppressWarnings("unchecked")
  static void execution() throws Exception {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // ---- eqString preamble through the generated probe (DONE + ADVANCED store-back).
    Built eb = buildProbes(modDoc(UNIT, BASE_MODULE, true, true, false),
        List.of(new Probe("probeEqString", BASE_MODULE, "eqString", eqStringClosure(),
            EQSTRING_DESC, true)));
    Map<String, Integer> econs = (Map<String, Integer>) CONS_F.get(eb.cg);
    Map<String, Integer> estatics = (Map<String, Integer>) STATICS_F.get(eb.cg);
    Info[] econsArr = new Info[econs.size()];
    econsArr[econs.get(ctorKey(UNIT, TYPES_MODULE, ":"))] = x.infoCons;
    econsArr[econs.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.infoNil;
    econsArr[econs.get(ctorKey(UNIT, TYPES_MODULE, "C#"))] = x.infoChar;
    Object[] estaticsArr = new Object[estatics.size()];
    estaticsArr[estatics.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.nilCon;
    estaticsArr[estatics.get(ctorKey(UNIT, TYPES_MODULE, "True"))] = x.trueCon;
    estaticsArr[estatics.get(ctorKey(UNIT, TYPES_MODULE, "False"))] = x.falseCon;
    Class<?> ecls =
        new DefLoader().define(eb.internalName.replace('/', '.'), eb.bytes);
    java.lang.reflect.Constructor<?> ector =
        ecls.getDeclaredConstructor(Info[].class, Object[].class);
    Object einst = ector.newInstance((Object) econsArr, (Object) estaticsArr);
    Method mEq = einst.getClass().getMethod("probeEqString", Fiber.class, Object.class,
        Object.class);
    Fiber f = freshFiber(s);
    long before = f.allocCounter.get();
    Object ret = mEq.invoke(einst, f, str(x, "needle"), str(x, "needle"));
    check("exec-eq-hit-ret", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-eq-hit-true", f.r[0] == x.trueCon, "" + f.r[0]);
    check("exec-eq-hit-nocharge", before == f.allocCounter.get());
    f = freshFiber(s);
    ret = mEq.invoke(einst, f, str(x, "needle"), str(x, "needy"));
    check("exec-eq-miss-ret", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-eq-miss-false", f.r[0] == x.falseCon);
    // Fuel exhaustion mid-walk falls through with the suffix pair published.
    f = freshFiber(s);
    f.fuel = 2;
    Object xsFull = str(x, "abcdef");
    Object ysFull = str(x, "abcdef");
    ret = mEq.invoke(einst, f, xsFull, ysFull);
    check("exec-eq-advanced-ret", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-eq-advanced-published",
        f.r[0] != xsFull && f.r[1] != ysFull
            && "cdef".equals(safeRead(f.r[0], x)) && "cdef".equals(safeRead(f.r[1], x)),
        "r0=" + safeRead(f.r[0], x));
    // The STG body would resume at the published pair: full fuel completes True.
    Fiber f2 = freshFiber(s);
    int st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f2, f.r[0], f.r[1],
        x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
    check("exec-eq-resume", st == DONE && f2.r[0] == x.trueCon, "st=" + st);
    // ---- reverse preamble through the generated probe.
    Built rb = buildProbes(modDoc(UNIT, LIST_MODULE, false, false, false),
        List.of(new Probe("probeReverse", LIST_MODULE, "reverse", reverseClosure(),
            REVERSE_DESC, true)));
    Map<String, Integer> rcons = (Map<String, Integer>) CONS_F.get(rb.cg);
    Map<String, Integer> rstatics = (Map<String, Integer>) STATICS_F.get(rb.cg);
    Info[] rconsArr = new Info[rcons.size()];
    rconsArr[rcons.get(ctorKey(UNIT, TYPES_MODULE, ":"))] = x.infoCons;
    rconsArr[rcons.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.infoNil;
    Object[] rstaticsArr = new Object[rstatics.size()];
    rstaticsArr[rstatics.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.nilCon;
    Class<?> rcls =
        new DefLoader().define(rb.internalName.replace('/', '.'), rb.bytes);
    java.lang.reflect.Constructor<?> rctor =
        rcls.getDeclaredConstructor(Info[].class, Object[].class);
    Object rinst = rctor.newInstance((Object) rconsArr, (Object) rstaticsArr);
    Method mRev = rinst.getClass().getMethod("probeReverse", Fiber.class, Object.class);
    f = freshFiber(s);
    before = f.allocCounter.get();
    ret = mRev.invoke(rinst, f, str(x, "abc"));
    check("exec-rev-hit-ret", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-rev-hit", "cba".equals(safeRead(f.r[0], x)),
        "" + safeRead(f.r[0], x));
    check("exec-rev-hit-charge",
        before - f.allocCounter.get() == 3L * x.infoCons.chargeBytes);
    f = freshFiber(s);
    Thunk lazyTail = freshThunk("w34g-exec-tail");
    ret = mRev.invoke(rinst, f,
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), lazyTail));
    check("exec-rev-fallback-ret", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-rev-fallback-unforced",
        "sentinel-r0".equals(f.r[0]) && lazyTail.stateAcquire() == Thunk.UNEVALUATED);
    // ---- take preamble through the generated probe.
    Built tb = buildProbes(modDoc(UNIT, LIST_MODULE, false, false, false),
        List.of(new Probe("probeTake", LIST_MODULE, "$wunsafeTake", takeClosure(),
            TAKE_DESC, true)));
    Map<String, Integer> tcons = (Map<String, Integer>) CONS_F.get(tb.cg);
    Map<String, Integer> tstatics = (Map<String, Integer>) STATICS_F.get(tb.cg);
    Info[] tconsArr = new Info[tcons.size()];
    tconsArr[tcons.get(ctorKey(UNIT, TYPES_MODULE, ":"))] = x.infoCons;
    tconsArr[tcons.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.infoNil;
    Object[] tstaticsArr = new Object[tstatics.size()];
    tstaticsArr[tstatics.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.nilCon;
    Class<?> tcls =
        new DefLoader().define(tb.internalName.replace('/', '.'), tb.bytes);
    java.lang.reflect.Constructor<?> tctor =
        tcls.getDeclaredConstructor(Info[].class, Object[].class);
    Object tinst = tctor.newInstance((Object) tconsArr, (Object) tstaticsArr);
    Method mTake = tinst.getClass().getMethod("probeTake", Fiber.class, long.class,
        Object.class);
    f = freshFiber(s);
    ret = mTake.invoke(tinst, f, 3L, str(x, "abcdef"));
    check("exec-take-hit-ret", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-take-hit", "abc".equals(safeRead(f.r[0], x)),
        "" + safeRead(f.r[0], x));
    f = freshFiber(s);
    Thunk takeTail = freshThunk("w34g-exec-taketale");
    ret = mTake.invoke(tinst, f, 3L,
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), takeTail));
    check("exec-take-fallback-ret", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-take-fallback-unforced",
        "sentinel-r0".equals(f.r[0]) && takeTail.stateAcquire() == Thunk.UNEVALUATED);
  }

  // ---------------------------------------------------------- direct RTS tests

  static void directEqString() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    LinkerCondyBootstrap.resetForTest();
    try {
      // Null guards refuse without touching anything (no NPE).
      check("eq-null-fiber",
          ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(null, x.nilCon, x.nilCon,
              x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar)
              == NO_PROGRESS);
      Fiber f = freshFiber(s);
      check("eq-null-xs",
          ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, null, x.nilCon, x.infoCons,
              x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar)
              == NO_PROGRESS
              && "sentinel-r0".equals(f.r[0]));
      check("eq-null-ys",
          ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "a"), null,
              x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar)
              == NO_PROGRESS
              && "sentinel-r0".equals(f.r[0]));
      check("eq-null-infos",
          ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, x.nilCon, x.nilCon, null,
              x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar)
              == NO_PROGRESS
              && ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, x.nilCon, x.nilCon,
                  x.infoCons, null, x.nilCon, x.trueCon, x.falseCon, x.infoChar)
                  == NO_PROGRESS
              && ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, x.nilCon, x.nilCon,
                  x.infoCons, x.infoNil, null, x.trueCon, x.falseCon, x.infoChar)
                  == NO_PROGRESS
              && ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, x.nilCon, x.nilCon,
                  x.infoCons, x.infoNil, x.nilCon, null, x.falseCon, x.infoChar)
                  == NO_PROGRESS
              && ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, x.nilCon, x.nilCon,
                  x.infoCons, x.infoNil, x.nilCon, x.trueCon, null, x.infoChar)
                  == NO_PROGRESS
              && "sentinel-r0".equals(f.r[0]));
      // Null Char descriptor fails closed until some link publishes C#.
      f = freshFiber(s);
      check("eq-char-unpublished",
          ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "a"), str(x, "a"),
              x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, null)
              == NO_PROGRESS
              && "sentinel-r0".equals(f.r[0]));
      // Safe-point guard: no fuel refuses into STG.
      f = freshFiber(s);
      f.fuel = 0;
      check("eq-no-fuel",
          ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "a"), str(x, "a"),
              x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar)
              == NO_PROGRESS
              && "sentinel-r0".equals(f.r[0]) && f.fuel == 0);
      // Empty / empty is True; empty / cons and cons / empty are False.
      f = freshFiber(s);
      long before = f.allocCounter.get();
      int st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, x.nilCon, x.nilCon,
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-empty", st == DONE && f.r[0] == x.trueCon && f.fuel == 100000L
          && before == f.allocCounter.get(), "st=" + st);
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, x.nilCon, str(x, "a"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-nil-cons", st == DONE && f.r[0] == x.falseCon, "st=" + st);
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "a"), x.nilCon,
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-cons-nil", st == DONE && f.r[0] == x.falseCon, "st=" + st);
      // Equal strings of every shape: True with exact fuel, zero allocation.
      f = freshFiber(s);
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "needle"),
          str(x, "needle"), x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon,
          x.infoChar);
      check("eq-equal", st == DONE && f.r[0] == x.trueCon && f.fuel == 100000L - 6
          && before == f.allocCounter.get(), "st=" + st + " fuel=" + f.fuel);
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, ""), str(x, ""),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-both-empty-str", st == DONE && f.r[0] == x.trueCon, "st=" + st);
      // Unicode payloads compare by exact word (multi-byte Char is one C# box).
      String uni = "λ→_json:";
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, uni), str(x, uni),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-unicode", st == DONE && f.r[0] == x.trueCon, "st=" + st);
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, uni),
          str(x, "λ→_json;"), x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon,
          x.infoChar);
      check("eq-unicode-miss", st == DONE && f.r[0] == x.falseCon, "st=" + st);
      // Mismatches: first/middle/last character and strict prefixes.
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "xbc"),
          str(x, "abc"), x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon,
          x.infoChar);
      check("eq-miss-first", st == DONE && f.r[0] == x.falseCon, "st=" + st);
      f = freshFiber(s);
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "axc"),
          str(x, "abc"), x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon,
          x.infoChar);
      check("eq-miss-mid", st == DONE && f.r[0] == x.falseCon
          && before == f.allocCounter.get(), "st=" + st);
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "abx"),
          str(x, "abc"), x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon,
          x.infoChar);
      check("eq-miss-last", st == DONE && f.r[0] == x.falseCon, "st=" + st);
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "abc"),
          str(x, "abcd"), x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon,
          x.infoChar);
      check("eq-prefix-short", st == DONE && f.r[0] == x.falseCon, "st=" + st);
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "abcd"),
          str(x, "abc"), x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon,
          x.infoChar);
      check("eq-prefix-long", st == DONE && f.r[0] == x.falseCon, "st=" + st);
      // Mismatch never touches the tails: raising tails stay unevaluated.
      f = freshFiber(s);
      Thunk raiseX = raisingThunk("w34g-eq-raisex");
      Thunk raiseY = raisingThunk("w34g-eq-raisey");
      Object missX = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), raiseX);
      Object missY = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'b'), raiseY);
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, missX, missY, x.infoCons,
          x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-miss-lazy-tail", st == DONE && f.r[0] == x.falseCon,
          "st=" + st);
      // Indirections on spines and heads unwrap transparently (bounded, 64 hops).
      f = freshFiber(s);
      Object indXs = publishedValue(new Con.R2(x.infoCons,
          publishedValue(new Con.W1(x.infoChar, (long) 'q')),
          publishedValue(str(x, "rs"))));
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, indXs, str(x, "qrs"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-indirections", st == DONE && f.r[0] == x.trueCon && f.fuel == 100000L - 3
          && before == f.allocCounter.get(), "st=" + st);
      // Unevaluated spine heads are never forced: NO_PROGRESS at once, still lazy.
      f = freshFiber(s);
      Thunk head = freshThunk("w34g-eq-head");
      Object stuckHead =
          new Con.R2(x.infoCons, head, new Con.R2(x.infoCons,
              new Con.W1(x.infoChar, (long) ','), x.nilCon));
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, stuckHead, str(x, "1,"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-thunk-head", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
          && head.stateAcquire() == Thunk.UNEVALUATED
          && before == f.allocCounter.get() && f.fuel == 100000L, "st=" + st);
      // Unevaluated head behind one proven pair: ADVANCED at that exact pair.
      f = freshFiber(s);
      Thunk head1 = freshThunk("w34g-eq-head1");
      Object pair1x = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'),
          new Con.R2(x.infoCons, head1, x.nilCon));
      Object pair1y = str(x, "ab");
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, pair1x, pair1y, x.infoCons,
          x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-head-stuck-second", st == ADVANCED
          && ((Con.R2) f.r[0]).r0 == head1 && "b".equals(safeRead(f.r[1], x))
          && head1.stateAcquire() == Thunk.UNEVALUATED && f.fuel == 100000L - 1,
          "st=" + st + " fuel=" + f.fuel);
      // Unevaluated spine tails: ADVANCED with the original tail cells.
      f = freshFiber(s);
      Thunk tailX = freshThunk("w34g-eq-tailx");
      Object stuckX = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), tailX);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, stuckX, str(x, "ab"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-tail-thunk", st == ADVANCED && f.r[0] == tailX
          && tailX.stateAcquire() == Thunk.UNEVALUATED, "st=" + st);
      // Foreign (non-Char) evaluated heads refuse even under equal words.
      f = freshFiber(s);
      Object intHead = new Con.R2(x.infoCons, new Con.W1(x.infoInt, 97L),
          new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) ','), x.nilCon));
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, intHead, str(x, "a,"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-int-head", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
          "st=" + st);
      // An explicitly wrong Char descriptor also refuses.
      f = freshFiber(s);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "a"), str(x, "a"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoInt);
      check("eq-wrong-char-info", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
          "st=" + st);
      // Raising heads: opaque stop, never entered (no exception escapes).
      f = freshFiber(s);
      Thunk raisingHead = raisingThunk("w34g-eq-rhead");
      Object stuckR = new Con.R2(x.infoCons, raisingHead, x.nilCon);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, stuckR, str(x, "a"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-head-raising", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
          "st=" + st);
      // Suspended (ApStack) heads: same opaque stop.
      f = freshFiber(s);
      Thunk suspHead = suspendedThunk("w34g-eq-shead");
      Object stuckS = new Con.R2(x.infoCons, suspHead, x.nilCon);
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, stuckS, str(x, "a"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-head-suspended", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
          "st=" + st);
      // Raising head behind one proven pair: ADVANCED at that pair.
      f = freshFiber(s);
      Thunk raising1 = raisingThunk("w34g-eq-rhead1");
      Object pair2x = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'),
          new Con.R2(x.infoCons, raising1, x.nilCon));
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, pair2x, str(x, "ab"),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-head-raising-second", st == ADVANCED
          && ((Con.R2) f.r[0]).r0 == raising1, "st=" + st);
      // A 200-cell evaluated run exercises the chunked fast path end to end.
      StringBuilder sb = new StringBuilder();
      for (int i = 0; i < 200; i++) {
        sb.append((char) ('a' + (i % 26)));
      }
      String big = sb.toString();
      f = freshFiber(s);
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, big), str(x, big),
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-long-chunked", st == DONE && f.r[0] == x.trueCon
          && f.fuel == 100000L - 200 && before == f.allocCounter.get(),
          "st=" + st + " fuel=" + f.fuel);
      // Fuel exhaustion mid-walk: ADVANCED with the remaining pair, then resume.
      f = freshFiber(s);
      f.fuel = 3;
      Object xs3 = str(x, "abcdef");
      Object ys3 = str(x, "abcdef");
      st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, xs3, ys3, x.infoCons,
          x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-fuel-advanced", st == ADVANCED
          && "def".equals(safeRead(f.r[0], x)) && "def".equals(safeRead(f.r[1], x)),
          "st=" + st);
      Fiber resume = freshFiber(s);
      int rst = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(resume, f.r[0], f.r[1],
          x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, x.infoChar);
      check("eq-fuel-resume", rst == DONE && resume.r[0] == x.trueCon, "st=" + rst);
      // Link-canonical C# fallback: null descriptor fires once published.
      LinkerCondyBootstrap.resetForTest();
      try {
        f = freshFiber(s);
        before = f.allocCounter.get();
        st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "ab"), str(x, "ab"),
            x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, null);
        check("eq-fallback-unpublished", st == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && before == f.allocCounter.get(),
            "st=" + st);
        LinkerCondyBootstrap.publishInfo(
            ConcSyncIntrinsic.conKey(UNIT, TYPES_MODULE, "C#"), x.infoChar);
        f = freshFiber(s);
        st = ghcjvm.rts.ThreadObserveOps.eqStringEvaluated(f, str(x, "ab"), str(x, "ac"),
            x.infoCons, x.infoNil, x.nilCon, x.trueCon, x.falseCon, null);
        check("eq-fallback-published", st == DONE && f.r[0] == x.falseCon
            && f.fuel == 100000L - 1, "st=" + st);
      } finally {
        LinkerCondyBootstrap.resetForTest();
      }
    } finally {
      LinkerCondyBootstrap.resetForTest();
    }
  }

  static void directReverse() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // Null guards refuse without touching anything.
    check("rev-null-fiber",
        ghcjvm.rts.ThreadObserveOps.reverseEvaluated(null, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS);
    Fiber f = freshFiber(s);
    check("rev-null-xs",
        ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, null, x.infoCons, x.infoNil,
            x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    check("rev-null-infos",
        ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, x.nilCon, null, x.infoNil,
            x.nilCon)
            == NO_PROGRESS
            && ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, x.nilCon, x.infoCons,
                null, x.nilCon)
                == NO_PROGRESS
            && ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, x.nilCon, x.infoCons,
                x.infoNil, null)
                == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    // Guards: allocation limits and safe points refuse into STG.
    f = freshFiber(s);
    f.allocLimitEnabled = true;
    check("rev-alloc-limit",
        ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, str(x, "abc"), x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    f = freshFiber(s);
    f.fuel = 0;
    check("rev-no-fuel",
        ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, str(x, "abc"), x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && f.fuel == 0);
    // [] reverses to [] with zero allocation.
    f = freshFiber(s);
    long before = f.allocCounter.get();
    int st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, x.nilCon, x.infoCons,
        x.infoNil, x.nilCon);
    check("rev-empty", st == DONE && f.r[0] == x.nilCon && f.fuel == 100000L - 1
        && before == f.allocCounter.get(), "st=" + st);
    // Short spines reverse with exact charge and shared head references.
    f = freshFiber(s);
    before = f.allocCounter.get();
    Object abc = str(x, "abc");
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, abc, x.infoCons, x.infoNil,
        x.nilCon);
    check("rev-abc", st == DONE && "cba".equals(safeRead(f.r[0], x))
        && before - f.allocCounter.get() == 3L * x.infoCons.chargeBytes
        && f.fuel == 100000L - 3, "st=" + st);
    // parseString-shaped accumulator: quote-heavy content round-trips.
    f = freshFiber(s);
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, str(x, "}{,:\""),
        x.infoCons, x.infoNil, x.nilCon);
    check("rev-punct", st == DONE && "\":,{}".equals(safeRead(f.r[0], x)),
        "got=" + safeRead(f.r[0], x));
    // Heads are never inspected: an unevaluated head is shared, still lazy.
    f = freshFiber(s);
    Thunk lazyHead = freshThunk("w34g-rev-head");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f,
        new Con.R2(x.infoCons, lazyHead, x.nilCon), x.infoCons, x.infoNil, x.nilCon);
    check("rev-lazy-head", st == DONE && ((Con.R2) f.r[0]).r0 == lazyHead
        && lazyHead.stateAcquire() == Thunk.UNEVALUATED
        && before - f.allocCounter.get() == x.infoCons.chargeBytes, "st=" + st);
    // Indirection links in the spine unwrap transparently.
    f = freshFiber(s);
    Object indSpine = publishedValue(new Con.R2(x.infoCons,
        new Con.W1(x.infoChar, (long) 'x'),
        publishedValue(new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'y'),
            x.nilCon))));
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, indSpine, x.infoCons,
        x.infoNil, x.nilCon);
    check("rev-indirections", st == DONE && "yx".equals(safeRead(f.r[0], x)),
        "st=" + st + " got=" + safeRead(f.r[0], x));
    // A 256-cell spine is the bound: DONE with exact charge.
    f = freshFiber(s);
    Object xs256 = x.nilCon;
    for (int i = 0; i < 256; i++) {
      xs256 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) ('a' + (i % 26))),
          xs256);
    }
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, xs256, x.infoCons, x.infoNil,
        x.nilCon);
    StringBuilder expect256 = new StringBuilder();
    for (int i = 0; i < 256; i++) {
      expect256.append((char) ('a' + (i % 26)));
    }
    check("rev-256", st == DONE && f.fuel == 100000L - 256
        && expect256.toString().equals(safeRead(f.r[0], x))
        && before - f.allocCounter.get() == 256L * x.infoCons.chargeBytes, "st=" + st);
    // A 257-cell spine falls back with zero allocation and untouched registers.
    f = freshFiber(s);
    Object xs257 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'z'), xs256);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, xs257, x.infoCons, x.infoNil,
        x.nilCon);
    check("rev-257-fallback", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && before == f.allocCounter.get() && f.fuel == 100000L, "st=" + st);
    // Lazy tails, raising cells, and foreign cells refuse without forcing.
    f = freshFiber(s);
    Thunk lazyTail = freshThunk("w34g-rev-tail");
    Object partial = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), lazyTail);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, partial, x.infoCons, x.infoNil,
        x.nilCon);
    check("rev-lazy-tail", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && lazyTail.stateAcquire() == Thunk.UNEVALUATED
        && before == f.allocCounter.get(), "st=" + st);
    f = freshFiber(s);
    Thunk raisingTail = raisingThunk("w34g-rev-rtail");
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f,
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), raisingTail),
        x.infoCons, x.infoNil, x.nilCon);
    check("rev-raising-tail", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
        "st=" + st);
    f = freshFiber(s);
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f,
        new Con.W1(x.infoChar, (long) 'q'), x.infoCons, x.infoNil, x.nilCon);
    check("rev-noncons", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]), "st=" + st);
    // Fuel edges: k cells need fuel >= k (checked before allocating anything).
    f = freshFiber(s);
    f.fuel = 3;
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, str(x, "abc"), x.infoCons,
        x.infoNil, x.nilCon);
    check("rev-fuel-exact", st == DONE && f.fuel == 0
        && before - f.allocCounter.get() == 3L * x.infoCons.chargeBytes, "st=" + st);
    f = freshFiber(s);
    f.fuel = 2;
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverseEvaluated(f, str(x, "abc"), x.infoCons,
        x.infoNil, x.nilCon);
    check("rev-fuel-short", st == NO_PROGRESS && f.fuel == 2
        && "sentinel-r0".equals(f.r[0]) && before == f.allocCounter.get(), "st=" + st);
  }

  static void directReverse1() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    check("rev1-null-fiber",
        ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(null, x.nilCon, x.nilCon,
            x.infoCons, x.infoNil, x.nilCon)
            == NO_PROGRESS);
    Fiber f = freshFiber(s);
    check("rev1-null-args",
        ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, null, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, x.nilCon, null,
                x.infoCons, x.infoNil, x.nilCon)
                == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    f = freshFiber(s);
    f.allocLimitEnabled = true;
    check("rev1-alloc-limit",
        ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, str(x, "ab"), str(x, "c"),
            x.infoCons, x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    // Empty spine with an evaluated accumulator: identity of the accumulator.
    f = freshFiber(s);
    long before = f.allocCounter.get();
    Object acc = str(x, "[]");
    int st = ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, x.nilCon, acc,
        x.infoCons, x.infoNil, x.nilCon);
    check("rev1-empty", st == DONE && f.r[0] == acc && f.fuel == 100000L - 1
        && before == f.allocCounter.get(), "st=" + st);
    // Empty spine with a lazy accumulator: STG must enter acc on the stack.
    f = freshFiber(s);
    Thunk lazyAcc = freshThunk("w34g-rev1-acc");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, x.nilCon, lazyAcc,
        x.infoCons, x.infoNil, x.nilCon);
    check("rev1-empty-lazy-acc", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && lazyAcc.stateAcquire() == Thunk.UNEVALUATED
        && before == f.allocCounter.get(), "st=" + st);
    // Non-empty spine shares the (possibly lazy) accumulator tail by reference.
    f = freshFiber(s);
    Thunk accTail = freshThunk("w34g-rev1-tail");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, str(x, "ab"), accTail,
        x.infoCons, x.infoNil, x.nilCon);
    check("rev1-lazy-acc-shared",
        st == DONE && accTail.stateAcquire() == Thunk.UNEVALUATED
            && lastTail(f.r[0], x) == accTail
            && before - f.allocCounter.get() == 2L * x.infoCons.chargeBytes
            && f.fuel == 100000L - 2,
        "st=" + st);
    // Content check with an evaluated accumulator tail.
    f = freshFiber(s);
    st = ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, str(x, "ab"), str(x, "cd"),
        x.infoCons, x.infoNil, x.nilCon);
    check("rev1-content", st == DONE && "bacd".equals(safeRead(f.r[0], x)),
        "st=" + st + " got=" + safeRead(f.r[0], x));
    // Lazy spine tails and over-long spines refuse cleanly.
    f = freshFiber(s);
    Thunk lazyTail = freshThunk("w34g-rev1-tail");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f,
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), lazyTail),
        str(x, "z"), x.infoCons, x.infoNil, x.nilCon);
    check("rev1-lazy-tail", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && lazyTail.stateAcquire() == Thunk.UNEVALUATED
        && before == f.allocCounter.get(), "st=" + st);
    f = freshFiber(s);
    Object xs257 = x.nilCon;
    for (int i = 0; i < 257; i++) {
      xs257 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), xs257);
    }
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.reverse1Evaluated(f, xs257, str(x, "z"),
        x.infoCons, x.infoNil, x.nilCon);
    check("rev1-257-fallback", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && before == f.allocCounter.get(), "st=" + st);
  }

  static void directTake() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // Null guards refuse without touching anything.
    check("take-null-fiber",
        ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(null, 1L, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS);
    Fiber f = freshFiber(s);
    check("take-null-xs",
        ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 1L, null, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    check("take-null-infos",
        ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 1L, x.nilCon, null, x.infoNil,
            x.nilCon)
            == NO_PROGRESS
            && ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 1L, x.nilCon,
                x.infoCons, null, x.nilCon)
                == NO_PROGRESS
            && ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 1L, x.nilCon,
                x.infoCons, x.infoNil, null)
                == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    // Guards: allocation limits and safe points refuse into STG.
    f = freshFiber(s);
    f.allocLimitEnabled = true;
    check("take-alloc-limit",
        ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L, str(x, "abcdef"),
            x.infoCons, x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    f = freshFiber(s);
    f.fuel = 0;
    check("take-no-fuel",
        ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L, str(x, "abcdef"),
            x.infoCons, x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && f.fuel == 0);
    // n <= 0 publishes [] WITHOUT inspecting xs (even a bottom spine is untouched).
    f = freshFiber(s);
    Thunk bottom = freshThunk("w34g-take-bottom");
    long before = f.allocCounter.get();
    int st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 0L, bottom, x.infoCons,
        x.infoNil, x.nilCon);
    check("take-zero-bottom", st == DONE && f.r[0] == x.nilCon
        && bottom.stateAcquire() == Thunk.UNEVALUATED && f.fuel == 100000L - 1
        && before == f.allocCounter.get(), "st=" + st);
    f = freshFiber(s);
    Thunk negSpine = freshThunk("w34g-take-neg");
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, -5L, negSpine, x.infoCons,
        x.infoNil, x.nilCon);
    check("take-negative-bottom", st == DONE && f.r[0] == x.nilCon
        && negSpine.stateAcquire() == Thunk.UNEVALUATED, "st=" + st);
    // take 1 / take 3 copy exact prefixes with exact charge and fuel.
    f = freshFiber(s);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 1L, str(x, "abcdef"),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-1", st == DONE && "a".equals(safeRead(f.r[0], x))
        && before - f.allocCounter.get() == x.infoCons.chargeBytes
        && f.fuel == 100000L - 1, "st=" + st);
    f = freshFiber(s);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L, str(x, "abcdef"),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-3", st == DONE && "abc".equals(safeRead(f.r[0], x))
        && before - f.allocCounter.get() == 3L * x.infoCons.chargeBytes
        && f.fuel == 100000L - 3, "st=" + st);
    // n > length returns the whole spine; n == 0 on [] is [] with zero charge.
    f = freshFiber(s);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 25L, str(x, "needle:"),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-longer-than-spine", st == DONE && "needle:".equals(safeRead(f.r[0], x))
        && before - f.allocCounter.get() == 7L * x.infoCons.chargeBytes
        && f.fuel == 100000L - 7, "st=" + st);
    f = freshFiber(s);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 5L, x.nilCon, x.infoCons,
        x.infoNil, x.nilCon);
    check("take-empty", st == DONE && f.r[0] == x.nilCon && f.fuel == 100000L - 1
        && before == f.allocCounter.get(), "st=" + st);
    // n == 64 is the bound: DONE with exact charge; n == 65 falls back.
    StringBuilder sb64 = new StringBuilder();
    for (int i = 0; i < 80; i++) {
      sb64.append((char) ('a' + (i % 26)));
    }
    String long80 = sb64.toString();
    f = freshFiber(s);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 64L, str(x, long80),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-64", st == DONE && long80.substring(0, 64).equals(safeRead(f.r[0], x))
        && before - f.allocCounter.get() == 64L * x.infoCons.chargeBytes
        && f.fuel == 100000L - 64, "st=" + st);
    f = freshFiber(s);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 65L, str(x, long80),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-65-fallback", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && before == f.allocCounter.get() && f.fuel == 100000L, "st=" + st);
    // Lazy tails inside the prefix refuse BEFORE allocating anything.
    f = freshFiber(s);
    Thunk lazyTail = freshThunk("w34g-take-tail");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L,
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), lazyTail),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-lazy-tail", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && lazyTail.stateAcquire() == Thunk.UNEVALUATED
        && before == f.allocCounter.get() && f.fuel == 100000L, "st=" + st);
    // Raising cells and foreign cells in the prefix refuse without forcing.
    f = freshFiber(s);
    Thunk raising = raisingThunk("w34g-take-rtail");
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L,
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), raising),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-raising-tail", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
        "st=" + st);
    f = freshFiber(s);
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L,
        new Con.W1(x.infoChar, (long) 'q'), x.infoCons, x.infoNil, x.nilCon);
    check("take-noncons", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]), "st=" + st);
    // Heads are shared, never inspected: thunk heads survive in the prefix.
    f = freshFiber(s);
    Thunk lazyHead = freshThunk("w34g-take-head");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 2L,
        new Con.R2(x.infoCons, lazyHead,
            new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'b'), x.nilCon)),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-lazy-head", st == DONE && ((Con.R2) f.r[0]).r0 == lazyHead
        && lazyHead.stateAcquire() == Thunk.UNEVALUATED
        && before - f.allocCounter.get() == 2L * x.infoCons.chargeBytes, "st=" + st);
    // Fuel edges: k cells need fuel >= k (checked before allocating anything).
    f = freshFiber(s);
    f.fuel = 3;
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L, str(x, "abcdef"),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-fuel-exact", st == DONE && f.fuel == 0
        && before - f.allocCounter.get() == 3L * x.infoCons.chargeBytes, "st=" + st);
    f = freshFiber(s);
    f.fuel = 2;
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.unsafeTakeEvaluated(f, 3L, str(x, "abcdef"),
        x.infoCons, x.infoNil, x.nilCon);
    check("take-fuel-short", st == NO_PROGRESS && f.fuel == 2
        && "sentinel-r0".equals(f.r[0]) && before == f.allocCounter.get(), "st=" + st);
  }

  /** The final tail of a spine (reference-shared, never entered). */
  private static Object lastTail(Object list, Rt x) {
    Object cur = list;
    for (int guard = 0; guard < 1000; guard++) {
      if (!(cur instanceof Con.R2 c) || c.info != x.infoCons) {
        throw new AssertionError("lastTail: non-cons cell");
      }
      Object tail = c.r1;
      if (tail == x.nilCon || !(tail instanceof Con.R2)) {
        return tail;
      }
      cur = tail;
    }
    throw new AssertionError("lastTail: overlong spine");
  }

  // ------------------------------------------------------------------ main

  public static int run() throws Exception {
    FAILURES.clear();
    checks = 0;
    System.out.println("info fastRuntime=" + Boolean.getBoolean("ghcjvm.fastRuntime"));
    emission();
    delegation();
    loaderAcceptance();
    realDocs();
    execution();
    directEqString();
    directReverse();
    directReverse1();
    directTake();
    System.out.println("wave34glistintrinsicscheck-checks " + checks);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL wave34g-harness: " + e);
      e.printStackTrace(System.out);
      System.exit(1);
      return;
    }
    if (failures != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static long countAllObserveInvokes(ClassModel cm, String methodName) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/ThreadObserveOps")) {
          n++;
        }
      }
    }
    return n;
  }
}
