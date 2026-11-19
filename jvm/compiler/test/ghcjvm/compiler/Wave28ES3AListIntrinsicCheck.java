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
import ghcjvm.rts.LinkerCondyBootstrap;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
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
 * Wave 28E Stage-3A checks: evaluated-spine fast paths for {@code
 * GHC.Internal.Base.++} and {@code GHC.Internal.List.$wspan} ({@code isDigit}).
 *
 * <p>Covers: (A) synthetic emission probes (exact JSTG formal/result shapes per lane,
 * refusals on arity/rep/free/name/module/constructor surprises, delegation through the
 * production {@code ConcSyncIntrinsic} entry, and exactly one allowlisted {@code
 * ThreadObserveOps} call per hit lane); (B) the real frontend docs ({@code
 * GHC.Internal.Base.jstg.json} and {@code GHC.Internal.List.jstg.json} compiled with
 * {@code Main} and verified with {@code Loader}): every emitted class verifies, and the
 * worker methods reference {@code ThreadObserveOps.appendEvaluated} (Base, {@code ++})
 * and {@code ThreadObserveOps.wspanEvaluated} (List, {@code $wspan}); (C) execution of
 * both preambles through generated probe classes (DONE returns {@code RETURN} with
 * registers published, NO_PROGRESS falls through with registers untouched); (D) direct
 * {@code ThreadObserveOps} unit/end-to-end execution (identity reuse with zero charge,
 * exact charges and fuel debits, 65-cell refusals, lazy tails never forced, non-{@code
 * isDigit} and non-{@code Char} refusals, and the link-canonical {@code C#} fallback).
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave28ES3AListIntrinsicCheck}.
 */
public final class Wave28ES3AListIntrinsicCheck {
  private Wave28ES3AListIntrinsicCheck() {}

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
    return new Ident("s3a-" + name, "value", null, null, "v", name, null, ord);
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

  private static Doc modDoc(String unit, String module, boolean withChar) {
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    putCtor(ctors, unit, TYPES_MODULE, ":", 2, 2, List.of(Rep.LIFTED, Rep.LIFTED));
    putCtor(ctors, unit, TYPES_MODULE, "[]", 1, 0, List.of());
    if (withChar) {
      putCtor(ctors, unit, TYPES_MODULE, "C#", 1, 1, List.of(Rep.WORD));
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

  private static Closure appendClosure() {
    return closure(
        List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
        List.of());
  }

  private static Closure wspanClosure() {
    return closure(
        List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)),
        List.of(Rep.LIFTED, Rep.LIFTED), List.of());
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

  private static final MethodTypeDesc APPEND_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
  private static final MethodTypeDesc WSPAN_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_Object);

  private static List<Probe> appendProbes() {
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeAppend", BASE_MODULE, "++", appendClosure(), APPEND_DESC,
        true));
    out.add(new Probe("negAppendArity", BASE_MODULE, "++",
        closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.LIFTED), List.of()),
        APPEND_DESC, false));
    out.add(new Probe("negAppendIntArg", BASE_MODULE, "++",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.INT)), List.of(Rep.LIFTED),
            List.of()),
        APPEND_DESC, false));
    out.add(new Probe("negAppendIntRes", BASE_MODULE, "++",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.INT),
            List.of()),
        APPEND_DESC, false));
    out.add(new Probe("negAppendFree", BASE_MODULE, "++",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of(localIdent("cap", 9))),
        APPEND_DESC, false));
    out.add(new Probe("negAppendUnknown", BASE_MODULE, "concat", appendClosure(),
        APPEND_DESC, false));
    return out;
  }

  private static List<Probe> wspanProbes() {
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeWspan", LIST_MODULE, "$wspan", wspanClosure(), WSPAN_DESC,
        true));
    out.add(new Probe("negWspanArity", LIST_MODULE, "$wspan",
        closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.LIFTED, Rep.LIFTED),
            List.of()),
        WSPAN_DESC, false));
    out.add(new Probe("negWspanIntArg", LIST_MODULE, "$wspan",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.INT)),
            List.of(Rep.LIFTED, Rep.LIFTED), List.of()),
        WSPAN_DESC, false));
    out.add(new Probe("negWspanSingleRes", LIST_MODULE, "$wspan",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of()),
        WSPAN_DESC, false));
    out.add(new Probe("negWspanFree", LIST_MODULE, "$wspan",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)),
            List.of(Rep.LIFTED, Rep.LIFTED), List.of(localIdent("cap", 9))),
        WSPAN_DESC, false));
    out.add(new Probe("negWspanUnknown", LIST_MODULE, "$wspan2", wspanClosure(),
        WSPAN_DESC, false));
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
                  // Extend Code so the real Loader.check gate runs its full
                  // confinement + verification pass on these exact bytes.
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

  static void emission() {
    // APPEND on the Base module (the real doc carries (:) and []; C# is irrelevant).
    List<Probe> aProbes = appendProbes();
    Built aFull = buildProbes(modDoc(UNIT, BASE_MODULE, false), aProbes);
    for (Probe p : aProbes) {
      Boolean got = aFull.outcomes.get(p.method);
      check("emit-" + p.method, got != null && got == p.expect, "got=" + got);
    }
    ClassModel aCm = ClassFile.of().parse(aFull.bytes);
    check("bytecode-append-hit",
        countInvokes(aCm, "probeAppend", "appendEvaluated") == 1,
        "invokes=" + countInvokes(aCm, "probeAppend", "appendEvaluated"));
    for (Probe p : aProbes) {
      if (!p.expect) {
        check("bytecode-silent-" + p.method,
            countAllObserveInvokes(aCm, p.method) == 0,
            "emitted=" + countAllObserveInvokes(aCm, p.method));
      }
    }
    // WSPAN on the List module, both with and without a C# entry: the lane emits
    // either way (null Char slot when the doc is silent; the RTS resolves the
    // link-canonical descriptor and fails closed when never linked).
    List<Probe> wProbes = wspanProbes();
    Built wFull = buildProbes(modDoc(UNIT, LIST_MODULE, true), wProbes);
    for (Probe p : wProbes) {
      Boolean got = wFull.outcomes.get(p.method);
      check("emit-" + p.method, got != null && got == p.expect, "got=" + got);
    }
    ClassModel wCm = ClassFile.of().parse(wFull.bytes);
    check("bytecode-wspan-hit",
        countInvokes(wCm, "probeWspan", "wspanEvaluated") == 1,
        "invokes=" + countInvokes(wCm, "probeWspan", "wspanEvaluated"));
    for (Probe p : wProbes) {
      if (!p.expect) {
        check("bytecode-silent-" + p.method,
            countAllObserveInvokes(wCm, p.method) == 0,
            "emitted=" + countAllObserveInvokes(wCm, p.method));
      }
    }
    Built wNoChar = buildProbes(modDoc(UNIT, LIST_MODULE, false),
        List.of(new Probe("probeWspanNoChar", LIST_MODULE, "$wspan", wspanClosure(),
            WSPAN_DESC, true)));
    check("emit-wspan-no-char",
        Boolean.TRUE.equals(wNoChar.outcomes.get("probeWspanNoChar")));
    check("bytecode-wspan-no-char-hit",
        countInvokes(ClassFile.of().parse(wNoChar.bytes), "probeWspanNoChar",
            "wspanEvaluated")
            == 1);
    // A document without (:) refuses both lanes cleanly.
    Built reducedBase = buildProbes(
        new Doc(UNIT, BASE_MODULE, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
            new Interface("0", Map.of())),
        List.of(new Probe("negNoCons", BASE_MODULE, "++", appendClosure(), APPEND_DESC,
            false)));
    check("emit-no-cons-append",
        Boolean.FALSE.equals(reducedBase.outcomes.get("negNoCons")));
    Built reducedList = buildProbes(
        new Doc(UNIT, LIST_MODULE, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
            new Interface("0", Map.of())),
        List.of(new Probe("negNoCons", LIST_MODULE, "$wspan", wspanClosure(),
            WSPAN_DESC, false)));
    check("emit-no-cons-wspan",
        Boolean.FALSE.equals(reducedList.outcomes.get("negNoCons")));
    // A wrong unit refuses before touching constructors.
    Built baseUnit = buildProbes(modDoc("base", BASE_MODULE, false),
        List.of(new Probe("negUnit", BASE_MODULE, "++", appendClosure(), APPEND_DESC,
            false)));
    check("emit-wrong-unit", Boolean.FALSE.equals(baseUnit.outcomes.get("negUnit")));
    // Admission gates on the owning module: "++" is unknown on List, "$wspan" on Base.
    Built aCross = buildProbes(modDoc(UNIT, LIST_MODULE, false),
        List.of(new Probe("negAppendListModule", LIST_MODULE, "++", appendClosure(),
            APPEND_DESC, false)));
    check("emit-neg-append-list-module",
        Boolean.FALSE.equals(aCross.outcomes.get("negAppendListModule")));
    check("bytecode-silent-negAppendListModule",
        countAllObserveInvokes(ClassFile.of().parse(aCross.bytes), "negAppendListModule")
            == 0);
    Built wCross = buildProbes(modDoc(UNIT, BASE_MODULE, false),
        List.of(new Probe("negWspanBaseModule", BASE_MODULE, "$wspan", wspanClosure(),
            WSPAN_DESC, false)));
    check("emit-neg-wspan-base-module",
        Boolean.FALSE.equals(wCross.outcomes.get("negWspanBaseModule")));
    check("bytecode-silent-negWspanBaseModule",
        countAllObserveInvokes(ClassFile.of().parse(wCross.bytes), "negWspanBaseModule")
            == 0);
  }

  static void delegation() {
    // The production call site (ConcSyncIntrinsic, called by Codegen) reaches both
    // new lanes without any Codegen change.
    Doc baseDoc = modDoc(UNIT, BASE_MODULE, false);
    Object bcg = newCodegen(baseDoc);
    byte[] bbytes =
        ClassFile.of()
            .build(
                ClassDesc.ofInternalName("s3a/DelegBaseProbe"),
                clb -> {
                  clb.withFlags(
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withMethodBody("probe", APPEND_DESC, ClassFile.ACC_PUBLIC, cb -> {
                    Object m = newMethod(bcg, cb);
                    for (Binder formal : appendClosure().args()) {
                      bindFormal(m, formal);
                    }
                    boolean ok = emitViaConcSync(
                        bcg, bindKey(UNIT, BASE_MODULE, "++"), appendClosure(), m);
                    check("delegate-append", ok);
                    cb.ldc(FALLBACK_RET);
                    cb.ireturn();
                  });
                });
    check("delegation-base-built", bbytes.length > 0);
    Doc listDoc = modDoc(UNIT, LIST_MODULE, false);
    Object lcg = newCodegen(listDoc);
    byte[] lbytes =
        ClassFile.of()
            .build(
                ClassDesc.ofInternalName("s3a/DelegListProbe"),
                clb -> {
                  clb.withFlags(
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withMethodBody("probe", WSPAN_DESC, ClassFile.ACC_PUBLIC, cb -> {
                    Object m = newMethod(lcg, cb);
                    for (Binder formal : wspanClosure().args()) {
                      bindFormal(m, formal);
                    }
                    boolean ok = emitViaConcSync(
                        lcg, bindKey(UNIT, LIST_MODULE, "$wspan"), wspanClosure(), m);
                    check("delegate-wspan", ok);
                    cb.ldc(FALLBACK_RET);
                    cb.ireturn();
                  });
                });
    check("delegation-list-built", lbytes.length > 0);
  }

  static void loaderAcceptance() {
    Built aFull = buildProbes(modDoc(UNIT, BASE_MODULE, false), appendProbes().stream()
        .filter(p -> p.expect).toList());
    try {
      ghcjvm.rts.Loader.check(aFull.internalName, aFull.internalName, aFull.bytes);
      check("loader-accepts-append-probes", true);
    } catch (ghcjvm.rts.Loader.Rejected e) {
      check("loader-accepts-append-probes", false, e.getMessage());
    }
    String aText = new String(aFull.bytes, StandardCharsets.ISO_8859_1);
    check("loader-no-listops-ref-append", !aText.contains("ghcjvm/rts/ListOps"),
        "bytes name ListOps");
    check("loader-observe-ref-append", aText.contains("ghcjvm/rts/ThreadObserveOps"));
    Built wFull = buildProbes(modDoc(UNIT, LIST_MODULE, false),
        List.of(new Probe("probeWspan", LIST_MODULE, "$wspan", wspanClosure(),
            WSPAN_DESC, true)));
    try {
      ghcjvm.rts.Loader.check(wFull.internalName, wFull.internalName, wFull.bytes);
      check("loader-accepts-wspan-probes", true);
    } catch (ghcjvm.rts.Loader.Rejected e) {
      check("loader-accepts-wspan-probes", false, e.getMessage());
    }
    String wText = new String(wFull.bytes, StandardCharsets.ISO_8859_1);
    check("loader-no-listops-ref-wspan", !wText.contains("ghcjvm/rts/ListOps"),
        "bytes name ListOps");
    check("loader-observe-ref-wspan", wText.contains("ghcjvm/rts/ThreadObserveOps"));
  }

  // ---------------------------------------------------------- real-doc gate

  private static final class RefHits {
    final List<String> append = new ArrayList<>();
    final List<String> appendDirect = new ArrayList<>();
    final List<String> wspan = new ArrayList<>();
    final List<String> wspanDirect = new ArrayList<>();
    long elem;
    long wlen;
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
    Path work = Files.createTempDirectory("s3a-");
    Path outJar = work.resolve("s3a.jar");
    // Explicit docs collide with same-module boot docs (D-121): link the rest of the
    // boot archive through a slim dir of symlinks so Base/List resolve as user docs.
    Path bootSlim = work.resolve("boot-slim");
    Files.createDirectory(bootSlim);
    try (var stream = Files.list(bootDocs)) {
      for (Path p : stream.toList()) {
        String n = p.getFileName().toString();
        if (n.equals("GHC.Internal.Base.jstg.json")
            || n.equals("GHC.Internal.List.jstg.json")) {
          continue;
        }
        // Absolutize: symlink targets resolve relative to the link, not the CWD.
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
            if (rts.equals("appendEvaluated") && internal.contains("Base")) {
              hits.append.add(at);
              if (direct) {
                hits.appendDirect.add(at);
              }
            } else if (rts.equals("wspanEvaluated") && internal.contains("List")) {
              hits.wspan.add(at);
              if (direct) {
                hits.wspanDirect.add(at);
              }
            } else if (rts.equals("elemThreadId") && internal.contains("List")) {
              hits.elem++;
            } else if (rts.equals("wlenAcc") && internal.contains("List")) {
              hits.wlen++;
            }
          }
        }
      }
    }
    System.out.println("info real-classes-verified=" + hits.classes);
    System.out.println("info real-append-refs=" + hits.append);
    System.out.println("info real-wspan-refs=" + hits.wspan);
    check("real-classes-nonempty", hits.classes > 0);
    check("real-append-present", !hits.append.isEmpty(), "" + hits.append);
    check("real-append-direct", !hits.appendDirect.isEmpty(), "" + hits.append);
    check("real-wspan-present", !hits.wspan.isEmpty(), "" + hits.wspan);
    check("real-wspan-direct", !hits.wspanDirect.isEmpty(), "" + hits.wspan);
    // Regression: the W9-2 lanes still fire on the real List module.
    check("real-elem-intact", hits.elem >= 1, "elemThreadId refs=" + hits.elem);
    check("real-wlen-intact", hits.wlen >= 1, "wlenAcc refs=" + hits.wlen);
  }

  // ---------------------------------------------------------- RTS fixtures

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("s3a-thunk entered");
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
    final Pap isDigit;
    final Pap notDigit;

    Rt(Info infoCons, Info infoNil, Object nilCon, Info infoChar, Info infoInt,
        Pap isDigit, Pap notDigit) {
      this.infoCons = infoCons;
      this.infoNil = infoNil;
      this.nilCon = nilCon;
      this.infoChar = infoChar;
      this.infoInt = infoInt;
      this.isDigit = isDigit;
      this.notDigit = notDigit;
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
    ConstBody isDigitCode = new ConstBody("s3a-isDigit");
    Pap isDigit = Pap.ofFunction(Info.blockWithFormal(isDigitCode,
        0, Abi.FUNCTION, "GHC.Internal.Unicode.isDigit", 0, 1, 1, 0, 0));
    ConstBody otherCode = new ConstBody("s3a-other");
    Pap notDigit = Pap.ofFunction(Info.blockWithFormal(otherCode,
        0, Abi.FUNCTION, "GHC.Internal.Classes.$fEqChar_$c==", 0, 2, 2, 0, 0));
    return new Rt(infoCons, infoNil, nilCon, infoChar, infoInt, isDigit, notDigit);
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

  private static int countThunks(Object list, Rt x) {
    int n = 0;
    Object cur = list;
    for (int guard = 0; guard < 1000; guard++) {
      if (cur == x.nilCon) {
        return n;
      }
      if (cur instanceof Thunk) {
        n++;
        return n;
      }
      if (!(cur instanceof Con.R2 c) || c.info != x.infoCons) {
        throw new AssertionError("countThunks: non-cons cell");
      }
      if (c.r0 instanceof Thunk) {
        n++;
      }
      if (c.r1 instanceof Thunk) {
        n++;
        return n;
      }
      cur = c.r1;
    }
    throw new AssertionError("countThunks: overlong spine");
  }

  private static Thunk freshThunk(String tag) {
    return new Thunk(new ConstBody(tag).self);
  }

  private static String charKey() {
    return ConcSyncIntrinsic.conKey(UNIT, TYPES_MODULE, "C#");
  }

  // ---------------------------------------------------------- execution

  /** Status codes of the guarded lanes (mirrors the {@code ListOps} protocol). */
  private static final int NO_PROGRESS = 0;
  private static final int DONE = 2;

  private static final class DefLoader extends ClassLoader {
    DefLoader() {
      super(Wave28ES3AListIntrinsicCheck.class.getClassLoader());
    }

    Class<?> define(String binaryName, byte[] bytes) {
      return super.defineClass(binaryName, bytes, 0, bytes.length);
    }
  }

  @SuppressWarnings("unchecked")
  static void execution() throws Exception {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // ---- append preamble through the generated probe (Base doc, no C# needed).
    Built ab = buildProbes(modDoc(UNIT, BASE_MODULE, false),
        List.of(new Probe("probeAppend", BASE_MODULE, "++", appendClosure(), APPEND_DESC,
            true)));
    Map<String, Integer> acons = (Map<String, Integer>) CONS_F.get(ab.cg);
    Map<String, Integer> astatics = (Map<String, Integer>) STATICS_F.get(ab.cg);
    Info[] aconsArr = new Info[acons.size()];
    aconsArr[acons.get(ctorKey(UNIT, TYPES_MODULE, ":"))] = x.infoCons;
    aconsArr[acons.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.infoNil;
    Object[] astaticsArr = new Object[astatics.size()];
    astaticsArr[astatics.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.nilCon;
    Class<?> acls =
        new DefLoader().define(ab.internalName.replace('/', '.'), ab.bytes);
    java.lang.reflect.Constructor<?> actor =
        acls.getDeclaredConstructor(Info[].class, Object[].class);
    Object ainst = actor.newInstance((Object) aconsArr, (Object) astaticsArr);
    Method mAppend = ainst.getClass().getMethod("probeAppend", Fiber.class, Object.class,
        Object.class);
    Fiber f = freshFiber(s);
    Object xs5 = str(x, "5");
    long before = f.allocCounter.get();
    Object ret = mAppend.invoke(ainst, f, xs5, x.nilCon);
    check("exec-append-identity-ret", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-append-identity-reuse", f.r[0] == xs5);
    check("exec-append-identity-nocharge", before == f.allocCounter.get());
    check("exec-append-identity-fuel", f.fuel == 100000L - 1, "fuel=" + f.fuel);
    f = freshFiber(s);
    Thunk tail = freshThunk("s3a-exec-append-tail");
    before = f.allocCounter.get();
    ret = mAppend.invoke(ainst, f, tail, str(x, "z"));
    check("exec-append-fallback-ret", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-append-fallback-untouched",
        "sentinel-r0".equals(f.r[0]) && before == f.allocCounter.get());
    check("exec-append-fallback-unforced",
        tail.stateAcquire() == Thunk.UNEVALUATED);
    // ---- wspan preamble through the generated probe (List doc with C#).
    Built wb = buildProbes(modDoc(UNIT, LIST_MODULE, true),
        List.of(new Probe("probeWspan", LIST_MODULE, "$wspan", wspanClosure(),
            WSPAN_DESC, true)));
    Map<String, Integer> wcons = (Map<String, Integer>) CONS_F.get(wb.cg);
    Map<String, Integer> wstatics = (Map<String, Integer>) STATICS_F.get(wb.cg);
    Info[] wconsArr = new Info[wcons.size()];
    wconsArr[wcons.get(ctorKey(UNIT, TYPES_MODULE, ":"))] = x.infoCons;
    wconsArr[wcons.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.infoNil;
    wconsArr[wcons.get(ctorKey(UNIT, TYPES_MODULE, "C#"))] = x.infoChar;
    Object[] wstaticsArr = new Object[wstatics.size()];
    wstaticsArr[wstatics.get(ctorKey(UNIT, TYPES_MODULE, "[]"))] = x.nilCon;
    Class<?> wcls =
        new DefLoader().define(wb.internalName.replace('/', '.'), wb.bytes);
    java.lang.reflect.Constructor<?> wctor =
        wcls.getDeclaredConstructor(Info[].class, Object[].class);
    Object winst = wctor.newInstance((Object) wconsArr, (Object) wstaticsArr);
    Method mWspan =
        winst.getClass().getMethod("probeWspan", Fiber.class, Object.class, Object.class);
    f = freshFiber(s);
    Object commaTail = str(x, ",}");
    Object input = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) '5'), commaTail);
    before = f.allocCounter.get();
    ret = mWspan.invoke(winst, f, x.isDigit, input);
    check("exec-wspan-hit-ret", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-wspan-hit-prefix", "5".equals(readStr(f.r[0], x)),
        "" + safeRead(f.r[0], x));
    check("exec-wspan-hit-suffix", f.r[1] == commaTail);
    check("exec-wspan-hit-charge", before - f.allocCounter.get() == x.infoCons.chargeBytes,
        "delta=" + (before - f.allocCounter.get()));
    f = freshFiber(s);
    before = f.allocCounter.get();
    ret = mWspan.invoke(winst, f, x.notDigit, input);
    check("exec-wspan-fallback-ret", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-wspan-fallback-untouched",
        "sentinel-r0".equals(f.r[0]) && "sentinel-r1".equals(f.r[1])
            && before == f.allocCounter.get());
  }

  private static String safeRead(Object list, Rt x) {
    try {
      return readStr(list, x);
    } catch (AssertionError e) {
      return "<unreadable: " + e.getMessage() + ">";
    }
  }

  // ---------------------------------------------------------- direct RTS tests

  static void directAppend() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // Null guards: every null refuses without touching anything (no NPE).
    check("append-null-fiber",
        ghcjvm.rts.ThreadObserveOps.appendEvaluated(null, x.nilCon, x.nilCon,
            x.infoCons, x.infoNil, x.nilCon)
            == NO_PROGRESS);
    Fiber f = freshFiber(s);
    check("append-null-xs",
        ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, null, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    check("append-null-ys",
        ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, null, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    check("append-null-infos",
        ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, x.nilCon, null,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, x.nilCon,
                x.infoCons, null, x.nilCon)
                == NO_PROGRESS
            && ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, x.nilCon,
                x.infoCons, x.infoNil, null)
                == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    // Guards: allocation limits and safe points refuse into STG.
    f = freshFiber(s);
    f.allocLimitEnabled = true;
    check("append-alloc-limit",
        ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    f = freshFiber(s);
    f.fuel = 0;
    check("append-no-fuel",
        ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && f.fuel == 0);
    // "" ++ ys reuses evaluated WHNF ys with zero allocation, unwraps indirections,
    // and refuses unevaluated Thunk ys so STG enters ys to WHNF instead of publishing
    // a Thunk in f.r[0] under Abi.RETURN.
    f = freshFiber(s);
    Object ys = str(x, "ab");
    long before = f.allocCounter.get();
    int st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, ys, x.infoCons,
        x.infoNil, x.nilCon);
    check("append-nil", st == DONE && f.r[0] == ys && f.fuel == 100000L - 1
        && before == f.allocCounter.get(), "st=" + st);
    f = freshFiber(s);
    Thunk nilLazyYs = freshThunk("s3a-append-nil-lazyys");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, nilLazyYs, x.infoCons,
        x.infoNil, x.nilCon);
    check("append-nil-lazy-ys-refuses", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && nilLazyYs.stateAcquire() == Thunk.UNEVALUATED && f.fuel == 100000L
        && before == f.allocCounter.get(), "st=" + st);
    f = freshFiber(s);
    Thunk nilIndirYs = freshThunk("s3a-append-nil-indirys");
    nilIndirYs.publish(ys);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, x.nilCon, nilIndirYs, x.infoCons,
        x.infoNil, x.nilCon);
    check("append-nil-indirection-ys-unwraps", st == DONE && f.r[0] == ys
        && f.fuel == 100000L - 1 && before == f.allocCounter.get(), "st=" + st);
    // "5" ++ [] reuses the input cell with zero allocation.
    f = freshFiber(s);
    Object xs5 = str(x, "5");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, xs5, x.nilCon, x.infoCons,
        x.infoNil, x.nilCon);
    check("append-single-nil-identity", st == DONE && f.r[0] == xs5
        && f.fuel == 100000L - 1 && before == f.allocCounter.get(), "st=" + st);
    // "5" ++ ",9]" copies one cell, reuses ys as the tail, charges one cell.
    f = freshFiber(s);
    Object ys2 = str(x, ",9]");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, str(x, "5"), ys2, x.infoCons,
        x.infoNil, x.nilCon);
    check("append-single", st == DONE && "5,9]".equals(safeRead(f.r[0], x))
        && ((Con.R2) f.r[0]).r1 == ys2 && countThunks(f.r[0], x) == 0
        && before - f.allocCounter.get() == x.infoCons.chargeBytes
        && f.fuel == 100000L - 1, "st=" + st);
    // "5" ++ thunk: ys is NOT evaluated (no Thunk is entered, tail shared by ref).
    f = freshFiber(s);
    Thunk lazyYs = freshThunk("s3a-append-lazyys");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, str(x, "5"), lazyYs, x.infoCons,
        x.infoNil, x.nilCon);
    check("append-lazy-ys", st == DONE && ((Con.R2) f.r[0]).r1 == lazyYs
        && lazyYs.stateAcquire() == Thunk.UNEVALUATED
        && before - f.allocCounter.get() == x.infoCons.chargeBytes, "st=" + st);
    // "12" ++ [] reuses the whole spine with zero allocation (clean links).
    f = freshFiber(s);
    Object xs12 = str(x, "12");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, xs12, x.nilCon, x.infoCons,
        x.infoNil, x.nilCon);
    check("append-general-nil-identity", st == DONE && f.r[0] == xs12
        && f.fuel == 100000L - 2 && before == f.allocCounter.get(), "st=" + st);
    // "12345" ++ "678" copies five cells right-to-left with exact charge + fuel.
    f = freshFiber(s);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, str(x, "12345"), str(x, "678"),
        x.infoCons, x.infoNil, x.nilCon);
    check("append-general", st == DONE && "12345678".equals(safeRead(f.r[0], x))
        && countThunks(f.r[0], x) == 0
        && before - f.allocCounter.get() == 5L * x.infoCons.chargeBytes
        && f.fuel == 100000L - 5, "st=" + st);
    // A 65-element evaluated spine falls back (bounded preamble).
    f = freshFiber(s);
    Object xs65 = x.nilCon;
    for (int i = 0; i < 65; i++) {
      xs65 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), xs65);
    }
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, xs65, str(x, "z"), x.infoCons,
        x.infoNil, x.nilCon);
    check("append-65-fallback", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && before == f.allocCounter.get() && f.fuel == 100000L, "st=" + st);
    // 'a' : thunk ++ "z" never forces the raising tail; the head stays readable.
    f = freshFiber(s);
    Thunk raising = freshThunk("s3a-append-raising");
    Object partial = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) 'a'), raising);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, partial, str(x, "z"),
        x.infoCons, x.infoNil, x.nilCon);
    check("append-lazy-tail", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && raising.stateAcquire() == Thunk.UNEVALUATED
        && ((Con.W1) ((Con.R2) partial).r0).w0 == (long) 'a'
        && before == f.allocCounter.get(), "st=" + st);
    // Unevaluated and non-list heads refuse without forcing.
    f = freshFiber(s);
    Thunk head = freshThunk("s3a-append-head");
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, head, str(x, "z"), x.infoCons,
        x.infoNil, x.nilCon);
    check("append-thunk-xs", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && head.stateAcquire() == Thunk.UNEVALUATED, "st=" + st);
    f = freshFiber(s);
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f,
        new Con.W1(x.infoChar, (long) 'q'), str(x, "z"), x.infoCons, x.infoNil,
        x.nilCon);
    check("append-noncons-xs", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
        "st=" + st);
    // Fuel edge on the general lane: 2 cells need fuel >= 2.
    f = freshFiber(s);
    f.fuel = 2;
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, str(x, "12"), str(x, "34"),
        x.infoCons, x.infoNil, x.nilCon);
    check("append-fuel-exact", st == DONE && f.fuel == 0, "st=" + st + " fuel=" + f.fuel);
    f = freshFiber(s);
    f.fuel = 1;
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.appendEvaluated(f, str(x, "12"), str(x, "34"),
        x.infoCons, x.infoNil, x.nilCon);
    check("append-fuel-short", st == NO_PROGRESS && f.fuel == 1
        && "sentinel-r0".equals(f.r[0]) && before == f.allocCounter.get(),
        "st=" + st);
  }

  static void directWspan() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    LinkerCondyBootstrap.resetForTest();
    // Null guards (infoChar null with nothing published refuses: see fallback below).
    check("wspan-null-fiber",
        ghcjvm.rts.ThreadObserveOps.wspanEvaluated(null, x.isDigit, x.nilCon,
            x.infoCons, x.infoNil, x.nilCon, x.infoChar)
            == NO_PROGRESS);
    Fiber f = freshFiber(s);
    check("wspan-null-pred",
        ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, null, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon, x.infoChar)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && "sentinel-r1".equals(f.r[1]));
    check("wspan-null-xs",
        ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, null, x.infoCons,
            x.infoNil, x.nilCon, x.infoChar)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && "sentinel-r1".equals(f.r[1]));
    check("wspan-null-char-unpublished",
        ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon, null)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && "sentinel-r1".equals(f.r[1]));
    // Guards: allocation limits and safe points refuse into STG.
    f = freshFiber(s);
    f.allocLimitEnabled = true;
    check("wspan-alloc-limit",
        ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon, x.infoChar)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]));
    f = freshFiber(s);
    f.fuel = 0;
    check("wspan-no-fuel",
        ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, x.nilCon, x.infoCons,
            x.infoNil, x.nilCon, x.infoChar)
            == NO_PROGRESS
            && "sentinel-r0".equals(f.r[0]) && f.fuel == 0);
    // Non-isDigit predicates refuse (a bare constructor and a wrong-named method).
    f = freshFiber(s);
    int st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.notDigit, str(x, "5"),
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check("wspan-wrong-pred", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
        "st=" + st);
    f = freshFiber(s);
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.nilCon, str(x, "5"), x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-con-pred", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
        "st=" + st);
    // Unevaluated spine and unevaluated Char head are never forced.
    f = freshFiber(s);
    Thunk spine = freshThunk("s3a-wspan-spine");
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, spine, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-thunk-xs", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && spine.stateAcquire() == Thunk.UNEVALUATED, "st=" + st);
    f = freshFiber(s);
    Thunk chead = freshThunk("s3a-wspan-head");
    Object headList =
        new Con.R2(x.infoCons, chead, new Con.R2(x.infoCons,
            new Con.W1(x.infoChar, (long) ','), x.nilCon));
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, headList, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-thunk-head", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && chead.stateAcquire() == Thunk.UNEVALUATED, "st=" + st);
    // Non-Char (I#) heads refuse even under the digit word: Info identity, not shape.
    f = freshFiber(s);
    Object intList = new Con.R2(x.infoCons,
        new Con.W1(x.infoInt, 53L),
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) ','), x.nilCon));
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, intList, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-int-head", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
        "st=" + st);
    // An explicitly wrong Char descriptor also refuses.
    f = freshFiber(s);
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, str(x, "5"),
        x.infoCons, x.infoNil, x.nilCon, x.infoInt);
    check("wspan-wrong-char-info", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0]),
        "st=" + st);
    // "" splits to ([], []) with zero allocation.
    f = freshFiber(s);
    long before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, x.nilCon, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-empty", st == DONE && f.r[0] == x.nilCon && f.r[1] == x.nilCon
        && f.fuel == 100000L - 1 && before == f.allocCounter.get(), "st=" + st);
    // ",}" misses at once: ([], ','-cell) with zero allocation.
    f = freshFiber(s);
    Object commaList = str(x, ",}");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, commaList, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-miss0", st == DONE && f.r[0] == x.nilCon && f.r[1] == commaList
        && f.fuel == 100000L - 1 && before == f.allocCounter.get(), "st=" + st);
    // "5,}" splits one digit with exact charge (suffix shared by reference).
    f = freshFiber(s);
    Object commaTail = str(x, ",}");
    Object in51 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) '5'), commaTail);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, in51, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-miss1", st == DONE && "5".equals(safeRead(f.r[0], x))
        && f.r[1] == commaTail && countThunks(f.r[0], x) == 0
        && before - f.allocCounter.get() == x.infoCons.chargeBytes
        && f.fuel == 100000L - 2, "st=" + st);
    // "12345,}" exercises the spill builder (k = 5) with exact charge.
    f = freshFiber(s);
    Object commaTail5 = str(x, ",}");
    Object in5 = commaTail5;
    for (int i = 4; i >= 0; i--) {
      in5 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) ('1' + i)), in5);
    }
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, in5, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-miss5", st == DONE && "12345".equals(safeRead(f.r[0], x))
        && f.r[1] == commaTail5 && countThunks(f.r[0], x) == 0
        && before - f.allocCounter.get() == 5L * x.infoCons.chargeBytes
        && f.fuel == 100000L - 6, "st=" + st);
    // "987" is all digits: identity reuse of the spine, zero allocation.
    f = freshFiber(s);
    Object all9 = str(x, "987");
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, all9, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-all-digits", st == DONE && f.r[0] == all9 && f.r[1] == x.nilCon
        && f.fuel == 100000L - 3 && before == f.allocCounter.get(), "st=" + st);
    // 64 digits + [] exercises the k == 64 nil path with identity reuse.
    f = freshFiber(s);
    Object xs64 = x.nilCon;
    for (int i = 0; i < 64; i++) {
      xs64 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) ('0' + (i % 10))),
          xs64);
    }
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, xs64, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-64-digits", st == DONE && f.r[0] == xs64 && f.r[1] == x.nilCon
        && f.fuel == 100000L - 64 && before == f.allocCounter.get(), "st=" + st);
    // A 65-digit run falls back (bounded preamble).
    f = freshFiber(s);
    Object xs65 = x.nilCon;
    for (int i = 0; i < 65; i++) {
      xs65 = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) '7'), xs65);
    }
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, xs65, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-65-fallback", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && "sentinel-r1".equals(f.r[1]) && before == f.allocCounter.get()
        && f.fuel == 100000L, "st=" + st);
    // '1' : ',' : raising stops at ',' without touching the raising tail.
    f = freshFiber(s);
    Thunk raising = freshThunk("s3a-wspan-raising");
    Object commaCell =
        new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) ','), raising);
    Object inLazy = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) '1'),
        commaCell);
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, inLazy, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-lazy-suffix", st == DONE && "1".equals(safeRead(f.r[0], x))
        && f.r[1] == commaCell && raising.stateAcquire() == Thunk.UNEVALUATED
        && before - f.allocCounter.get() == x.infoCons.chargeBytes
        && f.fuel == 100000L - 2, "st=" + st);
    // '1' : infinite-ones refuses without forcing, so STG owns the tail and a
    // bounded consumer (take 2 . fst) still terminates on the reference path.
    f = freshFiber(s);
    Thunk infOnes = freshThunk("s3a-wspan-inf");
    Object inInf = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) '1'), infOnes);
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, inInf, x.infoCons,
        x.infoNil, x.nilCon, x.infoChar);
    check("wspan-inf-tail", st == NO_PROGRESS && "sentinel-r0".equals(f.r[0])
        && infOnes.stateAcquire() == Thunk.UNEVALUATED, "st=" + st);
    // Fuel edges: a one-digit miss needs fuel >= 2; a one-digit full run needs >= 1.
    f = freshFiber(s);
    f.fuel = 2;
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, str(x, "5,}"),
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check("wspan-fuel-miss-exact", st == DONE && f.fuel == 0, "st=" + st);
    f = freshFiber(s);
    f.fuel = 1;
    before = f.allocCounter.get();
    st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, str(x, "5,}"),
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check("wspan-fuel-miss-short", st == NO_PROGRESS && f.fuel == 1
        && "sentinel-r0".equals(f.r[0]) && before == f.allocCounter.get(),
        "st=" + st);
    // Link-canonical C# fallback: null descriptor fails closed until some link
    // publishes C#, then fires exactly like the explicit slot.
    LinkerCondyBootstrap.resetForTest();
    try {
      f = freshFiber(s);
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, str(x, "987"),
          x.infoCons, x.infoNil, x.nilCon, null);
      check("wspan-fallback-unpublished", st == NO_PROGRESS
          && "sentinel-r0".equals(f.r[0]) && before == f.allocCounter.get(),
          "st=" + st);
      LinkerCondyBootstrap.publishInfo(charKey(), x.infoChar);
      f = freshFiber(s);
      Object all9b = str(x, "987");
      before = f.allocCounter.get();
      st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, all9b, x.infoCons,
          x.infoNil, x.nilCon, null);
      check("wspan-fallback-published", st == DONE && f.r[0] == all9b
          && f.r[1] == x.nilCon && before == f.allocCounter.get()
          && f.fuel == 100000L - 3, "st=" + st);
      f = freshFiber(s);
      Object commaTailF = str(x, ",}");
      Object inF = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) '5'),
          commaTailF);
      st = ghcjvm.rts.ThreadObserveOps.wspanEvaluated(f, x.isDigit, inF, x.infoCons,
          x.infoNil, x.nilCon, null);
      check("wspan-fallback-miss", st == DONE && "5".equals(safeRead(f.r[0], x))
          && f.r[1] == commaTailF, "st=" + st);
    } finally {
      LinkerCondyBootstrap.resetForTest();
    }
  }

  // ------------------------------------------------------------------ main

  public static int run() throws Exception {
    FAILURES.clear();
    checks = 0;
    emission();
    delegation();
    loaderAcceptance();
    realDocs();
    execution();
    directAppend();
    directWspan();
    System.out.println("wave28es3alistintrinsiccheck-checks " + checks);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL wave28es3a-harness: " + e);
      e.printStackTrace(System.out);
      System.exit(1);
      return;
    }
    if (failures != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
