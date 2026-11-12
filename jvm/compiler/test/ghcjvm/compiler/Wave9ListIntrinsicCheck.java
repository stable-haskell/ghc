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
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.ThreadId;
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
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 9-2 checks: {@code GHC.Internal.List} intrinsics ({@code elem} / {@code $wlenAcc}).
 *
 * <p>Admission shapes verified against the pinned frontend docs
 * ({@code GHC.Internal.List.jstg.json}): {@code elem} is 3 lifted formals with a lifted
 * result and no free variables; {@code $wlenAcc} is {@code [lifted, int]} formals with
 * an {@code int} result and no free variables; the {@code $fEqThreadId} dictionary is a
 * {@code GHC.Internal.Classes.C:Eq} constructor applied to
 * {@code $fEqThreadId_$c==, $fEqThreadId_/=} (field 0 is the method this loop proves).
 *
 * <p>Covers: emission hit/miss per worker (including delegation through the production
 * {@code ConcSyncIntrinsic} entry, so {@code Codegen} stays untouched), emitted
 * bytecode shape (exactly one allowlisted {@code ThreadObserveOps} call per hit lane,
 * silence on refusals), execution of the hit/fallback/advance paths through the
 * generated preamble, and {@code Loader.check} acceptance of the probe class.
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave9ListIntrinsicCheck}.
 */
public final class Wave9ListIntrinsicCheck {
  private Wave9ListIntrinsicCheck() {}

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

  // ---------------------------------------------------------- JSTG fixtures

  private static final String UNIT = "ghc-internal";
  private static final String LIST_MODULE = "GHC.Internal.List";
  private static final String TYPES_MODULE = "GHC.Internal.Types";
  private static final String CONC_MODULE = "GHC.Internal.Conc.Sync";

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
    return new Ident("w9-" + name, "value", null, null, "v", name, null, ord);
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

  private static Doc listDoc(String unit, String module, boolean withoutCons) {
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    if (!withoutCons) {
      putCtor(ctors, unit, TYPES_MODULE, ":", 2, 2, List.of(Rep.LIFTED, Rep.LIFTED));
    }
    putCtor(ctors, unit, TYPES_MODULE, "[]", 1, 0, List.of());
    putCtor(ctors, unit, TYPES_MODULE, "False", 1, 0, List.of());
    putCtor(ctors, unit, TYPES_MODULE, "True", 2, 0, List.of());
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

  private static Closure elemClosure() {
    return closure(
        List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.LIFTED)),
        List.of(Rep.LIFTED), List.of());
  }

  private static Closure wlenAccClosure() {
    return closure(
        List.of(List.of(Rep.LIFTED), List.of(Rep.INT)), List.of(Rep.INT), List.of());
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
    final String jstg;
    final Closure closure;
    final MethodTypeDesc descriptor;
    final boolean expect;

    Probe(String method, String jstg, Closure closure, MethodTypeDesc descriptor,
        boolean expect) {
      this.method = method;
      this.jstg = jstg;
      this.closure = closure;
      this.descriptor = descriptor;
      this.expect = expect;
    }

    Ident fn() {
      return bindKey(UNIT, LIST_MODULE, jstg);
    }
  }

  private static final MethodTypeDesc ELEM_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_Object,
      ConstantDescs.CD_Object);
  private static final MethodTypeDesc WLEN_DESC = MethodTypeDesc.of(
      ConstantDescs.CD_int, CD_FIBER, ConstantDescs.CD_Object, ConstantDescs.CD_long);

  private static List<Probe> probes() {
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeElem", "elem", elemClosure(), ELEM_DESC, true));
    out.add(new Probe("probeWlen", "$wlenAcc", wlenAccClosure(), WLEN_DESC, true));
    // elem negatives: each must refuse without emitting.
    out.add(new Probe("negElemArity", "elem",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.LIFTED),
            List.of()),
        ELEM_DESC, false));
    out.add(new Probe("negElemWordArg", "elem",
        closure(
            List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.INT)),
            List.of(Rep.LIFTED), List.of()),
        ELEM_DESC, false));
    out.add(new Probe("negElemWordRes", "elem",
        closure(
            List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.LIFTED)),
            List.of(Rep.INT), List.of()),
        ELEM_DESC, false));
    out.add(new Probe("negElemFree", "elem",
        closure(
            List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.LIFTED)),
            List.of(Rep.LIFTED), List.of(localIdent("cap", 9))),
        ELEM_DESC, false));
    out.add(new Probe("negElemUnknown", "elem2", elemClosure(), ELEM_DESC, false));
    // $wlenAcc negatives.
    out.add(new Probe("negWlenArity", "$wlenAcc",
        closure(List.of(List.of(Rep.LIFTED)), List.of(Rep.INT), List.of()), WLEN_DESC,
        false));
    out.add(new Probe("negWlenBoxedAcc", "$wlenAcc",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)), List.of(Rep.INT),
            List.of()),
        WLEN_DESC, false));
    out.add(new Probe("negWlenLiftedRes", "$wlenAcc",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.INT)), List.of(Rep.LIFTED),
            List.of()),
        WLEN_DESC, false));
    out.add(new Probe("negWlenFree", "$wlenAcc",
        closure(List.of(List.of(Rep.LIFTED), List.of(Rep.INT)), List.of(Rep.INT),
            List.of(localIdent("cap", 9))),
        WLEN_DESC, false));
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
    List<Probe> all = probes();
    Built full = buildProbes(listDoc(UNIT, LIST_MODULE, false), all);
    for (Probe p : all) {
      Boolean got = full.outcomes.get(p.method);
      check("emit-" + p.method, got != null && got == p.expect, "got=" + got);
    }
    ClassModel cm = ClassFile.of().parse(full.bytes);
    check("bytecode-elem-hit",
        countInvokes(cm, "probeElem", "elemThreadId") == 1,
        "invokes=" + countInvokes(cm, "probeElem", "elemThreadId"));
    check("bytecode-wlen-hit",
        countInvokes(cm, "probeWlen", "wlenAcc") == 1,
        "invokes=" + countInvokes(cm, "probeWlen", "wlenAcc"));
    // No hit lane may call the other worker's entry.
    check("bytecode-elem-only-elem",
        countInvokes(cm, "probeElem", "wlenAcc") == 0);
    check("bytecode-wlen-only-wlen",
        countInvokes(cm, "probeWlen", "elemThreadId") == 0);
    for (Probe p : all) {
      if (!p.expect) {
        check("bytecode-silent-" + p.method,
            countAllObserveInvokes(cm, p.method) == 0,
            "emitted=" + countAllObserveInvokes(cm, p.method));
      }
    }
    // A document without the (:) entry refuses both lanes cleanly.
    List<Probe> noCons = List.of(
        new Probe("negNoConsElem", "elem", elemClosure(), ELEM_DESC, false),
        new Probe("negNoConsWlen", "$wlenAcc", wlenAccClosure(), WLEN_DESC, false));
    Built reduced = buildProbes(listDoc(UNIT, LIST_MODULE, true), noCons);
    check("emit-no-cons-elem",
        Boolean.FALSE.equals(reduced.outcomes.get("negNoConsElem")));
    check("emit-no-cons-wlen",
        Boolean.FALSE.equals(reduced.outcomes.get("negNoConsWlen")));
    check("bytecode-no-cons-silent",
        countAllObserveInvokes(ClassFile.of().parse(reduced.bytes), "negNoConsElem")
                == 0
            && countAllObserveInvokes(ClassFile.of().parse(reduced.bytes),
                    "negNoConsWlen")
                == 0);
    // A wrong unit or module refuses before touching constructors.
    List<Probe> baseUnit = List.of(
        new Probe("negUnit", "elem", elemClosure(), ELEM_DESC, false));
    Built base = buildProbes(listDoc("base", LIST_MODULE, false), baseUnit);
    check("emit-wrong-unit", Boolean.FALSE.equals(base.outcomes.get("negUnit")));
    List<Probe> ioModule = List.of(
        new Probe("negModule", "elem", elemClosure(), ELEM_DESC, false));
    Built io = buildProbes(listDoc(UNIT, "GHC.Internal.List2", false), ioModule);
    check("emit-wrong-module", Boolean.FALSE.equals(io.outcomes.get("negModule")));
  }

  static void delegation() {
    // The production call site (ConcSyncIntrinsic, called by Codegen) reaches
    // the List lanes without any Codegen change.
    Doc doc = listDoc(UNIT, LIST_MODULE, false);
    Object cg = newCodegen(doc);
    byte[] bytes =
        ClassFile.of()
            .build(
                ClassDesc.ofInternalName("w9/DelegProbe"),
                clb -> {
                  clb.withFlags(
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withMethodBody("probe", ELEM_DESC, ClassFile.ACC_PUBLIC, cb -> {
                    Object m = newMethod(cg, cb);
                    for (Binder formal : elemClosure().args()) {
                      bindFormal(m, formal);
                    }
                    boolean ok = emitViaConcSync(
                        cg, bindKey(UNIT, LIST_MODULE, "elem"), elemClosure(), m);
                    check("delegate-elem", ok);
                    cb.ldc(FALLBACK_RET);
                    cb.ireturn();
                  });
                  clb.withMethodBody("probeW", WLEN_DESC, ClassFile.ACC_PUBLIC, cb -> {
                    Object m = newMethod(cg, cb);
                    for (Binder formal : wlenAccClosure().args()) {
                      bindFormal(m, formal);
                    }
                    boolean ok = emitViaConcSync(
                        cg, bindKey(UNIT, LIST_MODULE, "$wlenAcc"), wlenAccClosure(),
                        m);
                    check("delegate-wlen", ok);
                    cb.ldc(FALLBACK_RET);
                    cb.ireturn();
                  });
                  clb.withMethodBody("probeMiss", ELEM_DESC, ClassFile.ACC_PUBLIC,
                      cb -> {
                        // A Conc.Sync worker still takes the ConcSync lane, not List:
                        // "elem" is unknown there and the doc is empty, so it refuses.
                        Doc syncDoc = concSyncDoc();
                        Object syncCg = newCodegen(syncDoc);
                        Object sm = newMethod(syncCg, cb);
                        for (Binder formal : elemClosure().args()) {
                          bindFormal(sm, formal);
                        }
                        boolean ok = emitViaConcSync(syncCg,
                            concSyncKey("elem"), elemClosure(), sm);
                        check("delegate-sync-miss", !ok);
                        cb.ldc(FALLBACK_RET);
                        cb.ireturn();
                      });
                });
    check("delegation-built", bytes.length > 0);
  }

  private static Doc concSyncDoc() {
    return new Doc(
        UNIT,
        CONC_MODULE,
        List.of(),
        List.of(),
        Map.of(),
        Map.of(),
        Map.of(),
        new Interface("0", Map.of()));
  }

  private static Ident concSyncKey(String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", CONC_MODULE);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", UNIT);
    return new Ident(
        ghcjvm.rts.Json.render(id), "binding", UNIT, CONC_MODULE, "v", name, null, -1);
  }

  static void loaderAcceptance() {
    Built full = buildProbes(listDoc(UNIT, LIST_MODULE, false),
        List.of(
            new Probe("probeElem", "elem", elemClosure(), ELEM_DESC, true),
            new Probe("probeWlen", "$wlenAcc", wlenAccClosure(), WLEN_DESC, true)));
    try {
      ghcjvm.rts.Loader.check(full.internalName, full.internalName, full.bytes);
      check("loader-accepts-list-probes", true);
    } catch (ghcjvm.rts.Loader.Rejected e) {
      check("loader-accepts-list-probes", false, e.getMessage());
    }
    // Only allowlisted RTS classes are referenced: ThreadObserveOps is on the
    // list, and ListOps (package-private helper) is never named.
    String text = new String(full.bytes, java.nio.charset.StandardCharsets.ISO_8859_1);
    check("loader-no-listops-ref", !text.contains("ghcjvm/rts/ListOps"),
        "bytes name ListOps");
    check("loader-observe-ref", text.contains("ghcjvm/rts/ThreadObserveOps"));
  }

  // ---------------------------------------------------------- execution

  private static final class DefLoader extends ClassLoader {
    DefLoader() {
      super(Wave9ListIntrinsicCheck.class.getClassLoader());
    }

    Class<?> define(String binaryName, byte[] bytes) {
      return super.defineClass(binaryName, bytes, 0, bytes.length);
    }
  }

  private static Info conInfo(
      String module, String name, int tag, byte[] reps, String[] sem) {
    return Info.constructor(module + "." + name, tag, reps, sem);
  }

  private static Info threadIdInfo() {
    return conInfo(CONC_MODULE, "ThreadId", 1, new byte[] {Abi.REP_REF},
        new String[] {"unlifted"});
  }

  private static Info consInfo() {
    return conInfo(TYPES_MODULE, ":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF},
        new String[] {"lifted", "lifted"});
  }

  private static Info eqDictInfo() {
    return conInfo("GHC.Internal.Classes", "C:Eq", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w9-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk() {
    return new Thunk(new ConstBody("w9c-thunk").self);
  }

  private static Pap eqMethodPap() {
    return Pap.ofFunction(Info.blockWithFormal(new ConstBody("w9c-eq"), 0,
        Abi.FUNCTION, "GHC.Internal.Conc.Sync.$fEqThreadId_$c==", 0, 2, 2, 0, 0));
  }

  private static Pap neMethodPap() {
    return Pap.ofFunction(Info.blockWithFormal(new ConstBody("w9c-ne"), 0,
        Abi.FUNCTION, "GHC.Internal.Conc.Sync.$fEqThreadId_$c/=", 0, 2, 2, 0, 0));
  }

  private static Pap userEqPap() {
    return Pap.ofFunction(Info.blockWithFormal(new ConstBody("w9c-usereq"), 0,
        Abi.FUNCTION, "GHC.Internal.Classes.$fEqChar_$c==", 0, 2, 2, 0, 0));
  }

  private static final class Exec {
    final Object inst;
    final Info infoCons;
    final Info infoNil;
    final Object nilCon;
    final Info falseInfo;
    final Info trueInfo;
    final Object falseCon;
    final Object trueCon;
    final Info tidInfo;

    Exec(Object inst, Info infoCons, Info infoNil, Object nilCon, Info falseInfo,
        Info trueInfo, Object falseCon, Object trueCon, Info tidInfo) {
      this.inst = inst;
      this.infoCons = infoCons;
      this.infoNil = infoNil;
      this.nilCon = nilCon;
      this.falseInfo = falseInfo;
      this.trueInfo = trueInfo;
      this.falseCon = falseCon;
      this.trueCon = trueCon;
      this.tidInfo = tidInfo;
    }
  }

  @SuppressWarnings("unchecked")
  private static Exec buildExec() throws Exception {
    List<Probe> probes = List.of(
        new Probe("probeElem", "elem", elemClosure(), ELEM_DESC, true),
        new Probe("probeWlen", "$wlenAcc", wlenAccClosure(), WLEN_DESC, true));
    Built full = buildProbes(listDoc(UNIT, LIST_MODULE, false), probes);
    Map<String, Integer> cons = (Map<String, Integer>) CONS_F.get(full.cg);
    Map<String, Integer> statics = (Map<String, Integer>) STATICS_F.get(full.cg);
    // (:) info plus the nullary registrations (registerNullary files the
    // nullary in both tables: cons carries False/True too, statics only them).
    check("exec-cons-registered", cons.size() == 4, "cons=" + cons.keySet());
    check("exec-statics-registered", statics.size() == 3, "statics=" + statics.keySet());
    Info infoCons = consInfo();
    Info infoNil = conInfo(TYPES_MODULE, "[]", 1, new byte[0], new String[0]);
    Info falseI = conInfo(TYPES_MODULE, "False", 1, new byte[0], new String[0]);
    Info trueI = conInfo(TYPES_MODULE, "True", 2, new byte[0], new String[0]);
    Object nilCon = new Con.C0(infoNil);
    Object falseCon = new Con.C0(falseI);
    Object trueCon = new Con.C0(trueI);
    Info tidInfo = threadIdInfo();
    Map<String, Info> consByKey = Map.of(
        ctorKey(UNIT, TYPES_MODULE, ":"), infoCons,
        ctorKey(UNIT, TYPES_MODULE, "[]"), infoNil,
        ctorKey(UNIT, TYPES_MODULE, "False"), falseI,
        ctorKey(UNIT, TYPES_MODULE, "True"), trueI);
    Map<String, Object> staticsByKey = Map.of(
        ctorKey(UNIT, TYPES_MODULE, "[]"), nilCon,
        ctorKey(UNIT, TYPES_MODULE, "False"), falseCon,
        ctorKey(UNIT, TYPES_MODULE, "True"), trueCon);
    Info[] consArr = new Info[cons.size()];
    for (Map.Entry<String, Integer> e : cons.entrySet()) {
      consArr[e.getValue()] = consByKey.get(e.getKey());
      check("exec-cons-known-" + e.getKey(), consArr[e.getValue()] != null);
    }
    Object[] staticsArr = new Object[statics.size()];
    for (Map.Entry<String, Integer> e : statics.entrySet()) {
      staticsArr[e.getValue()] = staticsByKey.get(e.getKey());
      check("exec-statics-known-" + e.getKey(), staticsArr[e.getValue()] != null);
    }
    Class<?> cls =
        new DefLoader().define(full.internalName.replace('/', '.'), full.bytes);
    java.lang.reflect.Constructor<?> ctor =
        cls.getDeclaredConstructor(Info[].class, Object[].class);
    Object inst = ctor.newInstance((Object) consArr, (Object) staticsArr);
    return new Exec(inst, infoCons, infoNil, nilCon, falseI, trueI, falseCon, trueCon,
        tidInfo);
  }

  static void execution() throws Exception {
    Exec x = buildExec();
    Scheduler s = new Scheduler(1);
    Fiber f0 = s.newFiber(0);
    Fiber f1 = s.newFiber(0);
    Fiber f2 = s.newFiber(0);
    ThreadId t0 = ThreadId.forFiber(f0);
    ThreadId t1 = ThreadId.forFiber(f1);
    ThreadId t2 = ThreadId.forFiber(f2);
    Object dict = new Con.R2(eqDictInfo(), eqMethodPap(), neMethodPap());
    Object list = new Con.R2(x.infoCons, new Con.R1(x.tidInfo, t0),
        new Con.R2(x.infoCons, new Con.R1(x.tidInfo, t1),
            new Con.R2(x.infoCons, new Con.R1(x.tidInfo, t2), x.nilCon)));
    long before = f0.allocCounter.get();

    // Hit: absent needle walks the whole spine, writes False, charges nothing.
    Fiber ghost = s.newFiber(0);
    Object ret = x.inst.getClass()
        .getMethod("probeElem", Fiber.class, Object.class, Object.class, Object.class)
        .invoke(x.inst, f0, dict, new Con.R1(x.tidInfo, ThreadId.forFiber(ghost)),
            list);
    check("exec-elem-return", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-elem-false", f0.r[0] == x.falseCon, "" + f0.r[0]);
    check("exec-elem-no-charge", before == f0.allocCounter.get(),
        "delta=" + (before - f0.allocCounter.get()));
    // Hit: middle match writes True.
    before = f0.allocCounter.get();
    ret = x.inst.getClass()
        .getMethod("probeElem", Fiber.class, Object.class, Object.class, Object.class)
        .invoke(x.inst, f0, dict, new Con.R1(x.tidInfo, t1), list);
    check("exec-elem-true", Integer.valueOf(Abi.RETURN).equals(ret)
        && f0.r[0] == x.trueCon && before == f0.allocCounter.get(),
        "" + ret);
    // Fallback: user dictionary refuses into the marker, registers untouched.
    Object userDict = new Con.R2(eqDictInfo(), userEqPap(), neMethodPap());
    f0.r[0] = "sentinel";
    before = f0.allocCounter.get();
    ret = x.inst.getClass()
        .getMethod("probeElem", Fiber.class, Object.class, Object.class, Object.class)
        .invoke(x.inst, f0, userDict, new Con.R1(x.tidInfo, t0), list);
    check("exec-elem-fallback-return", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-elem-fallback-untouched",
        "sentinel".equals(f0.r[0]) && before == f0.allocCounter.get());
    // Advance: thunked tail falls through with the suffix published in f.r[0].
    Thunk tail = freshThunk();
    Object partial = new Con.R2(x.infoCons, new Con.R1(x.tidInfo, t0), tail);
    f0.r[0] = "sentinel";
    ret = x.inst.getClass()
        .getMethod("probeElem", Fiber.class, Object.class, Object.class, Object.class)
        .invoke(x.inst, f0, dict, new Con.R1(x.tidInfo, t2), partial);
    check("exec-elem-advance-return", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-elem-advance-published", f0.r[0] == tail,
        "published tail=" + (f0.r[0] == tail));
    check("exec-elem-advance-unforced", tail.stateAcquire() == Thunk.UNEVALUATED);

    // $wlenAcc hit: counts the evaluated spine into the word lane.
    f0.w[0] = -1L;
    f0.fuel = 1000;
    ret = x.inst.getClass()
        .getMethod("probeWlen", Fiber.class, Object.class, long.class)
        .invoke(x.inst, f0, list, 10L);
    check("exec-wlen-return", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
    check("exec-wlen-count", f0.w[0] == 13L, "w0=" + f0.w[0]);
    // $wlenAcc advance: thunked tail falls through with suffix + partial count.
    Thunk wtail = freshThunk();
    Object wpartial = new Con.R2(x.infoCons, new Con.R1(x.tidInfo, t0),
        new Con.R2(x.infoCons, new Con.R1(x.tidInfo, t1), wtail));
    f0.r[0] = "sentinel";
    f0.w[0] = -1L;
    f0.fuel = 1000;
    ret = x.inst.getClass()
        .getMethod("probeWlen", Fiber.class, Object.class, long.class)
        .invoke(x.inst, f0, wpartial, 5L);
    check("exec-wlen-advance-return", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-wlen-advance-published",
        f0.r[0] == wtail && f0.w[0] == 7L,
        "suffix=" + (f0.r[0] == wtail) + " w0=" + f0.w[0]);
    // $wlenAcc fallback: non-list head refuses with lanes untouched.
    f0.r[0] = "sentinel";
    f0.w[0] = -1L;
    ret = x.inst.getClass()
        .getMethod("probeWlen", Fiber.class, Object.class, long.class)
        .invoke(x.inst, f0, freshThunk(), 5L);
    check("exec-wlen-fallback-return", Integer.valueOf(FALLBACK_RET).equals(ret),
        "" + ret);
    check("exec-wlen-fallback-untouched",
        "sentinel".equals(f0.r[0]) && f0.w[0] == -1L);
  }

  // ------------------------------------------------------------------ main

  public static int run() throws Exception {
    FAILURES.clear();
    checks = 0;
    emission();
    delegation();
    loaderAcceptance();
    execution();
    System.out.println("wave9listintrinsiccheck-checks " + checks);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL wave9-harness: " + e);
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
