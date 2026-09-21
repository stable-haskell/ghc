// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * W0.8 / W1.10 compiler ABI freeze checks: Spec inventory digest, PR-3 / PR-7,
 * State# void slots, A8T-2 primop Spec guard, exception-family Specs, D6
 * size-limit pre-check, and a test-only reference-lane emit+run.
 * Driven as a standalone main for the module gate (Makefile {@code check}
 * wiring is W0.3-r3; see freeze §6 / A8-1).
 */
public final class CompilerAbiCheck {
  private CompilerAbiCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    specInventory();
    specNarrowWide();
    voidStateSlots();
    positivePlus();
    refuseWrongArity();
    refuseWrongResultCount();
    refuseMultiBinderMismatch();
    refuseWordPrimopGivenRef();
    refuseDoubleIntoPlus();
    refuseResultRepMismatch();
    referenceLaneEmitRun();
    a8t2ForeignDoesNotCallPrimopsSpec();
    exceptionFamilySpecs();
    sizeLimitPreCheck();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void specInventory() {
    List<String> names = Primops.names().stream().filter(n -> !n.startsWith("__test_")).toList();
    check("spec: ABI id", Primops.SPEC_ABI.equals("ghc-jvm-spec-w1.10"), Primops.SPEC_ABI);
    check("spec: inventory digest",
        Primops.inventoryDigest().equals(Primops.SPEC_INVENTORY_DIGEST),
        "got " + Primops.inventoryDigest());
    check("spec: 247 production rows", names.size() == 247, "got " + names.size());
    check("spec: +# present", Primops.supported("+#"), "missing");
    check("spec: quotRemInt# present", Primops.supported("quotRemInt#"), "missing");
    Primops.Spec plus = Primops.spec("+#");
    check("spec: +# arity 2", plus.arity() == 2, "arity " + plus.arity());
    check("spec: +# results 1", plus.results() == 1, "results " + plus.results());
    check("spec: +# argReps INT,INT",
        plus.argReps().equals(List.of(Rep.INT, Rep.INT)),
        String.valueOf(plus.argReps()));
    check("spec: +# resultReps INT",
        plus.resultReps().equals(List.of(Rep.INT)),
        String.valueOf(plus.resultReps()));
    Primops.Spec qr = Primops.spec("quotRemInt#");
    check("spec: quotRemInt# results 2", qr.results() == 2 && qr.resultReps().size() == 2,
        "results " + qr.results());
    Primops.Spec shift = Primops.spec("uncheckedIShiftL#");
    check("spec: shift count is INT",
        shift.argReps().equals(List.of(Rep.INT, Rep.INT)),
        String.valueOf(shift.argReps()));
  }

  private static void specNarrowWide() {
    for (String name : List.of(
        "narrow8Int#", "narrow16Int#", "narrow32Int#",
        "narrow8Word#", "narrow16Word#", "narrow32Word#")) {
      Primops.Spec s = Primops.spec(name);
      Rep wide = name.contains("Word") ? Rep.WORD : Rep.INT;
      check("spec: " + name + " result is wide",
          s.resultReps().equals(List.of(wide)) && s.argReps().equals(List.of(wide)),
          "args=" + s.argReps() + " results=" + s.resultReps());
    }
  }

  private static void voidStateSlots() {
    Primops.Spec s = new Primops.Spec(
        2, 2,
        List.of(Rep.VOID, Rep.INT),
        List.of(Rep.INT, Rep.VOID),
        (cb, a, r) -> {
          cb.lload(a[0]);
          cb.lstore(r[0]);
        });
    check("spec: void argSlots skips State#", s.argSlots() == 1 && s.arity() == 2,
        "argSlots=" + s.argSlots() + " arity=" + s.arity());
    check("spec: void resultSlots skips State#", s.resultSlots() == 1 && s.results() == 2,
        "resultSlots=" + s.resultSlots() + " results=" + s.results());
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit numberLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static void positivePlus() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT)),
        List.of()));
    check("admit: +# with two int lits", v.refusal() == null, String.valueOf(v.refusal()));
  }

  private static void refuseWrongArity() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1)),
            List.of(Rep.INT)),
        List.of()));
    check("admit: PR-3 wrong arity",
        v.refusal() != null && v.refusal().contains("arity"),
        String.valueOf(v.refusal()));
  }

  private static void refuseWrongResultCount() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT, Rep.INT)),
        List.of()));
    check("admit: PR-3 wrong result count",
        v.refusal() != null && v.refusal().contains("results"),
        String.valueOf(v.refusal()));
  }

  /** PR-3 plant: multi alt with two binders over a one-result primop. */
  private static void refuseMultiBinderMismatch() {
    Ident p = local("p");
    Ident q = local("q");
    Binder pb = new Binder(p, List.of(Rep.INT), false);
    Binder qb = new Binder(q, List.of(Rep.INT), false);
    CaseE c = new CaseE(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT)),
        new Binder(local("s"), List.of(Rep.INT), false),
        new AltType("multi", 1, null, null),
        List.of(new Alt("default", null, null, List.of(pb, qb),
            new LitE(numberLit("int", "0")))));
    Verdict v = admit(opBody(c, List.of()));
    check("admit: PR-3 multi binder count",
        v.refusal() != null && v.refusal().contains("binders"),
        String.valueOf(v.refusal()));

    // Control: one binder over +# is admitted.
    CaseE ok = new CaseE(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT)),
        new Binder(local("s2"), List.of(Rep.INT), false),
        new AltType("multi", 1, null, null),
        List.of(new Alt("default", null, null, List.of(pb),
            new LitE(numberLit("int", "0")))));
    Verdict vOk = admit(opBody(ok, List.of()));
    check("admit: PR-3 multi one binder control",
        vOk.refusal() == null, String.valueOf(vOk.refusal()));
  }

  private static void refuseWordPrimopGivenRef() {
    Ident x = local("x");
    Binder xb = new Binder(x, List.of(Rep.LIFTED), false);
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(new VarArg(x), intLit(1)),
            List.of(Rep.INT)),
        List.of(xb)));
    check("admit: PR-7 word primop given ref",
        v.refusal() != null && v.refusal().contains("INT"),
        String.valueOf(v.refusal()));
  }

  /** PR-7 named case: DOUBLE lane into +# must refuse (not only LIFTED). */
  private static void refuseDoubleIntoPlus() {
    Ident x = local("d");
    Binder xb = new Binder(x, List.of(Rep.DOUBLE), false);
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(new VarArg(x), intLit(1)),
            List.of(Rep.INT)),
        List.of(xb)));
    check("admit: PR-7 DOUBLE into +#",
        v.refusal() != null && v.refusal().contains("INT") && v.refusal().contains("DOUBLE"),
        String.valueOf(v.refusal()));

    Verdict vRes = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.DOUBLE)),
        List.of()));
    check("admit: PR-7 DOUBLE result on +#",
        vRes.refusal() != null && vRes.refusal().contains("DOUBLE"),
        String.valueOf(vRes.refusal()));
  }

  private static void refuseResultRepMismatch() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.LIFTED)),
        List.of()));
    check("admit: PR-7 result rep mismatch",
        v.refusal() != null && v.refusal().contains("LIFTED"),
        String.valueOf(v.refusal()));
  }

  /**
   * A8-9: emit and run a reference-lane stub Spec row in-process so the
   * aload/astore path is not dead code for Wave 1.
   */
  private static void referenceLaneEmitRun() {
    String name = "__test_ref_id#";
    Primops.Spec stub = new Primops.Spec(
        1, 1,
        List.of(Rep.LIFTED),
        List.of(Rep.LIFTED),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.astore(r[0]);
        });
    Primops.putTestSpec(name, stub);
    try {
      Primops.Spec s = Primops.spec(name);
      check("spec: test stub is ref lane", s.argIsRef(0) && s.resultIsRef(0), "");
      Object sentinel = new Object();
      Object out = emitAndRunRefIdentity(s, sentinel);
      check("emit+run: reference-lane stub returns same object",
          out == sentinel, "out=" + out);
    } catch (Throwable t) {
      check("emit+run: reference-lane stub", false, t.toString());
    } finally {
      Primops.removeTestSpec(name);
    }
  }

  /**
   * A8T-2: with ffi injected as supported, a foreign OpE must not call
   * {@link Primops#spec(String)} (unchecked throw). Behavioural — not a source grep.
   */
  private static void a8t2ForeignDoesNotCallPrimopsSpec() {
    try {
      Op foreign = new Op("foreign", "malloc", null, null, null, null, null);
      OpE body = new OpE(foreign, List.of(), List.of(Rep.LIFTED));
      Bind bind = opBody(body, List.of());
      Doc doc = doc(bind);
      // Inject ffi support so needFeature returns; Spec must not be consulted.
      Verdict v = new Admission(Map.of("M", doc), Set.of("ffi")).admitBind(doc, bind);
      check("A8T-2: foreign with ffi supported does not throw Primops.spec",
          v.refusal() == null
              || !String.valueOf(v.refusal()).contains("unsupported primop"),
          "refusal=" + v.refusal());
      // Also structural guard: Spec call lives inside case primop only.
      a8t2SpecOnlyInsidePrimopCase();
    } catch (IllegalArgumentException e) {
      check("A8T-2: foreign with ffi supported does not throw Primops.spec",
          false, "unchecked: " + e.getMessage());
    } catch (Throwable t) {
      check("A8T-2: foreign with ffi supported does not throw Primops.spec",
          !String.valueOf(t.getMessage()).contains("unsupported primop"),
          t.toString());
    }
  }

  /** Structural backup: every Primops.spec in the OpE arm is after case "primop". */
  private static void a8t2SpecOnlyInsidePrimopCase() {
    Path src = admissionSourcePath();
    if (src == null) {
      check("A8T-2: Admission.java readable for structure", false, "source not found");
      return;
    }
    try {
      String text = Files.readString(src, StandardCharsets.UTF_8);
      int ope = text.indexOf("case OpE op ->");
      int caseE = text.indexOf("case CaseE c ->", ope);
      check("A8T-2: OpE arm located", ope >= 0 && caseE > ope, "ope=" + ope + " caseE=" + caseE);
      if (ope < 0 || caseE <= ope) {
        return;
      }
      String region = text.substring(ope, caseE);
      int primopCase = region.indexOf("case \"primop\"");
      int firstSpec = region.indexOf("Primops.spec(");
      check("A8T-2: Primops.spec only after case primop",
          firstSpec > primopCase,
          "primopCase=" + primopCase + " firstSpec=" + firstSpec);
    } catch (Exception e) {
      check("A8T-2: Admission.java structure", false, e.toString());
    }
  }

  private static Path admissionSourcePath() {
    Path[] candidates = {
      Path.of("jvm/compiler/src/ghcjvm/compiler/Admission.java"),
      Path.of("../jvm/compiler/src/ghcjvm/compiler/Admission.java"),
    };
    for (Path p : candidates) {
      if (Files.isRegularFile(p)) {
        return p;
      }
    }
    return null;
  }

  /** W1.10 exception-family Spec rows: State# void + reference lanes; mask arity 2. */
  private static void exceptionFamilySpecs() {
    for (String name : List.of(
        "catch#", "raise#", "raiseIO#",
        "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#",
        "getMaskingState#")) {
      check("spec: exception family " + name, Primops.supported(name), "missing");
    }
    Primops.Spec catchSpec = Primops.spec("catch#");
    check("spec: catch# arity 3", catchSpec.arity() == 3, "arity " + catchSpec.arity());
    check("spec: catch# State# void arg",
        catchSpec.argReps().get(2).isVoid(), String.valueOf(catchSpec.argReps()));
    check("spec: catch# ref args",
        catchSpec.argIsRef(0) && catchSpec.argIsRef(1), "");
    check("spec: catch# argSlots omits State#",
        catchSpec.argSlots() == 2, "argSlots=" + catchSpec.argSlots());
    check("spec: catch# resultSlots omits State#",
        catchSpec.resultSlots() == 1, "resultSlots=" + catchSpec.resultSlots());

    Primops.Spec raise = Primops.spec("raise#");
    check("spec: raise# ref arg", raise.argIsRef(0), "");
    Primops.Spec raiseIo = Primops.spec("raiseIO#");
    check("spec: raiseIO# void State#",
        raiseIo.argReps().get(1).isVoid() && raiseIo.resultReps().get(0).isVoid(),
        String.valueOf(raiseIo.argReps()) + " / " + raiseIo.resultReps());

    for (String maskName : List.of(
        "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#")) {
      Primops.Spec mask = Primops.spec(maskName);
      check("spec: " + maskName + " arity 2", mask.arity() == 2, "arity " + mask.arity());
      check("spec: " + maskName + " results 2", mask.results() == 2, "results " + mask.results());
      check("spec: " + maskName + " [LIFTED,VOID]->[VOID,LIFTED]",
          mask.argIsRef(0) && mask.argReps().get(1).isVoid()
              && mask.resultReps().get(0).isVoid() && mask.resultIsRef(1),
          String.valueOf(mask.argReps()) + " / " + mask.resultReps());
    }

    // GHC-shaped maskAsyncExceptions# [action, void#] must admit.
    Binder actB = new Binder(local("act"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(), false); // empty reps = void
    OpE goodMask = new OpE(primop("maskAsyncExceptions#"),
        List.of(new VarArg(local("act")), new VarArg(local("s"))),
        List.of(Rep.LIFTED)); // frontend elides VOID result
    Verdict vm = admit(opBody(goodMask, List.of(actB, sB)));
    check("admit: maskAsyncExceptions# GHC shape",
        vm.refusal() == null, String.valueOf(vm.refusal()));

    // Admission: catch# with wrong arity refuses (PR-3), not an unchecked throw.
    OpE badCatch = new OpE(primop("catch#"),
        List.of(new VarArg(local("io")), new VarArg(local("h"))),
        List.of(Rep.LIFTED));
    Binder ioB = new Binder(local("io"), List.of(Rep.LIFTED), false);
    Binder hB = new Binder(local("h"), List.of(Rep.LIFTED), false);
    Verdict v = admit(opBody(badCatch, List.of(ioB, hB)));
    check("admit: catch# wrong arity",
        v.refusal() != null && v.refusal().contains("arity"),
        String.valueOf(v.refusal()));

    // Wrong-lane: catch# io as word lane (INT) must refuse.
    Binder badIo = new Binder(local("ioW"), List.of(Rep.INT), false);
    Binder h2 = new Binder(local("h2"), List.of(Rep.LIFTED), false);
    Binder s2 = new Binder(local("s2"), List.of(), false);
    OpE badLane = new OpE(primop("catch#"),
        List.of(new VarArg(local("ioW")), new VarArg(local("h2")), new VarArg(local("s2"))),
        List.of(Rep.LIFTED));
    Verdict vl = admit(opBody(badLane, List.of(badIo, h2, s2)));
    check("admit: catch# wrong lane on io",
        vl.refusal() != null && (vl.refusal().contains("expects") || vl.refusal().contains("lane")
            || vl.refusal().contains("lifted") || vl.refusal().contains("LIFTED")),
        String.valueOf(vl.refusal()));

    exceptionFamilyMatchesTable();
  }

  /**
   * Cross-check: exception-family Spec arity/results agree with the saturated
   * STG shape derived from {@code primops/generated/table.jsonl}.
   */
  private static void exceptionFamilyMatchesTable() {
    Path table = Path.of("primops/generated/table.jsonl");
    if (!Files.isRegularFile(table)) {
      table = Path.of("../primops/generated/table.jsonl");
    }
    if (!Files.isRegularFile(table)) {
      check("table cross-check: table.jsonl present", false, "missing");
      return;
    }
    try {
      Map<String, int[]> expect = new HashMap<>();
      // Saturated STG shapes (State# void counted): from TABLE type_sig + GHC dump.
      expect.put("catch#", new int[] {3, 2});
      expect.put("raise#", new int[] {1, 1});
      expect.put("raiseIO#", new int[] {2, 2});
      expect.put("maskAsyncExceptions#", new int[] {2, 2});
      expect.put("maskUninterruptible#", new int[] {2, 2});
      expect.put("unmaskAsyncExceptions#", new int[] {2, 2});
      expect.put("getMaskingState#", new int[] {1, 2});
      Set<String> seen = new HashSet<>();
      for (String line : Files.readAllLines(table, StandardCharsets.UTF_8)) {
        if (!line.contains("\"name\":")) {
          continue;
        }
        for (String name : expect.keySet()) {
          if (line.contains("\"name\":\"" + name + "\"")) {
            seen.add(name);
            Primops.Spec s = Primops.spec(name);
            int[] want = expect.get(name);
            check("table×Spec: " + name + " arity",
                s.arity() == want[0], "spec=" + s.arity() + " want=" + want[0]);
            check("table×Spec: " + name + " results",
                s.results() == want[1], "spec=" + s.results() + " want=" + want[1]);
          }
        }
      }
      check("table×Spec: all exception names present in TABLE",
          seen.containsAll(expect.keySet()), "seen=" + seen);
    } catch (Exception e) {
      check("table cross-check", false, e.toString());
    }
  }

  /** D6 / W1.10: ClassLimits refuse oversized method code with an owner name. */
  private static void sizeLimitPreCheck() {
    check("limits: METHOD_CODE_MAX", ClassLimits.METHOD_CODE_MAX == 65535, "");
    check("limits: POOL_MAX", ClassLimits.POOL_MAX == 65535, "");
    try {
      ClassLimits.requireMethodCode("Owner.binding", ClassLimits.METHOD_CODE_MAX + 1);
      check("limits: refuse oversized method", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("limits: refuse oversized method",
          f.getMessage().contains("Owner.binding")
              && f.getMessage().contains("METHOD_CODE_MAX"),
          f.getMessage());
    } catch (Throwable t) {
      check("limits: refuse oversized method", false, t.toString());
    }
    try {
      ClassLimits.requireMethodCode("ok", 100);
      check("limits: admit small method", true, "");
    } catch (Throwable t) {
      check("limits: admit small method", false, t.toString());
    }
    try {
      ClassLimits.requireMethodCount("M.f", ClassLimits.METHODS_COUNT_MAX + 1);
      check("limits: refuse method count", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("limits: refuse method count",
          f.getMessage().contains("METHODS_COUNT_MAX"), f.getMessage());
    }
  }

  /** Build a tiny class that applies {@code stub}'s emitter and invoke it. */
  private static Object emitAndRunRefIdentity(Primops.Spec stub, Object arg) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.RefLaneStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("id", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // arg in slot 0; result local in slot 1
        stub.emitter().emit(cb, new int[] {0}, new int[] {1});
        cb.aload(1);
        cb.areturn();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "id",
            java.lang.invoke.MethodType.methodType(Object.class, Object.class))
        .invoke(arg);
  }

  private static Verdict admit(Bind bind) {
    Doc doc = doc(bind);
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static Doc doc(Bind bind) {
    return new Doc(
        "u",
        "M",
        List.of(),
        List.of(new ghcjvm.compiler.Jstg.BindGroup(false, List.of(bind))),
        Map.of(),
        Map.of(),
        Map.of(),
        new Interface("0", Map.of()));
  }

  private static Bind opBody(Expr body, List<Binder> args) {
    Ident f = top("f");
    Binder fb = new Binder(f, List.of(Rep.INT), true);
    // Top-level reentrant closures must have at least one argument.
    List<Binder> params = args.isEmpty()
        ? List.of(new Binder(local("dummy"), List.of(Rep.INT), false))
        : args;
    Closure cl = new Closure("reentrant", "none", List.of(), params, body, List.of(Rep.INT));
    return new Bind(fb, cl);
  }

  private static LitArg intLit(long n) {
    return new LitArg(numberLit("int", Long.toString(n)));
  }

  private static Ident top(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident local(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, -1);
  }
}
