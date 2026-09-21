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
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * W0.8 compiler ABI freeze checks: Spec inventory digest, PR-3 / PR-7,
 * State# void slots, and a test-only reference-lane emit+run.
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
    check("spec: ABI id", Primops.SPEC_ABI.equals("ghc-jvm-spec-w0.8"), Primops.SPEC_ABI);
    check("spec: inventory digest",
        Primops.inventoryDigest().equals(Primops.SPEC_INVENTORY_DIGEST),
        "got " + Primops.inventoryDigest());
    check("spec: 240 production rows", names.size() == 240, "got " + names.size());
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
