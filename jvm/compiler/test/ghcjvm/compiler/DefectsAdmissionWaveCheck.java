// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.classfile.ClassFile;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * D-146/D-152 admission regression checks.
 *
 * <p>D-146: a {@code control0#} multi case compares the non-void alt binder
 * lanes against the op's actual normalized result bundle
 * ({@code op.resultReps()}, which carries no leading {@code void}: the
 * op-result arm refuses void lanes and {@code ContinuationFamily} lowers the
 * exact bundle), not the representative {@code Spec} ({@code resultSlots} 1).
 *
 * <p>D-152: exiting an inner scope restores the exact outer bindings, binder
 * reps, and join arities ({@code env}, {@code localReps}, {@code joinArity}
 * share one undo log); keys absent in the outer scope are removed.
 */
public final class DefectsAdmissionWaveCheck {
  private DefectsAdmissionWaveCheck() {}

  private static final String MODULE = "DefectsAdmissionWave";
  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    checks = 0;
    FAILURES.clear();
    try {
      controlBundleAdmits();
      controlBundleZeroWidthStateAdmits();
      controlBundleCountMismatchRefuses();
      controlBundleRepMismatchRefuses();
      controlBundleVoidLaneRefuses();
      controlDefaultOnlyMultiRefuses();
      letShadowRestoresOuterRep();
      letShadowedRepRefusesAfterExit();
      joinShadowRestoresOuterArity();
      caseAltShadowRestoresOuterRep();
      caseShadowedRepRefusesAfterExit();
    } catch (Throwable t) {
      check("no unexpected exception", false, String.valueOf(t));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("DEFECTS-ADMISSION-WAVE-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("DEFECTS-ADMISSION-WAVE-CHECK: FAILURES=" + FAILURES.size());
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, Object detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    } else {
      System.out.println("ok " + name);
    }
  }

  private static Ident local(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static Ident top(String name) {
    return new Ident(name, "binding", "main", MODULE, "v", name, null, 0);
  }

  private static Binder binder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder binder(Ident id, List<Rep> reps, boolean exported) {
    return new Binder(id, reps, exported);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Bind topBind(String name, List<Binder> args, Jstg.Expr body, List<Rep> typeReps) {
    return new Bind(binder(top(name), List.of(Rep.LIFTED), true),
        new Closure("reentrant", "dont-care", List.of(), args, body, typeReps, false));
  }

  private static Doc doc(Bind bind, Map<String, Jstg.Constructor> constructors) {
    return new Doc("main", MODULE, List.of(), List.of(new BindGroup(false, List.of(bind))),
        constructors, Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static Verdict admit(Doc document, Bind bind) {
    return new Admission(Map.of(document.module(), document)).admitBind(document, bind);
  }

  private static void checkAdmits(String name, Doc document, Bind bind) {
    Verdict verdict = admit(document, bind);
    check(name + " admits", verdict.refusal() == null, verdict.refusal());
  }

  private static void checkRefuses(String name, Doc document, Bind bind, String fragment) {
    Verdict verdict = admit(document, bind);
    check(name + " refuses", verdict.refusal() != null
        && verdict.refusal().contains(fragment), verdict.refusal());
  }

  // ---------------------------------------------------------- D-146 helpers

  private static final List<Rep> BUNDLE = List.of(Rep.INT, Rep.DOUBLE, Rep.LIFTED);

  /** A {@code control0#} op over tag/handler/state locals with the given result bundle. */
  private static OpE control0(Ident tag, Ident handler, Ident state, List<Rep> results) {
    return new OpE(primop("control0#"),
        List.of(new VarArg(tag), new VarArg(handler), new VarArg(state)), results, null);
  }

  private static Ident tupleCon() {
    return new Ident("Tup", "constructor", "main", MODULE, "d", "Tup", null, 1);
  }

  private static Map<String, Jstg.Constructor> tupleConstructors(int repArity) {
    return Map.of("Tup", new Jstg.Constructor(tupleCon(), null, 1, repArity, List.of(), "tuple"));
  }

  private static Jstg.Expr multiCase(OpE scrut, List<Binder> fields) {
    Alt data = new Alt("data", tupleCon(), null, fields, new LitE(intLit("42")));
    return new CaseE(scrut, binder(local("tuple"), new ArrayList<>(BUNDLE)),
        new AltType("multi", fields.size(), null, null), List.of(data));
  }

  private static Bind controlEntry(List<Rep> results, List<Binder> fields) {
    Ident tag = local("tag");
    Ident handler = local("handler");
    Ident state = local("state");
    OpE op = control0(tag, handler, state, new ArrayList<>(results));
    return topBind("entry",
        List.of(binder(tag, List.of(Rep.UNLIFTED)), binder(handler, List.of(Rep.LIFTED)),
            binder(state, List.of())),
        multiCase(op, fields), List.of(Rep.INT));
  }

  private static List<Binder> bundleBinders() {
    return List.of(binder(local("i"), List.of(Rep.INT)), binder(local("d"), List.of(Rep.DOUBLE)),
        binder(local("x"), List.of(Rep.LIFTED)));
  }

  private static void controlBundleAdmits() throws Exception {
    Bind bind = controlEntry(BUNDLE, bundleBinders());
    Doc document = doc(bind, tupleConstructors(3));
    checkAdmits("D-146 multi on control0# bundle [int,double,lifted]", document, bind);
    compileAndVerify("D-146 admitted bundle", document, bind);
  }

  /**
   * Compiles an admitted binding all the way through Codegen and runs JDK
   * bytecode verification over the emitted class bytes (the Loader.check
   * precedent minus its deployment allowlist, which is a separate product
   * surface and does not list the continuation helpers): the verifier
   * knows the class under check via an explicit self mapping and resolves
   * the rest from the runtime classes.
   */
  private static void compileAndVerify(String name, Doc document, Bind bind) throws Exception {
    // The admitted binding compiles cleanly through Codegen.
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    Verdict verdict = admit(document, bind);
    check(name + " verdict recorded", verdict.refusal() == null, verdict.refusal());
    verdicts.put(verdict.id().key(), verdict);
    Codegen codegen = new Codegen(new Admission(Map.of(document.module(), document)), document,
        verdicts);
    byte[] bytes = codegen.compile();
    // JDK bytecode verification (the Loader.check precedent minus its
    // deployment allowlist, which is a separate product surface and does
    // not list the continuation helpers): the verifier knows the class
    // under check via an explicit self mapping and resolves the rest
    // from the runtime classes.
    var model = ClassFile.of().parse(bytes);
    var self = model.thisClass().asSymbol();
    var superEntry = model.superclass().orElseThrow();
    var resolver = java.lang.classfile.ClassHierarchyResolver
        .of(List.of(), Map.of(self, superEntry.asSymbol()))
        .orElse(java.lang.classfile.ClassHierarchyResolver.defaultResolver());
    var errors = ClassFile
        .of(java.lang.classfile.ClassFile.ClassHierarchyResolverOption.of(resolver))
        .verify(bytes);
    check(name + " verifies", errors.isEmpty(), errors.toString());
    check(name + " emits checked class bytes", bytes.length > 8, bytes.length);
  }

  /**
   * P2: a zero-width {@code State#} binder ({@code []} reps) contributes zero
   * lanes, so the bundle still matches and the admitted case compiles
   * cleanly through Codegen (no {@code Codegen.Failure}). Real frontend
   * JSTG carries such binders; only singleton {@code [VOID]} is a real
   * lane and must refuse (see below).
   */
  private static void controlBundleZeroWidthStateAdmits() throws Exception {
    List<Binder> fields = new ArrayList<>();
    fields.add(binder(local("s"), List.of()));
    fields.addAll(bundleBinders());
    Bind bind = controlEntry(BUNDLE, fields);
    Doc document = doc(bind, tupleConstructors(fields.size()));
    checkAdmits("D-146 multi on control0# bundle with zero-width state binder", document, bind);
    compileAndVerify("D-146 admitted bundle with zero-width state binder", document, bind);
  }

  /**
   * P2: a singleton {@code [VOID]} binder is a real lane in
   * {@code ContinuationFamily.receiver} (it flattens every binder rep), so
   * {@code [VOID], [INT], [DOUBLE], [LIFTED]} mismatches the
   * {@code [INT, DOUBLE, LIFTED]} bundle and must refuse at admission,
   * never reaching the {@code Codegen.Failure} in {@code emitControl}.
   */
  private static void controlBundleVoidLaneRefuses() {
    List<Binder> fields = new ArrayList<>();
    fields.add(binder(local("v"), List.of(Rep.VOID)));
    fields.addAll(bundleBinders());
    Bind bind = controlEntry(BUNDLE, fields);
    checkRefuses("D-146 void lane against bundle", doc(bind, tupleConstructors(fields.size())),
        bind, "control0#");
  }

  /** A {@code control0#} multi case with only a {@code default} alternative. */
  private static Jstg.Expr defaultOnlyMultiCase(OpE scrut) {
    Alt fallback = new Alt("default", null, null, List.of(), new LitE(intLit("42")));
    return new CaseE(scrut, binder(local("tuple"), new ArrayList<>(BUNDLE)),
        new AltType("multi", 0, null, null), List.of(fallback));
  }

  /**
   * P2: {@code ContinuationFamily.receiver} throws {@code
   * "control0#: multi-value case without a data alternative"} when the last
   * alternative is not {@code "data"}, so a {@code default}-only multi case
   * must refuse at admission.
   */
  private static void controlDefaultOnlyMultiRefuses() {
    Ident tag = local("tag");
    Ident handler = local("handler");
    Ident state = local("state");
    OpE op = control0(tag, handler, state, new ArrayList<>(BUNDLE));
    Bind bind = topBind("entry",
        List.of(binder(tag, List.of(Rep.UNLIFTED)), binder(handler, List.of(Rep.LIFTED)),
            binder(state, List.of())),
        defaultOnlyMultiCase(op), List.of(Rep.INT));
    checkRefuses("D-146 default-only multi on control0#", doc(bind, Map.of()), bind,
        "data alternative");
  }

  private static void controlBundleCountMismatchRefuses() {
    List<Binder> two = List.of(binder(local("i"), List.of(Rep.INT)),
        binder(local("d"), List.of(Rep.DOUBLE)));
    Bind bind = controlEntry(BUNDLE, two);
    checkRefuses("D-146 two binders against three bundle lanes", doc(bind, tupleConstructors(2)),
        bind, "control0#");
  }

  private static void controlBundleRepMismatchRefuses() {
    List<Binder> wrong = List.of(binder(local("i"), List.of(Rep.INT)),
        binder(local("d"), List.of(Rep.INT)), binder(local("x"), List.of(Rep.LIFTED)));
    Bind bind = controlEntry(BUNDLE, wrong);
    checkRefuses("D-146 wrong middle lane against bundle", doc(bind, tupleConstructors(3)), bind,
        "control0#");
  }

  // ---------------------------------------------------------- D-152 helpers

  /** A non-recursive function-valued let binding for {@code id} (never applied). */
  private static Bind funValue(String name, List<Rep> binderReps, String argName, List<Rep> argReps,
      Jstg.Expr rhsBody) {
    return new Bind(binder(local(name), new ArrayList<>(binderReps), false),
        new Closure("reentrant", "dont-care", List.of(), List.of(binder(local(argName), argReps)),
            rhsBody, List.of(Rep.LIFTED), false));
  }

  private static OpE intAdd(Arg left, Arg right) {
    return new OpE(primop("+#"), List.of(left, right), List.of(Rep.INT), null);
  }

  private static void letShadowRestoresOuterRep() {
    Ident x = local("x");
    // Inner non-recursive let shadows outer x :: Int# with binder reps [float].
    Jstg.Expr inner = new Jstg.LetE(false, false,
        List.of(funValue("x", List.of(Rep.FLOAT), "a", List.of(Rep.FLOAT),
            new LitE(intLit("0")))),
        new LitE(intLit("0")));
    Jstg.Expr scrut = inner;
    Jstg.Expr cont = intAdd(new VarArg(x), new LitArg(intLit("0")));
    Jstg.Expr body = new CaseE(scrut, binder(local("cv"), List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT), List.of(new Alt("default", null, null, List.of(), cont)));
    Bind bind = topBind("entry", List.of(binder(x, List.of(Rep.INT))), body, List.of(Rep.INT));
    checkAdmits("D-152 outer Int# visible after inner float let exits", doc(bind, Map.of()), bind);
  }

  private static void letShadowedRepRefusesAfterExit() {
    Ident x = local("x");
    // Same shape with outer x :: Double#: the stale inner [int] rep must not
    // admit a use that needs the outer rep.
    Jstg.Expr inner = new Jstg.LetE(false, false,
        List.of(funValue("x", List.of(Rep.INT), "a", List.of(Rep.INT), new LitE(intLit("0")))),
        new LitE(intLit("0")));
    Jstg.Expr cont = intAdd(new VarArg(x), new LitArg(intLit("0")));
    Jstg.Expr body = new CaseE(inner, binder(local("cv"), List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT), List.of(new Alt("default", null, null, List.of(), cont)));
    Bind bind = topBind("entry", List.of(binder(x, List.of(Rep.DOUBLE))), body, List.of(Rep.INT));
    checkRefuses("D-152 stale inner int rep refused after exit", doc(bind, Map.of()), bind, "+#");
  }

  /** A join binding: a {@code noEscape} closure with the given argument reps. */
  private static Bind join(String name, List<Rep> argReps) {
    List<Binder> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      args.add(binder(local("p" + i + name), List.of(argReps.get(i))));
    }
    return new Bind(binder(local(name), List.of(Rep.LIFTED), false),
        new Closure("reentrant", "dont-care", List.of(), args, new LitE(intLit("0")),
            List.of(Rep.INT), false));
  }

  private static Bind joinEntry(int jumpArgs) {
    Ident entry = local("entry");
    List<Arg> jump = new ArrayList<>();
    for (int i = 0; i < jumpArgs; i++) {
      jump.add(new LitArg(intLit("0")));
    }
    // Outer join j of arity 2; u's body opens an inner join j of arity 1
    // whose scope exits before the jump to j.
    Jstg.Expr innerJoin = new Jstg.LetE(true, false, List.of(join("j", List.of(Rep.INT))),
        new LitE(intLit("0")));
    Bind u = funValue("u", List.of(Rep.LIFTED), "a", List.of(Rep.FLOAT), innerJoin);
    Jstg.Expr body = new Jstg.LetE(false, false, List.of(u), new App(local("j"), jump));
    Jstg.Expr outer = new Jstg.LetE(true, false,
        List.of(join("j", List.of(Rep.INT, Rep.INT))), body);
    return topBind("entry", List.of(binder(entry, List.of())), outer, List.of(Rep.LIFTED));
  }

  private static void joinShadowRestoresOuterArity() {
    Bind two = joinEntry(2);
    checkAdmits("D-152 2-arg jump after inner arity-1 join exits", doc(two, Map.of()), two);
    Bind one = joinEntry(1);
    checkRefuses("D-152 stale inner arity-1 jump refused after exit", doc(one, Map.of()), one,
        "arity");
  }

  private static Ident conC() {
    return new Ident("C", "constructor", "main", MODULE, "d", "C", null, 1);
  }

  private static Map<String, Jstg.Constructor> conConstructors() {
    return Map.of("C", new Jstg.Constructor(conC(), null, 1, 1, List.of(Rep.INT), null));
  }

  private static Bind caseEntry(Jstg.Expr tail) {
    Ident x = local("x");
    Ident subject = local("subject");
    Alt first = new Alt("data", conC(), null, List.of(binder(x, List.of(Rep.DOUBLE))),
        new LitE(intLit("0")));
    Alt second = new Alt("data", conC(), null, List.of(binder(local("y"), List.of(Rep.INT))), tail);
    Jstg.Expr body = new CaseE(new App(subject, List.of()), binder(local("cv"), List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null), List.of(first, second));
    return topBind("entry", List.of(binder(x, List.of(Rep.INT)), binder(subject, List.of(Rep.LIFTED))),
        body, List.of(Rep.INT));
  }

  private static void caseAltShadowRestoresOuterRep() {
    Ident x = local("x");
    Bind bind = caseEntry(intAdd(new VarArg(x), new LitArg(intLit("0"))));
    checkAdmits("D-152 outer Int# intact in sibling alternative", doc(bind, conConstructors()),
        bind);
  }

  private static void caseShadowedRepRefusesAfterExit() {
    Ident x = local("x");
    // Sibling use demanding the shadowed Double# rep must refuse: x is Int# there.
    Bind bind = caseEntry(new OpE(primop("plusFloat#"),
        List.of(new VarArg(x), new VarArg(x)), List.of(Rep.FLOAT), null));
    checkRefuses("D-152 shadowed double rep refused in sibling", doc(bind, conConstructors()), bind,
        "plusFloat#");
  }
}
