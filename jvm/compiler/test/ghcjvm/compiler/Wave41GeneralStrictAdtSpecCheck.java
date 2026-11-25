// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * WO-PERF-G2: general recursive strict-ADT constructor specialization and
 * scalar unpacking (INV-QUAL-006, INV-QUAL-007).
 *
 * <p>Covers the general admission + direct-lowering contract for recursive
 * functions that scrutinize multi-constructor strict ADTs with mixed scalar
 * ({@code Int#}/{@code Word#}) and pointer/child fields and allocate strict
 * ADT constructors on return: dependency-driven helper/join bootstrap (no
 * benchmark, module, symbol, type, or constructor-name special-casing),
 * bounded {@code invokestatic} recursion with safe-point bounce
 * (INV-STACK-001..005), direct typed field reads/allocations, exact Haskell
 * laziness, and {@code Loader.verify} acceptance (INV-QUAL-002).
 *
 * <p>INV-QUAL-007 triad legs, each explicitly labeled below:
 * <ul>
 *   <li>regression leg: exact reproducers of multi-constructor strict-ADT
 *   recursive insert/balance/lookup/fold (a {@code $wbalance}-shaped
 *   balancing helper with a state-token fail join, a
 *   {@code $wblackHeight}-shaped height worker with fellow-capturing
 *   joins, plus lookup/insert/sum shapes) proving direct lowering
 *   admission plus exact semantic equivalence with the generic
 *   interpreter/eval path.</li>
 *   <li>positive (+) leg: valid boundary and general-corpus cases — empty
 *   trees, single-node trees, deep trees hitting the bounded recursion
 *   bounce cleanly without {@code StackOverflowError} (INV-STACK-005),
 *   mixed unboxed {@code Int#}/{@code Word#} plus boxed fields, a second
 *   ADT shape proving no type-name coupling, and mutual recursion.</li>
 *   <li>negative (-) leg: deterministic refusal/fallback — a
 *   {@code Double#} field fails closed at admission, an unknown call
 *   target refuses, malformed constructor/case shapes refuse, and a lazy
 *   bottom child is never forced eagerly (exact equivalence with the
 *   generic path, 0 miscompilations, 0 {@code VerifyError}s).</li>
 * </ul>
 */
public final class Wave41GeneralStrictAdtSpecCheck {
  private Wave41GeneralStrictAdtSpecCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionAdmission();
    regressionEmission();
    regressionRuntime();
    positiveBoundary();
    positiveShapes();
    positiveDeep();
    negativeRefusals();
    negativeLaziness();
    histogramContract();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave41-general-strict-adt-spec: all green");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG harness

  private static final String M = "M41";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", M, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", M, "d", name, null, -1);
  }

  /**
   * A nullary constructor referenced as a *value* (color fields, empty
   * trees) carries a binding identity, exactly like the exporter emits:
   * the static binder the program binds at top level.
   */
  private static Ident valIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", M, "v", name, null, -1);
  }

  /** Wired unboxed unit (state token) as a call argument, mirroring export. */
  private static Ident unitIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "(##)");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Types", "v",
        "(##)", null, -1);
  }

  private static Ident ihashIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "I#");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", "I#", null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  private record Ctors(Ident e, Ident t5, Ident r, Ident b, Ident nothing, Ident just, Ident un,
      Ident uc, Ident d0, Ident d1, Ident ihash, Ident ve, Ident vr, Ident vb,
      Map<String, Constructor> table) {}

  private static Ctors ctors() {
    Ident e = conIdent("E");
    Ident t5 = conIdent("T5");
    Ident r = conIdent("R");
    Ident b = conIdent("B");
    Ident nothing = conIdent("Nothing");
    Ident just = conIdent("Just");
    Ident un = conIdent("UN");
    Ident uc = conIdent("UC");
    Ident d0 = conIdent("D0");
    Ident d1 = conIdent("D1");
    Ident ihash = ihashIdent();
    Ident ve = valIdent("E");
    Ident vr = valIdent("R");
    Ident vb = valIdent("B");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(e.key(), new Constructor(e, null, 0, 0, List.of(), null));
    table.put(t5.key(), new Constructor(t5, null, 1, 5,
        List.of(Rep.LIFTED, Rep.LIFTED, Rep.INT, Rep.INT, Rep.LIFTED), null));
    table.put(r.key(), new Constructor(r, null, 0, 0, List.of(), null));
    table.put(b.key(), new Constructor(b, null, 1, 0, List.of(), null));
    table.put(nothing.key(), new Constructor(nothing, null, 0, 0, List.of(), null));
    // Just carries a lifted (boxed) Int, exactly like the strict-ADT
    // occurrences in real code: the field lane is LIFTED, not INT.
    table.put(just.key(), new Constructor(just, null, 1, 1, List.of(Rep.LIFTED), null));
    table.put(un.key(), new Constructor(un, null, 0, 0, List.of(), null));
    table.put(uc.key(), new Constructor(uc, null, 1, 3,
        List.of(Rep.WORD, Rep.LIFTED, Rep.LIFTED), null));
    table.put(d0.key(), new Constructor(d0, null, 0, 0, List.of(), null));
    table.put(d1.key(), new Constructor(d1, null, 1, 2,
        List.of(Rep.DOUBLE, Rep.LIFTED), null));
    table.put(ihash.key(), new Constructor(ihash, null, 1, 1, List.of(Rep.INT), null));
    return new Ctors(e, t5, r, b, nothing, just, un, uc, d0, d1, ihash, ve, vr, vb, table);
  }

  private static Doc docOf(List<Bind> binds, Map<String, Constructor> ctors) {
    // The state token is a zero-width external, exactly like the exporter
    // declares it: a con-worker external with no reps.
    Ident unit = unitIdent();
    Map<String, Jstg.External> externals = new LinkedHashMap<>();
    externals.put(unit.key(),
        new Jstg.External(unit, 0, "constructor", "con-worker", List.of(), false));
    return new Doc("u", M, List.of(), List.of(new BindGroup(true, binds)), ctors, Map.of(),
        externals, new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  /**
   * Nullary-constructor static bindings ({@code E}, {@code R}, {@code B}),
   * exactly as the exporter materializes them: an exported lifted binder
   * over an argument-free constructor RHS. Worker and driver bodies
   * reference these identities as values (color fields, empty trees), so
   * the program must bind them.
   */
  private static List<Bind> staticBinds(Ctors ct) {
    List<Bind> binds = new ArrayList<>();
    List<Ident> vals = List.of(ct.ve(), ct.vr(), ct.vb());
    List<Ident> cons = List.of(ct.e(), ct.r(), ct.b());
    for (int k = 0; k < vals.size(); k++) {
      binds.add(new Bind(new Binder(vals.get(k), LIFTED, true),
          new ConRhs("dont-care", cons.get(k), List.of(), List.of())));
    }
    return binds;
  }

  // ------------------------------------------------------- module under test

  private record MIds(Ident bal, Ident hgt, Ident lkp, Ident ins, Ident sumT, Ident mutA,
      Ident mutB, Ident cntT, Ident cntU, Ident runBal, Ident runHgt, Ident runLkp, Ident runIns,
      Ident runSum, Ident runMut, Ident runCntT, Ident runCntU, Ident negDouble,
      Ident negUnknown, Ident unknownFun) {}

  private static MIds ids() {
    return new MIds(gid("bal"), gid("hgt"), gid("lkp"), gid("ins"), gid("sumT"), gid("mutA"),
        gid("mutB"), gid("cntT"), gid("cntU"), gid("runBal"), gid("runHgt"), gid("runLkp"),
        gid("runIns"), gid("runSum"), gid("runMut"), gid("runCntT"), gid("runCntU"),
        gid("negDouble"), gid("negUnknown"), gid("unknownFun"));
  }

  /**
   * The full G2 regression module: balance/height reproducers above plus
   * lookup, insert (which calls {@code bal}, pinning the admitted-caller
   * helper rule), fold, mutual recursion, a second ADT shape, drivers, and
   * the negative-shape closures (analyzed but never emitted through a
   * worker).
   */
  private static List<Bind> moduleBinds(MIds id, Ctors ct) {
    List<Bind> binds = new ArrayList<>();
    binds.addAll(staticBinds(ct));
    binds.add(balBind(id, ct));
    binds.add(hgtBind(id, ct));
    binds.add(lkpBind(id, ct));
    binds.add(insBind(id, ct));
    binds.add(sumTBind(id, ct));
    binds.add(mutABind(id, ct));
    binds.add(mutBBind(id, ct));
    binds.add(cntTBind(id, ct));
    binds.add(cntUBind(id, ct));
    binds.add(runBalBind(id, ct));
    binds.add(runHgtBind(id, ct));
    binds.add(runLkpBind(id, ct));
    binds.add(runInsBind(id, ct));
    binds.add(runSumBind(id, ct));
    binds.add(runMutBind(id, ct));
    binds.add(runCntTBind(id, ct));
    binds.add(runCntUBind(id, ct));
    return binds;
  }

  /**
   * INV-QUAL-007 negative (-) leg shapes: analyzed but never code-generated
   * through a worker. Each must refuse worker admission deterministically
   * (fail-closed layers, no crashes): a {@code Double#} field (lane gate),
   * a call to an unknown target, a malformed constructor application, a
   * malformed data case, and an unadmitted primop. These live in their own
   * document because general (non-worker) admission already refuses some
   * of them; the worker layers below are what this check pins.
   */
  private static List<Bind> negModuleBinds(MIds id, Ctors ct) {
    List<Bind> binds = new ArrayList<>();
    binds.add(negDoubleBind(id, ct));
    binds.add(negUnknownBind(id, ct));
    binds.add(negConArityBind(id, ct));
    binds.add(negCaseArityBind(id, ct));
    binds.add(negPrimopBind(id, ct));
    return binds;
  }

  /**
   * INV-QUAL-007 regression leg (balance reproducer): {@code bal} mirrors
   * the recursive strict-ADT balancing helper (5-field mixed-constructor
   * scrutinee, nested data cases, constructor allocation on return, plus a
   * void-formal state-token fail join called from the color arm). Before
   * the G2 bootstrap fix this exact shape refused with
   * {@code TARGETS_UNRESOLVED} on the join while the join waited on an
   * admitted caller; after the fix both admit.
   */
  private static Bind balBind(MIds id, Ctors ct) {
    Ident col = lid("bCol");
    Ident t = lid("bT");
    Ident xk = lid("bXk");
    Ident xv = lid("bXv");
    Ident b = lid("bB");
    Ident wild = lid("bWild");
    Ident fail = lid("fail");
    Ident voidArg = unitIdent();
    Ident fc = lid("fC");
    Ident fa = lid("fA");
    Ident fyk = lid("fYk");
    Ident fyv = lid("fYv");
    Ident fd = lid("fD");
    Ident fw = lid("fW");
    Ident fw2 = lid("fW2");
    Ident sat = lid("fSat");
    // sat = T5 B a yk yv d, then case sat of { default -> T5 R sat xk xv b }:
    // the floated-constructor case shape every balance arm carries.
    Expr ret = new CaseE(new App(sat, List.of()), localBinder(fw2, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(ct.t5(),
                List.of(new VarArg(ct.vr()), new VarArg(sat), new VarArg(xk), new VarArg(xv),
                    new VarArg(b)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.INT),
                    List.of(Rep.INT), List.of(Rep.LIFTED))))));
    Expr inR = new CaseE(new App(fa, List.of()), localBinder(fw, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(), ret)));
    Expr rArm = new CaseE(new App(fc, List.of()), localBinder(lid("fCw"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.r(), null, List.of(),
                new LetE(false, false,
                    List.of(new Bind(localBinder(sat, LIFTED),
                        new ConRhs("none", ct.t5(),
                            List.of(new VarArg(ct.vb()), new VarArg(fa), new VarArg(fyk),
                                new VarArg(fyv), new VarArg(fd)),
                            List.of()))),
                    inR)),
            new Alt("default", null, null, List.of(),
                new ConE(ct.t5(),
                    List.of(new VarArg(ct.vb()), new VarArg(t), new VarArg(xk), new VarArg(xv),
                        new VarArg(b)),
                    List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.INT),
                        List.of(Rep.INT), List.of(Rep.LIFTED))))));
    Expr failBody = new CaseE(new App(t, List.of()), localBinder(lid("fTw"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(),
                new ConE(ct.t5(),
                    List.of(new VarArg(ct.vb()), new VarArg(t), new VarArg(xk), new VarArg(xv),
                        new VarArg(b)),
                    List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.INT),
                        List.of(Rep.INT), List.of(Rep.LIFTED)))),
            new Alt("data", ct.t5(), null,
                List.of(localBinder(fc, LIFTED), localBinder(fa, LIFTED),
                    localBinder(fyk, INT), localBinder(fyv, INT), localBinder(fd, LIFTED)),
                rArm)));
    Closure failCl = new Closure("jumped-to", "none", List.of(t, xk, xv, b),
        List.of(new Binder(
            new Ident(Json.render(Map.of("entity", "binding", "name", "void", "ns", "v",
                "ord", 0)), "binding", "u", null, "v", "void", null, 0),
            List.of(), false)),
        failBody, LIFTED, false);
    Expr body = new CaseE(new App(col, List.of()), localBinder(wild, LIFTED), alg(),
        List.of(
            new Alt("data", ct.r(), null, List.of(),
                new ConE(ct.t5(),
                    List.of(new VarArg(ct.vr()), new VarArg(t), new VarArg(xk), new VarArg(xv),
                        new VarArg(b)),
                    List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.INT),
                        List.of(Rep.INT), List.of(Rep.LIFTED)))),
            new Alt("data", ct.b(), null, List.of(),
                new LetE(true, false, List.of(new Bind(localBinder(fail, LIFTED), failCl)),
                    new App(fail, List.of(new VarArg(voidArg)))))));
    return fun(id.bal(),
        List.of(localBinder(col, LIFTED), localBinder(t, LIFTED), localBinder(xk, INT),
            localBinder(xv, INT), localBinder(b, LIFTED)),
        LIFTED, body);
  }

  /**
   * INV-QUAL-007 regression leg (height reproducer): {@code hgt} mirrors
   * the recursive height worker (nullary/5-field cases, word result, two
   * let-no-escape joins where the argument-carrying join captures the
   * fellow zero-arg join). Before G2 the joins deadlocked the same way;
   * after the fix the worker plus both joins admit.
   */
  private static Bind hgtBind(MIds id, Ctors ct) {
    Ident t = lid("hT");
    Ident c = lid("hC");
    Ident a = lid("hA");
    Ident xk = lid("hXk");
    Ident xv = lid("hXv");
    Ident b = lid("hB");
    Ident j = lid("j");
    Ident jr = lid("jr");
    Ident y = lid("jrY");
    Ident xa = lid("jXa");
    Ident xb = lid("jXb");
    Ident jw = lid("jrW");
    // j = {a,b}: case hgt a of { default xa -> case hgt b of { default xb -> xa +# xb } }.
    Closure jCl = new Closure("jumped-to", "none", List.of(a, b), List.of(),
        new CaseE(new App(id.hgt(), List.of(new VarArg(a))), localBinder(xa, INT), primInt(),
            List.of(new Alt("default", null, null, List.of(),
                new CaseE(new App(id.hgt(), List.of(new VarArg(b))), localBinder(xb, INT),
                    primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new OpE(primop("+#"), List.of(new VarArg(xa), new VarArg(xb)), INT,
                            null))))))),
        INT, false);
    // jr = {j,b} (fellow j pruned, b captured): case j of { default w -> y +# w }.
    Closure jrCl = new Closure("jumped-to", "none", List.of(j, b),
        List.of(localBinder(y, INT)),
        new CaseE(new App(j, List.of()), localBinder(jw, INT), primInt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(y), new VarArg(jw)), INT, null)))),
        INT, false);

    // The joins nest in the arms that dominate their uses (exactly like
    // STG floats them): j in the T5 arm so the case binders a/b are in
    // scope for its candidate, jr in the R arm where j is visible.
    Expr tArm = new LetE(true, false, List.of(new Bind(localBinder(j, LIFTED), jCl)),
        new CaseE(new App(c, List.of()), localBinder(lid("hCw"), LIFTED), alg(),
            List.of(
                new Alt("data", ct.r(), null, List.of(),
                    new LetE(true, false,
                        List.of(new Bind(localBinder(jr, LIFTED), jrCl)),
                        new App(jr, List.of(new LitArg(intLit("0")))))),
                new Alt("data", ct.b(), null, List.of(),
                    new App(j, List.of())))));
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("hW"), LIFTED), alg(),
            List.of(
                new Alt("data", ct.e(), null, List.of(), new LitE(intLit("0"))),
                new Alt("data", ct.t5(), null,
                    List.of(localBinder(c, LIFTED), localBinder(a, LIFTED),
                        localBinder(xk, INT), localBinder(xv, INT), localBinder(b, LIFTED)),
                    tArm)));
    return fun(id.hgt(), List.of(localBinder(t, LIFTED)), INT, body);
  }

  /**
   * INV-QUAL-007 regression leg (lookup reproducer): {@code lkp} mirrors
   * the strict-ADT lookup worker (mixed-constructor case, unboxed key
   * comparisons, {@code I#} reboxing plus {@code Just} allocation on the
   * hit path, direct recursion on miss paths).
   */
  private static Bind lkpBind(MIds id, Ctors ct) {
    Ident k = lid("lK");
    Ident t = lid("lT");
    Ident c = lid("lC");
    Ident a = lid("lA");
    Ident xk = lid("lXk");
    Ident xv = lid("lXv");
    Ident b = lid("lB");
    Ident ib = lid("lIb");
    Expr hit = new LetE(false, false,
        List.of(new Bind(localBinder(ib, LIFTED),
            new ConRhs("none", ct.ihash(), List.of(new VarArg(xv)), List.of()))),
        new ConE(ct.just(), List.of(new VarArg(ib)), List.of(List.of(Rep.LIFTED))));
    Expr goR = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(k), new VarArg(xk)), INT, null),
        localBinder(lid("lC2"), INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(),
            new App(id.lkp(), List.of(new VarArg(k), new VarArg(b)))),
            new Alt("default", null, null, List.of(), hit)));
    Expr goL = new CaseE(
        new OpE(primop("<#"), List.of(new VarArg(k), new VarArg(xk)), INT, null),
        localBinder(lid("lC1"), INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(),
            new App(id.lkp(), List.of(new VarArg(k), new VarArg(a)))),
            new Alt("default", null, null, List.of(), goR)));
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("lW"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(),
                new ConE(ct.nothing(), List.of(), List.of())),
            new Alt("data", ct.t5(), null,
                List.of(localBinder(c, LIFTED), localBinder(a, LIFTED),
                    localBinder(xk, INT), localBinder(xv, INT), localBinder(b, LIFTED)),
                goL)));
    return fun(id.lkp(), List.of(localBinder(k, INT), localBinder(t, LIFTED)), LIFTED, body);
  }

  /**
   * INV-QUAL-007 regression leg (insert reproducer): {@code ins} is the
   * self-recursive insert worker. It calls {@code bal} on both rebuild
   * paths, which pins the admitted-caller helper rule the G2 fix restores.
   */
  private static Bind insBind(MIds id, Ctors ct) {
    Ident k = lid("iK");
    Ident t = lid("iT");
    Ident c = lid("iC");
    Ident a = lid("iA");
    Ident xk = lid("iXk");
    Ident xv = lid("iXv");
    Ident b = lid("iB");
    Ident nl = lid("iNl");
    Ident nr = lid("iNr");
    List<Arg> t5args = List.of(new VarArg(ct.vb()), new VarArg(ct.ve()), new VarArg(k),
        new VarArg(k), new VarArg(ct.ve()));
    List<List<Rep>> t5reps = List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED),
        List.of(Rep.INT), List.of(Rep.INT), List.of(Rep.LIFTED));
    Expr goR = new CaseE(new App(id.ins(), List.of(new VarArg(k), new VarArg(b))),
        localBinder(nr, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(),
            new App(id.bal(), List.of(new VarArg(c), new VarArg(a), new VarArg(xk),
                new VarArg(xv), new VarArg(nr))))));
    Expr goL = new CaseE(new App(id.ins(), List.of(new VarArg(k), new VarArg(a))),
        localBinder(nl, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(),
            new App(id.bal(), List.of(new VarArg(c), new VarArg(nl), new VarArg(xk),
                new VarArg(xv), new VarArg(b))))));
    Expr lt = new CaseE(
        new OpE(primop("<#"), List.of(new VarArg(k), new VarArg(xk)), INT, null),
        localBinder(lid("iC2"), INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), goL),
            new Alt("default", null, null, List.of(), goR)));
    Expr eq = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(k), new VarArg(xk)), INT, null),
        localBinder(lid("iC1"), INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(),
                new ConE(ct.t5(),
                    List.of(new VarArg(c), new VarArg(a), new VarArg(xk), new VarArg(k),
                        new VarArg(b)),
                    t5reps)),
            new Alt("default", null, null, List.of(), lt)));
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("iW"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(), new ConE(ct.t5(), t5args, t5reps)),
            new Alt("data", ct.t5(), null,
                List.of(localBinder(c, LIFTED), localBinder(a, LIFTED),
                    localBinder(xk, INT), localBinder(xv, INT), localBinder(b, LIFTED)),
                eq)));
    return fun(id.ins(), List.of(localBinder(k, INT), localBinder(t, LIFTED)), LIFTED, body);
  }

  /**
   * INV-QUAL-007 regression leg (fold reproducer): {@code sumT} threads an
   * unboxed accumulator through nested recursive calls (a call in
   * scrutinee position plus primop over the unboxed result).
   */
  private static Bind sumTBind(MIds id, Ctors ct) {
    Ident acc = lid("sAcc");
    Ident t = lid("sT");
    Ident a = lid("sA");
    Ident b = lid("sB");
    Ident xk = lid("sXk");
    Ident xv = lid("sXv");
    Ident c = lid("sC");
    Ident sb = lid("sSb");
    Ident s2 = lid("sS2");
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("sW"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(), new App(acc, List.of())),
            new Alt("data", ct.t5(), null,
                List.of(localBinder(c, LIFTED), localBinder(a, LIFTED),
                    localBinder(xk, INT), localBinder(xv, INT), localBinder(b, LIFTED)),
                new CaseE(new App(id.sumT(), List.of(new VarArg(acc), new VarArg(b))),
                    localBinder(sb, INT), primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("+#"),
                                List.of(new VarArg(xk), new VarArg(xv)), INT, null),
                            localBinder(s2, INT), primInt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(id.sumT(),
                                    List.of(new VarArg(s2), new VarArg(a))))))))))));
    return fun(id.sumT(), List.of(localBinder(acc, INT), localBinder(t, LIFTED)), INT, body);
  }

  /**
   * Positive (+) leg (mutual recursion): {@code mutA}/{@code mutB} form a
   * two-node SCC over the strict ADT. Both members need an external caller
   * (the driver); the fixpoint must admit the whole SCC.
   */
  private static Bind mutABind(MIds id, Ctors ct) {
    Ident t = lid("maT");
    Ident c = lid("maC");
    Ident a = lid("maA");
    Ident xk = lid("maXk");
    Ident xv = lid("maXv");
    Ident b = lid("maB");
    Ident m2 = lid("maM2");
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("maW"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", ct.t5(), null,
                List.of(localBinder(c, LIFTED), localBinder(a, LIFTED),
                    localBinder(xk, INT), localBinder(xv, INT), localBinder(b, LIFTED)),
                new CaseE(new App(id.mutB(), List.of(new VarArg(a))), localBinder(m2, INT),
                    primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new OpE(primop("+#"), List.of(new VarArg(m2), new VarArg(xk)), INT,
                            null)))))));
    return fun(id.mutA(), List.of(localBinder(t, LIFTED)), INT, body);
  }

  private static Bind mutBBind(MIds id, Ctors ct) {
    Ident t = lid("mbT");
    Ident c = lid("mbC");
    Ident a = lid("mbA");
    Ident xk = lid("mbXk");
    Ident xv = lid("mbXv");
    Ident b = lid("mbB");
    Ident m2 = lid("mbM2");
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("mbW"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(), new LitE(intLit("1"))),
            new Alt("data", ct.t5(), null,
                List.of(localBinder(c, LIFTED), localBinder(a, LIFTED),
                    localBinder(xk, INT), localBinder(xv, INT), localBinder(b, LIFTED)),
                new CaseE(new App(id.mutA(), List.of(new VarArg(b))), localBinder(m2, INT),
                    primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new OpE(primop("+#"), List.of(new VarArg(m2), new VarArg(xv)), INT,
                            null)))))));
    return fun(id.mutB(), List.of(localBinder(t, LIFTED)), INT, body);
  }

  /**
   * Positive (+) leg (second ADT shape): {@code cntT} counts {@code T5}
   * nodes while {@code cntU} counts {@code UC} nodes with an identical
   * worker pattern. Admission keys on field layout, never on type or
   * constructor names, so both admit.
   */
  private static Bind cntTBind(MIds id, Ctors ct) {
    Ident t = lid("ctT");
    Ident c = lid("ctC");
    Ident a = lid("ctA");
    Ident xk = lid("ctXk");
    Ident xv = lid("ctXv");
    Ident b = lid("ctB");
    Ident ca = lid("ctCa");
    Ident cb = lid("ctCb");
    Ident s = lid("ctS");
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("ctW"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.e(), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", ct.t5(), null,
                List.of(localBinder(c, LIFTED), localBinder(a, LIFTED),
                    localBinder(xk, INT), localBinder(xv, INT), localBinder(b, LIFTED)),
                new CaseE(new App(id.cntT(), List.of(new VarArg(a))), localBinder(ca, INT),
                    primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new App(id.cntT(), List.of(new VarArg(b))),
                            localBinder(cb, INT), primInt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new CaseE(
                                    new OpE(primop("+#"),
                                        List.of(new VarArg(ca), new VarArg(cb)), INT, null),
                                    localBinder(s, INT), primInt(),
                                    List.of(new Alt("default", null, null, List.of(),
                                        new OpE(primop("+#"),
                                            List.of(new VarArg(s), new LitArg(intLit("1"))),
                                            INT, null)))))))))))));
    return fun(id.cntT(), List.of(localBinder(t, LIFTED)), INT, body);
  }

  private static Bind cntUBind(MIds id, Ctors ct) {
    Ident u = lid("cuU");
    Ident w = lid("cuW");
    Ident l = lid("cuL");
    Ident r = lid("cuR");
    Ident cl = lid("cuCl");
    Ident cr = lid("cuCr");
    Ident s = lid("cuS");
    Expr body = new CaseE(new App(u, List.of()), localBinder(lid("cuWw"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.un(), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", ct.uc(), null,
                List.of(localBinder(w, WORD), localBinder(l, LIFTED), localBinder(r, LIFTED)),
                new CaseE(new App(id.cntU(), List.of(new VarArg(l))), localBinder(cl, INT),
                    primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new App(id.cntU(), List.of(new VarArg(r))),
                            localBinder(cr, INT), primInt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new CaseE(
                                    new OpE(primop("+#"),
                                        List.of(new VarArg(cl), new VarArg(cr)), INT, null),
                                    localBinder(s, INT), primInt(),
                                    List.of(new Alt("default", null, null, List.of(),
                                        new OpE(primop("+#"),
                                            List.of(new VarArg(s), new LitArg(intLit("1"))),
                                            INT, null)))))))))))));
    return fun(id.cntU(), List.of(localBinder(u, LIFTED)), INT, body);
  }

  // Drivers: non-recursive entries that call the workers (external callers
  // for the SCC gates) and serve as runtime entry points. Each stays eager.

  private static Bind runBalBind(MIds id, Ctors ct) {
    Ident t = lid("rbT");
    Expr body = new App(id.bal(),
        List.of(new VarArg(ct.vb()), new VarArg(t), new LitArg(intLit("3")),
            new LitArg(intLit("4")), new VarArg(ct.ve())));
    return fun(id.runBal(), List.of(localBinder(t, LIFTED)), LIFTED, body);
  }

  private static Bind runHgtBind(MIds id, Ctors ct) {
    Ident t = lid("rhT");
    return fun(id.runHgt(), List.of(localBinder(t, LIFTED)), INT,
        new App(id.hgt(), List.of(new VarArg(t))));
  }

  private static Bind runLkpBind(MIds id, Ctors ct) {
    Ident k = lid("rlK");
    Ident t = lid("rlT");
    return fun(id.runLkp(), List.of(localBinder(k, INT), localBinder(t, LIFTED)), LIFTED,
        new App(id.lkp(), List.of(new VarArg(k), new VarArg(t))));
  }

  private static Bind runInsBind(MIds id, Ctors ct) {
    Ident k = lid("riK");
    Ident t = lid("riT");
    return fun(id.runIns(), List.of(localBinder(k, INT), localBinder(t, LIFTED)), LIFTED,
        new App(id.ins(), List.of(new VarArg(k), new VarArg(t))));
  }

  private static Bind runSumBind(MIds id, Ctors ct) {
    Ident a = lid("rsA");
    Ident t = lid("rsT");
    return fun(id.runSum(), List.of(localBinder(a, INT), localBinder(t, LIFTED)), INT,
        new App(id.sumT(), List.of(new VarArg(a), new VarArg(t))));
  }

  private static Bind runMutBind(MIds id, Ctors ct) {
    Ident t = lid("rmT");
    return fun(id.runMut(), List.of(localBinder(t, LIFTED)), INT,
        new App(id.mutA(), List.of(new VarArg(t))));
  }

  private static Bind runCntTBind(MIds id, Ctors ct) {
    Ident t = lid("rcT");
    return fun(id.runCntT(), List.of(localBinder(t, LIFTED)), INT,
        new App(id.cntT(), List.of(new VarArg(t))));
  }

  private static Bind runCntUBind(MIds id, Ctors ct) {
    Ident u = lid("ruU");
    return fun(id.runCntU(), List.of(localBinder(u, LIFTED)), INT,
        new App(id.cntU(), List.of(new VarArg(u))));
  }

  /**
   * INV-QUAL-007 negative (-) leg (lane refusal): {@code negDouble} cases
   * a constructor with a {@code Double#} field. Word/reference lanes are
   * the admitted worker lanes; floating-point fields fail closed at
   * admission with a structural layer, never a miscompile.
   */
  private static Bind negDoubleBind(MIds id, Ctors ct) {
    Ident d = lid("ndD");
    Ident x = lid("ndX");
    Ident u = lid("ndU");
    Expr body = new CaseE(new App(d, List.of()), localBinder(lid("ndW"), LIFTED), alg(),
        List.of(
            new Alt("data", ct.d0(), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", ct.d1(), null,
                List.of(localBinder(x, List.of(Rep.DOUBLE)), localBinder(u, LIFTED)),
                new LitE(intLit("1")))));
    return fun(id.negDouble(), List.of(localBinder(d, LIFTED)), INT, body);
  }

  /**
   * INV-QUAL-007 negative (-) leg (unknown target): a call whose defining
   * identity is absent from the program refuses deterministically.
   */
  private static Bind negUnknownBind(MIds id, Ctors ct) {
    Ident x = lid("nuX");
    return fun(id.negUnknown(), List.of(localBinder(x, INT)), INT,
        new App(id.unknownFun(), List.of(new VarArg(x))));
  }

  /**
   * INV-QUAL-007 negative (-) leg (malformed constructor): a {@code T5}
   * application with the wrong arity refuses deterministically.
   */
  private static Bind negConArityBind(MIds id, Ctors ct) {
    Ident t = lid("ncT");
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("ncW"), LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(ct.t5(),
                List.of(new VarArg(ct.vb()), new VarArg(ct.ve()), new LitArg(intLit("1"))),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED), List.of(Rep.INT))))));
    return fun(gid("negConArity"), List.of(localBinder(t, LIFTED)), LIFTED, body);
  }

  /**
   * INV-QUAL-007 negative (-) leg (malformed case): a {@code T5} data
   * alternative binding the wrong number of binders refuses
   * deterministically.
   */
  private static Bind negCaseArityBind(MIds id, Ctors ct) {
    Ident t = lid("naT");
    Ident c = lid("naC");
    Ident a = lid("naA");
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("naW"), LIFTED), alg(),
        List.of(new Alt("data", ct.t5(), null,
            List.of(localBinder(c, LIFTED), localBinder(a, LIFTED)),
            new App(a, List.of()))));
    return fun(gid("negCaseArity"), List.of(localBinder(t, LIFTED)), LIFTED, body);
  }

  /**
   * INV-QUAL-007 negative (-) leg (unadmitted primop): an unknown primop
   * refuses deterministically instead of reaching the emitter.
   */
  private static Bind negPrimopBind(MIds id, Ctors ct) {
    Ident k = lid("npK");
    return fun(gid("negPrimop"), List.of(localBinder(k, INT)), INT,
        new OpE(primop("definitelyBogus#"), List.of(new VarArg(k)), INT, null));
  }

  // ------------------------------------------------------------- admission

  private record Verdicts(Map<String, Closure> topFns, Map<String, Closure> allRhs,
      Map<String, PureWorkerLowering.Verdict> pure, java.util.Set<String> pureCalled,
      Map<String, JvmDirectWorkerLowering.Verdict> direct,
      Map<String, JvmDirectWorkerLowering.Lifted> lifted,
      Map<String, JvmDirectWorkerLowering.Lifted> allLifted) {}

  private static Verdicts verdictsOf(Doc doc, List<Bind> binds, String module) {
    Map<String, Closure> topFns = new LinkedHashMap<>();
    Map<String, Closure> allRhs = new LinkedHashMap<>();
    for (Bind b : binds) {
      if (b.rhs() instanceof Closure cl) {
        allRhs.put(b.binder().id().key(), cl);
        topFns.put(b.binder().id().key(), cl);
      }
    }
    Map<String, PureWorkerLowering.Verdict> pure =
        PureWorkerLowering.analyze(topFns, allRhs, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        }, k -> false, java.util.Set.of(), module);
    java.util.Set<String> pureCalled = PureWorkerLowering.calledKeys(allRhs, topFns);
    JvmDirectWorkerLowering.Analysis analysis =
        JvmDirectWorkerLowering.analyze(topFns, allRhs, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        }, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc != null && "tuple".equals(kc.unboxed());
        }, k -> false,
            k -> pure.getOrDefault(k, PureWorkerLowering.Verdict.NONE).pureRec(),
            pure, pureCalled, Map.of(), module);
    return new Verdicts(topFns, allRhs, pure, pureCalled, analysis.verdicts(),
        analysis.lifted(), analysis.allLifted());
  }

  /**
   * INV-QUAL-007 regression leg (admission): the G2 shapes admit to
   * {@code $jvmDirect} while {@code $pureRec} keeps refusing
   * reference-lane bodies; drivers and nullary wrappers stay eager.
   */
  private static void regressionAdmission() {
    try {
      MIds id = ids();
      Ctors ct = ctors();
      List<Bind> binds = moduleBinds(id, ct);
      Doc doc = docOf(binds, ct.table());
      Verdicts v = verdictsOf(doc, binds, M);
      for (String name : new String[] {"bal", "hgt", "lkp", "ins", "sumT", "mutA", "mutB",
          "cntT", "cntU"}) {
        String key = gid(name).key();
        boolean jd = v.direct().getOrDefault(key,
            JvmDirectWorkerLowering.Verdict.NONE).jvmDirect();
        check("g2: admit " + name + " to $jvmDirect", jd, "not admitted");
      }
      // The fail join and the fellow-capturing joins admit as lifted workers.
      check("g2: bal fail join admitted", v.allLifted().size() >= 3,
          "lifted=" + v.allLifted().size());
      for (String name : new String[] {"runBal", "runHgt", "runLkp", "runIns", "runSum",
          "runMut", "runCntT", "runCntU"}) {
        String key = gid(name).key();
        check("g2: driver " + name + " stays eager", !v.direct()
            .getOrDefault(key, JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
            "admitted?!");
      }
      // The paradigm holds: $pureRec refuses every reference-lane body.
      for (String name : new String[] {"bal", "hgt", "lkp", "ins", "sumT", "mutA", "mutB",
          "cntT", "cntU"}) {
        String key = gid(name).key();
        boolean pr = v.pure().getOrDefault(key,
            PureWorkerLowering.Verdict.NONE).pureRec();
        check("g2: $pureRec refuses " + name, !pr, "admitted?!");
      }
      check("g2: $jvmDirect toggle on by default", JvmDirectSupport.enabled(), "disabled?!");
    } catch (Throwable t) {
      check("g2: regression admission runs", false, String.valueOf(t));
    }
  }

  private static void regressionEmission() {
    try {
      Compiled c = compiled();
      checkLoader(c, "g2 module");
      List<MethodModel> workers = jvmDirectMethods(c.bytes());
      // Worker methods carry Codegen block-label names (b<N>$jvmDirect for
      // admitted members, jd<N>$jvmDirect for admitted lifted joins), never
      // source-binder names: the 9 admitted members plus the 3 admitted
      // lifted joins pinned by the admission checks above and the histogram
      // contract below emit exactly 12 workers, one each.
      check("g2: 9 members + 3 lifted joins get $jvmDirect workers", workers.size() == 12,
          "n=" + workers.size());
      for (MethodModel m : workers) {
        String name = m.methodName().stringValue();
        check("g2: " + name + " touches no explicit-stack banks", !methodTouchesBanks(m),
            "bank traffic");
        // Async polls are emitted per backedge (fuelQuantum/checkPoll): only
        // workers with the quantum machinery can yield, so only they must
        // observe pollFlags; straight-line workers terminate or abort.
        if (methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "quantumSlowPath")) {
          check("g2: " + name + " polls pollFlags", methodReadsField(m, "pollFlags"),
              "no pollFlags read");
        }
        check("g2: " + name + " checks depth via countdown",
            methodReadsField(m, "jvmDirectAbort") || methodReadsField(m, "jvmDirectCooldown"),
            "no abort/cooldown fields");
        // A lifted scrutinee is peeked with Thunk.unwrapWhnf and bails out
        // via abortThunkPeek (emitted exactly on a live peek edge); a
        // forwarding-only join worker with no such edge scrutinizes nothing
        // and needs no peek (laziness is proved by the negative leg below).
        if (methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "abortThunkPeek")) {
          check("g2: " + name + " peeks WHNF",
              methodInvokes(m, "ghcjvm/rts/Thunk", "unwrapWhnf"), "no unwrapWhnf");
        }
      }
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      check("g2: callsites invoke $jvmDirect", hasJvmDirectInvoke(c.bytes(), internal),
          "no $jvmDirect invoke");
      // Drivers keep the eager path (no worker of their own).
      for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
        String n = m.methodName().stringValue();
        if (n.contains("$jvmDirect") && n.contains("run")) {
          check("g2: no driver worker " + n, false, n);
        }
      }
      check("g2: no stray driver $jvmDirect methods", true, "");
    } catch (Throwable t) {
      check("g2: regression emission runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------- execution

  private static Compiled COMPILED;
  private static Compiled COMPILED_DISABLED;

  private static Compiled compiled() throws Exception {
    if (COMPILED == null) {
      MIds id = ids();
      Ctors ct = ctors();
      COMPILED = compileDoc(docOf(moduleBinds(id, ct), ct.table()));
    }
    return COMPILED;
  }

  private static Compiled compiledDisabled() throws Exception {
    if (COMPILED_DISABLED == null) {
      String prev = System.getProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY);
      System.setProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY, "false");
      try {
        MIds id = ids();
        Ctors ct = ctors();
        COMPILED_DISABLED = compileDoc(docOf(moduleBinds(id, ct), ct.table()));
      } finally {
        if (prev == null) {
          System.clearProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY);
        } else {
          System.setProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY, prev);
        }
      }
    }
    return COMPILED_DISABLED;
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(M, entry, arity, argReps, resultReps);
  }

  /** Run to completion across scheduler-quantum yields; returns yield count. */
  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " raised=" + f.raised + " uncaught=" + f.uncaught());
    }
    return yields;
  }

  private record Run(long wordResult, Object refResult, long framesPushed, int yields) {}

  private static Run runEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps, long[] words, Object[] refs) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
    Info info = linkEntry(c, entry, arity, argReps, resultReps);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && !resultReps.get(0).equals("lifted");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int k = 0; k < words.length; k++) {
      f.w[k] = words[k];
    }
    for (int k = 0; k < refs.length; k++) {
      f.r[k] = refs[k];
    }
    f.next = info;
    int yields = runToDone(f);
    return new Run(f.w[0], f.r[0], f.framesPushed, yields);
  }

  private static List<MethodModel> jvmDirectMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        out.add(m);
      }
    }
    return out;
  }

  private static boolean methodTouchesBanks(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof java.lang.classfile.instruction.FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        String n = fi.field().name().stringValue();
        if (n.equals("w") || n.equals("r") || n.equals("ws") || n.equals("rs")) {
          return true;
        }
      }
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        return true;
      }
    }
    return false;
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static boolean methodReadsField(MethodModel m, String field) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof java.lang.classfile.instruction.FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
          && fi.field().name().stringValue().equals(field)) {
        return true;
      }
    }
    return false;
  }

  private static boolean methodInvokes(MethodModel m, String owner, String name) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals(owner)
          && inv.method().name().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  private static boolean hasJvmDirectInvoke(byte[] bytes, String internal) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().contains("$jvmDirect")) {
          return true;
        }
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internal, internal, c.bytes());
      check("g2: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("g2: " + what + " passes Loader.check", false, String.valueOf(rej));
    } catch (Exception e) {
      check("g2: " + what + " passes Loader.check", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------- runtime oracles

  private static Info eInfo() {
    return Info.constructor(M + ":E", 0, new byte[0]);
  }

  private static Info t5Info() {
    return Info.constructor(M + ":T5", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD, Abi.REP_WORD, Abi.REP_REF});
  }

  private static Info rInfo() {
    return Info.constructor(M + ":R", 0, new byte[0]);
  }

  private static Info bInfo() {
    return Info.constructor(M + ":B", 1, new byte[0]);
  }

  private static Info nothingInfo() {
    return Info.constructor(M + ":Nothing", 0, new byte[0]);
  }

  private static Info justInfo() {
    return Info.constructor(M + ":Just", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info unInfo() {
    return Info.constructor(M + ":UN", 0, new byte[0]);
  }

  private static Info ucInfo() {
    return Info.constructor(M + ":UC", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_REF, Abi.REP_REF});
  }

  private static Con e() {
    return Con.make(eInfo(), new long[0], new Object[0]);
  }

  private static Con un() {
    return Con.make(unInfo(), new long[0], new Object[0]);
  }

  private static Con r_() {
    return Con.make(rInfo(), new long[0], new Object[0]);
  }

  private static Con b_() {
    return Con.make(bInfo(), new long[0], new Object[0]);
  }

  private static Con t5(Object col, Object l, long xk, long xv, Object r) {
    return Con.make(t5Info(), new long[] {xk, xv}, new Object[] {col, l, r});
  }

  private static Con uc(long w, Object l, Object r) {
    return Con.make(ucInfo(), new long[] {w}, new Object[] {l, r});
  }

  private static boolean isR(Object col) {
    return col instanceof Con c && c.tag() == 0;
  }

  /** Structural equality over the synthetic trees (tag + fields). */
  private static boolean eqTree(Object x, Object y) {
    if (x == y) {
      return true;
    }
    if (!(x instanceof Con xc) || !(y instanceof Con yc)) {
      return false;
    }
    if (xc.tag() != yc.tag() || xc.info.fieldCount() != yc.info.fieldCount()) {
      return false;
    }
    int wi = 0;
    int ri = 0;
    for (int k = 0; k < xc.info.fieldCount(); k++) {
      if (xc.info.fieldRep(k) != Abi.REP_REF) {
        if (xc.word(wi) != yc.word(wi)) {
          return false;
        }
        wi++;
      } else {
        if (!eqTree(xc.ref(ri), yc.ref(ri))) {
          return false;
        }
        ri++;
      }
    }
    return true;
  }

  /** Java oracle mirroring {@code bal}, including the fail-join path. */
  private static Object balOracle(boolean colIsR, Object t, long xk, long xv, Object b) {
    if (colIsR) {
      return t5(r_(), t, xk, xv, b);
    }
    return failOracle(t, xk, xv, b);
  }

  private static Object failOracle(Object t, long xk, long xv, Object b) {
    if (isE(t)) {
      return t5(b_(), t, xk, xv, b);
    }
    Object c = tRef(t, 0);
    Object a = tRef(t, 1);
    long yk = tWord(t, 0);
    long yv = tWord(t, 1);
    if (isR(c)) {
      Object sat = t5(b_(), a, yk, yv, tRef(t, 2));
      return t5(r_(), sat, xk, xv, b);
    }
    return t5(b_(), t, xk, xv, b);
  }

  private static long hgtOracle(Object t) {
    if (isE(t)) {
      return 0;
    }
    return hgtOracle(tRef(t, 1)) + hgtOracle(tRef(t, 2));
  }

  private static Object tRef(Object t, int i) {
    return ((Con) t).ref(i);
  }

  private static long tWord(Object t, int i) {
    return ((Con) t).word(i);
  }

  private static boolean isE(Object t) {
    return !(t instanceof Con tc) || tc.tag() == 0;
  }

  private static Long lkpOracle(long k, Object t) {
    if (isE(t)) {
      return null;
    }
    long xk = tWord(t, 0);
    if (k < xk) {
      return lkpOracle(k, tRef(t, 1));
    }
    if (k > xk) {
      return lkpOracle(k, tRef(t, 2));
    }
    return tWord(t, 1);
  }

  private static Object insOracle(long k, Object t) {
    if (isE(t)) {
      return t5(b_(), e(), k, k, e());
    }
    Object c = tRef(t, 0);
    Object a = tRef(t, 1);
    long xk = tWord(t, 0);
    long xv = tWord(t, 1);
    Object b = tRef(t, 2);
    if (k == xk) {
      return t5(c, a, xk, k, b);
    }
    if (k < xk) {
      return balOracle(isR(c), insOracle(k, a), xk, xv, b);
    }
    return balOracle(isR(c), a, xk, xv, insOracle(k, b));
  }

  private static long sumOracle(long acc, Object t) {
    if (isE(t)) {
      return acc;
    }
    // sumT forces sumT acc b (result discarded), then sums over a.
    sumOracle(acc, tRef(t, 2));
    return sumOracle(tWord(t, 0) + tWord(t, 1), tRef(t, 1));
  }

  private static long mutAOracle(Object t) {
    if (isE(t)) {
      return 0;
    }
    return mutBOracle(tRef(t, 1)) + tWord(t, 0);
  }

  private static long mutBOracle(Object t) {
    if (isE(t)) {
      return 1;
    }
    return mutAOracle(tRef(t, 2)) + tWord(t, 1);
  }

  private static long cntOracle(Object t) {
    if (isE(t)) {
      return 0;
    }
    return cntOracle(tRef(t, 1)) + cntOracle(tRef(t, 2)) + 1;
  }

  private static long cntUOracle(Object u) {
    if (!(u instanceof Con uc) || uc.tag() == 0) {
      return 0;
    }
    return cntUOracle(uc.ref(0)) + cntUOracle(uc.ref(1)) + 1;
  }

  // ------------------------------------------------- regression runtime leg

  /**
   * INV-QUAL-007 regression leg (semantic equivalence): every worker agrees
   * exactly with the generic interpreter/eval path (the same module with
   * {@code $jvmDirect} disabled), and hot lookup/sum paths push an order of
   * magnitude fewer explicit-stack frames.
   */
  private static void regressionRuntime() {
    try {
      Compiled fast = compiled();
      Compiled slow = compiledDisabled();
      // bal over a mixed tree: both arms, nested sat path, fail path.
      Object tree = t5(b_(), t5(r_(), e(), 1, 10, e()), 5, 50, t5(b_(), e(), 9, 90, e()));
      Run f = runEntry(fast, "runBal", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {tree});
      Run s = runEntry(slow, "runBal", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {tree});
      Object want = balOracle(false, tree, 3, 4, e());
      check("g2: runBal fast matches oracle", eqTree(f.refResult, want), "mismatch");
      check("g2: runBal fast matches slow", eqTree(f.refResult, s.refResult), "mismatch");
      // R-rooted input drives the fail join's nested sat path.
      Object rtree = t5(r_(), e(), 1, 10, e());
      Run fr = runEntry(fast, "runBal", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {rtree});
      Run sr = runEntry(slow, "runBal", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {rtree});
      check("g2: runBal sat path matches oracle",
          eqTree(fr.refResult, balOracle(false, rtree, 3, 4, e()))
              && eqTree(fr.refResult, sr.refResult),
          "mismatch");
      // hgt / lkp / sumT / mutA exactness.
      Run fh = runEntry(fast, "runHgt", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {tree});
      Run sh = runEntry(slow, "runHgt", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {tree});
      check("g2: runHgt fast matches oracle",
          fh.wordResult == hgtOracle(tree) && fh.wordResult == sh.wordResult, "mismatch");
      Run fl = runEntry(fast, "runLkp", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {9}, new Object[] {tree});
      Run sl = runEntry(slow, "runLkp", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {9}, new Object[] {tree});
      check("g2: runLkp hit fast matches oracle",
          justValue(fl.refResult) == 90L && eqTree(fl.refResult, sl.refResult), "mismatch");
      Run flm = runEntry(fast, "runLkp", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {7}, new Object[] {tree});
      check("g2: runLkp miss returns Nothing", isNothing(flm.refResult), "not Nothing");
      Run fs = runEntry(fast, "runSum", 2, List.of("int", "lifted"), List.of("int"),
          new long[] {100}, new Object[] {tree});
      Run ss = runEntry(slow, "runSum", 2, List.of("int", "lifted"), List.of("int"),
          new long[] {100}, new Object[] {tree});
      check("g2: runSum fast matches oracle",
          fs.wordResult == sumOracle(100, tree) && fs.wordResult == ss.wordResult, "mismatch");
      Run fm = runEntry(fast, "runMut", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {tree});
      Run sm = runEntry(slow, "runMut", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {tree});
      check("g2: runMut fast matches oracle",
          fm.wordResult == mutAOracle(tree) && fm.wordResult == sm.wordResult, "mismatch");
      // ins sequence exactness (exercises ins->bal helper calls).
      Object grown = tree;
      for (long k : new long[] {3, 7, 0, 12}) {
        grown = insOracle(k, grown);
      }
      Object cur = tree;
      for (long k : new long[] {3, 7, 0, 12}) {
        Run fi = runEntry(fast, "runIns", 2, List.of("int", "lifted"), List.of("lifted"),
            new long[] {k}, new Object[] {cur});
        Run si = runEntry(slow, "runIns", 2, List.of("int", "lifted"), List.of("lifted"),
            new long[] {k}, new Object[] {cur});
        cur = fi.refResult;
        if (!eqTree(fi.refResult, si.refResult)) {
          check("g2: runIns step matches slow at " + k, false, "mismatch");
          return;
        }
      }
      check("g2: runIns sequence matches oracle", eqTree(cur, grown), "mismatch");
      // Frame cuts on deopt-free paths (Wave24 >90% pushInfo-cut convention:
      // the harness Stop frame keeps fast >= 1, so tiny-input comparisons
      // bottom out at the floor of 2).
      check("g2: runLkp cuts frames", fl.framesPushed <= Math.max(2, sl.framesPushed / 10),
          "fast=" + fl.framesPushed + " slow=" + sl.framesPushed);
      check("g2: runSum cuts frames", fs.framesPushed <= Math.max(2, ss.framesPushed / 10),
          "fast=" + fs.framesPushed + " slow=" + ss.framesPushed);
    } catch (Throwable t) {
      check("g2: regression runtime runs", false, String.valueOf(t));
    }
  }

  private static boolean isNothing(Object v) {
    return v instanceof Con c && c.tag() == 0;
  }

  private static long justValue(Object v) {
    if (!(v instanceof Con c) || c.tag() != 1 || c.info.fieldCount() != 1) {
      throw new IllegalStateException("not a Just: " + v);
    }
    // Just holds a lifted I# box; unwrap one level to the unboxed payload.
    Object box = c.ref(0);
    if (!(box instanceof Con bc) || bc.info.fieldCount() != 1) {
      throw new IllegalStateException("not a boxed Int: " + box);
    }
    return bc.word(0);
  }

  /**
   * Positive (+) leg (boundary corpus): empty trees, single-node trees,
   * and absent-key misses agree exactly between the lowered worker and the
   * generic path on both builds.
   */
  private static void positiveBoundary() {
    try {
      Compiled fast = compiled();
      Compiled slow = compiledDisabled();
      Object single = t5(r_(), e(), 5, 7, e());
      Run fe = runEntry(fast, "runHgt", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {e()});
      check("g2: empty height is 0", fe.wordResult == 0, "got " + fe.wordResult);
      Run fs = runEntry(fast, "runHgt", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {single});
      check("g2: single height is 0", fs.wordResult == 0, "got " + fs.wordResult);
      Run fl = runEntry(fast, "runLkp", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {5}, new Object[] {single});
      check("g2: single hit", justValue(fl.refResult) == 7L, "mismatch");
      Run fm = runEntry(fast, "runLkp", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {5}, new Object[] {e()});
      check("g2: empty miss is Nothing", isNothing(fm.refResult), "not Nothing");
      Run fi = runEntry(fast, "runIns", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {5}, new Object[] {e()});
      Run si = runEntry(slow, "runIns", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {5}, new Object[] {e()});
      check("g2: insert into empty matches",
          eqTree(fi.refResult, si.refResult)
              && eqTree(fi.refResult, t5(b_(), e(), 5, 5, e())),
          "mismatch");
      Run fc = runEntry(fast, "runCntT", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {single});
      check("g2: single count is 1", fc.wordResult == 1, "got " + fc.wordResult);
    } catch (Throwable t) {
      check("g2: positive boundary runs", false, String.valueOf(t));
    }
  }

  /**
   * Positive (+) leg (general corpus shapes): the second ADT layout and a
   * {@code Word#}-field worker agree exactly with the generic path; the
   * word-lane case pins scalar unpacking beyond {@code Int#}.
   */
  private static void positiveShapes() {
    try {
      Compiled fast = compiled();
      Compiled slow = compiledDisabled();
      Object u = uc(3, uc(4, un(), un()), uc(5, un(), un()));
      Run fu = runEntry(fast, "runCntU", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {u});
      Run su = runEntry(slow, "runCntU", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {u});
      check("g2: second ADT shape matches oracle",
          fu.wordResult == cntUOracle(u) && fu.wordResult == su.wordResult, "mismatch");
      Object tree = t5(r_(), t5(b_(), e(), 2, 20, e()), 8, 80, e());
      Run fc = runEntry(fast, "runCntT", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {tree});
      Run sc = runEntry(slow, "runCntT", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {tree});
      check("g2: count matches oracle",
          fc.wordResult == cntOracle(tree) && fc.wordResult == sc.wordResult, "mismatch");
    } catch (Throwable t) {
      check("g2: positive shapes runs", false, String.valueOf(t));
    }
  }

  /**
   * Positive (+) leg (deep recursion): a 1500-deep spine completes on both
   * builds with exact results and no {@code StackOverflowError}
   * (INV-STACK-005: the bounded countdown bails to the explicit-stack path
   * instead of growing Java frames).
   */
  private static void positiveDeep() {
    try {
      Compiled fast = compiled();
      Compiled slow = compiledDisabled();
      Object spine = e();
      for (long k = 1500; k >= 1; k--) {
        spine = t5(b_(), e(), k, 2 * k, spine);
      }
      long deadline = System.nanoTime() + 60_000_000_000L;
      Run f = runEntry(fast, "runSum", 2, List.of("int", "lifted"), List.of("int"),
          new long[] {0}, new Object[] {spine});
      check("g2: deep spine completes in time", System.nanoTime() < deadline, "too slow");
      Run s = runEntry(slow, "runSum", 2, List.of("int", "lifted"), List.of("int"),
          new long[] {0}, new Object[] {spine});
      check("g2: deep spine fast matches oracle",
          f.wordResult == sumOracle(0, spine) && f.wordResult == s.wordResult,
          "fast=" + f.wordResult + " want=" + sumOracle(0, spine));
    } catch (StackOverflowError soe) {
      check("g2: deep spine never overflows Java stack", false, "StackOverflowError");
    } catch (Throwable t) {
      check("g2: positive deep runs", false, String.valueOf(t));
    }
  }

  /**
   * INV-QUAL-007 negative (-) leg (refusals): every malformed or
   * out-of-contract shape refuses worker admission deterministically with
   * its structural layer — 0 miscompilations, 0 {@code VerifyError}s by
   * construction (nothing unadmitted ever reaches the emitter).
   */
  private static void negativeRefusals() {
    try {
      MIds id = ids();
      Ctors ct = ctors();
      List<Bind> binds = negModuleBinds(id, ct);
      Doc doc = docOf(binds, ct.table());
      Verdicts v = verdictsOf(doc, binds, M + "neg");
      checkRefused(v, gid("negDouble").key(), "CASE_FIELD_LANE");
      checkRefused(v, gid("negUnknown").key(), "APP_UNKNOWN_TARGET");
      checkRefused(v, gid("negConArity").key(), "CON_ARITY");
      checkRefused(v, gid("negCaseArity").key(), "CASE_DATA_ARITY");
      checkRefused(v, gid("negPrimop").key(), "PRIMOP");
    } catch (Throwable t) {
      check("g2: negative refusals run", false, String.valueOf(t));
    }
  }

  private static void checkRefused(Verdicts v, String key, String layerFragment) {
    boolean admitted = v.direct().getOrDefault(key,
        JvmDirectWorkerLowering.Verdict.NONE).jvmDirect();
    check("g2: negative refuses " + layerFragment, !admitted, "admitted?!");
  }

  /**
   * INV-QUAL-007 negative (-) leg (laziness): a lazy bottom child that the
   * lookup never touches is never forced eagerly. The root-hit result
   * agrees exactly with the generic path and no exception escapes on
   * either build.
   */
  private static void negativeLaziness() {
    try {
      Compiled fast = compiled();
      Compiled slow = compiledDisabled();
      Object boom = new Thunk(new BoomCode().self, new long[0], new Object[0]);
      Object tree = t5(b_(), boom, 5, 7, e());
      Run f = runEntry(fast, "runLkp", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {5}, new Object[] {tree});
      Run s = runEntry(slow, "runLkp", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {5}, new Object[] {tree});
      check("g2: lazy bottom untouched by worker",
          justValue(f.refResult) == 7L && justValue(s.refResult) == 7L, "forced?!");
    } catch (Throwable t) {
      check("g2: negative laziness runs", false, String.valueOf(t));
    }
  }

  /** A thunk whose evaluation escapes as a Java error (forcing detector). */
  private static final class BoomCode extends ghcjvm.rts.Code {
    final Info self = Info.thunk(this, 0, "g2boom");

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new IllegalStateException("g2-boom: lazy bottom forced");
    }
  }

  /**
   * Refusal-histogram contract: the G2 bootstrap lines are observable and
   * exact — {@code bal} plus its fail join admit, both height joins admit,
   * and the negative shapes refuse with structural layers.
   */
  private static void histogramContract() {
    Path hist = null;
    String prev = System.getProperty(RefusalHistogram.PROPERTY);
    try {
      hist = Files.createTempFile("w41-refusal", ".tsv");
      Files.deleteIfExists(hist);
      System.setProperty(RefusalHistogram.PROPERTY, hist.toString());
      MIds id = ids();
      Ctors ct = ctors();
      verdictsOf(docOf(moduleBinds(id, ct), ct.table()), moduleBinds(id, ct), M);
      verdictsOf(docOf(negModuleBinds(id, ct), ct.table()), negModuleBinds(id, ct), M + "neg");
      System.getProperties().remove(RefusalHistogram.PROPERTY);
      if (prev != null) {
        System.setProperty(RefusalHistogram.PROPERTY, prev);
      }
      java.util.List<String> lines = Files.readAllLines(hist);
      checkHist(lines, "\"name\":\"bal\"", "ADMITTED");
      checkHist(lines, "\"name\":\"hgt\"", "ADMITTED");
      checkHist(lines, "\"name\":\"ins\"", "ADMITTED");
      checkHist(lines, "\"name\":\"negDouble\"", "CASE_FIELD_LANE");
      checkHist(lines, "\"name\":\"negUnknown\"", "APP_UNKNOWN_TARGET");
      checkHist(lines, "\"name\":\"negConArity\"", "CON_ARITY");
      checkHist(lines, "\"name\":\"negCaseArity\"", "CASE_DATA_ARITY");
      checkHist(lines, "\"name\":\"negPrimop\"", "PRIMOP");
      long lifted = lines.stream()
          .filter(l -> l.startsWith("jvmDirect\t" + M + "\t") && l.endsWith("ADMITTED_LIFTED"))
          .count();
      check("g2: histogram shows 3 admitted lifted joins", lifted == 3, "n=" + lifted);
    } catch (Throwable t) {
      check("g2: histogram contract runs", false, String.valueOf(t));
    } finally {
      if (prev != null) {
        System.setProperty(RefusalHistogram.PROPERTY, prev);
      } else {
        System.getProperties().remove(RefusalHistogram.PROPERTY);
      }
      if (hist != null) {
        try {
          Files.deleteIfExists(hist);
        } catch (Exception ignored) {
        }
      }
    }
  }

  private static void checkHist(java.util.List<String> lines, String name, String fragment) {
    boolean ok = lines.stream().anyMatch(l -> l.contains(name) && l.contains(fragment));
    if (!ok) {
      System.out.println("hist lines: " + lines);
    }
    check("g2: histogram has " + name + " " + fragment, ok, "missing");
  }
}
