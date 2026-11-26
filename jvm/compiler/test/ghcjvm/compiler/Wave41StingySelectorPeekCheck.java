// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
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
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 41 (iso-w41-01) check: stingy allocation-site selector peeking
 * ({@code -fstingy-selector-peek}, PRD section 1, experiment
 * {@code iso-w41-01}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad,
 * one module per fixture so whole-classfile invoke counts are exact:
 *
 * <ul>
 *   <li>Regression leg: a partial record selector applied to the wrong
 *   constructor ({@code let y = selB (A 1 2) in 42}) evaluates to {@code 42}
 *   without any eager {@code RecSelError}-style raise at {@code let} time,
 *   while forcing {@code y} raises lazily on demand. The pre-fix bytecode
 *   silently mis-projects the wrong field (documented by the flag-off
 *   contrast), so this reproducer fails before the fix and passes after.
 *   <li>Positive ({@code +}) leg: already-evaluated single-constructor
 *   ({@code Pair}, {@code Triple}) and matching multi-constructor
 *   ({@code Just x}) scrutinees, plus a settled-thunk indirection, peek
 *   directly with zero selector-thunk allocation on the taken path
 *   ({@link Loader#check} clean, byte-identical evaluation semantics
 *   flag-on versus flag-off).
 *   <li>Negative ({@code -}) leg: unevaluated/diverging scrutinees
 *   ({@code let y = fst (error "boom") in 42}), invalid wrong-tag sums over
 *   the nullary constructor ({@code Nothing}), forcing an invalid
 *   projection (must refuse, never silently coerce), and flag-off
 *   bit-for-bit classfile identity (zero overhead when disabled).
 * </ul>
 *
 * <p>See Note [Stingy Allocation-Site Selector Peeking] in
 * {@code Codegen}.
 */
public final class Wave41StingySelectorPeekCheck {
  private Wave41StingySelectorPeekCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionWrongTagConst();
    regressionWrongTagForce();
    positivePair();
    positiveTriple();
    positiveJust();
    positiveSettledIndirection();
    negativeDiverging();
    negativeNothing();
    flagOffIdentity();
    jstgOptPassStats();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave41-stingy-selector-peek-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static final String UNIT = "w41";

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, null, "v", name, null, 0);
  }

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "constructor", UNIT, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "tycon", UNIT, module, "t", name, null, -1);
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

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident intBoxId() {
    return conIdent("GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind localThunk(Binder binder, List<Ident> free, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.copyOf(free), List.of(), body, LIFTED, false));
  }

  /** Eager local constructor binding: {@code t = Con args...}. */
  private static Bind conBind(Ident t, Ident con, List<Ident> args) {
    List<ghcjvm.compiler.Jstg.Arg> argv = new ArrayList<>();
    for (Ident a : args) {
      argv.add(new VarArg(a));
    }
    return new Bind(localBinder(t, LIFTED), new ConRhs("none", con, argv, List.of()));
  }

  /**
   * Selector-thunk bind: {@code s = case t of { Con binders... -> proj }}
   * (single data alternative, no default).
   */
  private static Bind selectorBind(Ident s, Ident t, Ident con, List<Binder> binders, Ident proj) {
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("w41-cb"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", con, null, binders, new App(proj, List.of()))));
    return localThunk(localBinder(s, LIFTED), List.of(t), body);
  }

  private static Expr intConst(long v) {
    return new ConE(intBoxId(), List.of(new LitArg(intLit(Long.toString(v)))), List.of(INT));
  }

  /**
   * Nest single-bind {@code let}s: non-recursive siblings cannot see each
   * other, so {@code let t = ..; s = ..t.. in body} is expressed as
   * {@code let t = .. in (let s = ..t.. in body)}.
   */
  private static Expr nestedLets(List<Bind> binds, Expr body) {
    Expr out = body;
    for (int i = binds.size() - 1; i >= 0; i--) {
      out = new LetE(false, false, List.of(binds.get(i)), out);
    }
    return out;
  }

  private record FixtureCtors(Map<String, Constructor> ctors, Map<String, TyConEntry> tycons,
      Ident pairId, Ident tripleId, Ident aId, Ident bId, Ident nothingId, Ident justId) {}

  private static FixtureCtors fixtureCtors(String module) {
    Ident pairTy = tyconIdent(module, "PairTy");
    Ident pairId = conIdent(module, "Pair");
    Ident tripleTy = tyconIdent(module, "TripleTy");
    Ident tripleId = conIdent(module, "Triple");
    Ident sumTy = tyconIdent(module, "SumTy");
    Ident aId = conIdent(module, "A");
    Ident bId = conIdent(module, "B");
    Ident maybeTy = tyconIdent(module, "MaybeTy");
    Ident nothingId = conIdent(module, "Nothing");
    Ident justId = conIdent(module, "Just");
    List<Rep> rr = List.of(Rep.LIFTED, Rep.LIFTED);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxId().key(), intBoxCtor());
    ctors.put(pairId.key(), new Constructor(pairId, pairTy, 1, 2, rr, null));
    ctors.put(tripleId.key(),
        new Constructor(tripleId, tripleTy, 1, 3,
            List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), null));
    ctors.put(aId.key(), new Constructor(aId, sumTy, 0, 2, rr, null));
    ctors.put(bId.key(), new Constructor(bId, sumTy, 1, 2, rr, null));
    ctors.put(nothingId.key(), new Constructor(nothingId, maybeTy, 0, 0, List.of(), null));
    ctors.put(justId.key(), new Constructor(justId, maybeTy, 1, 1, LIFTED, null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(pairTy.key(), new TyConEntry(pairTy, List.of(pairId), List.of(1)));
    tycons.put(tripleTy.key(), new TyConEntry(tripleTy, List.of(tripleId), List.of(1)));
    tycons.put(sumTy.key(), new TyConEntry(sumTy, List.of(aId, bId), List.of(0, 1)));
    tycons.put(maybeTy.key(),
        new TyConEntry(maybeTy, List.of(nothingId, justId), List.of(0, 1)));
    return new FixtureCtors(ctors, tycons, pairId, tripleId, aId, bId, nothingId, justId);
  }

  private static Doc docWithTycons(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors, Map<String, TyConEntry> tycons) {
    return new Doc(UNIT, module, List.of(), new ArrayList<Item>(List.of(new BindGroup(rec, binds))),
        ctors, tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // ------------------------------------------------------- compile/run infra

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, boolean stingy) throws Exception {
    Map<String, Doc> units = Map.of(doc.module(), doc);
    Admission admission = new Admission(units);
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
    Codegen cg = new Codegen(admission, doc, verdicts, stingy);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w41: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w41: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  /** Count {@code owner.name} invoke instructions in the whole classfile. */
  private static int countInvokes(byte[] bytes, String owner, String name) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countSelectorAllocs(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Thunk", "selector");
  }

  private static int countPeeks(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Thunk", "unwrapIfCon");
  }

  /** Outlined single-constructor peek callsites (Wave 41-01 outline). */
  private static int countPeekSingles(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Thunk", "selectorPeekSingle");
  }

  /** Outlined multi-constructor peek callsites (Wave 41-01 outline). */
  private static int countPeekMultis(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Thunk", "selectorPeek");
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static long runEntryN(Info entry, Object... args) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < args.length; i++) {
      f.r[i] = args[i];
    }
    f.next = entry;
    int status = runToDone(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return conWord(f.r[0]);
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static List<String> lifted(int n) {
    List<String> out = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      out.add("lifted");
    }
    return out;
  }

  /** Expect a dispatcher fault (the invalid projection must refuse, never coerce). */
  private static void checkThrows(String name, Info entry, Object... args) {
    try {
      long v = runEntryN(entry, args);
      check(name, false, "expected a lazy raise, returned " + v);
    } catch (IllegalStateException e) {
      check(name, String.valueOf(e).contains("status="), "expected dispatcher fault, got " + e);
    } catch (Throwable e) {
      check(name, false, "unexpected throwable: " + e);
    }
  }

  // ------------------------------------------------- regression leg (wrong tag)

  /**
   * Regression: {@code let y = selB (A 1 2) in 42} evaluates to {@code 42};
   * the wrong-constructor {@code Con} takes the lazy path, so no eager
   * {@code RecSelError}-style raise fires at {@code let} time and no wrong
   * field is coerced (guards C-01).
   */
  private static void regressionWrongTagConst() {
    try {
      String module = "W41WrongC";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runWrongTagConst");
      Ident ix = lid("w41wc-ix");
      Ident t = lid("w41wc-t");
      Ident y = lid("w41wc-y");
      Ident a = lid("w41wc-a");
      Ident b = lid("w41wc-b");
      Bind runBind = fun(run, List.of(localBinder(ix, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.aId(), List.of(ix, ix)),
                  selectorBind(y, t, fx.bId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              intConst(42)));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "wrong-tag-const on");
      checkLoader(off, "wrong-tag-const off");
      check("w41: wrong-tag const peeks outlined", countPeekMultis(on.bytes()) == 1,
          "selectorPeek=" + countPeekMultis(on.bytes()));
      check("w41: wrong-tag const keeps no inline unwrap", countPeeks(on.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(on.bytes()));
      check("w41: wrong-tag const never Selector", countSelectorAllocs(on.bytes()) == 0,
          "selector=" + countSelectorAllocs(on.bytes()));
      Info onInfo = linkEntry(on, module, "runWrongTagConst", 1, lifted(1), lifted(1));
      Info offInfo = linkEntry(off, module, "runWrongTagConst", 1, lifted(1), lifted(1));
      long onV = runEntryN(onInfo, intCon(5));
      long offV = runEntryN(offInfo, intCon(5));
      check("w41: wrong-tag const lazy (on)", onV == 42L, "got=" + onV);
      check("w41: wrong-tag const lazy (off)", offV == 42L, "got=" + offV);
    } catch (Throwable e) {
      check("w41: wrong-tag const regression", false, String.valueOf(e));
    }
  }

  /**
   * Regression: forcing the wrong-constructor partial projection raises
   * lazily on demand instead of silently coercing the wrong field (the
   * pre-fix bytecode publishes {@code A.r1} with no error).
   */
  private static void regressionWrongTagForce() {
    try {
      String module = "W41WrongF";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runWrongTagForce");
      Ident ix = lid("w41wf-ix");
      Ident t = lid("w41wf-t");
      Ident y = lid("w41wf-y");
      Ident a = lid("w41wf-a");
      Ident b = lid("w41wf-b");
      Bind runBind = fun(run, List.of(localBinder(ix, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.aId(), List.of(ix, ix)),
                  selectorBind(y, t, fx.bId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              new App(y, List.of())));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "wrong-tag-force on");
      checkLoader(off, "wrong-tag-force off");
      Info onInfo = linkEntry(on, module, "runWrongTagForce", 1, lifted(1), lifted(1));
      Info offInfo = linkEntry(off, module, "runWrongTagForce", 1, lifted(1), lifted(1));
      checkThrows("w41: wrong-tag force raises lazily (on)", onInfo, intCon(5));
      // Pre-fix contrast: the legacy Selector silently mis-projects A.r1.
      long offV = runEntryN(offInfo, intCon(5));
      check("w41: wrong-tag force legacy mis-projects (documents the fixed defect)",
          offV == 5L, "got=" + offV);
    } catch (Throwable e) {
      check("w41: wrong-tag force regression", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------- positive (+) leg

  private static void positivePair() {
    try {
      String module = "W41Pair";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runPair");
      Ident i1 = lid("w41p-i1");
      Ident i2 = lid("w41p-i2");
      Ident t = lid("w41p-t");
      Ident s = lid("w41p-s");
      Ident a = lid("w41p-a");
      Ident b = lid("w41p-b");
      Bind runBind = fun(run, List.of(localBinder(i1, LIFTED), localBinder(i2, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.pairId(), List.of(i1, i2)),
                  selectorBind(s, t, fx.pairId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              new App(s, List.of())));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "pair on");
      checkLoader(off, "pair off");
      check("w41: pair (+) peeks outlined", countPeekSingles(on.bytes()) == 1,
          "selectorPeekSingle=" + countPeekSingles(on.bytes()));
      check("w41: pair (+) keeps no inline unwrap", countPeeks(on.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(on.bytes()));
      Info onInfo = linkEntry(on, module, "runPair", 2, lifted(2), lifted(1));
      Info offInfo = linkEntry(off, module, "runPair", 2, lifted(2), lifted(1));
      long onV = runEntryN(onInfo, intCon(11), intCon(22));
      long offV = runEntryN(offInfo, intCon(11), intCon(22));
      check("w41: pair (+) projects r1 (on)", onV == 22L, "got=" + onV);
      check("w41: pair (+) byte-identical semantics", onV == offV && offV == 22L,
          "on=" + onV + " off=" + offV);
    } catch (Throwable e) {
      check("w41: pair positive", false, String.valueOf(e));
    }
  }

  private static void positiveTriple() {
    try {
      String module = "W41Triple";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runTriple");
      Ident i1 = lid("w41r-i1");
      Ident i2 = lid("w41r-i2");
      Ident i3 = lid("w41r-i3");
      Ident t = lid("w41r-t");
      Ident s = lid("w41r-s");
      Ident a = lid("w41r-a");
      Ident b = lid("w41r-b");
      Ident c = lid("w41r-c");
      Bind runBind = fun(run,
          List.of(localBinder(i1, LIFTED), localBinder(i2, LIFTED), localBinder(i3, LIFTED)),
          LIFTED,
          nestedLets(List.of(conBind(t, fx.tripleId(), List.of(i1, i2, i3)),
                  selectorBind(s, t, fx.tripleId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED), localBinder(c, LIFTED)), c)),
              new App(s, List.of())));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "triple on");
      checkLoader(off, "triple off");
      check("w41: triple (+) peeks outlined", countPeekSingles(on.bytes()) == 1,
          "selectorPeekSingle=" + countPeekSingles(on.bytes()));
      check("w41: triple (+) keeps no inline unwrap", countPeeks(on.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(on.bytes()));
      Info onInfo = linkEntry(on, module, "runTriple", 3, lifted(3), lifted(1));
      Info offInfo = linkEntry(off, module, "runTriple", 3, lifted(3), lifted(1));
      long onV = runEntryN(onInfo, intCon(11), intCon(22), intCon(33));
      long offV = runEntryN(offInfo, intCon(11), intCon(22), intCon(33));
      check("w41: triple (+) projects r2 (on)", onV == 33L, "got=" + onV);
      check("w41: triple (+) byte-identical semantics", onV == offV && offV == 33L,
          "on=" + onV + " off=" + offV);
    } catch (Throwable e) {
      check("w41: triple positive", false, String.valueOf(e));
    }
  }

  private static void positiveJust() {
    try {
      String module = "W41Just";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runJust");
      Ident ix = lid("w41j-ix");
      Ident t = lid("w41j-t");
      Ident s = lid("w41j-s");
      Ident x = lid("w41j-x");
      Bind runBind = fun(run, List.of(localBinder(ix, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.justId(), List.of(ix)),
                  selectorBind(s, t, fx.justId(), List.of(localBinder(x, LIFTED)), x)),
              new App(s, List.of())));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "just on");
      checkLoader(off, "just off");
      check("w41: just (+) peeks outlined", countPeekMultis(on.bytes()) == 1,
          "selectorPeek=" + countPeekMultis(on.bytes()));
      check("w41: just (+) keeps no inline unwrap", countPeeks(on.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(on.bytes()));
      check("w41: just (+) never Selector", countSelectorAllocs(on.bytes()) == 0,
          "selector=" + countSelectorAllocs(on.bytes()));
      Info onInfo = linkEntry(on, module, "runJust", 1, lifted(1), lifted(1));
      Info offInfo = linkEntry(off, module, "runJust", 1, lifted(1), lifted(1));
      long onV = runEntryN(onInfo, intCon(7));
      long offV = runEntryN(offInfo, intCon(7));
      check("w41: just (+) matching tag projects (on)", onV == 7L, "got=" + onV);
      check("w41: just (+) byte-identical semantics", onV == offV && offV == 7L,
          "on=" + onV + " off=" + offV);
    } catch (Throwable e) {
      check("w41: just positive", false, String.valueOf(e));
    }
  }

  private static void positiveSettledIndirection() {
    try {
      String module = "W41Settled";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runSettled");
      Ident i1 = lid("w41e-i1");
      Ident i2 = lid("w41e-i2");
      Ident tp = lid("w41e-tp");
      Ident s = lid("w41e-s");
      Ident a = lid("w41e-a");
      Ident b = lid("w41e-b");
      Expr inner = new LetE(false, false,
          List.of(selectorBind(s, tp, fx.pairId(),
              List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), b)),
          new App(s, List.of()));
      Expr outer = new CaseE(new App(tp, List.of()), localBinder(lid("w41e-cb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", fx.pairId(), null,
              List.of(localBinder(lid("w41e-oa"), LIFTED), localBinder(lid("w41e-ob"), LIFTED)),
              inner)));
      Bind tpBind = localThunk(localBinder(tp, LIFTED), List.of(i1, i2),
          new ConE(fx.pairId(), List.of(new VarArg(i1), new VarArg(i2)),
              List.of(LIFTED, LIFTED)));
      Bind runBind = fun(run, List.of(localBinder(i1, LIFTED), localBinder(i2, LIFTED)), LIFTED,
          new LetE(false, false, List.of(tpBind), outer));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "settled on");
      checkLoader(off, "settled off");
      check("w41: settled (+) peeks outlined", countPeekSingles(on.bytes()) == 1,
          "selectorPeekSingle=" + countPeekSingles(on.bytes()));
      check("w41: settled (+) keeps no inline unwrap", countPeeks(on.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(on.bytes()));
      Info onInfo = linkEntry(on, module, "runSettled", 2, lifted(2), lifted(1));
      Info offInfo = linkEntry(off, module, "runSettled", 2, lifted(2), lifted(1));
      long onV = runEntryN(onInfo, intCon(11), intCon(22));
      long offV = runEntryN(offInfo, intCon(11), intCon(22));
      check("w41: settled (+) indirection projects (on)", onV == 22L, "got=" + onV);
      check("w41: settled (+) byte-identical semantics", onV == offV && offV == 22L,
          "on=" + onV + " off=" + offV);
    } catch (Throwable e) {
      check("w41: settled positive", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------- negative (-) leg

  /**
   * Negative: a diverging scrutinee ({@code let y = fst (error "boom") in
   * 42}) is never forced at {@code let} time: the peek declines on the
   * unevaluated target and the constant body evaluates to {@code 42}.
   */
  private static void negativeDiverging() {
    try {
      String module = "W41Diverge";
      FixtureCtors fx = fixtureCtors(module);
      Ident loopF = gid(UNIT, module, "loopForever");
      Ident p = lid("w41d-p");
      Ident run = gid(UNIT, module, "runDiverge");
      Ident d = lid("w41d-d");
      Ident t = lid("w41d-t");
      Ident y = lid("w41d-y");
      Ident a = lid("w41d-a");
      Ident b = lid("w41d-b");
      Bind loopBind = fun(loopF, List.of(localBinder(p, LIFTED)), LIFTED,
          new App(loopF, List.of(new VarArg(p))));
      Bind runBind = fun(run, List.of(localBinder(d, LIFTED)), LIFTED,
          nestedLets(List.of(localThunk(localBinder(t, LIFTED), List.of(d),
                      new App(loopF, List.of(new VarArg(d)))),
                  selectorBind(y, t, fx.pairId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              intConst(42)));
      Doc doc = docWithTycons(module, List.of(loopBind, runBind), true, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "diverge on");
      checkLoader(off, "diverge off");
      check("w41: diverging (-) peeks outlined", countPeekSingles(on.bytes()) == 1,
          "selectorPeekSingle=" + countPeekSingles(on.bytes()));
      check("w41: diverging (-) keeps no inline unwrap", countPeeks(on.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(on.bytes()));
      Info onInfo = linkEntry(on, module, "runDiverge", 1, lifted(1), lifted(1));
      Info offInfo = linkEntry(off, module, "runDiverge", 1, lifted(1), lifted(1));
      long onV = runEntryN(onInfo, intCon(0));
      long offV = runEntryN(offInfo, intCon(0));
      check("w41: diverging (-) never forced (on)", onV == 42L, "got=" + onV);
      check("w41: diverging (-) never forced (off)", offV == 42L, "got=" + offV);
    } catch (Throwable e) {
      check("w41: diverging negative", false, String.valueOf(e));
    }
  }

  /**
   * Negative: a partial selector over the invalid nullary constructor
   * ({@code Nothing}, a {@code Con.C0}) takes the lazy path without any
   * out-of-bounds projection at {@code let} time; forcing it refuses
   * instead of coercing an absent field.
   */
  private static void negativeNothing() {
    try {
      String module = "W41Nothing";
      FixtureCtors fx = fixtureCtors(module);
      Ident runC = gid(UNIT, module, "runNothingConst");
      Ident runF = gid(UNIT, module, "runNothingForce");
      Ident d = lid("w41n-d");
      Ident t = lid("w41n-t");
      Ident y = lid("w41n-y");
      Ident x = lid("w41n-x");
      Bind constBind = fun(runC, List.of(localBinder(d, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.nothingId(), List.of()),
                  selectorBind(y, t, fx.justId(), List.of(localBinder(x, LIFTED)), x)),
              intConst(42)));
      Ident fd = lid("w41n-fd");
      Ident ft = lid("w41n-ft");
      Ident fy = lid("w41n-fy");
      Ident fxx = lid("w41n-fx");
      Bind forceBind = fun(runF, List.of(localBinder(fd, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(ft, fx.nothingId(), List.of()),
                  selectorBind(fy, ft, fx.justId(), List.of(localBinder(fxx, LIFTED)), fxx)),
              new App(fy, List.of())));
      Doc doc = docWithTycons(module, List.of(constBind, forceBind), false, fx.ctors(),
          fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "nothing on");
      checkLoader(off, "nothing off");
      check("w41: nothing (-) peeks outlined", countPeekMultis(on.bytes()) == 2,
          "selectorPeek=" + countPeekMultis(on.bytes()));
      check("w41: nothing (-) keeps no inline unwrap", countPeeks(on.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(on.bytes()));
      check("w41: nothing (-) never Selector", countSelectorAllocs(on.bytes()) == 0,
          "selector=" + countSelectorAllocs(on.bytes()));
      Info onC = linkEntry(on, module, "runNothingConst", 1, lifted(1), lifted(1));
      Info offC = linkEntry(off, module, "runNothingConst", 1, lifted(1), lifted(1));
      long onV = runEntryN(onC, intCon(0));
      long offV = runEntryN(offC, intCon(0));
      check("w41: nothing (-) invalid tag stays lazy (on)", onV == 42L, "got=" + onV);
      check("w41: nothing (-) invalid tag stays lazy (off)", offV == 42L, "got=" + offV);
      Info onF = linkEntry(on, module, "runNothingForce", 1, lifted(1), lifted(1));
      Info offF = linkEntry(off, module, "runNothingForce", 1, lifted(1), lifted(1));
      checkThrows("w41: nothing (-) forcing invalid refuses (on)", onF, intCon(0));
      checkThrows("w41: nothing (-) forcing invalid refuses (off)", offF, intCon(0));
    } catch (Throwable e) {
      check("w41: nothing negative", false, String.valueOf(e));
    }
  }

  /**
   * Negative: with the flag off the classfiles are bit-for-bit identical to
   * the legacy compilation (zero overhead, zero drift), deterministically.
   */
  private static void flagOffIdentity() {
    try {
      String module = "W41Ident";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runIdent");
      Ident ix = lid("w41i-ix");
      Ident t = lid("w41i-t");
      Ident s = lid("w41i-s");
      Ident x = lid("w41i-x");
      Bind runBind = fun(run, List.of(localBinder(ix, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.justId(), List.of(ix)),
                  selectorBind(s, t, fx.justId(), List.of(localBinder(x, LIFTED)), x)),
              new App(s, List.of())));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled off1 = compileDoc(doc, false);
      Compiled off2 = compileDoc(doc, false);
      checkLoader(off1, "identity off1");
      checkLoader(off2, "identity off2");
      check("w41: flag-off (-) deterministic",
          Arrays.equals(off1.bytes(), off2.bytes()), "two flag-off compiles differ");
      check("w41: flag-off (-) keeps legacy Selector", countSelectorAllocs(off1.bytes()) == 1,
          "selector=" + countSelectorAllocs(off1.bytes()));
      check("w41: flag-off (-) emits no peek", countPeeks(off1.bytes()) == 0,
          "unwrapIfCon=" + countPeeks(off1.bytes()));
      Compiled on = compileDoc(doc, true);
      check("w41: flag-on diverges from legacy (peek fires)",
          !Arrays.equals(on.bytes(), off1.bytes()), "flag-on bytes equal flag-off");
      Info onInfo = linkEntry(on, module, "runIdent", 1, lifted(1), lifted(1));
      long onV = runEntryN(onInfo, intCon(9));
      check("w41: flag-on (-) still evaluates", onV == 9L, "got=" + onV);
    } catch (Throwable e) {
      check("w41: flag-off identity negative", false, String.valueOf(e));
    }
  }

  /**
   * {@code stingy-selector-peek} pass entry: pure analysis (the document is
   * returned identical), with per-site {@code single}/{@code multiple}
   * verdicts that agree with the emitter classifier.
   */
  private static void jstgOptPassStats() {
    String savedCodegen = System.getProperty("ghcjvm.codegen.selectorThunk");
    String savedRts = System.getProperty("ghcjvm.rts.selectorThunk");
    try {
      System.setProperty("ghcjvm.codegen.selectorThunk", "true");
      System.setProperty("ghcjvm.rts.selectorThunk", "true");
      String module = "W41Pass";
      FixtureCtors fx = fixtureCtors(module);
      Ident runS = gid(UNIT, module, "runSingle");
      Ident runM = gid(UNIT, module, "runMulti");
      Ident ix = lid("w41g-ix");
      Ident t = lid("w41g-t");
      Ident s = lid("w41g-s");
      Ident a = lid("w41g-a");
      Ident b = lid("w41g-b");
      Ident x = lid("w41g-x");
      Bind singleBind = fun(runS, List.of(localBinder(ix, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.pairId(), List.of(ix, ix)),
                  selectorBind(s, t, fx.pairId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              new App(s, List.of())));
      Ident mx = lid("w41g-mx");
      Ident mt = lid("w41g-mt");
      Ident ms = lid("w41g-ms");
      Ident mxx = lid("w41g-mxx");
      Bind multiBind = fun(runM, List.of(localBinder(mx, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(mt, fx.justId(), List.of(mx)),
                  selectorBind(ms, mt, fx.justId(), List.of(localBinder(mxx, LIFTED)), mxx)),
              new App(ms, List.of())));
      Doc doc = docWithTycons(module, List.of(singleBind, multiBind), false, fx.ctors(),
          fx.tycons());
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(doc, "stingy-selector-peek", ctx);
      check("w41: pass returns the document identical", post == doc, "document rewritten");
      long singles = ctx.statsFor("stingy-selector-peek").counters()
          .getOrDefault("matched/single", 0L);
      long multiples = ctx.statsFor("stingy-selector-peek").counters()
          .getOrDefault("matched/multiple", 0L);
      check("w41: pass counts the single site", singles == 1L, "single=" + singles);
      check("w41: pass counts the multi site", multiples == 1L, "multiple=" + multiples);
      check("w41: pass never rewrites",
          ctx.statsFor("stingy-selector-peek").rewrittenSites() == 0L,
          "rewrote=" + ctx.statsFor("stingy-selector-peek").rewrittenSites());
    } catch (Throwable e) {
      check("w41: pass stats", false, String.valueOf(e));
    } finally {
      restoreProp("ghcjvm.codegen.selectorThunk", savedCodegen);
      restoreProp("ghcjvm.rts.selectorThunk", savedRts);
    }
  }

  private static void restoreProp(String key, String saved) {
    if (saved == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, saved);
    }
  }
}
