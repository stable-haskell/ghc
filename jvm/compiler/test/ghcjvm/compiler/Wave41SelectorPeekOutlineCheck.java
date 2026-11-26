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
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 41-01 outline check: the stingy selector peek outlined into
 * {@code Thunk.selectorPeekSingle} / {@code Thunk.selectorPeek} keeps hot
 * caller methods compact (single {@code INVOKESTATIC} callsite) with
 * identical evaluation semantics.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad
 * for the outlining remediation (the inline expansion bloated callers past
 * the C2 {@code FreqInlineSize=325B} cliff):
 *
 * <ul>
 *   <li>Regression leg: the flag-on caller method holds a single
 *   {@code INVOKESTATIC} to the peek helper (no inline {@code INSTANCEOF} /
 *   {@code CHECKCAST} / {@code NEW} left in the caller) and is strictly
 *   smaller than the measured pre-outline inline expansion (single-con
 *   {@code 111B}, multi-con {@code 117B}), while {@link Loader#check}
 *   passes and flag-off still emits the legacy {@code Thunk.selector}
 *   allocation deterministically.
 *   <li>Positive ({@code +}) leg: an already-evaluated {@code Con} with a
 *   matching tag returns the identical field object (no allocation on the
 *   taken path); a settled indirection peeks through; an unevaluated
 *   {@code Thunk} takes the lazy fallback and whole-module evaluation is
 *   identical flag-on versus flag-off.
 *   <li>Negative ({@code -}) leg: a wrong-tag {@code Con} (e.g. {@code
 *   Nothing} under a {@code Just} selector), a lane-missing {@code Con}, a
 *   {@code BlackHole}-claimed target, and a non-{@code Con} scrutinee never
 *   crash or mis-extract — they fall back to the lazy thunk (peek-or-null
 *   misses, or the integrated {@code Thunk.selector} allocation) and only
 *   refuse if the projection is later forced.
 * </ul>
 *
 * <p>See Note [Stingy Selector Peek Outline] in {@code Thunk} and Note
 * [Stingy Allocation-Site Selector Peeking] in {@code Codegen}.
 */
public final class Wave41SelectorPeekOutlineCheck {
  private Wave41SelectorPeekOutlineCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Pre-outline inline-expansion caller sizes (Temurin 25, Pair fixtures). */
  private static final int INLINE_SINGLE_BASELINE = 111;
  private static final int INLINE_MULTI_BASELINE = 117;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionSingleCompact();
    regressionMultiCompact();
    regressionFlagOffIdentity();
    positiveDirectHit();
    positiveDirectLazy();
    positiveJstgEval();
    negativeWrongTag();
    negativeBlackhole();
    negativeNonCon();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave41-selector-peek-outline-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static final String UNIT = "w41o";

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
    Expr body = new CaseE(new App(t, List.of()), localBinder(lid("w41o-cb"), LIFTED),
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
      Ident pairId, Ident aId, Ident bId, Ident nothingId, Ident justId) {}

  private static FixtureCtors fixtureCtors(String module) {
    Ident pairTy = tyconIdent(module, "PairTy");
    Ident pairId = conIdent(module, "Pair");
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
    ctors.put(aId.key(), new Constructor(aId, sumTy, 0, 2, rr, null));
    ctors.put(bId.key(), new Constructor(bId, sumTy, 1, 2, rr, null));
    ctors.put(nothingId.key(), new Constructor(nothingId, maybeTy, 0, 0, List.of(), null));
    ctors.put(justId.key(), new Constructor(justId, maybeTy, 1, 1, LIFTED, null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(pairTy.key(), new TyConEntry(pairTy, List.of(pairId), List.of(1)));
    tycons.put(sumTy.key(), new TyConEntry(sumTy, List.of(aId, bId), List.of(0, 1)));
    tycons.put(maybeTy.key(),
        new TyConEntry(maybeTy, List.of(nothingId, justId), List.of(0, 1)));
    return new FixtureCtors(ctors, tycons, pairId, aId, bId, nothingId, justId);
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
      check("w41o: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w41o: " + what + " passes Loader.check", false, String.valueOf(rej));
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

  private static int countThunkInvokes(byte[] bytes, String name) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Thunk", name);
  }

  /** Bytecode size of one parsed method (sum of instruction sizes). */
  private static int codeBytes(MethodModel m) {
    int n = 0;
    for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
      if (el instanceof Instruction in) {
        try {
          n += in.sizeInBytes();
        } catch (UnsupportedOperationException u) {
          n += 1;
        }
      }
    }
    return n;
  }

  private record MethodStats(String name, int bytes, int typeChecks, int peeks) {}

  /** Per-method stats looked up by name (empty stats when absent). */
  private static MethodStats methodStats(byte[] bytes, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !m.methodName().stringValue().equals(name)) {
        continue;
      }
      int typeChecks = 0;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof TypeCheckInstruction tci
            && (tci.opcode() == Opcode.INSTANCEOF || tci.opcode() == Opcode.CHECKCAST)) {
          typeChecks++;
        }
      }
      return new MethodStats(name, codeBytes(m), typeChecks, 0);
    }
    return new MethodStats(name, -1, -1, 0);
  }

  /** Per-method stats for the method holding the outlined peek call. */
  private static MethodStats peekCaller(byte[] bytes, String peekName) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      boolean holds = false;
      int typeChecks = 0;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof TypeCheckInstruction tci
            && (tci.opcode() == Opcode.INSTANCEOF || tci.opcode() == Opcode.CHECKCAST)) {
          typeChecks++;
        }
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")
            && inv.method().name().stringValue().equals(peekName)) {
          holds = true;
        }
      }
      if (holds) {
        return new MethodStats(m.methodName().stringValue(), codeBytes(m), typeChecks, 1);
      }
    }
    return new MethodStats("<none>", -1, -1, 0);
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
    f.pushInfo(ghcjvm.rts.Stop.frame(0, 1));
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

  // ------------------------------------------------- regression leg (outline)

  /**
   * Regression: the single-constructor caller holds one outlined
   * {@code selectorPeekSingle} callsite, no inline peek remains, and the
   * caller is strictly smaller than the pre-outline inline expansion.
   */
  private static void regressionSingleCompact() {
    try {
      String module = "W41oPair";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runPair");
      Ident i1 = lid("w41o-i1");
      Ident i2 = lid("w41o-i2");
      Ident t = lid("w41o-t");
      Ident s = lid("w41o-s");
      Ident a = lid("w41o-a");
      Ident b = lid("w41o-b");
      Bind runBind = fun(run, List.of(localBinder(i1, LIFTED), localBinder(i2, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.pairId(), List.of(i1, i2)),
                  selectorBind(s, t, fx.pairId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              new App(s, List.of())));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "outline-single on");
      checkLoader(off, "outline-single off");
      check("w41o: regression single has one outlined callsite",
          countThunkInvokes(on.bytes(), "selectorPeekSingle") == 1,
          "selectorPeekSingle=" + countThunkInvokes(on.bytes(), "selectorPeekSingle"));
      check("w41o: regression single keeps no inline unwrap",
          countThunkInvokes(on.bytes(), "unwrapIfCon") == 0,
          "unwrapIfCon=" + countThunkInvokes(on.bytes(), "unwrapIfCon"));
      check("w41o: regression single keeps no legacy Selector alloc",
          countThunkInvokes(on.bytes(), "selector") == 0,
          "selector=" + countThunkInvokes(on.bytes(), "selector"));
      MethodStats caller = peekCaller(on.bytes(), "selectorPeekSingle");
      MethodStats legacy = methodStats(off.bytes(), caller.name());
      check("w41o: regression single caller adds no type checks vs legacy",
          caller.peeks() == 1 && legacy.bytes() >= 0
              && caller.typeChecks() == legacy.typeChecks(),
          "outlined=" + caller + " legacy=" + legacy);
      check("w41o: regression single caller no larger than legacy",
          caller.bytes() >= 0 && caller.bytes() <= legacy.bytes(),
          "outlined=" + caller + " legacy=" + legacy);
      check("w41o: regression single caller strictly smaller than inline (" + INLINE_SINGLE_BASELINE
          + "B)", caller.bytes() >= 0 && caller.bytes() < INLINE_SINGLE_BASELINE,
          "caller=" + caller);
      Info onInfo = linkEntry(on, module, "runPair", 2, lifted(2), lifted(1));
      long onV = runEntryN(onInfo, intCon(11), intCon(22));
      check("w41o: regression single still evaluates", onV == 22L, "got=" + onV);
    } catch (Throwable e) {
      check("w41o: regression single compact", false, String.valueOf(e));
    }
  }

  /**
   * Regression: the multi-constructor (partial selector) caller holds one
   * outlined {@code selectorPeek} callsite with the general lazy thunk on
   * the miss branch, and stays strictly smaller than the inline expansion.
   */
  private static void regressionMultiCompact() {
    try {
      String module = "W41oWrong";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runWrongTagConst");
      Ident ix = lid("w41ow-ix");
      Ident t = lid("w41ow-t");
      Ident y = lid("w41ow-y");
      Ident a = lid("w41ow-a");
      Ident b = lid("w41ow-b");
      Bind runBind = fun(run, List.of(localBinder(ix, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.aId(), List.of(ix, ix)),
                  selectorBind(y, t, fx.bId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              intConst(42)));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "outline-multi on");
      checkLoader(off, "outline-multi off");
      check("w41o: regression multi has one outlined callsite",
          countThunkInvokes(on.bytes(), "selectorPeek") == 1,
          "selectorPeek=" + countThunkInvokes(on.bytes(), "selectorPeek"));
      check("w41o: regression multi keeps no inline unwrap",
          countThunkInvokes(on.bytes(), "unwrapIfCon") == 0,
          "unwrapIfCon=" + countThunkInvokes(on.bytes(), "unwrapIfCon"));
      check("w41o: regression multi never Selector",
          countThunkInvokes(on.bytes(), "selector") == 0,
          "selector=" + countThunkInvokes(on.bytes(), "selector"));
      MethodStats caller = peekCaller(on.bytes(), "selectorPeek");
      MethodStats legacy = methodStats(off.bytes(), caller.name());
      // The legacy multi callsite has no fast path at all, so size parity
      // with it is not the goal (the peek prologue is the price of the fast
      // path); the goals are zero added type checks and a strictly smaller
      // caller than the inline expansion.
      check("w41o: regression multi caller adds no type checks vs legacy",
          caller.peeks() == 1 && legacy.bytes() >= 0
              && caller.typeChecks() <= legacy.typeChecks(),
          "outlined=" + caller + " legacy=" + legacy);
      check("w41o: regression multi caller strictly smaller than inline (" + INLINE_MULTI_BASELINE
          + "B)", caller.bytes() >= 0 && caller.bytes() < INLINE_MULTI_BASELINE,
          "caller=" + caller);
      Info onInfo = linkEntry(on, module, "runWrongTagConst", 1, lifted(1), lifted(1));
      long onV = runEntryN(onInfo, intCon(5));
      check("w41o: regression multi wrong-tag stays lazy", onV == 42L, "got=" + onV);
    } catch (Throwable e) {
      check("w41o: regression multi compact", false, String.valueOf(e));
    }
  }

  /**
   * Regression: with the flag off the classfiles keep the legacy
   * {@code Thunk.selector} allocation deterministically (zero overhead and
   * zero drift when the outline gate is disabled).
   */
  private static void regressionFlagOffIdentity() {
    try {
      String module = "W41oIdent";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runIdent");
      Ident ix = lid("w41oi-ix");
      Ident t = lid("w41oi-t");
      Ident s = lid("w41oi-s");
      Ident x = lid("w41oi-x");
      Bind runBind = fun(run, List.of(localBinder(ix, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.justId(), List.of(ix)),
                  selectorBind(s, t, fx.justId(), List.of(localBinder(x, LIFTED)), x)),
              new App(s, List.of())));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      Compiled off1 = compileDoc(doc, false);
      Compiled off2 = compileDoc(doc, false);
      checkLoader(off1, "outline-identity off1");
      boolean deterministic = java.util.Arrays.equals(off1.bytes(), off2.bytes());
      check("w41o: regression flag-off deterministic", deterministic,
          "two flag-off compiles differ");
      check("w41o: regression flag-off keeps legacy Selector",
          countThunkInvokes(off1.bytes(), "selector") == 1,
          "selector=" + countThunkInvokes(off1.bytes(), "selector"));
      check("w41o: regression flag-off emits no outline call",
          countThunkInvokes(off1.bytes(), "selectorPeekSingle") == 0
              && countThunkInvokes(off1.bytes(), "selectorPeek") == 0
              && countThunkInvokes(off1.bytes(), "unwrapIfCon") == 0,
          "outline refs leaked into flag-off output");
    } catch (Throwable e) {
      check("w41o: regression flag-off identity", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------- positive (+) leg

  private static Info pairConInfo() {
    return Info.constructor("Pair", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info justConInfo() {
    return Info.constructor("Just", 1, new byte[] {Abi.REP_REF});
  }

  /**
   * Minimal executable thunk body backing THUNK-kind infos for the direct
   * RTS probes below (the bodies never run: fibers holding a claim are
   * abandoned without dispatch, exactly like a parked waiter).
   */
  private static final class ConstBody extends Code {
    private final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = null;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info dummyThunkInfo() {
    return new ConstBody("w41o-dummy").entry();
  }

  /**
   * Positive: an already-evaluated matching {@code Con} returns the
   * identical field object through both outlined helpers (no allocation on
   * the taken path), including through a settled indirection.
   */
  private static void positiveDirectHit() {
    try {
      Info pairInfo = pairConInfo();
      Con f0 = intCon(11);
      Con f1 = intCon(22);
      Con pair = Con.make(pairInfo, new long[0], new Object[] {f0, f1});
      Info selInfo = dummyThunkInfo();
      Object s0 = Thunk.selectorPeekSingle(selInfo, pair, 0);
      Object s1 = Thunk.selectorPeekSingle(selInfo, pair, 1);
      check("w41o: positive (+) single hits field 0 by identity", s0 == f0, "got=" + s0);
      check("w41o: positive (+) single hits field 1 by identity", s1 == f1, "got=" + s1);
      Object p0 = Thunk.selectorPeek(pair, 0, pairInfo);
      Object p1 = Thunk.selectorPeek(pair, 1, pairInfo);
      check("w41o: positive (+) multi hits field 0 by identity", p0 == f0, "got=" + p0);
      check("w41o: positive (+) multi hits field 1 by identity", p1 == f1, "got=" + p1);
      Info justInfo = justConInfo();
      Con x = intCon(7);
      Con just = Con.make(justInfo, new long[0], new Object[] {x});
      check("w41o: positive (+) multi Just hits by identity",
          Thunk.selectorPeek(just, 0, justInfo) == x, "missed");
      check("w41o: positive (+) single Just hits by identity",
          Thunk.selectorPeekSingle(selInfo, just, 0) == x, "missed");
      // Settled indirection (an evaluated thunk published over the Con)
      // peeks through, exactly like the inline `unwrapIfCon` fast path.
      Thunk settled = new Thunk(dummyThunkInfo());
      settled.publish(pair);
      check("w41o: positive (+) single peeks through settled indirection",
          Thunk.selectorPeekSingle(selInfo, settled, 1) == f1, "missed");
      check("w41o: positive (+) multi peeks through settled indirection",
          Thunk.selectorPeek(settled, 1, pairInfo) == f1, "missed");
    } catch (Throwable e) {
      check("w41o: positive direct hit", false, String.valueOf(e));
    }
  }

  /**
   * Positive: an unevaluated target never evaluates in the helper — the
   * single-constructor path allocates the lazy selector thunk, the
   * multi-constructor path reports a miss (null) for the general lazy
   * thunk — and evaluation stays identical flag-on versus flag-off.
   */
  private static void positiveDirectLazy() {
    try {
      Info selInfo = dummyThunkInfo();
      Thunk uneval = new Thunk(dummyThunkInfo());
      check("w41o: positive (+) unevaluated starts unevaluated",
          uneval.stateAcquire() == Thunk.UNEVALUATED, "state=" + uneval.stateAcquire());
      Object s = Thunk.selectorPeekSingle(selInfo, uneval, 0);
      check("w41o: positive (+) unevaluated single allocates lazily",
          s instanceof Thunk && s != uneval, "got=" + s);
      check("w41o: positive (+) unevaluated multi misses",
          Thunk.selectorPeek(uneval, 0, pairConInfo()) == null, "hit");
      check("w41o: positive (+) unevaluated stays unevaluated",
          uneval.stateAcquire() == Thunk.UNEVALUATED, "state=" + uneval.stateAcquire());
    } catch (Throwable e) {
      check("w41o: positive direct lazy", false, String.valueOf(e));
    }
  }

  /**
   * Positive: end-to-end projection through the outlined callsites
   * evaluates identically flag-on versus flag-off (valid boundary inputs:
   * single-constructor {@code Pair}, matching multi-constructor
   * {@code Just}).
   */
  private static void positiveJstgEval() {
    try {
      String module = "W41oEval";
      FixtureCtors fx = fixtureCtors(module);
      Ident runP = gid(UNIT, module, "runPair");
      Ident i1 = lid("w41oe-i1");
      Ident i2 = lid("w41oe-i2");
      Ident t = lid("w41oe-t");
      Ident s = lid("w41oe-s");
      Ident a = lid("w41oe-a");
      Ident b = lid("w41oe-b");
      Bind pairBind = fun(runP, List.of(localBinder(i1, LIFTED), localBinder(i2, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.pairId(), List.of(i1, i2)),
                  selectorBind(s, t, fx.pairId(), List.of(localBinder(a, LIFTED),
                      localBinder(b, LIFTED)), b)),
              new App(s, List.of())));
      Ident runJ = gid(UNIT, module, "runJust");
      Ident jx = lid("w41oe-jx");
      Ident jt = lid("w41oe-jt");
      Ident js = lid("w41oe-js");
      Ident jv = lid("w41oe-jv");
      Bind justBind = fun(runJ, List.of(localBinder(jx, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(jt, fx.justId(), List.of(jx)),
                  selectorBind(js, jt, fx.justId(), List.of(localBinder(jv, LIFTED)), jv)),
              new App(js, List.of())));
      Doc doc = docWithTycons(module, List.of(pairBind, justBind), false, fx.ctors(), fx.tycons());
      Compiled on = compileDoc(doc, true);
      Compiled off = compileDoc(doc, false);
      checkLoader(on, "outline-eval on");
      checkLoader(off, "outline-eval off");
      Info onP = linkEntry(on, module, "runPair", 2, lifted(2), lifted(1));
      Info offP = linkEntry(off, module, "runPair", 2, lifted(2), lifted(1));
      long onPv = runEntryN(onP, intCon(11), intCon(22));
      long offPv = runEntryN(offP, intCon(11), intCon(22));
      check("w41o: positive (+) Pair projects identically", onPv == 22L && offPv == 22L,
          "on=" + onPv + " off=" + offPv);
      Info onJ = linkEntry(on, module, "runJust", 1, lifted(1), lifted(1));
      Info offJ = linkEntry(off, module, "runJust", 1, lifted(1), lifted(1));
      long onJv = runEntryN(onJ, intCon(7));
      long offJv = runEntryN(offJ, intCon(7));
      check("w41o: positive (+) Just projects identically", onJv == 7L && offJv == 7L,
          "on=" + onJv + " off=" + offJv);
    } catch (Throwable e) {
      check("w41o: positive JSTG eval", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------- negative (-) leg

  /**
   * Negative: a wrong-tag {@code Con} or a lane-missing {@code Con} never
   * mis-extracts through the outlined helpers — the multi path misses
   * (invalid projection refuses on demand instead of coercing) and the
   * single path falls back to the lazy selector thunk — and the
   * end-to-end wrong-constructor case stays lazy while forcing raises.
   */
  private static void negativeWrongTag() {
    try {
      Info justInfo = justConInfo();
      Info nothingInfo = Info.constructor("Nothing", 0, new byte[0]);
      Con nothing = Con.make(nothingInfo, new long[0], new Object[0]);
      check("w41o: negative (-) Nothing under Just misses",
          Thunk.selectorPeek(nothing, 0, justInfo) == null, "hit");
      check("w41o: negative (-) Nothing single falls back lazily",
          Thunk.selectorPeekSingle(dummyThunkInfo(), nothing, 0) instanceof Thunk, "hit");
      // Same-shape cross-constructor miss: A (tag 0) under a B (tag 1)
      // selector must not project the wrong field.
      Info aInfo = Info.constructor("A", 0, new byte[] {Abi.REP_REF, Abi.REP_REF});
      Info bInfo = Info.constructor("B", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
      Con f0 = intCon(1);
      Con f1 = intCon(2);
      Con aCon = Con.make(aInfo, new long[0], new Object[] {f0, f1});
      check("w41o: negative (-) cross-tag same-shape misses",
          Thunk.selectorPeek(aCon, 1, bInfo) == null, "mis-extracted");
      String module = "W41oNeg";
      FixtureCtors fx = fixtureCtors(module);
      Ident runC = gid(UNIT, module, "runNothingConst");
      Ident d = lid("w41on-d");
      Ident t = lid("w41on-t");
      Ident y = lid("w41on-y");
      Ident x = lid("w41on-x");
      Bind constBind = fun(runC, List.of(localBinder(d, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(t, fx.nothingId(), List.of()),
                  selectorBind(y, t, fx.justId(), List.of(localBinder(x, LIFTED)), x)),
              intConst(42)));
      Ident runF = gid(UNIT, module, "runNothingForce");
      Ident fd = lid("w41on-fd");
      Ident ft = lid("w41on-ft");
      Ident fy = lid("w41on-fy");
      Ident fxx = lid("w41on-fx");
      Bind forceBind = fun(runF, List.of(localBinder(fd, LIFTED)), LIFTED,
          nestedLets(List.of(conBind(ft, fx.nothingId(), List.of()),
                  selectorBind(fy, ft, fx.justId(), List.of(localBinder(fxx, LIFTED)), fxx)),
              new App(fy, List.of())));
      Doc doc = docWithTycons(module, List.of(constBind, forceBind), false, fx.ctors(),
          fx.tycons());
      Compiled on = compileDoc(doc, true);
      checkLoader(on, "outline-negative on");
      Info onC = linkEntry(on, module, "runNothingConst", 1, lifted(1), lifted(1));
      long onV = runEntryN(onC, intCon(0));
      check("w41o: negative (-) invalid tag stays lazy", onV == 42L, "got=" + onV);
      Info onF = linkEntry(on, module, "runNothingForce", 1, lifted(1), lifted(1));
      checkThrows("w41o: negative (-) forcing invalid refuses", onF, intCon(0));
    } catch (Throwable e) {
      check("w41o: negative wrong tag", false, String.valueOf(e));
    }
  }

  /**
   * Negative: a {@code BlackHole}-claimed (under-evaluation) target never
   * crashes or mis-extracts in the outlined helpers — both paths fall back
   * to the lazy thunk.
   */
  private static void negativeBlackhole() {
    Fiber f = null;
    try {
      Thunk target = new Thunk(dummyThunkInfo());
      f = freshFiber();
      if (!f.reserve(4, 8)) {
        check("w41o: negative (-) blackhole setup", false, "fiber reserve failed");
        return;
      }
      int rc = target.enter(f);
      check("w41o: negative (-) target is BlackHole-owned",
          rc == Abi.CONTINUE && target.stateAcquire() == Thunk.BLACKHOLE,
          "rc=" + rc + " state=" + target.stateAcquire());
      Object s = null;
      Object p = null;
      try {
        s = Thunk.selectorPeekSingle(dummyThunkInfo(), target, 0);
        p = Thunk.selectorPeek(target, 0, pairConInfo());
      } catch (Throwable e) {
        check("w41o: negative (-) BlackHole never crashes", false, String.valueOf(e));
        return;
      }
      check("w41o: negative (-) BlackHole never crashes", true, "");
      check("w41o: negative (-) BlackHole single falls back lazily",
          s instanceof Thunk, "got=" + s);
      check("w41o: negative (-) BlackHole multi misses", p == null, "got=" + p);
    } catch (Throwable e) {
      check("w41o: negative blackhole", false, String.valueOf(e));
    }
  }

  /**
   * Negative: a non-{@code Con} scrutinee (including a {@code null}
   * field-carrying shape mismatch) fails closed deterministically — a miss
   * or a lazy fallback, never an exception or a coerced value.
   */
  private static void negativeNonCon() {
    try {
      Object probe = new Object();
      check("w41o: negative (-) non-Con multi misses",
          Thunk.selectorPeek(probe, 0, pairConInfo()) == null, "hit");
      check("w41o: negative (-) non-Con single falls back lazily",
          Thunk.selectorPeekSingle(dummyThunkInfo(), probe, 0) instanceof Thunk, "hit");
      Info c0Info = Info.constructor("C0", 3, new byte[0]);
      Con c0 = Con.make(c0Info, new long[0], new Object[0]);
      check("w41o: negative (-) lane-missing multi misses",
          Thunk.selectorPeek(c0, 0, c0Info) == null, "hit");
      check("w41o: negative (-) lane-missing single falls back lazily",
          Thunk.selectorPeekSingle(dummyThunkInfo(), c0, 0) instanceof Thunk, "hit");
      check("w41o: negative (-) negative lane misses",
          Thunk.selectorPeek(c0, -1, c0Info) == null, "hit");
    } catch (Throwable e) {
      check("w41o: negative non-Con", false, String.valueOf(e));
    }
  }
}
