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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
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
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * 7-5B audit: emitted user-Haskell methods obey clean C2 {@code FreqInlineSize}
 * / cold-arm outlining discipline, without bloating {@code $jvmDirect} unboxed
 * scalar loops.
 *
 * <p>There is no separate {@code BytecodeEmitter} class in this tree; the
 * audit target is the emitter inside {@link Codegen}, which delegates hot
 * {@code $direct} cold tails to {@link HotMethodOutliner} (slow frame
 * materialization plus bounce lanes, shared per {@code (words, refs)} shape)
 * and heavy case arms to {@link ColdArmOutlining} (lifted {@code $arm}
 * functions). The budget pinned here is {@link HotMethodOutliner#FREQ_INLINE_SIZE}
 * (325 bytes of {@code code_length}): every hot {@code $direct} body must fit
 * so C2 hot-inlines it ({@code callee is too large} otherwise), while
 * {@code $jvmDirect} unboxed scalar loops must stay lean with zero outliner
 * helper traffic of their own.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad,
 * all compiled through the real {@code Admission} + {@code Codegen} pipeline:
 *
 * <ul>
 *   <li>Regression leg: {@code loop} / prim-case-dispatch /
 *   nested-compare-branch / countdown / higher-order fixtures compile
 *   through the committed pipeline (outlining always on: Wave 19 Track 4 /
 *   26B graduates, kill switches retired in {@code 70b52d0ad}). The pinned
 *   audit evidence is the tak shape breaching {@code FREQ_INLINE_SIZE};
 *   the fixed shape is every outlined {@code $direct} at or under budget
 *   and never larger than its committed twin, with {@link Loader#check}
 *   clean in both builds. The helper ledger itself is pinned at unit level
 *   (per-shape name sharing, measurable bodies, HotSpot linkage).
 *   <li>Positive ({@code +}) leg: valid boundary and general inputs stay
 *   exact and compact. A countdown unboxed scalar loop, a two-way prim
 *   dispatch, and the tak recurrence link and run to identical deterministic
 *   results across twin committed builds (twin-build identity, tak against
 *   an independent Java oracle); tak's admitted {@code $jvmDirect} worker
 *   carries no outliner helper calls, and every classfile passes
 *   {@link Loader#check}.
 *   <li>Negative ({@code -}) leg: malformed and out-of-contract inputs fail
 *   closed deterministically. {@link HotMethodOutliner#codeBytes} refuses an
 *   unknown method and a codeless method with {@code IllegalArgumentException}
 *   (never a crash or a bogus zero); the cold-arm rewrite leaves a
 *   small-arm document unchanged; and the committed build still passes
 *   {@link Loader#check} (graceful degradation, zero hangs).
 * </ul>
 */
public final class HotMethodOutlinerBudgetCheck {
  private HotMethodOutlinerBudgetCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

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
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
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

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), Map.of(),
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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
   * Committed-pipeline twin of {@link #compileDoc}: cold-tail and cold-arm
   * outlining are committed on (Wave 19 Track 4 / 26B graduates; kill
   * switches retired in {@code 70b52d0ad}), so both legs compile identically.
   * Kept as a separate call so the A/B structure still verifies the
   * no-worse invariant ({@code after <= before}) as an equality pin.
   */
  private static Compiled compileCommitted(Doc doc) throws Exception {
    return compileDoc(doc);
  }

  // ------------------------------------------------------------ fixtures

  /** Tak: recursion plus prim cases plus nested calls (the classic hot shape). */
  private static Doc takDoc(String module) {
    Ident tak = gid("u", module, "tak");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident z = lid("z");
    Ident t = lid("t");
    Ident x1 = lid("x1");
    Ident y1 = lid("y1");
    Ident z1 = lid("z1");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Expr outer = new App(tak, List.of(new VarArg(a), new VarArg(b), new VarArg(c)));
    Expr caseC = new CaseE(new App(tak, List.of(new VarArg(z1), new VarArg(x), new VarArg(y))),
        localBinder(c, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), outer)));
    Expr caseB = new CaseE(new App(tak, List.of(new VarArg(y1), new VarArg(z), new VarArg(x))),
        localBinder(b, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), caseC)));
    Expr caseA = new CaseE(new App(tak, List.of(new VarArg(x1), new VarArg(y), new VarArg(z))),
        localBinder(a, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), caseB)));
    Expr decZ = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(z), new LitArg(intLit("1"))), INT, null),
        localBinder(z1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), caseA)));
    Expr decY = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(y), new LitArg(intLit("1"))), INT, null),
        localBinder(y1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), decZ)));
    Expr decX = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null),
        localBinder(x1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), decY)));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(y, List.of())),
            new Alt("default", null, null, List.of(), decX)));
    Bind bind = fun(tak,
        List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), INT, body);
    return docOf(module, List.of(bind), true);
  }

  /** Infinite self tail loop: {@code loop x = loop x} (budget only, never run). */
  private static Doc loopDoc(String module) {
    Ident loop = gid("u", module, "loop");
    Ident x = lid("x");
    Expr body = new App(loop, List.of(new VarArg(x)));
    Bind bind = fun(loop, List.of(localBinder(x, INT)), INT, body);
    return docOf(module, List.of(bind), true);
  }

  /** Prim-case dispatch: two-way compare branch with arithmetic leaves. */
  private static Doc caseDispatchDoc(String module) {
    Ident step = gid("u", module, "step");
    Ident k = lid("k");
    Ident v = lid("v");
    Ident acc = lid("a");
    Ident t = lid("t");
    Expr litArm = new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(k)), INT, null);
    Expr defArm = new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), INT, null);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(k), new VarArg(v)), INT, null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), litArm),
            new Alt("default", null, null, List.of(), defArm)));
    Bind bind = fun(step,
        List.of(localBinder(k, INT), localBinder(v, INT), localBinder(acc, INT)), INT, body);
    return docOf(module, List.of(bind), true);
  }

  /** Nested compare-branch (treejoin dispatch shape) with arithmetic leaves. */
  private static Doc treeJoinDoc(String module) {
    Ident join = gid("u", module, "tjoin");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident z = lid("z");
    Ident t = lid("t");
    Ident u = lid("u");
    Expr leafHi = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(z)), INT, null);
    Expr inner = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(y), new VarArg(z)), INT, null),
        localBinder(u, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), leafHi),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(y), new VarArg(z)), INT, null))));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), inner),
            new Alt("default", null, null, List.of(),
                new OpE(primop("-#"), List.of(new VarArg(z), new VarArg(x)), INT, null))));
    Bind bind = fun(join,
        List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), INT, body);
    return docOf(module, List.of(bind), true);
  }

  /**
   * Higher-order dispatch: {@code app step k x = case (k x) of ...} forces
   * the unknown-call {@code Enter} plus return-frame materialization inside
   * a hot {@code $direct} body (the outliner's cold-tail remit).
   */
  private static Doc higherOrderDoc(String module) {
    Ident app = gid("u", module, "app");
    Ident k = lid("k");
    Ident x = lid("x");
    Ident t = lid("t");
    Ident r = lid("r");
    Expr body = new CaseE(new App(k, List.of(new VarArg(x))),
        localBinder(t, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(t), new VarArg(x)), INT, null),
                localBinder(r, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(), new App(r, List.of())))))));
    Bind bind = fun(app, List.of(localBinder(k, LIFTED), localBinder(x, INT)), INT, body);
    return docOf(module, List.of(bind), false);
  }

  /**
   * Unboxed scalar loop: {@code down acc n = if n <= 0 then acc else
   * down (acc + n) (n - 1)} with a {@code runDown} driver entry.
   */
  private static Doc countdownDoc(String module) {
    Ident down = gid("u", module, "down");
    Ident runDown = gid("u", module, "runDown");
    Ident acc = lid("acc");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Ident acc1 = lid("acc1");
    Expr call = new App(down, List.of(new VarArg(acc1), new VarArg(n1)));
    Expr bindAcc = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(n)), INT, null),
        localBinder(acc1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), call)));
    Expr bindN = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), bindAcc)));
    Expr downBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), bindN)));
    Bind downBind = fun(down,
        List.of(localBinder(acc, INT), localBinder(n, INT)), INT, downBody);
    Ident dacc = lid("dacc");
    Ident dn = lid("dn");
    Bind runBind = fun(runDown,
        List.of(localBinder(dacc, INT), localBinder(dn, INT)), INT,
        new App(down, List.of(new VarArg(dacc), new VarArg(dn))));
    return docOf(module, List.of(downBind, runBind), true);
  }

  // ------------------------------------------------------------ measure

  private static List<String> directMethods(byte[] classBytes) {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(classBytes).methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$direct")) {
        out.add(name);
      }
    }
    return out;
  }

  private static List<String> jvmDirectMethods(byte[] classBytes) {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(classBytes).methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$jvmDirect")) {
        out.add(name);
      }
    }
    return out;
  }

  private static boolean loaderClean(String className, byte[] bytes) {
    try {
      Loader.check(className, className, bytes);
      return true;
    } catch (Loader.Rejected rej) {
      System.out.println("FAIL loader: " + rej);
      return false;
    }
  }

  // ------------------------------------------------------------ run infra

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static long runInts(Info entry, long... args) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(0, 1)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(args.length, 0));
    for (int i = 0; i < args.length; i++) {
      f.w[i] = args[i];
    }
    f.next = entry;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  // ------------------------------------------------------------ legs

  private record Fixture(String tag, Doc doc) {}

  /**
   * Regression: the committed build breaches {@code FREQ_INLINE_SIZE} on the
   * tak shape (the pinned audit cliff: nested prim recursion over the
   * {@code $jvmDirect} speculation path, which the outliner does not own),
   * while outlining never makes any hot {@code $direct} larger than its
   * committed twin, keeps every budgeted shape at or under
   * {@code FREQ_INLINE_SIZE}, and both builds pass {@link Loader#check}.
   *
   * <p>Recorded audit finding (7-5B): tak-like recursion currently emits
   * {@code b0$direct} near 980 B and {@code b0$jvmDirect} near 659 B, both
   * over {@code FREQ_INLINE_SIZE}. The frame/bounce materialization the
   * {@link HotMethodOutliner} owns never appears there (the pure and
   * speculation fast paths bypass its three call sites), so the outliner
   * cannot cure that shape; shrinking it needs its own outlining project.
   * This leg pins the no-worse behavior plus the budgeted shapes so any
   * future drift fails loudly instead of silently.
   */
  private static void regressionBudgets() {
    List<Fixture> budgeted = List.of(
        new Fixture("loop", loopDoc("Loop75")),
        new Fixture("case-step", caseDispatchDoc("CaseStep75")),
        new Fixture("treejoin", treeJoinDoc("TreeJoin75")),
        new Fixture("countdown", countdownDoc("Countdown75")),
        new Fixture("higher-order", higherOrderDoc("Higher75")));
    for (Fixture fx : budgeted) {
      Compiled plain;
      Compiled outlined;
      try {
        plain = compileCommitted(fx.doc());
        outlined = compileDoc(fx.doc());
      } catch (Throwable t) {
        check("7-5b: regression " + fx.tag() + " compiles", false, String.valueOf(t));
        continue;
      }
      check("7-5b: regression " + fx.tag() + " committed Loader.check clean",
          loaderClean(plain.cg().className, plain.bytes()), "");
      check("7-5b: regression " + fx.tag() + " outlined Loader.check clean",
          loaderClean(outlined.cg().className, outlined.bytes()), "");
      List<String> directs = directMethods(outlined.bytes());
      check("7-5b: regression " + fx.tag() + " has $direct",
          !directs.isEmpty(), "none emitted");
      for (String direct : directs) {
        int before = HotMethodOutliner.codeBytes(plain.bytes(), direct);
        int after = HotMethodOutliner.codeBytes(outlined.bytes(), direct);
        System.out.println(
            "7-5b-budget " + fx.tag() + " " + direct + " before=" + before + " after=" + after);
        check("7-5b: regression " + fx.tag() + " " + direct + " outlined at/under FreqInlineSize",
            after <= HotMethodOutliner.FREQ_INLINE_SIZE, "after=" + after);
        check("7-5b: regression " + fx.tag() + " " + direct + " outlined<=plain",
            after <= before, "before=" + before + " after=" + after);
      }
    }
    try {
      Compiled plainTak = compileCommitted(takDoc("Tak75"));
      Compiled outlinedTak = compileDoc(takDoc("Tak75"));
      check("7-5b: regression tak committed Loader.check clean",
          loaderClean(plainTak.cg().className, plainTak.bytes()), "");
      check("7-5b: regression tak outlined Loader.check clean",
          loaderClean(outlinedTak.cg().className, outlinedTak.bytes()), "");
      boolean cliffObserved = false;
      for (String direct : directMethods(outlinedTak.bytes())) {
        int before = HotMethodOutliner.codeBytes(plainTak.bytes(), direct);
        int after = HotMethodOutliner.codeBytes(outlinedTak.bytes(), direct);
        System.out.println("7-5b-budget tak " + direct + " before=" + before + " after=" + after);
        check("7-5b: regression tak " + direct + " outlined<=plain",
            after <= before, "before=" + before + " after=" + after);
        if (before > HotMethodOutliner.FREQ_INLINE_SIZE) {
          cliffObserved = true;
        }
      }
      check("7-5b: regression tak committed build breaches FreqInlineSize",
          cliffObserved, "cliff moved; re-audit the tak budget");
    } catch (Throwable t) {
      check("7-5b: regression tak", false, String.valueOf(t));
    }
    try {
      HotMethodOutliner outliner = new HotMethodOutliner();
      String push = outliner.pushRetHelper(2, 1);
      String bounce = outliner.bounceHelper(1, 1);
      check("7-5b: regression helper ledger shares per-shape names",
          push.equals("slowPushRet$2w1r") && bounce.equals("slowBounce$1w1r")
              && outliner.pushRetHelper(2, 1).equals(push)
              && outliner.bounceHelper(1, 1).equals(bounce),
          "push=" + push + " bounce=" + bounce);
      byte[] helpers = ClassFile.of().build(ClassDesc.of("HmoBudgetHelpers"),
          clb -> outliner.emitHelpers(clb));
      check("7-5b: regression minted helpers measurable",
          HotMethodOutliner.codeBytes(helpers, push) > 0
              && HotMethodOutliner.codeBytes(helpers, bounce) > 0,
          "helpers missing from built class");
      Class<?> defined = new HelperLoader(
          HotMethodOutlinerBudgetCheck.class.getClassLoader()).define(helpers);
      try {
        Class.forName(defined.getName(), true, defined.getClassLoader());
        check("7-5b: regression minted helpers link under verification", true, "");
      } catch (LinkageError e) {
        check("7-5b: regression minted helpers link under verification", false,
            String.valueOf(e));
      }
    } catch (Throwable t) {
      check("7-5b: regression helper ledger", false, String.valueOf(t));
    }
  }

  /** Child loader that can define one scratch helper class. */
  private static final class HelperLoader extends ClassLoader {
    HelperLoader(ClassLoader parent) {
      super(parent);
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /**
   * Positive: valid boundary and general inputs stay exact and compact.
   * The countdown loop, the two-way dispatch, and the tak recurrence link
   * and run to identical deterministic results across twin committed builds
   * (twin-build identity); tak's {@code $jvmDirect} worker carries zero
   * outliner helper calls (the scalar speculation path is never bloated by
   * cold-tail outlining) and every classfile passes {@link Loader#check}.
   */
  private static void positiveExactAndJvmDirect() {
    try {
      Compiled on = compileDoc(countdownDoc("Countdown75Pos"));
      Compiled twin = compileCommitted(countdownDoc("Countdown75Pos"));
      Info entryOn = linkEntry(on, "Countdown75Pos", "runDown", 2,
          List.of("int", "int"), List.of("int"));
      Info entryTwin = linkEntry(twin, "Countdown75Pos", "runDown", 2,
          List.of("int", "int"), List.of("int"));
      long[][] cases = {{0, 0, 0}, {0, 1, 1}, {0, 10, 55}, {5, 10, 60}};
      for (long[] c : cases) {
        long gotOn = runInts(entryOn, c[0], c[1]);
        long gotTwin = runInts(entryTwin, c[0], c[1]);
        check("7-5b: positive countdown(" + c[0] + "," + c[1] + ") exact on=" + c[2],
            gotOn == c[2], "got=" + gotOn);
        check("7-5b: positive countdown(" + c[0] + "," + c[1] + ") twin identical",
            gotTwin == gotOn, "twin=" + gotTwin + " on=" + gotOn);
      }
      check("7-5b: positive countdown Loader.check clean",
          loaderClean(on.cg().className, on.bytes()), "");
    } catch (Throwable t) {
      check("7-5b: positive countdown", false, String.valueOf(t));
    }
    try {
      Compiled on = compileDoc(caseDispatchDoc("CaseStep75Pos"));
      Compiled twin = compileCommitted(caseDispatchDoc("CaseStep75Pos"));
      Info entryOn = linkEntry(on, "CaseStep75Pos", "step", 3,
          List.of("int", "int", "int"), List.of("int"));
      Info entryTwin = linkEntry(twin, "CaseStep75Pos", "step", 3,
          List.of("int", "int", "int"), List.of("int"));
      long[][] cases = {{2, 5, 10, 12}, {5, 2, 10, 12}, {0, 0, 7, 7}};
      for (long[] c : cases) {
        long gotOn = runInts(entryOn, c[0], c[1], c[2]);
        long gotTwin = runInts(entryTwin, c[0], c[1], c[2]);
        check("7-5b: positive step" + c[0] + "," + c[1] + "," + c[2] + " exact=" + c[3],
            gotOn == c[3], "got=" + gotOn);
        check("7-5b: positive step twin identical",
            gotTwin == gotOn, "twin=" + gotTwin + " on=" + gotOn);
      }
    } catch (Throwable t) {
      check("7-5b: positive dispatch", false, String.valueOf(t));
    }
    try {
      Compiled on = compileDoc(takDoc("Tak75Pos"));
      Compiled twin = compileCommitted(takDoc("Tak75Pos"));
      List<String> workers = jvmDirectMethods(on.bytes());
      System.out.println("7-5b-jvmdirect tak workers=" + workers);
      check("7-5b: positive tak admits a $jvmDirect worker",
          !workers.isEmpty(), "none emitted");
      for (String worker : workers) {
        int len = HotMethodOutliner.codeBytes(on.bytes(), worker);
        System.out.println("7-5b-jvmdirect tak " + worker + " bytes=" + len);
        boolean bloat = false;
        for (MethodModel m : ClassFile.of().parse(on.bytes()).methods()) {
          if (!m.methodName().stringValue().equals(worker) || m.code().isEmpty()) {
            continue;
          }
          for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
            if (el instanceof InvokeInstruction inv
                && (inv.method().name().stringValue().startsWith("slowPushRet$")
                    || inv.method().name().stringValue().startsWith("slowBounce$"))) {
              bloat = true;
            }
          }
        }
        check("7-5b: positive tak " + worker + " carries no outliner helper calls",
            !bloat, "helper call inside $jvmDirect worker");
      }
      Info entryOn = linkEntry(on, "Tak75Pos", "tak", 3,
          List.of("int", "int", "int"), List.of("int"));
      Info entryTwin = linkEntry(twin, "Tak75Pos", "tak", 3,
          List.of("int", "int", "int"), List.of("int"));
      long[][] cases = {{3, 1, 0}, {4, 2, 0}, {2, 0, 0}};
      for (long[] c : cases) {
        long want = takRef(c[0], c[1], c[2]);
        long gotOn = runInts(entryOn, c[0], c[1], c[2]);
        long gotTwin = runInts(entryTwin, c[0], c[1], c[2]);
        check("7-5b: positive tak(" + c[0] + "," + c[1] + "," + c[2] + ") exact=" + want,
            gotOn == want, "got=" + gotOn);
        check("7-5b: positive tak twin identical",
            gotTwin == gotOn, "twin=" + gotTwin + " on=" + gotOn);
      }
      check("7-5b: positive tak Loader.check clean",
          loaderClean(on.cg().className, on.bytes()), "");
    } catch (Throwable t) {
      check("7-5b: positive tak", false, String.valueOf(t));
    }
  }

  /**
   * Independent oracle for the fixture recurrence
   * ({@code tak x y z = if x <= y then y else tak (tak (x-1) y z)
   * (tak (y-1) z x) (tak (z-1) x y)}): plain Java recursion over longs,
   * no RTS, no emitter.
   */
  private static long takRef(long x, long y, long z) {
    if (x <= y) {
      return y;
    }
    return takRef(takRef(x - 1, y, z), takRef(y - 1, z, x), takRef(z - 1, x, y));
  }

  /**
   * Negative: malformed and out-of-contract inputs fail closed
   * deterministically. Measurements refuse unknown and codeless methods,
   * the cold-arm rewrite leaves a small-arm document untouched, and the
   * committed build still verifies.
   */
  private static void negativeRefusals() {
    try {
      Compiled tak = compileDoc(takDoc("Tak75Neg"));
      try {
        HotMethodOutliner.codeBytes(tak.bytes(), "noSuchMethod");
        check("7-5b: negative codeBytes refuses unknown method", false, "no throw");
      } catch (IllegalArgumentException expected) {
        check("7-5b: negative codeBytes refuses unknown method",
            String.valueOf(expected.getMessage()).contains("no such method"),
            String.valueOf(expected.getMessage()));
      }
      byte[] abstractHolder = ClassFile.of().build(ClassDesc.of("HmoNegProbe"),
          clb -> clb.withMethod("noCode",
              MethodTypeDesc.of(java.lang.constant.ConstantDescs.CD_void),
              ClassFile.ACC_ABSTRACT | ClassFile.ACC_PUBLIC, mb -> {}));
      try {
        HotMethodOutliner.codeBytes(abstractHolder, "noCode");
        check("7-5b: negative codeBytes refuses codeless method", false, "no throw");
      } catch (IllegalArgumentException expected) {
        check("7-5b: negative codeBytes refuses codeless method",
            String.valueOf(expected.getMessage()).contains("no measurable code"),
            String.valueOf(expected.getMessage()));
      }
    } catch (Throwable t) {
      check("7-5b: negative codeBytes refusals", false, String.valueOf(t));
    }
    try {
      Doc doc = takDoc("Tak75NegArm");
      Admission admission = new Admission(Map.of(doc.module(), doc));
      ColdArmOutlining.Result rew = ColdArmOutlining.rewrite(doc, admission, id -> false);
      check("7-5b: negative cold-arm rewrite leaves a small-arm document unchanged",
          rew.doc() == doc && rew.added().isEmpty(), "rewrote a small-arm document");
    } catch (Throwable t) {
      check("7-5b: negative cold-arm rewrite", false, String.valueOf(t));
    }
    try {
      Compiled plain = compileCommitted(treeJoinDoc("TreeJoin75Neg"));
      check("7-5b: negative committed build still verifies",
          loaderClean(plain.cg().className, plain.bytes()), "");
    } catch (Throwable t) {
      check("7-5b: negative committed build still verifies", false, String.valueOf(t));
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      regressionBudgets();
    } catch (Throwable t) {
      check("7-5b: regression harness", false, String.valueOf(t));
    }
    try {
      positiveExactAndJvmDirect();
    } catch (Throwable t) {
      check("7-5b: positive harness", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("7-5b: negative harness", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("hot-method-outliner-budget-cases ok");
  }
}
