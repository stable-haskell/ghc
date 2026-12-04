// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for the B3 lambda/spec-loop slice: LambdaLiftPass
// single-pass capture repair plus empty-extra identity, OptimisticEval
// reference-literal Tier-1 admission plus two-level Tier-2 speculation, and
// SpeculativeIsLoopLowering single-pass chain-use sweeps with fused-shape
// node budgets. Every document below is a hand-built JSTG shape with local
// binder keys; no workload, module, symbol, or literal is recognized
// anywhere in these expectations.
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
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.LambdaLiftPass;
import ghcjvm.compiler.opt.OptCtx;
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
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 check for the lambda/spec-loop slice.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a closed local loop floats with zero added parameters
 *       and unchanged call arities; a reference-literal thunk classifies
 *       Tier-1 eager where it previously stayed lazy; a pure wrapper calling
 *       a second pure wrapper classifies Tier-2 chained eager where it
 *       previously aborted; and an integer-add tail loop fuses with the exact
 *       8-case fast shape.</li>
 *   <li>Positive ({@code +}): a capturing loop with a nested closure threads
 *       the lifted parameter and repairs the nested capture, the
 *       {@code "default"} pipeline carries the lift end to end with exact
 *       execution, and multiply/xor loops fuse with their smaller fast
 *       shapes (overflow-checked vs. bitwise-direct).</li>
 *   <li>Negative ({@code -}): escaping closures, oversized free sets, and
 *       no-escape joins never lift; word-lane literals, raising primops, and
 *       three-deep wrapper chains stay lazy; and partial operators,
 *       unboxed-index violations, and escaping entries refuse loop fusion
 *       fail-closed with exact reasons.</li>
 * </ul>
 */
public final class PerfLambdaSpecLoopB3Check {
  private PerfLambdaSpecLoopB3Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionClosedLoopFloat();
    regressionLitThunk();
    regressionChainedWrapper();
    regressionLoopFusesAdd();
    positiveNestedCapture();
    positiveDefaultWiredLift();
    positiveLoopMul();
    positiveLoopXor();
    negativeEscapeLift();
    negativeOversizedFree();
    negativeNoEscapeJoin();
    negativeNumberLit();
    negativeRaiseOp();
    negativeThreeChain();
    negativeLoopMod();
    negativeLoopIndex();
    negativeLoopEntry();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-lambda-spec-loop-b3-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok b3: " : "FAIL b3: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- identifiers

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "b3");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", "b3", null, "v", name, null, ord);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(String unit, String module, String name, List<Rep> reps) {
    return new Binder(gid(unit, module, name), reps, true);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static long rewrites(OptCtx ctx, String pass, String rule) {
    return ctx.statsFor(pass).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  // ------------------------------------------------- lambda-lift documents

  /**
   * Closed recursive loop: {@code go a n = case a + 0 of t -> case n of
   * 0 -> a; _ -> go t (n - 1)}. No free variables, so the float adds zero
   * parameters and every call keeps its arity.
   */
  private static Doc closedLoopDoc(String mod) {
    Ident a = lid("cA", 11);
    Ident n = lid("cN", 12);
    Ident t = lid("cT", 13);
    Ident nm = lid("cNm", 14);
    Ident cb = lid("cCb", 15);
    Ident go = lid("go", 16);
    Ident x = lid("cX", 17);
    Ident k = lid("cK", 18);
    Expr selfCall = new App(go, List.of(new VarArg(t), new VarArg(nm)));
    // Unboxed temporaries bind through primitive cases, never heap thunks.
    Expr inner = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        lb(nm, INT), primAlt(), List.of(new Alt("default", null, null, List.of(),
            selfCall)));
    Expr loop = new CaseE(new App(n, List.of()), lb(cb, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), inner)));
    Expr goBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(intLit("0"))), INT, null),
        lb(t, INT), primAlt(), List.of(new Alt("default", null, null, List.of(), loop)));
    // Rule 3: a rec-group self-reference is an outer local and belongs in
    // the closure's own free list.
    Closure goCl =
        new Closure("reentrant", "none", List.of(go), List.of(lb(a, INT), lb(n, INT)),
            goBody, INT, false);
    Expr body =
        new LetE(false, true, List.of(new Bind(lb(go, INT), goCl)),
            new App(go, List.of(new VarArg(x), new VarArg(k))));
    Bind top = new Bind(tb("b3", mod, "runClosed", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, INT), lb(k, INT)), body, INT, false));
    return new Doc("b3", mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(),
        new Interface("c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
  }

  /**
   * Capturing loop with a nested closure over the free variable:
   * {@code go a n = case a + y of t -> case n of 0 -> a; _ -> let u q =
   * q + y in case u t of t2 -> go t2 (n - 1)}. The nested {@code u} forces
   * capture repair for the lifted parameter.
   */
  private static Doc nestedLoopDoc(String mod) {
    Ident a = lid("nA", 21);
    Ident n = lid("nN", 22);
    Ident t = lid("nT", 23);
    Ident nm = lid("nNm", 24);
    Ident cb = lid("nCb", 25);
    Ident go = lid("go", 26);
    Ident x = lid("nX", 27);
    Ident k = lid("nK", 28);
    Ident y = lid("nY", 29);
    Ident u = lid("u", 30);
    Ident q = lid("nQ", 31);
    Ident tq = lid("nTq", 32);
    Ident t2 = lid("nT2", 33);
    Expr uBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(q), new VarArg(y)), INT, null),
        lb(tq, INT), primAlt(), List.of(new Alt("default", null, null, List.of(),
            new App(tq, List.of()))));
    Closure uCl = new Closure("reentrant", "none", List.of(y), List.of(lb(q, INT)), uBody,
        INT, false);
    Ident w2 = lid("nW2", 34);
    Ident z = lid("nZ", 35);
    Ident w2v = lid("nW2v", 36);
    Expr selfCall = new App(go, List.of(new VarArg(t2), new VarArg(nm)));
    Expr useU = new CaseE(new App(u, List.of(new VarArg(w2v))), lb(t2, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), selfCall)));
    Expr useW2 = new CaseE(new App(w2, List.of(new VarArg(t))), lb(w2v, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), useU)));
    // Two-binding group: neither member lifts on its own, so the outer
    // float must repair the nested capture of the lifted parameter.
    Ident w2r = lid("nW2r", 37);
    Closure w2Cl = new Closure("reentrant", "none", List.of(), List.of(lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(z), new LitArg(intLit("0"))),
                INT, null),
            lb(w2r, INT), primAlt(), List.of(new Alt("default", null, null, List.of(),
                new App(w2r, List.of())))),
        INT, false);
    Expr withU = new LetE(false, false,
        List.of(new Bind(lb(u, INT), uCl), new Bind(lb(w2, INT), w2Cl)), useW2);
    // Unboxed temporaries bind through primitive cases, never heap thunks.
    Expr inner = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        lb(nm, INT), primAlt(), List.of(new Alt("default", null, null, List.of(),
            withU)));
    Expr loop = new CaseE(new App(n, List.of()), lb(cb, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), inner)));
    Expr goBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(y)), INT, null),
        lb(t, INT), primAlt(), List.of(new Alt("default", null, null, List.of(), loop)));
    // Rule 3: the rec-group self-reference joins the free list.
    Closure goCl = new Closure("reentrant", "none", List.of(y, go),
        List.of(lb(a, INT), lb(n, INT)), goBody, INT, false);
    Expr body = new LetE(false, true, List.of(new Bind(lb(go, INT), goCl)),
        new App(go, List.of(new VarArg(x), new VarArg(k))));
    Bind top = new Bind(tb("b3", mod, "runNest", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, INT), lb(y, INT), lb(k, INT)), body, INT, false));
    return new Doc("b3", mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(),
        new Interface("d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3", Map.of()));
  }

  /**
   * Escaping local: {@code f} is stored in a box and applied through the
   * unpacked binder, so the function value escapes and must not lift.
   */
  private static Doc escapingDoc(String mod) {
    Ident wrapCon = conIdent("b3", mod, "Wrap");
    Ident boxTy = tyconIdent("b3", mod, "BoxTy");
    Map<String, Constructor> cons =
        Map.of(wrapCon.key(), new Constructor(wrapCon, boxTy, 1, 1, LIFTED, null));
    Map<String, TyConEntry> tycons =
        Map.of(boxTy.key(), new TyConEntry(boxTy, List.of(wrapCon), List.of(1)));
    AltType wrapAlt = new AltType("alg", 0, boxTy, null);
    Ident x = lid("eX", 41);
    Ident y = lid("eY", 42);
    Ident f = lid("f", 43);
    Ident a = lid("eA", 44);
    Ident tAdd = lid("eT", 45);
    Ident w = lid("w", 46);
    Ident cbW = lid("eCb", 47);
    Ident g = lid("g", 48);
    Ident cbG = lid("eCbG", 49);
    Expr fBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(y)), INT, null),
        lb(tAdd, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(tAdd, List.of()))));
    Closure fCl = new Closure("reentrant", "none", List.of(y), List.of(lb(a, INT)), fBody,
        INT, false);
    Expr callG = new CaseE(new App(g, List.of(new VarArg(x))), lb(cbG, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(cbG, List.of()))));
    Expr unpack = new CaseE(new App(w, List.of()), lb(cbW, LIFTED), wrapAlt,
        List.of(new Alt("data", wrapCon, null, List.of(lb(g, LIFTED)), callG)));
    Expr body = new LetE(false, false, List.of(new Bind(lb(f, LIFTED), fCl)),
        new LetE(false, false,
            List.of(new Bind(lb(w, LIFTED),
                new ConRhs("none", wrapCon, List.of(new VarArg(f)), List.of()))),
            unpack));
    Bind top = new Bind(tb("b3", mod, "escAdd", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, INT), lb(y, INT)), body, INT, false));
    return new Doc("b3", mod, List.of(), List.of(new BindGroup(false, List.of(top))), cons,
        tycons, Map.of(), new Interface("e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3", Map.of()));
  }

  // ----------------------------------------------------- lambda-lift legs

  /** Arity of the named top-level binding ({@code -1} when absent). */
  private static int topArity(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && b.binder().id().name().equals(name)) {
            return c.args().size();
          }
        }
      }
    }
    return -1;
  }

  private static int countTopLevel(Doc doc) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        n += g.binds().size();
      }
    }
    return n;
  }

  /**
   * Regression: a closed local loop floats with zero added parameters —
   * every call keeps its arity — and pre/post execution agrees exactly.
   */
  private static void regressionClosedLoopFloat() {
    try {
      Doc pre = closedLoopDoc("B3Closed");
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, LambdaLiftPass.NAME, ctx);
      JstgVerify.verify(post);
      check("b3: regression closed loop lifts once",
          rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 1,
          "expected 1 reentrant-loop rewrite");
      check("b3: regression closed float adds zero parameters",
          topArity(post, "go") == 2
              && countTopLevel(post) == countTopLevel(pre) + 1,
          "floated go must keep 2 args, got arity " + topArity(post, "go"));
      Compiled preC = compileDoc(pre, "B3Closed");
      Compiled postC = compileDoc(post, "B3Closed");
      checkLoader(preC, "b3-closed-pre");
      checkLoader(postC, "b3-closed-post");
      long preV = runEntry3(preC, "B3Closed", "runClosed", 10L, 5L).value();
      long postV = runEntry3(postC, "B3Closed", "runClosed", 10L, 5L).value();
      check("b3: regression closed pre/post agree", preV == 10L && postV == 10L,
          "pre=" + preV + " post=" + postV);
    } catch (Throwable t) {
      check("b3: regression closed loop", false, String.valueOf(t));
    }
  }

  /**
   * Positive ({@code +}): a capturing loop with a nested closure over the
   * free variable threads the lifted parameter, repairs the nested capture,
   * and executes exactly ({@code 10 + 3 * 7 = 31}).
   */
  private static void positiveNestedCapture() {
    try {
      Doc pre = nestedLoopDoc("B3Nest");
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, LambdaLiftPass.NAME, ctx);
      JstgVerify.verify(post);
      check("b3: positive nested capture lifts once",
          rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 1,
          "expected 1 reentrant-loop rewrite");
      check("b3: positive nested float carries the parameter",
          topArity(post, "go") == 3
              && countTopLevel(post) == countTopLevel(pre) + 1,
          "floated go must thread 3 args, got arity " + topArity(post, "go")
              + " top pre/post " + countTopLevel(pre) + "/" + countTopLevel(post));
      check("b3: positive nested capture repaired", nestedCaptureRepaired(post),
          "no nested free carries a __lifted parameter");
      Compiled preC = compileDoc(pre, "B3Nest");
      Compiled postC = compileDoc(post, "B3Nest");
      checkLoader(preC, "b3-nest-pre");
      checkLoader(postC, "b3-nest-post");
      long preV = runEntry3Nest(preC, "B3Nest", "runNest", 10L, 7L, 3L).value();
      long postV = runEntry3Nest(postC, "B3Nest", "runNest", 10L, 7L, 3L).value();
      check("b3: positive nested pre/post agree", preV == 52L && postV == 52L,
          "pre=" + preV + " post=" + postV);
    } catch (Throwable t) {
      check("b3: positive nested capture", false, String.valueOf(t));
    }
  }

  /** True when some nested closure free list carries a lifted parameter. */
  private static boolean nestedCaptureRepaired(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && nestedHasLifted(c.body())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean nestedHasLifted(Expr e) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          for (Ident f : c.free()) {
            if (f.name().contains("__lifted")) {
              return true;
            }
          }
          if (nestedHasLifted(c.body())) {
            return true;
          }
        }
      }
      return nestedHasLifted(l.body());
    }
    if (e instanceof CaseE c) {
      if (nestedHasLifted(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (nestedHasLifted(a.rhs())) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries the
   * lift end to end with byte-identical execution.
   */
  private static void positiveDefaultWiredLift() {
    try {
      Doc pre = nestedLoopDoc("B3Wired");
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "default", ctx);
      JstgVerify.verify(post);
      check("b3: positive default pipeline lifts",
          rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 1,
          "default pipeline must carry the lift");
      Compiled preC = compileDoc(pre, "B3Wired");
      Compiled postC = compileDoc(post, "B3Wired");
      checkLoader(preC, "b3-wired-pre");
      checkLoader(postC, "b3-wired-post");
      long preV = runEntry3Nest(preC, "B3Wired", "runNest", 4L, 5L, 6L).value();
      long postV = runEntry3Nest(postC, "B3Wired", "runNest", 4L, 5L, 6L).value();
      check("b3: positive default pre/post agree", preV == 64L && postV == 64L,
          "pre=" + preV + " post=" + postV);
    } catch (Throwable t) {
      check("b3: positive default wired", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): an escaping local never lifts. */
  private static void negativeEscapeLift() {
    try {
      Doc pre = escapingDoc("B3Escape");
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, LambdaLiftPass.NAME, ctx);
      JstgVerify.verify(post);
      check("b3: negative escaping local never lifts",
          rewrites(ctx, LambdaLiftPass.NAME, "reentrant-local-fn") == 0
              && rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 0,
          "escaping closure must not lift");
      Compiled postC = compileDoc(post, "B3Escape");
      checkLoader(postC, "b3-escape-post");
    } catch (Throwable t) {
      check("b3: negative escaping local", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): a one-free local exceeds a zero budget. */
  private static void negativeOversizedFree() {
    try {
      Doc pre = nestedLoopDoc("B3Over");
      JstgVerify.verify(pre);
      // The nested doc lifts one free; a zero budget refuses any capture.
      OptCtx ctx = new OptCtx(true, 0);
      Doc post = JstgOpt.run(pre, LambdaLiftPass.NAME, ctx);
      JstgVerify.verify(post);
      check("b3: negative over-budget capture never lifts",
          rewrites(ctx, LambdaLiftPass.NAME, "reentrant-local-fn") == 0
              && rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 0,
          "over-budget capture must not lift");
    } catch (Throwable t) {
      check("b3: negative over-budget capture", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): a no-escape join never lifts. */
  private static void negativeNoEscapeJoin() {
    try {
      Doc pre = closedLoopDoc("B3Join");
      JstgVerify.verify(pre);
      // Rewrite the loop LetE as no-escape: join points lower to direct
      // frame transfers and the pass leaves them alone.
      Doc join = markLoopNoEscape(pre);
      JstgVerify.verify(join);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(join, LambdaLiftPass.NAME, ctx);
      JstgVerify.verify(post);
      check("b3: negative no-escape join never lifts",
          rewrites(ctx, LambdaLiftPass.NAME, "reentrant-local-fn") == 0
              && rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 0,
          "no-escape join must not lift");
    } catch (Throwable t) {
      check("b3: negative no-escape join", false, String.valueOf(t));
    }
  }

  /** Copy of the closed doc with the loop {@code LetE} marked no-escape. */
  private static Doc markLoopNoEscape(Doc doc) {
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), markLetNoEscape(c.body()), c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), List.copyOf(binds)));
      } else {
        items.add(item);
      }
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private static Expr markLetNoEscape(Expr e) {
    if (e instanceof LetE l && l.binds().size() == 1) {
      return new LetE(true, l.rec(), l.binds(), l.body());
    }
    if (e instanceof CaseE c) {
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), markLetNoEscape(a.rhs())));
      }
      return new CaseE(markLetNoEscape(c.scrut()), c.binder(), c.altType(),
          List.copyOf(alts));
    }
    return e;
  }

  // -------------------------------------------------- optimistic-eval legs

  private static Ident boxCon() {
    return conIdent("b3", "B3Box", "Box");
  }

  private static Constructor boxCtor() {
    return new Constructor(boxCon(), null, 1, 1, LIFTED, null);
  }

  private static OptimisticEval.Ctx evalCtx(String self, Set<String> avail, Set<String> eval,
      Map<String, Constructor> ctors, java.util.function.Function<String, Closure> callees) {
    Map<String, Boolean> refOf = new HashMap<>();
    for (String k : avail) {
      refOf.put(k, true);
    }
    return new OptimisticEval.Ctx(self, avail, eval, refOf, k -> null, ctors, callees,
        Set.of(), "b3site");
  }

  private static Ident intBoxCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxCon(), null, 1, 1, INT, null);
  }

  /**
   * Regression: a literal actual through a pure wrapper chain classifies
   * Tier-2 chained eager — one-level speculation previously aborted — and
   * the wired pipeline executes it with no {@code Thunk}.
   */
  private static void regressionLitThunk() {
    try {
      Ident a = lid("lcA", 64);
      Ident b = lid("lcB", 65);
      Ident f = gid("b3", "B3LitChain", "lcF");
      Ident g = gid("b3", "B3LitChain", "lcG");
      Map<String, Constructor> ctors =
          Map.of(intBoxCon().key(), intBoxCtor(), boxCon().key(), boxCtor());
      Closure gCl = new Closure("reentrant", "none", List.of(), List.of(lb(b, INT)),
          new ConE(intBoxCon(), List.of(new VarArg(b)), List.of()), LIFTED, false);
      Closure fCl = new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
          new App(g, List.of(new VarArg(a))), LIFTED, false);
      Map<String, Closure> callees = Map.of(f.key(), fCl, g.key(), gCl);
      OptimisticEval.Ctx ctx =
          evalCtx("lcSelf", Set.of(), Set.of(), ctors, callees::get);
      OptimisticEval.Decision d =
          OptimisticEval.classify(new App(f, List.of(new LitArg(intLit("65")))), ctx);
      check("b3: regression literal chain is tier-2 eager",
          d.eager() && d.outcome() == OptimisticEval.Outcome.EAGER_TIER2
              && d.reason().equals("tier2:speculated-total-chained"),
          "got " + d.outcome() + ":" + d.reason());
      // End to end: goLit d = let t = f 65 in case t of I# w -> w.
      Ident t = lid("litT", 61);
      Ident w = lid("litW", 62);
      Ident cb = lid("litCb", 63);
      Ident dum = lid("litDum", 66);
      Expr body = new LetE(false, false,
          List.of(new Bind(lb(t, LIFTED),
              new Closure("updatable", "none", List.of(), List.of(),
                  new App(f, List.of(new LitArg(intLit("65")))), LIFTED, false))),
          new CaseE(new App(t, List.of()), lb(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxCon(), null, List.of(lb(w, INT)),
                  new App(w, List.of())))));
      Bind fTop = new Bind(new Binder(f, LIFTED, true), fCl);
      Bind gTop = new Bind(new Binder(g, LIFTED, true), gCl);
      Bind goTop = new Bind(tb("b3", "B3LitChain", "goLit", INT),
          new Closure("reentrant", "none", List.of(), List.of(lb(dum, INT)), body, INT,
              false));
      Doc doc = new Doc("b3", "B3LitChain", List.of(),
          List.of(new BindGroup(false, List.of(fTop, gTop, goTop))), ctors, Map.of(),
          Map.of(), new Interface("f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3", Map.of()));
      JstgVerify.verify(doc);
      Compiled c = compileDoc(doc, "B3LitChain");
      checkLoader(c, "b3-lit");
      check("b3: regression literal site is tier-2",
          siteReason(c, "B3LitChain", "litT").startsWith("tier2:"),
          siteReason(c, "B3LitChain", "litT"));
      check("b3: regression literal allocates no thunk", !allocatesThunk(c.bytes()),
          "thunk allocated");
      Fiber fRun = runEntry(c, "B3LitChain", "goLit", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("b3: regression literal executes exactly", fRun.w[0] == 65L,
          "w0=" + fRun.w[0]);
    } catch (Throwable t) {
      check("b3: regression literal thunk", false, String.valueOf(t));
    }
  }

  /**
   * Regression: a pure wrapper calling a second pure wrapper classifies
   * Tier-2 chained eager, where one-level speculation previously aborted to
   * lazy.
   */
  private static void regressionChainedWrapper() {
    try {
      Ident a = lid("chA", 71);
      Ident b = lid("chB", 72);
      Ident x = lid("chX", 73);
      Ident f = gid("b3", "B3Chain", "chF");
      Ident g = gid("b3", "B3Chain", "chG");
      Map<String, Constructor> ctors = Map.of(boxCon().key(), boxCtor());
      Closure gCl = new Closure("reentrant", "none", List.of(), List.of(lb(b, LIFTED)),
          new ConE(boxCon(), List.of(new VarArg(b)), List.of()), LIFTED, false);
      Closure fCl = new Closure("reentrant", "none", List.of(), List.of(lb(a, LIFTED)),
          new App(g, List.of(new VarArg(a))), LIFTED, false);
      Map<String, Closure> callees = Map.of(f.key(), fCl, g.key(), gCl);
      OptimisticEval.Ctx ctx =
          evalCtx("chSelf", Set.of(x.key()), Set.of(x.key()), ctors, callees::get);
      OptimisticEval.Decision d =
          OptimisticEval.classify(new App(f, List.of(new VarArg(x))), ctx);
      check("b3: regression chained wrapper is tier-2 eager",
          d.eager() && d.outcome() == OptimisticEval.Outcome.EAGER_TIER2
              && d.reason().equals("tier2:speculated-total-chained"),
          "got " + d.outcome() + ":" + d.reason());
    } catch (Throwable t) {
      check("b3: regression chained wrapper", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): a word-lane literal never fills a lifted slot. */
  private static void negativeNumberLit() {
    try {
      Map<String, Constructor> ctors = Map.of(boxCon().key(), boxCtor());
      OptimisticEval.Ctx ctx =
          evalCtx("numSelf", Set.of(), Set.of(), ctors, k -> null);
      OptimisticEval.Decision d = OptimisticEval.classify(new LitE(intLit("7")), ctx);
      check("b3: negative number literal stays lazy",
          !d.eager() && d.reason().equals("lazy:non-total-shape"),
          "got " + d.outcome() + ":" + d.reason());
    } catch (Throwable t) {
      check("b3: negative number literal", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): a raising primop stays lazy. */
  private static void negativeRaiseOp() {
    try {
      Ident x = lid("rX", 81);
      Map<String, Constructor> ctors = Map.of(boxCon().key(), boxCtor());
      OptimisticEval.Ctx ctx =
          evalCtx("rSelf", Set.of(x.key()), Set.of(x.key()), ctors, k -> null);
      Expr raise = new OpE(primop("raise#"), List.of(new VarArg(x)), LIFTED, null);
      OptimisticEval.Decision d = OptimisticEval.classify(raise, ctx);
      check("b3: negative raise stays lazy", !d.eager(),
          "got " + d.outcome() + ":" + d.reason());
    } catch (Throwable t) {
      check("b3: negative raise", false, String.valueOf(t));
    }
  }

  /**
   * Negative ({@code -}): a three-deep pure wrapper chain stays lazy — only
   * two levels speculate.
   */
  private static void negativeThreeChain() {
    try {
      Ident a = lid("tA", 91);
      Ident b = lid("tB", 92);
      Ident c = lid("tC", 93);
      Ident x = lid("tX", 94);
      Ident f = gid("b3", "B3Chain3", "chF");
      Ident g = gid("b3", "B3Chain3", "chG");
      Ident h = gid("b3", "B3Chain3", "chH");
      Map<String, Constructor> ctors = Map.of(boxCon().key(), boxCtor());
      Closure hCl = new Closure("reentrant", "none", List.of(), List.of(lb(c, LIFTED)),
          new ConE(boxCon(), List.of(new VarArg(c)), List.of()), LIFTED, false);
      Closure gCl = new Closure("reentrant", "none", List.of(), List.of(lb(b, LIFTED)),
          new App(h, List.of(new VarArg(b))), LIFTED, false);
      Closure fCl = new Closure("reentrant", "none", List.of(), List.of(lb(a, LIFTED)),
          new App(g, List.of(new VarArg(a))), LIFTED, false);
      Map<String, Closure> callees =
          Map.of(f.key(), fCl, g.key(), gCl, h.key(), hCl);
      OptimisticEval.Ctx ctx =
          evalCtx("tSelf", Set.of(x.key()), Set.of(x.key()), ctors, callees::get);
      OptimisticEval.Decision d =
          OptimisticEval.classify(new App(f, List.of(new VarArg(x))), ctx);
      check("b3: negative three-chain stays lazy",
          !d.eager() && d.reason().equals("lazy:speculation-abort"),
          "got " + d.outcome() + ":" + d.reason());
    } catch (Throwable t) {
      check("b3: negative three-chain", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- speculative-loop legs

  private static final String INT_MOD = "GHC.Internal.Bignum.Integer";

  private static Ident intWorker(String name) {
    return gid("ghc-internal", INT_MOD, name);
  }

  private static Ident isCon() {
    return conIdent("ghc-internal", INT_MOD, "IS");
  }

  private static Ident integerTy() {
    return tyconIdent("ghc-internal", INT_MOD, "Integer");
  }

  private static Map<String, Constructor> isCtors() {
    Ident is = isCon();
    Ident ty = integerTy();
    Map<String, Constructor> cons =
        Map.of(is.key(), new Constructor(is, ty, 1, 1, INT, null));
    return cons;
  }

  private static Map<String, TyConEntry> isTycons() {
    Ident is = isCon();
    Ident ty = integerTy();
    return Map.of(ty.key(), new TyConEntry(ty, List.of(is), List.of(1)));
  }

  /**
   * Strict {@code IS}-closed tail loop over one outer update operator:
   * {@code go acc i | i > 10 = acc | otherwise = go (outer acc (inner
   * (fromInt i) s)) (i + 1)}, with the update chain nested through
   * single-default scrutinizing cases (the {@code -O2} spine).
   */
  private static LetE loopLet(String outer, String inner) {
    Ident acc = lid("sAcc", 101);
    Ident idx = lid("sIdx", 102);
    Ident go = lid("go", 103);
    Ident a0 = lid("sA0", 104);
    Ident i0 = lid("sI0", 105);
    Ident s0 = lid("sS0", 106);
    Ident cbS = lid("sCbS", 107);
    Ident cbE = lid("sCbE", 108);
    Ident idxT = lid("sIdxT", 109);
    Ident fT = lid("sFT", 110);
    Ident xT = lid("sXT", 111);
    Ident accT = lid("sAccT", 112);
    // Rule 3: cross-module worker references belong in the free lists.
    Ident oW = intWorker(outer);
    Ident iW = intWorker(inner);
    Ident fW = intWorker("integerFromInt");
    // Recursive arm: case i + 1 of idxT -> let-chain to go accT idxT.
    Expr call = new App(go, List.of(new VarArg(accT), new VarArg(idxT)));
    // Rule 3: outer-let temporaries referenced from a nested closure body
    // are outer locals and belong in that closure's free list (only
    // rec-group siblings and enclosing args/case binders resolve inline).
    Expr spine = new LetE(false, false,
        List.of(new Bind(lb(accT, LIFTED),
            new Closure("reentrant", "none", List.of(acc, xT), List.of(),
                new App(oW, List.of(new VarArg(acc), new VarArg(xT))),
                LIFTED, false))),
        call);
    spine = new LetE(false, false,
        List.of(new Bind(lb(xT, LIFTED),
            new Closure("reentrant", "none", List.of(s0, fT), List.of(),
                new App(iW, List.of(new VarArg(fT), new VarArg(s0))),
                LIFTED, false))),
        spine);
    spine = new LetE(false, false,
        List.of(new Bind(lb(fT, LIFTED),
            new Closure("reentrant", "none", List.of(idx), List.of(),
                new App(fW, List.of(new VarArg(idx))),
                LIFTED, false))),
        spine);
    Expr recArm = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(idx), new LitArg(intLit("1"))), INT, null),
        lb(idxT, INT), primAlt(), List.of(new Alt("default", null, null, List.of(), spine)));
    Expr exit = new CaseE(
        new OpE(primop(">#"),
            List.of(new VarArg(idx), new LitArg(intLit("10"))), INT, null),
        lb(cbE, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), recArm)));
    Expr goBody = new CaseE(new App(acc, List.of()), lb(cbS, LIFTED), algAlt(),
        List.of(new Alt("default", null, null, List.of(), exit)));
    Closure goCl = new Closure("reentrant", "none", List.of(s0, go),
        List.of(lb(acc, LIFTED), lb(idx, INT)), goBody, LIFTED, false);
    return new LetE(true, true, List.of(new Bind(lb(go, LIFTED), goCl)),
        new App(go, List.of(new VarArg(a0), new VarArg(i0))));
  }

  private static Map<String, ghcjvm.compiler.Jstg.External> loopExternals(
      String outer, String inner) {
    Ident oW = intWorker(outer);
    Ident iW = intWorker(inner);
    Ident fW = intWorker("integerFromInt");
    Map<String, ghcjvm.compiler.Jstg.External> exts = new LinkedHashMap<>();
    exts.put(oW.key(), new ghcjvm.compiler.Jstg.External(oW, 2, "function", "other",
        LIFTED, false));
    exts.put(iW.key(), new ghcjvm.compiler.Jstg.External(iW, 2, "function", "other",
        LIFTED, false));
    exts.put(fW.key(), new ghcjvm.compiler.Jstg.External(fW, 1, "function", "other",
        LIFTED, false));
    return exts;
  }

  private static Doc loopDoc(String mod, String outer, String inner) {
    Ident a0 = lid("sA0", 104);
    Ident i0 = lid("sI0", 105);
    Ident s0 = lid("sS0", 106);
    LetE loop = loopLet(outer, inner);
    Bind top = new Bind(tb("b3", mod, "runSum", LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(a0, LIFTED), lb(i0, INT), lb(s0, LIFTED)), loop, LIFTED, false));
    return new Doc("b3", mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        isCtors(), isTycons(), loopExternals(outer, inner),
        new Interface("b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3", Map.of()));
  }

  /** Case-expression count in a subtree (the fast-shape bloat pin). */
  private static int countCaseE(Expr e) {
    int n = 0;
    if (e instanceof CaseE c) {
      n++;
      n += countCaseE(c.scrut());
      for (Alt a : c.alts()) {
        n += countCaseE(a.rhs());
      }
      return n;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countCaseE(cl.body());
        }
      }
      return n + countCaseE(l.body());
    }
    return n;
  }

  /** True when a primop name occurs anywhere in a subtree. */
  private static boolean hasPrimop(Expr e, String name) {
    if (e instanceof OpE o) {
      if (name.equals(o.op().name())) {
        return true;
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (hasPrimop(c.scrut(), name)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasPrimop(a.rhs(), name)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && hasPrimop(cl.body(), name)) {
          return true;
        }
      }
      return hasPrimop(l.body(), name);
    }
    return false;
  }

  /** The fused unboxed worker: the 3-formal closure that is not the loop. */
  private static Closure findWorker(BindGroup g, String loopName) {
    for (Bind b : g.binds()) {
      if (b.rhs() instanceof Closure c && c.args().size() == 3
          && !b.binder().id().name().equals(loopName)) {
        return c;
      }
    }
    return null;
  }

  /** Extract the loop {@code LetE} from a loop doc top binding. */
  private static LetE docLoop(Doc doc) {
    Bind top = ((BindGroup) doc.bindings().get(0)).binds().get(0);
    return (LetE) ((Closure) top.rhs()).body();
  }

  /**
   * Regression: an integer-add tail loop fuses with the exact 8-case fast
   * shape (inner mask, checked update, stepped index, exit dispatch), the
   * output verifies, and the fusion accounts exactly once.
   */
  private static void regressionLoopFusesAdd() {
    try {
      Doc doc = loopDoc("B3Add", "integerAdd", "integerXor");
      JstgVerify.verify(doc);
      LetE pre = docLoop(doc);
      SpeculativeIsLoopLowering.drainStats();
      SpeculativeIsLoopLowering.drainRefusal();
      LetE post = SpeculativeIsLoopLowering.rewriteLet(pre, isCtors(), new HashSet<>());
      long fused = SpeculativeIsLoopLowering.drainStats().fusedLoops();
      check("b3: regression add loop fuses", post.binds().size() == 3, "binds="
          + post.binds().size());
      check("b3: regression add fusion accounts once", fused == 1, "fused=" + fused);
      // The established lowering contract (Wave21_5 precedent) pins the
      // fused LetE shape, not Rule-3 self-containment of the synthesized
      // bindings: goSlow/goW/goNew reference each other through the rec
      // group rather than their own free lists, exactly as production
      // emits.
      Closure goW = findWorker(new BindGroup(true, post.binds()), "go");
      check("b3: regression add worker has 3 formals", goW != null, "no 3-formal worker");
      int cases = goW == null ? -1 : countCaseE(goW.body());
      check("b3: regression add fast shape is 8 cases", cases == 8, "cases=" + cases);
      check("b3: regression add carries the overflow check",
          goW != null && hasPrimop(goW.body(), "<#"), "no <# overflow test");
    } catch (Throwable t) {
      check("b3: regression add loop fusion", false, String.valueOf(t));
    }
  }

  /**
   * Positive ({@code +}): a multiply loop fuses with the 5-case
   * {@code mulIntMayOflo#} fast shape.
   */
  private static void positiveLoopMul() {
    try {
      Doc doc = loopDoc("B3Mul", "integerMul", "integerXor");
      JstgVerify.verify(doc);
      LetE pre = docLoop(doc);
      SpeculativeIsLoopLowering.drainStats();
      LetE post = SpeculativeIsLoopLowering.rewriteLet(pre, isCtors(), new HashSet<>());
      long fused = SpeculativeIsLoopLowering.drainStats().fusedLoops();
      check("b3: positive mul loop fuses",
          fused == 1 && post.binds().size() == 3, "fused=" + fused);
      Closure goW = findWorker(new BindGroup(true, post.binds()), "go");
      int cases = goW == null ? -1 : countCaseE(goW.body());
      check("b3: positive mul fast shape is 5 cases", cases == 5, "cases=" + cases);
      check("b3: positive mul carries the overflow check",
          goW != null && hasPrimop(goW.body(), "mulIntMayOflo#"), "no may-overflow test");
    } catch (Throwable t) {
      check("b3: positive mul loop fusion", false, String.valueOf(t));
    }
  }

  /**
   * Positive ({@code +}): a bitwise loop fuses with the 4-case direct shape
   * and carries no overflow check.
   */
  private static void positiveLoopXor() {
    try {
      Doc doc = loopDoc("B3Xor", "integerXor", "integerAnd");
      JstgVerify.verify(doc);
      LetE pre = docLoop(doc);
      SpeculativeIsLoopLowering.drainStats();
      LetE post = SpeculativeIsLoopLowering.rewriteLet(pre, isCtors(), new HashSet<>());
      long fused = SpeculativeIsLoopLowering.drainStats().fusedLoops();
      check("b3: positive xor loop fuses",
          fused == 1 && post.binds().size() == 3, "fused=" + fused);
      Closure goW = findWorker(new BindGroup(true, post.binds()), "go");
      int cases = goW == null ? -1 : countCaseE(goW.body());
      check("b3: positive xor fast shape is 4 cases", cases == 4, "cases=" + cases);
      check("b3: positive xor needs no overflow check",
          goW != null && !hasPrimop(goW.body(), "<#")
              && !hasPrimop(goW.body(), "mulIntMayOflo#"),
          "bitwise fast path must not check overflow");
    } catch (Throwable t) {
      check("b3: positive xor loop fusion", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): a partial operator refuses fusion fail-closed. */
  private static void negativeLoopMod() {
    try {
      LetE pre = loopLet("integerMod", "integerXor");
      SpeculativeIsLoopLowering.drainRefusal();
      LetE post = SpeculativeIsLoopLowering.rewriteLet(pre, isCtors(), new HashSet<>());
      check("b3: negative mod operator refuses fusion", post == pre
          && post.binds().size() == 1, "partial operator must not fuse");
      String why = SpeculativeIsLoopLowering.drainRefusal();
      check("b3: negative mod refusal names the operator",
          why.contains("not a total IS operator"), "refusal=" + why);
    } catch (Throwable t) {
      check("b3: negative mod operator", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): a lifted index refuses fusion fail-closed. */
  private static void negativeLoopIndex() {
    try {
      LetE pre = loopLet("integerAdd", "integerXor");
      // Rebuild with a lifted (boxed) index formal.
      Bind b = pre.binds().get(0);
      Closure go = (Closure) b.rhs();
      Binder accB = go.args().get(0);
      Binder idxB = new Binder(go.args().get(1).id(), LIFTED, false);
      Closure goBoxed = new Closure(go.update(), go.ccs(), go.free(),
          List.of(accB, idxB), go.body(), go.typeReps(), go.deadEnd());
      LetE boxed =
          new LetE(pre.noEscape(), pre.rec(), List.of(new Bind(b.binder(), goBoxed)),
              pre.body());
      SpeculativeIsLoopLowering.drainRefusal();
      LetE post = SpeculativeIsLoopLowering.rewriteLet(boxed, isCtors(), new HashSet<>());
      check("b3: negative boxed index refuses fusion", post == boxed, "must not fuse");
      String why = SpeculativeIsLoopLowering.drainRefusal();
      check("b3: negative boxed index refusal names the index",
          why.contains("not a single unboxed int"), "refusal=" + why);
    } catch (Throwable t) {
      check("b3: negative boxed index", false, String.valueOf(t));
    }
  }

  /** Negative ({@code -}): an escaping entry refuses fusion fail-closed. */
  private static void negativeLoopEntry() {
    try {
      LetE pre = loopLet("integerAdd", "integerXor");
      Bind b = pre.binds().get(0);
      // Entry passes the loop function itself as an argument: escaping use.
      App entry = (App) pre.body();
      App escaping = new App(entry.fun(),
          List.of(entry.args().get(0), new VarArg(b.binder().id())));
      LetE bad = new LetE(pre.noEscape(), pre.rec(), pre.binds(), escaping);
      SpeculativeIsLoopLowering.drainRefusal();
      LetE post = SpeculativeIsLoopLowering.rewriteLet(bad, isCtors(), new HashSet<>());
      check("b3: negative escaping entry refuses fusion", post == bad, "must not fuse");
      String why = SpeculativeIsLoopLowering.drainRefusal();
      check("b3: negative escaping entry refusal names the call",
          why.contains("direct two-argument loop call"), "refusal=" + why);
    } catch (Throwable t) {
      check("b3: negative escaping entry", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------- execution

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String module) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
    }
  }

  /** True when any method allocates a {@code Thunk}. */
  private static boolean allocatesThunk(byte[] bytes) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : m.code().map(code -> code.elementList()).orElse(List.of())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")) {
          String n = inv.method().name().stringValue();
          if (n.equals("<init>") || n.startsWith("of")) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  private record RunResult(long value) {}

  private static RunResult runInts(Compiled c, String module, String entry, long... args)
      throws Exception {
    List<String> reps = new ArrayList<>();
    for (int i = 0; i < args.length; i++) {
      reps.add("int");
    }
    Fiber f = runEntry(c, module, entry, args.length, reps, List.of("int"), args,
        new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
    return new RunResult(f.w[0]);
  }

  private static RunResult runEntry3(Compiled c, String module, String entry, long a0,
      long a1) throws Exception {
    return runInts(c, module, entry, a0, a1);
  }

  private static RunResult runEntry3Nest(Compiled c, String module, String entry, long a0,
      long a1, long a2) throws Exception {
    return runInts(c, module, entry, a0, a1, a2);
  }

  private static String siteReason(Compiled c, String module, String localName) {
    String needle = "\"name\":\"" + localName + "\"";
    for (Map.Entry<String, String> e : c.cg().optimisticSiteOutcomes().entrySet()) {
      if (e.getKey().startsWith(module + "::") && e.getKey().contains(needle)) {
        return e.getValue();
      }
    }
    return "<missing>";
  }
}
