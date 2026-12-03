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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.IntWordConstFoldPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * {@code +} / {@code -} / regression triad for {@link IntWordConstFoldPass}
 * ({@code "int-word-const-fold"}).
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, or literal is
 * recognized anywhere in the pass or in these expectations.
 */
public final class IntWordConstFoldCheck {
  private IntWordConstFoldCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    regressionConstOpAndPrimLitCase();
    regressionWordAndComparisonValues();
    positiveDefaultWiredEndToEnd();
    positiveIdempotentAndCheap();
    negativeDivZeroOverflowShiftKept();
    negativeNoMatchNoDefaultAndExcludedOps();
    negativeNullEmptyMalformed();
    negativeNoneIsIdentity();
    testForNameWired();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("int-word-const-fold-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- identifiers

  private static Ident topId(String unit, String module, String name) {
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
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primIntAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType primWordAlt() {
    return new AltType("prim", 0, null, Rep.WORD);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  // ------------------------------------------------------------- documents

  /**
   * Regression: {@code bench(a) = case +#(6, 7) of r { 13 -> +#(r, a);
   * default -> 0 }}. Both rules must fire exactly once, selecting the
   * literal arm and substituting the binder.
   */
  private static Doc buildChainDoc() {
    String unit = "iwc";
    String mod = "ChainMain";
    Ident bench = topId(unit, mod, "bench");
    Ident a = lid("a", 1);
    Ident r = lid("r", 2);
    Expr scrut = new OpE(primop("+#"),
        List.of(new LitArg(intLit("6")), new LitArg(intLit("7"))), INT, null);
    Expr body = new CaseE(scrut, new Binder(r, INT, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit("13"), List.of(),
                new OpE(primop("+#"),
                    List.of(new VarArg(r), new VarArg(a)), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"),
                    List.of(new LitArg(intLit("0")), new LitArg(intLit("0"))), INT, null))));
    Bind top = new Bind(new Binder(bench, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, INT, false)),
            body, INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Default-arm selection: {@code bench2(a) = case ==#(6, 7) of c { 1 ->
   * a; default -> +#(a, 1) }} folds to {@code +#(a, 1)}.
   */
  private static Doc buildDefaultArmDoc() {
    String unit = "iwc";
    String mod = "DefaultMain";
    Ident bench = topId(unit, mod, "bench2");
    Ident a = lid("a", 11);
    Ident c = lid("c", 12);
    Expr scrut = new OpE(primop("==#"),
        List.of(new LitArg(intLit("6")), new LitArg(intLit("7"))), INT, null);
    Expr body = new CaseE(scrut, new Binder(c, INT, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"),
                    List.of(new VarArg(a), new LitArg(intLit("1"))), INT, null))));
    Bind top = new Bind(new Binder(bench, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, INT, false)),
            body, INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /**
   * Word lane: {@code wbench(a) = case plusWord#(100, 23) of r { 123 ->
   * plusWord#(r, a); default -> 0 }} folds to {@code plusWord#(123, a)}.
   */
  private static Doc buildWordDoc() {
    String unit = "iwc";
    String mod = "WordMain";
    Ident bench = topId(unit, mod, "wbench");
    Ident a = lid("a", 21);
    Ident r = lid("r", 22);
    Expr scrut = new OpE(primop("plusWord#"),
        List.of(new LitArg(wordLit("100")), new LitArg(wordLit("23"))), WORD, null);
    Expr body = new CaseE(scrut, new Binder(r, WORD, false), primWordAlt(),
        List.of(
            new Alt("lit", null, wordLit("123"), List.of(),
                new OpE(primop("plusWord#"),
                    List.of(new VarArg(r), new VarArg(a)), WORD, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("plusWord#"),
                    List.of(new LitArg(wordLit("0")), new LitArg(wordLit("0"))), WORD, null))));
    Bind top = new Bind(new Binder(bench, WORD, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, WORD, false)),
            body, WORD, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  /**
   * Literal body: {@code constTop(x) = +#(2, 3)} folds to the manifest
   * literal body {@code 5}.
   */
  private static Doc buildConstBodyDoc() {
    String unit = "iwc";
    String mod = "ConstMain";
    Ident bench = topId(unit, mod, "constTop");
    Ident x = lid("x", 31);
    Expr body = new OpE(primop("+#"),
        List.of(new LitArg(intLit("2")), new LitArg(intLit("3"))), INT, null);
    Bind top = new Bind(new Binder(bench, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            body, INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
  }

  // ------------------------------------------------------------- regression

  /** Regression: the chained fold fires exactly once per rule. */
  private static void regressionConstOpAndPrimLitCase() {
    Doc pre = buildChainDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new IntWordConstFoldPass()), ctx);
    JstgVerify.verify(post);
    check("iwc: regression folds the literal add",
        ctx.statsFor(IntWordConstFoldPass.NAME).counters()
            .getOrDefault("rewrote/" + IntWordConstFoldPass.CONST_OP_FOLD, 0L) == 2L,
        "expected 2 const-op-fold rewrites, got "
            + ctx.statsFor(IntWordConstFoldPass.NAME).counters());
    check("iwc: regression selects the literal arm",
        ctx.statsFor(IntWordConstFoldPass.NAME).counters()
            .getOrDefault("rewrote/" + IntWordConstFoldPass.PRIM_LIT_CASE, 0L) == 1L,
        "expected 1 prim-lit-case rewrite, got "
            + ctx.statsFor(IntWordConstFoldPass.NAME).counters());
    Expr body = topBody(post);
    check("iwc: regression leaves no case behind", body instanceof OpE,
        "expected a bare OpE body, got " + body);
    if (body instanceof OpE o) {
      boolean ok = o.args().size() == 2
          && o.args().get(0) instanceof LitArg la
          && "13".equals(la.lit().value())
          && o.args().get(1) instanceof VarArg;
      check("iwc: regression substitutes the binder for 13", ok,
          "expected +#(13, a), got " + body);
    }
  }

  /** Regression: word and comparison lanes fold to exact values. */
  private static void regressionWordAndComparisonValues() {
    check("iwc: word add folds", foldToValue("plusWord#", WORD,
        List.of(wordLit("100"), wordLit("23")), "word", "123"), "plusWord#(100, 23)");
    check("iwc: word mul wraps", foldToValue("timesWord#", WORD,
        List.of(wordLit("18446744073709551615"), wordLit("2")), "word",
        "18446744073709551614"), "timesWord#(max, 2)");
    check("iwc: unsigned quot folds", foldToValue("quotWord#", WORD,
        List.of(wordLit("7"), wordLit("2")), "word", "3"), "quotWord#(7, 2)");
    check("iwc: unsigned rem folds", foldToValue("remWord#", WORD,
        List.of(wordLit("7"), wordLit("2")), "word", "1"), "remWord#(7, 2)");
    check("iwc: word eq folds to 1", foldToValue("eqWord#", WORD,
        List.of(wordLit("7"), wordLit("7")), "int", "1"), "eqWord#(7, 7)");
    check("iwc: unsigned lt folds to 1", foldToValue("ltWord#", WORD,
        List.of(wordLit("7"), wordLit("18446744073709551615")), "int", "1"),
        "ltWord#(7, max)");
    check("iwc: shift-left folds", foldToValue("uncheckedShiftL#", WORD,
        List.of(wordLit("1"), intLit("3")), "word", "8"),
        "uncheckedShiftL#(1, 3)");
    check("iwc: int mul folds", foldToValue("*#", INT,
        List.of(intLit("-6"), intLit("7")), "int", "-42"), "*#(-6, 7)");
    check("iwc: int quot truncates", foldToValue("quotInt#", INT,
        List.of(intLit("-7"), intLit("2")), "int", "-3"), "quotInt#(-7, 2)");
    check("iwc: int rem signs dividend", foldToValue("remInt#", INT,
        List.of(intLit("-7"), intLit("2")), "int", "-1"), "remInt#(-7, 2)");
    check("iwc: int lt folds", foldToValue("<#", INT,
        List.of(intLit("-1"), intLit("0")), "int", "1"), "<#(-1, 0)");
    check("iwc: arith shift folds", foldToValue("uncheckedIShiftRA#", INT,
        List.of(intLit("-8"), intLit("2")), "int", "-2"), "uncheckedIShiftRA#(-8, 2)");
    check("iwc: negate folds", foldToValue("negateInt#", INT,
        List.of(intLit("5")), "int", "-5"), "negateInt#(5)");
    Doc pre = buildWordDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new IntWordConstFoldPass()), ctx);
    JstgVerify.verify(post);
    Expr body = topBody(post);
    boolean ok = body instanceof OpE o && o.args().size() == 2
        && o.args().get(0) instanceof LitArg la && "123".equals(la.lit().value())
        && "word".equals(la.lit().type()) && o.args().get(1) instanceof VarArg;
    check("iwc: regression folds the word chain", ok, "expected plusWord#(123, a)");
  }

  /**
   * Fold one manifest op in isolation and compare the literal value and
   * type. Returns true on an exact match.
   */
  private static boolean foldToValue(String op, List<Rep> reps, List<Lit> lits,
      String wantType, String wantValue) {
    List<Arg> args = new ArrayList<>();
    for (Lit l : lits) {
      args.add(new LitArg(l));
    }
    Ident f = lid("probe-" + op + "-" + lits.size(), 900);
    Expr body = new OpE(primop(op), List.copyOf(args), reps, null);
    Bind top = new Bind(new Binder(topId("iwc", "Probe", "p"), reps, true),
        new Closure("reentrant", "none", List.of(), List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(f, reps, false),
                    new Closure("reentrant", "none", List.of(), List.of(), body,
                        reps, false))),
                new App(f, List.of())),
            reps, false));
    Doc pre = new Doc("iwc", "Probe", List.of(),
        List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    try {
      JstgVerify.verify(pre);
    } catch (RuntimeException e) {
      System.out.println("probe verify failed for " + op + ": " + e);
      return false;
    }
    Doc post = JstgOpt.runPasses(pre,
        List.of((JstgPass) new IntWordConstFoldPass()), new OptCtx(false, 4));
    Expr out = topBody(post);
    if (!(out instanceof LetE l) || l.binds().size() != 1
        || !(l.binds().get(0).rhs() instanceof Closure c)
        || !(c.body() instanceof LitE lit)) {
      System.out.println("probe " + op + " did not fold to LitE: " + out);
      return false;
    }
    return wantType.equals(lit.lit().type()) && wantValue.equals(lit.lit().value());
  }

  // ------------------------------------------------------------- positive

  /**
   * Positive: the default pipeline carries the pass, pre/post compile and
   * agree, and a literal body survives admission and codegen.
   */
  private static void positiveDefaultWiredEndToEnd() {
    try {
      Doc pre = buildChainDoc();
      OptCtx dctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "default", dctx);
      check("iwc: default pipeline runs", true, "");
      long rewrote = dctx.statsFor(IntWordConstFoldPass.NAME).counters()
          .getOrDefault("rewrote/" + IntWordConstFoldPass.CONST_OP_FOLD, 0L);
      check("iwc: default pipeline records the fold", rewrote >= 1L,
          "const-op-fold rewrites=" + rewrote);
      Compiled preC = compileDoc(pre, "iwc", "ChainMain");
      Compiled postC = compileDoc(post, "iwc", "ChainMain");
      checkLoader(preC, "iwc-pre");
      checkLoader(postC, "iwc-post");
      long preVal = runEntry1(preC, "ChainMain", "bench", 10L);
      long postVal = runEntry1(postC, "ChainMain", "bench", 10L);
      check("iwc: pre-pipeline executes", preVal == 23L, "got " + preVal);
      check("iwc: post-pipeline executes", postVal == 23L, "got " + postVal);
      check("iwc: pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
      Doc def2 = buildDefaultArmDoc();
      Doc def2Post = JstgOpt.run(def2, "default", new OptCtx(true, 4));
      Compiled d2Pre = compileDoc(def2, "iwc", "DefaultMain");
      Compiled d2Post = compileDoc(def2Post, "iwc", "DefaultMain");
      checkLoader(d2Pre, "iwc-default-pre");
      checkLoader(d2Post, "iwc-default-post");
      long d2PreVal = runEntry1(d2Pre, "DefaultMain", "bench2", 41L);
      long d2PostVal = runEntry1(d2Post, "DefaultMain", "bench2", 41L);
      check("iwc: default-arm pre executes", d2PreVal == 42L, "got " + d2PreVal);
      check("iwc: default-arm post executes", d2PostVal == 42L, "got " + d2PostVal);
      check("iwc: default-arm pre/post agree", d2PreVal == d2PostVal,
          "pre=" + d2PreVal + " post=" + d2PostVal);
      Doc litPre = buildConstBodyDoc();
      Doc litPost = JstgOpt.runPasses(litPre,
          List.of((JstgPass) new IntWordConstFoldPass()), new OptCtx(true, 4));
      Expr litBody = topBody(litPost);
      check("iwc: literal body folds",
          litBody instanceof LitE le && "5".equals(le.lit().value()), "got " + litBody);
      Compiled litPreC = compileDoc(litPre, "iwc", "ConstMain");
      Compiled litPostC = compileDoc(litPost, "iwc", "ConstMain");
      checkLoader(litPreC, "iwc-lit-pre");
      checkLoader(litPostC, "iwc-lit-post");
      long litPreVal = runEntry1(litPreC, "ConstMain", "constTop", 999L);
      long litPostVal = runEntry1(litPostC, "ConstMain", "constTop", 999L);
      check("iwc: literal body executes", litPostVal == 5L, "got " + litPostVal);
      check("iwc: literal pre/post agree", litPreVal == litPostVal,
          "pre=" + litPreVal + " post=" + litPostVal);
      Doc wordPre = buildWordDoc();
      Doc wordPost = JstgOpt.runPasses(wordPre,
          List.of((JstgPass) new IntWordConstFoldPass()), new OptCtx(true, 4));
      Compiled wordPreC = compileDoc(wordPre, "iwc", "WordMain");
      Compiled wordPostC = compileDoc(wordPost, "iwc", "WordMain");
      checkLoader(wordPreC, "iwc-word-pre");
      checkLoader(wordPostC, "iwc-word-post");
    } catch (Throwable e) {
      check("iwc: end-to-end exec", false, String.valueOf(e));
    }
  }

  /** Positive: the pass is idempotent and cheap (linear single walk). */
  private static void positiveIdempotentAndCheap() {
    Doc pre = buildChainDoc();
    OptCtx ctx1 = new OptCtx(true, 4);
    Doc once = JstgOpt.runPasses(pre, List.of((JstgPass) new IntWordConstFoldPass()), ctx1);
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc twice = JstgOpt.runPasses(once, List.of((JstgPass) new IntWordConstFoldPass()), ctx2);
    check("iwc: second run is identical", twice == once,
        "second run must return the document identically");
    check("iwc: second run records zero rewrites", ctx2.totalRewrites() == 0,
        "rewrites=" + ctx2.totalRewrites());
    long start = System.nanoTime();
    for (int k = 0; k < 200; k++) {
      JstgOpt.runPasses(pre, List.of((JstgPass) new IntWordConstFoldPass()),
          new OptCtx(false, 4));
    }
    long avgNs = (System.nanoTime() - start) / 200;
    System.out.println("PERF int-word-const-fold avg-ns " + avgNs);
    check("iwc: pass is cheap", avgNs < 10_000_000L,
        "pass must average <10ms per application, got " + avgNs + "ns");
  }

  // ------------------------------------------------------------- negative

  /**
   * Negative: error-adjacent shapes fail closed — zero divisors, the
   * {@code MIN_VALUE} by {@code -1} overflow edge, and out-of-range
   * shifts keep the original site.
   */
  private static void negativeDivZeroOverflowShiftKept() {
    Doc pre = buildOpDoc("NegDiv", List.of(
        opBind("q1", "quotInt#", INT, intLit("7"), intLit("0")),
        opBind("r1", "remInt#", INT, intLit("7"), intLit("0")),
        opBind("q2", "quotWord#", WORD, wordLit("7"), wordLit("0")),
        opBind("r2", "remWord#", WORD, wordLit("7"), wordLit("0")),
        opBind("q3", "quotInt#", INT, intLit("-9223372036854775808"), intLit("-1")),
        opBind("r3", "remInt#", INT, intLit("-9223372036854775808"), intLit("-1")),
        opBind("s1", "uncheckedIShiftL#", INT, intLit("1"), intLit("64")),
        opBind("s2", "uncheckedShiftRL#", WORD, wordLit("1"), intLit("-1"))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new IntWordConstFoldPass()), ctx);
    check("iwc: div-by-zero and overflow sites kept", post == pre,
        "error-adjacent sites must be returned identically");
    check("iwc: no rewrites on error-adjacent sites", ctx.totalRewrites() == 0,
        "rewrites=" + ctx.totalRewrites());
  }

  /**
   * Negative: a literal case with no matching arm and no default, plus
   * excluded primops, keep the original document.
   */
  private static void negativeNoMatchNoDefaultAndExcludedOps() {
    Ident nom = topId("iwc", "NegCase", "nomatch");
    Ident b = lid("b", 41);
    Expr scrut = new LitE(intLit("5"));
    Expr body = new CaseE(scrut, new Binder(b, INT, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("1"))),
            new Alt("lit", null, intLit("2"), List.of(), new LitE(intLit("2")))));
    Bind top = new Bind(new Binder(nom, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(), body, INT, false));
    Doc pre = new Doc("iwc", "NegCase", List.of(),
        List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new IntWordConstFoldPass()), ctx);
    check("iwc: no-match no-default case kept", post == pre,
        "a case with no matching arm and no default must be kept");
    Doc pre2 = buildOpDoc("NegExcl", List.of(
        opBind("m1", "quotRemInt#", INT, intLit("7"), intLit("2")),
        opBind("m2", "narrow8Int#", INT, intLit("300"), null),
        opBind("m3", "timesInt2#", INT, intLit("3"), intLit("4"))));
    JstgVerify.verify(pre2);
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc post2 =
        JstgOpt.runPasses(pre2, List.of((JstgPass) new IntWordConstFoldPass()), ctx2);
    check("iwc: excluded primops kept", post2 == pre2,
        "multi-result/narrowing primops must be returned identically");
    check("iwc: excluded primops record zero rewrites", ctx2.totalRewrites() == 0,
        "rewrites=" + ctx2.totalRewrites());
  }

  /** Negative: null, empty, and malformed inputs fail closed. */
  private static void negativeNullEmptyMalformed() {
    boolean threw = false;
    try {
      new IntWordConstFoldPass().apply(new OptCtx(), null);
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("iwc: negative null doc refused", threw,
        "null doc must throw IllegalArgumentException");
    Doc empty = new Doc("iwc", "Empty", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    Doc same = JstgOpt.runPasses(empty, List.of((JstgPass) new IntWordConstFoldPass()),
        new OptCtx());
    check("iwc: negative empty identity", same == empty,
        "empty doc must return identically");
    Ident bad = lid("bad", 900);
    Bind badBind = new Bind(new Binder(bad, INT, false),
        new Closure("reentrant", "none", List.of(), List.of(), null, INT, false));
    Doc malformed = new Doc("iwc", "Malformed", List.of(),
        List.of(new BindGroup(false, List.of(badBind))), Map.of(), Map.of(), Map.of(),
        new Interface("mmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm", Map.of()));
    boolean crashed = false;
    try {
      Doc untouched = JstgOpt.runPasses(
          malformed, List.of((JstgPass) new IntWordConstFoldPass()), new OptCtx(false, 4));
      check("iwc: negative malformed untouched", untouched == malformed,
          "null-body closure must be returned identically");
    } catch (RuntimeException e) {
      crashed = true;
    }
    check("iwc: negative malformed no crash", !crashed,
        "null-body closure must be left alone without crashing");
    boolean refused = false;
    try {
      JstgOpt.runPasses(
          malformed, List.of((JstgPass) new IntWordConstFoldPass()), new OptCtx(true, 4));
    } catch (ghcjvm.compiler.opt.JstgVerifyException expected) {
      refused = true;
    }
    check("iwc: negative malformed refused", refused,
        "lint must refuse the null-body document deterministically");
  }

  /** Negative: {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    Doc pre = buildChainDoc();
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("iwc: none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  /** The pass name resolves through the driver to the wired pass. */
  private static void testForNameWired() {
    check("iwc: forname resolves",
        JstgOpt.forName("int-word-const-fold") instanceof IntWordConstFoldPass,
        "forName must resolve int-word-const-fold");
  }

  // ------------------------------------------------------------ inspection

  /** One top-level op binding over literal args for negative probes. */
  private static Bind opBind(String name, String op, List<Rep> reps, Lit first, Lit second) {
    Ident f = lid(name, 500 + name.length());
    List<Arg> args = new ArrayList<>();
    args.add(new LitArg(first));
    if (second != null) {
      args.add(new LitArg(second));
    }
    Expr body = new OpE(primop(op), List.copyOf(args), reps, null);
    return new Bind(new Binder(f, reps, false),
        new Closure("reentrant", "none", List.of(), List.of(), body, reps, false));
  }

  private static Doc buildOpDoc(String mod, List<Bind> binds) {
    Ident entry = topId("iwc", mod, "entry");
    List<String> keys = new ArrayList<>();
    for (Bind b : binds) {
      keys.add(b.binder().id().key());
    }
    Expr call = new LitE(intLit("0"));
    for (Bind b : binds) {
      call = new LetE(false, false, List.of(b), call);
    }
    Bind top = new Bind(new Binder(entry, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(), call, INT, false));
    List<Bind> all = new ArrayList<>(binds);
    all.add(top);
    return new Doc("iwc", mod, List.of(), List.of(new BindGroup(false, all)),
        Map.of(), Map.of(), Map.of(),
        new Interface("99999999999999999999999999999999", Map.of()));
  }

  /** The single top binding body of a one-bind document. */
  private static Expr topBody(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().exported() && b.rhs() instanceof Closure c) {
            return c.body();
          }
        }
      }
    }
    throw new IllegalStateException("exported top binding not found");
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String unit, String module) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put(module, doc);
    Admission admission = new Admission(units);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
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

  private static long runEntry1(
      Compiled compiled, String module, String entry, long arg0) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(compiled.cg().className + ".class", compiled.bytes());
    files.put(compiled.cg().className + ".link.json",
        compiled.cg().manifest(compiled.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }
}
