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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.EnumFoldFusionPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * rem-p2-perf-sub2x check: {@link EnumFoldFusionPass} fuses a same-document
 * enumeration-producer loop with its consuming strict-fold loop into a single
 * counting loop, wired in the {@code "default"} pipeline between
 * {@code staged-pap-complete} and {@code closure-env-slim}.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: one enumeration ({@code countUp lo hi = let t = case
 *       lo ==# hi of { 1# -> []; _ -> case lo +# 1 of { j -> countUp j hi } }
 *       in let h = Wrap lo in h : t}) consumed by one strict fold
 *       ({@code lastBox xs acc = case xs of { [] -> case acc of
 *       { Wrap x -> x }; (:) h t -> lastBox t h }}) fuses into exactly one
 *       {@code efl_loop} counting loop (one {@code rewrote/fuse-enum-fold}
 *       rewrite), and the output verifies; plus a 4000-top nested-case
 *       scale guard that stays identical and finishes fast (the shared
 *       top-level scope map, not a per-node copy).</li>
 *   <li>Positive ({@code +}): pre/post classes both pass {@link Loader#check}
 *       and linked execution agrees byte-identically ({@code run 5 8 = 8},
 *       {@code run 5 5 = 5}, {@code run 3 7 = 7}); a two-arm
 *       {@code []}-or-producer template fuses too ({@code run2 1 5 8 = 5},
 *       {@code run2 0 5 8 = 8}); and the wired {@code "default"} pipeline
 *       fuses end to end.</li>
 *   <li>Negative ({@code -}): multi-arm consumers, non-primop producer
 *       tests, exported producers, arm-local combining thread values,
 *       literal thread values, void-representation formals, jumped-to
 *       producers, and shadowed entry keys never rewrite, and {@code "none"}
 *       ({@code -O0}) returns the document identically.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no workload, module, symbol, literal, or constant
 * is recognized anywhere in these expectations.
 * See Note [Enum-fold fusion] in {@link EnumFoldFusionPass}.
 */
public final class EnumFoldFusionCheck {
  private EnumFoldFusionCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionEnumFoldFuses();
    positiveExecAgrees();
    positiveTwoArmTemplate();
    positiveDefaultWiredEndToEnd();
    negativeMultiArmKept();
    negativeNonPrimopTestKept();
    negativeExportedProducerKept();
    negativeArmLocalCombiningKept();
    negativeLiteralThreadingKept();
    negativeVoidFormalKept();
    negativeJumpedToProducerKept();
    negativeShadowedSeedKept();
    negativeNoneIsIdentity();
    regressionManyTopsScale();
    testForNameWired();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("enum-fold-fusion-cases ok");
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
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  // ------------------------------------------------------------ documents

  private static final String UNIT = "main";
  private static final String MOD = "FoldEnum";

  private static Map<String, Constructor> listCtors(Ident nil, Ident cons, Ident wrap) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    ctors.put(cons.key(), new Constructor(cons, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    ctors.put(wrap.key(), new Constructor(wrap, null, 0, 1, List.of(Rep.INT), null));
    return ctors;
  }

  /**
   * Producer {@code countUp}: the enumeration half of the fusion pair.
   * {@code countUp lo hi} is {@code [Wrap lo, ..., Wrap hi]} (empty only
   * when the test takes the base arm before any emission, which the fusion
   * reproduces by folding the final head on the base path).
   */
  private static Bind producerBind(Ident prod, Ident nil, Ident cons, Ident wrap,
      String update) {
    Ident lo = lid("lo", 1);
    Ident hi = lid("hi", 2);
    Ident t = lid("t", 6);
    Ident h = lid("h", 7);
    Ident u = lid("u", 8);
    Ident j = lid("j", 10);
    Expr stepCase = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(lo), new LitArg(intLit("1"))), INT, null),
        new Binder(j, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(prod, List.of(new VarArg(j), new VarArg(hi))))));
    Expr testCase = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(lo), new VarArg(hi)), INT, null),
        new Binder(u, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(),
                new ConE(nil, List.of(), List.of())),
            new Alt("default", null, null, List.of(), stepCase)));
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(t, LIFTED, false),
            new Closure("updatable", "none", List.of(lo, hi), List.of(), testCase, LIFTED,
                false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(h, LIFTED, false),
                new ConRhs("none", wrap, List.of(new VarArg(lo)), List.of()))),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)))));
    return new Bind(new Binder(prod, LIFTED, false),
        new Closure(update, "none", List.of(),
            List.of(new Binder(lo, INT, false), new Binder(hi, INT, false)), body, LIFTED,
            false));
  }

  /**
   * Consumer {@code lastBox}: the strict-fold half of the fusion pair. The
   * cons arm threads the head box; the nil arm unboxes the accumulator, so
   * the entry evaluates to a seed-dependent unboxed integer.
   */
  private static Bind consumerBind(Ident con, Ident nil, Ident cons, Ident wrap) {
    Ident xs = lid("xs", 20);
    Ident acc = lid("acc", 21);
    Ident cb = lid("cb", 22);
    Ident hd = lid("hd", 23);
    Ident tl = lid("tl", 24);
    Ident ub = lid("ub", 25);
    Ident xb = lid("xb", 26);
    Expr nilRhs = new CaseE(new App(acc, List.of()), new Binder(ub, LIFTED, false), algAlt(),
        List.of(new Alt("data", wrap, null, List.of(new Binder(xb, INT, false)),
            new App(xb, List.of()))));
    Expr body = new CaseE(new App(xs, List.of()), new Binder(cb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), nilRhs),
            new Alt("data", cons, null,
                List.of(new Binder(hd, LIFTED, false), new Binder(tl, LIFTED, false)),
                new App(con, List.of(new VarArg(tl), new VarArg(hd))))));
    return new Bind(new Binder(con, INT, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED, false), new Binder(acc, LIFTED, false)), body,
            INT, false));
  }

  /**
   * Entry {@code run lo hi = let w = Wrap lo in let xs = countUp lo hi in
   * lastBox xs w}. The seed box is overwritten by the first head threaded,
   * so {@code run 5 8 = 8} and {@code run 5 5 = 5}.
   */
  private static Bind runBind(Ident run, Ident prod, Ident con, Ident wrap) {
    Ident rlo = lid("lo", 40);
    Ident rhi = lid("hi", 41);
    Ident w = lid("w", 42);
    Ident xs = lid("xs", 43);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(w, LIFTED, false),
            new ConRhs("none", wrap, List.of(new VarArg(rlo)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(xs, LIFTED, false),
                new Closure("updatable", "none", List.of(rlo, rhi), List.of(),
                    new App(prod, List.of(new VarArg(rlo), new VarArg(rhi))), LIFTED,
                    false))),
            new App(con, List.of(new VarArg(xs), new VarArg(w)))));
    return new Bind(new Binder(run, INT, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(rlo, INT, false), new Binder(rhi, INT, false)), body, INT,
            false));
  }

  /**
   * Single-hole fixture: {@code run 5 8 = 8} (last head wins),
   * {@code run 5 5 = 5} (the base path folds the single head).
   */
  private static Doc buildMainDoc(Ident prod, Ident con, Ident run) {
    Ident nil = conIdent(UNIT, MOD, "[]");
    Ident cons = conIdent(UNIT, MOD, ":");
    Ident wrap = conIdent(UNIT, MOD, "Wrap");
    return new Doc(UNIT, MOD, List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "reentrant"),
            consumerBind(con, nil, cons, wrap),
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Two-arm template fixture: {@code run2 sel lo hi = let w = Wrap lo in
   * let xs = case sel of { 1# -> []; _ -> countUp lo hi } in lastBox xs w}.
   * Exercises the multi-arm resolver plus the template-nil fill:
   * {@code run2 1 5 8 = 5}, {@code run2 0 5 8 = 8}.
   */
  private static Doc buildTwoArmDoc(Ident prod, Ident con) {
    Ident nil = conIdent(UNIT, MOD, "[]");
    Ident cons = conIdent(UNIT, MOD, ":");
    Ident wrap = conIdent(UNIT, MOD, "Wrap");
    Ident run2 = topId(UNIT, MOD, "run2");
    Ident sel = lid("sel", 30);
    Ident rlo = lid("lo", 31);
    Ident rhi = lid("hi", 32);
    Ident w = lid("w", 33);
    Ident xs = lid("xs", 34);
    Ident ub = lid("ub", 35);
    Expr template = new CaseE(new App(sel, List.of()), new Binder(ub, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(),
                new ConE(nil, List.of(), List.of())),
            new Alt("default", null, null, List.of(),
                new App(prod, List.of(new VarArg(rlo), new VarArg(rhi))))));
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(w, LIFTED, false),
            new ConRhs("none", wrap, List.of(new VarArg(rlo)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(xs, LIFTED, false),
                new Closure("updatable", "none", List.of(sel, rlo, rhi), List.of(), template,
                    LIFTED, false))),
            new App(con, List.of(new VarArg(xs), new VarArg(w)))));
    Bind run2Bind = new Bind(new Binder(run2, INT, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(sel, INT, false), new Binder(rlo, INT, false),
                new Binder(rhi, INT, false)),
            body, INT, false));
    return new Doc(UNIT, MOD, List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "reentrant"),
            consumerBind(con, nil, cons, wrap),
            run2Bind))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  // ------------------------------------------------------------- regression

  /** Regression: the enumeration-fold pair fuses into exactly one loop. */
  private static void regressionEnumFoldFuses() {
    Ident prod = topId(UNIT, MOD, "countUp");
    Ident con = topId(UNIT, MOD, "lastBox");
    Ident run = topId(UNIT, MOD, "run");
    Doc pre = buildMainDoc(prod, con, run);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    JstgVerify.verify(post);
    long matchedProd = ctx.statsFor(EnumFoldFusionPass.NAME).counters()
        .getOrDefault("matched/enum-producer", 0L);
    long matchedCon = ctx.statsFor(EnumFoldFusionPass.NAME).counters()
        .getOrDefault("matched/fold-consumer", 0L);
    long rewrote = ctx.statsFor(EnumFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/" + EnumFoldFusionPass.FUSE_ENUM_FOLD, 0L);
    check("eff: regression matches the enumeration producer", matchedProd >= 1L,
        "matched=" + matchedProd);
    check("eff: regression matches the fold consumer", matchedCon >= 1L,
        "matched=" + matchedCon);
    check("eff: regression fuses exactly one loop", rewrote == 1L
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 1L,
        "rewrote=" + rewrote);
    check("eff: regression synthesizes the counting loop", hasLoopBind(post),
        "no efl_loop binding in the fused output");
  }

  /**
   * Regression: many top-level bindings with nested cases complete fast.
   * The scope threading shares the document's write-once top-level map by
   * reference, so each {@code CaseE}/{@code LetE} scope copy stays
   * proportional to the local scope instead of the whole document: a
   * 4000-top fusion-free document finishes in well under the budget and
   * returns identical (the old per-node full-map copy hung the batch
   * driver for minutes on the 18k-top boot modules).
   */
  private static void regressionManyTopsScale() {
    int topCount = 4000;
    int depth = 6;
    List<Bind> binds = new ArrayList<>(topCount);
    for (int i = 0; i < topCount; i++) {
      Ident f = topId(UNIT, MOD, "scale" + i);
      Ident x = lid("x", 100000 + i);
      Expr body = nestedPrimCases(x, depth, 200000 + i * 16);
      binds.add(new Bind(new Binder(f, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
              body, INT, false)));
    }
    Doc pre = new Doc(UNIT, MOD, List.of(), List.of(new BindGroup(false, List.copyOf(binds))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    long start = System.nanoTime();
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    long ms = (System.nanoTime() - start) / 1_000_000L;
    JstgVerify.verify(post);
    check("eff: many-tops scale keeps every binding",
        post.bindings().size() == 1
            && post.bindings().get(0) instanceof BindGroup g && g.binds().size() == topCount,
        "bindings=" + post.bindings().size());
    check("eff: many-tops scale is identity (no fusion shapes)", post == pre,
        "fused a fusion-free document");
    check("eff: many-tops scale finishes fast", ms < 120_000L, ms + "ms");
  }

  /** Nest {@code depth} two-arm primop cases over {@code x} (no fusion shapes). */
  private static Expr nestedPrimCases(Ident x, int depth, int ordBase) {
    Expr out = new LitE(intLit("0"));
    for (int d = 0; d < depth; d++) {
      Ident u = lid("u" + d, ordBase + d);
      out = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(x), new LitArg(intLit("0"))), INT, null),
          new Binder(u, INT, false), primAlt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), out),
              new Alt("default", null, null, List.of(), out)));
    }
    return out;
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): pre/post classes both verify and linked execution
   * agrees ({@code run 5 8 = 8}, {@code run 5 5 = 5}, {@code run 3 7 = 7}).
   */
  private static void positiveExecAgrees() {
    Ident prod = topId(UNIT, MOD, "countUp");
    Ident con = topId(UNIT, MOD, "lastBox");
    Ident run = topId(UNIT, MOD, "run");
    Doc pre = buildMainDoc(prod, con, run);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    JstgVerify.verify(post);
    try {
      Compiled preC = compileDoc(pre, UNIT, MOD);
      Compiled postC = compileDoc(post, UNIT, MOD);
      checkLoader(preC, "eff-pre");
      checkLoader(postC, "eff-post");
      long preFull = runEntry2(preC, MOD, "run", 5L, 8L);
      long postFull = runEntry2(postC, MOD, "run", 5L, 8L);
      long preSingle = runEntry2(preC, MOD, "run", 5L, 5L);
      long postSingle = runEntry2(postC, MOD, "run", 5L, 5L);
      long preWide = runEntry2(preC, MOD, "run", 3L, 7L);
      long postWide = runEntry2(postC, MOD, "run", 3L, 7L);
      check("eff: pre-pipeline executes", preFull == 8L && preSingle == 5L && preWide == 7L,
          "got " + preFull + "/" + preSingle + "/" + preWide);
      check("eff: post-pipeline executes",
          postFull == 8L && postSingle == 5L && postWide == 7L,
          "got " + postFull + "/" + postSingle + "/" + postWide);
      check("eff: pre/post agree", preFull == postFull && preSingle == postSingle
          && preWide == postWide,
          "full=" + preFull + "/" + postFull + " single=" + preSingle + "/" + postSingle
              + " wide=" + preWide + "/" + postWide);
    } catch (Throwable e) {
      check("eff: end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): a two-arm {@code []}-or-producer template fuses
   * through the multi-arm resolver plus the template-nil fill.
   */
  private static void positiveTwoArmTemplate() {
    Ident prod = topId(UNIT, MOD, "countUp");
    Ident con = topId(UNIT, MOD, "lastBox");
    Doc pre = buildTwoArmDoc(prod, con);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(EnumFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/" + EnumFoldFusionPass.FUSE_ENUM_FOLD, 0L);
    check("eff: two-arm template fuses", rewrote == 1L, "rewrote=" + rewrote);
    try {
      Compiled preC = compileDoc(pre, UNIT, MOD);
      Compiled postC = compileDoc(post, UNIT, MOD);
      checkLoader(preC, "eff2-pre");
      checkLoader(postC, "eff2-post");
      long preNil = runEntry3(preC, MOD, "run2", 1L, 5L, 8L);
      long postNil = runEntry3(postC, MOD, "run2", 1L, 5L, 8L);
      long preProd = runEntry3(preC, MOD, "run2", 0L, 5L, 8L);
      long postProd = runEntry3(postC, MOD, "run2", 0L, 5L, 8L);
      check("eff: two-arm pre/post agree", preNil == 5L && postNil == 5L
          && preProd == 8L && postProd == 8L,
          "nil=" + preNil + "/" + postNil + " prod=" + preProd + "/" + postProd);
    } catch (Throwable e) {
      check("eff: two-arm end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline fuses the
   * pair end to end with byte-identical execution.
   */
  private static void positiveDefaultWiredEndToEnd() {
    Ident prod = topId(UNIT, MOD, "countUp");
    Ident con = topId(UNIT, MOD, "lastBox");
    Ident run = topId(UNIT, MOD, "run");
    Doc pre = buildMainDoc(prod, con, run);
    OptCtx dctx = new OptCtx(true, 4);
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", dctx);
    } catch (Throwable e) {
      check("eff: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("eff: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("eff: default pipeline fuses the pair",
        dctx.statsFor(EnumFoldFusionPass.NAME).counters()
            .getOrDefault("rewrote/" + EnumFoldFusionPass.FUSE_ENUM_FOLD, 0L) >= 1L,
        "default pipeline must carry the enum-fold fusion");
    try {
      Compiled preC = compileDoc(pre, UNIT, MOD);
      Compiled postC = compileDoc(post, UNIT, MOD);
      checkLoader(preC, "effd-pre");
      checkLoader(postC, "effd-post");
      long preVal = runEntry2(preC, MOD, "run", 5L, 8L);
      long postVal = runEntry2(postC, MOD, "run", 5L, 8L);
      long preSingle = runEntry2(preC, MOD, "run", 5L, 5L);
      long postSingle = runEntry2(postC, MOD, "run", 5L, 5L);
      check("eff: default pre/post agree",
          preVal == 8L && postVal == 8L && preSingle == 5L && postSingle == 5L,
          "pre=" + preVal + "/" + preSingle + " post=" + postVal + "/" + postSingle);
    } catch (Throwable e) {
      check("eff: default end-to-end exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- negative

  /** Unboxing nil arm shared by the fold consumers in these fixtures. */
  private static Expr unboxAcc(Ident acc, Ident wrap) {
    Ident ub = lid("ubx", 60);
    Ident xb = lid("xbx", 61);
    return new CaseE(new App(acc, List.of()), new Binder(ub, LIFTED, false), algAlt(),
        List.of(new Alt("data", wrap, null, List.of(new Binder(xb, INT, false)),
            new App(xb, List.of()))));
  }

  /** Negative ({@code -}): a three-arm consumer keeps the list. */
  private static void negativeMultiArmKept() {
    Ident prod = topId(UNIT, "FoldMulti", "countUp");
    Ident con = topId(UNIT, "FoldMulti", "lastBox");
    Ident run = topId(UNIT, "FoldMulti", "run");
    Ident nil = conIdent(UNIT, "FoldMulti", "[]");
    Ident cons = conIdent(UNIT, "FoldMulti", ":");
    Ident wrap = conIdent(UNIT, "FoldMulti", "Wrap");
    Ident xs = lid("mxs", 20);
    Ident acc = lid("macc", 21);
    Ident cb = lid("mcb", 22);
    Ident hd = lid("mhd", 23);
    Ident tl = lid("mtl", 24);
    Expr body = new CaseE(new App(xs, List.of()), new Binder(cb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), unboxAcc(acc, wrap)),
            new Alt("data", cons, null,
                List.of(new Binder(hd, LIFTED, false), new Binder(tl, LIFTED, false)),
                new App(con, List.of(new VarArg(tl), new VarArg(hd)))),
            new Alt("default", null, null, List.of(), unboxAcc(acc, wrap))));
    Bind conBind = new Bind(new Binder(con, INT, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED, false), new Binder(acc, LIFTED, false)), body,
            INT, false));
    Doc pre = new Doc(UNIT, "FoldMulti", List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "reentrant"), conBind,
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: multi-arm consumer keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "a three-arm case is not a strict fold");
  }

  /** Negative ({@code -}): a non-primop producer test keeps the list. */
  private static void negativeNonPrimopTestKept() {
    Ident prod = topId(UNIT, "FoldTest", "countUp");
    Ident con = topId(UNIT, "FoldTest", "lastBox");
    Ident run = topId(UNIT, "FoldTest", "run");
    Ident nil = conIdent(UNIT, "FoldTest", "[]");
    Ident cons = conIdent(UNIT, "FoldTest", ":");
    Ident wrap = conIdent(UNIT, "FoldTest", "Wrap");
    Ident lo = lid("tlo", 1);
    Ident hi = lid("thi", 2);
    Ident t = lid("tt", 6);
    Ident h = lid("th", 7);
    Ident u = lid("tu", 8);
    Ident j = lid("tj", 10);
    Expr stepCase = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(lo), new LitArg(intLit("1"))), INT, null),
        new Binder(j, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(prod, List.of(new VarArg(j), new VarArg(hi))))));
    Expr testCase = new CaseE(new App(lo, List.of()), new Binder(u, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(),
                new ConE(nil, List.of(), List.of())),
            new Alt("default", null, null, List.of(), stepCase)));
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(t, LIFTED, false),
            new Closure("updatable", "none", List.of(lo, hi), List.of(), testCase, LIFTED,
                false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(h, LIFTED, false),
                new ConRhs("none", wrap, List.of(new VarArg(lo)), List.of()))),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)),
                List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)))));
    Bind prodBind = new Bind(new Binder(prod, LIFTED, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(lo, INT, false), new Binder(hi, INT, false)), body, LIFTED,
            false));
    Doc pre = new Doc(UNIT, "FoldTest", List.of(),
        List.of(new BindGroup(false, List.of(prodBind,
            consumerBind(con, nil, cons, wrap),
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: non-primop test keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "only a primop test orders the fused loop");
  }

  /** Negative ({@code -}): an exported producer keeps the list. */
  private static void negativeExportedProducerKept() {
    Ident prod = topId(UNIT, "FoldExt", "countUp");
    Ident con = topId(UNIT, "FoldExt", "lastBox");
    Ident run = topId(UNIT, "FoldExt", "run");
    Ident nil = conIdent(UNIT, "FoldExt", "[]");
    Ident cons = conIdent(UNIT, "FoldExt", ":");
    Ident wrap = conIdent(UNIT, "FoldExt", "Wrap");
    Bind prodBind = producerBind(prod, nil, cons, wrap, "reentrant");
    Bind exportedProd = new Bind(new Binder(prod, LIFTED, true), prodBind.rhs());
    Doc pre = new Doc(UNIT, "FoldExt", List.of(),
        List.of(new BindGroup(false, List.of(exportedProd,
            consumerBind(con, nil, cons, wrap),
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: exported producer keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "an observable producer must keep its spine");
  }

  /**
   * Negative ({@code -}): a combining value computed in an arm-local let
   * has no binder on the step path, so the site keeps the list.
   */
  private static void negativeArmLocalCombiningKept() {
    Ident prod = topId(UNIT, "FoldComb", "countUp");
    Ident con = topId(UNIT, "FoldComb", "lastBox");
    Ident run = topId(UNIT, "FoldComb", "run");
    Ident nil = conIdent(UNIT, "FoldComb", "[]");
    Ident cons = conIdent(UNIT, "FoldComb", ":");
    Ident wrap = conIdent(UNIT, "FoldComb", "Wrap");
    Ident xs = lid("cxs", 20);
    Ident acc = lid("cacc", 21);
    Ident cb = lid("ccb", 22);
    Ident hd = lid("chd", 23);
    Ident tl = lid("ctl", 24);
    Ident sv = lid("csv", 25);
    Expr consRhs = new LetE(false, false,
        List.of(new Bind(new Binder(sv, LIFTED, false),
            new Closure("updatable", "none", List.of(hd), List.of(),
                new App(hd, List.of()), LIFTED, false))),
        new App(con, List.of(new VarArg(tl), new VarArg(sv))));
    Expr body = new CaseE(new App(xs, List.of()), new Binder(cb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), unboxAcc(acc, wrap)),
            new Alt("data", cons, null,
                List.of(new Binder(hd, LIFTED, false), new Binder(tl, LIFTED, false)),
                consRhs)));
    Bind conBind = new Bind(new Binder(con, INT, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED, false), new Binder(acc, LIFTED, false)), body,
            INT, false));
    Doc pre = new Doc(UNIT, "FoldComb", List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "reentrant"), conBind,
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: arm-local combining keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "a combining let would dangle in the fused loop");
  }

  /**
   * Negative ({@code -}): a literal thread value has no expression form on
   * the base path, so the site keeps the list.
   */
  private static void negativeLiteralThreadingKept() {
    Ident prod = topId(UNIT, "FoldLit", "countUp");
    Ident con = topId(UNIT, "FoldLit", "lastBox");
    Ident run = topId(UNIT, "FoldLit", "run");
    Ident nil = conIdent(UNIT, "FoldLit", "[]");
    Ident cons = conIdent(UNIT, "FoldLit", ":");
    Ident wrap = conIdent(UNIT, "FoldLit", "Wrap");
    Ident xs = lid("lxs", 20);
    Ident acc = lid("lacc", 21);
    Ident cb = lid("lcb", 22);
    Ident hd = lid("lhd", 23);
    Ident tl = lid("ltl", 24);
    Expr body = new CaseE(new App(xs, List.of()), new Binder(cb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), unboxAcc(acc, wrap)),
            new Alt("data", cons, null,
                List.of(new Binder(hd, LIFTED, false), new Binder(tl, LIFTED, false)),
                new App(con, List.of(new VarArg(tl), new LitArg(intLit("0")))))));
    Bind conBind = new Bind(new Binder(con, INT, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED, false), new Binder(acc, LIFTED, false)), body,
            INT, false));
    Doc pre = new Doc(UNIT, "FoldLit", List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "reentrant"), conBind,
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: literal threading keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "a literal has no expression form on the base path");
  }

  /** Negative ({@code -}): a void-representation formal keeps the list. */
  private static void negativeVoidFormalKept() {
    Ident prod = topId(UNIT, "FoldVoid", "countUp");
    Ident con = topId(UNIT, "FoldVoid", "lastBox");
    Ident run = topId(UNIT, "FoldVoid", "run");
    Ident nil = conIdent(UNIT, "FoldVoid", "[]");
    Ident cons = conIdent(UNIT, "FoldVoid", ":");
    Ident wrap = conIdent(UNIT, "FoldVoid", "Wrap");
    Ident xs = lid("vxs", 20);
    Ident acc = lid("vacc", 21);
    Ident cb = lid("vcb", 22);
    Ident hd = lid("vhd", 23);
    Ident tl = lid("vtl", 24);
    Expr body = new CaseE(new App(xs, List.of()), new Binder(cb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", nil, null, List.of(), unboxAcc(acc, wrap)),
            new Alt("data", cons, null,
                List.of(new Binder(hd, LIFTED, false), new Binder(tl, LIFTED, false)),
                new App(con, List.of(new VarArg(tl), new VarArg(hd))))));
    Bind conBind = new Bind(new Binder(con, INT, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED, false),
                new Binder(acc, List.of(Rep.VOID), false)),
            body, INT, false));
    Doc pre = new Doc(UNIT, "FoldVoid", List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "reentrant"), conBind,
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("11111111111111111111111111111111", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: void formal keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "void state has no runtime loop threading");
  }

  /** Negative ({@code -}): a jumped-to producer keeps the list. */
  private static void negativeJumpedToProducerKept() {
    Ident prod = topId(UNIT, "FoldJump", "countUp");
    Ident con = topId(UNIT, "FoldJump", "lastBox");
    Ident run = topId(UNIT, "FoldJump", "run");
    Ident nil = conIdent(UNIT, "FoldJump", "[]");
    Ident cons = conIdent(UNIT, "FoldJump", ":");
    Ident wrap = conIdent(UNIT, "FoldJump", "Wrap");
    Doc pre = new Doc(UNIT, "FoldJump", List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "jumped-to"),
            consumerBind(con, nil, cons, wrap),
            runBind(run, prod, con, wrap)))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("22222222222222222222222222222222", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: jumped-to producer keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "join-point control flow must stay exactly as joined");
  }

  /** Negative ({@code -}): a shadowed entry key keeps the list. */
  private static void negativeShadowedSeedKept() {
    Ident prod = topId(UNIT, "FoldShadow", "countUp");
    Ident con = topId(UNIT, "FoldShadow", "lastBox");
    Ident run = topId(UNIT, "FoldShadow", "run");
    Ident nil = conIdent(UNIT, "FoldShadow", "[]");
    Ident cons = conIdent(UNIT, "FoldShadow", ":");
    Ident wrap = conIdent(UNIT, "FoldShadow", "Wrap");
    Ident rlo = lid("lo", 40);
    Ident rhi = lid("hi", 41);
    Ident w = lid("w", 42);
    Ident xs = lid("xs", 43);
    Ident shadowLo = new Ident(rlo.key(), "binding", null, null, "v", "lo", null, 940);
    Expr inner = new LetE(false, false,
        List.of(new Bind(new Binder(w, LIFTED, false),
            new ConRhs("none", wrap, List.of(new VarArg(rlo)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(xs, LIFTED, false),
                new Closure("updatable", "none", List.of(rlo, rhi), List.of(),
                    new App(prod, List.of(new VarArg(rlo), new VarArg(rhi))), LIFTED,
                    false))),
            new App(con, List.of(new VarArg(xs), new VarArg(w)))));
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(shadowLo, INT, false),
            new Closure("updatable", "none", List.of(), List.of(),
                new LitE(intLit("7")), INT, false))),
        inner);
    Bind runBind = new Bind(new Binder(run, INT, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(rlo, INT, false), new Binder(rhi, INT, false)), body, INT,
            false));
    Doc pre = new Doc(UNIT, "FoldShadow", List.of(),
        List.of(new BindGroup(false, List.of(
            producerBind(prod, nil, cons, wrap, "reentrant"),
            consumerBind(con, nil, cons, wrap), runBind))),
        listCtors(nil, cons, wrap), Map.of(), Map.of(),
        new Interface("33333333333333333333333333333333", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, EnumFoldFusionPass.NAME, ctx);
    check("eff: shadowed seed keeps the list", post == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "a shadowed seed would resolve the template wrongly");
  }

  /** Negative ({@code -}): {@code "none"} ({@code -O0}) is the identical document. */
  private static void negativeNoneIsIdentity() {
    Ident prod = topId(UNIT, MOD, "countUp");
    Ident con = topId(UNIT, MOD, "lastBox");
    Ident run = topId(UNIT, MOD, "run");
    Doc pre = buildMainDoc(prod, con, run);
    OptCtx ctx = new OptCtx(true, 4);
    Doc same = JstgOpt.run(pre, "none", ctx);
    check("eff: none spec is the identical document", same == pre
        && ctx.statsFor(EnumFoldFusionPass.NAME).rewrittenSites() == 0L,
        "O0 must run zero passes");
  }

  private static void testForNameWired() {
    check("eff: forname resolves",
        JstgOpt.forName("enum-fold-fusion") instanceof EnumFoldFusionPass,
        "pass name not wired");
    check("eff: pass name stable",
        EnumFoldFusionPass.NAME.equals("enum-fold-fusion")
            && EnumFoldFusionPass.FUSE_ENUM_FOLD.equals("fuse-enum-fold"),
        "rule names drifted");
  }

  // ------------------------------------------------------- counting helpers

  /** True when some binding (top-level or nested) names the fused loop. */
  private static boolean hasLoopBind(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (bindOrNestedHasLoop(b)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean bindOrNestedHasLoop(Bind b) {
    if (b.binder().id().name().contains("efl_loop")) {
      return true;
    }
    if (b.rhs() instanceof Closure cl && cl.body() != null) {
      return exprHasLoop(cl.body());
    }
    return false;
  }

  private static boolean exprHasLoop(Expr e) {
    if (e instanceof CaseE c) {
      if (exprHasLoop(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (exprHasLoop(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (bindOrNestedHasLoop(b)) {
          return true;
        }
      }
      return exprHasLoop(l.body());
    }
    return false;
  }

  // ---------------------------------------------------------------- compile

  private record Compiled(Codegen cg, byte[] bytes, java.util.List<Admission.Verdict> order) {}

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

  private static long runEntry2(
      Compiled caller, String module, String entry, long a0, long a1)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 2,
        List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.w[1] = a1;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long runEntry3(
      Compiled caller, String module, String entry, long a0, long a1, long a2)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 3,
        List.of("int", "int", "int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.w[1] = a1;
    f.w[2] = a2;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }
}
