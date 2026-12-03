// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for general small-wrapper beta-reduction (Note
// [Small wrapper inline]): a saturated call to a module-local small
// closed reentrant wrapper beta-reduces to the wrapper body with formals
// bound to the actuals. The wrapper binding stays; only call sites are
// retargeted. Everything keys on binding shape, saturation, node budgets,
// and representation-agnostic expression shapes: no workload, benchmark,
// module, or symbol recognition.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.SmallWrapperInlinePass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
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
 * {@code SmallWrapperInlinePass} check: general small-wrapper inline.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a lifted {@code Word64} unbox/primop/rebox wrapper
 *       (the general wrapper boxing-tail shape: one closure entry plus
 *       box traffic per call where the direct primop cascade pays none)
 *       inlines at its saturated site (both small closed functions
 *       register, exactly one site rewrites), the wrapper binding stays,
 *       the output verifies, and every class passes {@link Loader#check}.</li>
 *   <li>Positive ({@code +}): the wired {@code "default"} pipeline
 *       carries the inline end to end with byte-identical execution
 *       (double byte-swap is the identity on every 64-bit edge;
 *       {@code (20 + 22) + 20 = 62} on the unboxed lane), an unboxed
 *       {@code Int#} wrapper inlines too, and a higher-order wrapper
 *       applied to a variable beta-reduces.</li>
 *   <li>Negative ({@code -}): thunks, under/over-saturated sites,
 *       self-recursive wrappers, oversized bodies, non-reentrant or
 *       profiling-marked closures, nested-closure bodies, shadowed
 *       wrapper keys, and {@code "none"} ({@code -O0}) never rewrite
 *       (fail closed).</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, literal, or
 * constant is recognized anywhere in these expectations.
 * See Note [Small wrapper inline] in {@link SmallWrapperInlinePass}.
 */
public final class SmallWrapperInlineCheck {
  private SmallWrapperInlineCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD64S = List.of(Rep.WORD64);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionWordWrapperInlines();
    positiveDefaultWiredEndToEnd();
    positiveUnboxedAndHigherOrder();
    negativeThunkNeverInlines();
    negativeSaturationGates();
    negativeRecursiveOversizedUpdatableCcsNested();
    negativeShadowedKeysKept();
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
    System.out.println("small-wrapper-inline-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- identifiers

  private static int ord = 0;

  private static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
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

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord++);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  private static Expr primBindW(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, WORD64S), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  private static Expr primBind(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(tb(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static final Ident W64 = conIdent("ghc-internal", "GHC.Internal.Word", "W64#");

  private static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    return c;
  }

  private static Doc docOf(String unit, String module, List<Bind> binds) {
    return new Doc(unit, module, List.of(), List.of(new BindGroup(false, binds)), boxCtors(),
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Lifted word wrapper: {@code swapW a = case a of W64# w ->
   * case byteSwap64# w of s -> let b = W64# s in b}. Unbox, primop, rebox:
   * the general wrapper boxing-tail shape over {@code Word#}.
   */
  private static Bind mkSwapWrapper(Ident f) {
    Ident a = lid("wa");
    Ident w = lid("ww");
    Ident s = lid("ws");
    Ident b = lid("wb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = primBindW(new OpE(primop("byteSwap64#"), List.of(new VarArg(w)), WORD64S, null), s,
        body);
    body = new CaseE(new App(a, List.of()), lb(lid("wcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  /**
   * Entry: {@code benchW a = case swapW a of W64# r ->
   * case byteSwap64# r of s -> let b = W64# s in b}. Double byte-swap is
   * the identity; both the entry and the wrapper are small closed
   * functions, so both register, and the single {@code swapW} site
   * inlines.
   */
  private static Bind mkBenchEntry(Ident bench, Ident swapW) {
    Ident a = lid("ba");
    Ident r = lid("br");
    Ident s = lid("bs");
    Ident b = lid("bb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = primBindW(new OpE(primop("byteSwap64#"), List.of(new VarArg(r)), WORD64S, null), s,
        body);
    body = new CaseE(new App(swapW, List.of(new VarArg(a))), lb(lid("bcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(r, WORD64S)), body)));
    return fun(bench, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  // ------------------------------------------------------------- regression

  /** Regression: the word wrapper inlines at its saturated site. */
  private static void regressionWordWrapperInlines() {
    Ident swapW = topId("sw", "SW", "swapW");
    Ident bench = topId("sw", "SW", "benchW");
    Doc pre = docOf("sw", "SW", List.of(mkSwapWrapper(swapW), mkBenchEntry(bench, swapW)));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("matched/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("swi: regression registers both small wrappers", matched == 2L,
        "matched=" + matched);
    check("swi: regression inlines the saturated wrapper site", rewrote == 1L,
        "rewrote=" + rewrote);
    check("swi: regression keeps the wrapper binding", hasTopBind(post, "swapW")
        && hasTopBind(post, "benchW"), "wrapper or entry binding dropped");
    check("swi: regression retargets every wrapper site",
        countFunTargets(post, swapW.key()) == 0
            && countFunTargets(pre, swapW.key()) == 1,
        "wrapper call sites not fully inlined");
    try {
      Compiled preC = compileDoc(pre, "sw", "SW");
      Compiled postC = compileDoc(post, "sw", "SW");
      checkLoader(preC, "swi-pre");
      checkLoader(postC, "swi-post");
      Info preInfo = new Linker(filesOf(preC)).link("SW", "benchW", 1, List.of("lifted"),
          List.of("lifted"));
      Info postInfo = new Linker(filesOf(postC)).link("SW", "benchW", 1, List.of("lifted"),
          List.of("lifted"));
      boolean exact = true;
      for (long w : new long[] {0L, 1L, -1L, 7L, 0x8000000000000000L, Long.MAX_VALUE,
          Long.MIN_VALUE, 0x123456789ABCDEF0L}) {
        long a = unboxW(runRefs(preInfo, boxW64(w)));
        long b = unboxW(runRefs(postInfo, boxW64(w)));
        if (a != w || b != w) {
          exact = false;
        }
      }
      check("swi: regression pre/post execute the identity exactly", exact,
          "double byte-swap must be the identity on every edge");
    } catch (Throwable e) {
      check("swi: regression end-to-end exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries the
   * inline end to end with byte-identical execution.
   */
  private static void positiveDefaultWiredEndToEnd() {
    Ident swapW = topId("sw", "SW", "swapW");
    Ident bench = topId("sw", "SW", "benchW");
    Doc pre = docOf("sw", "SW", List.of(mkSwapWrapper(swapW), mkBenchEntry(bench, swapW)));
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("swi: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("swi: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("swi: default pipeline carries the inline to the backend",
        countFunTargets(post, swapW.key()) == 0, "wrapper site survived default");
    try {
      Compiled preC = compileDoc(pre, "sw", "SW");
      Compiled postC = compileDoc(post, "sw", "SW");
      checkLoader(preC, "swi-def-pre");
      checkLoader(postC, "swi-def-post");
      Info preInfo = new Linker(filesOf(preC)).link("SW", "benchW", 1, List.of("lifted"),
          List.of("lifted"));
      Info postInfo = new Linker(filesOf(postC)).link("SW", "benchW", 1, List.of("lifted"),
          List.of("lifted"));
      boolean exact = true;
      for (long w : new long[] {0L, 1L, -1L, Long.MAX_VALUE, 0x123456789ABCDEF0L}) {
        long a = unboxW(runRefs(preInfo, boxW64(w)));
        long b = unboxW(runRefs(postInfo, boxW64(w)));
        if (a != w || b != w) {
          exact = false;
        }
      }
      check("swi: positive default pre/post agree", exact,
          "default pipeline must preserve the identity");
    } catch (Throwable e) {
      check("swi: positive default end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): an unboxed {@code Int#} wrapper and a
   * higher-order wrapper applied to a variable both beta-reduce, with
   * exact execution. {@code go 20 22 = (20 + 22) + 20 = 62};
   * {@code use 21 = h 21 = 42}.
   */
  private static void positiveUnboxedAndHigherOrder() {
    Ident add3 = topId("sw", "SI", "add3");
    Ident go = topId("sw", "SI", "go");
    Ident appW = topId("sw", "SI", "appW");
    Ident use = topId("sw", "SI", "use");
    Ident h = topId("sw", "SI", "h");
    Ident x = lid("hx");
    Ident y = lid("hy");
    Ident s3 = lid("hs3");
    // add3 x y = case +# x y of s -> +# s x.
    Bind add3B = fun(add3, List.of(lb(x, INT), lb(y, INT)), INT,
        primBind(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null), s3,
            new OpE(primop("+#"), List.of(new VarArg(s3), new VarArg(x)), INT, null)));
    // go a b = add3 a b.
    Ident a = lid("ga");
    Ident b = lid("gb");
    Bind goB = fun(go, List.of(lb(a, INT), lb(b, INT)), INT,
        new App(add3, List.of(new VarArg(a), new VarArg(b))));
    // h z = +# z z.
    Ident z = lid("hz");
    Bind hB = fun(h, List.of(lb(z, INT)), INT,
        new OpE(primop("+#"), List.of(new VarArg(z), new VarArg(z)), INT, null));
    // appW f v = f v (higher-order wrapper); use q = appW h q.
    Ident f = lid("af");
    Ident v = lid("av");
    Bind appB = fun(appW, List.of(lb(f, LIFTED), lb(v, INT)), INT,
        new App(f, List.of(new VarArg(v))));
    Ident q = lid("uq");
    Bind useB = fun(use, List.of(lb(q, INT)), INT,
        new App(appW, List.of(new VarArg(h), new VarArg(q))));
    Doc pre = new Doc("sw", "SI", List.of(),
        List.of(new BindGroup(false, List.of(add3B, goB, hB, appB, useB))), Map.of(), Map.of(),
        Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("swi: positive unboxed wrapper site inlines",
        countFunTargets(post, add3.key()) == 0
            && countFunTargets(pre, add3.key()) == 1,
        "Int# wrapper site must inline");
    check("swi: positive higher-order wrapper site inlines",
        countFunTargets(post, appW.key()) == 0
            && countFunTargets(pre, appW.key()) == 1,
        "applied wrapper site must inline");
    check("swi: positive inlines exactly the saturated sites", rewrote == 2L,
        "rewrote=" + rewrote);
    try {
      Compiled preC = compileDoc(pre, "sw", "SI");
      Compiled postC = compileDoc(post, "sw", "SI");
      checkLoader(preC, "swi-int-pre");
      checkLoader(postC, "swi-int-post");
      Info preGo = new Linker(filesOf(preC)).link("SI", "go", 2, List.of("int", "int"),
          List.of("int"));
      Info postGo = new Linker(filesOf(postC)).link("SI", "go", 2, List.of("int", "int"),
          List.of("int"));
      Info preUse = new Linker(filesOf(preC)).link("SI", "use", 1, List.of("int"),
          List.of("int"));
      Info postUse = new Linker(filesOf(postC)).link("SI", "use", 1, List.of("int"),
          List.of("int"));
      long pv = runInts(preGo, 20L, 22L);
      long qv = runInts(postGo, 20L, 22L);
      long hv = runInts(preUse, 21L);
      long kv = runInts(postUse, 21L);
      check("swi: positive unboxed pre/post agree exactly", pv == 62L && qv == 62L,
          "pre=" + pv + " post=" + qv);
      check("swi: positive higher-order pre/post agree exactly", hv == 42L && kv == 42L,
          "pre=" + hv + " post=" + kv);
    } catch (Throwable e) {
      check("swi: positive unboxed end-to-end exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): a nullary thunk alias never inlines. The thunk
   * is closed ({@code t = 40 + 2}); the entry forces it twice and keeps
   * sharing.
   */
  private static void negativeThunkNeverInlines() {
    Ident t = topId("sw", "SN", "t");
    Ident top = topId("sw", "SN", "top");
    Ident a = lid("na");
    Ident v = lid("nv");
    Lit lit40 = new Lit("number", "int", "40", null, null, null, null, null);
    Lit lit2 = new Lit("number", "int", "2", null, null, null, null, null);
    Closure tCl = new Closure("updatable", "none", List.of(), List.of(),
        new OpE(primop("+#"), List.of(new LitArg(lit40), new LitArg(lit2)), INT, null), INT,
        false);
    Expr body = new CaseE(new App(t, List.of()), lb(v, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Doc pre = new Doc("sw", "SN", List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(t, INT), tCl),
            new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    check("swi: negative thunk alias never rewrites", post == pre
        && ctx.statsFor(SmallWrapperInlinePass.NAME).rewrittenSites() == 0L,
        "nullary thunk must keep sharing");
  }

  /** Negative ({@code -}): saturation gates keep under/over-applied sites. */
  private static void negativeSaturationGates() {
    Ident k2 = topId("sw", "SS", "k2");
    Ident top = topId("sw", "SS", "top");
    Ident x = lid("sax");
    Ident y = lid("say");
    Ident a = lid("saa");
    Ident b = lid("sab");
    Ident v = lid("sav");
    Bind k2B = fun(k2, List.of(lb(x, INT), lb(y, INT)), INT,
        primBind(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null), v,
            new OpE(primop("+#"), List.of(new VarArg(v), new VarArg(v)), INT, null)));
    Expr under = new App(k2, List.of(new VarArg(a)));
    Expr over = new App(k2, List.of(new VarArg(a), new VarArg(b), new VarArg(a)));
    Expr full = new App(k2, List.of(new VarArg(a), new VarArg(b)));
    Expr body = new CaseE(under, lb(lid("scb"), INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(over, lb(lid("scb2"), INT), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(), full))))));
    Doc pre = new Doc("sw", "SS", List.of(),
        List.of(new BindGroup(false, List.of(k2B,
            new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT), lb(b, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    check("swi: negative under/over-saturated sites keep the call",
        countFunTargets(post, k2.key()) == 2 && countFunTargets(pre, k2.key()) == 3,
        "off-arity sites must fail closed while the saturated site inlines");
  }

  /**
   * Negative ({@code -}): self-recursive, oversized, non-reentrant,
   * profiling-marked, and nested-closure bodies never register.
   */
  private static void negativeRecursiveOversizedUpdatableCcsNested() {
    Ident r = topId("sw", "SR", "r");
    Ident big = topId("sw", "SR", "big");
    Ident upd = topId("sw", "SR", "upd");
    Ident prf = topId("sw", "SR", "prf");
    Ident nest = topId("sw", "SR", "nest");
    Ident top = topId("sw", "SR", "top");
    Ident x = lid("rx");
    Ident a = lid("ra");
    Ident v = lid("rv");
    // Self-recursive: body applies its own key.
    Closure rCl = new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
        new App(r, List.of(new VarArg(x))), INT, false);
    // Oversized: a 20-deep primop cascade exceeds the node budget. Each
    // layer binds a dead binder over the previous cascade; the innermost
    // layer computes from the formal, so the document stays closed.
    Expr acc = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null);
    for (int i = 0; i < 20; i++) {
      Ident s = lid("bs" + i);
      acc = primBind(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), s,
          acc);
    }
    Closure bigCl = new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)), acc, INT,
        false);
    // Updatable with formals: sharing would break.
    Closure updCl = new Closure("updatable", "none", List.of(), List.of(lb(x, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    // Profiling cost centre: attribution would move.
    Closure prfCl = new Closure("reentrant", "prof", List.of(), List.of(lb(x, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    // Nested closure body: free-list repair would be required.
    Ident n = lid("nn");
    Closure nestInner = new Closure("reentrant", "none", List.of(x), List.of(),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    Closure nestCl = new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
        new LetE(false, false, List.of(new Bind(lb(n, INT), nestInner)), new App(n, List.of())),
        INT, false);
    // Innermost first: each layer scrutinizes one refused wrapper call.
    Expr tail = new App(nest, List.of(new VarArg(a)));
    tail = new CaseE(new App(prf, List.of(new VarArg(a))), lb(lid("pcb"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    tail = new CaseE(new App(upd, List.of(new VarArg(a))), lb(lid("ucb"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    tail = new CaseE(new App(big, List.of(new VarArg(a))), lb(lid("bcb"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new App(r, List.of(new VarArg(a))), lb(lid("rcb"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Doc pre = new Doc("sw", "SR", List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(r, INT), rCl),
            new Bind(tb(big, INT), bigCl),
            new Bind(tb(upd, INT), updCl),
            new Bind(tb(prf, INT), prfCl),
            new Bind(tb(nest, INT), nestCl),
            new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    check("swi: negative recursion/size/update/ccs/nesting never rewrite", post == pre
        && ctx.statsFor(SmallWrapperInlinePass.NAME).rewrittenSites() == 0L,
        "non-wrapper shapes must fail closed");
  }

  /**
   * Negative ({@code -}): a nested binder reusing the wrapper key shadows
   * it; uses under the shadow keep the local call while outer sites
   * inline.
   */
  private static void negativeShadowedKeysKept() {
    Ident w = topId("sw", "SH", "w");
    Ident top = topId("sw", "SH", "top");
    Ident x = lid("shx");
    Ident a = lid("sha");
    Ident v = lid("shv");
    Bind wB = fun(w, List.of(lb(x, INT)), INT,
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null));
    // The case binder reuses the wrapper key, so the alternative's call
    // refers to the case value, not the wrapper: it must not inline.
    Expr shadowed = new App(w, List.of(new VarArg(a)));
    Expr body = new CaseE(new App(w, List.of(new VarArg(a))),
        new Binder(w, INT, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), shadowed)));
    Doc pre = new Doc("sw", "SH", List.of(),
        List.of(new BindGroup(false, List.of(wB,
            new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    check("swi: negative shadowed site keeps the call",
        countFunTargets(post, w.key()) == 1 && countFunTargets(pre, w.key()) == 2,
        "shadowed site must not inline while the outer site does");
  }

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    Ident swapW = topId("sw", "SW", "swapW");
    Ident bench = topId("sw", "SW", "benchW");
    Doc pre = docOf("sw", "SW", List.of(mkSwapWrapper(swapW), mkBenchEntry(bench, swapW)));
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("swi: none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  /** The pass name resolves through the driver to the wired pass. */
  private static void testForNameWired() {
    check("swi: forname resolves",
        JstgOpt.forName("small-wrapper-inline") instanceof SmallWrapperInlinePass,
        "forName(small-wrapper-inline) must resolve to SmallWrapperInlinePass");
  }

  // ------------------------------------------------------------ inspection

  private static boolean hasTopBind(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static int countFunTargets(Doc doc, String key) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          n += countInBind(b, key);
        }
      }
    }
    return n;
  }

  private static int countInBind(Bind b, String key) {
    if (b.rhs() instanceof Closure cl && cl.body() != null) {
      return countInExpr(cl.body(), key);
    }
    return 0;
  }

  private static int countInExpr(Expr e, String key) {
    if (e instanceof App a) {
      return a.fun().key().equals(key) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = c.scrut() == null ? 0 : countInExpr(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countInExpr(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        n += countInBind(b, key);
      }
      return n + countInExpr(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countInExpr(t.body(), key);
    }
    return 0;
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
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
      return;
    }
    check("loader-" + what, true, "");
  }

  private static Map<String, byte[]> filesOf(Compiled c) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static Object runRefs(Info entry, Object... refs) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  private static long runInts(Info entry, long... words) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long unboxW(Object box) {
    if (box instanceof Con.W1 w) {
      return w.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  private static Object boxW64(long w) {
    return Con.make(Info.constructor("T:W64#", 1, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }
}
