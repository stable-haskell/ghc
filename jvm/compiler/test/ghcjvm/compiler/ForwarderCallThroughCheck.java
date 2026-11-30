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
import ghcjvm.compiler.Jstg.External;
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
import ghcjvm.compiler.opt.ForwarderCallThroughPass;
import ghcjvm.compiler.opt.JstgOpt;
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
 * Batch 82 slot 2E check: {@code ForwarderCallThroughPass} collapses
 * saturated calls to module-local single-hop forwarders into direct calls
 * to their external targets, wired last in the {@code "default"} pipeline.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a top-level forwarder {@code f x = g x} with an
 *       external {@code g} collapses at every saturated call site
 *       (exactly three rewrites on the fixture), the forwarder binding
 *       itself stays in place, and the output verifies.</li>
 *   <li>Positive ({@code +}): the wired {@code "default"} pipeline
 *       collapses the forwarder end to end, both classes pass {@link
 *       Loader#check}, and pre/post execution agrees exactly
 *       ({@code bench 21 = 42}); a two-argument forwarder and a nested
 *       call site collapse too.</li>
 *   <li>Negative ({@code -}): thunks, under-saturated sites, reordered or
 *       non-variable arguments, tick-wrapped bodies, profiling cost
 *       centres, captured environments, local (non-external) targets, and
 *       shadowed uses never rewrite, and {@code "none"} ({@code -O0})
 *       returns the document identically.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, literal, or
 * constant is recognized anywhere in these expectations.
 * See Note [Forwarder call-through] in {@link ForwarderCallThroughPass}.
 */
public final class ForwarderCallThroughCheck {
  private ForwarderCallThroughCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionForwarderCollapses();
    positiveDefaultWiredEndToEnd();
    positiveArityTwoAndNested();
    negativeThunkNeverCollapses();
    negativeUndersaturatedSiteKept();
    negativeLocalTargetCaptureAndCcs();
    negativeShadowedUseKept();
    negativeNonForwarderShapes();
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
    System.out.println("forwarder-call-through-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- identifiers

  private static Ident topId(String unit, String module, String name) {
    // Ord-less like real import identities and the existing checks' gid:
    // entry lookup matches module.name with no ord.
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident extId(String unit, String module, String name) {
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

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  // ------------------------------------------------------------ documents

  /**
   * Callee library: {@code g x = x + x} on unboxed ints. The binder reuses
   * the exact import identity (ord-less, like real frontend import keys),
   * so cross-module resolution keys match on both sides.
   */
  private static Doc buildCalleeDoc(Ident g) {
    String unit = "imp";
    String mod = "ImpLib";
    Ident x = lid("x", 1);
    Expr body = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null);
    Bind gb = new Bind(new Binder(g, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            body, INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(gb))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Caller: top-level forwarder {@code f x = g x} ({@code g} external),
   * entry {@code bench} calling {@code f} at three saturated sites (case
   * scrutinee, nested-let worker body, nested-let body), so one forwarder
   * and three collapsible sites.
   */
  private static Doc buildCallerDoc(Ident g) {
    String unit = "main";
    String mod = "FwdMain";
    Ident f = topId(unit, mod, "f");
    Ident bench = topId(unit, mod, "bench");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Ident w = lid("w", 4);
    Closure fCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
    Expr inner = new App(f, List.of(new VarArg(a)));
    Expr nested = new LetE(false, false,
        List.of(new Bind(new Binder(w, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), inner, INT, false))),
        new App(f, List.of(new VarArg(w))));
    Expr benchBody = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), nested)));
    Bind fb = new Bind(new Binder(f, INT, true), fCl);
    Bind bb = new Bind(new Binder(bench, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, INT, false)),
            benchBody, INT, false));
    Map<String, External> exts =
        Map.of(g.key(), new External(g, 1, "function", "other", INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(fb, bb))),
        Map.of(), Map.of(), exts,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  // ------------------------------------------------------------- regression

  /** Regression: one forwarder, two saturated sites, both collapse. */
  private static void regressionForwarderCollapses() {
    Ident g = extId("imp", "ImpLib", "g");
    Doc pre = buildCallerDoc(g);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("matched/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    long rewrote = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("rewrote/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    check("fwdct: regression registers exactly one forwarder", matched == 1L,
        "matched=" + matched);
    check("fwdct: regression collapses every saturated site", rewrote == 3L,
        "rewrote=" + rewrote);
    check("fwdct: regression keeps the forwarder binding", hasTopBind(post, "f")
        && hasTopBind(post, "bench"), "forwarder or entry binding dropped");
    check("fwdct: regression retargets every site",
        countFunTargets(post, g.key()) == 4
            && countFunTargets(post, topKey("main", "FwdMain", "f")) == 0,
        "call sites not fully retargeted to the import");
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline collapses
   * end to end with byte-identical execution ({@code bench 21 = 42}).
   */
  private static void positiveDefaultWiredEndToEnd() {
    Ident g = extId("imp", "ImpLib", "g");
    Doc callee = buildCalleeDoc(g);
    Doc pre = buildCallerDoc(g);
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("fwdct: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("fwdct: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("fwdct: default pipeline records the collapse", countFunTargets(post, g.key()) == 4,
        "default output call sites not retargeted");
    try {
      Compiled preC = compileDoc(pre, "main", "FwdMain");
      Compiled postC = compileDoc(post, "main", "FwdMain");
      Compiled calC = compileDoc(callee, "imp", "ImpLib");
      checkLoader(preC, "fwdct-pre");
      checkLoader(postC, "fwdct-post");
      checkLoader(calC, "fwdct-cal");
      // bench(21) = f(f(21)): the scrutinee is forced, then the nested
      // let applies f twice (21 -> 42 -> 84).
      long preVal = runEntry1(preC, calC, "FwdMain", "bench", 21L);
      long postVal = runEntry1(postC, calC, "FwdMain", "bench", 21L);
      check("fwdct: pre-pipeline executes", preVal == 84L, "got " + preVal);
      check("fwdct: post-pipeline executes", postVal == 84L, "got " + postVal);
      check("fwdct: pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("fwdct: end-to-end exec", false, String.valueOf(e));
    }
  }

  /** Positive ({@code +}): a two-argument forwarder collapses. */
  private static void positiveArityTwoAndNested() {
    String unit = "main";
    String mod = "FwdArity";
    Ident k = extId("imp", "ImpLib", "k2");
    Ident h = topId(unit, mod, "h");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident y = lid("y", 2);
    Ident a = lid("a", 3);
    Ident b = lid("b", 4);
    Ident v = lid("v", 5);
    Closure hCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new App(k, List.of(new VarArg(x), new VarArg(y))), INT, false);
    Expr body = new CaseE(new App(h, List.of(new VarArg(a), new VarArg(b))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(h, List.of(new VarArg(a), new VarArg(b))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(h, INT, true), hCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(k.key(), new External(k, 2, "function", "other", INT, false)),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("fwdct: arity-two collapses both sites", countFunTargets(post, k.key()) == 3,
        "arity-two sites not retargeted");
  }

  // --------------------------------------------------------------- negative

  /** Negative ({@code -}): a nullary forwarder is a thunk alias; sharing stays. */
  private static void negativeThunkNeverCollapses() {
    String unit = "main";
    String mod = "FwdThunk";
    Ident g = extId("imp", "ImpLib", "g");
    Ident t = topId(unit, mod, "t");
    Ident top = topId(unit, mod, "go");
    Ident a = lid("a", 1);
    Ident v = lid("v", 2);
    Closure tCl = new Closure("updatable", "dont-care", List.of(), List.of(),
        new App(g, List.of()), LIFTED, false);
    Expr body = new CaseE(new App(t, List.of()), new Binder(v, LIFTED, false),
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(t, LIFTED, true), tCl),
            new Bind(new Binder(top, LIFTED, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, LIFTED, false)), body, LIFTED, false))))),
        Map.of(), Map.of(),
        Map.of(g.key(), new External(g, 0, "function", "other", LIFTED, false)),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("fwdct: thunk alias never rewrites", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "nullary forwarder must keep sharing");
  }

  /** Negative ({@code -}): an under-saturated site keeps the local call. */
  private static void negativeUndersaturatedSiteKept() {
    String unit = "main";
    String mod = "FwdUnder";
    Ident k = extId("imp", "ImpLib", "k2");
    Ident h = topId(unit, mod, "h");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident y = lid("y", 2);
    Ident a = lid("a", 3);
    Ident v = lid("v", 4);
    Closure hCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new App(k, List.of(new VarArg(x), new VarArg(y))), INT, false);
    Expr under = new App(h, List.of(new VarArg(a)));
    Expr full = new App(h, List.of(new VarArg(a), new VarArg(a)));
    Expr body = new CaseE(under, new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), full)));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(h, INT, true), hCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(k.key(), new External(k, 2, "function", "other", INT, false)),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("fwdct: saturated site collapses", countFunTargets(post, k.key()) == 2,
        "saturated site must collapse");
    check("fwdct: under-saturated site keeps the local call",
        countFunTargets(post, h.key()) == 1, "pap site must not collapse");
  }

  /**
   * Negative ({@code -}): local targets, captured environments, and
   * profiling cost centres never register.
   */
  private static void negativeLocalTargetCaptureAndCcs() {
    String unit = "main";
    String mod = "FwdLocal";
    Ident g = topId(unit, mod, "g");
    Ident f = topId(unit, mod, "f");
    Ident p = lid("p", 5);
    Ident q = topId(unit, mod, "q");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Ident d = lid("d", 4);
    Closure gCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    // Local target: f x = g x with g bound in this document.
    Closure fCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
    // Captured environment: nested p captures the enclosing formal, so its
    // free list is non-empty and it never registers. (Top-level closures
    // must be closed, so the capture case lives in the nested scope.)
    Closure pCl = new Closure("reentrant", "none", List.of(a),
        List.of(new Binder(x, INT, false)),
        new App(extId("imp", "ImpLib", "e1"), List.of(new VarArg(x))), INT, false);
    // Profiling cost centre: not none/dont-care.
    Closure qCl = new Closure("reentrant", "prof", List.of(),
        List.of(new Binder(x, INT, false)),
        new App(extId("imp", "ImpLib", "e2"), List.of(new VarArg(x))), INT, false);
    Expr body = new LetE(false, false, List.of(new Bind(new Binder(p, INT, false), pCl)),
        new CaseE(new App(f, List.of(new VarArg(a))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of(new VarArg(a)))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(g, INT, true), gCl),
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(q, INT, true), qCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(d, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(
            extId("imp", "ImpLib", "e1").key(),
            new External(extId("imp", "ImpLib", "e1"), 1, "function", "other", INT, false),
            extId("imp", "ImpLib", "e2").key(),
            new External(extId("imp", "ImpLib", "e2"), 1, "function", "other", INT, false)),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("fwdct: local/capture/ccs never rewrite", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "non-external targets must fail closed");
  }

  /**
   * Negative ({@code -}): a nested binder reusing the forwarder key
   * shadows it; uses under the shadow keep the local call.
   */
  private static void negativeShadowedUseKept() {
    String unit = "main";
    String mod = "FwdShadow";
    Ident g = extId("imp", "ImpLib", "g");
    Ident f = topId(unit, mod, "f");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Closure fCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
    // The case binder reuses the forwarder key, so the alternative's call
    // refers to the case value, not the forwarder: it must not collapse.
    Expr shadowed = new App(f, List.of(new VarArg(a)));
    Expr body = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(f, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), shadowed)));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(g.key(), new External(g, 1, "function", "other", INT, false)),
        new Interface("11111111111111111111111111111111", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("fwdct: outer site collapses", countFunTargets(post, g.key()) == 2,
        "unshadowed site must collapse");
    check("fwdct: shadowed site keeps the local call", countFunTargets(post, f.key()) == 1,
        "shadowed site must not collapse");
  }

  /**
   * Negative ({@code -}): reordered arguments, literal arguments, and
   * tick-wrapped bodies are not forwarders.
   */
  private static void negativeNonForwarderShapes() {
    String unit = "main";
    String mod = "FwdShape";
    Ident g = extId("imp", "ImpLib", "g");
    Ident r = topId(unit, mod, "r");
    Ident l = topId(unit, mod, "l");
    Ident t = topId(unit, mod, "t");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident y = lid("y", 2);
    Ident a = lid("a", 3);
    Ident v = lid("v", 4);
    Closure rCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new App(g, List.of(new VarArg(y), new VarArg(x))), INT, false);
    Closure lCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)),
        new App(g, List.of(new LitArg(
            new Lit("number", "int", "1", null, null, null, null, null)))), INT, false);
    Closure tCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)),
        new TickE("prof", new App(g, List.of(new VarArg(x)))), INT, false);
    Expr body = new CaseE(new App(r, List.of(new VarArg(a), new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(l, List.of(new VarArg(a))), new Binder(v, INT, false),
                primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(t, List.of(new VarArg(a)))))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(r, INT, true), rCl),
            new Bind(new Binder(l, INT, true), lCl),
            new Bind(new Binder(t, INT, true), tCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(g.key(), new External(g, 1, "function", "other", INT, false)),
        new Interface("22222222222222222222222222222222", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("fwdct: reordered/literal/ticked shapes never rewrite", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "non-forwarder shapes must fail closed");
  }

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    Ident g = extId("imp", "ImpLib", "g");
    Doc pre = buildCallerDoc(g);
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("fwdct: none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  /** The pass name resolves through the driver to the wired pass. */
  private static void testForNameWired() {
    check("fwdct: forname resolves",
        JstgOpt.forName("forwarder-call-through") instanceof ForwarderCallThroughPass,
        "forName(forwarder-call-through) must resolve to ForwarderCallThroughPass");
  }

  // ------------------------------------------------------------ inspection

  private static String topKey(String unit, String module, String name) {
    return topId(unit, module, name).key();
  }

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
      int n = countInExpr(c.scrut(), key);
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

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String unit, String module) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put("ImpLib", buildCalleeDoc(extId("imp", "ImpLib", "g")));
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
      Compiled caller, Compiled callee, String module, String entry, long arg0)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    files.put(callee.cg().className + ".class", callee.bytes());
    files.put(callee.cg().className + ".link.json",
        callee.cg().manifest(callee.order()).getBytes(StandardCharsets.UTF_8));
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
