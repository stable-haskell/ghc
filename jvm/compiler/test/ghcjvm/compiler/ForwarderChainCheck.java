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
 * {@code ForwarderCallThroughPass} chain check: a local forwarder whose
 * target is itself a forwarder resolving transitively to an external
 * function collapses saturated sites directly to the external terminus in
 * one sweep (see Note [Forwarder call-through] in {@link
 * ForwarderCallThroughPass}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the chain {@code f x = g x}, {@code g x = h x} ({@code
 *       h} external) collapses every saturated {@code f} and {@code g} site
 *       directly to {@code h} (no intermediate hop left behind), both
 *       forwarder bindings stay in place, and the output verifies. The
 *       pre-chain pass leaves the {@code f} sites untouched, so this leg
 *       fails there.</li>
 *   <li>Positive ({@code +}): single-hop behavior is unchanged (the wrapper
 *       call-through shape {@code wrap eta = method eta} still collapses to
 *       the external method), the wired {@code "default"} pipeline carries
 *       the chain collapse end to end with byte-identical execution
 *       ({@code bench 21 = 84}), and an arity-two chain collapses at every
 *       site.</li>
 *   <li>Negative ({@code -}): mutual cycles, self-loops, chains ending at a
 *       local non-forwarder, arity-mismatched links, thunk aliases, and
 *       shadowed uses never rewrite, and {@code "none"} ({@code -O0})
 *       returns the document identically.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, literal, or
 * constant is recognized anywhere in these expectations.
 * See Note [Forwarder call-through] in {@link ForwarderCallThroughPass}.
 */
public final class ForwarderChainCheck {
  private ForwarderChainCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionChainCollapses();
    positiveSingleHopUnchanged();
    positiveDefaultWiredEndToEnd();
    positiveArityTwoChain();
    negativeMutualCycleKept();
    negativeSelfLoopKept();
    negativeLocalTerminusKept();
    negativeArityMismatchLink();
    negativeThunkStillRefused();
    negativeShadowedUseKept();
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
    System.out.println("forwarder-chain-cases ok");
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

  private static String topKey(String unit, String module, String name) {
    return topId(unit, module, name).key();
  }

  // ------------------------------------------------------------ documents

  /**
   * Callee library: {@code h x = x + x} on unboxed ints, keyed by the
   * exact import identity (ord-less, like real frontend import keys).
   */
  private static Doc buildCalleeDoc(Ident h) {
    String unit = "imp";
    String mod = "ImpLib";
    Ident x = lid("x", 1);
    Expr body = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null);
    Bind hb = new Bind(new Binder(h, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            body, INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(hb))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  /**
   * Chain caller: {@code f x = g x} and {@code g x = h x} ({@code h}
   * external); entry {@code bench} calls {@code f} at three saturated
   * sites (case scrutinee, nested-let worker body, nested-let body) and a
   * second entry {@code go2} calls {@code g} once. Five collapsible sites
   * plus the {@code f} definition body.
   */
  private static Doc buildChainCallerDoc(Ident g, Ident h) {
    String unit = "main";
    String mod = "ChainMain";
    Ident f = topId(unit, mod, "f");
    Ident bench = topId(unit, mod, "bench");
    Ident go2 = topId(unit, mod, "go2");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Ident w = lid("w", 4);
    Closure fCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
    Closure gCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(h, List.of(new VarArg(x))), INT, false);
    Expr inner = new App(f, List.of(new VarArg(a)));
    Expr nested = new LetE(false, false,
        List.of(new Bind(new Binder(w, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), inner, INT, false))),
        new App(f, List.of(new VarArg(w))));
    Expr benchBody = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), nested)));
    Bind fb = new Bind(new Binder(f, INT, true), fCl);
    Bind gb = new Bind(new Binder(g, INT, true), gCl);
    Bind bb = new Bind(new Binder(bench, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, INT, false)),
            benchBody, INT, false));
    Bind ob = new Bind(new Binder(go2, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, INT, false)),
            new App(g, List.of(new VarArg(a))), INT, false));
    Map<String, External> exts =
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(fb, gb, bb, ob))),
        Map.of(), Map.of(), exts,
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
  }

  // ------------------------------------------------------------- regression

  /** Regression: the two-hop chain collapses every site to the terminus. */
  private static void regressionChainCollapses() {
    Ident h = extId("imp", "ImpLib", "h");
    Ident g = topId("main", "ChainMain", "g");
    Ident f = topId("main", "ChainMain", "f");
    Doc pre = buildChainCallerDoc(g, h);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("matched/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    long rewrote = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("rewrote/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    check("fwdchain: regression registers every chain link", matched == 3L,
        "matched=" + matched);
    check("fwdchain: regression collapses every chain site", rewrote == 5L,
        "rewrote=" + rewrote);
    check("fwdchain: regression keeps both forwarder bindings",
        hasTopBind(post, "f") && hasTopBind(post, "g")
            && hasTopBind(post, "bench") && hasTopBind(post, "go2"),
        "chain or entry binding dropped");
    String hk = h.key();
    check("fwdchain: regression retargets every site to the terminus",
        countFunTargets(post, hk) == 6
            && countFunTargets(post, topKey("main", "ChainMain", "f")) == 0
            && countFunTargets(post, topKey("main", "ChainMain", "g")) == 0,
        "chain sites not fully retargeted to the import");
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): a single-hop wrapper call-through (the benchmark
   * wrapper shape {@code wrap eta = method eta} with an external method)
   * still collapses exactly as before.
   */
  private static void positiveSingleHopUnchanged() {
    String unit = "main";
    String mod = "ChainSingle";
    Ident m = extId("imp", "ImpLib", "method");
    Ident wrap = topId(unit, mod, "wrap");
    Ident bench = topId(unit, mod, "bench");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Closure wCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(m, List.of(new VarArg(x))), INT, false);
    Expr body = new CaseE(new App(wrap, List.of(new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(wrap, List.of(new VarArg(a))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(wrap, INT, true), wCl),
            new Bind(new Binder(bench, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(m.key(), new External(m, 1, "function", "other", INT, false)),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("rewrote/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    check("fwdchain: single-hop wrapper collapses both sites", rewrote == 2L,
        "rewrote=" + rewrote);
    check("fwdchain: single-hop retargets to the method",
        countFunTargets(post, m.key()) == 3
            && countFunTargets(post, topKey(unit, mod, "wrap")) == 0,
        "single-hop sites not retargeted");
  }

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries the
   * chain collapse end to end with byte-identical execution ({@code bench 21
   * = 84}).
   */
  private static void positiveDefaultWiredEndToEnd() {
    Ident h = extId("imp", "ImpLib", "h");
    Ident g = topId("main", "ChainMain", "g");
    Doc callee = buildCalleeDoc(h);
    Doc pre = buildChainCallerDoc(g, h);
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("fwdchain: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("fwdchain: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("fwdchain: default pipeline records the chain collapse",
        countFunTargets(post, h.key()) == 6
            && countFunTargets(post, topKey("main", "ChainMain", "f")) == 0
            && countFunTargets(post, topKey("main", "ChainMain", "g")) == 0,
        "default output chain sites not retargeted");
    try {
      Compiled preC = compileDoc(pre, "main", "ChainMain");
      Compiled postC = compileDoc(post, "main", "ChainMain");
      Compiled calC = compileDoc(callee, "imp", "ImpLib");
      checkLoader(preC, "fwdchain-pre");
      checkLoader(postC, "fwdchain-post");
      checkLoader(calC, "fwdchain-cal");
      // bench(21) = f(f(21)): the scrutinee is forced, then the nested
      // let applies f twice (21 -> 42 -> 84).
      long preVal = runEntry1(preC, calC, "ChainMain", "bench", 21L);
      long postVal = runEntry1(postC, calC, "ChainMain", "bench", 21L);
      check("fwdchain: pre-pipeline executes", preVal == 84L, "got " + preVal);
      check("fwdchain: post-pipeline executes", postVal == 84L, "got " + postVal);
      check("fwdchain: pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("fwdchain: end-to-end exec", false, String.valueOf(e));
    }
  }

  /** Positive ({@code +}): an arity-two chain collapses at every site. */
  private static void positiveArityTwoChain() {
    String unit = "main";
    String mod = "ChainArity";
    Ident k = extId("imp", "ImpLib", "k2");
    Ident g = topId(unit, mod, "g2");
    Ident f = topId(unit, mod, "f2");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident y = lid("y", 2);
    Ident a = lid("a", 3);
    Ident b = lid("b", 4);
    Ident v = lid("v", 5);
    Closure fCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new App(g, List.of(new VarArg(x), new VarArg(y))), INT, false);
    Closure gCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new App(k, List.of(new VarArg(x), new VarArg(y))), INT, false);
    Expr body = new CaseE(new App(f, List.of(new VarArg(a), new VarArg(b))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(g, List.of(new VarArg(a), new VarArg(b))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(g, INT, true), gCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(k.key(), new External(k, 2, "function", "other", INT, false)),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("fwdchain: arity-two chain collapses every site",
        countFunTargets(post, k.key()) == 4
            && countFunTargets(post, topKey(unit, mod, "f2")) == 0
            && countFunTargets(post, topKey(unit, mod, "g2")) == 0,
        "arity-two chain sites not retargeted");
  }

  // --------------------------------------------------------------- negative

  /** Negative ({@code -}): a mutual forwarder cycle never rewrites. */
  private static void negativeMutualCycleKept() {
    String unit = "main";
    String mod = "ChainCycle";
    Ident f = topId(unit, mod, "f");
    Ident g = topId(unit, mod, "g");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Closure fCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
    Closure gCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)), new App(f, List.of(new VarArg(x))), INT, false);
    Expr body = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(g, List.of(new VarArg(a))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(g, INT, true), gCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("11111111111111111111111111111111", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("fwdchain: mutual cycle never rewrites", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "cyclic forwarders must fail closed");
  }

  /** Negative ({@code -}): a self-loop never registers. */
  private static void negativeSelfLoopKept() {
    String unit = "main";
    String mod = "ChainSelf";
    Ident f = topId(unit, mod, "f");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Closure fCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)), new App(f, List.of(new VarArg(x))), INT, false);
    Expr body = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(f, List.of(new VarArg(a))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("22222222222222222222222222222222", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("fwdchain: self-loop never rewrites", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "self-recursive forwarders must fail closed");
  }

  /**
   * Negative ({@code -}): a chain ending at a local non-forwarder keeps the
   * local call.
   */
  private static void negativeLocalTerminusKept() {
    String unit = "main";
    String mod = "ChainLocal";
    Ident g = topId(unit, mod, "g");
    Ident f = topId(unit, mod, "f");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Closure gCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    Closure fCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
    Expr body = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(f, List.of(new VarArg(a))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(g, INT, true), gCl),
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("33333333333333333333333333333333", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("fwdchain: local terminus never rewrites", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "chains ending at a local non-forwarder must fail closed");
  }

  /**
   * Negative ({@code -}): an arity-mismatched link resolves nowhere, while
   * the well-formed suffix of the chain still collapses.
   */
  private static void negativeArityMismatchLink() {
    String unit = "main";
    String mod = "ChainArityMis";
    Ident h = extId("imp", "ImpLib", "h");
    Ident g = topId(unit, mod, "g");
    Ident f = topId(unit, mod, "f");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident y = lid("y", 2);
    Ident a = lid("a", 3);
    Ident b = lid("b", 4);
    Ident v = lid("v", 5);
    Closure fCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new App(g, List.of(new VarArg(x), new VarArg(y))), INT, false);
    Closure gCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)), new App(h, List.of(new VarArg(x))), INT, false);
    Expr body = new CaseE(new App(f, List.of(new VarArg(a), new VarArg(b))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(g, List.of(new VarArg(a))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(g, INT, true), gCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("44444444444444444444444444444444", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("fwdchain: arity-mismatched link keeps the local call",
        countFunTargets(post, topKey(unit, mod, "f")) == 1
            && countFunTargets(post, h.key()) == 2,
        "mismatched link must fail closed while the suffix collapses");
  }

  /** Negative ({@code -}): a nullary alias is a thunk alias; sharing stays. */
  private static void negativeThunkStillRefused() {
    String unit = "main";
    String mod = "ChainThunk";
    Ident h = extId("imp", "ImpLib", "h");
    Ident t = topId(unit, mod, "t");
    Ident top = topId(unit, mod, "go");
    Ident a = lid("a", 1);
    Ident v = lid("v", 2);
    Closure tCl = new Closure("updatable", "dont-care", List.of(), List.of(),
        new App(h, List.of()), INT, false);
    Expr body = new CaseE(new App(t, List.of()), new Binder(v, INT, false),
        primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(t, INT, true), tCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 0, "function", "other", INT, false)),
        new Interface("55555555555555555555555555555555", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("fwdchain: thunk alias never rewrites", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "nullary alias must keep sharing");
  }

  /**
   * Negative ({@code -}): a nested binder reusing the chain-head key
   * shadows it; uses under the shadow keep the local call.
   */
  private static void negativeShadowedUseKept() {
    String unit = "main";
    String mod = "ChainShadow";
    Ident h = extId("imp", "ImpLib", "h");
    Ident g = topId(unit, mod, "g");
    Ident f = topId(unit, mod, "f");
    Ident top = topId(unit, mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Closure fCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
    Closure gCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(h, List.of(new VarArg(x))), INT, false);
    Expr shadowed = new App(f, List.of(new VarArg(a)));
    Expr body = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(f, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), shadowed)));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(f, INT, true), fCl),
            new Bind(new Binder(g, INT, true), gCl),
            new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("66666666666666666666666666666666", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("fwdchain: outer chain site collapses",
        countFunTargets(post, h.key()) == 3
            && countFunTargets(post, topKey(unit, mod, "g")) == 0,
        "unshadowed chain sites must collapse");
    check("fwdchain: shadowed site keeps the local call",
        countFunTargets(post, topKey(unit, mod, "f")) == 1,
        "shadowed site must not collapse");
  }

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    Ident h = extId("imp", "ImpLib", "h");
    Ident g = topId("main", "ChainMain", "g");
    Doc pre = buildChainCallerDoc(g, h);
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("fwdchain: none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  /** The pass name resolves through the driver to the wired pass. */
  private static void testForNameWired() {
    check("fwdchain: forname resolves",
        JstgOpt.forName("forwarder-call-through") instanceof ForwarderCallThroughPass,
        "forName(forwarder-call-through) must resolve to ForwarderCallThroughPass");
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
    units.put("ImpLib", buildCalleeDoc(extId("imp", "ImpLib", "h")));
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
