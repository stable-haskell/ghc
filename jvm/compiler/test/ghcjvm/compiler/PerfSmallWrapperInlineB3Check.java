// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for general lifted wrapper inlining B3 (Note [Small
// wrapper inline]): lifted small wrappers that unbox a constructor, apply
// one or more unboxed primops across several stages, and rebox -- including
// multi-step narrow/widen-shaped cascades and TickE/SCC-wrapped variants --
// collapse at their saturated sites, dropping wrapper calls and exposing the
// box/unbox traffic inline while preserving bit-identical semantics. Every
// document below is a hand-built JSTG shape with local binder keys; no
// workload, benchmark, module, or symbol is recognized anywhere in these
// expectations. See Note [Small wrapper inline] in
// {@link ghcjvm.compiler.opt.SmallWrapperInlinePass}.
package ghcjvm.compiler;

import ghcjvm.compiler.ImportDirectLowering;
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
import ghcjvm.compiler.Jstg.OptFacts;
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
 * {@code SmallWrapperInlinePass} B3 check: multi-step and tick-wrapped
 * lifted wrappers.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: single-step (12 nodes) and boundary two-step (16 nodes)
 *       wrappers inline, while three-step (20 nodes) and TickE-wrapped
 *       two-step (17 nodes) wrappers previously stayed calls; post-fix all
 *       four collapse, dropping every wrapper call and exposing the
 *       primop cascade inline with bit-identical execution.</li>
 *   <li>Positive ({@code +}): a binary mixed-rep wrapper inlines, a
 *       same-key caller local stays sound through {@code swi_}
 *       alpha-renaming, a ~41-node cascade inlines at the raised bound,
 *       and the wired {@code "default"} pipeline carries the inline end to
 *       end with byte-identical execution.</li>
 *   <li>Negative ({@code -}): recursive, thunk, one-shot-facts,
 *       updatable, single-entry, oversized (~57 nodes), nested-capture,
 *       and profiling-marked closures never rewrite (fail closed), and
 *       {@code "none"} ({@code -O0}) stays the identical document.</li>
 * </ul>
 */
public final class PerfSmallWrapperInlineB3Check {
  private PerfSmallWrapperInlineB3Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD64S = List.of(Rep.WORD64);
  private static final List<Rep> WORDS = List.of(Rep.WORD);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionMultiStepAndTickedWrappersInline();
    positiveBinaryMixedRepInlines();
    positiveShadowedKeyAlphaRenames();
    positiveBoundaryCascadeInlines();
    positiveDefaultWiredEndToEnd();
    negativeRecursiveThunkOneShotUpdatableSingleEntry();
    negativeOversizedNestedCcsNeverRewrite();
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
    System.out.println("perf-small-wrapper-inline-b3-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok b3: " : "FAIL b3: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- identifiers

  private static int ord = 1000;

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

  /** Fixed-ord local: simulates frontend ord reset across top-level functions. */
  private static Ident lidFixed(String name, int fixedOrd) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, fixedOrd);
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
  private static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");

  private static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INT, null));
    return c;
  }

  private static Doc docOf(String unit, String module, List<Bind> binds) {
    return docOfCtors(unit, module, binds, boxCtors());
  }

  private static Map<String, Constructor> w64Ctors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    return c;
  }

  private static Doc docOfCtors(String unit, String module, List<Bind> binds,
      Map<String, Constructor> ctors) {
    return new Doc(unit, module, List.of(), List.of(new BindGroup(false, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3", Map.of()));
  }

  /**
   * Single-step wrapper: {@code w a = case a of W64# w# -> case
   * byteSwap64# w# of s -> let b = W64# s in b} (12 nodes).
   */
  private static Bind mkSwapWrapper(Ident f) {
    Ident a = lid("s3a");
    Ident w = lid("s3w");
    Ident s = lid("s3s");
    Ident b = lid("s3b");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = primBindW(new OpE(primop("byteSwap64#"), List.of(new VarArg(w)), WORD64S, null), s,
        body);
    body = new CaseE(new App(a, List.of()), lb(lid("s3cb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  /**
   * Two-step wrapper: {@code w a = case a of W64# w# -> case popCnt64# w#
   * of r -> case word2Int# r of ri -> let b = I# ri in b} (16 nodes, the
   * old boundary).
   */
  private static Bind mkPopWrapper(Ident f) {
    return mkPopWrapperWith(f, lid("p3a"));
  }

  private static Bind mkPopWrapperWith(Ident f, Ident a) {
    Ident w = lid("p3w");
    Ident r = lid("p3r");
    Ident ri = lid("p3ri");
    Ident b = lid("p3b");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INT, null), ri, body);
    body = new CaseE(new OpE(primop("popCnt64#"), List.of(new VarArg(w)), WORDS, null),
        lb(r, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("p3cb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  /**
   * Three-step narrow/widen-shaped cascade: {@code w a = case a of W64# w#
   * -> case byteSwap64# w# of s1 -> case byteSwap64# s1 of s2 -> case
   * byteSwap64# s2 of s3 -> let b = W64# s3 in b} (20 nodes).
   */
  private static Bind mkRound3Wrapper(Ident f) {
    Ident a = lid("r3a");
    Ident w = lid("r3w");
    Ident s1 = lid("r3s1");
    Ident s2 = lid("r3s2");
    Ident s3 = lid("r3s3");
    Ident b = lid("r3b");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s3)), List.of()))),
        new App(b, List.of()));
    body = primBindW(new OpE(primop("byteSwap64#"), List.of(new VarArg(s2)), WORD64S, null), s3,
        body);
    body = primBindW(new OpE(primop("byteSwap64#"), List.of(new VarArg(s1)), WORD64S, null), s2,
        body);
    body = primBindW(new OpE(primop("byteSwap64#"), List.of(new VarArg(w)), WORD64S, null), s1,
        body);
    body = new CaseE(new App(a, List.of()), lb(lid("r3cb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  /**
   * TickE/SCC-wrapped two-step wrapper: the 16-node popcount cascade under
   * one cost-centre tick (17 nodes).
   */
  private static Bind mkTickedPopWrapper(Ident f) {
    Ident a = lid("t3a");
    Bind inner = mkPopWrapperWith(lid("tickUnused"), a);
    if (!(inner.rhs() instanceof Closure cl)) {
      throw new IllegalStateException("expected closure");
    }
    Expr ticked = new TickE("scc", cl.body());
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, ticked);
  }

  /**
   * Entry: {@code goR a = case wRound a of W64# r -> case byteSwap64# r of
   * s -> let b = W64# s in b}. Four swaps total: the identity.
   */
  private static Bind mkRoundEntry(Ident go, Ident wRound) {
    Ident a = lid("g3a");
    Ident r = lid("g3r");
    Ident s = lid("g3s");
    Ident b = lid("g3b");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = primBindW(new OpE(primop("byteSwap64#"), List.of(new VarArg(r)), WORD64S, null), s,
        body);
    body = new CaseE(new App(wRound, List.of(new VarArg(a))), lb(lid("g3cb"), LIFTED),
        algAlt(), List.of(new Alt("data", W64, null, List.of(lb(r, WORD64S)), body)));
    return fun(go, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  /** Entry: direct forward {@code go a = w a}. */
  private static Bind mkForwardEntry(Ident go, Ident w) {
    Ident a = lid("f3a");
    return fun(go, List.of(lb(a, LIFTED)), LIFTED, new App(w, List.of(new VarArg(a))));
  }

  /**
   * Binary mixed-rep wrapper: {@code wAdd x y = case +# x y of s ->
   * +# s x} over unboxed integers behind a lifted entry.
   */
  private static Bind mkAddWrapper(Ident f) {
    Ident x = lid("awx");
    Ident y = lid("awy");
    Ident s = lid("aws");
    return fun(f, List.of(lb(x, INT), lb(y, INT)), INT,
        primBind(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null), s,
            new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(x)), INT, null)));
  }

  /** Entry: {@code goAdd a b = wAdd a b} over unboxed integers. */
  private static Bind mkAddEntry(Ident go, Ident wAdd) {
    Ident a = lid("gax");
    Ident b = lid("gay");
    return fun(go, List.of(lb(a, INT), lb(b, INT)), INT,
        new App(wAdd, List.of(new VarArg(a), new VarArg(b))));
  }

  /** Lit-leg entry: {@code goLit q = wAdd q 22} with a literal actual. */
  private static Bind mkLitEntry(Ident go, Ident wAdd) {
    Ident q = lid("glq");
    Lit lit22 = new Lit("number", "int", "22", null, null, null, null, null);
    return fun(go, List.of(lb(q, INT)), INT,
        new App(wAdd, List.of(new VarArg(q), new LitArg(lit22))));
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: single-step (12 nodes) and boundary two-step (16 nodes)
   * wrappers inline, and the three-step narrow/widen-shaped cascade (20
   * nodes) plus the TickE/SCC-wrapped two-step wrapper (17 nodes) now
   * collapse too. Every wrapper call drops to zero, the primop cascades
   * are exposed inline, and pre/post execution agrees bit-for-bit.
   */
  private static void regressionMultiStepAndTickedWrappersInline() {
    Ident wSwap = topId("b3", "B3", "wSwap");
    Ident wPop = topId("b3", "B3", "wPop");
    Ident wRound = topId("b3", "B3", "wRound");
    Ident wTick = topId("b3", "B3", "wTick");
    Ident goSwap = topId("b3", "B3", "goSwap");
    Ident goPop = topId("b3", "B3", "goPop");
    Ident goRound = topId("b3", "B3", "goRound");
    Ident goTick = topId("b3", "B3", "goTick");
    Doc pre = docOf("b3", "B3", List.of(mkSwapWrapper(wSwap), mkPopWrapper(wPop),
        mkRound3Wrapper(wRound), mkTickedPopWrapper(wTick), mkRoundEntry(goSwap, wSwap),
        mkForwardEntry(goPop, wPop), mkRoundEntry(goRound, wRound),
        mkForwardEntry(goTick, wTick)));
    JstgVerify.verify(pre);
    check("b3: regression pre has one site per wrapper",
        countFunTargets(pre, wSwap.key()) == 1 && countFunTargets(pre, wPop.key()) == 1
            && countFunTargets(pre, wRound.key()) == 1
            && countFunTargets(pre, wTick.key()) == 1,
        "each wrapper must start with exactly one saturated site");
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("matched/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("b3: regression registers all four wrappers plus entries", matched == 8L,
        "matched=" + matched);
    check("b3: regression inlines all four saturated sites", rewrote == 4L,
        "rewrote=" + rewrote);
    check("b3: regression drops every wrapper call",
        countFunTargets(post, wSwap.key()) == 0 && countFunTargets(post, wPop.key()) == 0
            && countFunTargets(post, wRound.key()) == 0
            && countFunTargets(post, wTick.key()) == 0,
        "wrapper call sites must collapse to zero");
    check("b3: regression keeps every wrapper binding",
        hasTopBind(post, "wSwap") && hasTopBind(post, "wPop") && hasTopBind(post, "wRound")
            && hasTopBind(post, "wTick"),
        "wrapper bindings stay for interface references");
    check("b3: regression exposes the primop cascade inline",
        countPrimopTargets(post, "byteSwap64#") >= 4
            && countPrimopTargets(post, "popCnt64#") >= 1,
        "swap=" + countPrimopTargets(post, "byteSwap64#") + " pop="
            + countPrimopTargets(post, "popCnt64#"));
    // Ticks admit only under profiling attribution, so the ticked wrapper
    // stays a structural leg while execution runs on the tick-free
    // projection (Admission refuses ticks otherwise).
    check("b3: regression preserves the cost-centre tick",
        countTicks(post, "scc") >= 1, "inlined TickE must survive, never drop");
    Ident wSwapE = topId("b3", "B3E", "wSwap");
    Ident wPopE = topId("b3", "B3E", "wPop");
    Ident wRoundE = topId("b3", "B3E", "wRound");
    Ident goSwapE = topId("b3", "B3E", "goSwap");
    Ident goPopE = topId("b3", "B3E", "goPop");
    Ident goRoundE = topId("b3", "B3E", "goRound");
    Doc execPre = docOf("b3", "B3E",
        List.of(mkSwapWrapper(wSwapE), mkPopWrapper(wPopE), mkRound3Wrapper(wRoundE),
            mkRoundEntry(goSwapE, wSwapE), mkForwardEntry(goPopE, wPopE),
            mkRoundEntry(goRoundE, wRoundE)));
    JstgVerify.verify(execPre);
    OptCtx execCtx = new OptCtx(true, 4);
    Doc execPost = JstgOpt.run(execPre, SmallWrapperInlinePass.NAME, execCtx);
    JstgVerify.verify(execPost);
    try {
      Compiled preC = compileDoc(execPre, "b3", "B3E");
      Compiled postC = compileDoc(execPost, "b3", "B3E");
      checkLoader(preC, "b3-reg-pre");
      checkLoader(postC, "b3-reg-post");
      Info preSwap = new Linker(filesOf(preC)).link("B3E", "goSwap", 1, List.of("lifted"),
          List.of("lifted"));
      Info postSwap = new Linker(filesOf(postC)).link("B3E", "goSwap", 1, List.of("lifted"),
          List.of("lifted"));
      Info preRound = new Linker(filesOf(preC)).link("B3E", "goRound", 1, List.of("lifted"),
          List.of("lifted"));
      Info postRound = new Linker(filesOf(postC)).link("B3E", "goRound", 1, List.of("lifted"),
          List.of("lifted"));
      Info prePop = new Linker(filesOf(preC)).link("B3E", "goPop", 1, List.of("lifted"),
          List.of("lifted"));
      Info postPop = new Linker(filesOf(postC)).link("B3E", "goPop", 1, List.of("lifted"),
          List.of("lifted"));
      boolean exact = true;
      for (long w : new long[] {0L, 1L, -1L, 7L, 0x8000000000000000L, Long.MAX_VALUE,
          Long.MIN_VALUE, 0x123456789ABCDEF0L}) {
        if (unboxW(runRefs(preSwap, boxW64(w))) != w
            || unboxW(runRefs(postSwap, boxW64(w))) != w
            || unboxW(runRefs(preRound, boxW64(w))) != w
            || unboxW(runRefs(postRound, boxW64(w))) != w) {
          exact = false;
        }
        long want = Long.bitCount(w);
        if (unboxI(runRefs(prePop, boxW64(w))) != want
            || unboxI(runRefs(postPop, boxW64(w))) != want) {
          exact = false;
        }
      }
      check("b3: regression pre/post execute bit-identically", exact,
          "swap identities and popcount must agree on every edge");
    } catch (Throwable e) {
      check("b3: regression end-to-end exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): a binary mixed-rep wrapper inlines at a
   * variable-variable site and at a literal-actual site, with exact
   * execution ({@code (20 + 22) + 20 = 62}; {@code (20 + 22) + 20 = 62}
   * on the literal lane with {@code q = 20}).
   */
  private static void positiveBinaryMixedRepInlines() {
    Ident wAdd = topId("b3", "B3N", "wAdd");
    Ident goAdd = topId("b3", "B3N", "goAdd");
    Ident goLit = topId("b3", "B3N", "goLit");
    Doc pre = new Doc("b3", "B3N", List.of(),
        List.of(new BindGroup(false,
            List.of(mkAddWrapper(wAdd), mkAddEntry(goAdd, wAdd), mkLitEntry(goLit, wAdd)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("b3: positive binary wrapper sites inline",
        countFunTargets(post, wAdd.key()) == 0 && countFunTargets(pre, wAdd.key()) == 2,
        "both variable and literal sites must collapse");
    check("b3: positive binary inlines exactly its saturated sites", rewrote == 2L,
        "rewrote=" + rewrote);
    try {
      Compiled preC = compileDoc(pre, "b3", "B3N");
      Compiled postC = compileDoc(post, "b3", "B3N");
      checkLoader(preC, "b3-bin-pre");
      checkLoader(postC, "b3-bin-post");
      Info preGo = new Linker(filesOf(preC)).link("B3N", "goAdd", 2, List.of("int", "int"),
          List.of("int"));
      Info postGo = new Linker(filesOf(postC)).link("B3N", "goAdd", 2, List.of("int", "int"),
          List.of("int"));
      Info preLit = new Linker(filesOf(preC)).link("B3N", "goLit", 1, List.of("int"),
          List.of("int"));
      Info postLit = new Linker(filesOf(postC)).link("B3N", "goLit", 1, List.of("int"),
          List.of("int"));
      long pv = runInts(preGo, 20L, 22L);
      long qv = runInts(postGo, 20L, 22L);
      long hv = runInts(preLit, 20L);
      long kv = runInts(postLit, 20L);
      check("b3: positive binary pre/post agree exactly", pv == 62L && qv == 62L,
          "pre=" + pv + " post=" + qv);
      check("b3: positive literal-actual pre/post agree exactly", hv == 62L && kv == 62L,
          "pre=" + hv + " post=" + kv);
    } catch (Throwable e) {
      check("b3: positive binary end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the wrapper body binds a local whose key matches
   * a caller local key (simulating frontend ord reset across top-level
   * functions), and the call passes that same-keyed local as the actual.
   * Without scope-aware {@code swi_} freshening the substitution would
   * capture; post-fix the site inlines with fresh identities and exact
   * execution ({@code goAl q = q + 1}).
   */
  private static void positiveShadowedKeyAlphaRenames() {
    Ident wAl = topId("b3", "B3A", "wAl");
    Ident goAl = topId("b3", "B3A", "goAl");
    Ident shared = lidFixed("shk", 9001);
    Ident a = lid("ala");
    Ident s = lid("als");
    Ident b = lid("alb");
    Lit lit1 = new Lit("number", "int", "1", null, null, null, null, null);
    Expr wBody = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    wBody = primBind(new OpE(primop("+#"), List.of(new VarArg(shared), new LitArg(lit1)), INT,
        null), s, wBody);
    wBody = new CaseE(new App(a, List.of()), lb(lid("alcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(shared, INT)), wBody)));
    Bind wAlB = fun(wAl, List.of(lb(a, LIFTED)), LIFTED, wBody);
    // The entry formal reuses the wrapper-internal binder key (frontend ord
    // reset across top-level functions): the actual arrives under a key the
    // body binds, so only scope-aware swi_ freshening avoids capture.
    Bind goAlB = fun(goAl, List.of(lb(shared, LIFTED)), LIFTED,
        new App(wAl, List.of(new VarArg(shared))));
    Doc pre = new Doc("b3", "B3A", List.of(),
        List.of(new BindGroup(false, List.of(wAlB, goAlB))), boxCtors(), Map.of(), Map.of(),
        new Interface("d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b3: positive same-key site inlines without capture",
        countFunTargets(post, wAl.key()) == 0 && countFunTargets(pre, wAl.key()) == 1,
        "freshened copy must not be captured by the caller local");
    check("b3: positive inlined copy carries fresh identities", docKeys(post).stream()
        .anyMatch(k -> k.contains("swi_")), "every bound local must freshen to swi_");
    try {
      Compiled preC = compileDoc(pre, "b3", "B3A");
      Compiled postC = compileDoc(post, "b3", "B3A");
      checkLoader(preC, "b3-al-pre");
      checkLoader(postC, "b3-al-post");
      Info preGo = new Linker(filesOf(preC)).link("B3A", "goAl", 1, List.of("lifted"),
          List.of("lifted"));
      Info postGo = new Linker(filesOf(postC)).link("B3A", "goAl", 1, List.of("lifted"),
          List.of("lifted"));
      boolean exact = true;
      for (long v : new long[] {0L, 1L, -1L, 41L, Long.MAX_VALUE - 1, Long.MIN_VALUE}) {
        if (unboxI(runRefs(preGo, boxI(v))) != v + 1
            || unboxI(runRefs(postGo, boxI(v))) != v + 1) {
          exact = false;
        }
      }
      check("b3: positive same-key pre/post agree exactly", exact,
          "goAl q must stay q + 1 on every edge");
    } catch (Throwable e) {
      check("b3: positive same-key end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): a ~41-node primop cascade inlines at the raised
   * bound (it stayed a call under the old 16-node budget), proving the new
   * bound admits realistic multi-step wrappers.
   */
  private static void positiveBoundaryCascadeInlines() {
    Ident wChain = topId("b3", "B3C", "wChain");
    Ident goChain = topId("b3", "B3C", "goChain");
    Ident x = lid("chx");
    Ident a = lid("cha");
    Ident[] ss = new Ident[10];
    for (int i = 0; i < 10; i++) {
      ss[i] = lid("chd" + i);
    }
    Expr acc =
        new OpE(primop("+#"), List.of(new VarArg(ss[9]), new VarArg(ss[9])), INT, null);
    for (int i = 9; i >= 0; i--) {
      VarArg prev = i == 0 ? new VarArg(x) : new VarArg(ss[i - 1]);
      acc = primBind(new OpE(primop("+#"), List.of(prev, prev), INT, null), ss[i], acc);
    }
    Bind wChainB = fun(wChain, List.of(lb(x, INT)), INT, acc);
    Bind goChainB = fun(goChain, List.of(lb(a, INT)), INT,
        new App(wChain, List.of(new VarArg(a))));
    Doc pre = new Doc("b3", "B3C", List.of(),
        List.of(new BindGroup(false, List.of(wChainB, goChainB))), Map.of(), Map.of(),
        Map.of(),
        new Interface("e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b3: positive boundary cascade inlines", countFunTargets(post, wChain.key()) == 0
        && countFunTargets(pre, wChain.key()) == 1, "~41-node cascade must collapse");
    try {
      Compiled preC = compileDoc(pre, "b3", "B3C");
      Compiled postC = compileDoc(post, "b3", "B3C");
      checkLoader(preC, "b3-chain-pre");
      checkLoader(postC, "b3-chain-post");
      Info preGo = new Linker(filesOf(preC)).link("B3C", "goChain", 1, List.of("int"),
          List.of("int"));
      Info postGo = new Linker(filesOf(postC)).link("B3C", "goChain", 1, List.of("int"),
          List.of("int"));
      check("b3: positive boundary pre/post agree exactly",
          runInts(preGo, 3L) == runInts(postGo, 3L) && runInts(postGo, 3L) == 6144L,
          "pre=" + runInts(preGo, 3L) + " post=" + runInts(postGo, 3L));
    } catch (Throwable e) {
      check("b3: positive boundary end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries the
   * multi-step inline end to end with byte-identical execution.
   */
  private static void positiveDefaultWiredEndToEnd() {
    Ident wRound = topId("b3", "B3D", "wRound");
    Ident goRound = topId("b3", "B3D", "goRound");
    Doc pre = docOfCtors("b3", "B3D",
        List.of(mkRound3Wrapper(wRound), mkRoundEntry(goRound, wRound)), w64Ctors());
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("b3: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("b3: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("b3: default pipeline carries the multi-step inline",
        countFunTargets(post, wRound.key()) == 0, "three-step site must not survive default");
    try {
      Compiled preC = compileDoc(pre, "b3", "B3D");
      checkLoader(preC, "b3-def-pre");
      Info preGo = new Linker(filesOf(preC)).link("B3D", "goRound", 1, List.of("lifted"),
          List.of("lifted"));
      boolean preExact = true;
      for (long w : new long[] {0L, 1L, -1L, Long.MAX_VALUE, 0x123456789ABCDEF0L}) {
        if (unboxW(runRefs(preGo, boxW64(w))) != w) {
          preExact = false;
        }
      }
      check("b3: positive default pre executes the identity", preExact,
          "pre must already be the identity");
    } catch (Throwable e) {
      check("b3: positive default pre end-to-end exec", false, String.valueOf(e));
    }
    try {
      Compiled postC = compileDoc(post, "b3", "B3D");
      checkLoader(postC, "b3-def-post");
      Info postGo = new Linker(filesOf(postC)).link("B3D", "goRound", 1, List.of("lifted"),
          List.of("lifted"));
      boolean postExact = true;
      for (long w : new long[] {0L, 1L, -1L, Long.MAX_VALUE, 0x123456789ABCDEF0L}) {
        if (unboxW(runRefs(postGo, boxW64(w))) != w) {
          postExact = false;
        }
      }
      check("b3: positive default pre/post agree", postExact,
          "default pipeline must preserve the identity");
    } catch (Throwable e) {
      check("b3: positive default post end-to-end exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): self-recursive, thunk, one-shot-facts,
   * updatable, and single-entry closures never rewrite. The one-shot leg
   * files frontend {@code one_shot} facts on an otherwise inlinable small
   * wrapper and demands fail-closed; the same shape without facts is the
   * control that still inlines.
   */
  private static void negativeRecursiveThunkOneShotUpdatableSingleEntry() {
    Ident r = topId("b3", "B3R", "r");
    Ident t = topId("b3", "B3R", "t");
    Ident upd = topId("b3", "B3R", "upd");
    Ident se = topId("b3", "B3R", "se");
    Ident top = topId("b3", "B3R", "top");
    Ident x = lid("nrx");
    Ident a = lid("nra");
    Ident v = lid("nrv");
    Lit lit40 = new Lit("number", "int", "40", null, null, null, null, null);
    Lit lit2 = new Lit("number", "int", "2", null, null, null, null, null);
    Closure rCl = new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
        new App(r, List.of(new VarArg(x))), INT, false);
    Closure tCl = new Closure("updatable", "none", List.of(), List.of(),
        new OpE(primop("+#"), List.of(new LitArg(lit40), new LitArg(lit2)), INT, null), INT,
        false);
    Closure updCl = new Closure("updatable", "none", List.of(), List.of(lb(x, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    Closure seCl = new Closure("single-entry", "none", List.of(), List.of(lb(x, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    Expr tail = new App(se, List.of(new VarArg(a)));
    tail = new CaseE(new App(upd, List.of(new VarArg(a))), lb(lid("nucb"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    tail = new CaseE(new App(t, List.of()), lb(v, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new App(r, List.of(new VarArg(a))), lb(lid("nrcb"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Doc pre = new Doc("b3", "B3R", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(r, INT), rCl),
            new Bind(tb(t, INT), tCl), new Bind(tb(upd, INT), updCl),
            new Bind(tb(se, INT), seCl),
            new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    check("b3: negative recursion/thunk/updatable/single-entry never rewrite",
        post == pre && ctx.statsFor(SmallWrapperInlinePass.NAME).rewrittenSites() == 0L,
        "sharing-sensitive shapes must fail closed");

    Ident wOs = topId("b3", "B3O", "wOs");
    Ident goOs = topId("b3", "B3O", "goOs");
    Ident wOs2 = topId("b3", "B3O", "wOs2");
    Ident goOs2 = topId("b3", "B3O", "goOs2");
    Ident ox = lid("osx");
    Ident oxx = lid("osxx");
    Ident oa = lid("osa");
    Ident oaa = lid("osaa");
    Bind wOsB = fun(wOs, List.of(lb(ox, INT)), INT,
        new OpE(primop("+#"), List.of(new VarArg(ox), new VarArg(ox)), INT, null));
    Bind goOsB = fun(goOs, List.of(lb(oa, INT)), INT,
        new App(wOs, List.of(new VarArg(oa))));
    Bind wOs2B = fun(wOs2, List.of(lb(oxx, INT)), INT,
        new OpE(primop("+#"), List.of(new VarArg(oxx), new VarArg(oxx)), INT, null));
    Bind goOs2B = fun(goOs2, List.of(lb(oaa, INT)), INT,
        new App(wOs2, List.of(new VarArg(oaa))));
    Doc control = new Doc("b3", "B3O", List.of(),
        List.of(new BindGroup(false, List.of(wOsB, goOsB))), Map.of(), Map.of(), Map.of(),
        new Interface("0b30b30b30b30b30b30b30b30b30b30b3", Map.of()));
    JstgVerify.verify(control);
    Doc controlPost = JstgOpt.run(control, SmallWrapperInlinePass.NAME, new OptCtx(true, 4));
    check("b3: negative one-shot control without facts still inlines",
        countFunTargets(controlPost, wOs.key()) == 0
            && countFunTargets(control, wOs.key()) == 1,
        "the same shape with no filed facts must inline");
    Doc filed = new Doc("b3", "B3O", List.of(),
        List.of(new BindGroup(false, List.of(wOs2B, goOs2B))), Map.of(), Map.of(), Map.of(),
        new Interface("0b30b30b30b30b30b30b30b30b30b30b3", Map.of()));
    JstgVerify.verify(filed);
    ImportDirectLowering.registerDoc(filed, "2.3-draft",
        Map.of(wOs2.key(), new OptFacts(null, List.of(Boolean.TRUE), null, null)));
    OptCtx filedCtx = new OptCtx(true, 4);
    Doc filedPost = JstgOpt.run(filed, SmallWrapperInlinePass.NAME, filedCtx);
    check("b3: negative one-shot facts fail closed",
        filedPost == filed
            && filedCtx.statsFor(SmallWrapperInlinePass.NAME).rewrittenSites() == 0L,
        "a one-shot-marked wrapper must keep its call");
  }

  /**
   * Negative ({@code -}): an oversized (~57-node) cascade, a body with a
   * nested closure capturing the formal, and a profiling-marked closure
   * never register.
   */
  private static void negativeOversizedNestedCcsNeverRewrite() {
    Ident big = topId("b3", "B3G", "big");
    Ident nest = topId("b3", "B3G", "nest");
    Ident prf = topId("b3", "B3G", "prf");
    Ident top = topId("b3", "B3G", "top");
    Ident x = lid("ngx");
    Ident a = lid("nga");
    Expr acc = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null);
    for (int i = 0; i < 14; i++) {
      Ident si = lid("ngs" + i);
      acc = primBind(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), si,
          acc);
    }
    Closure bigCl = new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)), acc, INT,
        false);
    Ident n = lid("ngn");
    Closure nestInner = new Closure("reentrant", "none", List.of(x), List.of(),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    Closure nestCl = new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
        new LetE(false, false, List.of(new Bind(lb(n, INT), nestInner)), new App(n, List.of())),
        INT, false);
    Closure prfCl = new Closure("reentrant", "prof", List.of(), List.of(lb(x, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
    Expr tail = new App(prf, List.of(new VarArg(a)));
    tail = new CaseE(new App(nest, List.of(new VarArg(a))), lb(lid("ngcb"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new App(big, List.of(new VarArg(a))), lb(lid("ngcb2"), INT),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Doc pre = new Doc("b3", "B3G", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(big, INT), bigCl),
            new Bind(tb(nest, INT), nestCl), new Bind(tb(prf, INT), prfCl),
            new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("1b31b31b31b31b31b31b31b31b31b31b3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    check("b3: negative oversized/nested/ccs never rewrite", post == pre
        && ctx.statsFor(SmallWrapperInlinePass.NAME).rewrittenSites() == 0L,
        "non-wrapper shapes must fail closed");
  }

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    Ident wRound = topId("b3", "B3Z", "wRound");
    Ident goRound = topId("b3", "B3Z", "goRound");
    Doc pre = docOf("b3", "B3Z",
        List.of(mkRound3Wrapper(wRound), mkRoundEntry(goRound, wRound)));
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("b3: none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  /** The pass name resolves through the driver to the wired pass. */
  private static void testForNameWired() {
    check("b3: forname resolves",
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
      for (Alt alt : c.alts()) {
        n += countInExpr(alt.rhs(), key);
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

  private static int countPrimopTargets(Doc doc, String name) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            n += countPrimopInExpr(cl.body(), name);
          }
        }
      }
    }
    return n;
  }

  private static int countPrimopInExpr(Expr e, String name) {
    if (e instanceof OpE o) {
      return name.equals(o.op().name()) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = c.scrut() == null ? 0 : countPrimopInExpr(c.scrut(), name);
      for (Alt alt : c.alts()) {
        n += countPrimopInExpr(alt.rhs(), name);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countPrimopInExpr(cl.body(), name);
        }
      }
      return n + countPrimopInExpr(l.body(), name);
    }
    if (e instanceof TickE t) {
      return countPrimopInExpr(t.body(), name);
    }
    return 0;
  }

  private static int countTicks(Doc doc, String tick) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            n += countTicksInExpr(cl.body(), tick);
          }
        }
      }
    }
    return n;
  }

  private static int countTicksInExpr(Expr e, String tick) {
    if (e instanceof CaseE c) {
      int n = c.scrut() == null ? 0 : countTicksInExpr(c.scrut(), tick);
      for (Alt alt : c.alts()) {
        n += countTicksInExpr(alt.rhs(), tick);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countTicksInExpr(cl.body(), tick);
        }
      }
      return n + countTicksInExpr(l.body(), tick);
    }
    if (e instanceof TickE t) {
      return (tick.equals(t.tick()) ? 1 : 0) + countTicksInExpr(t.body(), tick);
    }
    return 0;
  }

  private static List<String> docKeys(Doc doc) {
    List<String> keys = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          keys.add(b.binder().id().key());
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            collectKeys(cl.body(), keys);
          }
        }
      }
    }
    return keys;
  }

  private static void collectKeys(Expr e, List<String> keys) {
    if (e instanceof CaseE c) {
      if (c.scrut() != null) {
        collectKeys(c.scrut(), keys);
      }
      if (c.binder() != null) {
        keys.add(c.binder().id().key());
      }
      for (Alt alt : c.alts()) {
        for (Binder bd : alt.binders()) {
          keys.add(bd.id().key());
        }
        collectKeys(alt.rhs(), keys);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        keys.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          collectKeys(cl.body(), keys);
        }
      }
      collectKeys(l.body(), keys);
    } else if (e instanceof TickE t) {
      collectKeys(t.body(), keys);
    }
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

  private static long unboxI(Object box) {
    if (box instanceof Con.W1 w) {
      return w.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  private static Object boxW64(long w) {
    return Con.make(Info.constructor("T:W64#", 1, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }

  private static Object boxI(long v) {
    return Con.make(Info.constructor("T:I#", 1, new byte[] {Abi.REP_INT}), new long[] {v},
        new Object[0]);
  }
}
