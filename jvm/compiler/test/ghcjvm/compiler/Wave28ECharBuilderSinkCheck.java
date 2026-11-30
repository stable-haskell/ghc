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
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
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
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 28E standalone verification: {@code [Char]} append/escape/builder
 * sinking ({@code char-builder-sink}).
 *
 * <p>Gate 1 runs the shipped {@code default} pipeline (lint on) over the
 * real {@code -O1} {@code json-parse-render} frontend output
 * ({@code Main.jstg.json} / {@code Jstg.Json.jstg.json}), asserting
 * {@code char-builder-sink} fires on the real workload, plus
 * {@link JstgVerify} and byte-identical {@link Writer} round-trips on both
 * documents. The renderer {@code ++} bound covers the two irreducible
 * pass-output residuals (one {@code cbs_sink} base arm, one
 * {@code cbs_replacePrefix} payload), each shape-audited so a missed sink
 * still fails. Gate 2 augments the real doc with entries exercising every
 * rule (short-ASCII unrolling, both nil identities, left-nest
 * re-association, recursive builder sinking), compiles pre/post documents
 * with {@link Main} against the boot docs, and proves bit-for-bit output
 * parity (including lazy error-tail preservation) plus reduced
 * {@code ThreadMXBean} allocation on the real RTS.
 */
public final class Wave28ECharBuilderSinkCheck {
  private Wave28ECharBuilderSinkCheck() {}

  private static final Path FIXTURE_DIR = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render");
  private static final Path MAIN_JSON = FIXTURE_DIR.resolve("Main.jstg.json");
  private static final Path JSON_JSON = FIXTURE_DIR.resolve("Jstg.Json.jstg.json");
  private static final Path HARNESS_JSON = FIXTURE_DIR.resolve("BenchmarkHarness.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    // -Dw28e.only=<gate1|synth> runs one gate; default runs everything.
    String only = System.getProperty("w28e.only", "all");
    try {
      if (only.equals("all") || only.equals("gate1")) {
        gate1RealWorkload();
      }
      if (only.equals("all") || only.equals("synth")) {
        syntheticDifferential();
        gate3Refusals();
      }
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28ECharBuilderSinkCheck: " + passed + "/" + total
          + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok " + name);
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void fail(String name, String detail) {
    total++;
    failures.add(name + ": " + detail);
    System.out.println("FAIL " + name + ": " + detail);
  }

  // ---------------------------------------------------------- Gate 1: real
  private static void gate1RealWorkload() throws Exception {
    check(Files.isRegularFile(MAIN_JSON), "w28e.main-present");
    check(Files.isRegularFile(JSON_JSON), "w28e.json-present");
    OptCtx ctxMain = new OptCtx(true, 4);
    Doc outMain = runDefaultGate(MAIN_JSON, ctxMain, "main");
    long mainRewrote = ctxMain.statsFor("char-builder-sink").rewrittenSites();
    long mainMatched = ctxMain.statsFor("char-builder-sink").matchedSites();
    System.out.println("info w28e.main-char-builder-sink matched=" + mainMatched
        + " rewrote=" + mainRewrote + " counters="
        + ctxMain.statsFor("char-builder-sink").counters());
    check(mainRewrote > 0, "w28e.main-fires");
    check(mainRewrote >= 4, "w28e.main-rewrote-ge4");
    check(counterOf(ctxMain, "intercalate-map-sink") >= 2,
        "w28e.main-intercalate-map-sink-ge2");
    check(counterOf(ctxMain, "take-eq-prefix") >= 2,
        "w28e.main-take-eq-prefix-ge2");
    check(counterOf(ctxMain, "builder-sink") >= 1,
        "w28e.main-builder-sink-fires");
    check(counterOf(ctxMain, "prefix-replace-lift") >= 1,
        "w28e.main-prefix-replace-lift-fires");
    // Wave 34P added prefix-replace-lift after this pin was written: its
    // by-construction payload (`repl ++ rest`) plus one builder-sink
    // worker base arm (`t ++ tail`, emitted by pushTail's bare-var case)
    // are the irreducible residuals. The audit below proves every
    // counted site is such payload, never a missed sink.
    List<PlusSite> plusSites = collectRenderPlusCalls(outMain);
    check(plusSites.size() <= 2,
        "w28e.main-zero-structural-plus-in-renderer");
    auditPlusResidualsArePayload(plusSites);
    OptCtx ctxJson = new OptCtx(true, 4);
    runDefaultGate(JSON_JSON, ctxJson, "json");
    long jsonRewrote = ctxJson.statsFor("char-builder-sink").rewrittenSites();
    System.out.println("info w28e.json-char-builder-sink matched="
        + ctxJson.statsFor("char-builder-sink").matchedSites()
        + " rewrote=" + jsonRewrote + " counters="
        + ctxJson.statsFor("char-builder-sink").counters());
    check(jsonRewrote > 0, "w28e.json-fires");
    check(counterOf(ctxJson, "elem-static") >= 1, "w28e.json-elem-static-ge1");
    check(counterOf(ctxJson, "dropwhile-elem-static") >= 4,
        "w28e.json-dropwhile-elem-static-ge4");
  }

  private static int countRenderPlusCalls(Doc doc) {
    return collectRenderPlusCalls(doc).size();
  }

  /** One residual renderer {@code ++}: enclosing worker, its formals, and both operands. */
  private record PlusSite(String worker, List<String> formals, String arg0, String arg1) {}

  private static List<PlusSite> collectRenderPlusCalls(Doc doc) {
    List<PlusSite> out = new ArrayList<>();
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String nm = b.binder().id().name();
          if ((nm.startsWith("cbs_") || nm.equals("renderJSON") || nm.equals("go1"))
              && b.rhs() instanceof Closure cl) {
            List<String> formals = new ArrayList<>();
            for (Binder p : cl.args()) {
              formals.add(p.id().name());
            }
            collectPlus(nm, formals, cl.body(), out);
          }
        }
      }
    }
    return out;
  }

  private static String describeArg(Arg a) {
    if (a instanceof VarArg v) {
      return "var:" + v.id().name();
    }
    if (a instanceof LitArg l) {
      return "lit:" + l.lit().kind();
    }
    return "other";
  }

  private static void collectPlus(String worker, List<String> formals, Expr e,
      List<PlusSite> out) {
    if (e instanceof App a) {
      if ("++".equals(a.fun().name())) {
        String d0 = a.args().size() > 0 ? describeArg(a.args().get(0)) : "missing";
        String d1 = a.args().size() > 1 ? describeArg(a.args().get(1)) : "missing";
        out.add(new PlusSite(worker, formals, d0, d1));
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectPlus(worker, formals, c.scrut(), out);
      for (Alt alt : c.alts()) {
        collectPlus(worker, formals, alt.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectPlus(worker, formals, cl.body(), out);
        }
      }
      collectPlus(worker, formals, l.body(), out);
      return;
    }
    if (e instanceof Jstg.TickE t) {
      collectPlus(worker, formals, t.body(), out);
    }
  }

  /**
   * Every residual renderer {@code ++} must be pass-output payload by
   * construction: a {@code cbs_sink} worker base arm appending its
   * {@code cbs_tail} formal, or the {@code cbs_replacePrefix} worker hit
   * arm ({@code repl ++ rest}). Anything else is a missed sink and fails.
   * Prefix (not numeric-suffix) matching keeps the audit robust to
   * fresh-name renumbering.
   */
  private static void auditPlusResidualsArePayload(List<PlusSite> sites) {
    List<String> bad = new ArrayList<>();
    for (PlusSite s : sites) {
      boolean sinkBase = s.worker().startsWith("cbs_sink")
          && s.arg1().startsWith("var:cbs_tail")
          && s.formals().contains(s.arg1().substring("var:".length()));
      boolean replacePayload = s.worker().startsWith("cbs_replacePrefix")
          && s.arg0().startsWith("var:cbs_rpRepl")
          && s.arg1().startsWith("var:cbs_rpRest");
      if (!(sinkBase || replacePayload)) {
        bad.add(s.worker() + ": " + s.arg0() + " ++ " + s.arg1());
      }
    }
    if (bad.isEmpty()) {
      ok("w28e.main-plus-residuals-are-payload");
    } else {
      fail("w28e.main-plus-residuals-are-payload", String.join("; ", bad));
    }
  }

  /** Run the default pipeline with lint over a real doc; verify + round-trip. */
  private static Doc runDefaultGate(Path json, OptCtx ctx, String tag) throws Exception {
    byte[] raw = Files.readAllBytes(json);
    Doc pre;
    try {
      pre = Reader.read(raw);
    } catch (Exception e) {
      fail("w28e." + tag + "-parse", String.valueOf(e));
      throw e;
    }
    check(pre != null && pre.bindings() != null && !pre.bindings().isEmpty(),
        "w28e." + tag + "-parse-nonempty");
    Doc out;
    try {
      out = JstgOpt.run(pre, "default", ctx);
    } catch (Exception e) {
      fail("w28e." + tag + "-default-opt", String.valueOf(e));
      throw e;
    }
    try {
      JstgVerify.verify(out);
      ok("w28e." + tag + "-verify-post-opt");
    } catch (Exception e) {
      fail("w28e." + tag + "-verify-post-opt", String.valueOf(e));
    }
    try {
      String w1 = Writer.write(out);
      check(w1 != null && w1.contains("\"version\""), "w28e." + tag + "-write");
      Doc back = Reader.read(w1.getBytes(StandardCharsets.UTF_8));
      JstgVerify.verify(back);
      ok("w28e." + tag + "-re-read-verify");
      check(back.module().equals(out.module()), "w28e." + tag + "-module-stable");
      check(Writer.write(back).equals(w1), "w28e." + tag + "-byte-idempotent");
    } catch (Exception e) {
      fail("w28e." + tag + "-roundtrip", String.valueOf(e));
    }
    return out;
  }

  // --------------------------------------- Gate 2: synthetic differential
  private static void syntheticDifferential() throws Exception {
    Doc pristine = Reader.read(Files.readAllBytes(MAIN_JSON));
    Doc aug = buildAugmented(pristine);
    try {
      JstgVerify.verify(aug);
      ok("w28e.aug-verify");
    } catch (Exception e) {
      fail("w28e.aug-verify", String.valueOf(e));
      return;
    }
    // Per-rule attribution: single char-builder-sink pass over pristine
    // vs augmented; the real-doc sites cancel out, leaving my entries.
    OptCtx preCtx = new OptCtx(true, 4);
    JstgOpt.runPasses(pristine, List.of(JstgOpt.forName("char-builder-sink")), preCtx);
    OptCtx augCtx = new OptCtx(true, 4);
    Doc singleOut = JstgOpt.runPasses(
        aug, List.of(JstgOpt.forName("char-builder-sink")), augCtx);
    checkDelta(preCtx, augCtx, "unpack-cstring", 4);
    checkDelta(preCtx, augCtx, "unpack-append", 1);
    checkDelta(preCtx, augCtx, "append-assoc", 1);
    checkDelta(preCtx, augCtx, "append-nil-left", 1);
    checkDelta(preCtx, augCtx, "append-nil-right", 1);
    checkDelta(preCtx, augCtx, "builder-sink", 1);
    try {
      JstgVerify.verify(singleOut);
      ok("w28e.single-verify");
    } catch (Exception e) {
      fail("w28e.single-verify", String.valueOf(e));
    }
    // Shipped default pipeline over the augmented doc.
    OptCtx defCtx = new OptCtx(true, 4);
    Doc post;
    try {
      post = JstgOpt.run(aug, "default", defCtx);
    } catch (Exception e) {
      fail("w28e.aug-default-opt", String.valueOf(e));
      return;
    }
    System.out.println("info w28e.aug-default-rewrote="
        + defCtx.statsFor("char-builder-sink").rewrittenSites());
    try {
      JstgVerify.verify(post);
      ok("w28e.aug-post-verify");
    } catch (Exception e) {
      fail("w28e.aug-post-verify", String.valueOf(e));
    }
    roundTrip("w28e.aug-pre", aug);
    roundTrip("w28e.aug-post", post);
    executeParity(aug, post);
  }

  private static void checkDelta(OptCtx before, OptCtx after, String rule, long want) {
    long b = before.statsFor("char-builder-sink").counters()
        .getOrDefault("rewrote/" + rule, 0L);
    long a = after.statsFor("char-builder-sink").counters()
        .getOrDefault("rewrote/" + rule, 0L);
    System.out.println("info w28e.delta-" + rule + "=" + (a - b));
    check(a - b >= want, "w28e.delta-" + rule);
  }

  private static void roundTrip(String tag, Doc doc) {
    try {
      String w1 = Writer.write(doc);
      Doc back = Reader.read(w1.getBytes(StandardCharsets.UTF_8));
      JstgVerify.verify(back);
      check(back.module().equals(doc.module()), tag + "-module-stable");
      check(Writer.write(back).equals(w1), tag + "-byte-idempotent");
    } catch (Exception e) {
      fail(tag + "-roundtrip", String.valueOf(e));
    }
  }

  // ------------------------------------------------- augmented doc build
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);
  private static final List<Rep> INT1 = List.of(Rep.INT);

  /**
   * Ord-less top-level ident in the augmented (Main) namespace, mirroring
   * real exported binders like {@code Main.main2}. The linker resolves
   * entries only by ord-less identities, so injected entries must omit
   * {@code ord} (an {@code ord} turns them into module-internal tops the
   * linker reports as {@code no exported binding}).
   */
  private static Ident topMain(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Main");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", "Main", "v", name, null, -1);
  }

  /** String static ident in the augmented namespace (no ord, like main4). */
  private static Ident strMain(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Main");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", "Main", "v", name, null, -1);
  }

  /** Local ident. */
  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Binder topBinder(String name, List<Rep> reps) {
    return new Binder(topMain(name), reps, true);
  }

  private static Binder localBinder(String name, List<Rep> reps) {
    return new Binder(lid(name), reps, false);
  }

  private static External findExt(Doc doc, String name, int arity) {
    for (External e : doc.externals().values()) {
      if (e.id().name().equals(name) && e.arity() == arity) {
        return e;
      }
    }
    throw new IllegalStateException("w28e harvest: no external " + name + "/" + arity);
  }

  private static Constructor findCon(Doc doc, String name, int fields) {
    for (Constructor c : doc.constructors().values()) {
      if (c.id().name().equals(name) && c.fieldReps() != null
          && c.fieldReps().size() == fields) {
        return c;
      }
    }
    throw new IllegalStateException("w28e harvest: no constructor " + name);
  }

  private static Ident findTycon(Doc doc, String name) {
    for (TyConEntry t : doc.tycons().values()) {
      if (t.id().name().equals(name)) {
        return t.id();
      }
    }
    throw new IllegalStateException("w28e harvest: no tycon " + name);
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

  /** Nullary thunk closure over {@code body} capturing {@code free}. */
  private static Closure thunk(List<Ident> free, Expr body) {
    return new Closure("updatable", "none", free, List.of(), body, LIFTED1, false);
  }

  private record Ctx(Ident plus, Ident unpack1, Ident unpack2, Ident nilExt,
      Ident colon, Ident nilCon, AltType algList, Ident len, Ident build, Ident stage,
      Ident uab, Ident ucd, Ident uef, Ident ugh, Ident uapp) {}

  /**
   * Augment a pristine real doc with string statics, unpack thunks, a
   * {@code [Char]} length loop, a two-argument builder, a sinking stage,
   * and one entry per rule. Nested single-bind non-recursive lets keep
   * every right-hand side outer-scoped (same-group siblings are invisible
   * to non-rec right-hand sides) while exposing the exact shapes
   * {@code char-builder-sink} matches.
   */
  private static Doc buildAugmented(Doc pre) {
    Ident plus = findExt(pre, "++", 2).id();
    Ident unpack1 = findExt(pre, "unpackCString#", 1).id();
    Ident unpack2 = findExt(pre, "unpackAppendCString#", 2).id();
    Ident nilExt = findExt(pre, "[]", 0).id();
    Ident colon = findCon(pre, ":", 2).id();
    Ident nilCon = findCon(pre, "[]", 0).id();
    Ident listTy = findTycon(pre, "List");
    AltType algList = new AltType("alg", 0, listTy, null);
    Ident len = topMain("w28eLen");
    Ident build = topMain("w28eBuild");
    Ident stage = topMain("w28eStage");
    Ident uab = topMain("w28eUab");
    Ident ucd = topMain("w28eUcd");
    Ident uef = topMain("w28eUef");
    Ident ugh = topMain("w28eUgh");
    Ident uapp = topMain("w28eUapp");
    Ctx cx = new Ctx(plus, unpack1, unpack2, nilExt, colon, nilCon,
        algList, len, build, stage, uab, ucd, uef, ugh, uapp);
    List<Item> items = new ArrayList<>(pre.bindings());
    items.add(new StringItem(
        new Binder(strMain("w28eSab"), List.of(Rep.ADDR), true), "ab".getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(
        new Binder(strMain("w28eScd"), List.of(Rep.ADDR), true), "cd".getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(
        new Binder(strMain("w28eSef"), List.of(Rep.ADDR), true), "ef".getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(
        new Binder(strMain("w28eSgh"), List.of(Rep.ADDR), true), "gh".getBytes(StandardCharsets.UTF_8)));
    Ident bot = topMain("w28eBot");
    items.add(new BindGroup(false, List.of(
        unpackThunk(cx, "w28eUab", "w28eSab"),
        unpackThunk(cx, "w28eUcd", "w28eScd"),
        unpackThunk(cx, "w28eUef", "w28eSef"),
        unpackThunk(cx, "w28eUgh", "w28eSgh"),
        new Bind(topBinder("w28eUapp", LIFTED1),
            new Closure("updatable", "caf", List.of(), List.of(),
                new App(cx.unpack2(), List.of(
                    new VarArg(strMain("w28eScd")), new VarArg(bot))),
                LIFTED1, false)))));
    items.add(new BindGroup(true, List.of(
        new Bind(topBinder("w28eBot", LIFTED1),
            new Closure("updatable", "caf", List.of(), List.of(),
                new App(bot, List.of()), LIFTED1, false)))));
    items.add(new BindGroup(true, List.of(lenBind(cx))));
    items.add(new BindGroup(false, List.of(buildBind(cx), stageBind(cx))));
    items.add(new BindGroup(false, List.of(
        assocEntry(cx), nilLEntry(cx), nilREntry(cx), unpackEntry(cx),
        headLazyEntry(cx), strictEntry(cx), sinkEntry(cx), jsonRenderEntry(pre, cx))));
    return new Doc(pre.unit(), pre.module(), pre.requires(), List.copyOf(items),
        pre.constructors(), pre.tycons(), pre.externals(), pre.iface());
  }

  private static Ident findTop(Doc doc, String name) {
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (name.equals(b.binder().id().name())) {
            return b.binder().id();
          }
        }
      }
    }
    throw new IllegalStateException("w28e harvest: no top binding " + name);
  }

  /**
   * Build {@code JObj [("ab", JArr [JNull, JBool True, JBool False, JStr "ab"]),
   * ("cd", JStr "ab")]} fresh per call and measure {@code length (renderJSON jObj) + m}
   * (= {@code 39 + m}), exercising both {@code intercalate-map-sink} sites
   * ({@code JArr} + {@code JObj}), {@code cbs_elem_sink}, and {@code cbs_sink_go1}.
   */
  private static Bind jsonRenderEntry(Doc pre, Ctx cx) {
    Ident renderJson = findTop(pre, "renderJSON");
    Ident jNullCon = findCon(pre, "JNull", 0).id();
    Ident jBoolCon = findCon(pre, "JBool", 1).id();
    Ident jStrCon = findCon(pre, "JStr", 1).id();
    Ident jArrCon = findCon(pre, "JArr", 1).id();
    Ident jObjCon = findCon(pre, "JObj", 1).id();
    Ident trueCon = findCon(pre, "True", 0).id();
    Ident falseCon = findCon(pre, "False", 0).id();
    Ident pairCon = findCon(pre, "(,)", 2).id();
    Ident m = lid("w28eJm");
    Ident bTrue = lid("w28eJTrue");
    Ident bFalse = lid("w28eJFalse");
    Ident vNull = lid("w28eJNull");
    Ident vTrue = lid("w28eJVTrue");
    Ident vFalse = lid("w28eJVFalse");
    Ident vStr = lid("w28eJVStr");
    Ident arr3 = lid("w28eJArr3");
    Ident arr2 = lid("w28eJArr2");
    Ident arr1 = lid("w28eJArr1");
    Ident arr0 = lid("w28eJArr0");
    Ident vArr = lid("w28eJVArr");
    Ident p1 = lid("w28eJP1");
    Ident p2 = lid("w28eJP2");
    Ident kv1 = lid("w28eJKv1");
    Ident kv0 = lid("w28eJKv0");
    Ident vObj = lid("w28eJVObj");
    Ident out = lid("w28eJOut");
    List<Bind> lets = List.of(
        new Bind(new Binder(bTrue, LIFTED1, false),
            new ConRhs("none", trueCon, List.of(), List.of())),
        new Bind(new Binder(bFalse, LIFTED1, false),
            new ConRhs("none", falseCon, List.of(), List.of())),
        new Bind(new Binder(vNull, LIFTED1, false),
            new ConRhs("none", jNullCon, List.of(), List.of())),
        new Bind(new Binder(vTrue, LIFTED1, false),
            new ConRhs("none", jBoolCon, List.of(new VarArg(bTrue)), List.of())),
        new Bind(new Binder(vFalse, LIFTED1, false),
            new ConRhs("none", jBoolCon, List.of(new VarArg(bFalse)), List.of())),
        new Bind(new Binder(vStr, LIFTED1, false),
            new ConRhs("none", jStrCon, List.of(new VarArg(cx.uab())), List.of())),
        new Bind(new Binder(arr3, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vStr), new VarArg(cx.nilExt())), List.of())),
        new Bind(new Binder(arr2, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vFalse), new VarArg(arr3)), List.of())),
        new Bind(new Binder(arr1, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vTrue), new VarArg(arr2)), List.of())),
        new Bind(new Binder(arr0, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vNull), new VarArg(arr1)), List.of())),
        new Bind(new Binder(vArr, LIFTED1, false),
            new ConRhs("none", jArrCon, List.of(new VarArg(arr0)), List.of())),
        new Bind(new Binder(p1, LIFTED1, false),
            new ConRhs("none", pairCon,
                List.of(new VarArg(cx.uab()), new VarArg(vArr)), List.of())),
        new Bind(new Binder(p2, LIFTED1, false),
            new ConRhs("none", pairCon,
                List.of(new VarArg(cx.ucd()), new VarArg(vStr)), List.of())),
        new Bind(new Binder(kv1, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(p2), new VarArg(cx.nilExt())), List.of())),
        new Bind(new Binder(kv0, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(p1), new VarArg(kv1)), List.of())),
        new Bind(new Binder(vObj, LIFTED1, false),
            new ConRhs("none", jObjCon, List.of(new VarArg(kv0)), List.of())),
        new Bind(new Binder(out, LIFTED1, false),
            thunk(List.of(vObj), new App(renderJson, List.of(new VarArg(vObj))))));
    return entry("w28eJsonRender", m,
        nest(lets, new App(cx.len(), List.of(new VarArg(out), new VarArg(m)))));
  }

  private static Bind unpackThunk(Ctx cx, String name, String str) {
    return new Bind(topBinder(name, LIFTED1),
        new Closure("updatable", "caf", List.of(), List.of(),
            new App(cx.unpack1(), List.of(new VarArg(strMain(str)))), LIFTED1, false));
  }

  /** {@code w28eLen(xs, acc) = case xs of { [] -> acc; (c:cs) -> len(cs, acc+1) }}. */
  private static Bind lenBind(Ctx cx) {
    Ident xs = lid("w28eXs");
    Ident acc = lid("w28eAcc");
    Ident w = lid("w28eW");
    Ident c = lid("w28eC");
    Ident cs = lid("w28eCs");
    Ident n1 = lid("w28eN1");
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new LitArg(intLit("1"))), INT1, null),
        new Binder(n1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(cx.len(), List.of(new VarArg(cs), new VarArg(n1))))));
    Expr body = new CaseE(new App(xs, List.of()),
        new Binder(w, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(), new App(acc, List.of())),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(c, LIFTED1, false), new Binder(cs, LIFTED1, false)), bump)));
    return new Bind(new Binder(cx.len(), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED1, false), new Binder(acc, INT1, false)),
            body, INT1, false));
  }

  private static Bind entry(String name, Ident m, Expr body) {
    return new Bind(new Binder(topMain(name), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(m, INT1, false)), body, INT1, false));
  }

  /** Nest single-bind non-recursive lets, outermost first. */
  private static Expr nest(List<Bind> binds, Expr body) {
    Expr out = body;
    for (int i = binds.size() - 1; i >= 0; i--) {
      out = new LetE(false, false, List.of(binds.get(i)), out);
    }
    return out;
  }

  /** {@code case scrut of { [] -> base; (c:cs) -> len(cs, base+1) }}. */
  private static Expr lenCase(Ctx cx, Expr scrut, String pfx, Ident base) {
    Ident w = lid(pfx + "W");
    Ident c = lid(pfx + "C");
    Ident cs = lid(pfx + "Cs");
    Ident n1 = lid(pfx + "N1");
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(base), new LitArg(intLit("1"))), INT1, null),
        new Binder(n1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(cx.len(), List.of(new VarArg(cs), new VarArg(n1))))));
    return new CaseE(scrut, new Binder(w, LIFTED1, false), cx.algList(),
        List.of(new Alt("data", cx.nilCon(), null, List.of(), new App(base, List.of())),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(c, LIFTED1, false), new Binder(cs, LIFTED1, false)), bump)));
  }

  private static Bind thunkBind(String name, List<Ident> free, Expr body) {
    return new Bind(new Binder(lid(name), LIFTED1, false), thunk(free, body));
  }

  /** Left-nested {@code (a ++ b) ++ e} through single-use lets. */
  private static Bind assocEntry(Ctx cx) {
    Ident m = lid("w28eMa");
    Ident a = lid("w28eAa");
    Ident b = lid("w28eAb");
    Ident t = lid("w28eAt");
    Ident e = lid("w28eAe");
    List<Bind> lets = List.of(
        thunkBind("w28eAa", List.of(), new App(cx.uab(), List.of())),
        thunkBind("w28eAb", List.of(), new App(cx.ucd(), List.of())),
        thunkBind("w28eAt", List.of(a, b),
            new App(cx.plus(), List.of(new VarArg(a), new VarArg(b)))),
        thunkBind("w28eAe", List.of(), new App(cx.uef(), List.of())));
    Expr scrut = new App(cx.plus(), List.of(new VarArg(t), new VarArg(e)));
    return entry("w28eAssoc", m, nest(lets, lenCase(cx, scrut, "w28eA", m)));
  }

  /** {@code [] ++ xs}. */
  private static Bind nilLEntry(Ctx cx) {
    Ident m = lid("w28eMb");
    Ident e0 = lid("w28eL0");
    Ident a = lid("w28eLa");
    Ident f = lid("w28eLf");
    List<Bind> lets = List.of(
        new Bind(new Binder(e0, LIFTED1, false),
            new ConRhs("none", cx.nilCon(), List.of(), List.of())),
        thunkBind("w28eLa", List.of(), new App(cx.ugh(), List.of())),
        thunkBind("w28eLf", List.of(e0, a),
            new App(cx.plus(), List.of(new VarArg(e0), new VarArg(a)))));
    return entry("w28eNilL", m,
        nest(lets, new App(cx.len(), List.of(new VarArg(f), new VarArg(m)))));
  }

  /** {@code xs ++ []}. */
  private static Bind nilREntry(Ctx cx) {
    Ident m = lid("w28eMc");
    Ident a = lid("w28eRa");
    Ident e0 = lid("w28eR0");
    Ident f = lid("w28eRf");
    List<Bind> lets = List.of(
        thunkBind("w28eRa", List.of(), new App(cx.uab(), List.of())),
        new Bind(new Binder(e0, LIFTED1, false),
            new ConRhs("none", cx.nilCon(), List.of(), List.of())),
        thunkBind("w28eRf", List.of(a, e0),
            new App(cx.plus(), List.of(new VarArg(a), new VarArg(e0)))));
    return entry("w28eNilR", m,
        nest(lets, new App(cx.len(), List.of(new VarArg(f), new VarArg(m)))));
  }

  /** Short-ASCII static string through {@code unpackCString#}. */
  private static Bind unpackEntry(Ctx cx) {
    Ident m = lid("w28eMd");
    return entry("w28eUnpack", m,
        new App(cx.len(), List.of(new VarArg(cx.uab()), new VarArg(m))));
  }

  /** Head-only demand over an {@code unpackAppendCString#} lazy tail. */
  private static Bind headLazyEntry(Ctx cx) {
    Ident m = lid("w28eMe");
    Ident w = lid("w28eEw");
    return entry("w28eHeadLazy", m,
        new CaseE(new App(cx.uapp(), List.of()),
            new Binder(w, LIFTED1, false), cx.algList(),
            List.of(new Alt("default", null, null, List.of(), new App(m, List.of())))));
  }

  /** Full spine demand over the lazy tail (raises on the bottom). */
  private static Bind strictEntry(Ctx cx) {
    Ident m = lid("w28eMf");
    return entry("w28eStrict", m,
        new App(cx.len(), List.of(new VarArg(cx.uapp()), new VarArg(m))));
  }

  // --------------------------------------- compile, link, execute, measure
  // Boot inputs live in the enclosing checkout's `.build` tree when this
  // runs from a worktree (`../../.build`), falling back to the local
  // `.build` when run from the main checkout. No machine-specific paths.
  private static Path firstExisting(Path... candidates) {
    for (Path c : candidates) {
      if (Files.exists(c)) {
        return c;
      }
    }
    return candidates[candidates.length - 1];
  }

  // CWD-relative candidates first (Wave28G convention): from the repo root
  // this resolves the checkout's own .build; the ../../ form only serves
  // runs launched from a subdirectory (e.g. jvm/compiler). Preferring the
  // parent workspace first mislinks in a worktree, where ../../.build is a
  // different (possibly older-generation) checkout's archive whose worker
  // numbering need not match this compiler's manifests (NoSuchMethodError
  // on b<N>$sdirect).
  private static final Path BOOT_DOCS = firstExisting(
      Paths.get(".build/boot-archive/docs"), Paths.get("../../.build/boot-archive/docs"));
  private static final Path CLOSURE_DOCS = firstExisting(
      Paths.get(".build/testsuite-closure"), Paths.get("../../.build/testsuite-closure"));
  private static final Path BOOT_ARCHIVE = firstExisting(
      Paths.get(".build/boot-archive/boot-archive.jar"),
      Paths.get("../../.build/boot-archive/boot-archive.jar"));

  private static final class BenchHandle {
    final Linker linker;
    final Info info;

    BenchHandle(Linker linker, Info info) {
      this.linker = linker;
      this.info = info;
    }
  }

  private record Case(String entry, long arg, long want) {}

  private static void executeParity(Doc pre, Doc post) throws Exception {
    check(Files.isDirectory(BOOT_DOCS), "w28e.boot-docs-present");
    check(Files.isDirectory(CLOSURE_DOCS), "w28e.closure-docs-present");
    check(Files.isRegularFile(BOOT_ARCHIVE), "w28e.boot-archive-present");
    com.sun.management.ThreadMXBean beans =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory
            .getThreadMXBean();
    check(beans.isThreadAllocatedMemorySupported(), "w28e.alloc-beans-supported");
    Path work = Files.createTempDirectory("w28e-");
    Path preJson = work.resolve("Main.pre.jstg.json");
    Path postJson = work.resolve("Main.post.jstg.json");
    Files.writeString(preJson, Writer.write(pre));
    Files.writeString(postJson, Writer.write(post));
    check(Files.isRegularFile(HARNESS_JSON), "w28e.harness-present");
    check(Files.isRegularFile(JSON_JSON), "w28e.json-doc-present");
    Path preRaw = work.resolve("pre.raw.jar");
    Path postRaw = work.resolve("post.raw.jar");
    Path preJar = work.resolve("pre.jar");
    Path postJar = work.resolve("post.jar");
    compileWithMain(
        preRaw, List.of(BOOT_DOCS, CLOSURE_DOCS), List.of(preJson, JSON_JSON, HARNESS_JSON));
    compileWithMain(
        postRaw, List.of(BOOT_DOCS, CLOSURE_DOCS), List.of(postJson, JSON_JSON, HARNESS_JSON));
    mergeProgramJar(preJar, preRaw, null, BOOT_ARCHIVE);
    mergeProgramJar(postJar, postRaw, null, BOOT_ARCHIVE);
    check(Files.isRegularFile(preJar) && Files.size(preJar) > 0, "w28e.pre-jar-built");
    check(Files.isRegularFile(postJar) && Files.size(postJar) > 0, "w28e.post-jar-built");
    byte[] preBytes = Files.readAllBytes(preJar);
    byte[] postBytes = Files.readAllBytes(postJar);
    verifyJsonCharLiteralWorkers(work, postJson);
    List<Case> cases = List.of(
        new Case("w28eAssoc", 0, 6), new Case("w28eAssoc", 7, 13),
        new Case("w28eNilL", 0, 2), new Case("w28eNilR", 0, 2),
        new Case("w28eUnpack", 0, 2), new Case("w28eUnpack", 3, 5),
        new Case("w28eHeadLazy", 0, 0), new Case("w28eHeadLazy", 7, 7),
        new Case("w28eSink", 0, 6), new Case("w28eSink", 5, 11),
        new Case("w28eJsonRender", 0, 39), new Case("w28eJsonRender", 5, 44));
    for (Case c : cases) {
      long preOut;
      long postOut;
      try {
        preOut = runEntry(prepareBench(preBytes, c.entry()), c.arg());
      } catch (Throwable t) {
        fail("w28e.exec-pre-" + c.entry(), String.valueOf(t));
        continue;
      }
      try {
        postOut = runEntry(prepareBench(postBytes, c.entry()), c.arg());
      } catch (Throwable t) {
        fail("w28e.exec-post-" + c.entry(), String.valueOf(t));
        continue;
      }
      System.out.println("info w28e.exec-" + c.entry() + "-" + c.arg()
          + " pre=" + preOut + " post=" + postOut);
      check(preOut == c.want() && postOut == c.want(),
          "w28e.exec-" + c.entry() + "-" + c.arg());
    }
    // The lazy error tail must raise identically when forced: same_raise
    // pre and post proves the tail survived unrolling unforced-yet-present.
    String preErr;
    String postErr;
    try {
      preErr = runStrict(prepareBench(preBytes, "w28eStrict"), 0);
    } catch (Throwable t) {
      preErr = "HARNESS:" + t;
    }
    try {
      postErr = runStrict(prepareBench(postBytes, "w28eStrict"), 0);
    } catch (Throwable t) {
      postErr = "HARNESS:" + t;
    }
    System.out.println("info w28e.strict-pre=" + preErr);
    System.out.println("info w28e.strict-post=" + postErr);
    check(!"NO-RAISE".equals(preErr), "w28e.strict-pre-raises");
    check(preErr.equals(postErr), "w28e.strict-parity");
    // Allocation: strict reduction on the re-associated and sunk spines,
    // no regression on the identity/nil/lazy legs, aggregate reduction.
    long totalPre = 0;
    long totalPost = 0;
    String[] legs = {"w28eAssoc", "w28eSink", "w28eJsonRender", "w28eNilL", "w28eNilR",
        "w28eUnpack", "w28eHeadLazy"};
    for (String leg : legs) {
      long a;
      long b;
      try {
        a = benchCounted(prepareBench(preBytes, leg), 0, beans);
        b = benchCounted(prepareBench(postBytes, leg), 0, beans);
      } catch (Throwable t) {
        fail("w28e.alloc-" + leg, String.valueOf(t));
        continue;
      }
      totalPre += a;
      totalPost += b;
      System.out.println(
          "info w28e.alloc-" + leg + " pre=" + a + " post=" + b);
      if (leg.equals("w28eAssoc") || leg.equals("w28eSink")
          || leg.equals("w28eJsonRender")) {
        check(b < a, "w28e.alloc-reduced-" + leg);
      } else {
        check(b <= a, "w28e.alloc-no-regress-" + leg);
      }
    }
    System.out.println("info w28e.alloc-total pre=" + totalPre + " post=" + totalPost);
    check(totalPost < totalPre, "w28e.alloc-total-reduced");
  }

  private static void verifyJsonCharLiteralWorkers(Path work, Path postJson) throws Exception {
    Doc jsonOpt = JstgOpt.run(
        Reader.read(Files.readAllBytes(JSON_JSON)), "default", new OptCtx(true, 4));
    Path jsonOptPath = work.resolve("Jstg.Json.opt.jstg.json");
    Files.writeString(jsonOptPath, Writer.write(jsonOpt));

    // Add a pureSig (unboxed Word# -> Int#) char-literal helper + caller to
    // postJson's Doc to verify PureWorkerLowering emits $pure on "char" lits.
    Doc postDoc = Reader.read(Files.readAllBytes(postJson));
    Ident pureFn = topMain("w28ePureCharClassify");
    Ident pureCaller = topMain("w28ePureCharEntry");
    Ident chParam = lid("w28ePch");
    Ident chCaseW = lid("w28ePcw");
    Ident eqW = lid("w28ePeq");
    Lit spaceLit = new Lit("char", null, "32", null, null, null, null, null);
    Lit bangLit = new Lit("char", null, "33", null, null, null, null, null);
    Expr pureBody = new CaseE(
        new App(chParam, List.of()),
        new Binder(chCaseW, List.of(Rep.WORD), false),
        new AltType("prim", 0, null, Rep.WORD),
        List.of(
            new Alt("lit", null, spaceLit, List.of(),
                new Jstg.LitE(intLit("10"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("eqChar#"),
                        List.of(new VarArg(chCaseW), new LitArg(bangLit)), INT1, null),
                    new Binder(eqW, INT1, false), primAlt(),
                    List.of(
                        new Alt("lit", null, intLit("1"), List.of(),
                            new Jstg.LitE(intLit("20"))),
                        new Alt("default", null, null, List.of(),
                            new Jstg.LitE(intLit("0"))))))));
    Bind pureB = new Bind(new Binder(pureFn, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(chParam, List.of(Rep.WORD), false)),
            pureBody, INT1, false));
    Ident callerArg = lid("w28eParg");
    Ident callerChr = lid("w28ePchr");
    Bind pureCallerB = new Bind(new Binder(pureCaller, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(callerArg, INT1, false)),
            new CaseE(
                new OpE(primop("chr#"), List.of(new VarArg(callerArg)),
                    List.of(Rep.WORD), null),
                new Binder(callerChr, List.of(Rep.WORD), false),
                new AltType("prim", 0, null, Rep.WORD),
                List.of(new Alt("default", null, null, List.of(),
                    new App(pureFn, List.of(new VarArg(callerChr)))))),
            INT1, false));
    List<Item> augItems = new ArrayList<>(postDoc.bindings());
    augItems.add(new BindGroup(false, List.of(pureB)));
    augItems.add(new BindGroup(false, List.of(pureCallerB)));
    Doc postWithPure = new Doc(postDoc.unit(), postDoc.module(), postDoc.requires(),
        List.copyOf(augItems), postDoc.constructors(), postDoc.tycons(),
        postDoc.externals(), postDoc.iface());
    Path postWithPurePath = work.resolve("Main.purechar.jstg.json");
    Files.writeString(postWithPurePath, Writer.write(postWithPure));

    Path optRaw = work.resolve("opt-json.raw.jar");
    compileWithMain(
        optRaw, List.of(BOOT_DOCS, CLOSURE_DOCS),
        List.of(postWithPurePath, jsonOptPath, HARNESS_JSON));
    int jvmDirectMethods = 0;
    int pureMethods = 0;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(optRaw.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (!e.isDirectory() && e.getName().endsWith(".class")) {
          byte[] bytes;
          try (var in = jf.getInputStream(e)) {
            bytes = in.readAllBytes();
          }
          var cm = java.lang.classfile.ClassFile.of().parse(bytes);
          for (var m : cm.methods()) {
            String mn = m.methodName().stringValue();
            if (e.getName().contains("Json") && mn.contains("$jvmDirect")) {
              jvmDirectMethods++;
            }
            if (mn.contains("$pure")) {
              pureMethods++;
            }
          }
        }
      }
    }
    System.out.println("info w28e.json-workers jvmDirect=" + jvmDirectMethods
        + " pure=" + pureMethods);
    check(jvmDirectMethods >= 4, "w28e.json-charlit-jvmDirect-ge4");
    check(pureMethods >= 1, "w28e.charlit-pure-ge1");

    Path optMerged = work.resolve("opt-json.jar");
    mergeProgramJar(optMerged, optRaw, null, BOOT_ARCHIVE);
    byte[] optBytes = Files.readAllBytes(optMerged);
    check(runEntry(prepareBench(optBytes, "w28ePureCharEntry"), 32L) == 10L,
        "w28e.exec-pure-char-space");
    check(runEntry(prepareBench(optBytes, "w28ePureCharEntry"), 33L) == 20L,
        "w28e.exec-pure-char-bang");
    check(runEntry(prepareBench(optBytes, "w28ePureCharEntry"), 65L) == 0L,
        "w28e.exec-pure-char-other");
  }

  private static String runStrict(BenchHandle h, long n) {
    try {
      long v = runEntry(h, n);
      return "NO-RAISE:" + v;
    } catch (Throwable t) {
      String msg = String.valueOf(t.getMessage());
      return t.getClass().getSimpleName() + ":" + msg.substring(0, Math.min(160, msg.length()));
    }
  }

  private static long runEntry(BenchHandle h, long n) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.next = h.info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static BenchHandle prepareBench(byte[] jarBytes, String entry) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (var zin = new java.util.zip.ZipInputStream(new java.io.ByteArrayInputStream(jarBytes))) {
      java.util.zip.ZipEntry e;
      while ((e = zin.getNextEntry()) != null) {
        if (!e.isDirectory()
            && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
          files.put(e.getName(), zin.readAllBytes());
        }
      }
    }
    ghcjvm.rts.ImportBootstrap.resetForTests();
    ghcjvm.rts.CafRegistry.resetForTests();
    ghcjvm.rts.PapSpecializer.resetForTests();
    ghcjvm.rts.CombinatorSpecializer.resetForTests();
    Linker linker = new Linker(files);
    Info info = linker.link("Main", entry, 1, List.of("int"), List.of("int"));
    return new BenchHandle(linker, info);
  }

  private static long benchCounted(BenchHandle h, long n,
      com.sun.management.ThreadMXBean beans) throws Exception {
    for (int i = 0; i < 300; i++) {
      runEntry(h, n);
    }
    System.gc();
    long before = beans.getCurrentThreadAllocatedBytes();
    for (int i = 0; i < 64; i++) {
      runEntry(h, n);
    }
    long after = beans.getCurrentThreadAllocatedBytes();
    return after - before;
  }

  private static List<Path> closureUserDocs() throws Exception {
    List<Path> docs = new ArrayList<>();
    try (var stream = Files.list(CLOSURE_DOCS)) {
      stream.filter(p -> p.getFileName().toString().endsWith(".jstg.json")).sorted()
          .forEach(docs::add);
    }
    docs.add(Paths.get("tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"));
    docs.add(Paths.get("tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json"));
    docs.add(Paths.get("s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json"));
    for (Path d : docs) {
      check(Files.isRegularFile(d), "w28e.closure-doc-present");
    }
    return docs;
  }

  private static void mergeProgramJar(Path out, Path raw, Path closure, Path boot)
      throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    List<Path> jars = closure == null ? List.of(boot, raw) : List.of(boot, closure, raw);
    for (Path jar : jars) {
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (e.isDirectory()) {
            continue;
          }
          if (e.getName().equalsIgnoreCase("META-INF/MANIFEST.MF")) {
            continue;
          }
          try (var in = jf.getInputStream(e)) {
            entries.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    try (var outStream = new java.util.jar.JarOutputStream(Files.newOutputStream(out))) {
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        outStream.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        outStream.write(e.getValue());
        outStream.closeEntry();
      }
    }
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w28e.program-jar-merged");
  }

  private static void compileWithMain(Path outJar, List<Path> bootDirs, List<Path> docs)
      throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add("--opt-jstg=none");
    argv.add("--jar");
    argv.add(outJar.toString());
    for (Path dir : bootDirs) {
      argv.add("--boot-docs");
      argv.add(dir.toString());
    }
    for (Path d : docs) {
      argv.add(d.toString());
    }
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w28e.main-compile-" + outJar.getFileName());
  }

  // ------------------------------------------------- Gate 3: refusals +
  // cons-append / recursive-tail pushTail.
  //
  // S1: a top-level "updatable" CAF used in append position must never be
  // sunk/duplicated. cons-append: a local single-use (:) cell in head
  // position of ++ rewrites to head-cons over a tail append. pushTail
  // (a)/(b): a builder body returning a singleton cons or a pure cons
  // chain ending in the recursive call sinks the tail exactly.

  private static int countOccurrences(String haystack, String needle) {
    int n = 0;
    int i = 0;
    while ((i = haystack.indexOf(needle, i)) >= 0) {
      n++;
      i += needle.length();
    }
    return n;
  }

  private static long runBuilderSinkAlone(Doc doc, String tag) {
    try {
      JstgVerify.verify(doc);
      ok("w28e." + tag + "-verify");
    } catch (Exception e) {
      fail("w28e." + tag + "-verify", String.valueOf(e));
      return -1;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
    } catch (Exception e) {
      fail("w28e." + tag + "-opt", String.valueOf(e));
      return -1;
    }
    try {
      JstgVerify.verify(out);
      ok("w28e." + tag + "-post-verify");
    } catch (Exception e) {
      fail("w28e." + tag + "-post-verify", String.valueOf(e));
    }
    roundTrip("w28e." + tag + "-post", out);
    long total = ctx.statsFor("char-builder-sink").rewrittenSites();
    System.out.println("info w28e." + tag + " rewrittenSites=" + total
        + " counters=" + ctx.statsFor("char-builder-sink").counters());
    return total;
  }

  private static long counterOf(OptCtx ctx, String rule) {
    return ctx.statsFor("char-builder-sink").counters()
        .getOrDefault("rewrote/" + rule, 0L);
  }

  /** Minimal doc with a recursive group first (self-recursive loops). */
  private static Doc minimalDoc(Doc pre, List<Bind> rec, List<Bind> nonRec) {
    List<Item> items = new ArrayList<>();
    if (!rec.isEmpty()) {
      items.add(new BindGroup(true, List.copyOf(rec)));
    }
    if (!nonRec.isEmpty()) {
      items.add(new BindGroup(false, List.copyOf(nonRec)));
    }
    return new Doc(pre.unit(), pre.module(), pre.requires(), List.copyOf(items),
        pre.constructors(), pre.tycons(), pre.externals(), pre.iface());
  }

  private static void gate3Refusals() throws Exception {
    Doc pre = Reader.read(Files.readAllBytes(MAIN_JSON));
    gate3UpdatableCaf(pre);
    gate3ConsAppend(pre);
    gate3RecursiveTail(pre);
    gate3TopLevelTailAndShadowing(pre);
    gate3IntercalateMismatchSep(pre);
    gate3LetNoEscapeJoinSink(pre);
    gate3MultiCharTakeEqPrefix(pre);
  }

  // Regression for NoFib real/cacheprof (Main.go8#0): multi-char (>= 2) static
  // take-eq-prefix must bind outer-to-inner rest variables in order (never
  // scrutinizing an inner-bound w28_r before its binding CaseE) and must join
  // compound miss expressions through a single Bool CaseE rather than pasting
  // duplicate binders across 3*k default arms.
  private static void gate3MultiCharTakeEqPrefix(Doc pre) throws Exception {
    Ident len = topMain("w28eLen");
    Ctx cx = ctxFor(pre, len);
    Ident unsafeTake = findExt(pre, "$wunsafeTake", 2).id();
    Ident eqString = findExt(pre, "eqString", 2).id();
    Ident trueCon = findCon(pre, "True", 0).id();
    Ident falseCon = findCon(pre, "False", 0).id();
    Ident boolTy = findTycon(pre, "Bool");
    AltType algBool = new AltType("alg", 0, boolTy, null);

    Ident needleStr = new Ident(
        "{\"entity\":\"string\",\"module\":\"Main\",\"name\":\"w28eAbcStr\",\"ns\":\"v\",\"unit\":\"main\"}",
        "string", "main", "Main", "v", "w28eAbcStr", null, -1);
    StringItem needleItem = new StringItem(
        new Binder(needleStr, List.of(Rep.ADDR), false), new byte[]{'a', 'b', 'c'});
    Ident needleCaf = topMain("w28eAbcCaf");
    Bind needleB = new Bind(new Binder(needleCaf, LIFTED1, false),
        new Closure("updatable", "caf", List.of(), List.of(),
            new App(cx.unpack1(), List.of(new VarArg(needleStr))), LIFTED1, false));

    Ident s = lid("w28ePfxS");
    Ident hitV = lid("w28ePfxHit");
    Ident missBase = lid("w28ePfxMissBase");
    Ident p1 = lid("w28ePfxP1");
    Ident b1 = lid("w28ePfxB1");
    Ident p2 = lid("w28ePfxP2");
    Ident b2 = lid("w28ePfxB2");
    Ident mTmp = lid("w28ePfxMTmp");

    // Site 1: trivial miss (App) over 3-char needle "abc".
    Expr site1 = new CaseE(
        new App(unsafeTake, List.of(new LitArg(intLit("3")), new VarArg(s))),
        new Binder(p1, LIFTED1, false), cx.algList(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(eqString, List.of(new VarArg(p1), new VarArg(needleCaf))),
                new Binder(b1, LIFTED1, false), algBool,
                List.of(
                    new Alt("data", trueCon, null, List.of(), new App(hitV, List.of())),
                    new Alt("data", falseCon, null, List.of(), new App(missBase, List.of())))))));

    // Site 2: compound miss (CaseE with local binder mTmp) over 3-char needle "abc".
    Expr compoundMiss = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(missBase), new LitArg(intLit("7"))), INT1, null),
        new Binder(mTmp, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(mTmp, List.of()))));
    Expr site2 = new CaseE(
        new App(unsafeTake, List.of(new LitArg(intLit("3")), new VarArg(s))),
        new Binder(p2, LIFTED1, false), cx.algList(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(eqString, List.of(new VarArg(p2), new VarArg(needleCaf))),
                new Binder(b2, LIFTED1, false), algBool,
                List.of(
                    new Alt("data", trueCon, null, List.of(), site1),
                    new Alt("data", falseCon, null, List.of(), compoundMiss))))));

    Bind fnB = new Bind(new Binder(topMain("w28eMultiPfx"), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(s, LIFTED1, false), new Binder(hitV, INT1, false),
                new Binder(missBase, INT1, false)),
            site2, INT1, false));

    Doc base = minimalDoc(pre, List.of(lenBind(cx)), List.of(needleB, fnB));
    List<Item> items = new ArrayList<>();
    items.add(needleItem);
    items.addAll(base.bindings());
    Doc doc = new Doc(base.unit(), base.module(), base.requires(), List.copyOf(items),
        base.constructors(), base.tycons(), base.externals(), base.iface());

    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      JstgVerify.verify(doc);
      ok("w28e.multipfx-verify");
      out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
      JstgVerify.verify(out);
      ok("w28e.multipfx-post-verify");
    } catch (Exception e) {
      fail("w28e.multipfx-opt", String.valueOf(e));
      return;
    }
    roundTrip("w28e.multipfx-post", out);
    check(counterOf(ctx, "take-eq-prefix") == 2, "w28e.multipfx-both-sites-rewritten");
  }

  // Regression for NoFib real/grep: a builder body containing a recursive
  // let-no-escape ("jumped-to") join $j#0 must push the tail into the join
  // body and keep App($j#0, args) as a direct tail jump — NEVER wrapping
  // $j#0 inside a heap Closure (which Admission refuses as out-of-scope).
  private static void gate3LetNoEscapeJoinSink(Doc pre) throws Exception {
    Ident len = topMain("w28eLen");
    Ctx cx = ctxFor(pre, len);
    Ident charCon = findCon(pre, "C#", 1).id();
    Ident joinBuild = topMain("w28eJoinBuild");
    Ident cA = topMain("w28eJoinChA");
    Bind cAB = new Bind(new Binder(cA, LIFTED1, false),
        new ConRhs("none", charCon,
            List.of(new LitArg(new Lit("char", null, "65", null, null, null, null, null))),
            List.of()));

    Ident xs = lid("w28eJxs");
    Ident jFun = lid("w28eJ0");
    Ident jy = lid("w28eJy");
    Ident jw = lid("w28eJw");
    Ident jh = lid("w28eJh");
    Ident jt = lid("w28eJt");
    // $j#0(jy) = case jy of { [] -> []; (jh : jt) -> $j#0(jt) }
    Expr joinBody = new CaseE(new App(jy, List.of()), new Binder(jw, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(),
                new ConE(cx.nilCon(), List.of(), List.of())),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(jh, LIFTED1, false), new Binder(jt, LIFTED1, false)),
                new App(jFun, List.of(new VarArg(jt))))));
    Bind joinBind = new Bind(new Binder(jFun, LIFTED1, false),
        new Closure("jumped-to", "current", List.of(jFun),
            List.of(new Binder(jy, LIFTED1, false)), joinBody, LIFTED1, false));

    Ident w0 = lid("w28eJw0");
    Ident h0 = lid("w28eJh0");
    Ident t0 = lid("w28eJt0");
    // joinBuild(xs) = let-no-escape rec { $j#0(jy) = ... } in
    //   case xs of { [] -> 'A' : []; (h0 : t0) -> $j#0(t0) }
    Expr builderBody = new LetE(true, true, List.of(joinBind),
        new CaseE(new App(xs, List.of()), new Binder(w0, LIFTED1, false), cx.algList(),
            List.of(
                new Alt("data", cx.nilCon(), null, List.of(),
                    new ConE(cx.colon(), List.of(new VarArg(cA), new VarArg(cx.nilExt())),
                        List.of())),
                new Alt("data", cx.colon(), null,
                    List.of(new Binder(h0, LIFTED1, false), new Binder(t0, LIFTED1, false)),
                    new App(jFun, List.of(new VarArg(t0)))))));
    Bind joinBuildB = new Bind(new Binder(joinBuild, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED1, false)), builderBody, LIFTED1, false));

    Ident inXs = lid("w28eJinXs");
    Ident inTt = lid("w28eJinTt");
    Ident inNn = lid("w28eJinNn");
    Ident h = lid("w28eJinH");
    Ident sw = lid("w28eJinSw");
    Ident sc = lid("w28eJinSc");
    Ident scs = lid("w28eJinScs");
    Bind hBind = new Bind(new Binder(h, LIFTED1, false),
        thunk(List.of(inXs), new App(joinBuild, List.of(new VarArg(inXs)))));
    Expr callerBody = new LetE(false, false, List.of(hBind),
        new CaseE(new App(cx.plus(), List.of(new VarArg(h), new VarArg(inTt))),
            new Binder(sw, LIFTED1, false), cx.algList(),
            List.of(
                new Alt("data", cx.nilCon(), null, List.of(), new App(inNn, List.of())),
                new Alt("data", cx.colon(), null,
                    List.of(new Binder(sc, LIFTED1, false), new Binder(scs, LIFTED1, false)),
                    new App(len, List.of(new VarArg(scs), new VarArg(inNn)))))));
    Bind callerB = new Bind(new Binder(topMain("w28eJoinCaller"), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(inXs, LIFTED1, false), new Binder(inTt, LIFTED1, false),
                new Binder(inNn, INT1, false)),
            callerBody, INT1, false));

    Doc doc = minimalDoc(pre, List.of(lenBind(cx)), List.of(cAB, joinBuildB, callerB));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      JstgVerify.verify(doc);
      ok("w28e.noescape-verify");
      out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
      JstgVerify.verify(out);
      ok("w28e.noescape-post-verify");
    } catch (Exception e) {
      fail("w28e.noescape-opt", String.valueOf(e));
      return;
    }
    roundTrip("w28e.noescape-post", out);
    check(counterOf(ctx, "builder-sink") == 1, "w28e.noescape-sunk");
    Path tmp = Files.createTempDirectory("w28e-noescape-");
    Path outJson = tmp.resolve("Main.jstg.json");
    Path outRaw = tmp.resolve("raw.jar");
    Path outJar = tmp.resolve("prog.jar");
    Files.writeString(outJson, Writer.write(out));
    compileWithMain(outRaw, List.of(BOOT_DOCS, CLOSURE_DOCS),
        List.of(outJson, JSON_JSON, HARNESS_JSON));
    mergeProgramJar(outJar, outRaw, null, BOOT_ARCHIVE);
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (var zin = new java.util.zip.ZipInputStream(Files.newInputStream(outJar))) {
      java.util.zip.ZipEntry e;
      while ((e = zin.getNextEntry()) != null) {
        if (!e.isDirectory()) {
          files.put(e.getName(), zin.readAllBytes());
        }
      }
    }
    Linker linker = new Linker(files);
    Info linked = linker.link("Main", "w28eJoinCaller", 3,
        List.of("lifted", "lifted", "int"), List.of("int"));
    check(linked != null, "w28e.noescape-link-admitted");
  }

  // intercalate-map-sink negative: if the outer separator (",") differs from
  // the recursive commas join separator (";"), validateCommas MUST refuse the
  // rewrite fail-closed.
  private static void gate3IntercalateMismatchSep(Doc pre) throws Exception {
    Ident len = topMain("w28eLen");
    Ctx cx = ctxFor(pre, len);
    Ident charCon = findCon(pre, "C#", 1).id();
    Ident mapFn = findExt(pre, "map", 2).id();
    Ident elemFn = topMain("w28eIdStr");
    Ident endCaf = topMain("w28eEndBr");
    Ident badCommas = topMain("w28eBadCommas");

    Ident idArg = lid("w28eIdS");
    Bind elemB = new Bind(new Binder(elemFn, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(idArg, LIFTED1, false)),
            new App(idArg, List.of()), LIFTED1, false));

    Ident cBr = topMain("w28eChBr");
    Bind cBrB = new Bind(new Binder(cBr, LIFTED1, false),
        new ConRhs("none", charCon,
            List.of(new LitArg(new Lit("char", null, "93", null, null, null, null, null))),
            List.of()));
    Bind endB = new Bind(new Binder(endCaf, LIFTED1, true),
        new Closure("updatable", "caf", List.of(), List.of(),
            new ConE(cx.colon(), List.of(new VarArg(cBr), new VarArg(cx.nilExt())), List.of()),
            LIFTED1, false));

    Ident cComma = topMain("w28eChComma");
    Bind cCommaB = new Bind(new Binder(cComma, LIFTED1, false),
        new ConRhs("none", charCon,
            List.of(new LitArg(new Lit("char", null, "44", null, null, null, null, null))),
            List.of()));
    Ident cSemi = topMain("w28eChSemi");
    Bind cSemiB = new Bind(new Binder(cSemi, LIFTED1, false),
        new ConRhs("none", charCon,
            List.of(new LitArg(new Lit("char", null, "59", null, null, null, null, null))),
            List.of()));

    // badCommas(sc, sc1) uses ';' instead of ','
    Ident sc = lid("w28eBsc");
    Ident sc1 = lid("w28eBsc1");
    Ident p = lid("w28eBp");
    Ident ps = lid("w28eBps");
    Ident satRec = lid("w28eBrec");
    Ident satSep = lid("w28eBsep");
    Bind satRecB = new Bind(new Binder(satRec, LIFTED1, false),
        new Closure("single-entry", "current", List.of(p, ps), List.of(),
            new App(badCommas, List.of(new VarArg(p), new VarArg(ps))), LIFTED1, false));
    Bind satSepB = new Bind(new Binder(satSep, LIFTED1, false),
        new Closure("single-entry", "current", List.of(p, ps), List.of(),
            new LetE(false, false, List.of(satRecB),
                new ConE(cx.colon(), List.of(new VarArg(cSemi), new VarArg(satRec)), List.of())),
            LIFTED1, false));
    Bind badCommasB = new Bind(new Binder(badCommas, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(sc, LIFTED1, false), new Binder(sc1, LIFTED1, false)),
            new CaseE(new App(sc1, List.of()), new Binder(lid("w28eBcw"), LIFTED1, false),
                cx.algList(),
                List.of(
                    new Alt("data", cx.nilCon(), null, List.of(), new App(sc, List.of())),
                    new Alt("data", cx.colon(), null,
                        List.of(new Binder(p, LIFTED1, false), new Binder(ps, LIFTED1, false)),
                        new LetE(false, false, List.of(satSepB),
                            new App(cx.plus(),
                                List.of(new VarArg(sc), new VarArg(satSep))))))),
            LIFTED1, false));

    // Site uses ',' externally while calling badCommas (';')
    Ident xs = lid("w28eImXs");
    Ident x = lid("w28eImX");
    Ident ds1 = lid("w28eImDs1");
    Ident ipv = lid("w28eImIpv");
    Ident ipv1 = lid("w28eImIpv1");
    Ident mRec = lid("w28eImRec");
    Ident mSep = lid("w28eImSep");
    Ident mRhs = lid("w28eImRhs");
    Bind mRecB = new Bind(new Binder(mRec, LIFTED1, false),
        new Closure("single-entry", "current", List.of(ipv, ipv1), List.of(),
            new App(badCommas, List.of(new VarArg(ipv), new VarArg(ipv1))), LIFTED1, false));
    Bind mSepB = new Bind(new Binder(mSep, LIFTED1, false),
        new Closure("single-entry", "current", List.of(ipv, ipv1), List.of(),
            new LetE(false, false, List.of(mRecB),
                new ConE(cx.colon(), List.of(new VarArg(cComma), new VarArg(mRec)), List.of())),
            LIFTED1, false));
    Bind mRhsB = new Bind(new Binder(mRhs, LIFTED1, false),
        new Closure("single-entry", "current", List.of(mSep), List.of(),
            new App(cx.plus(), List.of(new VarArg(mSep), new VarArg(endCaf))), LIFTED1, false));
    Expr multiArm = new LetE(false, false, List.of(mSepB),
        new LetE(false, false, List.of(mRhsB),
            new App(cx.plus(), List.of(new VarArg(x), new VarArg(mRhs)))));
    Expr site = new CaseE(
        new App(mapFn, List.of(new VarArg(elemFn), new VarArg(xs))),
        new Binder(lid("w28eImW1"), LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(), new App(endCaf, List.of())),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(x, LIFTED1, false), new Binder(ds1, LIFTED1, false)),
                new CaseE(new App(ds1, List.of()),
                    new Binder(lid("w28eImW2"), LIFTED1, false), cx.algList(),
                    List.of(
                        new Alt("data", cx.nilCon(), null, List.of(),
                            new App(cx.plus(), List.of(new VarArg(x), new VarArg(endCaf)))),
                        new Alt("data", cx.colon(), null,
                            List.of(new Binder(ipv, LIFTED1, false),
                                new Binder(ipv1, LIFTED1, false)),
                            multiArm))))));
    Bind testB = new Bind(new Binder(topMain("w28eBadInterTest"), LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED1, false)), site, LIFTED1, false));
    Doc doc = minimalDoc(pre,
        List.of(cBrB, endB, cCommaB, cSemiB, elemB, badCommasB),
        List.of(testB));
    OptCtx ctx = new OptCtx(true, 4);
    try {
      JstgVerify.verify(doc);
      ok("w28e.inter-mismatch-verify");
      Doc out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
      JstgVerify.verify(out);
      ok("w28e.inter-mismatch-post-verify");
    } catch (Exception e) {
      fail("w28e.inter-mismatch-opt", String.valueOf(e));
      return;
    }
    check(counterOf(ctx, "intercalate-map-sink") == 0,
        "w28e.inter-mismatch-refused");
  }

  // S1 negative: top-level "updatable" CAF hv used twice in append
  // position. No builder-sink rewrite may fire, and the single hv bind
  // must survive unsplit (no duplication across the two call sites).
  private static void gate3UpdatableCaf(Doc pre) throws Exception {
    Ident len = topMain("w28eLen");
    Ctx cx = ctxFor(pre, len);
    Ident plus = cx.plus();
    Ident build = topMain("w28eCafBuild");
    Ident hv = topMain("w28eCafHv");
    Ident m = lid("w28eQm");
    Ident inner = lid("w28eQinner");
    Ident xs = lid("w28eQs");
    Ident acc = lid("w28eQa");
    // build(x, y) = x ++ y (same as the Gate 2 builder).
    Bind buildB = new Bind(new Binder(build, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED1, false), new Binder(acc, LIFTED1, false)),
            new App(plus, List.of(new VarArg(xs), new VarArg(acc))), LIFTED1, false));
    // hv = build([], []) as a shared top-level CAF: single-use at each of
    // two append sites would duplicate it under the old rule.
    Bind hvB = new Bind(new Binder(hv, LIFTED1, true),
        new Closure("updatable", "caf", List.of(), List.of(),
            new App(build, List.of(new VarArg(cx.nilExt()), new VarArg(cx.nilExt()))),
            LIFTED1, false));
    Ident u1 = lid("w28eQu1");
    Ident u2 = lid("w28eQu2");
    Expr use1 = new App(plus, List.of(new VarArg(hv), new VarArg(m)));
    Expr innerCall = new App(len, List.of(new VarArg(u1), new LitArg(intLit("0"))));
    Expr use2 = new App(plus, List.of(new VarArg(hv), new VarArg(m)));
    Expr outerCall = new App(len, List.of(new VarArg(u2), new VarArg(inner)));
    Bind lenB = lenBind(cx);
    Bind testB = new Bind(new Binder(topMain("w28eCafTest"), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(m, LIFTED1, false)),
            new LetE(false, false,
                List.of(new Bind(new Binder(u1, LIFTED1, false),
                    thunk(List.of(m), use1))),
                new LetE(false, false,
                    List.of(new Bind(new Binder(inner, INT1, false),
                        thunk(List.of(u1), innerCall))),
                    new LetE(false, false,
                        List.of(new Bind(new Binder(u2, LIFTED1, false),
                            thunk(List.of(m), use2))),
                        outerCall))),
            INT1, false));
    Doc doc = minimalDoc(pre, List.of(lenB), List.of(buildB, hvB, testB));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      JstgVerify.verify(doc);
      ok("w28e.caf-verify");
      out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
      JstgVerify.verify(out);
      ok("w28e.caf-post-verify");
    } catch (Exception e) {
      fail("w28e.caf-opt", String.valueOf(e));
      return;
    }
    check(counterOf(ctx, "builder-sink") == 0, "w28e.caf-no-sink");
    check(ctx.statsFor("char-builder-sink").rewrittenSites() == 0,
        "w28e.caf-no-rewrite");
    String before = Writer.write(doc);
    String after = Writer.write(out);
    check(countOccurrences(before, "w28eCafHv") == countOccurrences(after, "w28eCafHv"),
        "w28e.caf-no-dup");
  }

  // cons-append positive: a local single-use (:) cell in head position
  // of ++ rewrites to a head cons over a tail append, with lint holding
  // on both sides of the rewrite.
  private static void gate3ConsAppend(Doc pre) throws Exception {
    Ident len = topMain("w28eLen");
    Ctx cx = ctxFor(pre, len);
    Ident t1 = lid("w28eBt1");
    Ident t2 = lid("w28eBt2");
    Ident m = lid("w28eBm");
    Ident c = lid("w28eBc");
    Ident w = lid("w28eBw");
    Ident hd = lid("w28eBh");
    Ident tl = lid("w28eBt");
    Lit charA = new Lit("char", null, "65", null, null, null, null, null);
    Bind cell = new Bind(new Binder(c, LIFTED1, false),
        new ConRhs("current", cx.colon(),
            List.of(new LitArg(charA), new VarArg(t1)), List.of()));
    Expr scrut = new App(cx.plus(), List.of(new VarArg(c), new VarArg(t2)));
    Expr body = new LetE(false, false, List.of(cell),
        new CaseE(scrut, new Binder(w, LIFTED1, false), cx.algList(),
            List.of(
                new Alt("data", cx.nilCon(), null, List.of(), new App(m, List.of())),
                new Alt("data", cx.colon(), null,
                    List.of(new Binder(hd, LIFTED1, false), new Binder(tl, LIFTED1, false)),
                    new App(len, List.of(new VarArg(tl), new VarArg(m)))))));
    Bind entryB = new Bind(new Binder(topMain("w28eCaTest"), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(t1, LIFTED1, false), new Binder(t2, LIFTED1, false),
                new Binder(m, INT1, false)),
            body, INT1, false));
    Doc doc = minimalDoc(pre, List.of(lenBind(cx)), List.of(entryB));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      JstgVerify.verify(doc);
      ok("w28e.ca-verify");
      out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
      JstgVerify.verify(out);
      ok("w28e.ca-post-verify");
    } catch (Exception e) {
      fail("w28e.ca-opt", String.valueOf(e));
      return;
    }
    roundTrip("w28e.ca-post", out);
    check(counterOf(ctx, "cons-append") >= 1, "w28e.ca-fires");
  }

  // pushTail (a)+(b): goB returns the singleton z in the nil arm and a
  // pure cons chain ending in the recursive call in the cons arm. Sinking
  // an append over goB must push the tail into both positions exactly.
  private static void gate3RecursiveTail(Doc pre) throws Exception {
    Ident len = topMain("w28eLen");
    Ctx cx = ctxFor(pre, len);
    Ident goB = topMain("w28eGoB");
    Ident z = topMain("w28eZq");
    Ident ys = lid("w28eGy");
    Ident w = lid("w28eGw");
    Ident ch = lid("w28eGh");
    Ident cs = lid("w28eGs");
    Ident sat = lid("w28eGsat");
    // z = '"' : [] as a shared singleton cons (ConE over the nil external).
    Constructor colon = null;
    for (Constructor k : pre.constructors().values()) {
      if (":".equals(k.id().name()) && k.fieldReps() != null && k.fieldReps().size() == 2) {
        colon = k;
      }
    }
    if (colon == null) {
      fail("w28e.rt-colon", "no (:) constructor");
      return;
    }
    Lit quote = new Lit("char", null, "34", null, null, null, null, null);
    Bind zB = new Bind(new Binder(z, LIFTED1, true),
        new Closure("updatable", "caf", List.of(), List.of(),
            new ConE(colon.id(),
                List.of(new LitArg(quote), new VarArg(cx.nilExt())), List.of()),
            LIFTED1, false));
    // goB(ys) = case ys of { [] -> z; (c:cs) -> let sat = goB(cs) in c:sat }.
    Expr nilArm = new App(z, List.of());
    Bind satB = new Bind(new Binder(sat, LIFTED1, false),
        new Closure("updatable", "current", List.of(cs), List.of(),
            new App(goB, List.of(new VarArg(cs))), LIFTED1, false));
    Expr consArm = new LetE(false, false, List.of(satB),
        new ConE(colon.id(),
            List.of(new VarArg(ch), new VarArg(sat)), List.of()));
    Expr goBody = new CaseE(new App(ys, List.of()),
        new Binder(w, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(), nilArm),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(ch, LIFTED1, false), new Binder(cs, LIFTED1, false)),
                consArm)));
    Bind goBnd = new Bind(new Binder(goB, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(ys, LIFTED1, false)), goBody, LIFTED1, false));
    // stage(x, tt, nn) = let h = goB(x) in case h ++ tt of { [] -> nn; (c:cs) -> len(cs, nn+1) }.
    Ident x = lid("w28eGx");
    Ident tt = lid("w28eGt");
    Ident nn = lid("w28eGn");
    Ident h = lid("w28eGh2");
    Ident sw = lid("w28eGsw");
    Ident sc = lid("w28eGsc");
    Ident scs = lid("w28eGscs");
    Ident n1 = lid("w28eGsn1");
    Bind hB = new Bind(new Binder(h, LIFTED1, false),
        thunk(List.of(x), new App(goB, List.of(new VarArg(x)))));
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(nn), new LitArg(intLit("1"))), INT1, null),
        new Binder(n1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(len, List.of(new VarArg(scs), new VarArg(n1))))));
    Expr stageBody = new LetE(false, false, List.of(hB),
        new CaseE(new App(cx.plus(), List.of(new VarArg(h), new VarArg(tt))),
            new Binder(sw, LIFTED1, false), cx.algList(),
            List.of(
                new Alt("data", cx.nilCon(), null, List.of(), new App(nn, List.of())),
                new Alt("data", cx.colon(), null,
                    List.of(new Binder(sc, LIFTED1, false),
                        new Binder(scs, LIFTED1, false)),
                    bump))));
    Bind stageB = new Bind(new Binder(topMain("w28eGoStage"), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, LIFTED1, false), new Binder(tt, LIFTED1, false),
                new Binder(nn, INT1, false)),
            stageBody, INT1, false));
    Doc doc = minimalDoc(pre, List.of(lenBind(cx), zB, goBnd), List.of(stageB));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      JstgVerify.verify(doc);
      ok("w28e.rt-verify");
      out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
      JstgVerify.verify(out);
      ok("w28e.rt-post-verify");
    } catch (Exception e) {
      fail("w28e.rt-opt", String.valueOf(e));
      return;
    }
    roundTrip("w28e.rt-post", out);
    check(counterOf(ctx, "builder-sink") >= 1, "w28e.rt-sink-fires");
    check(Writer.write(out).contains("cbs_sink"), "w28e.rt-sink-present");
  }

  // Regression for NoFib ansi/prolog/hartel/mate: sinking a builder whose
  // call-site tail is a top-level CAF (module != null) must still mint a
  // fresh local cbs_tail formal (captured in nested thunks' free() lists)
  // rather than reusing the top-level Ident as a formal parameter, and
  // shadowing a nil-bound variable in a nested CaseE/LetE must not rewrite
  // the shadowed non-nil variable away as [].
  private static void gate3TopLevelTailAndShadowing(Doc pre) throws Exception {
    Ident len = topMain("w28eLen");
    Ctx cx = ctxFor(pre, len);
    Ident topTail = topMain("w28eTopTailCaf");
    Ident zCh = lid("w28eTopCh");
    Lit nl = new Lit("char", null, "10", null, null, null, null, null);
    Bind topTailB = new Bind(new Binder(topTail, LIFTED1, false),
        new ConRhs("current", cx.colon(),
            List.of(new LitArg(nl), new VarArg(cx.nilExt())), List.of()));
    Ident goB = topMain("w28eTopGo");
    Ident ys = lid("w28eTopYs");
    Ident sw = lid("w28eTopSw");
    Ident hd = lid("w28eTopHd");
    Ident tl = lid("w28eTopTl");
    Ident rec = lid("w28eTopRec");
    Bind recB = new Bind(new Binder(rec, LIFTED1, false),
        thunk(List.of(tl), new App(goB, List.of(new VarArg(tl)))));
    Expr goBody = new CaseE(new App(ys, List.of()), new Binder(sw, LIFTED1, false),
        cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(), new App(cx.nilExt(), List.of())),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(hd, LIFTED1, false), new Binder(tl, LIFTED1, false)),
                new LetE(false, false, List.of(recB),
                    new ConE(cx.colon(), List.of(new VarArg(hd), new VarArg(rec)), List.of())))));
    Bind goBnd = new Bind(new Binder(goB, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(ys, LIFTED1, false)), goBody, LIFTED1, false));
    // Two call sites: first with top-level topTail, second with local lt, plus
    // a nil-bound variable zCh shadowed by a CaseE alt binder.
    Ident x = lid("w28eTopX");
    Ident lt = lid("w28eTopLt");
    Ident nn = lid("w28eTopNn");
    Ident h1 = lid("w28eTopH1");
    Ident h2 = lid("w28eTopH2");
    Ident s1 = lid("w28eTopS1");
    Ident s2 = lid("w28eTopS2");
    Bind nilLocal = new Bind(new Binder(zCh, LIFTED1, false),
        new ConRhs("current", cx.nilCon(), List.of(), List.of()));
    Bind h1B = new Bind(new Binder(h1, LIFTED1, false),
        thunk(List.of(x), new App(goB, List.of(new VarArg(x)))));
    Bind h2B = new Bind(new Binder(h2, LIFTED1, false),
        thunk(List.of(s1), new App(goB, List.of(new VarArg(s1)))));
    // Inside the cons alt, zCh shadows nilLocal with a non-nil tail, so
    // zCh ++ lt MUST NOT be rewritten to lt!
    Expr shadowedUse = new App(cx.plus(), List.of(new VarArg(zCh), new VarArg(lt)));
    Expr stageBody = new LetE(false, false, List.of(nilLocal, h1B),
        new CaseE(new App(cx.plus(), List.of(new VarArg(h1), new VarArg(topTail))),
            new Binder(s1, LIFTED1, false), cx.algList(),
            List.of(
                new Alt("data", cx.nilCon(), null, List.of(), new App(nn, List.of())),
                new Alt("data", cx.colon(), null,
                    List.of(new Binder(s2, LIFTED1, false), new Binder(zCh, LIFTED1, false)),
                    new LetE(false, false, List.of(h2B),
                        new CaseE(new App(cx.plus(), List.of(new VarArg(h2), new VarArg(lt))),
                            new Binder(lid("w28eTopS3"), LIFTED1, false), cx.algList(),
                            List.of(
                                new Alt("data", cx.nilCon(), null, List.of(), new App(nn, List.of())),
                                new Alt("data", cx.colon(), null,
                                    List.of(new Binder(lid("w28eTopC3"), LIFTED1, false),
                                        new Binder(lid("w28eTopCs3"), LIFTED1, false)),
                                    new CaseE(shadowedUse,
                                        new Binder(lid("w28eTopS4"), LIFTED1, false), cx.algList(),
                                        List.of(
                                            new Alt("data", cx.nilCon(), null, List.of(),
                                                new App(nn, List.of())),
                                            new Alt("data", cx.colon(), null,
                                                List.of(new Binder(lid("w28eTopC4"), LIFTED1, false),
                                                    new Binder(lid("w28eTopCs4"), LIFTED1, false)),
                                                new App(len, List.of(new VarArg(zCh),
                                                    new VarArg(nn))))))))))))));
    Bind stageB = new Bind(new Binder(topMain("w28eTopStage"), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, LIFTED1, false), new Binder(lt, LIFTED1, false),
                new Binder(nn, INT1, false)),
            stageBody, INT1, false));
    Doc doc = minimalDoc(pre, List.of(lenBind(cx), topTailB, goBnd), List.of(stageB));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      JstgVerify.verify(doc);
      ok("w28e.top-tail-verify");
      out = JstgOpt.runPasses(doc,
          List.of(JstgOpt.forName("char-builder-sink")), ctx);
      JstgVerify.verify(out);
      ok("w28e.top-tail-post-verify");
    } catch (Exception e) {
      fail("w28e.top-tail-opt", String.valueOf(e));
      return;
    }
    check(counterOf(ctx, "builder-sink") == 2, "w28e.top-tail-both-sites-sunk");
    check(counterOf(ctx, "append-nil-left") == 0, "w28e.shadowed-nil-not-dropped");
  }

  /** Harvested-doc context with a caller-chosen length-loop ident. */
  private static Ctx ctxFor(Doc pre, Ident len) {
    Ident plus = findExt(pre, "++", 2).id();
    Ident unpack1 = findExt(pre, "unpackCString#", 1).id();
    Ident unpack2 = findExt(pre, "unpackAppendCString#", 2).id();
    Ident nilExt = findExt(pre, "[]", 0).id();
    Ident colon = findCon(pre, ":", 2).id();
    Ident nilCon = findCon(pre, "[]", 0).id();
    Ident listTy = findTycon(pre, "List");
    AltType algList = new AltType("alg", 0, listTy, null);
    return new Ctx(plus, unpack1, unpack2, nilExt, colon, nilCon, algList,
        len, topMain("w28eDummyBuild"), topMain("w28eDummyStage"),
        topMain("w28eDummyUab"), topMain("w28eDummyUcd"), topMain("w28eDummyUef"),
        topMain("w28eDummyUgh"), topMain("w28eDummyUapp"));
  }

  /** Recursive builder sunk into its append tail. */
  private static Bind sinkEntry(Ctx cx) {
    Ident m = lid("w28eMg");
    return entry("w28eSink", m,
        new App(cx.stage(), List.of(
            new VarArg(cx.uab()), new VarArg(cx.ucd()),
            new VarArg(cx.uef()), new VarArg(m))));
  }

  /** {@code w28eBuild(x, y) = x ++ y}. */
  private static Bind buildBind(Ctx cx) {
    Ident x = lid("w28eX");
    Ident y = lid("w28eY");
    return new Bind(new Binder(cx.build(), LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, LIFTED1, false), new Binder(y, LIFTED1, false)),
            new App(cx.plus(), List.of(new VarArg(x), new VarArg(y))), LIFTED1, false));
  }

  /**
   * {@code w28eStage(x, y, tt, nn) = let h = build(x, y) in
   * case h ++ tt of { [] -> nn; (c:cs) -> len(cs, nn+1) }}.
   */
  private static Bind stageBind(Ctx cx) {
    Ident x = lid("w28eSx");
    Ident y = lid("w28eSy");
    Ident tt = lid("w28eTt");
    Ident nn = lid("w28eNn");
    Ident h = lid("w28eH");
    Ident w = lid("w28eSw");
    Ident c = lid("w28eSc");
    Ident cs = lid("w28eScs");
    Ident n1 = lid("w28eSn1");
    Bind hBind = new Bind(new Binder(h, LIFTED1, false),
        thunk(List.of(x, y), new App(cx.build(), List.of(new VarArg(x), new VarArg(y)))));
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(nn), new LitArg(intLit("1"))), INT1, null),
        new Binder(n1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(cx.len(), List.of(new VarArg(cs), new VarArg(n1))))));
    Expr body = new LetE(false, false, List.of(hBind),
        new CaseE(new App(cx.plus(), List.of(new VarArg(h), new VarArg(tt))),
            new Binder(w, LIFTED1, false), cx.algList(),
            List.of(
                new Alt("data", cx.nilCon(), null, List.of(), new App(nn, List.of())),
                new Alt("data", cx.colon(), null,
                    List.of(new Binder(c, LIFTED1, false),
                        new Binder(cs, LIFTED1, false)),
                    bump))));
    return new Bind(new Binder(cx.stage(), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, LIFTED1, false), new Binder(y, LIFTED1, false),
                new Binder(tt, LIFTED1, false), new Binder(nn, INT1, false)),
            body, INT1, false));
  }
}
