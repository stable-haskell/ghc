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
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

/**
 * Focused Slice A standalone verification: strict-suffix {@code $wspan}
 * deforestation ({@code rewrote/span-strict}) and finite-accumulator
 * {@code reverse} eagerization ({@code rewrote/finite-acc-reverse}) in
 * {@code char-builder-sink}, against the real {@code json-parse-render}
 * frontend output.
 *
 * <p>Gate 1 runs the shipped {@code default} pipeline over the real
 * {@code Jstg.Json.jstg.json}, asserting {@link JstgVerify}, byte-identical
 * {@link Writer} round-trips, and the Slice A counters. Gate 2 builds
 * synthetic entries on the real {@code Main} document exercising every new
 * shape (forcing and lazy {@code $wspan} sites, finite-accumulator
 * {@code reverse}) and checks per-rule attribution plus refusal of the lazy
 * negative. Gate 3 compiles the optimized documents with {@link Main},
 * verifies every emitted class with {@link Loader}, asserts
 * {@code $jvmDirect} workers for the real {@code Jstg.Json} module, and runs
 * end-to-end execution parity (including the terminating lazy negative).
 */
public final class Wave28ES2AJsonCbsCheck {
  private Wave28ES2AJsonCbsCheck() {}

  private static final Path FIXTURE_DIR = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render");
  private static final Path MAIN_JSON = FIXTURE_DIR.resolve("Main.jstg.json");
  private static final Path JSON_JSON = FIXTURE_DIR.resolve("Jstg.Json.jstg.json");
  private static final Path HARNESS_JSON = FIXTURE_DIR.resolve("BenchmarkHarness.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    String only = System.getProperty("s2a.only", "all");
    try {
      if (only.equals("all") || only.equals("gate1")) {
        gate1RealWorkload();
      }
      if (only.equals("all") || only.equals("gate2")) {
        gate2Synthetic();
      }
      if (only.equals("all") || only.equals("gate3")) {
        gate3CompileExec();
      }
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28ES2AJsonCbsCheck: " + passed + "/" + total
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
    check(Files.isRegularFile(JSON_JSON), "s2a.json-present");
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = runDefaultGate(JSON_JSON, ctx, "json");
    long matchedSpan = counterOf(ctx, "span-strict", true);
    long rewroteSpan = counterOf(ctx, "span-strict", false);
    long rewroteRev = counterOf(ctx, "finite-acc-reverse", false);
    System.out.println("info s2a.json span-strict matched=" + matchedSpan
        + " rewrote=" + rewroteSpan + " finite-acc-reverse rewrote=" + rewroteRev);
    // The $wspan shape engages 7 sites in Jstg.Json: parseValue's strict
    // fractional-digit site (commuted across its call-by-value List case)
    // fires, while the 6 continuations that wrap the pair lazily (Right/(,))
    // without forcing the suffix are soundly refused.
    check(matchedSpan >= 6, "s2a.json-span-matched");
    check(rewroteSpan >= 1 && rewroteSpan < matchedSpan, "s2a.json-span-strict-and-sound-refusal");
    // Jstg.Json.go's updatable (reverse acc) exit is finite and rewrites.
    check(rewroteRev >= 1, "s2a.json-finite-acc-fires");
    check(hasTopWorker(out, "cbs_rev"), "s2a.json-cbs-rev-worker");
    check(hasTopWorker(out, "cbs_spanStrict"), "s2a.json-cbs-span-worker");
    check(!hasUpdatableReverse(out), "s2a.json-no-updatable-reverse-left");
  }

  private static Doc runDefaultGate(Path json, OptCtx ctx, String tag) throws Exception {
    byte[] raw = Files.readAllBytes(json);
    Doc pre;
    try {
      pre = Reader.read(raw);
    } catch (Exception e) {
      fail("s2a." + tag + "-parse", String.valueOf(e));
      throw e;
    }
    check(pre != null && pre.bindings() != null && !pre.bindings().isEmpty(),
        "s2a." + tag + "-parse-nonempty");
    Doc out;
    try {
      out = JstgOpt.run(pre, "default", ctx);
    } catch (Exception e) {
      fail("s2a." + tag + "-default-opt", String.valueOf(e));
      throw e;
    }
    try {
      JstgVerify.verify(out);
      ok("s2a." + tag + "-verify-post-opt");
    } catch (Exception e) {
      fail("s2a." + tag + "-verify-post-opt", String.valueOf(e));
    }
    try {
      String w1 = Writer.write(out);
      check(w1 != null && w1.contains("\"version\""), "s2a." + tag + "-write");
      Doc back = Reader.read(w1.getBytes(StandardCharsets.UTF_8));
      JstgVerify.verify(back);
      ok("s2a." + tag + "-re-read-verify");
      check(back.module().equals(out.module()), "s2a." + tag + "-module-stable");
      check(Writer.write(back).equals(w1), "s2a." + tag + "-byte-idempotent");
    } catch (Exception e) {
      fail("s2a." + tag + "-roundtrip", String.valueOf(e));
    }
    return out;
  }

  private static long counterOf(OptCtx ctx, String rule, boolean matched) {
    return ctx.statsFor("char-builder-sink").counters()
        .getOrDefault((matched ? "matched/" : "rewrote/") + rule, 0L);
  }

  private static boolean hasTopWorker(Doc doc, String prefix) {
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().startsWith(prefix)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean hasUpdatableReverse(Doc doc) {
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && exprHasUpdatableReverse(c.body())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean exprHasUpdatableReverse(Expr e) {
    if (e instanceof CaseE c) {
      if (exprHasUpdatableReverse(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (exprHasUpdatableReverse(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && c.args().isEmpty()
            && "updatable".equals(c.update()) && c.body() instanceof App a
            && a.fun().name().equals("reverse")) {
          return true;
        }
        if (b.rhs() instanceof Closure c && exprHasUpdatableReverse(c.body())) {
          return true;
        }
      }
      return exprHasUpdatableReverse(l.body());
    }
    if (e instanceof ghcjvm.compiler.Jstg.TickE t) {
      return exprHasUpdatableReverse(t.body());
    }
    return false;
  }

  private static Doc mergeDicts(Doc base, Doc donor) {
    Map<String, Constructor> cons = new LinkedHashMap<>(base.constructors());
    donor.constructors().forEach(cons::putIfAbsent);
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(base.tycons());
    donor.tycons().forEach(tycons::putIfAbsent);
    Map<String, External> exts = new LinkedHashMap<>(base.externals());
    donor.externals().forEach(exts::putIfAbsent);
    List<String> reqs = new ArrayList<>(base.requires());
    for (String r : donor.requires()) {
      if (!reqs.contains(r)) {
        reqs.add(r);
      }
    }
    return new Doc(base.unit(), base.module(), List.copyOf(reqs), base.bindings(),
        Map.copyOf(cons), Map.copyOf(tycons), Map.copyOf(exts), base.iface());
  }

  // ------------------------------------------------------- Gate 2: synthetic
  private static void gate2Synthetic() throws Exception {
    Doc rawMain = Reader.read(Files.readAllBytes(MAIN_JSON));
    Doc jsonDoc = Reader.read(Files.readAllBytes(JSON_JSON));
    Doc pre = mergeDicts(rawMain, jsonDoc);
    Doc aug = buildAugmented(pre);
    try {
      JstgVerify.verify(aug);
      ok("s2a.aug-verify");
    } catch (Exception e) {
      fail("s2a.aug-verify", String.valueOf(e));
      return;
    }
    OptCtx preCtx = new OptCtx(true, 4);
    JstgOpt.runPasses(pre, List.of(JstgOpt.forName("char-builder-sink")), preCtx);
    OptCtx augCtx = new OptCtx(true, 4);
    Doc singleOut = JstgOpt.runPasses(
        aug, List.of(JstgOpt.forName("char-builder-sink")), augCtx);
    checkDelta(preCtx, augCtx, "span-strict", 2);
    checkDelta(preCtx, augCtx, "finite-acc-reverse", 1);
    try {
      JstgVerify.verify(singleOut);
      ok("s2a.single-verify");
    } catch (Exception e) {
      fail("s2a.single-verify", String.valueOf(e));
    }
    roundTrip("s2a.aug-pre", aug);
    roundTrip("s2a.aug-single", singleOut);
    check(hasTopWorker(singleOut, "cbs_spanStrict"), "s2a.single-span-worker");
    check(hasTopWorker(singleOut, "cbs_rev"), "s2a.single-rev-worker");
    // The lazy negative in isolation: infinite list, suffix unused.
    Doc lazyOnly = buildLazyOnly(pre);
    try {
      JstgVerify.verify(lazyOnly);
      ok("s2a.lazy-verify");
    } catch (Exception e) {
      fail("s2a.lazy-verify", String.valueOf(e));
      return;
    }
    OptCtx lazyCtx = new OptCtx(true, 4);
    Doc lazyOut;
    try {
      lazyOut = JstgOpt.runPasses(lazyOnly,
          List.of(JstgOpt.forName("char-builder-sink")), lazyCtx);
    } catch (Exception e) {
      fail("s2a.lazy-opt", String.valueOf(e));
      return;
    }
    long lazyDelta = lazyCtx.statsFor("char-builder-sink").counters()
        .getOrDefault("rewrote/span-strict", 0L);
    System.out.println("info s2a.lazy span-strict rewrote=" + lazyDelta);
    check(lazyDelta == 0, "s2a.lazy-negative-refused");
    try {
      JstgVerify.verify(lazyOut);
      ok("s2a.lazy-post-verify");
    } catch (Exception e) {
      fail("s2a.lazy-post-verify", String.valueOf(e));
    }
    check(Writer.write(lazyOut).contains("$wspan"), "s2a.lazy-wspan-intact");
    // Full default pipeline over the augmented doc, for Gate 3 parity.
    OptCtx defCtx = new OptCtx(true, 4);
    Doc post;
    try {
      post = JstgOpt.run(aug, "default", defCtx);
    } catch (Exception e) {
      fail("s2a.aug-default-opt", String.valueOf(e));
      return;
    }
    try {
      JstgVerify.verify(post);
      ok("s2a.aug-post-verify");
    } catch (Exception e) {
      fail("s2a.aug-post-verify", String.valueOf(e));
    }
    roundTrip("s2a.aug-post", post);
  }

  private static void checkDelta(OptCtx before, OptCtx after, String rule, long want) {
    long b = before.statsFor("char-builder-sink").counters()
        .getOrDefault("rewrote/" + rule, 0L);
    long a = after.statsFor("char-builder-sink").counters()
        .getOrDefault("rewrote/" + rule, 0L);
    System.out.println("info s2a.delta-" + rule + "=" + (a - b));
    check(a - b >= want, "s2a.delta-" + rule);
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

  private static Ident topMain(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Main");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", "Main", "v", name, null, -1);
  }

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
    throw new IllegalStateException("s2a harvest: no external " + name + "/" + arity);
  }

  private static Constructor findCon(Doc doc, String name, int fields) {
    for (Constructor c : doc.constructors().values()) {
      if (c.id().name().equals(name) && c.fieldReps() != null
          && c.fieldReps().size() == fields) {
        return c;
      }
    }
    throw new IllegalStateException("s2a harvest: no constructor " + name);
  }

  private static Ident findTycon(Doc doc, String name) {
    for (TyConEntry t : doc.tycons().values()) {
      if (t.id().name().equals(name)) {
        return t.id();
      }
    }
    throw new IllegalStateException("s2a harvest: no tycon " + name);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit charLit(int cp) {
    return new Lit("char", null, Integer.toString(cp), null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Closure thunk(List<Ident> free, Expr body) {
    return new Closure("updatable", "none", free, List.of(), body, LIFTED1, false);
  }

  private record Ctx(Ident wspan, Ident reverse, Ident nilExt, Ident colon,
      Ident nilCon, Ident trueCon, Ident falseCon, Ident charU, Ident intBox,
      Ident hashHash, Ident charTy, AltType algList, AltType algBool, Ident len,
      Ident predTrue, Ident predFalse, Ident infF, Ident revGo, Ident uab,
      Ident uabc, Ident ua) {}

  private static Ident findUnboxedPairCon(Doc doc) {
    for (Constructor c : doc.constructors().values()) {
      if ("(#,#)".equals(c.id().name())) {
        return c.id();
      }
    }
    throw new IllegalStateException("s2a harvest: no constructor (#,#)");
  }

  private static Doc buildAugmented(Doc pre) {
    Ident wspan = findExt(pre, "$wspan", 2).id();
    Ident reverse = findExt(pre, "reverse", 1).id();
    Ident nilExt = findExt(pre, "[]", 0).id();
    Ident colon = findCon(pre, ":", 2).id();
    Ident nilCon = findCon(pre, "[]", 0).id();
    Ident trueCon = findCon(pre, "True", 0).id();
    Ident falseCon = findCon(pre, "False", 0).id();
    Ident charU = findCon(pre, "C#", 1).id();
    Ident intBox = findCon(pre, "I#", 1).id();
    Ident hashHash = findUnboxedPairCon(pre);
    Ident listTy = findTycon(pre, "List");
    Ident boolTy = findTycon(pre, "Bool");
    Ident charTy = findTycon(pre, "Char");
    AltType algList = new AltType("alg", 0, listTy, null);
    AltType algBool = new AltType("alg", 0, boolTy, null);
    Ctx cx = new Ctx(wspan, reverse, nilExt, colon, nilCon, trueCon, falseCon,
        charU, intBox, hashHash, charTy, algList, algBool, topMain("s2aLen"),
        topMain("s2aPredTrue"), topMain("s2aPredFalse"), topMain("s2aInfF"),
        topMain("s2aRevGo"), topMain("s2aUab"), topMain("s2aUabc"), topMain("s2aUa"));
    List<Item> items = new ArrayList<>(pre.bindings());
    items.add(new StringItem(
        new Binder(topMain("s2aSab"), List.of(Rep.ADDR), true), "ab".getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(
        new Binder(topMain("s2aSabc"), List.of(Rep.ADDR), true), "abc".getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(
        new Binder(topMain("s2aSa"), List.of(Rep.ADDR), true), "a".getBytes(StandardCharsets.UTF_8)));
    Ident unpack1 = findExt(pre, "unpackCString#", 1).id();
    items.add(new BindGroup(false, List.of(
        unpackBind(cx.uab(), topMain("s2aSab"), unpack1),
        unpackBind(cx.uabc(), topMain("s2aSabc"), unpack1),
        unpackBind(cx.ua(), topMain("s2aSa"), unpack1),
        new Bind(topBinder("s2aPredTrue", LIFTED1),
            new Closure("reentrant", "none", List.of(),
                List.of(localBinder("s2aPx", LIFTED1)),
                new ConE(trueCon, List.of(), List.of()), LIFTED1, false)),
        new Bind(topBinder("s2aPredFalse", LIFTED1),
            new Closure("reentrant", "none", List.of(),
                List.of(localBinder("s2aNx", LIFTED1)),
                new ConE(falseCon, List.of(), List.of()), LIFTED1, false)),
        lenBind(cx))));
    items.add(new BindGroup(true, List.of(infFBind(cx))));
    items.add(new BindGroup(false, List.of(revGoBind(cx))));
    items.add(new BindGroup(false, List.of(
        spanPosEntry(cx, true), spanPosEntry(cx, false), spanLazyEntry(cx), revEntry(cx))));
    return new Doc(pre.unit(), pre.module(), pre.requires(), List.copyOf(items),
        pre.constructors(), pre.tycons(), pre.externals(), pre.iface());
  }

  private static Doc buildLazyOnly(Doc pre) {
    Ident wspan = findExt(pre, "$wspan", 2).id();
    Ident nilExt = findExt(pre, "[]", 0).id();
    Ident colon = findCon(pre, ":", 2).id();
    Ident nilCon = findCon(pre, "[]", 0).id();
    Ident trueCon = findCon(pre, "True", 0).id();
    Ident charU = findCon(pre, "C#", 1).id();
    Ident hashHash = findUnboxedPairCon(pre);
    Ident unpack1 = findExt(pre, "unpackCString#", 1).id();
    Ident listTy = findTycon(pre, "List");
    Ident charTy = findTycon(pre, "Char");
    AltType algList = new AltType("alg", 0, listTy, null);
    Ctx cx = new Ctx(wspan, null, nilExt, colon, nilCon, trueCon, null,
        charU, null, hashHash, charTy, algList, null, topMain("s2aLen"),
        topMain("s2aPredTrue"), null, topMain("s2aInfF"), null, null, null,
        topMain("s2aUa"));
    List<Item> items = new ArrayList<>();
    items.add(new StringItem(
        new Binder(topMain("s2aSa"), List.of(Rep.ADDR), true), "a".getBytes(StandardCharsets.UTF_8)));
    items.add(new BindGroup(false, List.of(
        unpackBind(cx.ua(), topMain("s2aSa"), unpack1),
        new Bind(topBinder("s2aPredTrue", LIFTED1),
            new Closure("reentrant", "none", List.of(),
                List.of(localBinder("s2aPx", LIFTED1)),
                new ConE(trueCon, List.of(), List.of()), LIFTED1, false)),
        lenBind(cx))));
    items.add(new BindGroup(true, List.of(infFBind(cx))));
    items.add(new BindGroup(false, List.of(spanLazyEntry(cx))));
    return new Doc(pre.unit(), pre.module(), pre.requires(), List.copyOf(items),
        pre.constructors(), pre.tycons(), pre.externals(), pre.iface());
  }

  private static Bind unpackBind(Ident name, Ident str, Ident unpack1) {
    return new Bind(new Binder(name, LIFTED1, true),
        new Closure("updatable", "caf", List.of(), List.of(),
            new App(unpack1, List.of(new VarArg(str))), LIFTED1, false));
  }

  /** {@code s2aLen(xs, acc) = case xs of { [] -> acc; (c:cs) -> len(cs, acc+1) }}. */
  private static Bind lenBind(Ctx cx) {
    Ident xs = lid("s2aXs");
    Ident acc = lid("s2aAcc");
    Ident w = lid("s2aW");
    Ident c = lid("s2aC");
    Ident cs = lid("s2aCs");
    Ident n1 = lid("s2aN1");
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

  /** {@code s2aInfF(c) = c : s2aInfF(c)}: the infinite negative-test spine. */
  private static Bind infFBind(Ctx cx) {
    Ident c = lid("s2aIc");
    Ident w = lid("s2aIw");
    Ident tl = lid("s2aIt");
    // case c of _ -> c : infF(c); the tail thunk keeps the spine lazy.
    Expr loop = new CaseE(new App(c, List.of()),
        new Binder(w, LIFTED1, false), cx.algList(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(tl, LIFTED1, false),
                    thunk(List.of(c), new App(cx.infF(), List.of(new VarArg(c)))))),
                new ConE(cx.colon(), List.of(new VarArg(c), new VarArg(tl)), List.of())))));
    return new Bind(new Binder(cx.infF(), LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(c, LIFTED1, false)), loop, LIFTED1, false));
  }

  /** Outer $wspan case mirroring the frontend shape (multi/2 altType, (#,#) alt). */
  private static CaseE wspanCase(Ctx cx, Ident w, Ident ys, Ident zs, Expr scrut, Expr rhs) {
    return new CaseE(scrut, new Binder(w, List.of(Rep.LIFTED, Rep.LIFTED), false),
        new AltType("multi", 2, null, null),
        List.of(new Alt("data", cx.hashHash(), null, List.of(
            new Binder(ys, LIFTED1, false), new Binder(zs, LIFTED1, false)), rhs)));
  }

  /**
   * Forcing {@code $wspan} site: {@code case ($wspan pred u) of (# ys, zs #)
   * -> case zs of [] -> len(ys, m); (z:zt) -> len(zs, m)}.
   */
  private static Bind spanPosEntry(Ctx cx, boolean useTrue) {
    Ident m = useTrue ? lid("s2aPm") : lid("s2aQm");
    Ident w = useTrue ? lid("s2aPw") : lid("s2aQw");
    Ident ys = useTrue ? lid("s2aPys") : lid("s2aQys");
    Ident zs = useTrue ? lid("s2aPzs") : lid("s2aQzs");
    Ident zw = useTrue ? lid("s2aPzw") : lid("s2aQzw");
    Ident z = useTrue ? lid("s2aPz") : lid("s2aQz");
    Ident zt = useTrue ? lid("s2aPzt") : lid("s2aQzt");
    Ident pred = useTrue ? cx.predTrue() : cx.predFalse();
    Expr inner = new CaseE(new App(zs, List.of()),
        new Binder(zw, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(),
                new App(cx.len(), List.of(new VarArg(ys), new VarArg(m)))),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(z, LIFTED1, false),
                    new Binder(zt, LIFTED1, false)),
                new App(cx.len(), List.of(new VarArg(zs), new VarArg(m))))));
    Expr outer = wspanCase(cx, w, ys, zs,
        new App(cx.wspan(), List.of(new VarArg(pred), new VarArg(cx.uab()))), inner);
    String name = useTrue ? "s2aSpanStrictPos" : "s2aSpanStrictPosF";
    return entry(name, m, outer);
  }

  /**
   * Lazy negative: infinite spine, suffix unused.
   * {@code case ($wspan predTrue inf) of (# ys, zs #) -> case ys of ...
   * second element's ord}. Must terminate and must NOT rewrite.
   */
  private static Bind spanLazyEntry(Ctx cx) {
    Ident m = lid("s2aNm");
    Ident w = lid("s2aNw");
    Ident ys = lid("s2aNys");
    Ident zs = lid("s2aNzs");
    Ident w2 = lid("s2aNw2");
    Ident a = lid("s2aNa");
    Ident as = lid("s2aNas");
    Ident w3 = lid("s2aNw3");
    Ident b = lid("s2aNb");
    Ident bs = lid("s2aNbs");
    Ident cw = lid("s2aNcw");
    Ident ch = lid("s2aNch");
    Ident ow = lid("s2aNow");
    Ident inf = lid("s2aNinf");
    Ident uaw = lid("s2aNuaw");
    Ident c0 = lid("s2aNc0");
    Ident ct0 = lid("s2aNct0");
    Expr ord = new CaseE(
        new OpE(primop("ord#"), List.of(new VarArg(ch)), List.of(Rep.INT), null),
        new Binder(ow, List.of(Rep.INT), false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(ow, List.of()))));
    Expr unbox = new CaseE(new App(b, List.of()),
        new Binder(cw, LIFTED1, false), charAlgTy(cx),
        List.of(
            new Alt("data", cx.charU(), null,
                List.of(new Binder(ch, List.of(Rep.WORD), false)), ord),
            new Alt("default", null, null, List.of(), new App(m, List.of()))));
    Expr second = new CaseE(new App(as, List.of()),
        new Binder(w3, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.colon(), null,
                List.of(new Binder(b, LIFTED1, false),
                    new Binder(bs, LIFTED1, false)),
                unbox),
            new Alt("default", null, null, List.of(), new App(m, List.of()))));
    Expr first = new CaseE(new App(ys, List.of()),
        new Binder(w2, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.colon(), null,
                List.of(new Binder(a, LIFTED1, false),
                    new Binder(as, LIFTED1, false)),
                second),
            new Alt("default", null, null, List.of(), new App(m, List.of()))));
    Expr outer = wspanCase(cx, w, ys, zs,
        new App(cx.wspan(), List.of(new VarArg(cx.predTrue()), new VarArg(inf))),
        first);
    Expr letInf = new LetE(false, false,
        List.of(new Bind(new Binder(inf, LIFTED1, false),
            new Closure("updatable", "current", List.of(c0),
                List.of(),
                new App(cx.infF(), List.of(new VarArg(c0))),
                LIFTED1, false))),
        outer);
    Expr body = new CaseE(new App(cx.ua(), List.of()),
        new Binder(uaw, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.colon(), null,
                List.of(new Binder(c0, LIFTED1, false),
                    new Binder(ct0, LIFTED1, false)),
                letInf),
            new Alt("default", null, null, List.of(), new App(m, List.of()))));
    return entry("s2aSpanLazyNeg", m, body);
  }

  private static AltType charAlgTy(Ctx cx) {
    return new AltType("alg", 0, charTyconOf(cx), null);
  }

  private static Ident charTyconOf(Ctx cx) {
    return cx.charU();
  }

  /**
   * Finite-accumulator reversal:
   * {@code s2aRevGo(ds, acc, base) = case ds of [] -> let t = updatable
   * (reverse acc) in len(t, base); (d:dr) -> s2aRevGo(dr, d:acc, base)}.
   */
  private static Bind revGoBind(Ctx cx) {
    Ident ds = lid("s2aRds");
    Ident acc = lid("s2aRacc");
    Ident base = lid("s2aRbase");
    Ident w = lid("s2aRw");
    Ident d = lid("s2aRd");
    Ident dr = lid("s2aRdr");
    Ident t = lid("s2aRt");
    Ident acc2 = lid("s2aRacc2");
    Expr exit = new LetE(false, false,
        List.of(new Bind(new Binder(t, LIFTED1, false),
            new Closure("updatable", "current", List.of(acc), List.of(),
                new App(cx.reverse(), List.of(new VarArg(acc))), LIFTED1, false))),
        new App(cx.len(), List.of(new VarArg(t), new VarArg(base))));
    Expr step = new LetE(false, false,
        List.of(new Bind(new Binder(acc2, LIFTED1, false),
            new ConRhs("current", cx.colon(),
                List.of(new VarArg(d), new VarArg(acc)), List.of()))),
        new App(cx.revGo(), List.of(new VarArg(dr), new VarArg(acc2), new VarArg(base))));
    Expr body = new CaseE(new App(ds, List.of()),
        new Binder(w, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(), exit),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(d, LIFTED1, false),
                    new Binder(dr, LIFTED1, false)),
                step)));
    return new Bind(new Binder(cx.revGo(), LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(ds, LIFTED1, false),
                new Binder(acc, LIFTED1, false),
                new Binder(base, INT1, false)),
            body, INT1, false));
  }

  private static Bind revEntry(Ctx cx) {
    Ident m = lid("s2aRm");
    return entry("s2aRevAcc", m,
        new App(cx.revGo(), List.of(new VarArg(cx.uabc()),
            new VarArg(cx.nilExt()), new VarArg(m))));
  }

  private static Bind entry(String name, Ident m, Expr body) {
    return new Bind(topBinder(name, INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(m, INT1, false)), body, INT1, false));
  }

  // ------------------------------------------------- Gate 3: compile + run
  private static final Path BOOT_DOCS = firstExisting(
      Paths.get("../../.build/boot-archive/docs"), Paths.get(".build/boot-archive/docs"));
  private static final Path CLOSURE_DOCS = firstExisting(
      Paths.get("../../.build/testsuite-closure"), Paths.get(".build/testsuite-closure"));
  private static final Path BOOT_ARCHIVE = firstExisting(
      Paths.get("../../.build/boot-archive/boot-archive.jar"),
      Paths.get(".build/boot-archive/boot-archive.jar"));

  private static Path firstExisting(Path... candidates) {
    for (Path c : candidates) {
      if (Files.exists(c)) {
        return c;
      }
    }
    return candidates[candidates.length - 1];
  }

  private static final class BenchHandle {
    final Linker linker;
    final Info info;

    BenchHandle(Linker linker, Info info) {
      this.linker = linker;
      this.info = info;
    }
  }

  private record Info(ghcjvm.rts.Info info) {}

  private static void gate3CompileExec() throws Exception {
    check(Files.isDirectory(BOOT_DOCS), "s2a.boot-docs-present");
    check(Files.isRegularFile(BOOT_ARCHIVE), "s2a.boot-archive-present");
    check(Files.isRegularFile(HARNESS_JSON), "s2a.harness-present");
    Doc rawMain = Reader.read(Files.readAllBytes(MAIN_JSON));
    Doc jsonPre = Reader.read(Files.readAllBytes(JSON_JSON));
    Doc mainPre = mergeDicts(rawMain, jsonPre);
    Doc harnessPre = Reader.read(Files.readAllBytes(HARNESS_JSON));
    Doc mainAug = buildAugmented(mainPre);
    OptCtx defMain = new OptCtx(true, 4);
    Doc mainPost = JstgOpt.run(mainAug, "default", defMain);
    OptCtx defJson = new OptCtx(true, 4);
    Doc jsonPost = JstgOpt.run(jsonPre, "default", defJson);
    OptCtx defHarness = new OptCtx(true, 4);
    Doc harnessPost = JstgOpt.run(harnessPre, "default", defHarness);
    JstgVerify.verify(mainPost);
    ok("s2a.gate3-post-verify");
    JstgVerify.verify(jsonPost);
    ok("s2a.gate3-json-verify");
    check(counterOf(defJson, "finite-acc-reverse", false) >= 1,
        "s2a.gate3-json-finite-acc");
    Path work = Files.createTempDirectory("s2a-");
    Path mainPreJson = work.resolve("Main.pre.jstg.json");
    Path mainPostJson = work.resolve("Main.post.jstg.json");
    Path jsonPreJson = work.resolve("Jstg.Json.pre.jstg.json");
    Path jsonPostJson = work.resolve("Jstg.Json.post.jstg.json");
    Path harnessJson = work.resolve("BenchmarkHarness.jstg.json");
    Files.writeString(mainPreJson, Writer.write(mainAug));
    Files.writeString(mainPostJson, Writer.write(mainPost));
    Files.writeString(jsonPreJson, Writer.write(jsonPre));
    Files.writeString(jsonPostJson, Writer.write(jsonPost));
    Files.writeString(harnessJson, Writer.write(harnessPost));
    Path preRaw = work.resolve("pre.raw.jar");
    Path postRaw = work.resolve("post.raw.jar");
    compileWithMain(preRaw, List.of(BOOT_DOCS),
        List.of(mainPreJson, jsonPreJson, harnessJson));
    compileWithMain(postRaw, List.of(BOOT_DOCS),
        List.of(mainPostJson, jsonPostJson, harnessJson));
    verifyAllClasses(preRaw, "pre");
    verifyAllClasses(postRaw, "post");
    int preDirect = countJvmDirect(postRaw, false);
    int postDirect = countJvmDirect(postRaw, true);
    System.out.println("info s2a.post-jar jvmDirect(json)=" + postDirect);
    check(postDirect >= 1, "s2a.post-json-jvmDirect");
    check(countWorkerMethods(postRaw, "cbs_rev") >= 1, "s2a.post-cbs-rev-emitted");
    check(countWorkerMethods(postRaw, "cbs_spanStrict") >= 1, "s2a.post-cbs-span-emitted");
    Path preJar = work.resolve("pre.jar");
    Path postJar = work.resolve("post.jar");
    mergeProgramJar(preJar, preRaw, BOOT_ARCHIVE);
    mergeProgramJar(postJar, postRaw, BOOT_ARCHIVE);
    byte[] preBytes = Files.readAllBytes(preJar);
    byte[] postBytes = Files.readAllBytes(postJar);
    execParity(preBytes, postBytes, "s2aSpanStrictPos", 0, 2);
    execParity(preBytes, postBytes, "s2aSpanStrictPos", 5, 7);
    execParity(preBytes, postBytes, "s2aSpanStrictPosF", 0, 2);
    execParity(preBytes, postBytes, "s2aSpanStrictPosF", 7, 9);
    execParity(preBytes, postBytes, "s2aRevAcc", 0, 3);
    execParity(preBytes, postBytes, "s2aRevAcc", 10, 13);
    // Lazy negative: must terminate with the same answer on both jars, and
    // the post jar still calls the lazy $wspan (no strict rewrite).
    long negPre = runEntryBounded(prepareBench(preBytes, "s2aSpanLazyNeg"), 0);
    long negPost = runEntryBounded(prepareBench(postBytes, "s2aSpanLazyNeg"), 0);
    System.out.println("info s2a.lazy-neg pre=" + negPre + " post=" + negPost);
    check(negPre == 97 && negPost == 97, "s2a.lazy-neg-exec");
    check(Writer.write(mainPost).contains("$wspan"), "s2a.lazy-wspan-intact-post");
  }

  private static void verifyAllClasses(Path jar, String tag) throws Exception {
    int n = 0;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory() || !e.getName().endsWith(".class")) {
          continue;
        }
        byte[] bytes;
        try (var in = jf.getInputStream(e)) {
          bytes = in.readAllBytes();
        }
        String internal = e.getName().substring(0, e.getName().length() - 6);
        try {
          new Loader(Map.of(internal, bytes)).verify(internal, internal);
        } catch (Loader.Rejected r) {
          fail("s2a." + tag + "-verify-" + internal, String.valueOf(r));
          continue;
        }
        n++;
      }
    }
    System.out.println("info s2a." + tag + "-classes-verified=" + n);
    check(n > 0, "s2a." + tag + "-classes-nonempty");
  }

  private static int countJvmDirect(Path jar, boolean jsonOnly) throws Exception {
    int n = 0;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory() || !e.getName().endsWith(".class")) {
          continue;
        }
        if (jsonOnly && !e.getName().contains("Json")) {
          continue;
        }
        byte[] bytes;
        try (var in = jf.getInputStream(e)) {
          bytes = in.readAllBytes();
        }
        var cm = java.lang.classfile.ClassFile.of().parse(bytes);
        for (var m : cm.methods()) {
          if (m.methodName().stringValue().contains("$jvmDirect")) {
            n++;
          }
        }
      }
    }
    return n;
  }

  private static int countWorkerMethods(Path jar, String infix) throws Exception {
    int n = 0;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        if (e.getName().endsWith(".link.json")) {
          String txt;
          try (var in = jf.getInputStream(e)) {
            txt = new String(in.readAllBytes(), StandardCharsets.UTF_8);
          }
          if (txt.contains(infix)) {
            System.out.println("info s2a.worker-link " + e.getName() + " contains " + infix);
            n++;
          }
          continue;
        }
        if (!e.getName().endsWith(".class")) {
          continue;
        }
        byte[] bytes;
        try (var in = jf.getInputStream(e)) {
          bytes = in.readAllBytes();
        }
        var cm = java.lang.classfile.ClassFile.of().parse(bytes);
        for (var m : cm.methods()) {
          if (m.methodName().stringValue().contains(infix)) {
            System.out.println("info s2a.worker-method " + e.getName() + "#"
                + m.methodName().stringValue());
            n++;
          }
        }
      }
    }
    return n;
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
    check(status == 0, "s2a.main-compile-" + outJar.getFileName());
  }

  private static void mergeProgramJar(Path out, Path raw, Path boot) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(boot, raw)) {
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
    check(Files.isRegularFile(out) && Files.size(out) > 0, "s2a.program-jar-merged");
  }

  private static void execParity(byte[] preBytes, byte[] postBytes, String entry,
      long arg, long want) {
    long preOut;
    long postOut;
    try {
      preOut = runEntryBounded(prepareBench(preBytes, entry), arg);
    } catch (Throwable t) {
      fail("s2a.exec-pre-" + entry, String.valueOf(t));
      return;
    }
    try {
      postOut = runEntryBounded(prepareBench(postBytes, entry), arg);
    } catch (Throwable t) {
      fail("s2a.exec-post-" + entry, String.valueOf(t));
      return;
    }
    System.out.println("info s2a.exec-" + entry + "-" + arg
        + " pre=" + preOut + " post=" + postOut);
    check(preOut == want && postOut == want, "s2a.exec-" + entry + "-" + arg);
  }

  private static long runEntryBounded(BenchHandle h, long n) throws Exception {
    var pool = Executors.newSingleThreadExecutor();
    try {
      Future<Long> f = pool.submit(() -> runEntry(h, n));
      return f.get(120, TimeUnit.SECONDS);
    } catch (java.util.concurrent.TimeoutException t) {
      throw new IllegalStateException("entry timed out (diverged?)", t);
    } finally {
      pool.shutdownNow();
    }
  }

  private static long runEntry(BenchHandle h, long n) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.next = h.info.info();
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
    ghcjvm.rts.Info info = linker.link("Main", entry, 1, List.of("int"), List.of("int"));
    return new BenchHandle(linker, new Info(info));
  }
}
