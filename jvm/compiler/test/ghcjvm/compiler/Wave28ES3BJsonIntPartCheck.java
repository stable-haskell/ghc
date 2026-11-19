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
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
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
import java.lang.management.ManagementFactory;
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
 * Wave 28E Stage-3B standalone verification: call-site strict specialization of
 * {@code Either err ([Char], [Char])} digit-span helpers
 * ({@code rewrote/either-pair-span-strict}), single-use join inlining
 * ({@code rewrote/join-inline}), dead-nil let elimination
 * ({@code rewrote/dead-nil-let}), and {@code intPart ++ []} cleanup
 * ({@code rewrote/append-nil-right}) in {@code char-builder-sink} on the real
 * {@code json-parse-render} ({@code Jstg.Json} + {@code Main}) frontend IR.
 */
public final class Wave28ES3BJsonIntPartCheck {
  private Wave28ES3BJsonIntPartCheck() {}

  private static final Path FIXTURE_DIR = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render");
  private static final Path MAIN_JSON = FIXTURE_DIR.resolve("Main.jstg.json");
  private static final Path JSON_JSON = FIXTURE_DIR.resolve("Jstg.Json.jstg.json");
  private static final Path HARNESS_JSON = FIXTURE_DIR.resolve("BenchmarkHarness.jstg.json");

  private static final Path BOOT_DOCS = firstExisting(
      Paths.get("../../.build/boot-archive/docs"), Paths.get(".build/boot-archive/docs"));
  private static final Path BOOT_ARCHIVE = firstExisting(
      Paths.get("../../.build/boot-archive/boot-archive.jar"),
      Paths.get(".build/boot-archive/boot-archive.jar"));

  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);
  private static final List<Rep> INT1 = List.of(Rep.INT);

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1RealJsonWorkload();
      gate2CompileVerifyExecAndLazyNegative();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28ES3BJsonIntPartCheck: " + passed + "/" + total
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

  private static Path firstExisting(Path... candidates) {
    for (Path c : candidates) {
      if (Files.exists(c)) {
        return c;
      }
    }
    return candidates[candidates.length - 1];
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

  private static long counter(OptCtx ctx, String key) {
    return ctx.statsFor("char-builder-sink").counters().getOrDefault(key, 0L);
  }

  // ------------------------------------------------ Gate 1: real Jstg.Json IR
  private static void gate1RealJsonWorkload() throws Exception {
    check(Files.isRegularFile(JSON_JSON), "s3b.json-fixture-present");
    check(Files.isRegularFile(MAIN_JSON), "s3b.main-fixture-present");
    Doc pre = Reader.read(Files.readAllBytes(JSON_JSON));
    JstgVerify.verify(pre);
    ok("s3b.json-pre-verify");

    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    ok("s3b.json-post-verify");

    String w1 = Writer.write(post);
    Doc reread = Reader.read(w1.getBytes(StandardCharsets.UTF_8));
    JstgVerify.verify(reread);
    check(Writer.write(reread).equals(w1), "s3b.json-writer-idempotent");

    long eitherSpan = counter(ctx, "rewrote/either-pair-span-strict");
    long appendNilR = counter(ctx, "rewrote/append-nil-right");
    long joinInline = counter(ctx, "rewrote/join-inline");
    long deadNilLet = counter(ctx, "rewrote/dead-nil-let");
    long fwdInline = counter(ctx, "rewrote/forwarder-inline");
    System.out.println("info s3b.json counters either-pair-span-strict=" + eitherSpan
        + " append-nil-right=" + appendNilR
        + " join-inline=" + joinInline
        + " dead-nil-let=" + deadNilLet
        + " forwarder-inline=" + fwdInline);

    check(eitherSpan >= 2, "s3b.json-either-pair-span-strict-ge2");
    check(appendNilR >= 8, "s3b.json-append-nil-right-ge8");
    check(joinInline >= 1, "s3b.json-join-inline-ge1");
    check(deadNilLet >= 2, "s3b.json-dead-nil-let-ge2");
    check(fwdInline >= 1, "s3b.json-forwarder-inline-ge1");

    // Strict clone emitted and free of $wspan / 0-arg thunks; original
    // parseIntPart and $sparseIntPart preserved untouched for lazy callers.
    Bind strictClone = findTopByPrefix(post, "cbs_strictEitherSpan_");
    check(strictClone != null, "s3b.json-strict-clone-present");
    if (strictClone != null && strictClone.rhs() instanceof Closure cl) {
      String cloneJson = Writer.write(new Doc(
          post.unit(), post.module(), List.of(),
          List.of(new BindGroup(true, List.of(strictClone))),
          Map.of(), Map.of(), Map.of(), post.iface()));
      check(!cloneJson.contains("\"$wspan\""), "s3b.strict-clone-no-wspan");
      check(!hasZeroArgClosure(cl.body()), "s3b.strict-clone-zero-thunks");
    }
    check(findTopByExact(post, "parseIntPart") != null, "s3b.orig-parseIntPart-preserved");
    check(findTopByExact(post, "$sparseIntPart") != null, "s3b.orig-sparseIntPart-preserved");
  }

  private static Bind findTopByPrefix(Doc doc, String prefix) {
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().startsWith(prefix)) {
            return b;
          }
        }
      }
    }
    return null;
  }

  private static Bind findTopByExact(Doc doc, String name) {
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (name.equals(b.binder().id().name())) {
            return b;
          }
        }
      }
    }
    return null;
  }

  private static boolean hasZeroArgClosure(Expr e) {
    if (e instanceof CaseE c) {
      if (hasZeroArgClosure(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasZeroArgClosure(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          if (cl.args().isEmpty() || hasZeroArgClosure(cl.body())) {
            return true;
          }
        }
      }
      return hasZeroArgClosure(l.body());
    }
    if (e instanceof ghcjvm.compiler.Jstg.TickE t) {
      return hasZeroArgClosure(t.body());
    }
    return false;
  }

  // -------------- Gate 2: compile, Loader.verify, parity, alloc, lazy negative
  private static void gate2CompileVerifyExecAndLazyNegative() throws Exception {
    check(Files.isDirectory(BOOT_DOCS), "s3b.boot-docs-present");
    check(Files.isRegularFile(BOOT_ARCHIVE), "s3b.boot-archive-present");
    check(Files.isRegularFile(HARNESS_JSON), "s3b.harness-present");

    Doc rawMain = Reader.read(Files.readAllBytes(MAIN_JSON));
    Doc jsonPre = Reader.read(Files.readAllBytes(JSON_JSON));
    Doc harnessPre = Reader.read(Files.readAllBytes(HARNESS_JSON));

    Doc mainAug = buildAugmentedMain(mergeDicts(rawMain, jsonPre));
    Doc jsonAug = buildAugmentedJson(jsonPre);
    JstgVerify.verify(mainAug);
    JstgVerify.verify(jsonAug);
    ok("s3b.main-aug-verify");

    OptCtx mainCtx = new OptCtx(true, 4);
    Doc mainPost = JstgOpt.run(mainAug, "default", mainCtx);
    OptCtx jsonCtx = new OptCtx(true, 4);
    Doc jsonPost = JstgOpt.run(jsonAug, "default", jsonCtx);
    // Lazy negative site in jsonAug matches either-pair-span-strict (+1 match)
    // and is soundly refused because suffix zs is not demanded strictly.
    long jsonMatched = counter(jsonCtx, "matched/either-pair-span-strict");
    long jsonRewrote = counter(jsonCtx, "rewrote/either-pair-span-strict");
    System.out.println("info s3b.jsonAug either-pair matched=" + jsonMatched
        + " rewrote=" + jsonRewrote);
    check(jsonMatched > jsonRewrote, "s3b.lazy-site-matched-and-refused");
    OptCtx harnessCtx = new OptCtx(true, 4);
    Doc harnessPost = JstgOpt.run(harnessPre, "default", harnessCtx);
    JstgVerify.verify(mainPost);
    JstgVerify.verify(jsonPost);
    ok("s3b.post-docs-verify");

    Path work = Files.createTempDirectory("s3b-");
    Path mainPreP = work.resolve("Main.pre.jstg.json");
    Path mainPostP = work.resolve("Main.post.jstg.json");
    Path jsonPreP = work.resolve("Jstg.Json.pre.jstg.json");
    Path jsonPostP = work.resolve("Jstg.Json.post.jstg.json");
    Path harnessP = work.resolve("BenchmarkHarness.jstg.json");
    Files.writeString(mainPreP, Writer.write(mainAug));
    Files.writeString(mainPostP, Writer.write(mainPost));
    Files.writeString(jsonPreP, Writer.write(jsonAug));
    Files.writeString(jsonPostP, Writer.write(jsonPost));
    Files.writeString(harnessP, Writer.write(harnessPost));

    Path preRaw = work.resolve("pre.raw.jar");
    Path postRaw = work.resolve("post.raw.jar");
    compileWithMain(preRaw, List.of(BOOT_DOCS), List.of(mainPreP, jsonPreP, harnessP));
    compileWithMain(postRaw, List.of(BOOT_DOCS), List.of(mainPostP, jsonPostP, harnessP));
    verifyAllClasses(preRaw, "pre");
    verifyAllClasses(postRaw, "post");

    Path preJar = work.resolve("pre.jar");
    Path postJar = work.resolve("post.jar");
    mergeProgramJar(preJar, preRaw, BOOT_ARCHIVE);
    mergeProgramJar(postJar, postRaw, BOOT_ARCHIVE);
    byte[] preBytes = Files.readAllBytes(preJar);
    byte[] postBytes = Files.readAllBytes(postJar);

    // 1. Real parseJson + renderJSON parity over positive/zero/negative/float
    //    numbers, arrays, objects, booleans, null, and malformed '-' / '01'.
    long preValid = runEntryBounded(prepareBench(preBytes, "Main", "s3bParseRenderValid"), 0);
    long postValid = runEntryBounded(prepareBench(postBytes, "Main", "s3bParseRenderValid"), 0);
    System.out.println("info s3b.valid-len pre=" + preValid + " post=" + postValid);
    check(preValid > 40 && preValid == postValid, "s3b.parse-render-valid-parity");

    long preBadDash = runEntryBounded(prepareBench(preBytes, "Main", "s3bParseBadDash"), 0);
    long postBadDash = runEntryBounded(prepareBench(postBytes, "Main", "s3bParseBadDash"), 0);
    check(preBadDash == -1 && postBadDash == -1, "s3b.parse-bad-dash-left");

    // 2. Lazy negative: calling Jstg.Json.parseIntPart on an infinite
    //    digit stream ('7' : infDigits) while inspecting ONLY Right (ys, _) ->
    //    head char of ys MUST terminate with '7' (55) on both pre and post!
    long preLazy = runEntryBounded(prepareBench(preBytes, "Jstg.Json", "s3bLazyIntPartInf"), 0);
    long postLazy = runEntryBounded(prepareBench(postBytes, "Jstg.Json", "s3bLazyIntPartInf"), 0);
    System.out.println("info s3b.lazy-inf pre=" + preLazy + " post=" + postLazy);
    check(preLazy == 55 && postLazy == 55, "s3b.lazy-parseIntPart-inf-terminates");

    // 3. Repeated number-heavy parseJson loop allocation reduction.
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    mx.setThreadAllocatedMemoryEnabled(true);
    BenchHandle preLoop = prepareBench(preBytes, "Main", "s3bParseNumLoop");
    BenchHandle postLoop = prepareBench(postBytes, "Main", "s3bParseNumLoop");
    long preLoopVal = runEntryBounded(preLoop, 200);
    long postLoopVal = runEntryBounded(postLoop, 200);
    check(preLoopVal == postLoopVal && postLoopVal > 0, "s3b.num-loop-parity");

    long tid = Thread.currentThread().threadId();
    long b0 = mx.getThreadAllocatedBytes(tid);
    runEntry(preLoop, 200);
    long b1 = mx.getThreadAllocatedBytes(tid);
    runEntry(postLoop, 200);
    long b2 = mx.getThreadAllocatedBytes(tid);
    long preAlloc = b1 - b0;
    long postAlloc = b2 - b1;
    System.out.println("info s3b.num-loop-alloc pre=" + preAlloc + " post=" + postAlloc);
    check(preAlloc > 0 && postAlloc < preAlloc, "s3b.num-loop-alloc-reduced");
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

  private static Ident topMain(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Main");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", "Main", "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Constructor findCon(Doc doc, String name, int fields) {
    for (Constructor c : doc.constructors().values()) {
      if (c.id().name().equals(name) && c.fieldReps() != null
          && c.fieldReps().size() == fields) {
        return c;
      }
    }
    throw new IllegalStateException("s3b: missing constructor " + name + "/" + fields);
  }

  private static Ident findTycon(Doc doc, String name) {
    for (TyConEntry t : doc.tycons().values()) {
      if (t.id().name().equals(name)) {
        return t.id();
      }
    }
    throw new IllegalStateException("s3b: missing tycon " + name);
  }

  private static External findExt(Doc doc, String name, int arity) {
    for (External e : doc.externals().values()) {
      if (e.id().name().equals(name) && e.arity() == arity) {
        return e;
      }
    }
    throw new IllegalStateException("s3b: missing external " + name + "/" + arity);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  private static Lit charLit(int cp) {
    return new Lit("char", null, Integer.toString(cp), null, null, null, null, null);
  }

  private static Ident topInModule(String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", mod, "v", name, null, -1);
  }

  private static Doc buildAugmentedJson(Doc jsonDoc) {
    Bind parseIntPartBind = findTopByExact(jsonDoc, "parseIntPart");
    if (parseIntPartBind == null) {
      throw new IllegalStateException("s3b: missing Jstg.Json.parseIntPart");
    }
    Ident parseIntPartId = parseIntPartBind.binder().id();
    Ident leftCon = findCon(jsonDoc, "Left", 1).id();
    Ident rightCon = findCon(jsonDoc, "Right", 1).id();
    Ident pairCon = findCon(jsonDoc, "(,)", 2).id();
    Ident colonCon = findCon(jsonDoc, ":", 2).id();
    Ident nilCon = findCon(jsonDoc, "[]", 0).id();
    Ident charCon = findCon(jsonDoc, "C#", 1).id();
    Ident eitherTy = findTycon(jsonDoc, "Either");
    Ident listTy = findTycon(jsonDoc, "List");
    Ident charTy = findTycon(jsonDoc, "Char");
    Ident pairTy = null;
    for (Constructor c : jsonDoc.constructors().values()) {
      if ("(,)".equals(c.id().name())) {
        pairTy = c.tycon();
        break;
      }
    }
    if (pairTy == null) {
      throw new IllegalStateException("s3b: missing pair tycon in Jstg.Json");
    }
    AltType algEither = new AltType("alg", 0, eitherTy, null);
    AltType algList = new AltType("alg", 0, listTy, null);
    AltType algChar = new AltType("alg", 0, charTy, null);
    AltType algPair = new AltType("alg", 0, pairTy, null);
    AltType primInt = new AltType("prim", 0, null, Rep.INT);

    Ident c7 = topInModule("Jstg.Json", "s3bChar7");
    Ident sInf7 = topInModule("Jstg.Json", "s3bInf7");
    List<Item> items = new ArrayList<>(jsonDoc.bindings());
    items.add(new BindGroup(false, List.of(
        new Bind(new Binder(c7, LIFTED1, true),
            new ConRhs("none", charCon, List.of(new LitArg(charLit('7'))), List.of())))));

    {
      Ident ch = lid("iCh", 9010);
      Ident iw = lid("iW", 9011);
      Ident itl = lid("iTl", 9012);
      Expr infBody = new CaseE(new App(ch, List.of()), new Binder(iw, LIFTED1, false), algChar,
          List.of(new Alt("default", null, null, List.of(),
              new LetE(false, false,
                  List.of(new Bind(new Binder(itl, LIFTED1, false),
                      new Closure("updatable", "none", List.of(ch), List.of(),
                          new App(sInf7, List.of(new VarArg(ch))), LIFTED1, false))),
                  new ConE(colonCon, List.of(new VarArg(ch), new VarArg(itl)), List.of())))));
      items.add(new BindGroup(true, List.of(
          new Bind(new Binder(sInf7, LIFTED1, true),
              new Closure("reentrant", "none", List.of(),
                  List.of(new Binder(ch, LIFTED1, false)), infBody, LIFTED1, false)))));
    }

    {
      Ident n = lid("zN", 9040);
      Ident inf = lid("zInf", 9041);
      Ident ew = lid("zEw", 9042);
      Ident err = lid("zErr", 9043);
      Ident pr = lid("zPr", 9044);
      Ident pw = lid("zPw", 9045);
      Ident ys = lid("zYs", 9046);
      Ident zs = lid("zZs", 9047);
      Ident yw = lid("zYw", 9048);
      Ident yh = lid("zYh", 9049);
      Ident yt = lid("zYt", 9050);
      Ident cw = lid("zCw", 9051);
      Ident chW = lid("zChW", 9052);
      Ident ordI = lid("zOrdI", 9053);

      Expr unboxChar = new CaseE(new App(yh, List.of()), new Binder(cw, LIFTED1, false), algChar,
          List.of(new Alt("data", charCon, null,
              List.of(new Binder(chW, List.of(Rep.WORD), false)),
              new CaseE(new OpE(primop("word2Int#"), List.of(new VarArg(chW)), INT1, null),
                  new Binder(ordI, INT1, false), primInt,
                  List.of(new Alt("default", null, null, List.of(),
                      new App(ordI, List.of())))))));
      Expr inspectYs = new CaseE(new App(ys, List.of()), new Binder(yw, LIFTED1, false), algList,
          List.of(
              new Alt("data", nilCon, null, List.of(), new ghcjvm.compiler.Jstg.LitE(intLit(-2))),
              new Alt("data", colonCon, null,
                  List.of(new Binder(yh, LIFTED1, false), new Binder(yt, LIFTED1, false)),
                  unboxChar)));
      Expr inspectPair = new CaseE(new App(pr, List.of()), new Binder(pw, LIFTED1, false), algPair,
          List.of(new Alt("data", pairCon, null,
              List.of(new Binder(ys, LIFTED1, false), new Binder(zs, LIFTED1, false)),
              inspectYs)));
      Expr callParseInt = new CaseE(new App(parseIntPartId, List.of(new VarArg(inf))),
          new Binder(ew, LIFTED1, false), algEither,
          List.of(
              new Alt("data", leftCon, null, List.of(new Binder(err, LIFTED1, false)),
                  new ghcjvm.compiler.Jstg.LitE(intLit(-1))),
              new Alt("data", rightCon, null, List.of(new Binder(pr, LIFTED1, false)),
                  inspectPair)));
      Expr body = new LetE(false, false,
          List.of(new Bind(new Binder(inf, LIFTED1, false),
              new Closure("updatable", "none", List.of(), List.of(),
                  new App(sInf7, List.of(new VarArg(c7))), LIFTED1, false))),
          callParseInt);
      items.add(new BindGroup(false, List.of(
          new Bind(new Binder(topInModule("Jstg.Json", "s3bLazyIntPartInf"), INT1, true),
              new Closure("reentrant", "none", List.of(),
                  List.of(new Binder(n, INT1, false)), body, INT1, false)))));
    }

    return new Doc(jsonDoc.unit(), jsonDoc.module(), jsonDoc.requires(), List.copyOf(items),
        jsonDoc.constructors(), jsonDoc.tycons(), jsonDoc.externals(), jsonDoc.iface());
  }

  private static Doc buildAugmentedMain(Doc pre) {
    Ident parseJson = findExt(pre, "parseJson", 1).id();
    Ident unpack1 = findExt(pre, "unpackCString#", 1).id();
    Bind renderBind = findTopByExact(pre, "renderJSON");
    if (renderBind == null) {
      throw new IllegalStateException("s3b: missing Main.renderJSON");
    }
    Ident renderJSON = renderBind.binder().id();

    Ident leftCon = findCon(pre, "Left", 1).id();
    Ident rightCon = findCon(pre, "Right", 1).id();
    Ident colonCon = findCon(pre, ":", 2).id();
    Ident nilCon = findCon(pre, "[]", 0).id();

    Ident eitherTy = findTycon(pre, "Either");
    Ident listTy = findTycon(pre, "List");

    AltType algEither = new AltType("alg", 0, eitherTy, null);
    AltType algList = new AltType("alg", 0, listTy, null);
    AltType primInt = new AltType("prim", 0, null, Rep.INT);

    List<Item> items = new ArrayList<>(pre.bindings());
    Ident sValidAddr = topMain("s3bValidAddr");
    Ident sBadAddr = topMain("s3bBadAddr");
    Ident sNumsAddr = topMain("s3bNumsAddr");
    items.add(new StringItem(new Binder(sValidAddr, List.of(Rep.ADDR), true),
        "[0,7,-42,3.14,{\"a\":[1,2,-3,0,99],\"b\":\"ok\",\"neg\":-120},true,false,null]"
            .getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(new Binder(sBadAddr, List.of(Rep.ADDR), true),
        "-".getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(new Binder(sNumsAddr, List.of(Rep.ADDR), true),
        "[0,1,2,3,4,5,6,7,8,9,-1,-2,-3,42,99,3.5]".getBytes(StandardCharsets.UTF_8)));

    Ident sValidStr = topMain("s3bValidStr");
    Ident sBadStr = topMain("s3bBadStr");
    Ident sNumsStr = topMain("s3bNumsStr");
    Ident sLen = topMain("s3bLen");

    // s3bLen(xs, acc) :: Int#
    Bind lenB;
    {
      Ident xs = lid("lXs", 9001);
      Ident acc = lid("lAcc", 9002);
      Ident w = lid("lW", 9003);
      Ident h = lid("lH", 9004);
      Ident t = lid("lT", 9005);
      Ident acc1 = lid("lAcc1", 9006);
      Expr step = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(acc), new LitArg(intLit(1))), INT1, null),
          new Binder(acc1, INT1, false), primInt,
          List.of(new Alt("default", null, null, List.of(),
              new App(sLen, List.of(new VarArg(t), new VarArg(acc1))))));
      Expr body = new CaseE(new App(xs, List.of()), new Binder(w, LIFTED1, false), algList,
          List.of(
              new Alt("data", nilCon, null, List.of(), new App(acc, List.of())),
              new Alt("data", colonCon, null,
                  List.of(new Binder(h, LIFTED1, false), new Binder(t, LIFTED1, false)), step)));
      lenB = new Bind(new Binder(sLen, INT1, true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(xs, LIFTED1, false), new Binder(acc, INT1, false)),
              body, INT1, false));
    }

    items.add(new BindGroup(false, List.of(
        new Bind(new Binder(sValidStr, LIFTED1, true),
            new Closure("updatable", "caf", List.of(), List.of(),
                new App(unpack1, List.of(new VarArg(sValidAddr))), LIFTED1, false)),
        new Bind(new Binder(sBadStr, LIFTED1, true),
            new Closure("updatable", "caf", List.of(), List.of(),
                new App(unpack1, List.of(new VarArg(sBadAddr))), LIFTED1, false)),
        new Bind(new Binder(sNumsStr, LIFTED1, true),
            new Closure("updatable", "caf", List.of(), List.of(),
                new App(unpack1, List.of(new VarArg(sNumsAddr))), LIFTED1, false)),
        lenB)));

    // s3bParseRenderValid(n) :: Int#
    Bind validEntry;
    {
      Ident n = lid("vN", 9020);
      Ident ew = lid("vEw", 9021);
      Ident err = lid("vErr", 9022);
      Ident jv = lid("vJv", 9023);
      Ident rStr = lid("vRstr", 9024);
      Expr onRight = new LetE(false, false,
          List.of(new Bind(new Binder(rStr, LIFTED1, false),
              new Closure("updatable", "none", List.of(jv), List.of(),
                  new App(renderJSON, List.of(new VarArg(jv))), LIFTED1, false))),
          new App(sLen, List.of(new VarArg(rStr), new VarArg(n))));
      Expr body = new CaseE(new App(parseJson, List.of(new VarArg(sValidStr))),
          new Binder(ew, LIFTED1, false), algEither,
          List.of(
              new Alt("data", leftCon, null, List.of(new Binder(err, LIFTED1, false)),
                  new ghcjvm.compiler.Jstg.LitE(intLit(-1))),
              new Alt("data", rightCon, null, List.of(new Binder(jv, LIFTED1, false)),
                  onRight)));
      validEntry = new Bind(new Binder(topMain("s3bParseRenderValid"), INT1, true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(n, INT1, false)), body, INT1, false));
    }

    // s3bParseBadDash(n) :: Int# -> returns -1 on Left, 1 on Right
    Bind badDashEntry;
    {
      Ident n = lid("bN", 9030);
      Ident ew = lid("bEw", 9031);
      Ident err = lid("bErr", 9032);
      Ident jv = lid("bJv", 9033);
      Expr body = new CaseE(new App(parseJson, List.of(new VarArg(sBadStr))),
          new Binder(ew, LIFTED1, false), algEither,
          List.of(
              new Alt("data", leftCon, null, List.of(new Binder(err, LIFTED1, false)),
                  new ghcjvm.compiler.Jstg.LitE(intLit(-1))),
              new Alt("data", rightCon, null, List.of(new Binder(jv, LIFTED1, false)),
                  new ghcjvm.compiler.Jstg.LitE(intLit(1)))));
      badDashEntry = new Bind(new Binder(topMain("s3bParseBadDash"), INT1, true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(n, INT1, false)), body, INT1, false));
    }

    // s3bParseNumLoop(iters) :: Int# -> parses sNumsStr `iters` times (fresh list spine each iter)
    Ident sNumLoop = topMain("s3bNumLoopWorker");
    Bind numLoopWorker;
    {
      Ident rem = lid("mRem", 9060);
      Ident acc = lid("mAcc", 9061);
      Ident cmp = lid("mCmp", 9062);
      Ident inp = lid("mInp", 9063);
      Ident ew = lid("mEw", 9064);
      Ident err = lid("mErr", 9065);
      Ident jv = lid("mJv", 9066);
      Ident rStr = lid("mRstr", 9067);
      Ident rem1 = lid("mRem1", 9068);
      Ident acc1 = lid("mAcc1", 9069);

      Expr nextIter = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(rem), new LitArg(intLit(1))), INT1, null),
          new Binder(rem1, INT1, false), primInt,
          List.of(new Alt("default", null, null, List.of(),
              new App(sNumLoop, List.of(new VarArg(rem1), new VarArg(acc1))))));
      Expr forceJv = new LetE(false, false,
          List.of(new Bind(new Binder(rStr, LIFTED1, false),
              new Closure("updatable", "none", List.of(jv), List.of(),
                  new App(renderJSON, List.of(new VarArg(jv))), LIFTED1, false))),
          new CaseE(new App(sLen, List.of(new VarArg(rStr), new VarArg(acc))),
              new Binder(acc1, INT1, false), primInt,
              List.of(new Alt("default", null, null, List.of(), nextIter))));
      Expr parseOnce = new LetE(false, false,
          List.of(new Bind(new Binder(inp, LIFTED1, false),
              new Closure("updatable", "none", List.of(), List.of(),
                  new App(unpack1, List.of(new VarArg(sNumsAddr))), LIFTED1, false))),
          new CaseE(new App(parseJson, List.of(new VarArg(inp))),
              new Binder(ew, LIFTED1, false), algEither,
              List.of(
                  new Alt("data", leftCon, null, List.of(new Binder(err, LIFTED1, false)),
                      new ghcjvm.compiler.Jstg.LitE(intLit(-1))),
                  new Alt("data", rightCon, null, List.of(new Binder(jv, LIFTED1, false)),
                      forceJv))));
      Expr body = new CaseE(
          new OpE(primop("<=#"), List.of(new VarArg(rem), new LitArg(intLit(0))), INT1, null),
          new Binder(cmp, INT1, false), primInt,
          List.of(
              new Alt("lit", null, intLit(1), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(), parseOnce)));
      numLoopWorker = new Bind(new Binder(sNumLoop, INT1, true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(rem, INT1, false), new Binder(acc, INT1, false)),
              body, INT1, false));
    }

    Bind numLoopEntry;
    {
      Ident iters = lid("mIters", 9080);
      numLoopEntry = new Bind(new Binder(topMain("s3bParseNumLoop"), INT1, true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(iters, INT1, false)),
              new App(sNumLoop, List.of(new VarArg(iters), new LitArg(intLit(0)))),
              INT1, false));
    }

    items.add(new BindGroup(true, List.of(numLoopWorker)));
    items.add(new BindGroup(false, List.of(
        validEntry, badDashEntry, numLoopEntry)));

    return new Doc(pre.unit(), pre.module(), pre.requires(), List.copyOf(items),
        pre.constructors(), pre.tycons(), pre.externals(), pre.iface());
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
    check(status == 0, "s3b.main-compile-" + outJar.getFileName());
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
          fail("s3b." + tag + "-verify-" + internal, String.valueOf(r));
          continue;
        }
        n++;
      }
    }
    check(n > 0, "s3b." + tag + "-classes-verified");
  }

  private static void mergeProgramJar(Path out, Path raw, Path boot) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(boot, raw)) {
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (e.isDirectory() || e.getName().equalsIgnoreCase("META-INF/MANIFEST.MF")) {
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
  }

  private record BenchHandle(Linker linker, ghcjvm.rts.Info info) {}

  private static BenchHandle prepareBench(byte[] jarBytes, String mod, String entry)
      throws Exception {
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
    ghcjvm.rts.Info info = linker.link(mod, entry, 1, List.of("int"), List.of("int"));
    return new BenchHandle(linker, info);
  }

  private static long runEntryBounded(BenchHandle h, long n) throws Exception {
    var pool = Executors.newSingleThreadExecutor();
    try {
      Future<Long> f = pool.submit(() -> runEntry(h, n));
      return f.get(60, TimeUnit.SECONDS);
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
    f.next = h.info();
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
}
