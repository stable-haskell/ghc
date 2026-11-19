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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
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

/**
 * Wave 28G Stage-2C verification: zero-lock {@code writeWord8OffAddr#} pack
 * loop plus the zero-allocation {@code bytestring-pack-eq-sink} consumer
 * for {@code ByteString} {@code (==)} / {@code (/=)} over
 * {@code $wcompareBytes}.
 */
public final class Wave28GS2CByteStringPackSinkCheck {
  private Wave28GS2CByteStringPackSinkCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  private static final List<Rep> INT1 = List.of(Rep.INT);
  private static final List<Rep> WORD1 = List.of(Rep.WORD);
  private static final List<Rep> WORD8_1 = List.of(Rep.WORD8);
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED1 = List.of(Rep.UNLIFTED);
  private static final List<Rep> ADDR1 = List.of(Rep.ADDR);

  private static final List<String> FIXTURE_CANDIDATES = List.of(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json");

  private static final List<String> BOOT_DOCS_CANDIDATES = List.of(
      ".build/boot-archive/docs",
      "../../.build/boot-archive/docs");

  private static final List<String> CLOSURE_DOCS_CANDIDATES = List.of(
      ".build/testsuite-closure",
      "../../.build/testsuite-closure");

  private static final List<String> BOOT_JAR_CANDIDATES = List.of(
      ".build/boot-archive/boot-archive.jar",
      "../../.build/boot-archive/boot-archive.jar");

  private static Path fixturePath;
  private static Path bootDocsDir;
  private static Path closureDocsDir;
  private static Path bootJarPath;
  private static Doc realFixtureDoc;
  private static Map<String, byte[]> cachedBootEntries;

  public static void main(String[] args) throws Exception {
    try {
      resolveInputs();
      gate1RealFixture();
      gate2CompileJvmDirect();
      gate3ParityAndRefusal();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28GS2CByteStringPackSinkCheck: " + passed + "/" + total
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

  private static Path firstExisting(List<String> candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p;
      }
    }
    return null;
  }

  private static void resolveInputs() {
    fixturePath = firstExisting(FIXTURE_CANDIDATES);
    check(fixturePath != null && Files.isRegularFile(fixturePath), "s2c.fixture-present");
    bootDocsDir = firstExisting(BOOT_DOCS_CANDIDATES);
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir), "s2c.boot-docs-present");
    closureDocsDir = firstExisting(CLOSURE_DOCS_CANDIDATES);
    check(closureDocsDir != null && Files.isDirectory(closureDocsDir), "s2c.closure-docs-present");
    bootJarPath = firstExisting(BOOT_JAR_CANDIDATES);
    check(bootJarPath != null && Files.isRegularFile(bootJarPath), "s2c.boot-archive-present");
    if (fixturePath == null || bootDocsDir == null || closureDocsDir == null || bootJarPath == null) {
      throw new IllegalStateException("missing s2c test inputs");
    }
  }

  // ------------------------------------------------ Gate 1: real fixture
  private static void gate1RealFixture() throws Exception {
    Doc raw = Reader.read(Files.readAllBytes(fixturePath));
    realFixtureDoc = raw;
    JstgVerify.verify(raw);
    ok("s2c.real-verify-pre");

    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(raw, "default", ctx);
    JstgVerify.verify(opt);
    ok("s2c.real-verify-post");

    String postText = Writer.write(opt);
    Doc reparsed = Reader.read(postText.getBytes(StandardCharsets.UTF_8));
    JstgVerify.verify(reparsed);
    check(Writer.write(reparsed).equals(postText), "s2c.real-writer-roundtrip");

    Map<String, Long> counters = ctx.statsFor("stream-fold").counters();
    long counted = counters.getOrDefault("rewrote/bytestring-pack-counted", 0L);
    long eqSink = counters.getOrDefault("rewrote/bytestring-pack-eq-sink", 0L);
    System.out.println("info s2c.real-stream-fold counted=" + counted + " eq-sink=" + eqSink);
    check(counted == 2L, "s2c.real-rewrote-counted-2");
    check(eqSink >= 1L, "s2c.real-rewrote-eq-sink-ge1");

    check(postText.contains("\"writeWord8OffAddr#\""), "s2c.real-has-writeWord8OffAddr");
    check(postText.contains("\"indexWord8OffAddr#\""), "s2c.real-has-indexWord8OffAddr");
    int pinned = countOccurrences(postText, "\"newPinnedByteArray#\"");
    System.out.println("info s2c.real-newPinned-count=" + pinned);
    check(pinned == 1, "s2c.real-only-one-newPinned");

    Map<String, java.util.Set<String>> workers = collectPackWorkers(opt);
    System.out.println("info s2c.real-pack-workers=" + workers.keySet());
    check(workers.size() == 2, "s2c.real-two-pack-workers");
    check(workers.containsKey("sff_pack_loop")
        && workers.containsKey("sff_pack_loop_1"), "s2c.real-pack-worker-names");
    boolean sawWrite = false;
    boolean sawIndex = false;
    for (Map.Entry<String, java.util.Set<String>> e : workers.entrySet()) {
      check(!e.getValue().contains("writeWord8Array#"),
          "s2c.real-no-writeWord8Array-in-" + e.getKey());
      check(!e.getValue().contains("newPinnedByteArray#"),
          "s2c.real-no-newPinned-in-" + e.getKey());
      sawWrite |= e.getValue().contains("writeWord8OffAddr#");
      sawIndex |= e.getValue().contains("indexWord8OffAddr#");
    }
    check(sawWrite, "s2c.real-pack-worker-writes-offaddr");
    check(sawIndex, "s2c.real-eq-worker-reads-offaddr");
  }

  private static Map<String, java.util.Set<String>> collectPackWorkers(Doc doc) {
    Map<String, java.util.Set<String>> out = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup g)) {
        continue;
      }
      for (Bind b : g.binds()) {
        String name = b.binder().id().name();
        if (!name.startsWith("sff_pack_loop")) {
          continue;
        }
        java.util.Set<String> ops = new java.util.HashSet<>();
        if (b.rhs() instanceof Closure cl) {
          collectOps(cl.body(), ops);
        }
        out.put(name, ops);
      }
    }
    return out;
  }

  private static void collectOps(Expr e, java.util.Set<String> ops) {
    if (e instanceof OpE op) {
      ops.add(op.op().name());
      return;
    }
    if (e instanceof CaseE c) {
      collectOps(c.scrut(), ops);
      for (Alt a : c.alts()) {
        collectOps(a.rhs(), ops);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectOps(cl.body(), ops);
        }
      }
      collectOps(l.body(), ops);
      return;
    }
    if (e instanceof ghcjvm.compiler.Jstg.TickE t) {
      collectOps(t.body(), ops);
    }
  }

  // ------------------------------------------------ Gate 2: compile + Loader
  private static void gate2CompileJvmDirect() throws Exception {
    Path work = Files.createTempDirectory("s2c-real-");
    Path jar = work.resolve("real.jar");
    Path harnessPath = fixturePath.resolveSibling("BenchmarkHarness.jstg.json");
    List<String> argv = new ArrayList<>(List.of(
        "--opt-jstg=default",
        "--jar", jar.toString(),
        "--boot-docs", bootDocsDir.toString(),
        "--boot-docs", closureDocsDir.toString(),
        fixturePath.toString(),
        harnessPath.toString()));
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "s2c.real-main-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> entries = jarEntries(jar);
    int verified = 0;
    boolean hasLoop0 = false;
    boolean hasLoop1 = false;
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains("Main")) {
        continue;
      }
      String cls = e.getKey().substring(0, e.getKey().length() - ".class".length());
      new Loader(Map.of(cls, e.getValue())).verify(cls, cls);
      verified++;
      String latin = new String(e.getValue(), StandardCharsets.ISO_8859_1);
      hasLoop0 |= latin.contains("sff_pack_loop") && latin.contains("$jvmDirect");
      hasLoop1 |= latin.contains("sff_pack_loop_1") && latin.contains("$jvmDirect");
    }
    check(verified >= 1, "s2c.real-loader-verify");
    check(hasLoop0 && hasLoop1, "s2c.real-both-pack-loops-jvmDirect");
  }

  // ------------------------------------------------ Gate 3: parity + refusal
  private static void gate3ParityAndRefusal() throws Exception {
    Doc packDoc = buildPackParityDoc(0L, 31L);
    JstgVerify.verify(packDoc);
    OptCtx packCtx = new OptCtx(true, 4);
    Doc packOpt = JstgOpt.run(packDoc, "default", packCtx);
    JstgVerify.verify(packOpt);
    check(packCtx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/bytestring-pack-counted", 0L) == 1L,
        "s2c.synth-pack-rewrote");
    check(packCtx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/bytestring-pack-eq-sink", 0L) == 0L,
        "s2c.synth-pack-no-eq-sink");

    Path work = Files.createTempDirectory("s2c-synth-");
    Map<String, byte[]> preMap = compileWithBoot(work, "preA", packDoc, "--opt-jstg=none");
    Map<String, byte[]> postMap = compileWithBoot(work, "postA", packDoc, "--opt-jstg=default");
    long[] seeds = {0L, 1L, 42L};
    long[] preVals = new long[seeds.length];
    {
      Linker preLinker = new Linker(preMap);
      Info preInfo = preLinker.link("W28GS2CA", "runPackMany", 2,
          List.of("int", "int"), List.of("int"));
      for (int i = 0; i < seeds.length; i++) {
        preVals[i] = execInt2(preInfo, 3L, seeds[i]);
      }
    }
    preMap = null;
    System.gc();
    {
      Linker postLinker = new Linker(postMap);
      Info postInfo = postLinker.link("W28GS2CA", "runPackMany", 2,
          List.of("int", "int"), List.of("int"));
      for (int i = 0; i < seeds.length; i++) {
        long b = execInt2(postInfo, 3L, seeds[i]);
        long oracle = javaPackManyOracle(0, 31, 3, seeds[i]);
        check(preVals[i] == b && b == oracle,
            "s2c.pack-parity-seed-" + seeds[i]
                + " (pre=" + preVals[i] + " post=" + b + " oracle=" + oracle + ")");
      }
    }
    postMap = null;
    System.gc();

    // Eq-sink positive parity: equal 32-byte payload, byte mismatch at
    // 0/middle/last, and length mismatch 31/33.
    Doc eqDoc = buildEqSinkDoc(false);
    JstgVerify.verify(eqDoc);
    OptCtx eqCtx = new OptCtx(true, 4);
    Doc eqOpt = JstgOpt.run(eqDoc, "default", eqCtx);
    JstgVerify.verify(eqOpt);
    Map<String, Long> eqCounters = eqCtx.statsFor("stream-fold").counters();
    check(eqCounters.getOrDefault("rewrote/bytestring-pack-counted", 0L) == 1L,
        "s2c.synth-eq-counted-1");
    check(eqCounters.getOrDefault("rewrote/bytestring-pack-eq-sink", 0L) == 1L,
        "s2c.synth-eq-sink-1");
    String eqPostText = Writer.write(eqOpt);
    check(eqPostText.contains("\"indexWord8OffAddr#\""), "s2c.synth-eq-has-indexOffAddr");
    Map<String, java.util.Set<String>> eqWorkers = collectPackWorkers(eqOpt);
    check(eqWorkers.size() == 1, "s2c.synth-eq-one-worker");
    for (Map.Entry<String, java.util.Set<String>> e : eqWorkers.entrySet()) {
      check(!e.getValue().contains("writeWord8Array#"),
          "s2c.synth-eq-no-writeWord8Array-in-" + e.getKey());
      check(!e.getValue().contains("newPinnedByteArray#"),
          "s2c.synth-eq-no-newPinned-in-" + e.getKey());
      check(e.getValue().contains("indexWord8OffAddr#"),
          "s2c.synth-eq-reads-offaddr-in-" + e.getKey());
    }

    Map<String, byte[]> eqPreMap = compileWithBoot(work, "preB", eqDoc, "--opt-jstg=none");
    Map<String, byte[]> eqPostMap = compileWithBoot(work, "postB", eqDoc, "--opt-jstg=default");
    long[][] cases = {
        {5L, 5L, -1L, 32L},
        {5L, 5L, 0L, 32L},
        {5L, 5L, 15L, 32L},
        {5L, 5L, 31L, 32L},
        {5L, 9L, -1L, 32L},
        {5L, 5L, -1L, 31L},
        {5L, 5L, -1L, 33L},
        {12345L, 12345L, -1L, 32L},
        {12345L, 12345L, 7L, 32L},
    };
    long[] eqPreVals = new long[cases.length];
    {
      Linker eqPreLinker = new Linker(eqPreMap);
      Info eqPreInfo = eqPreLinker.link("W28GS2CEq", "runEq", 4,
          List.of("int", "int", "int", "int"), List.of("int"));
      for (int i = 0; i < cases.length; i++) {
        eqPreVals[i] = execInt4(eqPreInfo, cases[i][0], cases[i][1], cases[i][2], cases[i][3]);
      }
    }
    eqPreMap = null;
    System.gc();
    {
      Linker eqPostLinker = new Linker(eqPostMap);
      Info eqPostInfo = eqPostLinker.link("W28GS2CEq", "runEq", 4,
          List.of("int", "int", "int", "int"), List.of("int"));
      for (int i = 0; i < cases.length; i++) {
        long b = execInt4(eqPostInfo, cases[i][0], cases[i][1], cases[i][2], cases[i][3]);
        long oracle = javaEqOracle(cases[i][0], cases[i][1], cases[i][2], cases[i][3]);
        check(eqPreVals[i] == b && b == oracle,
            "s2c.eq-parity-case-" + i + " (pre=" + eqPreVals[i] + " post=" + b
                + " oracle=" + oracle + ")");
      }
    }
    eqPostMap = null;
    System.gc();

    // Negative refusal: triple escape into the match branch refuses eq-sink
    // but keeps the Improvement-1 pack rewrite.
    Doc escDoc = buildEqSinkDoc(true);
    JstgVerify.verify(escDoc);
    OptCtx escCtx = new OptCtx(true, 4);
    Doc escOpt = JstgOpt.run(escDoc, "default", escCtx);
    JstgVerify.verify(escOpt);
    Map<String, Long> escCounters = escCtx.statsFor("stream-fold").counters();
    check(escCounters.getOrDefault("rewrote/bytestring-pack-eq-sink", 0L) == 0L,
        "s2c.synth-escape-no-eq-sink");
    check(escCounters.getOrDefault("rewrote/bytestring-pack-counted", 0L) == 1L,
        "s2c.synth-escape-still-counted");
    String escPostText = Writer.write(escOpt);
    check(escPostText.contains("\"writeWord8OffAddr#\""), "s2c.synth-escape-has-writeOffAddr");
    check(escPostText.contains("\"newPinnedByteArray#\""), "s2c.synth-escape-has-newPinned");
  }

  private static long javaPackManyOracle(int start, int stop, int rounds, long seed) {
    long acc = 0L;
    for (int r = 0; r < rounds; r++) {
      long s = seed + r;
      for (int idx = start; idx <= stop; idx++) {
        long v = (idx * 7L) ^ s;
        long b = (idx == start) ? 0L : (v & 0xFFL);
        acc += b;
      }
    }
    return acc;
  }

  private static long javaEqOracle(long seedP, long seedO, long mutIdx, long otherLen) {
    int n = 32;
    if (otherLen != n) {
      return 0L;
    }
    for (int i = 0; i < n; i++) {
      long bp = (i == 0) ? 0L : (((i * 7L) ^ seedP) & 0xFFL);
      long bo = (i == 0) ? 0L : (((i * 7L) ^ seedO) & 0xFFL);
      if (i == mutIdx) {
        bo ^= 0xFFL;
      }
      if (bp != bo) {
        return 0L;
      }
    }
    return 1L;
  }

  // ------------------------------------------------ Synthetic Doc builders
  private static Doc buildPackParityDoc(long start, long stop) {
    String u = "main";
    String m = "W28GS2CA";
    Ident listTy = tyId("ghc-internal", "GHC.Internal.Types", "List");

    Ident nilCon = conId("ghc-internal", "GHC.Internal.Types", "[]");
    Ident colonCon = conId("ghc-internal", "GHC.Internal.Types", ":");
    Ident w8Con = conId("ghc-internal", "GHC.Internal.Word", "W8#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident tup3Con = conId("ghc-internal", "GHC.Internal.Types", "(#,,#)");

    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());

    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Ident wlenAccId = extId("ghc-internal", "GHC.Internal.List", "$wlenAcc");
    Ident packId = extId("bytestring-0.12.2.0", "Data.ByteString.Internal.Type",
        "$wunsafePackLenBytes");

    Map<String, External> exts = new LinkedHashMap<>(realFixtureDoc.externals());

    Ident lvlZero = topId(u, m, "lvlZero");
    Bind lvlZeroB = new Bind(new Binder(lvlZero, LIFTED1, false),
        new ConRhs("none", w8Con, List.of(new LitArg(numLit("word8", "0"))), List.of()));

    Ident prod = topId(u, m, "prod");
    Ident idx = lid("pIdx", 1);
    Ident seed = lid("pSeed", 2);
    Ident hdTh = lid("pHd", 3);
    Ident tlTh = lid("pTl", 4);
    Ident sub = lid("pSub", 5);
    Ident mul = lid("pMul", 6);
    Ident xored = lid("pXor", 7);
    Ident wd = lid("pWd", 8);
    Ident w8v = lid("pW8", 9);
    Ident tWild = lid("pTw", 10);
    Ident nextIdx = lid("pNext", 11);

    Expr byteExpr = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(idx), new LitArg(intLit(7))), INT1, null),
        new Binder(mul, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("xorI#"),
                    List.of(new VarArg(mul), new VarArg(seed)), INT1, null),
                new Binder(xored, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("int2Word#"),
                            List.of(new VarArg(xored)), WORD1, null),
                        new Binder(wd, WORD1, false), primAlt(Rep.WORD),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("wordToWord8#"),
                                    List.of(new VarArg(wd)), WORD8_1, null),
                                new Binder(w8v, WORD8_1, false), primAlt(Rep.WORD8),
                                List.of(new Alt("default", null, null, List.of(),
                                    new ConE(w8Con, List.of(new VarArg(w8v)),
                                        List.of())))))))))))));
    Expr headBody = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(idx), new LitArg(intLit(start))), INT1, null),
        new Binder(sub, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(0), List.of(), new App(lvlZero, List.of())),
            new Alt("default", null, null, List.of(), byteExpr)));

    Expr tailBody = new CaseE(
        new App(idx, List.of()), new Binder(tWild, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(stop), List.of(), new ConE(nilCon, List.of(), List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("+#"),
                        List.of(new VarArg(tWild), new LitArg(intLit(1))), INT1, null),
                    new Binder(nextIdx, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(prod, List.of(new VarArg(nextIdx), new VarArg(seed)))))))));

    Bind hdB = new Bind(new Binder(hdTh, LIFTED1, false),
        new Closure("updatable", "none", List.of(idx, seed), List.of(), headBody, LIFTED1, false));
    Bind tlB = new Bind(new Binder(tlTh, LIFTED1, false),
        new Closure("updatable", "none", List.of(idx, seed), List.of(), tailBody, LIFTED1, false));
    Expr prodBody = new LetE(false, false, List.of(hdB),
        new LetE(false, false, List.of(tlB),
            new ConE(colonCon, List.of(new VarArg(hdTh), new VarArg(tlTh)), List.of())));
    Bind prodB = new Bind(new Binder(prod, LIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(idx, INT1, false), new Binder(seed, INT1, false)),
            prodBody, LIFTED1, false));

    Ident sumBytes = topId(u, m, "sumAddrBytes");
    Ident sAddr = lid("sAddr", 20);
    Ident sLen = lid("sLen", 21);
    Ident sI = lid("sI", 22);
    Ident sAcc = lid("sAcc", 23);
    Ident sCmp = lid("sCmp", 24);
    Ident sB = lid("sB", 25);
    Ident sW = lid("sW", 26);
    Ident sBi = lid("sBi", 27);
    Ident sAcc1 = lid("sAcc1", 28);
    Ident sI1 = lid("sI1", 29);

    Expr sumStep = new CaseE(
        new OpE(primop("indexWord8OffAddr#"),
            List.of(new VarArg(sAddr), new VarArg(sI)), WORD8_1, null),
        new Binder(sB, WORD8_1, false), primAlt(Rep.WORD8),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("word8ToWord#"), List.of(new VarArg(sB)), WORD1, null),
                new Binder(sW, WORD1, false), primAlt(Rep.WORD),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("word2Int#"), List.of(new VarArg(sW)), INT1, null),
                        new Binder(sBi, INT1, false), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("+#"),
                                    List.of(new VarArg(sAcc), new VarArg(sBi)), INT1, null),
                                new Binder(sAcc1, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new CaseE(
                                        new OpE(primop("+#"),
                                            List.of(new VarArg(sI), new LitArg(intLit(1))),
                                            INT1, null),
                                        new Binder(sI1, INT1, false), primAlt(Rep.INT),
                                        List.of(new Alt("default", null, null, List.of(),
                                            new App(sumBytes, List.of(
                                                new VarArg(sAddr), new VarArg(sLen),
                                                new VarArg(sI1),
                                                new VarArg(sAcc1))))))))))))))))));
    Expr sumBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(sI), new VarArg(sLen)), INT1, null),
        new Binder(sCmp, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(sAcc, List.of())),
            new Alt("default", null, null, List.of(), sumStep)));
    Bind sumBytesB = new Bind(new Binder(sumBytes, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(sAddr, ADDR1, false), new Binder(sLen, INT1, false),
                new Binder(sI, INT1, false), new Binder(sAcc, INT1, false)),
            sumBody, INT1, false));

    Ident packOne = topId(u, m, "packOne");
    Ident oSeed = lid("oSeed", 40);
    Ident ws = lid("oWs", 41);
    Ident wwLen = lid("oLen", 42);
    Ident pTup = lid("oTup", 43);
    Ident rAddr = lid("oAddr", 44);
    Ident rMba = lid("oMba", 45);
    Ident rN = lid("oN", 46);
    Ident rSum = lid("oSum", 47);
    Ident tState = lid("oTouch", 48);

    Expr afterSum = new CaseE(
        new OpE(primop("touch#"), List.of(new VarArg(rMba), new VarArg(voidId)), List.of(), null),
        new Binder(tState, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(), new App(rSum, List.of()))));
    Expr sumCall = new CaseE(
        new App(sumBytes, List.of(new VarArg(rAddr), new VarArg(rN),
            new LitArg(intLit(0)), new LitArg(intLit(0)))),
        new Binder(rSum, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), afterSum)));

    Expr c3 = new CaseE(
        new App(packId, List.of(new VarArg(wwLen), new VarArg(ws))),
        new Binder(pTup, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), false),
        new AltType("multi", 3, null, null),
        List.of(new Alt("data", tup3Con, null,
            List.of(new Binder(rAddr, ADDR1, false),
                new Binder(rMba, UNLIFTED1, false),
                new Binder(rN, INT1, false)),
            sumCall)));
    Expr c2 = new CaseE(
        new App(wlenAccId, List.of(new VarArg(ws), new LitArg(intLit(0)))),
        new Binder(wwLen, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), c3)));
    Expr c1 = new CaseE(
        new App(prod, List.of(new LitArg(intLit(start)), new VarArg(oSeed))),
        new Binder(ws, LIFTED1, false), new AltType("alg", 0, listTy, null),
        List.of(new Alt("default", null, null, List.of(), c2)));
    Bind packOneB = new Bind(new Binder(packOne, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(oSeed, INT1, false)), c1, INT1, false));

    Ident runMany = topId(u, m, "runPackMany");
    Ident loopMany = topId(u, m, "loopPackMany");
    Ident mR = lid("mR", 60);
    Ident mI = lid("mI", 61);
    Ident mSeed = lid("mSeed", 62);
    Ident mAcc = lid("mAcc", 63);
    Ident mCmp = lid("mCmp", 64);
    Ident mS1 = lid("mS1", 65);
    Ident mOne = lid("mOne", 66);
    Ident mAcc1 = lid("mAcc1", 67);
    Ident mI1 = lid("mI1", 68);

    Expr manyStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(mSeed), new VarArg(mI)), INT1, null),
        new Binder(mS1, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(packOne, List.of(new VarArg(mS1))),
                new Binder(mOne, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"),
                            List.of(new VarArg(mAcc), new VarArg(mOne)), INT1, null),
                        new Binder(mAcc1, INT1, false), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("+#"),
                                    List.of(new VarArg(mI), new LitArg(intLit(1))),
                                    INT1, null),
                                new Binder(mI1, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new App(loopMany, List.of(
                                        new VarArg(mR), new VarArg(mI1),
                                        new VarArg(mSeed), new VarArg(mAcc1)))))))))))))));
    Expr manyBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(mI), new VarArg(mR)), INT1, null),
        new Binder(mCmp, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(mAcc, List.of())),
            new Alt("default", null, null, List.of(), manyStep)));
    Bind loopManyB = new Bind(new Binder(loopMany, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(mR, INT1, false), new Binder(mI, INT1, false),
                new Binder(mSeed, INT1, false), new Binder(mAcc, INT1, false)),
            manyBody, INT1, false));

    Ident topR = lid("topR", 70);
    Ident topS = lid("topS", 71);
    Bind runManyB = new Bind(new Binder(runMany, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(topR, INT1, false), new Binder(topS, INT1, false)),
            new App(loopMany, List.of(new VarArg(topR), new LitArg(intLit(0)),
                new VarArg(topS), new LitArg(intLit(0)))),
            INT1, false));

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(false, List.of(lvlZeroB)),
            new BindGroup(true, List.of(prodB, sumBytesB, packOneB, loopManyB, runManyB))),
        ctors, tycons, exts, new Interface("11111111111111111111111111111111", Map.of()));
  }

  /**
   * Self-contained {@code W28GS2CEq} module: a counted {@code [Word8]}
   * producer fused against GHC's inlined {@code (/=)} / {@code (==)} shape
   * over {@code $wcompareBytes}. The other buffer is hand-filled from
   * {@code seedO} with an optional single-byte mutation; {@code runEq}
   * returns {@code 1#} on full equality, {@code 0#} otherwise. When
   * {@code escapeMatch} is set, the match branch touches the packed triple
   * buffer, forcing the eq-sink refusal path.
   */
  private static Doc buildEqSinkDoc(boolean escapeMatch) {
    String u = "main";
    String m = "W28GS2CEq";
    Ident listTy = tyId("ghc-internal", "GHC.Internal.Types", "List");
    Ident ordTy = tyId("ghc-internal", "GHC.Internal.Types", "Ordering");

    Ident nilCon = conId("ghc-internal", "GHC.Internal.Types", "[]");
    Ident colonCon = conId("ghc-internal", "GHC.Internal.Types", ":");
    Ident w8Con = conId("ghc-internal", "GHC.Internal.Word", "W8#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident tup3Con = conId("ghc-internal", "GHC.Internal.Types", "(#,,#)");
    Ident plainPtrCon = conId("ghc-internal", "GHC.Internal.ForeignPtr", "PlainPtr");
    Ident mkSoloCon = conId("ghc-internal", "GHC.Internal.Types", "MkSolo#");
    Ident eqCon = conId("ghc-internal", "GHC.Internal.Types", "EQ");

    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());

    Ident realWorldId = extId("ghc-internal", "GHC.Internal.Prim", "realWorld#");
    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Ident wlenAccId = extId("ghc-internal", "GHC.Internal.List", "$wlenAcc");
    Ident packId = extId("bytestring-0.12.2.0", "Data.ByteString.Internal.Type",
        "$wunsafePackLenBytes");
    Ident cmpId = extId("bytestring-0.12.2.0", "Data.ByteString.Internal.Type",
        "$wcompareBytes");

    Map<String, External> exts = new LinkedHashMap<>(realFixtureDoc.externals());

    Ident lvlZero = topId(u, m, "lvlZero");
    Bind lvlZeroB = new Bind(new Binder(lvlZero, LIFTED1, false),
        new ConRhs("none", w8Con, List.of(new LitArg(numLit("word8", "0"))), List.of()));

    // Counted producer prod(idx :: Int#, seed :: Int#) :: [Word8], bytes 0..31.
    Ident prod = topId(u, m, "prod");
    Ident idx = lid("qIdx", 1);
    Ident seed = lid("qSeed", 2);
    Ident hdTh = lid("qHd", 3);
    Ident tlTh = lid("qTl", 4);
    Ident sub = lid("qSub", 5);
    Ident mul = lid("qMul", 6);
    Ident xored = lid("qXor", 7);
    Ident wd = lid("qWd", 8);
    Ident w8v = lid("qW8", 9);
    Ident tWild = lid("qTw", 10);
    Ident nextIdx = lid("qNext", 11);

    Expr byteExpr = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(idx), new LitArg(intLit(7))), INT1, null),
        new Binder(mul, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("xorI#"),
                    List.of(new VarArg(mul), new VarArg(seed)), INT1, null),
                new Binder(xored, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("int2Word#"),
                            List.of(new VarArg(xored)), WORD1, null),
                        new Binder(wd, WORD1, false), primAlt(Rep.WORD),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("wordToWord8#"),
                                    List.of(new VarArg(wd)), WORD8_1, null),
                                new Binder(w8v, WORD8_1, false), primAlt(Rep.WORD8),
                                List.of(new Alt("default", null, null, List.of(),
                                    new ConE(w8Con, List.of(new VarArg(w8v)),
                                        List.of())))))))))))));
    Expr headBody = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(idx), new LitArg(intLit(0))), INT1, null),
        new Binder(sub, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(0), List.of(), new App(lvlZero, List.of())),
            new Alt("default", null, null, List.of(), byteExpr)));
    Expr tailBody = new CaseE(
        new App(idx, List.of()), new Binder(tWild, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(31), List.of(),
                new ConE(nilCon, List.of(), List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("+#"),
                        List.of(new VarArg(tWild), new LitArg(intLit(1))), INT1, null),
                    new Binder(nextIdx, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(prod, List.of(new VarArg(nextIdx), new VarArg(seed)))))))));
    Bind hdB = new Bind(new Binder(hdTh, LIFTED1, false),
        new Closure("updatable", "none", List.of(idx, seed), List.of(), headBody, LIFTED1, false));
    Bind tlB = new Bind(new Binder(tlTh, LIFTED1, false),
        new Closure("updatable", "none", List.of(idx, seed), List.of(), tailBody, LIFTED1, false));
    Expr prodBody = new LetE(false, false, List.of(hdB),
        new LetE(false, false, List.of(tlB),
            new ConE(colonCon, List.of(new VarArg(hdTh), new VarArg(tlTh)), List.of())));
    Bind prodB = new Bind(new Binder(prod, LIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(idx, INT1, false), new Binder(seed, INT1, false)),
            prodBody, LIFTED1, false));

    // Mutate-or-store helper is inlined per arm (see eqFillStore) so every
    // binder key stays globally unique (packBinderKeysUnique fail-closed).
    // fillLoop(i,seedO,mutIdx,lenO,mba) :: MutableByteArray#.
    Ident fillLoop = topId(u, m, "fillLoop");
    Ident fI = lid("fI", 100);
    Ident fSeedO = lid("fSeedO", 101);
    Ident fMut = lid("fMut", 102);
    Ident fLenO = lid("fLenO", 103);
    Ident fMba = lid("fMba", 104);
    Ident fCmp = lid("fCmp", 105);
    Ident fSub = lid("fSub", 106);
    Ident fBv0 = lid("fBv0", 107);
    Ident fMul = lid("fMul", 108);
    Ident fXv = lid("fXv", 109);
    Ident fBv = lid("fBv", 110);
    Ident fM0 = lid("fM0", 111);
    Ident fBvM0 = lid("fBvM0", 112);
    Ident fW0 = lid("fW0", 113);
    Ident fW80 = lid("fW80", 114);
    Ident fSt0 = lid("fSt0", 115);
    Ident fI10 = lid("fI10", 116);
    Ident fM1 = lid("fM1", 117);
    Ident fBvM1 = lid("fBvM1", 118);
    Ident fW1 = lid("fW1", 119);
    Ident fW81 = lid("fW81", 120);
    Ident fSt1 = lid("fSt1", 121);
    Ident fI11 = lid("fI11", 122);

    Expr fillBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(fI), new VarArg(fLenO)), INT1, null),
        new Binder(fCmp, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(fMba, List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"),
                        List.of(new VarArg(fI), new LitArg(intLit(0))), INT1, null),
                    new Binder(fSub, INT1, false), primAlt(Rep.INT),
                    List.of(
                        new Alt("lit", null, intLit(0), List.of(),
                            new CaseE(new LitE(intLit(0)),
                                new Binder(fBv0, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    eqFillStore(fBv0, fM0, fBvM0, fW0, fW80, fSt0, fI10,
                                        fI, fMut, fSeedO, fLenO, fMba, fillLoop, voidId,
                                        unitCon))))),
                        new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("*#"),
                                    List.of(new VarArg(fI), new LitArg(intLit(7))),
                                    INT1, null),
                                new Binder(fMul, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new CaseE(
                                        new OpE(primop("xorI#"),
                                            List.of(new VarArg(fMul), new VarArg(fSeedO)),
                                            INT1, null),
                                        new Binder(fXv, INT1, false), primAlt(Rep.INT),
                                        List.of(new Alt("default", null, null, List.of(),
                                            new CaseE(
                                                new OpE(primop("andI#"),
                                                    List.of(new VarArg(fXv),
                                                        new LitArg(intLit(255))),
                                                    INT1, null),
                                                new Binder(fBv, INT1, false),
                                                primAlt(Rep.INT),
                                                List.of(new Alt("default", null, null,
                                                    List.of(),
                                                    eqFillStore(fBv, fM1, fBvM1, fW1,
                                                        fW81, fSt1, fI11, fI, fMut,
                                                        fSeedO, fLenO, fMba, fillLoop,
                                                        voidId, unitCon))))))))))))))));
    Bind fillLoopB = new Bind(new Binder(fillLoop, UNLIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(fI, INT1, false), new Binder(fSeedO, INT1, false),
                new Binder(fMut, INT1, false), new Binder(fLenO, INT1, false),
                new Binder(fMba, UNLIFTED1, false)),
            fillBody, UNLIFTED1, false));

    // runEq(seedP,seedO,mutIdx,otherLen) :: Int#.
    Ident runEq = topId(u, m, "runEq");
    Ident eSeedP = lid("eSeedP", 130);
    Ident eSeedO = lid("eSeedO", 131);
    Ident eMut = lid("eMut", 132);
    Ident eLen = lid("eLen", 133);
    Ident eOL = lid("eOL", 134);
    Ident eDummy = lid("eDummy", 135);
    Ident eMba = lid("eMba", 136);
    Ident eAddr = lid("eAddr", 137);
    Ident eFillDone = lid("eFillDone", 138);
    Ident eFp = lid("eFp", 139);
    Ident eWs = lid("eWs", 140);
    Ident eWwLen = lid("eWwLen", 141);
    Ident eTup = lid("eTup", 142);
    Ident eTAddr = lid("eTAddr", 143);
    Ident eTMba = lid("eTMba", 144);
    Ident eTN = lid("eTN", 145);
    Ident eLw = lid("eLw", 146);
    Ident eJ = lid("eJ", 147);
    Ident eStJ = lid("eStJ", 148);
    Ident eOne = lid("eOne", 149);
    Ident eLw2 = lid("eLw2", 150);
    Ident eSat = lid("eSat", 151);
    Ident eW6 = lid("eW6", 152);
    Ident eStM = lid("eStM", 153);
    Ident eZb = lid("eZb", 154);
    Ident eStL = lid("eStL", 155);
    Ident eZbL = lid("eZbL", 156);

    Ident keepAlive = escapeMatch ? eTMba : eMba;
    Expr jMatchBody = new CaseE(
        new OpE(primop("touch#"),
            List.of(new VarArg(keepAlive), new VarArg(voidId)), List.of(), null),
        new Binder(eStJ, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(),
            new CaseE(new LitE(intLit(1)),
                new Binder(eOne, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(eOne, List.of())))))));
    Bind jBind = new Bind(new Binder(eJ, LIFTED1, false),
        new Closure("jumped-to", "current", List.of(keepAlive), List.of(), jMatchBody,
            LIFTED1, false));

    Expr mismatch = new CaseE(
        new OpE(primop("touch#"),
            List.of(new VarArg(eMba), new VarArg(voidId)), List.of(), null),
        new Binder(eStM, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(),
            new CaseE(new LitE(intLit(0)),
                new Binder(eZb, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(eZb, List.of())))))));
    Expr lenMismatch = new CaseE(
        new OpE(primop("touch#"),
            List.of(new VarArg(eMba), new VarArg(voidId)), List.of(), null),
        new Binder(eStL, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(),
            new CaseE(new LitE(intLit(0)),
                new Binder(eZbL, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(eZbL, List.of())))))));

    Expr cmpCase = new CaseE(
        new App(cmpId, List.of(new VarArg(eAddr), new VarArg(eFp), new VarArg(eOL),
            new VarArg(eTAddr), new VarArg(eSat), new VarArg(eTN))),
        new Binder(eW6, LIFTED1, false), new AltType("alg", 0, ordTy, null),
        List.of(
            new Alt("default", null, null, List.of(), mismatch),
            new Alt("data", eqCon, null, List.of(), new App(eJ, List.of()))));
    Expr satLet = new LetE(false, false,
        List.of(new Bind(new Binder(eSat, LIFTED1, false),
            new ConRhs("current", plainPtrCon, List.of(new VarArg(eTMba)), List.of()))),
        cmpCase);
    Expr eqAddrCase = new CaseE(
        new OpE(primop("eqAddr#"),
            List.of(new VarArg(eAddr), new VarArg(eTAddr)), INT1, null),
        new Binder(eLw2, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), satLet),
            new Alt("lit", null, intLit(1), List.of(), new App(eJ, List.of()))));
    Expr jLet = new LetE(true, false, List.of(jBind), eqAddrCase);
    Expr lenCase = new CaseE(
        new OpE(primop("/=#"), List.of(new VarArg(eOL), new VarArg(eTN)), INT1, null),
        new Binder(eLw, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), jLet),
            new Alt("lit", null, intLit(1), List.of(), lenMismatch)));

    Expr c3 = new CaseE(
        new App(packId, List.of(new VarArg(eWwLen), new VarArg(eWs))),
        new Binder(eTup, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), false),
        new AltType("multi", 3, null, null),
        List.of(new Alt("data", tup3Con, null,
            List.of(new Binder(eTAddr, ADDR1, false),
                new Binder(eTMba, UNLIFTED1, false),
                new Binder(eTN, INT1, false)),
            lenCase)));
    Expr c2 = new CaseE(
        new App(wlenAccId, List.of(new VarArg(eWs), new LitArg(intLit(0)))),
        new Binder(eWwLen, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), c3)));
    Expr c1 = new CaseE(
        new App(prod, List.of(new LitArg(intLit(0)), new VarArg(eSeedP))),
        new Binder(eWs, LIFTED1, false), new AltType("alg", 0, listTy, null),
        List.of(new Alt("default", null, null, List.of(), c2)));

    Expr afterFill = new LetE(false, false,
        List.of(new Bind(new Binder(eFp, LIFTED1, false),
            new ConRhs("current", plainPtrCon, List.of(new VarArg(eMba)), List.of()))),
        c1);
    Expr runBody = new CaseE(
        new OpE(primop("newPinnedByteArray#"),
            List.of(new VarArg(eLen), new VarArg(realWorldId)), UNLIFTED1, null),
        new Binder(eDummy, UNLIFTED1, false), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon, null, List.of(new Binder(eMba, UNLIFTED1, false)),
            new CaseE(
                new OpE(primop("mutableByteArrayContents#"), List.of(new VarArg(eMba)),
                    ADDR1, null),
                new Binder(eAddr, ADDR1, false), primAlt(Rep.ADDR),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new App(fillLoop, List.of(new LitArg(intLit(0)), new VarArg(eSeedO),
                            new VarArg(eMut), new VarArg(eLen), new VarArg(eMba))),
                        new Binder(eFillDone, UNLIFTED1, false),
                        new AltType("poly", 0, null, null),
                        List.of(new Alt("default", null, null, List.of(), afterFill)))))))));
    // Rename otherLen through a case so the eq-sink rep lookup sees a
    // non-top binder (mirrors GHC join-point argument passing).
    Expr runEqBody = new CaseE(new App(eLen, List.of()),
        new Binder(eOL, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), runBody)));
    Bind runEqB = new Bind(new Binder(runEq, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(eSeedP, INT1, false), new Binder(eSeedO, INT1, false),
                new Binder(eMut, INT1, false), new Binder(eLen, INT1, false)),
            runEqBody, INT1, false));

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(false, List.of(lvlZeroB)),
            new BindGroup(true, List.of(prodB, fillLoopB, runEqB))),
        ctors, tycons, exts, new Interface("44444444444444444444444444444444", Map.of()));
  }

  /**
   * Mutate-or-store one fill byte: {@code bv} is the computed byte,
   * stored mutated (xor 255) when {@code i == mutIdx}.
   */
  private static Expr eqFillStore(Ident bv, Ident m, Ident bvm, Ident w, Ident w8,
      Ident st, Ident i1, Ident fI, Ident fMut, Ident fSeedO, Ident fLenO,
      Ident fMba, Ident fillLoop, Ident voidId, Ident unitCon) {
    return new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(fI), new VarArg(fMut)), INT1, null),
        new Binder(m, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(),
                new CaseE(
                    new OpE(primop("xorI#"),
                        List.of(new VarArg(bv), new LitArg(intLit(255))), INT1, null),
                    new Binder(bvm, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        eqStoreByte(bvm, w, w8, st, i1, fI, fSeedO, fMut, fLenO, fMba,
                            fillLoop, voidId, unitCon))))),
            new Alt("default", null, null, List.of(),
                eqStoreByte(bv, w, w8, st, i1, fI, fSeedO, fMut, fLenO, fMba,
                    fillLoop, voidId, unitCon))));
  }

  private static Expr eqStoreByte(Ident bv, Ident w, Ident w8, Ident st, Ident i1,
      Ident fI, Ident fSeedO, Ident fMut, Ident fLenO, Ident fMba, Ident fillLoop,
      Ident voidId, Ident unitCon) {
    return new CaseE(
        new OpE(primop("int2Word#"), List.of(new VarArg(bv)), WORD1, null),
        new Binder(w, WORD1, false), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("wordToWord8#"), List.of(new VarArg(w)), WORD8_1, null),
                new Binder(w8, WORD8_1, false), primAlt(Rep.WORD8),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("writeWord8Array#"),
                            List.of(new VarArg(fMba), new VarArg(fI), new VarArg(w8),
                                new VarArg(voidId)),
                            List.of(), null),
                        new Binder(st, List.of(), false),
                        new AltType("multi", 0, null, null),
                        List.of(new Alt("data", unitCon, null, List.of(),
                            new CaseE(
                                new OpE(primop("+#"),
                                    List.of(new VarArg(fI), new LitArg(intLit(1))),
                                    INT1, null),
                                new Binder(i1, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new App(fillLoop, List.of(
                                        new VarArg(i1), new VarArg(fSeedO),
                                        new VarArg(fMut), new VarArg(fLenO),
                                        new VarArg(fMba)))))))))))))));
  }

  /**
   * Companion {@code Data.ByteString.Internal.Type} doc providing the
   * real {@code $wunsafePackLenBytes} (for unoptimized control jars) and a
   * real {@code $wcompareBytes} (equal-length fast path plus length tiebreak).
   */
  private static Doc buildByteStringCompanionDoc() {
    String u = "bytestring-0.12.2.0";
    String m = "Data.ByteString.Internal.Type";
    Ident listTy = tyId("ghc-internal", "GHC.Internal.Types", "List");
    Ident ordTy = tyId("ghc-internal", "GHC.Internal.Types", "Ordering");
    Ident w8Ty = tyId("ghc-internal", "GHC.Internal.Word", "Word8");

    Ident nilCon = conId("ghc-internal", "GHC.Internal.Types", "[]");
    Ident colonCon = conId("ghc-internal", "GHC.Internal.Types", ":");
    Ident w8Con = conId("ghc-internal", "GHC.Internal.Word", "W8#");
    Ident mkSoloCon = conId("ghc-internal", "GHC.Internal.Types", "MkSolo#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident tup3Con = conId("ghc-internal", "GHC.Internal.Types", "(#,,#)");
    Ident ltCon = conId("ghc-internal", "GHC.Internal.Types", "LT");
    Ident eqCon = conId("ghc-internal", "GHC.Internal.Types", "EQ");
    Ident gtCon = conId("ghc-internal", "GHC.Internal.Types", "GT");

    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());
    // The fixture declares EQ but not LT/GT; the companion $wcompareBytes
    // needs descriptors for all three Ordering constructors.
    Constructor eqCtor = null;
    for (Constructor c : ctors.values()) {
      if ("EQ".equals(c.id().name())) {
        eqCtor = c;
        break;
      }
    }
    if (eqCtor != null) {
      Constructor ltCtor = new Constructor(
          conId("ghc-internal", "GHC.Internal.Types", "LT"),
          eqCtor.tycon(), 1, eqCtor.repArity(), List.copyOf(eqCtor.fieldReps()), null);
      Constructor gtCtor = new Constructor(
          conId("ghc-internal", "GHC.Internal.Types", "GT"),
          eqCtor.tycon(), 3, eqCtor.repArity(), List.copyOf(eqCtor.fieldReps()), null);
      ctors.putIfAbsent(ltCtor.id().key(), ltCtor);
      ctors.putIfAbsent(gtCtor.id().key(), gtCtor);
    }

    Ident realWorldId = extId("ghc-internal", "GHC.Internal.Prim", "realWorld#");
    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Map<String, External> exts = new LinkedHashMap<>();
    exts.put(realWorldId.key(), realFixtureDoc.externals().get(realWorldId.key()));
    exts.put(voidId.key(), realFixtureDoc.externals().get(voidId.key()));

    // fillLoop(mba :: MutableByteArray#, i :: Int#, xs :: [Word8]).
    Ident fillLoop = topId(u, m, "fillLoop");
    Ident fMba = lid("cMba", 1);
    Ident fI = lid("cI", 2);
    Ident fXs = lid("cXs", 3);
    Ident fW = lid("cW", 4);
    Ident fHd = lid("cHd", 5);
    Ident fTl = lid("cTl", 6);
    Ident fHw = lid("cHw", 7);
    Ident fB = lid("cB", 8);
    Ident fSt = lid("cSt", 9);
    Ident fI1 = lid("cI1", 10);

    Expr writeAndRec = new CaseE(
        new OpE(primop("writeWord8Array#"),
            List.of(new VarArg(fMba), new VarArg(fI), new VarArg(fB), new VarArg(voidId)),
            List.of(), null),
        new Binder(fSt, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(fI), new LitArg(intLit(1))), INT1, null),
                new Binder(fI1, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(fillLoop, List.of(
                        new VarArg(fMba), new VarArg(fI1), new VarArg(fTl)))))))));
    Expr unboxHd = new CaseE(
        new App(fHd, List.of()), new Binder(fHw, LIFTED1, false),
        new AltType("alg", 0, w8Ty, null),
        List.of(new Alt("data", w8Con, null, List.of(new Binder(fB, WORD8_1, false)), writeAndRec)));
    Expr fillBody = new CaseE(
        new App(fXs, List.of()), new Binder(fW, LIFTED1, false),
        new AltType("alg", 0, listTy, null),
        List.of(
            new Alt("data", nilCon, null, List.of(), new App(fMba, List.of())),
            new Alt("data", colonCon, null,
                List.of(new Binder(fHd, LIFTED1, false), new Binder(fTl, LIFTED1, false)),
                unboxHd)));
    Bind fillB = new Bind(new Binder(fillLoop, UNLIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(fMba, UNLIFTED1, false), new Binder(fI, INT1, false),
                new Binder(fXs, LIFTED1, false)),
            fillBody, UNLIFTED1, false));

    Ident packFn = topId(u, m, "$wunsafePackLenBytes");
    Ident pLen = lid("pLen", 20);
    Ident pXs = lid("pXs", 21);
    Ident pDummy = lid("pDummy", 22);
    Ident pMba = lid("pMba", 23);
    Ident pDone = lid("pDone", 24);
    Ident pAddr = lid("pAddr", 25);

    Expr retTup = new ConE(tup3Con,
        List.of(new VarArg(pAddr), new VarArg(pDone), new VarArg(pLen)),
        List.of());
    Expr contents = new CaseE(
        new OpE(primop("mutableByteArrayContents#"), List.of(new VarArg(pDone)), ADDR1, null),
        new Binder(pAddr, ADDR1, false), primAlt(Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), retTup)));
    Expr runFill = new CaseE(
        new App(fillLoop, List.of(new VarArg(pMba), new LitArg(intLit(0)), new VarArg(pXs))),
        new Binder(pDone, UNLIFTED1, false), new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), contents)));
    Expr alloc = new CaseE(
        new OpE(primop("newPinnedByteArray#"),
            List.of(new VarArg(pLen), new VarArg(realWorldId)), UNLIFTED1, null),
        new Binder(pDummy, UNLIFTED1, false), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon, null, List.of(new Binder(pMba, UNLIFTED1, false)), runFill)));
    Bind packB = new Bind(new Binder(packFn, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(pLen, INT1, false), new Binder(pXs, LIFTED1, false)),
            alloc, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), false));

    // cmpLoop(a1,a2,len,i) :: Ordering over the shared length prefix.
    Ident cmpLoop = topId(u, m, "cmpLoop");
    Ident kA1 = lid("kA1", 30);
    Ident kA2 = lid("kA2", 31);
    Ident kLen = lid("kLen", 32);
    Ident kI = lid("kI", 33);
    Ident kDone = lid("kDone", 34);
    Ident kB1 = lid("kB1", 35);
    Ident kB2 = lid("kB2", 36);
    Ident kW1 = lid("kW1", 37);
    Ident kW2 = lid("kW2", 38);
    Ident kE = lid("kE", 39);
    Ident kI1 = lid("kI1", 40);
    Ident kL = lid("kL", 41);

    Expr cmpRec = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(kI), new LitArg(intLit(1))), INT1, null),
        new Binder(kI1, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(cmpLoop, List.of(new VarArg(kA1), new VarArg(kA2),
                new VarArg(kLen), new VarArg(kI1))))));
    Expr cmpBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(kI), new VarArg(kLen)), INT1, null),
        new Binder(kDone, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(),
                new ConE(eqCon, List.of(), List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("indexWord8OffAddr#"),
                        List.of(new VarArg(kA1), new VarArg(kI)), WORD8_1, null),
                    new Binder(kB1, WORD8_1, false), primAlt(Rep.WORD8),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("indexWord8OffAddr#"),
                                List.of(new VarArg(kA2), new VarArg(kI)), WORD8_1, null),
                            new Binder(kB2, WORD8_1, false), primAlt(Rep.WORD8),
                            List.of(new Alt("default", null, null, List.of(),
                                new CaseE(
                                    new OpE(primop("word8ToWord#"),
                                        List.of(new VarArg(kB1)), WORD1, null),
                                    new Binder(kW1, WORD1, false), primAlt(Rep.WORD),
                                    List.of(new Alt("default", null, null, List.of(),
                                        new CaseE(
                                            new OpE(primop("word8ToWord#"),
                                                List.of(new VarArg(kB2)), WORD1, null),
                                            new Binder(kW2, WORD1, false),
                                            primAlt(Rep.WORD),
                                            List.of(new Alt("default", null, null,
                                                List.of(),
                                                new CaseE(
                                                    new OpE(primop("eqWord#"),
                                                        List.of(new VarArg(kW1),
                                                            new VarArg(kW2)),
                                                        INT1, null),
                                                    new Binder(kE, INT1, false),
                                                    primAlt(Rep.INT),
                                                    List.of(
                                                        new Alt("default", null, null,
                                                            List.of(), cmpRec),
                                                        new Alt("lit", null, intLit(0),
                                                            List.of(),
                                                            new CaseE(
                                                                new OpE(
                                                                    primop("ltWord#"),
                                                                    List.of(new VarArg(
                                                                        kW1),
                                                                        new VarArg(
                                                                            kW2)),
                                                                    INT1, null),
                                                                new Binder(kL, INT1,
                                                                    false),
                                                                primAlt(Rep.INT),
                                                                List.of(
                                                                    new Alt("lit", null,
                                                                        intLit(1),
                                                                        List.of(),
                                                                        new ConE(ltCon,
                                                                            List.of(),
                                                                            List.of())),
                                                                    new Alt("default",
                                                                        null, null,
                                                                        List.of(),
                                                                        new ConE(gtCon,
                                                                            List.of(),
                                                                            List.of()))))))))))))))))))))));
    Bind cmpLoopB = new Bind(new Binder(cmpLoop, LIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(kA1, ADDR1, false), new Binder(kA2, ADDR1, false),
                new Binder(kLen, INT1, false), new Binder(kI, INT1, false)),
            cmpBody, LIFTED1, false));

    Ident cmpFn = topId(u, m, "$wcompareBytes");
    Ident qA1 = lid("qA1", 50);
    Ident qF1 = lid("qF1", 51);
    Ident qL1 = lid("qL1", 52);
    Ident qA2 = lid("qA2", 53);
    Ident qF2 = lid("qF2", 54);
    Ident qL2 = lid("qL2", 55);
    Ident qE = lid("qE", 56);
    Ident qL = lid("qL", 57);

    Expr cmpTopBody = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(qL1), new VarArg(qL2)), INT1, null),
        new Binder(qE, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(),
                new App(cmpLoop, List.of(new VarArg(qA1), new VarArg(qA2),
                    new VarArg(qL1), new LitArg(intLit(0))))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("<#"),
                        List.of(new VarArg(qL1), new VarArg(qL2)), INT1, null),
                    new Binder(qL, INT1, false), primAlt(Rep.INT),
                    List.of(
                        new Alt("lit", null, intLit(1), List.of(),
                            new ConE(ltCon, List.of(), List.of())),
                        new Alt("default", null, null, List.of(),
                            new ConE(gtCon, List.of(), List.of())))))));
    Bind cmpB = new Bind(new Binder(cmpFn, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(qA1, ADDR1, false), new Binder(qF1, LIFTED1, false),
                new Binder(qL1, INT1, false), new Binder(qA2, ADDR1, false),
                new Binder(qF2, LIFTED1, false), new Binder(qL2, INT1, false)),
            cmpTopBody, LIFTED1, false));

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(true, List.of(fillB, packB, cmpLoopB, cmpB))),
        ctors, tycons, exts, new Interface("55555555555555555555555555555555", Map.of()));
  }

  // ------------------------------------------------ Helpers
  private static Map<String, byte[]> compileWithBoot(Path work, String tag, Doc mainDoc,
      String optFlag) throws Exception {
    Path docPath = work.resolve(tag + ".jstg.json");
    Files.writeString(docPath, Writer.write(mainDoc));
    Path rawJar = work.resolve(tag + ".raw.jar");
    List<String> argv = new ArrayList<>(List.of(
        optFlag,
        "--jar", rawJar.toString(),
        "--boot-docs", bootDocsDir.toString(),
        docPath.toString()));
    if ("W28GS2CA".equals(mainDoc.module()) || "W28GS2CEq".equals(mainDoc.module())) {
      Doc bsCompanion = buildByteStringCompanionDoc();
      JstgVerify.verify(bsCompanion);
      Path bsPath = work.resolve(tag + ".bs.jstg.json");
      Files.writeString(bsPath, Writer.write(bsCompanion));
      argv.add(bsPath.toString());
    }
    int rc = Main.run(argv.toArray(new String[0]));
    check(rc == 0, "s2c.compile-" + tag);
    if (cachedBootEntries == null) {
      cachedBootEntries = jarEntries(bootJarPath);
    }
    Map<String, byte[]> entries = new LinkedHashMap<>(cachedBootEntries);
    entries.putAll(jarEntries(rawJar));
    return entries;
  }

  private static long execInt2(Info info, long a0, long a1) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(8, 8)) {
      throw new IllegalStateException("reserve");
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.w[1] = a1;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long execInt4(Info info, long a0, long a1, long a2, long a3) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(8, 8)) {
      throw new IllegalStateException("reserve");
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.w[1] = a1;
    f.w[2] = a2;
    f.w[3] = a3;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static Map<String, byte[]> jarEntries(Path jar) throws Exception {
    Map<String, byte[]> out = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        String n = e.getName();
        if (n.endsWith(".class") || n.endsWith(".link.json")) {
          try (var in = jf.getInputStream(e)) {
            out.put(n, in.readAllBytes());
          }
        }
      }
    }
    return out;
  }

  private static int countOccurrences(String haystack, String needle) {
    int count = 0;
    int idx = 0;
    while ((idx = haystack.indexOf(needle, idx)) >= 0) {
      count++;
      idx += needle.length();
    }
    return count;
  }

  private static Ident topId(String unit, String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, mod, "v", name, null, -1);
  }

  private static Ident extId(String unit, String mod, String name) {
    return topId(unit, mod, name);
  }

  private static Ident conId(String unit, String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, mod, "d", name, null, -1);
  }

  private static Ident tyId(String unit, String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, mod, "t", name, null, -1);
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

  private static Lit intLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  private static Lit numLit(String type, String val) {
    return new Lit("number", type, val, null, null, null, null, null);
  }

  private static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }
}

