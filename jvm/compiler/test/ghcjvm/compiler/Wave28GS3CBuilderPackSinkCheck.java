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
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.management.ManagementFactory;
import java.lang.management.ThreadMXBean;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28G Stage-3C verification: direct {@code ByteString.Builder} buffer
 * sink for pack sites ({@code bytestring-pack-builder-sink}). The fused
 * {@code sff_pack_loop} worker writes the 32 record bytes directly into the
 * Builder chunk on the fast path; the original allocation survives only on
 * the cold chunk-overflow path.
 */
public final class Wave28GS3CBuilderPackSinkCheck {
  private Wave28GS3CBuilderPackSinkCheck() {}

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
      gate3BuilderSinkParityAllocAndRefusal();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28GS3CBuilderPackSinkCheck: " + passed + "/" + total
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
    check(fixturePath != null && Files.isRegularFile(fixturePath), "s3c.fixture-present");
    bootDocsDir = firstExisting(BOOT_DOCS_CANDIDATES);
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir), "s3c.boot-docs-present");
    closureDocsDir = firstExisting(CLOSURE_DOCS_CANDIDATES);
    check(closureDocsDir != null && Files.isDirectory(closureDocsDir), "s3c.closure-docs-present");
    bootJarPath = firstExisting(BOOT_JAR_CANDIDATES);
    check(bootJarPath != null && Files.isRegularFile(bootJarPath), "s3c.boot-archive-present");
    if (fixturePath == null || bootDocsDir == null || closureDocsDir == null || bootJarPath == null) {
      throw new IllegalStateException("missing s3c test inputs");
    }
  }

  // ------------------------------------------------ Gate 1: real fixture
  private static void gate1RealFixture() throws Exception {
    Doc raw = Reader.read(Files.readAllBytes(fixturePath));
    realFixtureDoc = raw;
    JstgVerify.verify(raw);
    ok("s3c.real-verify-pre");

    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(raw, "default", ctx);
    JstgVerify.verify(opt);
    ok("s3c.real-verify-post");

    String postText = Writer.write(opt);
    Doc reparsed = Reader.read(postText.getBytes(StandardCharsets.UTF_8));
    JstgVerify.verify(reparsed);
    check(Writer.write(reparsed).equals(postText), "s3c.real-writer-roundtrip");

    Map<String, Long> counters = ctx.statsFor("stream-fold").counters();
    long sunk = counters.getOrDefault("rewrote/bytestring-pack-builder-sink", 0L);
    long counted = counters.getOrDefault("rewrote/bytestring-pack-counted", 0L);
    long eqSink = counters.getOrDefault("rewrote/bytestring-pack-eq-sink", 0L);
    System.out.println("info s3c.real-stream-fold sunk=" + sunk + " counted=" + counted
        + " eqSink=" + eqSink);
    check(sunk >= 1L, "s3c.real-rewrote-builder-sink-ge1");
    check(counted == 2L, "s3c.real-rewrote-counted-2");
    check(eqSink >= 1L, "s3c.real-rewrote-eq-sink-ge1");

    int pinned = countOccurrences(postText, "\"newPinnedByteArray#\"");
    System.out.println("info s3c.real-newPinned-count=" + pinned);
    check(pinned == 1, "s3c.real-only-one-newPinned");

    check(zeroCopyInWeta(opt), "s3c.real-zero-copy-in-weta");
  }

  /** True when no {@code $weta} closure body mentions the copy primop. */
  private static boolean zeroCopyInWeta(Doc doc) {
    List<Boolean> ok = new ArrayList<>(List.of(true));
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup g)) {
        continue;
      }
      for (Bind b : g.binds()) {
        checkWetaBody(b.rhs(), ok);
      }
    }
    return ok.get(0);
  }

  private static void checkWetaBody(Rhs rhs, List<Boolean> ok) {
    if (rhs instanceof Closure cl) {
      checkWetaExpr(cl.body(), false, ok);
    }
  }

  private static void checkWetaExpr(Expr e, boolean inWeta, List<Boolean> ok) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        boolean isWeta = b.binder().id().name().contains("weta")
            || b.binder().id().name().contains("eta");
        if (b.rhs() instanceof Closure cl) {
          checkWetaExpr(cl.body(), isWeta, ok);
        }
      }
      checkWetaExpr(l.body(), inWeta, ok);
      return;
    }
    if (e instanceof CaseE c) {
      if (inWeta && c.scrut() instanceof OpE o && "primop".equals(o.op().k())
          && "copyAddrToAddrNonOverlapping#".equals(o.op().name())) {
        ok.set(0, false);
      }
      checkWetaExpr(c.scrut(), inWeta, ok);
      for (Alt a : c.alts()) {
        checkWetaExpr(a.rhs(), inWeta, ok);
      }
      return;
    }
    if (e instanceof TickE t) {
      checkWetaExpr(t.body(), inWeta, ok);
    }
  }

  // ------------------------------------------------ Gate 2: compile + Loader
  private static void gate2CompileJvmDirect() throws Exception {
    Path work = Files.createTempDirectory("s3c-real-");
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
    check(status == 0, "s3c.real-main-compile");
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
    check(verified >= 1, "s3c.real-loader-verify");
    check(hasLoop0 && hasLoop1, "s3c.real-both-pack-loops-jvmDirect");
  }

  // ------------------------------------------------ Gate 3: synthetic builder sink
  private static void gate3BuilderSinkParityAllocAndRefusal() throws Exception {
    Doc doc = buildBuilderDoc(false);
    JstgVerify.verify(doc);
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    JstgVerify.verify(opt);
    Map<String, Long> counters = ctx.statsFor("stream-fold").counters();
    long sunk = counters.getOrDefault("rewrote/bytestring-pack-builder-sink", 0L);
    long counted = counters.getOrDefault("rewrote/bytestring-pack-counted", 0L);
    System.out.println("info s3c.synth sunk=" + sunk + " counted=" + counted);
    check(sunk >= 1L, "s3c.synth-rewrote-builder-sink-ge1");
    check(counted == 1L, "s3c.synth-rewrote-counted-1");
    String postText = Writer.write(opt);
    check(postText.contains("\"sff_pack_loop\""), "s3c.synth-has-pack-loop");
    check(zeroCopyInWeta(opt), "s3c.synth-zero-copy-in-weta");

    Path work = Files.createTempDirectory("s3c-synth-");
    Map<String, byte[]> preMap = compileWithBoot(work, "preC", doc, "--opt-jstg=none");
    Map<String, byte[]> postMap = compileWithBoot(work, "postC", doc, "--opt-jstg=default");
    long seed = 12345L;
    long oracle = javaBuilderOracle(seed, 500);
    long preVal;
    long postVal;
    {
      Linker preLinker = new Linker(preMap);
      Info preInfo = preLinker.link("W28GS3C", "runBuilder", 1, List.of("int"), List.of("int"));
      preVal = execInt1(preInfo, seed);
    }
    preMap = null;
    System.gc();
    {
      Linker postLinker = new Linker(postMap);
      Info postInfo = postLinker.link("W28GS3C", "runBuilder", 1, List.of("int"), List.of("int"));
      postVal = execInt1(postInfo, seed);
    }
    postMap = null;
    System.gc();
    check(preVal == postVal && postVal == oracle,
        "s3c.builder-parity-500 (pre=" + preVal + " post=" + postVal + " oracle=" + oracle + ")");

    com.sun.management.ThreadMXBean mx;
    try {
      mx = (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
      mx.setThreadAllocatedMemoryEnabled(true);
    } catch (Exception ex) {
      check(false, "s3c.alloc-supported");
      return;
    }
    ok("s3c.alloc-supported");
    Map<String, byte[]> preMap2 = compileWithBoot(work, "preD", doc, "--opt-jstg=none");
    Map<String, byte[]> postMap2 = compileWithBoot(work, "postD", doc, "--opt-jstg=default");
    Linker preL2 = new Linker(preMap2);
    Info preI2 = preL2.link("W28GS3C", "runBuilder", 1, List.of("int"), List.of("int"));
    Linker postL2 = new Linker(postMap2);
    Info postI2 = postL2.link("W28GS3C", "runBuilder", 1, List.of("int"), List.of("int"));
    execInt1(preI2, seed);
    execInt1(postI2, seed);
    long tid = Thread.currentThread().threadId();
    long b0 = mx.getThreadAllocatedBytes(tid);
    execInt1(preI2, seed);
    long b1 = mx.getThreadAllocatedBytes(tid);
    execInt1(postI2, seed);
    long b2 = mx.getThreadAllocatedBytes(tid);
    long preAlloc = b1 - b0;
    long postAlloc = b2 - b1;
    System.out.println("info s3c.alloc pre=" + preAlloc + " post=" + postAlloc);
    check(preAlloc > 0 && postAlloc >= 0, "s3c.alloc-measured");
    check(postAlloc * 5L <= preAlloc, "s3c.alloc-reduction-ge80");

    Doc escDoc = buildBuilderDoc(true);
    JstgVerify.verify(escDoc);
    OptCtx escCtx = new OptCtx(true, 4);
    Doc escOpt = JstgOpt.run(escDoc, "default", escCtx);
    JstgVerify.verify(escOpt);
    Map<String, Long> escCounters = escCtx.statsFor("stream-fold").counters();
    check(escCounters.getOrDefault("rewrote/bytestring-pack-builder-sink", 0L) == 0L,
        "s3c.synth-escape-no-builder-sink");
    check(escCounters.getOrDefault("rewrote/bytestring-pack-counted", 0L) == 1L,
        "s3c.synth-escape-still-counted");
  }

  private static long javaBuilderOracle(long seed, int records) {
    long acc = 0L;
    for (int r = 0; r < records; r++) {
      long s = seed + r;
      for (int idx = 0; idx <= 31; idx++) {
        long b = (idx == 0) ? 0L : (((idx * 7L) ^ s) & 0xFFL);
        acc += b;
      }
    }
    return acc;
  }

  // ------------------------------------------------ Synthetic builder doc
  // One counted 32B pack site consumed by a Builder-style chunk writer.
  // When {@code escape} is set, the fast continuation references the packed
  // triple binder, forcing the builder-sink refusal path.
  private static Doc buildBuilderDoc(boolean escape) {
    String u = "main";
    String m = "W28GS3C";
    Ident listTy = tyId("ghc-internal", "GHC.Internal.Types", "List");

    Ident nilCon = conId("ghc-internal", "GHC.Internal.Types", "[]");
    Ident colonCon = conId("ghc-internal", "GHC.Internal.Types", ":");
    Ident w8Con = conId("ghc-internal", "GHC.Internal.Word", "W8#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident tup3Con = conId("ghc-internal", "GHC.Internal.Types", "(#,,#)");
    Ident bsCon = conId("bytestring-0.12.2.0", "Data.ByteString.Internal.Type", "BS");
    Ident plainPtrCon = conId("ghc-internal", "GHC.Internal.ForeignPtr", "PlainPtr");
    Ident mkSoloCon = conId("ghc-internal", "GHC.Internal.Types", "MkSolo#");

    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());

    Ident realWorldId = extId("ghc-internal", "GHC.Internal.Prim", "realWorld#");
    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Ident wlenAccId = extId("ghc-internal", "GHC.Internal.List", "$wlenAcc");
    Ident packId = extId("bytestring-0.12.2.0", "Data.ByteString.Internal.Type",
        "$wunsafePackLenBytes");
    Map<String, External> exts = new LinkedHashMap<>(realFixtureDoc.externals());

    Ident bsTy = tyId("bytestring-0.12.2.0", "Data.ByteString.Internal.Type", "ByteString");

    Ident lvlZero = topId(u, m, "lvlZero");
    Bind lvlZeroB = new Bind(new Binder(lvlZero, LIFTED1, false),
        new ConRhs("none", w8Con, List.of(new LitArg(numLit("word8", "0"))), List.of()));

    // Counted producer prod(idx :: Int#, seed :: Int#) :: [Word8], bytes 0..31.
    Ident prod = topId(u, m, "prod");
    Ident idx = lid("bIdx", 1);
    Ident seed = lid("bSeed", 2);
    Ident hdTh = lid("bHd", 3);
    Ident tlTh = lid("bTl", 4);
    Ident sub = lid("bSub", 5);
    Ident mul = lid("bMul", 6);
    Ident xored = lid("bXor", 7);
    Ident wd = lid("bWd", 8);
    Ident w8v = lid("bW8", 9);
    Ident tWild = lid("bTw", 10);
    Ident nextIdx = lid("bNext", 11);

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

    // Pure per-record checksum recSum(seedR) :: Int# (no allocation).
    Ident recSum = topId(u, m, "recSum");
    Ident recLoop = topId(u, m, "recLoop");
    Ident rlI = lid("rI", 20);
    Ident rlSeed = lid("rSeed", 21);
    Ident rlAcc = lid("rAcc", 22);
    Ident rlCmp = lid("rCmp", 23);
    Ident rlSub = lid("rSub", 24);
    Ident rlMul = lid("rMul", 25);
    Ident rlXor = lid("rXor", 26);
    Ident rlAnd = lid("rAnd", 27);
    Ident rlW = lid("rW", 28);
    Ident rlI2 = lid("rI2", 29);
    Ident rlAcc2 = lid("rAcc2", 30);
    Ident rsArg = lid("rsArg", 31);
    Ident rlI2Z = lid("rI2Z", 32);

    Expr recStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(rlAcc), new VarArg(rlAnd)), INT1, null),
        new Binder(rlAcc2, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(rlI), new LitArg(intLit(1))), INT1, null),
                new Binder(rlI2, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(recLoop, List.of(new VarArg(rlI2), new VarArg(rlSeed),
                        new VarArg(rlAcc2)))))))));
    Expr recByte = new CaseE(
        new OpE(primop("andI#"),
            List.of(new VarArg(rlXor), new LitArg(intLit(255))), INT1, null),
        new Binder(rlAnd, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), recStep)));
    Expr recBody = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(rlI), new LitArg(intLit(0))), INT1, null),
        new Binder(rlSub, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(0), List.of(),
                new CaseE(
                    new OpE(primop("+#"),
                        List.of(new VarArg(rlI), new LitArg(intLit(1))), INT1, null),
                    new Binder(rlI2Z, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(recLoop, List.of(new VarArg(rlI2Z), new VarArg(rlSeed),
                            new VarArg(rlAcc))))))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("*#"),
                        List.of(new VarArg(rlI), new LitArg(intLit(7))), INT1, null),
                    new Binder(rlMul, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("xorI#"),
                                List.of(new VarArg(rlMul), new VarArg(rlSeed)), INT1, null),
                            new Binder(rlXor, INT1, false), primAlt(Rep.INT),
                            List.of(new Alt("default", null, null, List.of(), recByte)))))))));
    Expr recLoopBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(rlI), new LitArg(intLit(32))), INT1, null),
        new Binder(rlCmp, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(rlAcc, List.of())),
            new Alt("default", null, null, List.of(), recBody)));
    // Drop unused word conversion binder.
    Bind recLoopB = new Bind(new Binder(recLoop, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(rlI, INT1, false), new Binder(rlSeed, INT1, false),
                new Binder(rlAcc, INT1, false)),
            recLoopBody, INT1, false));
    Bind recSumB = new Bind(new Binder(recSum, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(rsArg, INT1, false)),
            new App(recLoop, List.of(new LitArg(intLit(0)), new VarArg(rsArg),
                new LitArg(intLit(0)))),
            INT1, false));

    // Chunk loop loopBuilder(i, pos, end, acc, seed, chunk) :: Int#.
    Ident loopBuilder = topId(u, m, "loopBuilder");
    Ident lI = lid("lI", 40);
    Ident lPos = lid("lPos", 41);
    Ident lEnd = lid("lEnd", 42);
    Ident lAcc = lid("lAcc", 43);
    Ident lSeed = lid("lSeed", 44);
    Ident lChunk = lid("lChunk", 45);
    Ident lCmp = lid("lCmp", 46);
    Ident lSeedR = lid("lSeedR", 47);
    Ident lBs = lid("lBs", 48);
    Ident lWeta = lid("lWeta", 49);
    Ident lWw = lid("lWw", 50);
    Ident lWw1 = lid("lWw1", 51);
    Ident lVoid = lid("lVoid", 52);
    Ident lWild = lid("lWild", 53);
    Ident lBx = lid("lBx", 54);
    Ident lBx1 = lid("lBx1", 55);
    Ident lBx2 = lid("lBx2", 56);
    Ident lLim = lid("lLim", 57);
    Ident lSpace = lid("lSpace", 58);
    Ident lSpw = lid("lSpw", 59);
    Ident lWild4 = lid("lWild4", 60);
    Ident lSt = lid("lSt", 61);
    Ident lNext = lid("lNext", 62);
    Ident lRs = lid("lRs", 63);
    Ident lAcc1 = lid("lAcc1", 64);
    Ident lI1 = lid("lI1", 65);
    Ident lWs = lid("lWs", 66);
    Ident lLen = lid("lLen", 67);
    Ident lTup = lid("lTup", 68);
    Ident lTAddr = lid("lTAddr", 69);
    Ident lTMba = lid("lTMba", 70);
    Ident lTN = lid("lTN", 71);
    Ident lSat = lid("lSat", 72);
    Ident lRsS = lid("lRsS", 73);
    Ident lAcc1S = lid("lAcc1S", 74);
    Ident lI1S = lid("lI1S", 75);
    Ident lEscT = lid("lEscT", 76);

    // Fast continuation: acc + recSum(seedR), pos += 32, i += 1.
    // When escape=true the continuation also references wild1 (refusal).
    Expr fastTail;
    {
      Expr callLoop = new App(loopBuilder, List.of(
          new VarArg(lI1), new VarArg(lNext), new VarArg(lEnd),
          new VarArg(lAcc1), new VarArg(lSeed), new VarArg(lChunk)));
      if (escape) {
        callLoop = new CaseE(
            new OpE(primop("touch#"),
                List.of(new VarArg(lWild), new VarArg(voidId)), List.of(), null),
            new Binder(lEscT, List.of(), false), new AltType("multi", 0, null, null),
            List.of(new Alt("data", unitCon, null, List.of(), callLoop)));
      }
      Expr incI = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(lI), new LitArg(intLit(1))), INT1, null),
          new Binder(lI1, INT1, false), primAlt(Rep.INT),
          List.of(new Alt("default", null, null, List.of(), callLoop)));
      Expr addAcc = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(lAcc), new VarArg(lRs)), INT1, null),
          new Binder(lAcc1, INT1, false), primAlt(Rep.INT),
          List.of(new Alt("default", null, null, List.of(), incI)));
      Expr sumCall = new CaseE(new App(recSum, List.of(new VarArg(lSeedR))),
          new Binder(lRs, INT1, false), primAlt(Rep.INT),
          List.of(new Alt("default", null, null, List.of(), addAcc)));
      fastTail = new CaseE(
          new OpE(primop("plusAddr#"),
              List.of(new VarArg(lWw), new VarArg(lBx2)), ADDR1, null),
          new Binder(lNext, ADDR1, false), primAlt(Rep.ADDR),
          List.of(new Alt("default", null, null, List.of(), sumCall)));
    }
    Expr fastCopy = new CaseE(
        new OpE(primop("copyAddrToAddrNonOverlapping#"),
            List.of(new VarArg(lBx), new VarArg(lWw), new VarArg(lBx2), new VarArg(voidId)),
            List.of(), null),
        new Binder(lWild4, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(),
            new CaseE(
                new OpE(primop("touch#"),
                    List.of(new VarArg(lBx1), new VarArg(voidId)), List.of(), null),
                new Binder(lSt, List.of(), false), new AltType("multi", 0, null, null),
                List.of(new Alt("data", unitCon, null, List.of(), fastTail))))));
    // Slow path: wrap to chunk start, same checksum (both paths execute).
    Expr slowPath = new CaseE(new App(recSum, List.of(new VarArg(lSeedR))),
        new Binder(lRsS, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(lAcc), new VarArg(lRsS)), INT1, null),
                new Binder(lAcc1S, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"),
                            List.of(new VarArg(lI), new LitArg(intLit(1))), INT1, null),
                        new Binder(lI1S, INT1, false), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new App(loopBuilder, List.of(new VarArg(lI1S),
                                new VarArg(lChunk), new VarArg(lEnd),
                                new VarArg(lAcc1S), new VarArg(lSeed),
                                new VarArg(lChunk))))))))))));
    Expr innerCheck = new CaseE(
        new OpE(primop("<=#"),
            List.of(new VarArg(lBx2), new VarArg(lSpace)), INT1, null),
        new Binder(lSpw, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), slowPath),
            new Alt("lit", null, intLit(1), List.of(), fastCopy)));
    Expr spaceCheck = new CaseE(
        new OpE(primop("minusAddr#"),
            List.of(new VarArg(lWw1), new VarArg(lWw)), INT1, null),
        new Binder(lSpace, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), innerCheck)));
    Expr bigArm = new LitE(intLit(-1));
    Expr builderBody = new CaseE(
        new OpE(primop("<=#"),
            List.of(new VarArg(lBx2), new LitArg(intLit(8160))), INT1, null),
        new Binder(lLim, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), bigArm),
            new Alt("lit", null, intLit(1), List.of(), spaceCheck)));
    Expr wetaBody = new CaseE(new App(lBs, List.of()),
        new Binder(lWild, LIFTED1, false), new AltType("alg", 0, bsTy, null),
        List.of(new Alt("data", bsCon, null,
            List.of(new Binder(lBx, ADDR1, false),
                new Binder(lBx1, LIFTED1, false),
                new Binder(lBx2, INT1, false)),
            builderBody)));
    Bind wetaB = new Bind(new Binder(lWeta, INT1, false),
        new Closure("reentrant", "none",
            List.of(lBs, lSeedR, lI, lAcc, lSeed, lChunk, lEnd),
            List.of(new Binder(lWw, ADDR1, false), new Binder(lWw1, ADDR1, false),
                new Binder(lVoid, List.of(), false)),
            wetaBody, INT1, false));

    // bs thunk: pack prod(0, seedR).
    Expr bsPackTail = new LetE(false, false,
        List.of(new Bind(new Binder(lSat, LIFTED1, false),
            new ConRhs("none", plainPtrCon, List.of(new VarArg(lTMba)), List.of()))),
        new ConE(bsCon, List.of(new VarArg(lTAddr), new VarArg(lSat), new VarArg(lTN)),
            List.of()));
    Expr bsC3 = new CaseE(
        new App(packId, List.of(new VarArg(lLen), new VarArg(lWs))),
        new Binder(lTup, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), false),
        new AltType("multi", 3, null, null),
        List.of(new Alt("data", tup3Con, null,
            List.of(new Binder(lTAddr, ADDR1, false),
                new Binder(lTMba, UNLIFTED1, false),
                new Binder(lTN, INT1, false)),
            bsPackTail)));
    Expr bsC2 = new CaseE(
        new App(wlenAccId, List.of(new VarArg(lWs), new LitArg(intLit(0)))),
        new Binder(lLen, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bsC3)));
    Expr bsC1 = new CaseE(
        new App(prod, List.of(new LitArg(intLit(0)), new VarArg(lSeedR))),
        new Binder(lWs, LIFTED1, false), new AltType("alg", 0, listTy, null),
        List.of(new Alt("default", null, null, List.of(), bsC2)));
    Bind bsB = new Bind(new Binder(lBs, LIFTED1, false),
        new Closure("updatable", "none", List.of(lSeedR), List.of(), bsC1, LIFTED1, false));

    Expr wetaCall = new App(lWeta,
        List.of(new VarArg(lPos), new VarArg(lEnd), new VarArg(voidId)));
    Expr perRecord = new LetE(false, false, List.of(bsB),
        new LetE(false, false, List.of(wetaB), wetaCall));
    Expr seedRBind = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(lSeed), new VarArg(lI)), INT1, null),
        new Binder(lSeedR, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), perRecord)));
    Expr loopBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(lI), new LitArg(intLit(500))), INT1, null),
        new Binder(lCmp, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(lAcc, List.of())),
            new Alt("default", null, null, List.of(), seedRBind)));
    Bind loopB = new Bind(new Binder(loopBuilder, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(lI, INT1, false), new Binder(lPos, ADDR1, false),
                new Binder(lEnd, ADDR1, false), new Binder(lAcc, INT1, false),
                new Binder(lSeed, INT1, false), new Binder(lChunk, ADDR1, false)),
            loopBody, INT1, false));

    // runBuilder(seed) :: Int#: 1KiB chunk, 500 records (16,000 bytes).
    Ident runBuilder = topId(u, m, "runBuilder");
    Ident rSeed = lid("rbSeed", 80);
    Ident rDummy = lid("rbDummy", 81);
    Ident rMba = lid("rbMba", 82);
    Ident rChunk = lid("rbChunk", 83);
    Ident rEnd = lid("rbEnd", 84);
    Ident rRes = lid("rbRes", 85);
    Ident rTouch = lid("rbTouch", 86);
    Expr runTail = new CaseE(
        new OpE(primop("touch#"), List.of(new VarArg(rMba), new VarArg(voidId)),
            List.of(), null),
        new Binder(rTouch, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(), new App(rRes, List.of()))));
    Expr runCall = new CaseE(
        new App(loopBuilder, List.of(new LitArg(intLit(0)), new VarArg(rChunk),
            new VarArg(rEnd), new LitArg(intLit(0)), new VarArg(rSeed), new VarArg(rChunk))),
        new Binder(rRes, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), runTail)));
    Expr runEnd = new CaseE(
        new OpE(primop("plusAddr#"),
            List.of(new VarArg(rChunk), new LitArg(intLit(1024))), ADDR1, null),
        new Binder(rEnd, ADDR1, false), primAlt(Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), runCall)));
    Expr runChunk = new CaseE(
        new OpE(primop("mutableByteArrayContents#"), List.of(new VarArg(rMba)), ADDR1, null),
        new Binder(rChunk, ADDR1, false), primAlt(Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), runEnd)));
    Expr runAlloc = new CaseE(
        new OpE(primop("newPinnedByteArray#"),
            List.of(new LitArg(intLit(1024)), new VarArg(realWorldId)), UNLIFTED1, null),
        new Binder(rDummy, UNLIFTED1, false), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon, null, List.of(new Binder(rMba, UNLIFTED1, false)),
            runChunk)));
    Bind runB = new Bind(new Binder(runBuilder, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(rSeed, INT1, false)), runAlloc, INT1, false));

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(false, List.of(lvlZeroB)),
            new BindGroup(true, List.of(prodB, recLoopB, recSumB, loopB, runB))),
        ctors, tycons, exts, new Interface("33333333333333333333333333333333", Map.of()));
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
    if ("W28GS3C".equals(mainDoc.module())) {
      Doc bsCompanion = buildByteStringCompanionDoc();
      JstgVerify.verify(bsCompanion);
      Path bsPath = work.resolve(tag + ".bs.jstg.json");
      Files.writeString(bsPath, Writer.write(bsCompanion));
      argv.add(bsPath.toString());
    }
    int rc = Main.run(argv.toArray(new String[0]));
    check(rc == 0, "s3c.compile-" + tag);
    if (cachedBootEntries == null) {
      cachedBootEntries = jarEntries(bootJarPath);
    }
    Map<String, byte[]> entries = new LinkedHashMap<>(cachedBootEntries);
    entries.putAll(jarEntries(rawJar));
    return entries;
  }

  /**
   * Minimal {@code Data.ByteString.Internal.Type} companion providing the
   * real {@code $wunsafePackLenBytes} for unoptimized control jars.
   */
  private static Doc buildByteStringCompanionDoc() {
    String u = "bytestring-0.12.2.0";
    String m = "Data.ByteString.Internal.Type";
    Ident listTy = tyId("ghc-internal", "GHC.Internal.Types", "List");
    Ident nilCon = conId("ghc-internal", "GHC.Internal.Types", "[]");
    Ident colonCon = conId("ghc-internal", "GHC.Internal.Types", ":");
    Ident w8Con = conId("ghc-internal", "GHC.Internal.Word", "W8#");
    Ident mkSoloCon = conId("ghc-internal", "GHC.Internal.Types", "MkSolo#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident tup3Con = conId("ghc-internal", "GHC.Internal.Types", "(#,,#)");
    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());
    Ident realWorldId = extId("ghc-internal", "GHC.Internal.Prim", "realWorld#");
    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Map<String, External> exts = new LinkedHashMap<>();
    exts.put(realWorldId.key(), realFixtureDoc.externals().get(realWorldId.key()));
    exts.put(voidId.key(), realFixtureDoc.externals().get(voidId.key()));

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
        new AltType("alg", 0, tyId("ghc-internal", "GHC.Internal.Word", "Word8"), null),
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

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(true, List.of(fillB, packB))),
        ctors, tycons, exts, new Interface("55555555555555555555555555555555", Map.of()));
  }

  private static long execInt1(Info info, long a0) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(8, 8)) {
      throw new IllegalStateException("reserve");
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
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
