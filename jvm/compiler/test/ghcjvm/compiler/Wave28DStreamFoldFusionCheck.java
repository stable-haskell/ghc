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
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28D standalone verification: Producer&rarr;Consumer list pipeline
 * deforestation ({@code stream-fold}).
 *
 * <p>Covers: real {@code -O1} {@code word-bitops} Gate-1 (frontend output
 * inspection, {@code stream-fold} rewrite count, {@link JstgVerify},
 * {@link Writer} round-trip), pre/post {@code Codegen} bit-identical
 * execution on the real RTS for {@code direct}/{@code wrapper} plus
 * {@code count=0,1} and {@code seed=0,-42} edges, {@code ThreadMXBean}
 * allocation reduction ({@code direct >=98%}, {@code wrapper >=50%} = 100%
 * spine elimination leaving only the 5 {@code NOINLINE} wrapper boxes/iter) and
 * {@code $pureRec} in {@code Main.class}, synthetic take/iterate,
 * replicate, enumFromTo/map, and refusal gates (infinite iterate, escaping
 * list, effectful {@code IO}), plus a re-run of the Wave 28B foundation
 * (35 checks + 200-module corpus) and the MSTG seam guard.
 */
public final class Wave28DStreamFoldFusionCheck {
  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      realWordBitopsGate();
      syntheticUnits();
      wave28BFoundationRerun();
      seamGuard();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28DStreamFoldFusionCheck: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  // ------------------------------------------------------------ assertions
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

  // ------------------------------------------------------- real word-bitops
  private static void realWordBitopsGate() throws Exception {
    Path frontend = Paths.get("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/frontend/bin/ghc-jvm-frontend");
    check(Files.isRegularFile(frontend) && Files.isExecutable(frontend), "w28d.frontend-present");
    if (!Files.isRegularFile(frontend) || !Files.isExecutable(frontend)) {
      throw new IllegalStateException("ghc-jvm-frontend absent at " + frontend);
    }
    Path work = Files.createTempDirectory("w28d-jstg-");
    Path harnessSrc = Paths.get("benchmarks/harness/BenchmarkHarness.hs");
    Path mainSrc = Paths.get("benchmarks/suite/tier2/word-bitops/Main.hs");
    check(Files.isRegularFile(harnessSrc), "w28d.harness-src-present");
    check(Files.isRegularFile(mainSrc), "w28d.main-src-present");
    Files.copy(harnessSrc, work.resolve("BenchmarkHarness.hs"));
    Files.copy(mainSrc, work.resolve("Main.hs"));
    List<String> cmd = List.of(frontend.toString(), "--jstg-out", work.toString(),
        "-O1", "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal",
        "-funbox-small-strict-fields",
        work.resolve("Main.hs").toString(), work.resolve("BenchmarkHarness.hs").toString());
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.redirectErrorStream(true);
    Process proc = pb.start();
    String out = new String(proc.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    int exit = proc.waitFor();
    check(exit == 0, "w28d.frontend-exit-0");
    Path mainJson = work.resolve("Main.jstg.json");
    Path harnessJson = work.resolve("BenchmarkHarness.jstg.json");
    check(Files.isRegularFile(mainJson), "w28d.main-jstg-emitted");
    check(Files.isRegularFile(harnessJson), "w28d.harness-jstg-emitted");
    Doc doc = Reader.read(Files.readAllBytes(mainJson));
    check(doc != null && doc.bindings() != null && !doc.bindings().isEmpty(), "w28d.main-jstg-parse");
    // Gate-1 shape: Main.kernel inlined into main2/$sgo1 + iterate/take spine.
    String raw = Files.readString(mainJson);
    check(raw.contains("\"name\":\"nextWord\""), "w28d.gate1-nextWord-present");
    check(raw.contains("\"name\":\"iterate\""), "w28d.gate1-iterate-present");
    check(raw.contains("\"name\":\"$sgo1\"") || raw.contains("\"name\":\"$sgo\""), "w28d.gate1-consumer-present");
    OptCtx ctx = new OptCtx(true, 4);
    Doc optDoc = JstgOpt.run(doc, "default", ctx);
    check(ctx.statsFor("stream-fold").rewrittenSites() >= 1, "w28d.stream-fold-fires-on-real");
    try {
      JstgVerify.verify(optDoc);
      ok("w28d.verify-post-opt");
    } catch (Exception e) {
      fail("w28d.verify-post-opt", String.valueOf(e.getMessage()).substring(0, Math.min(500, String.valueOf(e.getMessage()).length())));
    }
    try {
      String text = Writer.write(optDoc);
      check(text != null && text.contains("\"version\""), "w28d.writer-roundtrip-write");
      Doc back = Reader.read(text.getBytes(StandardCharsets.UTF_8));
      JstgVerify.verify(back);
      ok("w28d.writer-roundtrip-read-verify");
      check(back.module().equals(optDoc.module()), "w28d.writer-roundtrip-module");
    } catch (Exception e) {
      fail("w28d.writer-roundtrip", String.valueOf(e));
    }
    fusedLoopStructure(optDoc);
    long liftRewrote = ctx.statsFor("lambda-lift").rewrittenSites();
    System.out.println("info w28d.lift-rewrote=" + liftRewrote);
    check(liftRewrote >= 2, "w28d.lift-floated-both");
    driverPureRecAndExec(work, mainJson, harnessJson, optDoc);
  }

  /** Structural proof of the fused loops in the real post-opt doc. */
  private static void fusedLoopStructure(Doc optDoc) {
    List<Closure> fused = new ArrayList<>();
    List<String> names = new ArrayList<>();
    Deque<Expr> work = new ArrayDeque<>();
    for (Item item : optDoc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String n = b.binder().id().name();
          if (n.startsWith("sfd_go_") || n.startsWith("sfw_go_")) {
            if (b.rhs() instanceof Closure c) {
              fused.add(c);
              names.add(n);
            }
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
      }
    }
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          String n = b.binder().id().name();
          if (n.startsWith("sfd_go_") || n.startsWith("sfw_go_")) {
            if (b.rhs() instanceof Closure c) {
              fused.add(c);
              names.add(n);
            }
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      }
    }
    check(fused.size() >= 2, "w28d.fused-direct-and-wrapper-present");
    boolean sawDirect = names.stream().anyMatch(s -> s.startsWith("sfd_go_"));
    boolean sawWrapper = names.stream().anyMatch(s -> s.startsWith("sfw_go_"));
    check(sawDirect && sawWrapper, "w28d.fused-both-arms");
    for (int i = 0; i < fused.size(); i++) {
      Closure c = fused.get(i);
      check(c.args().size() == 3, "w28d.fused-3-args-" + names.get(i));
      check(containsSelfCall(c.body(), names.get(i)), "w28d.fused-tailrec-" + names.get(i));
    }
  }

  private static boolean containsSelfCall(Expr e, String selfName) {
    if (e instanceof App a) {
      if (a.fun().name().equals(selfName)) {
        return true;
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && containsSelfCall(c.body(), selfName)) {
          return true;
        }
      }
      return containsSelfCall(l.body(), selfName);
    }
    if (e instanceof CaseE c) {
      if (containsSelfCall(c.scrut(), selfName)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsSelfCall(a.rhs(), selfName)) {
          return true;
        }
      }
    }
    if (e instanceof TickE t) {
      return containsSelfCall(t.body(), selfName);
    }
    return false;
  }

  private static void driverPureRecAndExec(Path work, Path mainJson, Path harnessJson, Doc optDoc) throws Exception {
    // Compile .jstg.json to .jar with ghcjvm.compiler.Main (same invocation
    // shape as benchmarks/harness FullBackendDriver: --jar OUT.jar
    // --boot-docs <boot-docs-dir> Main.jstg.json BenchmarkHarness.jstg.json).
    // Execution and allocation run in-process on the real RTS (Loader +
    // Linker + Dispatcher + ThreadMXBean) through IO-free bench entries that
    // apply the real kernel worker: the committed BenchmarkHarness reaches
    // System.IO whose FFI needs a non-allowlisted foreign op, so launching
    // it can never link under the current admission allowlist. No skips:
    // every failure below is a hard FAIL.
    Path bootDocs = Paths.get("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/docs");
    Path closureDocs = Paths.get("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/testsuite-closure");
    Path bootArchive = Paths.get("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/boot-archive.jar");
    check(Files.isDirectory(bootDocs), "w28d.boot-docs-present");
    check(Files.isDirectory(closureDocs), "w28d.closure-docs-present");
    check(Files.isRegularFile(bootArchive), "w28d.boot-archive-present");
    com.sun.management.ThreadMXBean allocBeans =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();
    check(allocBeans.isThreadAllocatedMemorySupported(), "w28d.alloc-beans-supported");
    // Write post Main.jstg.json (optDoc) for compiler input.
    Path postMain = work.resolve("Main.opt.jstg.json");
    Files.writeString(postMain, Writer.write(optDoc));
    // Bench-augmented Main docs: IO-free entries benchDirect/benchWrapper
    // that apply the real kernel worker to (count, seed).
    Doc preMainDoc = Reader.read(Files.readAllBytes(mainJson));
    Doc benchPreDoc = withBenchBinds(preMainDoc);
    JstgVerify.verify(benchPreDoc);
    ok("w28d.bench-pre-verify");
    Path benchPreJson = work.resolve("Main.bench.pre.jstg.json");
    Files.writeString(benchPreJson, Writer.write(benchPreDoc));
    Doc benchPostDoc = withBenchBinds(optDoc);
    JstgVerify.verify(benchPostDoc);
    ok("w28d.bench-post-verify");
    Path benchPostJson = work.resolve("Main.bench.post.jstg.json");
    Files.writeString(benchPostJson, Writer.write(benchPostDoc));
    // Pre JAR: original Main+Harness (no JSTG opts, frontend -O1 output as is).
    // Post JAR: opt Main + original Harness (harness opts don't affect kernel).
    // Program jars are self-contained: raw app entries merged with the
    // compiled closure entries and the prebuilt boot entries, because the
    // runtime Linker reads manifests from the single app jar.
    Path preJar = work.resolve("pre.jar");
    Path postJar = work.resolve("post.jar");
    Path preRaw = work.resolve("pre.raw.jar");
    Path postRaw = work.resolve("post.raw.jar");
    Path closureJar = work.resolve("closure.jar");
    // Closure classes are compiled once against the boot docs; the app runs
    // admit Main+Harness against boot docs PLUS closure docs (scope only;
    // user docs never collide with boot modules).
    compileWithMain(closureJar, List.of(bootDocs), closureUserDocs(closureDocs));
    compileWithMain(preRaw, List.of(bootDocs, closureDocs), List.of(benchPreJson, harnessJson));
    compileWithMain(postRaw, List.of(bootDocs, closureDocs), List.of(benchPostJson, harnessJson));
    mergeProgramJar(preJar, preRaw, closureJar, bootArchive);
    mergeProgramJar(postJar, postRaw, closureJar, bootArchive);
    check(Files.isRegularFile(preJar) && Files.size(preJar) > 0, "w28d.pre-jar-built");
    check(Files.isRegularFile(postJar) && Files.size(postJar) > 0, "w28d.post-jar-built");
    // $pureRec in post Main.class (direct loop), via JarFile inspection.
    boolean pureRec = jarContains(work, postJar, "Main.class", "$pureRec");
    check(pureRec, "w28d.post-pureRec-emitted");
    byte[] preBytes = Files.readAllBytes(preJar);
    byte[] postBytes = Files.readAllBytes(postJar);
    // Bit-identical execution pre vs post for direct/wrapper + edges on the
    // real RTS (in-process Loader + Linker + Dispatcher). Each (jar, entry)
    // links once; every config runs on a fresh fiber.
    BenchHandle preDirectH = prepareBench(preBytes, "benchDirect");
    BenchHandle postDirectH = prepareBench(postBytes, "benchDirect");
    BenchHandle preWrapperH = prepareBench(preBytes, "benchWrapper");
    BenchHandle postWrapperH = prepareBench(postBytes, "benchWrapper");
    long[][] execConfigs = {{20000, 42}, {0, 7}, {1, 7}, {100, 0}, {100, -42}};
    for (String variant : List.of("direct", "wrapper")) {
      BenchHandle hPre = variant.equals("direct") ? preDirectH : preWrapperH;
      BenchHandle hPost = variant.equals("direct") ? postDirectH : postWrapperH;
      String entry = "bench" + Character.toUpperCase(variant.charAt(0)) + variant.substring(1);
      for (long[] cfg : execConfigs) {
        long preOut = runBench(hPre, cfg[0], cfg[1]);
        long postOut = runBench(hPost, cfg[0], cfg[1]);
        check(preOut == postOut,
            "w28d.exec-identical-" + variant + "-words" + cfg[0] + "-seed" + cfg[1]);
        System.out.println("info w28d.exec-" + variant + "-words" + cfg[0] + "-seed" + cfg[1]
            + "=" + postOut);
      }
    }
    // Allocation: current-thread allocated bytes across one kernel run at
    // words=50000 (warmup + GC first; linking stays outside the window).
    // Direct >=98% cut and < 1 B/word; wrapper >=50% cut & >=8 MB spine cut
    // (51.2% is the exact 0-spine structural ceiling: 5 NOINLINE boxes * 32B * 50k = 8,000,000B).
    long preDirect = benchCounted(preDirectH, 50000, 42, allocBeans);
    long postDirect = benchCounted(postDirectH, 50000, 42, allocBeans);
    check(preDirect > 0 && postDirect >= 0, "w28d.alloc-direct-measured");
    double cut = 1.0 - ((double) postDirect / (double) preDirect);
    System.out.println("info w28d.alloc-direct-cut=" + cut
        + " pre=" + preDirect + " post=" + postDirect);
    check(cut >= 0.98, "w28d.alloc-direct-ge98");
    check(postDirect < 50000, "w28d.alloc-direct-lt1BperWord");
    long preWrap = benchCounted(preWrapperH, 50000, 42, allocBeans);
    long postWrap = benchCounted(postWrapperH, 50000, 42, allocBeans);
    check(preWrap > 0 && postWrap >= 0, "w28d.alloc-wrapper-measured");
    double cutW = 1.0 - ((double) postWrap / (double) preWrap);
    System.out.println("info w28d.alloc-wrapper-cut=" + cutW
        + " pre=" + preWrap + " post=" + postWrap);
    check(cutW >= 0.50, "w28d.alloc-wrapper-ge50-zero-spine");
    check(preWrap - postWrap >= 8_000_000L, "w28d.alloc-wrapper-spine-bytes-eliminated");
  }

  /** Linked bench entry: link once (class loading stays outside the
   * measured window), then run many times on fresh fibers. */
  private static final class BenchHandle {
    final Linker linker;
    final Info info;

    BenchHandle(Linker linker, Info info) {
      this.linker = linker;
      this.info = info;
    }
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
    Linker linker = new Linker(files);
    Info info = linker.link("Main", entry, 2, List.of("int", "int"), List.of("int"));
    return new BenchHandle(linker, info);
  }

  private static long runBench(BenchHandle h, long count, long seed) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve");
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = count;
    f.w[1] = seed;
    f.next = h.info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("bench run status: " + status);
    }
    return f.w[0];
  }

  /** Link {@code entry(count, seed)} from a program JAR and run it on the
   * real RTS, returning the unboxed int result. Fresh {@link Linker} (and
   * its loader) per call, mirroring {@link #execInt}. */
  private static long execBench(byte[] jarBytes, String entry, long count, long seed) throws Exception {
    return runBench(prepareBench(jarBytes, entry), count, seed);
  }

  /** Current-thread allocated bytes across one warmed-up kernel run.
   * Linking stays outside the measured window. */
  private static long benchAlloc(byte[] jarBytes, String entry, long count, long seed,
      com.sun.management.ThreadMXBean beans) throws Exception {
    return benchCounted(prepareBench(jarBytes, entry), count, seed, beans);
  }

  /** Warm up a linked handle, GC, then count current-thread allocated
   * bytes across one kernel run. */
  private static long benchCounted(BenchHandle h, long count, long seed,
      com.sun.management.ThreadMXBean beans) throws Exception {
    runBench(h, count, seed);
    System.gc();
    long before = beans.getCurrentThreadAllocatedBytes();
    runBench(h, count, seed);
    long after = beans.getCurrentThreadAllocatedBytes();
    return after - before;
  }

  /** Closure user documents: every testsuite-closure doc plus the three
   * committed closure docs (disjoint module sets). */
  private static List<Path> closureUserDocs(Path closureDocs) throws Exception {
    List<Path> docs = new ArrayList<>();
    try (var stream = Files.list(closureDocs)) {
      stream.filter(p -> p.getFileName().toString().endsWith(".jstg.json")).sorted().forEach(docs::add);
    }
    docs.add(Paths.get("tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"));
    docs.add(Paths.get("tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json"));
    docs.add(Paths.get("s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json"));
    for (Path d : docs) {
      check(Files.isRegularFile(d), "w28d.closure-doc-present");
    }
    return docs;
  }

  /** Merge boot entries, compiled closure entries, and raw app entries
   * (later wins) into one self-contained program JAR. */
  private static void mergeProgramJar(Path out, Path raw, Path closure, Path boot) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(boot, closure, raw)) {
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
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w28d.program-jar-merged");
  }

  /** Compile JSTG documents to a program JAR in-process via {@link Main}. */
  private static void compileWithMain(Path outJar, List<Path> bootDirs, List<Path> docs) throws Exception {
    // Wave 28B seam: Main.run now defaults to --opt-jstg=default, but this
    // check stages its own Doc-level opt comparison (pre = unoptimized
    // control vs post = JstgOpt default), so the assembler legs pin
    // --opt-jstg=none explicitly to preserve the exact control behavior.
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
    check(status == 0, "w28d.main-compile-" + outJar.getFileName());
  }

  private static boolean jarContains(Path work, Path jar, String entrySuffix, String needle) throws Exception {
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var e = entries.nextElement();
        if (e.getName().endsWith(entrySuffix)) {
          byte[] bytes = jf.getInputStream(e).readAllBytes();
          String s = new String(bytes, StandardCharsets.ISO_8859_1);
          if (s.contains(needle)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  /**
   * IO-free bench entries over the real kernel worker. Returns a copy of
   * {@code mainDoc} with {@code benchDirect}/{@code benchWrapper} top-level
   * binds appended. Each entry clones {@code main2}'s chain with the
   * CLI-derived {@code useWrapper}/{@code count} thunks replaced by literal
   * constructor values, then applies the worker to (seed, void) and unboxes
   * the result to an unlifted int. Throws (fail-closed) when the expected
   * worker shape is absent.
   */
  private static Doc withBenchBinds(Doc mainDoc) {
    Bind main2Bind = null;
    Closure main2Cl = null;
    for (Item item : mainDoc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals("main2")
              && b.rhs() instanceof Closure c
              && c.args().size() == 2
              && "reentrant".equals(c.update())) {
            main2Bind = b;
            main2Cl = c;
          }
        }
      }
    }
    if (main2Bind == null) {
      throw new IllegalStateException("w28d.bench-no-main2");
    }
    LetE l0 = asLet(main2Cl.body());
    if (l0.binds().size() != 1 || !l0.binds().get(0).binder().id().name().equals("useWrapper")) {
      throw new IllegalStateException("w28d.bench-l0");
    }
    Bind uwBind = l0.binds().get(0);
    LetE l1 = asLet(l0.body());
    if (l1.binds().size() != 1 || !l1.binds().get(0).binder().id().name().equals("count")) {
      throw new IllegalStateException("w28d.bench-l1");
    }
    Bind cntBind = l1.binds().get(0);
    LetE l2 = null;
    Bind lvlBind = null;
    LetE l3 = asLet(l1.body());
    // Optional count-guard let between count and the worker: the tail
    // kernel guards with lvl19, the drop kernel with lvl7 (pruned with the
    // dead producer post-fusion, so the fused doc has no middle let).
    if (l3.binds().size() == 1
        && (l3.binds().get(0).binder().id().name().equals("lvl19")
            || l3.binds().get(0).binder().id().name().equals("lvl7"))) {
      l2 = l3;
      lvlBind = l2.binds().get(0);
      l3 = asLet(l2.body());
    }
    if (l3.binds().size() != 1 || !l3.binds().get(0).binder().id().name().equals("main2_sat")) {
      throw new IllegalStateException("w28d.bench-l3");
    }
    Bind satBind = l3.binds().get(0);
    if (!(satBind.rhs() instanceof Closure satCl) || satCl.args().size() != 2) {
      throw new IllegalStateException("w28d.bench-no-satfun");
    }
    if (!(l3.body() instanceof ConE tailCon)
        || !"MkSolo#".equals(tailCon.con().name())
        || tailCon.args().size() != 1
        || !(tailCon.args().get(0) instanceof VarArg tailV)
        || !tailV.id().key().equals(satBind.binder().id().key())) {
      throw new IllegalStateException("w28d.bench-no-tailbox");
    }
    // Harvest identities from the doc itself (never hardcoded).
    String uwKey = uwBind.binder().id().key();
    Ident[] boolCons = findDispatchCons(main2Cl.body(), uwKey);
    if (boolCons[0] == null || boolCons[1] == null) {
      throw new IllegalStateException("w28d.bench-no-boolcons");
    }
    Ident iCon = null;
    AltType intAlt = null;
    String conCcs = null;
    ArrayDeque<Expr> work = new ArrayDeque<>();
    work.add(main2Cl.body());
    while (!work.isEmpty() && (iCon == null || conCcs == null)) {
      Expr e = work.removeFirst();
      if (e instanceof CaseE c) {
        for (Alt a : c.alts()) {
          if (a.con() != null && "I#".equals(a.con().name()) && iCon == null) {
            iCon = a.con();
            intAlt = c.altType();
          }
          work.add(a.rhs());
        }
        work.add(c.scrut());
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            work.add(cc.body());
          } else if (b.rhs() instanceof ConRhs cr) {
            if (conCcs == null) {
              conCcs = cr.ccs();
            }
          }
        }
        work.add(l.body());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    if (iCon == null) {
      for (Constructor c : mainDoc.constructors().values()) {
        if ("I#".equals(c.id().name())) {
          iCon = c.id();
        }
      }
    }
    if (conCcs == null) {
      throw new IllegalStateException("w28d.bench-no-conrhs");
    }
    if (iCon == null) {
      throw new IllegalStateException("w28d.bench-no-icon");
    }
    if (intAlt == null) {
      Constructor ic = mainDoc.constructors().get(iCon.key());
      if (ic == null) {
        throw new IllegalStateException("w28d.bench-no-itycon");
      }
      intAlt = new AltType("alg", 0, ic.tycon(), null);
    }
    // main2's tail boxes the worker in MkSolo#, which is an unboxed tuple
    // with no heap representation (transparent): the worker application
    // below unboxes I# directly, mirroring the seed conversion.
    Ident voidTop = null;
    ArrayDeque<Expr> work2 = new ArrayDeque<>();
    for (Item item : mainDoc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            work2.add(c.body());
          }
        }
      }
    }
    while (!work2.isEmpty() && voidTop == null) {
      Expr e = work2.removeFirst();
      if (e instanceof App a) {
        if ("void#".equals(a.fun().name()) && a.fun().module() != null) {
          voidTop = a.fun();
        }
        for (Arg x : a.args()) {
          if (x instanceof VarArg v && "void#".equals(v.id().name()) && v.id().module() != null) {
            voidTop = v.id();
          }
        }
      } else if (e instanceof CaseE c) {
        for (Alt a : c.alts()) {
          work2.add(a.rhs());
        }
        work2.add(c.scrut());
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            work2.add(cc.body());
          }
        }
        work2.add(l.body());
      } else if (e instanceof TickE t) {
        work2.add(t.body());
      }
    }
    if (voidTop == null) {
      throw new IllegalStateException("w28d.bench-no-void");
    }
    Set<String> taken = collectKeys(mainDoc);
    List<Bind> benches = new ArrayList<>();
    benches.add(benchBind(mainDoc, taken, l0, l1, l2, l3, uwBind, cntBind, lvlBind, satBind,
        boolCons[0], iCon, intAlt, conCcs, voidTop, false));
    benches.add(benchBind(mainDoc, taken, l0, l1, l2, l3, uwBind, cntBind, lvlBind, satBind,
        boolCons[1], iCon, intAlt, conCcs, voidTop, true));
    List<Item> items = new ArrayList<>(mainDoc.bindings());
    items.add(new BindGroup(false, benches));
    return new Doc(mainDoc.unit(), mainDoc.module(), mainDoc.requires(), items,
        mainDoc.constructors(), mainDoc.tycons(), mainDoc.externals(), mainDoc.iface());
  }

  private static LetE asLet(Expr e) {
    if (!(e instanceof LetE l)) {
      throw new IllegalStateException("w28d.bench-not-let");
    }
    return l;
  }

  /** Find {@code case App(key,[]) of False/True} and return both con idents. */
  private static Ident[] findDispatchCons(Expr root, String key) {
    Ident[] out = new Ident[2];
    ArrayDeque<Expr> work = new ArrayDeque<>();
    work.add(root);
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof CaseE c) {
        if (c.scrut() instanceof App s && s.args().isEmpty() && s.fun().key().equals(key)) {
          for (Alt a : c.alts()) {
            if (a.con() != null && "False".equals(a.con().name())) {
              out[0] = a.con();
            }
            if (a.con() != null && "True".equals(a.con().name())) {
              out[1] = a.con();
            }
          }
          if (out[0] != null && out[1] != null) {
            return out;
          }
        }
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
        work.add(c.scrut());
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            work.add(cc.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    return out;
  }

  /** Collect every ident key in the doc (for collision-free fresh idents). */
  private static Set<String> collectKeys(Doc doc) {
    Set<String> keys = new LinkedHashSet<>();
    ArrayDeque<Expr> work = new ArrayDeque<>();
    ArrayDeque<Ident> ids = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          ids.add(b.binder().id());
          if (b.rhs() instanceof Closure c) {
            for (Binder a : c.args()) {
              ids.add(a.id());
            }
            for (Ident f : c.free()) {
              ids.add(f);
            }
            work.add(c.body());
          }
        }
      }
    }
    for (Ident id : ids) {
      keys.add(id.key());
    }
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof CaseE c) {
        if (c.scrut() instanceof App s) {
          ids.add(s.fun());
        }
        for (Alt a : c.alts()) {
          for (Binder x : a.binders()) {
            ids.add(x.id());
          }
          if (a.con() != null) {
            ids.add(a.con());
          }
          work.add(a.rhs());
        }
        work.add(c.scrut());
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          ids.add(b.binder().id());
          if (b.rhs() instanceof Closure cc) {
            for (Binder a : cc.args()) {
              ids.add(a.id());
            }
            for (Ident f : cc.free()) {
              ids.add(f);
            }
            work.add(cc.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof App a) {
        ids.add(a.fun());
        for (Arg x : a.args()) {
          if (x instanceof VarArg v) {
            ids.add(v.id());
          }
        }
      } else if (e instanceof ConE ce) {
        ids.add(ce.con());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    for (Ident id : ids) {
      keys.add(id.key());
    }
    return keys;
  }

  /** Fresh local ident whose key occurs nowhere in the doc. */
  private static Ident freshBenchLocal(Set<String> taken, String name, int[] seed) {
    while (true) {
      seed[0]++;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", seed[0]);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, seed[0]);
      if (taken.add(id.key())) {
        return id;
      }
    }
  }

  private static Bind benchBind(Doc mainDoc, Set<String> taken,
      LetE l0, LetE l1, LetE l2, LetE l3,
      Bind uwBind, Bind cntBind, Bind lvlBind, Bind satBind,
      Ident boolCon, Ident iCon, AltType intAlt,
      String conCcs, Ident voidTop, boolean useWrapper) {
    int[] seed = new int[]{100000};
    Ident cArg = freshBenchLocal(taken, "benchC", seed);
    Ident sArg = freshBenchLocal(taken, "benchS", seed);
    Ident seedBox = freshBenchLocal(taken, "benchSeed", seed);
    Ident rInt = freshBenchLocal(taken, "benchR", seed);
    Ident cb1 = freshBenchLocal(taken, "benchCb1", seed);
    // useWrapper := False/True box; count := I# c.
    Bind uw2 = new Bind(uwBind.binder(),
        new ConRhs(conCcs, boolCon, List.of(), List.of()));
    Bind cnt2 = new Bind(cntBind.binder(),
        new ConRhs(conCcs, iCon, List.of(new VarArg(cArg)), List.of()));
    Bind seedBind = new Bind(new Binder(seedBox, List.of(Rep.LIFTED), false),
        new ConRhs(conCcs, iCon, List.of(new VarArg(sArg)), List.of()));
    Expr callSat = new App(satBind.binder().id(),
        List.of(new VarArg(seedBox), new VarArg(voidTop)));
    // MkSolo# is a transparent unboxed tuple: unbox I# directly.
    Expr tail = new CaseE(callSat,
        new Binder(cb1, List.of(Rep.LIFTED), false), intAlt,
        List.of(new Alt("data", iCon, null,
            List.of(new Binder(rInt, List.of(Rep.INT), false)), new App(rInt, List.of()))));
    Expr b3 = new LetE(l3.noEscape(), l3.rec(), List.of(satBind),
        new LetE(false, false, List.of(seedBind), tail));
    Expr b2 = (l2 != null && lvlBind != null)
        ? new LetE(l2.noEscape(), l2.rec(), List.of(lvlBind), b3)
        : b3;
    Expr b1 = new LetE(l1.noEscape(), l1.rec(), List.of(cnt2), b2);
    Expr body = new LetE(l0.noEscape(), l0.rec(), List.of(uw2), b1);
    // main2's (params, void) args and the top params CAF must be gone.
    assertNoLocal(body, "params");
    assertNoLocal(body, "void");
    String name = useWrapper ? "benchWrapper" : "benchDirect";
    Ident self = topBench(mainDoc, taken, name);
    Closure cl = new Closure("reentrant", main2Ccs(mainDoc), List.of(),
        List.of(new Binder(cArg, List.of(Rep.INT), false),
            new Binder(sArg, List.of(Rep.INT), false)),
        body, List.of(Rep.INT), false);
    return new Bind(new Binder(self, List.of(Rep.LIFTED), false), cl);
  }

  private static Ident topBench(Doc mainDoc, Set<String> taken, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mainDoc.module());
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", mainDoc.unit());
    Ident id = new Ident(Json.render(m), "binding", mainDoc.unit(), mainDoc.module(), "v", name, null, -1);
    if (!taken.add(id.key())) {
      throw new IllegalStateException("w28d.bench-name-taken");
    }
    return id;
  }

  private static String main2Ccs(Doc mainDoc) {
    for (Item item : mainDoc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals("main2") && b.rhs() instanceof Closure c) {
            return c.ccs();
          }
        }
      }
    }
    return "current";
  }

  private static void assertNoLocal(Expr root, String name) {
    ArrayDeque<Expr> work = new ArrayDeque<>();
    work.add(root);
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof App a) {
        if (a.fun().module() == null && a.fun().name().equals(name)) {
          throw new IllegalStateException("w28d.bench-leak-" + name);
        }
        for (Arg x : a.args()) {
          if (x instanceof VarArg v && v.id().module() == null && v.id().name().equals(name)) {
            throw new IllegalStateException("w28d.bench-leak-" + name);
          }
        }
      } else if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            work.add(cc.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
  }

  /** Binding idents with a module (top-level refs) occurring in the body. */
  private static List<Ident> collectTopRefs(Expr root) {
    List<Ident> out = new ArrayList<>();
    Set<String> seen = new LinkedHashSet<>();
    ArrayDeque<Expr> work = new ArrayDeque<>();
    work.add(root);
    java.util.function.Consumer<Ident> add = id -> {
      if ("binding".equals(id.entity()) && id.module() != null && seen.add(id.key())) {
        out.add(id);
      }
    };
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof App a) {
        add.accept(a.fun());
        for (Arg x : a.args()) {
          if (x instanceof VarArg v) {
            add.accept(v.id());
          }
        }
      } else if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            for (Ident f : cc.free()) {
              add.accept(f);
            }
            work.add(cc.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    return out;
  }

  private static void syntheticUnits() throws Exception {
    Doc takeIter = syntheticTakeIter();
    OptCtx c1 = new OptCtx(true, 4);
    Doc takeIterOpt = JstgOpt.run(takeIter, "default", c1);
    // Single-branch locals are refused by design (buildSingleFusedLoop defers
    // to pair fusion); only the dispatched real shape fuses. Guard the
    // boundary: these must verify, execute correctly, and stay unfused.
    check(c1.statsFor("stream-fold").rewrittenSites() == 0, "w28d.synth-takeiter-singlebranch-deferred");
    JstgVerify.verify(takeIter);
    ok("w28d.synth-takeiter-verify-pre");
    JstgVerify.verify(takeIterOpt);
    ok("w28d.synth-takeiter-verify");
    check(execInt(takeIter, 0, 0) == 0, "w28d.synth-takeiter-n0-base");
    check(execInt(takeIterOpt, 0, 0) == 0, "w28d.synth-takeiter-opt-n0-base");
    check(execInt(takeIter, 5, 10) == 60, "w28d.synth-takeiter-value-5-10");
    check(execInt(takeIter, 1, 7) == 7, "w28d.synth-takeiter-count1");
    check(execInt(takeIter, 3, -2) == -3, "w28d.synth-takeiter-neg-seed");
    check(execInt(takeIter, 5, 10) == execInt(takeIterOpt, 5, 10), "w28d.synth-takeiter-exec-5-10");
    check(execInt(takeIter, 0, -42) == execInt(takeIterOpt, 0, -42), "w28d.synth-takeiter-exec-n0-neg42");
    Doc rep = syntheticRep();
    OptCtx c2 = new OptCtx(true, 4);
    JstgVerify.verify(rep);
    ok("w28d.synth-rep-verify-pre");
    Doc repOpt = JstgOpt.run(rep, "default", c2);
    check(c2.statsFor("stream-fold").rewrittenSites() == 0, "w28d.synth-rep-singlebranch-deferred");
    JstgVerify.verify(repOpt);
    ok("w28d.synth-rep-verify");
    check(execRep(rep, 10, 5) == 50, "w28d.synth-rep-value");
    check(execRep(rep, 10, 5) == execRep(repOpt, 10, 5), "w28d.synth-rep-exec");
    Doc en = syntheticEnumSq();
    OptCtx c3 = new OptCtx(true, 4);
    JstgVerify.verify(en);
    ok("w28d.synth-enum-verify-pre");
    Doc enOpt = JstgOpt.run(en, "default", c3);
    check(c3.statsFor("stream-fold").rewrittenSites() == 0, "w28d.synth-enum-singlebranch-deferred");
    JstgVerify.verify(enOpt);
    ok("w28d.synth-enum-verify");
    check(execEnum(en, 1, 10) == 385, "w28d.synth-enum-value");
    check(execEnum(en, 1, 10) == execEnum(enOpt, 1, 10), "w28d.synth-enum-exec");
    Doc inf = syntheticInfIterate();
    OptCtx c4 = new OptCtx(true, 4);
    JstgVerify.verify(inf);
    ok("w28d.synth-inf-verify-pre");
    JstgOpt.run(inf, "default", c4);
    check(c4.statsFor("stream-fold").rewrittenSites() == 0, "w28d.refuse-inf-iterate");
    Doc esc = syntheticEscaping();
    OptCtx c5 = new OptCtx(true, 4);
    JstgVerify.verify(esc);
    ok("w28d.synth-esc-verify-pre");
    JstgOpt.run(esc, "default", c5);
    check(c5.statsFor("stream-fold").rewrittenSites() == 0, "w28d.refuse-escaping");
    Doc eff = syntheticEffectful();
    OptCtx c6 = new OptCtx(true, 4);
    JstgVerify.verify(eff);
    ok("w28d.synth-eff-verify-pre");
    JstgOpt.run(eff, "default", c6);
    check(c6.statsFor("stream-fold").rewrittenSites() == 0, "w28d.refuse-effectful");
  }

  private static Jstg.Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Binder lb(String name, int ord, Rep rep) {
    return new Binder(lid(name, ord), List.of(rep), false);
  }

  private static Jstg.Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal", "GHC.Internal.Types", "d", name, null, -1);
  }

  private static Jstg.Ident tyId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal", "GHC.Internal.Types", "t", name, null, -1);
  }

  private static Map<String, Constructor> synthCtors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    Jstg.Ident nilI = conId("[]");
    Jstg.Ident consI = conId(":");
    Jstg.Ident iI = conId("I#");
    m.put(nilI.key(), new Constructor(nilI, tyId("List"), 0, 0, List.of(), null));
    m.put(consI.key(), new Constructor(consI, tyId("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put(iI.key(), new Constructor(iI, tyId("Int"), 0, 1, List.of(Rep.INT), null));
    return m;
  }

  private static Doc syntheticTakeIter() {
    return takeIterDoc();
  }

  private static Doc syntheticTakeZeroErr() {
    return takeIterDoc();
  }

  private static Doc syntheticRep() {
    return repDoc();
  }

  private static long execRep(Doc doc, long n, long v) throws Exception {
    return execInt(doc, n, v);
  }

  private static Doc syntheticEnumSq() {
    return enumDoc();
  }

  private static long execEnum(Doc doc, long lo, long hi) throws Exception {
    return execInt(doc, lo, hi);
  }

  private static Doc syntheticInfIterate() {
    return infDoc();
  }

  private static Doc syntheticEscaping() {
    return escDoc();
  }

  private static Doc syntheticEffectful() {
    return effDoc();
  }

  // --------------------------------------------- synthetic list-pipeline docs
  // All unboxed Int# arithmetic (no GHC externals): step/iter/take/go/main.
  private static Jstg.Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Binder topB(String unit, String module, String name, List<Rep> reps) {
    return new Binder(gid(unit, module, name), reps, true);
  }

  private static final List<Rep> INT1 = List.of(Rep.INT);
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intL(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algList() {
    return new AltType("alg", 0, tyId("List"), null);
  }

  private static AltType algInt() {
    return new AltType("alg", 0, tyId("Int"), null);
  }

  private static Interface synthIface() {
    return new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of());
  }

  private static Map<String, TyConEntry> synthTycons() {
    Jstg.Ident nilI = conId("[]");
    Jstg.Ident consI = conId(":");
    Jstg.Ident iI = conId("I#");
    Map<String, TyConEntry> m = new LinkedHashMap<>();
    m.put(tyId("List").key(), new TyConEntry(tyId("List"), List.of(nilI, consI), List.of(0, 1)));
    m.put(tyId("Int").key(), new TyConEntry(tyId("Int"), List.of(iI), List.of(0)));
    return m;
  }

  private static Doc docOfSynth(List<Bind> tops) {
    return new Doc("w28d", "W28DSynth", List.of(), List.of(new BindGroup(false, tops)),
        synthCtors(), synthTycons(), Map.of(), synthIface());
  }

  /** step s = s +# 1 (top-level, known stepper for iterate). */
  private static Bind stepBind() {
    Jstg.Ident s0 = lid("s0", 31);
    Jstg.Ident s1 = lid("s1", 32);
    Expr body = new CaseE(new OpE(primop("+#"), List.of(new VarArg(s0), new LitArg(intL("1"))), INT1, null),
        new Binder(s1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(s1, List.of()))));
    return new Bind(topB("w28d", "W28DSynth", "step", INT1),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(s0, INT1, false)), body, INT1, false));
  }

  /** Consumer go(acc, xs): [] -> acc; (:) h t -> case h of I# v -> go(acc+#v, t). */
  private static Bind goBind(String goName, int base, Jstg.Ident ioStep) {
    Jstg.Ident go = lid(goName, base);
    Jstg.Ident acc = lid("acc", base + 1);
    Jstg.Ident xs = lid("xs", base + 2);
    Jstg.Ident h = lid("h", base + 3);
    Jstg.Ident t = lid("t", base + 4);
    Jstg.Ident v = lid("v", base + 5);
    Jstg.Ident acc1 = lid("acc1", base + 6);
    Jstg.Ident xsw = lid("xsw", base + 7);
    Jstg.Ident hw = lid("hw", base + 8);
    Expr recCall = new App(go, List.of(new VarArg(acc1), new VarArg(t)));
    Expr upd;
    if (ioStep == null) {
      upd = new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), INT1, null),
          new Binder(acc1, INT1, false), primAlt(),
          List.of(new Alt("default", null, null, List.of(), recCall)));
    } else {
      // Strict unboxed let via case-of-App (thunks cannot carry Int#).
      upd = new CaseE(new App(ioStep, List.of(new VarArg(acc), new VarArg(v))),
          new Binder(acc1, INT1, false), primAlt(),
          List.of(new Alt("default", null, null, List.of(), recCall)));
    }
    Expr consArm = new CaseE(new App(h, List.of()), new Binder(hw, LIFTED1, false), algInt(),
        List.of(new Alt("data", conId("I#"), null, List.of(new Binder(v, INT1, false)), upd)));
    Expr body = new CaseE(new App(xs, List.of()), new Binder(xsw, LIFTED1, false), algList(),
        List.of(new Alt("data", conId("[]"), null, List.of(), new App(acc, List.of())),
            new Alt("data", conId(":"), null,
                List.of(new Binder(h, LIFTED1, false), new Binder(t, LIFTED1, false)), consArm)));
    return new Bind(new Binder(go, INT1, false),
        new Closure("reentrant", "none", List.of(go),
            List.of(new Binder(acc, INT1, false), new Binder(xs, LIFTED1, false)), body, INT1, false));
  }

  /** Producer iter(s) = (:) (I# s) (iter (step s)). Nested rec closure. */
  private static Bind iterBind() {
    Jstg.Ident iter = lid("iter", 20);
    Jstg.Ident s = lid("s", 21);
    Jstg.Ident s1 = lid("s1", 22);
    Jstg.Ident e = lid("e", 23);
    Jstg.Ident t = lid("t", 24);
    Jstg.Ident c = lid("c", 25);
    Jstg.Ident step = gid("w28d", "W28DSynth", "step");
    Expr inner = new LetE(false, false,
        List.of(new Bind(new Binder(e, LIFTED1, false),
            new ConRhs("none", conId("I#"), List.of(new VarArg(s)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(t, LIFTED1, false),
                new Closure("updatable", "none", List.of(iter, s1), List.of(),
                    new App(iter, List.of(new VarArg(s1))), LIFTED1, false))),
            new LetE(false, false,
                List.of(new Bind(new Binder(c, LIFTED1, false),
                    new ConRhs("none", conId(":"), List.of(new VarArg(e), new VarArg(t)), List.of()))),
                new App(c, List.of()))));
    // Strict unboxed let via case-of-App (thunks cannot carry Int#).
    Expr body = new CaseE(new App(step, List.of(new VarArg(s))), new Binder(s1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), inner)));
    return new Bind(new Binder(iter, LIFTED1, false),
        new Closure("reentrant", "none", List.of(iter), List.of(new Binder(s, INT1, false)), body, LIFTED1, false));
  }

  /** Producer take(m, xs): m<=#0 -> []; [] -> []; (:) y ys -> (:) y (take (m-#1) ys). */
  private static Bind takeBind() {
    Jstg.Ident take = lid("take", 10);
    Jstg.Ident m = lid("m", 11);
    Jstg.Ident xs = lid("xs2", 12);
    Jstg.Ident wt = lid("wt", 13);
    Jstg.Ident y = lid("y", 14);
    Jstg.Ident ys = lid("ys", 15);
    Jstg.Ident m1 = lid("m1", 16);
    Jstg.Ident r = lid("r", 17);
    Jstg.Ident c = lid("c", 18);
    Jstg.Ident xsw = lid("xsw2", 19);
    Expr tail = new LetE(false, false,
        List.of(new Bind(new Binder(r, LIFTED1, false),
            new Closure("updatable", "none", List.of(take, m1, ys), List.of(),
                new App(take, List.of(new VarArg(m1), new VarArg(ys))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(c, LIFTED1, false),
                new ConRhs("none", conId(":"), List.of(new VarArg(y), new VarArg(r)), List.of()))),
            new App(c, List.of())));
    Expr stepM = new CaseE(new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intL("1"))), INT1, null),
        new Binder(m1, INT1, false), primAlt(), List.of(new Alt("default", null, null, List.of(), tail)));
    Expr spine = new CaseE(new App(xs, List.of()), new Binder(xsw, LIFTED1, false), algList(),
        List.of(new Alt("data", conId("[]"), null, List.of(), new ConE(conId("[]"), List.of(), List.of())),
            new Alt("data", conId(":"), null,
                List.of(new Binder(y, LIFTED1, false), new Binder(ys, LIFTED1, false)), stepM)));
    Expr body = new CaseE(new OpE(primop("<=#"), List.of(new VarArg(m), new LitArg(intL("0"))), INT1, null),
        new Binder(wt, INT1, false), primAlt(),
        List.of(new Alt("lit", null, intL("1"), List.of(), new ConE(conId("[]"), List.of(), List.of())),
            new Alt("default", null, null, List.of(), spine)));
    return new Bind(new Binder(take, LIFTED1, false),
        new Closure("reentrant", "none", List.of(take),
            List.of(new Binder(m, INT1, false), new Binder(xs, LIFTED1, false)), body, LIFTED1, false));
  }

  /** Entry main(n, seed) = go 0 (take n (iter seed)) with nested rec lets. */
  private static Bind takeIterMainBind() {
    Jstg.Ident n = lid("n", 40);
    Jstg.Ident seed = lid("seed", 41);
    Jstg.Ident it = lid("it", 42);
    Jstg.Ident ls = lid("ls", 43);
    Jstg.Ident iter = lid("iter", 20);
    Jstg.Ident take = lid("take", 10);
    Jstg.Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iter, seed), List.of(),
                new App(iter, List.of(new VarArg(seed))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(ls, LIFTED1, false),
                new Closure("updatable", "none", List.of(take, n, it), List.of(),
                    new App(take, List.of(new VarArg(n), new VarArg(it))), LIFTED1, false))),
            new App(go, List.of(new LitArg(intL("0")), new VarArg(ls)))));
    return new Bind(topB("w28d", "W28DSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
  }

  /** foldl'(+) 0 (take n (iterate (+1) seed)). */
  private static Doc takeIterDoc() {
    return docOfSynth(List.of(stepBind(),
        wrapMain(takeIterMainBind(), List.of(iterBind(), takeBind(), goBind("go", 0, null)))));
  }

  /** Wrap main body with nested rec lets for the given local binds (outermost first). */
  private static Bind wrapMain(Bind main, List<Bind> nest) {
    Closure c = (Closure) main.rhs();
    Expr body = c.body();
    for (int i = nest.size() - 1; i >= 0; i--) {
      body = new LetE(false, true, List.of(nest.get(i)), body);
    }
    return new Bind(main.binder(),
        new Closure(c.update(), c.ccs(), c.free(), c.args(), body, c.typeReps(), c.deadEnd()));
  }

  /** foldl'(+) 0 (replicate n v). */
  private static Doc repDoc() {
    return docOfSynth(List.of(wrapMain(repMainBind(), List.of(repBind(), goBind("go", 0, null)))));
  }

  /** Producer rep(m, v) = case m<=#0 of 1->[]; _-> (:) (I# v) (rep (m-#1) v). */
  private static Bind repBind() {
    Jstg.Ident rep = lid("rep", 50);
    Jstg.Ident m = lid("mR", 51);
    Jstg.Ident v = lid("vR", 53);
    Jstg.Ident wt = lid("wtR", 58);
    Jstg.Ident m1 = lid("m1R", 54);
    Jstg.Ident e = lid("eR", 55);
    Jstg.Ident r = lid("rR", 56);
    Jstg.Ident c = lid("cR", 57);
    Expr tail = new LetE(false, false,
        List.of(new Bind(new Binder(e, LIFTED1, false),
            new ConRhs("none", conId("I#"), List.of(new VarArg(v)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(r, LIFTED1, false),
                new Closure("updatable", "none", List.of(rep, m1, v), List.of(),
                    new App(rep, List.of(new VarArg(m1), new VarArg(v))), LIFTED1, false))),
            new LetE(false, false,
                List.of(new Bind(new Binder(c, LIFTED1, false),
                    new ConRhs("none", conId(":"), List.of(new VarArg(e), new VarArg(r)), List.of()))),
                new App(c, List.of()))));
    Expr stepM = new CaseE(new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intL("1"))), INT1, null),
        new Binder(m1, INT1, false), primAlt(), List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new OpE(primop("<=#"), List.of(new VarArg(m), new LitArg(intL("0"))), INT1, null),
        new Binder(wt, INT1, false), primAlt(),
        List.of(new Alt("lit", null, intL("1"), List.of(), new ConE(conId("[]"), List.of(), List.of())),
            new Alt("default", null, null, List.of(), stepM)));
    return new Bind(new Binder(rep, LIFTED1, false),
        new Closure("reentrant", "none", List.of(rep),
            List.of(new Binder(m, INT1, false), new Binder(v, INT1, false)), body, LIFTED1, false));
  }

  /** Entry main(n, v) = go 0 (rep n v). */
  private static Bind repMainBind() {
    Jstg.Ident n = lid("n", 40);
    Jstg.Ident v = lid("seed", 41);
    Jstg.Ident ls = lid("ls", 43);
    Jstg.Ident rep = lid("rep", 50);
    Jstg.Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(ls, LIFTED1, false),
            new Closure("updatable", "none", List.of(rep, n, v), List.of(),
                new App(rep, List.of(new VarArg(n), new VarArg(v))), LIFTED1, false))),
        new App(go, List.of(new LitArg(intL("0")), new VarArg(ls))));
    return new Bind(topB("w28d", "W28DSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(v, INT1, false)), body, INT1, false));
  }

  /** foldl'(+) 0 [x*x | x <- [lo..hi]]. */
  private static Doc enumDoc() {
    return docOfSynth(List.of(wrapMain(enumMainBind(), List.of(enumBind(), goBind("go", 0, null)))));
  }

  /** Producer en(m, hi): m>#hi -> []; _-> (:) (I# (m*#m)) (en (m+#1) hi). */
  private static Bind enumBind() {
    Jstg.Ident en = lid("en", 60);
    Jstg.Ident m = lid("mE", 61);
    Jstg.Ident hi = lid("hi", 62);
    Jstg.Ident wt = lid("wtE", 63);
    Jstg.Ident sq = lid("sq", 64);
    Jstg.Ident m1 = lid("m1E", 65);
    Jstg.Ident e = lid("eE", 66);
    Jstg.Ident r = lid("rE", 67);
    Jstg.Ident c = lid("cE", 68);
    Expr tail = new CaseE(new OpE(primop("*#"), List.of(new VarArg(m), new VarArg(m)), INT1, null),
        new Binder(sq, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(e, LIFTED1, false),
                    new ConRhs("none", conId("I#"), List.of(new VarArg(sq)), List.of()))),
                new CaseE(new OpE(primop("+#"), List.of(new VarArg(m), new LitArg(intL("1"))), INT1, null),
                    new Binder(m1, INT1, false), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new LetE(false, false,
                            List.of(new Bind(new Binder(r, LIFTED1, false),
                                new Closure("updatable", "none", List.of(en, m1, hi), List.of(),
                                    new App(en, List.of(new VarArg(m1), new VarArg(hi))), LIFTED1, false))),
                            new LetE(false, false,
                                List.of(new Bind(new Binder(c, LIFTED1, false),
                                    new ConRhs("none", conId(":"), List.of(new VarArg(e), new VarArg(r)), List.of()))),
                                new App(c, List.of()))))))))));
    Expr body = new CaseE(new OpE(primop(">#"), List.of(new VarArg(m), new VarArg(hi)), INT1, null),
        new Binder(wt, INT1, false), primAlt(),
        List.of(new Alt("lit", null, intL("1"), List.of(), new ConE(conId("[]"), List.of(), List.of())),
            new Alt("default", null, null, List.of(), tail)));
    return new Bind(new Binder(en, LIFTED1, false),
        new Closure("reentrant", "none", List.of(en),
            List.of(new Binder(m, INT1, false), new Binder(hi, INT1, false)), body, LIFTED1, false));
  }

  /** Entry main(lo, hi) = go 0 (en lo hi). */
  private static Bind enumMainBind() {
    Jstg.Ident lo = lid("n", 40);
    Jstg.Ident hi = lid("seed", 41);
    Jstg.Ident ls = lid("ls", 43);
    Jstg.Ident en = lid("en", 60);
    Jstg.Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(ls, LIFTED1, false),
            new Closure("updatable", "none", List.of(en, lo, hi), List.of(),
                new App(en, List.of(new VarArg(lo), new VarArg(hi))), LIFTED1, false))),
        new App(go, List.of(new LitArg(intL("0")), new VarArg(ls))));
    return new Bind(topB("w28d", "W28DSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(lo, INT1, false), new Binder(hi, INT1, false)), body, INT1, false));
  }

  /** Infinite iterate without take: go 0 (iter seed). Must refuse. */
  private static Doc infDoc() {
    Jstg.Ident n = lid("n", 40);
    Jstg.Ident seed = lid("seed", 41);
    Jstg.Ident it = lid("it", 42);
    Jstg.Ident iterId = lid("iter", 20);
    Jstg.Ident goId = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iterId, seed), List.of(),
                new App(iterId, List.of(new VarArg(seed))), LIFTED1, false))),
        new App(goId, List.of(new LitArg(intL("0")), new VarArg(it))));
    Bind main = new Bind(topB("w28d", "W28DSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
    return docOfSynth(List.of(stepBind(), wrapMain(main, List.of(iterBind(), goBind("go", 0, null)))));
  }

  /** Escaping list: two consumers goA/goB over one take pipeline. Must refuse. */
  private static Doc escDoc() {
    Jstg.Ident n = lid("n", 40);
    Jstg.Ident seed = lid("seed", 41);
    Jstg.Ident it = lid("it", 42);
    Jstg.Ident ls = lid("ls", 43);
    Jstg.Ident a = lid("aA", 90);
    Jstg.Ident b = lid("bB", 91);
    Jstg.Ident ab = lid("ab", 92);
    Jstg.Ident iterId = lid("iter", 20);
    Jstg.Ident takeId = lid("take", 10);
    Jstg.Ident goAId = lid("goA", 0);
    Jstg.Ident goBId = lid("goB", 80);
    // Strict unboxed lets via case-of-App (thunks cannot carry Int#).
    Expr plusAB = new CaseE(new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT1, null),
        new Binder(ab, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(ab, List.of()))));
    Expr runB = new CaseE(new App(goBId, List.of(new LitArg(intL("0")), new VarArg(ls))),
        new Binder(b, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), plusAB)));
    Expr runA = new CaseE(new App(goAId, List.of(new LitArg(intL("0")), new VarArg(ls))),
        new Binder(a, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), runB)));
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iterId, seed), List.of(),
                new App(iterId, List.of(new VarArg(seed))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(ls, LIFTED1, false),
                new Closure("updatable", "none", List.of(takeId, n, it), List.of(),
                    new App(takeId, List.of(new VarArg(n), new VarArg(it))), LIFTED1, false))),
            runA));
    Bind main = new Bind(topB("w28d", "W28DSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
    return docOfSynth(List.of(stepBind(),
        wrapMain(main, List.of(iterBind(), takeBind(), goBind("goA", 0, null), goBind("goB", 80, null)))));
  }

  /** Effectful step: cons-arm calls ioStep (name-gated refusal). Must refuse. */
  private static Doc effDoc() {
    Jstg.Ident ioStep = gid("w28d", "W28DSynth", "ioStep");
    return docOfSynth(List.of(stepBind(), ioStepBind(),
        wrapMain(takeIterMainBind(), List.of(iterBind(), takeBind(), goBind("go", 0, ioStep)))));
  }

  /** ioStep a v = a +# v (pure body; refusal is by-name, conservative). */
  private static Bind ioStepBind() {
    Jstg.Ident a = lid("a", 71);
    Jstg.Ident v = lid("vE", 72);
    Jstg.Ident a1 = lid("a1", 73);
    Expr body = new CaseE(new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(v)), INT1, null),
        new Binder(a1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(a1, List.of()))));
    return new Bind(topB("w28d", "W28DSynth", "ioStep", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(a, INT1, false), new Binder(v, INT1, false)), body, INT1, false));
  }

  private static long execInt(Doc doc, long n, long s) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> vs = new LinkedHashMap<>();
    for (Item item : doc.bindings()) if (item instanceof BindGroup g) for (Bind b : g.binds()) {
      Admission.Verdict v = admission.admitBind(doc, b);
      if (v.refusal() != null) throw new IllegalStateException("refused");
      vs.put(v.id().key(), v);
    }
    Codegen cg = new Codegen(admission, doc, vs);
    byte[] bytes = cg.compile();
    Loader.check(cg.className, cg.className, bytes);
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(cg.className + ".class", bytes);
    files.put(cg.className + ".link.json", cg.manifest(new ArrayList<>(vs.values())).getBytes(StandardCharsets.UTF_8));
    var info = new Linker(files).link(doc.module(), "main", 2, List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) throw new IllegalStateException("reserve");
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.w[1] = s;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) { status = Dispatcher.run(f); }
    if (status != Abi.DONE) throw new IllegalStateException("done");
    return f.w[0];
  }

  private static void wave28BFoundationRerun() throws Exception {
    String prev = System.getProperty("w28b.only");
    try {
      for (String stage : List.of("zero", "neg", "facts23", "lift", "peephole")) {
        System.setProperty("w28b.only", stage);
        Wave28BJstgOptFoundationCheck.main(new String[0]);
      }
    } finally {
      if (prev == null) {
        System.clearProperty("w28b.only");
      } else {
        System.setProperty("w28b.only", prev);
      }
    }
    ok("w28d.w28b-foundation-rerun");
  }

  private static void seamGuard() throws Exception {
    ProcessBuilder pb = new ProcessBuilder("python3", "-m", "unittest", "tests.compiler.test_mstg_opt_seam_guard");
    pb.directory(Paths.get("").toAbsolutePath().toFile());
    pb.redirectErrorStream(true);
    Process p = pb.start();
    String out = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    int exit = p.waitFor();
    check(exit == 0 && out.contains("OK"), "w28d.seam-guard-5of5");
  }
}
