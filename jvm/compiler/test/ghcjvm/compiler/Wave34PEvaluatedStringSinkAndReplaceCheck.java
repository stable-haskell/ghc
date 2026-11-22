// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CharBuilderSinkPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.ProgramArgv;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Thunk;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * Wave 34P checks: evaluated-spine character-escape sink and substring
 * prefix-replace with immutable suffix sharing over the real {@code
 * json-parse-render} workload.
 *
 * <ul>
 *   <li>Structural gate: {@code char-builder-sink} over the real {@code
 *       Main.jstg.json} records {@code rewrote/prefix-replace-lift}, {@code
 *       JstgVerify.verify} passes, and a closed top-level worker with
 *       {@code (INT, LIFTED, LIFTED, LIFTED) -> LIFTED} formals case-splits
 *       a list spine and is referenced from the module.</li>
 *   <li>Bytecode gate: the default-pipeline {@code Main} build references
 *       {@code ThreadObserveOps.charEscapeSinkEvaluated} and {@code
 *       ThreadObserveOps.replacePrefixEvaluated}, every emitted class
 *       verifies under {@link Loader}, and no emitted bytes name {@code
 *       ghcjvm/rts/ListOps}.</li>
 *   <li>RTS gates: direct {@code ThreadObserveOps} calls prove escape
 *       mapping, WHNF safety (never a raw {@code Thunk} in {@code f.r[0]}),
 *       laziness (trailing raises never forced), zero-match identity,
 *       immutable suffix sharing, and zero {@code Thunk}s in outputs.</li>
 *   <li>End-to-end gates: the real {@code Main} + {@code Jstg.Json} +
 *       {@code BenchmarkHarness} program prints byte-identical stdout under
 *       the default and {@code none} pipelines, and the default pipeline
 *       allocates at most 80% of the {@code none} pipeline (current-thread
 *       {@code ThreadMXBean} deltas around in-process runs).</li>
 * </ul>
 *
 * <p>Execution vehicles: stdout parity runs each program jar in a child JVM
 * through the product launcher ({@code ghcjvm.rts.Main --io}, present in
 * the deliverable jar) with default harness params; allocation runs the
 * same jars in-process through the same {@code runIo} seam with
 * {@code --iterations 5} program args so the current-thread allocation
 * counters observe the guest directly.
 *
 * <p>Run: {@code java -Xmx1g -cp <classes>:<ghc-jar>
 * ghcjvm.compiler.Wave34PEvaluatedStringSinkAndReplaceCheck}.
 */
public final class Wave34PEvaluatedStringSinkAndReplaceCheck {
  private Wave34PEvaluatedStringSinkAndReplaceCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok " + name);
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static String firstExisting(String... candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p.toString();
      }
    }
    throw new AssertionError("missing candidate " + String.join(" / ", candidates));
  }

  private static final Path MAIN_JSON = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json"));
  private static final Path JSON_JSON = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json"));
  private static final Path HARNESS_JSON = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/BenchmarkHarness.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/BenchmarkHarness.jstg.json"));
  private static final Path FIXTURE_JSON = Paths.get(firstExisting(
      "benchmarks/suite/fixtures/jstg-sample.json",
      "../../benchmarks/suite/fixtures/jstg-sample.json"));

  private static Path bootDocs() {
    return Paths.get(firstExisting(".build/boot-archive/docs", "../../.build/boot-archive/docs"));
  }

  private static Path closureDocs() {
    return Paths.get(firstExisting(".build/testsuite-closure", "../../.build/testsuite-closure"));
  }

  private static Path bootJar() {
    return Paths.get(firstExisting(
        ".build/boot-archive/boot-archive.jar", "../../.build/boot-archive/boot-archive.jar"));
  }

  private static Path nativeJson() {
    return Paths.get(firstExisting(
        ".build/boot-archive/native/native.json",
        "../../.build/boot-archive/native/native.json"));
  }

  private static final int DONE = 2;
  private static final int NO_PROGRESS = 0;

  // ---------------------------------------------------------- structural gate

  /** Strip ticks for shape matching (mirrors the pass-side convention). */
  private static Expr stripTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** Every bind in the doc: top-level groups plus all nested lets. */
  private static List<Bind> allBinds(Doc doc) {
    List<Bind> out = new ArrayList<>();
    ArrayDeque<Expr> work = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b);
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
      }
    }
    while (!work.isEmpty()) {
      Expr e = stripTicks(work.removeFirst());
      if (e instanceof CaseE c) {
        work.add(stripTicks(c.scrut()));
        for (Alt a : c.alts()) {
          work.add(stripTicks(a.rhs()));
        }
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          out.add(b);
          if (b.rhs() instanceof Closure cc) {
            work.add(stripTicks(cc.body()));
          }
        }
        work.add(stripTicks(l.body()));
      }
    }
    return out;
  }

  /** All {@code VarArg} binder keys referenced anywhere in the doc. */
  private static java.util.Set<String> allVarRefs(Doc doc) {
    java.util.Set<String> out = new java.util.LinkedHashSet<>();
    ArrayDeque<Expr> work = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
      }
    }
    while (!work.isEmpty()) {
      Expr e = stripTicks(work.removeFirst());
      if (e instanceof CaseE c) {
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
      } else if (e instanceof App a) {
        out.add(a.fun().key());
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      }
    }
    return out;
  }

  private static List<Bind> topBinds(Doc doc) {
    List<Bind> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        out.addAll(g.binds());
      }
    }
    return out;
  }

  private static boolean isIntFormal(Binder b) {
    return b.reps().size() == 1 && b.reps().get(0).kind() == Rep.Kind.INT;
  }

  private static boolean isLiftedFormal(Binder b) {
    return b.reps().size() == 1 && b.reps().get(0).kind() == Rep.Kind.LIFTED;
  }

  /** Closed worker with {@code (INT, LIFTED, LIFTED, LIFTED) -> LIFTED} shape. */
  private static List<Bind> replacePrefixWorkers(Doc doc) {
    List<Bind> out = new ArrayList<>();
    for (Bind b : topBinds(doc)) {
      if (!(b.rhs() instanceof Closure cl) || !cl.free().isEmpty()) {
        continue;
      }
      List<Binder> live = new ArrayList<>();
      for (Binder f : cl.args()) {
        if (!f.reps().isEmpty()) {
          live.add(f);
        }
      }
      if (live.size() != 4 || !isIntFormal(live.get(0)) || !isLiftedFormal(live.get(1))
          || !isLiftedFormal(live.get(2)) || !isLiftedFormal(live.get(3))) {
        continue;
      }
      if (cl.typeReps() == null) {
        continue;
      }
      List<Rep> res = cl.typeReps().stream().filter(r -> !r.isVoid()).toList();
      if (res.size() != 1 || res.get(0).kind() != Rep.Kind.LIFTED) {
        continue;
      }
      Expr body = stripTicks(cl.body());
      if (!(body instanceof CaseE c) || c.alts().size() != 2) {
        continue;
      }
      out.add(b);
    }
    return out;
  }

  private static void checkStructural() throws Exception {
    Doc pre = Reader.read(Files.readAllBytes(MAIN_JSON));
    JstgVerify.verify(pre);
    ok("w34p-pre-verify");
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.runPasses(
        pre, List.of(JstgOpt.forName("char-builder-sink")), ctx);
    JstgVerify.verify(opt);
    ok("w34p-opt-verify");
    long lifts = 0L;
    for (Map.Entry<String, Long> e
        : ctx.statsFor(CharBuilderSinkPass.NAME).counters().entrySet()) {
      if (e.getKey().contains("prefix-replace-lift")) {
        lifts += e.getValue();
      }
    }
    System.out.println("info w34p prefix-replace-lift=" + lifts);
    check(lifts >= 1, "w34p-prefix-replace-lift-fires", "count=" + lifts);
    List<Bind> workers = replacePrefixWorkers(opt);
    System.out.println("info w34p replace-workers=" + workers.stream()
        .map(b -> b.binder().id().name()).toList());
    check(!workers.isEmpty(), "w34p-replace-worker-present", "no (INT,LIFTEDx3)->LIFTED worker");
    java.util.Set<String> refs = allVarRefs(opt);
    long used = workers.stream()
        .filter(b -> refs.contains(b.binder().id().key())).count();
    check(used >= 1, "w34p-replace-worker-used", "workers=" + workers.size());
  }

  // ------------------------------------------------------------ bytecode gate

  private static Path workDir(String tag) throws Exception {
    Path w = Files.createTempDirectory(tag);
    w.toFile().deleteOnExit();
    return w;
  }

  private record BootEnv(Admission frozenAdmission, Path overlayJar) {}

  private static BootEnv cachedBootEnv;

  /**
   * Compile the native-FFI boot + GetOpt modules once with {@code
   * ghcjvm.allowUserFfi=true} (mirroring {@link UpstreamTestsuiteBatchDriver})
   * so {@code BenchmarkHarness} IO/GetOpt entrypoints link cleanly on top of
   * {@code boot-archive.jar}, and retain the frozen {@link Admission} so
   * user-module overlays share identical cross-module worker/info ordinals.
   */
  private static Path rtsJar() {
    return Paths.get(firstExisting(
        ".build/jvm/ghc-jvm-rts.jar", "../../.build/jvm/ghc-jvm-rts.jar"));
  }

  private static Path bcJar() {
    return Paths.get(firstExisting(
        ".build/deps/bcprov-jdk18on-1.83.jar", "../../.build/deps/bcprov-jdk18on-1.83.jar"));
  }

  private static BootEnv ensureBootEnv() throws Exception {
    if (cachedBootEnv != null && Files.isRegularFile(cachedBootEnv.overlayJar())) {
      return cachedBootEnv;
    }
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Map<String, Doc> frozen = new LinkedHashMap<>();
    Map<String, Path> pathByMod = new LinkedHashMap<>();
    Map<String, byte[]> bytesByMod = new LinkedHashMap<>();
    try (var s = Files.list(bootDocs())) {
      for (Path p : s.sorted().toList()) {
        if (p.getFileName().toString().endsWith(".jstg.json")) {
          byte[] raw = Files.readAllBytes(p);
          Doc d = JstgOpt.run(Reader.read(raw), "default", new OptCtx(false, 4));
          frozen.put(d.module(), d);
          pathByMod.put(d.module(), p);
          bytesByMod.put(d.module(), raw);
        }
      }
    }
    for (String clNm : List.of("System.Console.GetOpt.jstg.json",
        "Text.Printf.jstg.json")) {
      Path p = closureDocs().resolve(clNm);
      if (Files.isRegularFile(p)) {
        byte[] raw = Files.readAllBytes(p);
        Doc d = JstgOpt.run(Reader.read(raw), "default", new OptCtx(false, 4));
        if (!frozen.containsKey(d.module())) {
          frozen.put(d.module(), d);
          pathByMod.put(d.module(), p);
          bytesByMod.put(d.module(), raw);
        }
      }
    }
    Admission frozenAdmission = Admission.forFrozenProgram(frozen);
    java.util.concurrent.ConcurrentHashMap<String, Map<String, byte[]>> compiled =
        new java.util.concurrent.ConcurrentHashMap<>();
    var pool = java.util.concurrent.Executors.newFixedThreadPool(4);
    try {
      List<java.util.concurrent.Future<?>> futs = new ArrayList<>();
      for (String mod : frozen.keySet()) {
        futs.add(pool.submit(() -> {
          try {
            compiled.put(mod, Main.compileModule(
                frozenAdmission, frozen.get(mod), null, pathByMod.get(mod),
                bytesByMod.get(mod), null));
          } catch (Exception ex) {
            throw new RuntimeException(ex);
          }
        }));
      }
      for (var f : futs) {
        f.get();
      }
    } finally {
      pool.shutdown();
    }
    Map<String, byte[]> overlayEntries = new LinkedHashMap<>();
    for (String mod : frozen.keySet()) {
      overlayEntries.putAll(compiled.get(mod));
    }
    Path out = workDir("w34p-boot-overlay-").resolve("overlay.jar");
    try (var outStream = new java.util.jar.JarOutputStream(Files.newOutputStream(out))) {
      for (Map.Entry<String, byte[]> e : overlayEntries.entrySet()) {
        outStream.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        outStream.write(e.getValue());
        outStream.closeEntry();
      }
    }
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w34p-boot-overlay-compile",
        out.toString());
    cachedBootEnv = new BootEnv(frozenAdmission, out);
    return cachedBootEnv;
  }

  private static void compileWithOpt(Path outJar, String opt, List<Path> docs) throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    BootEnv env = ensureBootEnv();
    Map<String, Doc> appDocs = new LinkedHashMap<>();
    Map<String, Path> appPaths = new LinkedHashMap<>();
    Map<String, byte[]> appBytes = new LinkedHashMap<>();
    for (Path p : docs) {
      byte[] raw = Files.readAllBytes(p);
      Doc d = JstgOpt.run(Reader.read(raw), opt, new OptCtx(false, 4));
      appDocs.put(d.module(), d);
      appPaths.put(d.module(), p);
      appBytes.put(d.module(), raw);
    }
    Admission adm = env.frozenAdmission().withOverlay(appDocs);
    Map<String, byte[]> emitted = new LinkedHashMap<>();
    for (Map.Entry<String, Doc> e : appDocs.entrySet()) {
      String mod = e.getKey();
      emitted.putAll(Main.compileModule(
          adm, e.getValue(), null, appPaths.get(mod), appBytes.get(mod), null));
    }
    try (var outStream = new java.util.jar.JarOutputStream(Files.newOutputStream(outJar))) {
      for (Map.Entry<String, byte[]> e : emitted.entrySet()) {
        outStream.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        outStream.write(e.getValue());
        outStream.closeEntry();
      }
    }
    check(Files.isRegularFile(outJar) && Files.size(outJar) > 0, "w34p-compile-" + opt,
        outJar.toString());
  }

  private static void mergeProgramJar(Path out, Path raw, Path boot) throws Exception {
    Path overlay = ensureBootEnv().overlayJar();
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(boot, overlay, raw, rtsJar(), bcJar())) {
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          String nm = e.getName();
          String low = nm.toLowerCase();
          if (e.isDirectory() || nm.equalsIgnoreCase("META-INF/MANIFEST.MF")
              || nm.equals("module-info.class") || nm.endsWith("/module-info.class")
              || (nm.startsWith("META-INF/")
                  && (nm.endsWith(".SF") || low.endsWith(".dsa")
                      || low.endsWith(".rsa") || low.endsWith(".ec")))) {
            continue;
          }
          try (var in = jf.getInputStream(e)) {
            entries.put(nm, in.readAllBytes());
          }
        }
      }
    }
    // Overlay any overridden ghcjvm/rts/*.class directories first on java.class.path
    // so packaged -jar subprocesses execute the current RTS under test.
    for (String cpElem : System.getProperty("java.class.path", "")
        .split(java.util.regex.Pattern.quote(java.io.File.pathSeparator))) {
      if (cpElem.isEmpty()) {
        continue;
      }
      Path p = Paths.get(cpElem);
      Path rtsSub = p.resolve("ghcjvm/rts");
      if (Files.isDirectory(rtsSub)) {
        try (var walk = Files.walk(rtsSub)) {
          for (Path cls : walk.toList()) {
            if (Files.isRegularFile(cls) && cls.getFileName().toString().endsWith(".class")) {
              String rel = p.relativize(cls).toString().replace('\\', '/');
              entries.put(rel, Files.readAllBytes(cls));
            }
          }
        }
        break;
      }
    }
    Path posi = posiLib();
    String posiEntry = posi.getFileName().toString().endsWith(".dylib")
        ? "NATIVE/native/darwin64/libposixsignal.dylib"
        : "NATIVE/native/linux64/libposixsignal.so";
    entries.put(posiEntry, Files.readAllBytes(posi));
    entries.put("META-INF/ghcjvm/native.json", Files.readAllBytes(nativeJson()));
    entries.put("META-INF/ghcjvm/entry.json",
        ("{\"declaring_module\":\"Main\",\"entry\":{\"entity\":\"binding\","
            + "\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},"
            + "\"io\":true,\"schema\":1}\n").getBytes(StandardCharsets.UTF_8));
    java.util.jar.Manifest mf = new java.util.jar.Manifest(
        new java.io.ByteArrayInputStream(
            ("Manifest-Version: 1.0\r\n"
                + "Main-Class: ghcjvm.rts.JarMain\r\n"
                + "Enable-Native-Access: ALL-UNNAMED\r\n"
                + "Multi-Release: true\r\n\r\n").getBytes(StandardCharsets.UTF_8)));
    try (var outStream = new java.util.jar.JarOutputStream(Files.newOutputStream(out), mf)) {
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        outStream.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        outStream.write(e.getValue());
        outStream.closeEntry();
      }
    }
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w34p-program-jar-merged",
        out.toString());
  }

  private record JarScan(int classes, List<String> escapeRefs, List<String> replaceRefs,
      List<String> loaderFailures, boolean listOpsRef) {}

  private static JarScan scanJar(byte[] jarBytes) {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (var zin = new java.util.zip.ZipInputStream(
        new java.io.ByteArrayInputStream(jarBytes))) {
      java.util.zip.ZipEntry e;
      while ((e = zin.getNextEntry()) != null) {
        String nm = e.getName();
        if (!e.isDirectory() && nm.endsWith(".class")
            && !nm.startsWith("ghcjvm/") && !nm.startsWith("org/bouncycastle/")
            && !nm.startsWith("META-INF/")) {
          files.put(nm, zin.readAllBytes());
        }
      }
    } catch (java.io.IOException ex) {
      throw new IllegalStateException("w34p scan: " + ex);
    }
    int classes = 0;
    List<String> escapeRefs = new ArrayList<>();
    List<String> replaceRefs = new ArrayList<>();
    List<String> loaderFailures = new ArrayList<>();
    boolean listOpsRef = false;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      String internal = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        Loader.check(internal, internal, e.getValue());
      } catch (Loader.Rejected rej) {
        loaderFailures.add(e.getKey() + ": " + rej);
        continue;
      }
      classes++;
      String text = new String(e.getValue(), StandardCharsets.ISO_8859_1);
      if (text.contains("charEscapeSinkEvaluated")) {
        escapeRefs.add(internal);
      }
      if (text.contains("replacePrefixEvaluated")) {
        replaceRefs.add(internal);
      }
      if (text.contains("ghcjvm/rts/ListOps")) {
        listOpsRef = true;
      }
    }
    return new JarScan(classes, escapeRefs, replaceRefs, loaderFailures, listOpsRef);
  }

  private record ProgramJars(Path optJar, Path noneJar) {}

  private static ProgramJars buildProgramJars() throws Exception {
    check(Files.isDirectory(bootDocs()), "w34p-boot-docs-present", bootDocs().toString());
    check(Files.isDirectory(closureDocs()), "w34p-closure-docs-present",
        closureDocs().toString());
    check(Files.isRegularFile(bootJar()), "w34p-boot-archive-present", bootJar().toString());
    Path work = workDir("w34p-");
    List<Path> docs = List.of(MAIN_JSON, JSON_JSON, HARNESS_JSON);
    Path optRaw = work.resolve("opt.raw.jar");
    Path noneRaw = work.resolve("none.raw.jar");
    compileWithOpt(optRaw, "default", docs);
    compileWithOpt(noneRaw, "none", docs);
    Path optJar = work.resolve("opt.jar");
    Path noneJar = work.resolve("none.jar");
    mergeProgramJar(optJar, optRaw, bootJar());
    mergeProgramJar(noneJar, noneRaw, bootJar());
    return new ProgramJars(optJar, noneJar);
  }

  private static void checkBytecode(ProgramJars jars) throws Exception {
    JarScan opt = scanJar(Files.readAllBytes(jars.optJar()));
    System.out.println("info w34p opt-classes=" + opt.classes()
        + " escapeRefs=" + opt.escapeRefs().size()
        + " replaceRefs=" + opt.replaceRefs().size());
    check(opt.classes() > 0, "w34p-opt-classes-nonempty", "classes=" + opt.classes());
    check(opt.loaderFailures().isEmpty(), "w34p-loader-check",
        String.join(" || ", opt.loaderFailures().subList(0,
            Math.min(5, opt.loaderFailures().size()))));
    check(!opt.listOpsRef(), "w34p-no-listops-refs", "emitted bytes name ListOps");
    check(!opt.escapeRefs().isEmpty(), "w34p-escape-preamble-present",
        "no charEscapeSinkEvaluated ref");
    check(!opt.replaceRefs().isEmpty(), "w34p-replace-preamble-present",
        "no replacePrefixEvaluated ref");
    JarScan none = scanJar(Files.readAllBytes(jars.noneJar()));
    System.out.println("info w34p none-classes=" + none.classes()
        + " escapeRefs=" + none.escapeRefs().size()
        + " replaceRefs=" + none.replaceRefs().size());
    check(none.loaderFailures().isEmpty(), "w34p-none-loader-check",
        String.join(" || ", none.loaderFailures().subList(0,
            Math.min(5, none.loaderFailures().size()))));
  }

  // ------------------------------------------------------------ RTS fixtures

  private static final class Rt {
    final Info infoCons;
    final Info infoNil;
    final Object nilCon;
    final Info infoChar;

    Rt(Info infoCons, Info infoNil, Object nilCon, Info infoChar) {
      this.infoCons = infoCons;
      this.infoNil = infoNil;
      this.nilCon = nilCon;
      this.infoChar = infoChar;
    }
  }

  private static Rt rt() {
    Info infoCons = Info.constructor("GHC.Internal.Types.:", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
    Info infoNil = Info.constructor("GHC.Internal.Types.[]", 1, new byte[0],
        new String[0]);
    Object nilCon = new Con.C0(infoNil);
    Info infoChar = Info.constructor("GHC.Internal.Types.C#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    return new Rt(infoCons, infoNil, nilCon, infoChar);
  }

  private static Fiber freshFiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.fuel = 100000L;
    f.r[0] = "sentinel-r0";
    return f;
  }

  /** Evaluated {@code [Char]} spine over fresh {@code Con.W1} heads. */
  private static Object str(Rt x, String s) {
    Object acc = x.nilCon;
    for (int i = s.length() - 1; i >= 0; i--) {
      acc = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) s.charAt(i)), acc);
    }
    return acc;
  }

  /** Read back an evaluated {@code [Char]} spine of {@code Con.W1} heads. */
  private static String readStr(Object list, Rt x) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int guard = 0; guard < 300000; guard++) {
      if (cur == x.nilCon) {
        return sb.toString();
      }
      if (!(cur instanceof Con.R2 c) || c.info != x.infoCons) {
        throw new AssertionError("readStr: non-cons cell "
            + (cur == null ? "null" : cur.getClass().getName()));
      }
      if (!(c.r0 instanceof Con.W1 w)) {
        throw new AssertionError("readStr: non-word head");
      }
      sb.append((char) w.w0);
      cur = c.r1;
    }
    throw new AssertionError("readStr: overlong spine");
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34p-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk(String tag) {
    return new Thunk(new ConstBody(tag).self);
  }

  private static Thunk publishedThunk(Object value) {
    Thunk t = freshThunk("w34p-indir");
    t.publish(value);
    return t;
  }

  private static Thunk raisingThunk(String tag) {
    Thunk t = freshThunk(tag);
    t.publishRaise(new HsException(
        HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow()));
    return t;
  }

  /** Walk the spine counting {@code Thunk} cells (must stay zero). */
  private static int countThunks(Object list, Rt x, int cap) {
    int thunks = 0;
    Object cur = list;
    for (int guard = 0; guard < cap; guard++) {
      if (cur == x.nilCon) {
        return thunks;
      }
      if (cur instanceof Thunk) {
        thunks++;
        return thunks;
      }
      if (!(cur instanceof Con.R2 c)) {
        return thunks;
      }
      cur = c.r1;
    }
    throw new AssertionError("countThunks: overlong spine");
  }

  // -------------------------------------------------------- RTS escape-sink gate

  /**
   * A {@code renderString}-shaped rule table: {@code '"'} -> {@code \"},
   * {@code '\\'} -> {@code \\}, newline -> {@code \n}, closing quote on the
   * nil arm.
   */
  private static final String RENDER_SPEC = "v1;nil=22;34=5c22;92=5c5c;10=5c6e;";

  private static void checkEscapeSink() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // Basic escape mapping over an evaluated spine.
    Fiber f = freshFiber(s);
    Object input = str(x, "a\"b\\c\nd");
    long before = f.allocCounter.get();
    int st = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        f, input, x.nilCon, RENDER_SPEC, x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(st == DONE, "w34p-escape-basic-status", "st=" + st);
    check("a\\\"b\\\\c\\nd\"".equals(safeReadEscape(f.r[0], x)),
        "w34p-escape-basic-output", safeReadEscape(f.r[0], x));
    check(countThunks(f.r[0], x, 100) == 0, "w34p-escape-no-thunks", "");
    check(f.allocCounter.get() != before, "w34p-escape-charged", "no guest charge");
    // Identity zero-alloc lane: no rule matches, tail is [].
    Fiber g = freshFiber(s);
    Object plain = str(x, "abcdef");
    long gbefore = g.allocCounter.get();
    int gst = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        g, plain, x.nilCon, "v1;", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(gst == DONE && g.r[0] == plain, "w34p-escape-identity-reuse",
        "st=" + gst + " shared=" + (g.r[0] == plain));
    check(g.allocCounter.get() == gbefore, "w34p-escape-identity-nocharge", "");
    // Empty spine with evaluated tail publishes the tail.
    Fiber h = freshFiber(s);
    Object tailList = str(x, "tail");
    int hst = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        h, x.nilCon, tailList, "v1;", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(hst == DONE && h.r[0] == tailList, "w34p-escape-empty-tail",
        "st=" + hst);
    // Empty spine with an unevaluated tail thunk: NO_PROGRESS, r0 untouched.
    Fiber k = freshFiber(s);
    Thunk tailThunk = freshThunk("w34p-tail-thunk");
    int kst = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        k, x.nilCon, tailThunk, "v1;", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(kst == NO_PROGRESS && "sentinel-r0".equals(k.r[0]),
        "w34p-escape-thunk-tail-no-progress", "st=" + kst + " r0=" + k.r[0]);
    // Laziness: evaluated prefix followed by a raise never forces it.
    Fiber m = freshFiber(s);
    Object prefix = str(x, "ab\"c");
    Object lazy = appendSpine(prefix, raisingThunk("w34p-boom"), x);
    int mst = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        m, lazy, x.nilCon, RENDER_SPEC, x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(mst == NO_PROGRESS && "sentinel-r0".equals(m.r[0]),
        "w34p-escape-lazy-no-force", "st=" + mst);
    // Over-long spine refuses without walking off the end.
    Fiber q = freshFiber(s);
    Object big = nilTerminated(9000, 'a', x);
    int qst = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        q, big, x.nilCon, "v1;", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(qst == NO_PROGRESS, "w34p-escape-overlong", "st=" + qst);
    // Malformed spec refuses.
    Fiber z = freshFiber(s);
    int zst = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        z, plain, x.nilCon, "bogus", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(zst == NO_PROGRESS, "w34p-escape-bad-spec", "st=" + zst);
  }

  private static String safeReadEscape(Object list, Rt x) {
    try {
      return readStr(list, x);
    } catch (AssertionError e) {
      return "<unreadable: " + e.getMessage() + ">";
    }
  }

  /** Append a raw tail cell behind an evaluated spine (shares structure). */
  private static Object appendSpine(Object spine, Object tail, Rt x) {
    if (spine == x.nilCon) {
      return tail;
    }
    Con.R2 c = (Con.R2) spine;
    return new Con.R2(x.infoCons, c.r0, appendSpine(c.r1, tail, x));
  }

  private static Object nilTerminated(int n, char ch, Rt x) {
    Object acc = x.nilCon;
    for (int i = 0; i < n; i++) {
      acc = new Con.R2(x.infoCons, new Con.W1(x.infoChar, (long) ch), acc);
    }
    return acc;
  }

  // ---------------------------------------------------------- RTS replace gate

  private static void checkReplacePrefix() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // Basic greedy non-overlapping replacement.
    Fiber f = freshFiber(s);
    int st = ghcjvm.rts.ThreadObserveOps.replacePrefixEvaluated(
        f, 2L, str(x, "xy"), str(x, "ZZ"), str(x, "abxycd"),
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(st == DONE, "w34p-replace-basic-status", "st=" + st);
    check("abZZcd".equals(safeReadEscape(f.r[0], x)),
        "w34p-replace-basic-output", safeReadEscape(f.r[0], x));
    check(countThunks(f.r[0], x, 100) == 0, "w34p-replace-no-thunks", "");
    // Zero-match identity: the input spine itself, zero new allocation.
    Fiber g = freshFiber(s);
    Object nomatch = str(x, "abcdefgh");
    long gbefore = g.allocCounter.get();
    int gst = ghcjvm.rts.ThreadObserveOps.replacePrefixEvaluated(
        g, 2L, str(x, "xy"), str(x, "ZZ"), nomatch,
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(gst == DONE && g.r[0] == nomatch, "w34p-replace-zero-match-identity",
        "st=" + gst + " shared=" + (g.r[0] == nomatch));
    check(g.allocCounter.get() == gbefore, "w34p-replace-zero-match-nocharge", "");
    // Empty input publishes nilCon.
    Fiber e = freshFiber(s);
    int est = ghcjvm.rts.ThreadObserveOps.replacePrefixEvaluated(
        e, 2L, str(x, "xy"), str(x, "ZZ"), x.nilCon,
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(est == DONE && e.r[0] == x.nilCon, "w34p-replace-empty", "st=" + est);
    // Laziness: evaluated prefix with a match, then a raise, never forces it.
    Fiber m = freshFiber(s);
    Object lazy = appendSpine(str(x, "abxycd"), raisingThunk("w34p-boom2"), x);
    int mst = ghcjvm.rts.ThreadObserveOps.replacePrefixEvaluated(
        m, 2L, str(x, "xy"), str(x, "ZZ"), lazy,
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(mst == NO_PROGRESS && "sentinel-r0".equals(m.r[0]),
        "w34p-replace-lazy-no-force", "st=" + mst);
    // Length guards refuse.
    Fiber v = freshFiber(s);
    int vst = ghcjvm.rts.ThreadObserveOps.replacePrefixEvaluated(
        v, 0L, str(x, "xy"), str(x, "ZZ"), str(x, "ab"),
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(vst == NO_PROGRESS, "w34p-replace-len-guard", "st=" + vst);
    Fiber w = freshFiber(s);
    int wst = ghcjvm.rts.ThreadObserveOps.replacePrefixEvaluated(
        w, 2L, str(x, "x"), str(x, "ZZ"), str(x, "ab"),
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(wst == NO_PROGRESS, "w34p-replace-needle-len-mismatch", "st=" + wst);
    // Immutable suffix sharing at scale: 50,000-char spine, match at 20,
    // drop-30 of the result is the input node itself, zero thunks out.
    Fiber big = freshFiber(s);
    StringBuilder tmpl = new StringBuilder();
    for (int i = 0; i < 20; i++) {
      tmpl.append('a');
    }
    tmpl.append("xy");
    for (int i = 0; i < 50000 - 22; i++) {
      tmpl.append('b');
    }
    String template = tmpl.toString();
    Object bigSpine = str(x, template);
    int bign = ghcjvm.rts.ThreadObserveOps.replacePrefixEvaluated(
        big, 2L, str(x, "xy"), str(x, "ZZ"), bigSpine,
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(bign == DONE, "w34p-replace-big-status", "st=" + bign);
    check(countThunks(big.r[0], x, 60000) == 0, "w34p-replace-big-no-thunks", "");
    check(dropNodes(big.r[0], 30) == dropNodes(bigSpine, 30),
        "w34p-replace-suffix-sharing", "result/drop-30 is not the input node");
    String prefix30 = readPrefix(big.r[0], x, 30);
    String wantPrefix = template.substring(0, 20) + "ZZ" + template.substring(22, 30);
    check(wantPrefix.equals(prefix30), "w34p-replace-big-output",
        "got=" + prefix30 + " want=" + wantPrefix);
  }

  /** Drop {@code n} cons cells, returning the node (reference identity kept). */
  private static Object dropNodes(Object list, int n) {
    Object cur = list;
    for (int i = 0; i < n; i++) {
      cur = ((Con.R2) cur).r1;
    }
    return cur;
  }

  private static String readPrefix(Object list, Rt x, int n) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < n; i++) {
      Con.R2 c = (Con.R2) cur;
      sb.append((char) ((Con.W1) c.r0).w0);
      cur = c.r1;
    }
    return sb.toString();
  }

  // ------------------------------------------- emitted spec-string acceptance

  /**
   * Every {@code v1;...} constant baked into the optimized program must be
   * accepted by the RTS parser: drive each through {@code
   * charEscapeSinkEvaluated} over an empty spine, where any accepted spec
   * returns {@code DONE} and a rejected one returns {@code NO_PROGRESS}.
   */
  private static void checkEmittedSpecs(ProgramJars jars) throws Exception {
    byte[] jarBytes = Files.readAllBytes(jars.optJar());
    String blob;
    try (var zin = new java.util.zip.ZipInputStream(
        new java.io.ByteArrayInputStream(jarBytes))) {
      StringBuilder sb = new StringBuilder();
      java.util.zip.ZipEntry e;
      while ((e = zin.getNextEntry()) != null) {
        if (!e.isDirectory() && e.getName().endsWith(".class")) {
          sb.append(new String(zin.readAllBytes(), StandardCharsets.ISO_8859_1));
          sb.append('\n');
        }
      }
      blob = sb.toString();
    }
    java.util.regex.Matcher m =
        java.util.regex.Pattern.compile("v1;(?:min=[0-9]+;|nil=[0-9a-f]*;|[0-9]+=[0-9a-f]*;)+")
            .matcher(blob);
    java.util.Set<String> specs = new java.util.LinkedHashSet<>();
    while (m.find()) {
      specs.add(m.group());
    }
    System.out.println("info w34p emitted-specs=" + specs.size() + " " + specs);
    check(!specs.isEmpty(), "w34p-emitted-specs-present", "no v1; constants baked");
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    int idx = 0;
    for (String spec : specs) {
      Fiber f = freshFiber(s);
      int st = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
          f, x.nilCon, x.nilCon, spec, x.infoCons, x.infoNil, x.nilCon, x.infoChar);
      check(st == DONE, "w34p-emitted-spec-accepted-" + idx,
          "spec=" + spec + " st=" + st);
      idx++;
    }
    // Control-char min=32 guard: unescaped control char < 32 refuses to STG,
    // while listed '\n' (10) succeeds on the fast path.
    Fiber fCtrl = freshFiber(s);
    int stCtrl = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        fCtrl, str(x, "\u0001"), x.nilCon, "v1;min=32;10=5c6e;",
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(stCtrl == NO_PROGRESS, "w34p-escape-min-guard-refuses-ctrl", "st=" + stCtrl);
    Fiber fNl = freshFiber(s);
    int stNl = ghcjvm.rts.ThreadObserveOps.charEscapeSinkEvaluated(
        fNl, str(x, "a\nb"), x.nilCon, "v1;min=32;10=5c6e;",
        x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(stNl == DONE, "w34p-escape-min-guard-allows-listed", "st=" + stNl);
  }

  // ------------------------------------------------------- end-to-end parity

  private record RunResult(int exit, byte[] stdout, byte[] stderr) {}

  private static Path benchSuiteDir() {
    return Paths.get(firstExisting("benchmarks/suite", "../../benchmarks/suite"));
  }

  private static Path posiLib() {
    return Paths.get(firstExisting(
        ".build/boot-archive/native/native/darwin64/libposixsignal.dylib",
        "../../.build/boot-archive/native/native/darwin64/libposixsignal.dylib",
        ".build/boot-archive/native/native/linux64/libposixsignal.so",
        "../../.build/boot-archive/native/native/linux64/libposixsignal.so"));
  }

  private static RunResult runProgramJar(Path jar) throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String posi = posiLib().toAbsolutePath().toString();
    String fixture = FIXTURE_JSON.toAbsolutePath().toString();
    Path tmp = Files.createTempDirectory("w34p-e2e-tmp-");
    List<String> cmd = List.of(javaBin, "--enable-native-access=ALL-UNNAMED", "-ea",
        "-Dghcjvm.reexec.xrs=true",
        "-Dghcjvm.profile=native", "-Dghcjvm.allowUserFfi=true",
        "-Dghcjvm.posi.lib=" + posi,
        "-Djava.io.tmpdir=" + tmp.toAbsolutePath(),
        "-jar", jar.toAbsolutePath().toString(),
        "--warmup=0", "--iterations=2", "--fixture=" + fixture);
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(benchSuiteDir().toFile());
    Process p = pb.start();
    byte[] stdout = p.getInputStream().readAllBytes();
    byte[] stderr = p.getErrorStream().readAllBytes();
    boolean done = false;
    try {
      done = p.waitFor(20, TimeUnit.MINUTES);
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
    }
    if (!done) {
      p.destroyForcibly();
    }
    check(done, "w34p-e2e-finishes-" + jar.getFileName(), "timeout");
    int exit = done ? p.exitValue() : -1;
    return new RunResult(exit, stdout, stderr);
  }

  private static void checkStdoutParity(ProgramJars jars) throws Exception {
    RunResult opt = runProgramJar(jars.optJar());
    RunResult none = runProgramJar(jars.noneJar());
    System.out.println("info w34p e2e-exit opt=" + opt.exit() + " none=" + none.exit()
        + " optBytes=" + opt.stdout().length + " noneBytes=" + none.stdout().length);
    check(opt.exit() == 0, "w34p-e2e-opt-exit", "exit=" + opt.exit()
        + " err=" + tail(opt.stderr()));
    check(none.exit() == 0, "w34p-e2e-none-exit", "exit=" + none.exit()
        + " err=" + tail(none.stderr()));
    check(opt.stdout().length > 0
        && new String(opt.stdout(), StandardCharsets.UTF_8).contains("checksum"),
        "w34p-e2e-opt-checksum", "bytes=" + opt.stdout().length);
    check(java.util.Arrays.equals(opt.stdout(), none.stdout()),
        "w34p-e2e-stdout-identical",
        "optBytes=" + opt.stdout().length + " noneBytes=" + none.stdout().length);
  }

  private static String tail(byte[] err) {
    String s = new String(err, StandardCharsets.UTF_8);
    return s.length() <= 2000 ? s : s.substring(s.length() - 2000);
  }

  // --------------------------------------------------- end-to-end allocation

  private static long currentThreadAllocatedBytes() {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    long sum = 0L;
    for (long id : mx.getAllThreadIds()) {
      long b = mx.getThreadAllocatedBytes(id);
      if (b >= 0) {
        sum += b;
      }
    }
    return sum;
  }

  private static void resetRtsForTests() throws Exception {
    System.setProperty("ghcjvm.profile", "native");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    System.setProperty("ghcjvm.posi.lib", posiLib().toAbsolutePath().toString());
    for (String cls : List.of("ghcjvm.rts.ImportBootstrap", "ghcjvm.rts.CafRegistry",
        "ghcjvm.rts.PapSpecializer", "ghcjvm.rts.CombinatorSpecializer")) {
      Class.forName(cls).getMethod("resetForTests").invoke(null);
    }
    Class<?> mainCls = Class.forName("ghcjvm.rts.Main");
    var sigCell = mainCls.getDeclaredField("signalTerminalRequest");
    sigCell.setAccessible(true);
    sigCell.set(null, null);
    Class<?> nb = Class.forName("ghcjvm.rts.NativeBootstrap");
    for (String sel : List.of("selectNative", "selectSignalNative")) {
      try {
        Method mm = nb.getDeclaredMethod(sel);
        mm.setAccessible(true);
        mm.invoke(null);
      } catch (NoSuchMethodException ignore) {
        // Pure-profile environments simply skip native selection.
      } catch (java.lang.reflect.InvocationTargetException ite) {
        System.out.println("info w34p native-select-skipped " + sel + ": "
            + ite.getCause());
      }
    }
  }

  private record IoRun(int status, long runAllocBytes) {}

  private static IoRun runIoProgram(Path jar, List<String> progArgs) throws Exception {
    resetRtsForTests();
    System.setProperty("ghcjvm.program.jar", jar.toAbsolutePath().toString());
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Class<?> mainCls = Class.forName("ghcjvm.rts.Main");
    Method readJar = mainCls.getDeclaredMethod("readJarFiltered", String.class);
    readJar.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, byte[]> files =
        (Map<String, byte[]>) readJar.invoke(null, jar.toAbsolutePath().toString());
    Linker linker = new Linker(files);
    Map<String, Object> rootId = Map.of(
        "entity", "binding", "module", ":Main", "name", "main", "ns", "v", "unit", "main");
    Info[] roots = linker.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
    ghcjvm.rts.MallocOps.registerShutdownFlush(roots[1]);
    ProgramArgv captured =
        ProgramArgv.capture("json-parse-render", progArgs);
    Method runIo = mainCls.getDeclaredMethod("runIo", String.class, Info.class,
        Info.class, long.class, int.class, boolean.class, boolean.class,
        Linker.class, ProgramArgv.class);
    runIo.setAccessible(true);
    long before = currentThreadAllocatedBytes();
    int status = (Integer) runIo.invoke(null, jar.toAbsolutePath().toString(),
        roots[0], roots[1], Abi.DEFAULT_FUEL, 2097152, false, false, linker,
        captured);
    long after = currentThreadAllocatedBytes();
    ghcjvm.rts.DeviceWrite.flushStdout();
    return new IoRun(status, Math.max(0L, after - before));
  }

  private static void checkAllocation(ProgramJars jars) throws Exception {
    String fixture = FIXTURE_JSON.toAbsolutePath().toString();
    List<String> args = List.of("--warmup=0", "--iterations=5", "--fixture=" + fixture);
    // Conservative order: the optimized variant absorbs first-run JIT costs.
    IoRun optRun = runIoProgram(jars.optJar(), args);
    IoRun noneRun = runIoProgram(jars.noneJar(), args);
    long optAlloc = optRun.runAllocBytes();
    long noneAlloc = noneRun.runAllocBytes();
    int optStatus = optRun.status();
    int noneStatus = noneRun.status();
    double ratio = noneAlloc == 0 ? Double.NaN : ((double) optAlloc) / noneAlloc;
    System.out.println("info w34p alloc opt=" + optAlloc + " none=" + noneAlloc
        + " ratio=" + ratio + " status=" + optStatus + "/" + noneStatus);
    check(optStatus == Abi.EXIT_OK, "w34p-alloc-opt-done", "status=" + optStatus);
    check(noneStatus == Abi.EXIT_OK, "w34p-alloc-none-done", "status=" + noneStatus);
    check(noneAlloc > 0 && optAlloc <= (long) (0.8 * noneAlloc),
        "w34p-alloc-reduction-20pct", "opt=" + optAlloc + " none=" + noneAlloc);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    checkStructural();
    ProgramJars jars = buildProgramJars();
    checkBytecode(jars);
    checkEscapeSink();
    checkReplacePrefix();
    checkEmittedSpecs(jars);
    checkStdoutParity(jars);
    checkAllocation(jars);
    System.out.println("Wave34PEvaluatedStringSinkAndReplaceCheck: " + passed + "/"
        + total + " assertions passed");
    if (!failures.isEmpty()) {
      System.out.println("FAILURES:");
      for (String f : failures) {
        System.out.println("  - " + f);
      }
      System.exit(1);
    }
  }
}
