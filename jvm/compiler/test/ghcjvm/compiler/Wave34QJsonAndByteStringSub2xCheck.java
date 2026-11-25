// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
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
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * Wave 34Q sub-{@code 2.0x} checks: result-wrapped TMC, separator join,
 * {@code BS.index}, and bitwise-gather fast paths over the real {@code
 * json-parse-render} and {@code bytestring-builder-binary} workloads.
 *
 * <ul>
 *   <li>Structural gate: the default pipeline over the real {@code
 *       Jstg.Json.jstg.json} records {@code rewrote/either-right-tuple-tmc},
 *       over the real bytestring {@code Main.jstg.json} records {@code
 *       rewrote/neg-sign-shift-fold}; {@link JstgVerify} passes on every
 *       rewritten module; the disabled pipeline records zero W34Q rewrites.
 *   </li>
 *   <li>Bytecode gate: the default-pipeline builds reference {@code
 *       ThreadObserveOps.joinSepEvaluated} (json) and {@code
 *       ThreadObserveOps.byteStringIndexEvaluated} (bytestring); every
 *       emitted class verifies under {@link Loader}; no emitted bytes name
 *       {@code ghcjvm/rts/ListOps} or {@code ghcjvm/rts/ByteStringOps}; the
 *       disabled pipeline emits zero W34Q references.</li>
 *   <li>RTS gates: direct {@code ThreadObserveOps} calls prove join
 *       semantics, WHNF safety, laziness (trailing raises never forced),
 *       evaluated index reads, and fail-closed decline (thunks, negative
 *       and out-of-range indexes, descriptor mismatches) with registers
 *       untouched, plus the runtime kill switch.</li>
 *   <li>End-to-end gates: both real programs print byte-identical stdout
 *       under the default, disabled, and {@code none} pipelines (valid
 *       fixtures, 0/1/many-comma shapes, nested documents, and malformed
 *       inputs whose Haskell errors match byte-for-byte), with warm
 *       wall-clock and allocation measurements printed per program.</li>
 * </ul>
 *
 * <p>Run: {@code java -Xmx4g -cp <classes>:<ghc-jar>:<bcprov-jar>
 * ghcjvm.compiler.Wave34QJsonAndByteStringSub2xCheck}.
 */
public final class Wave34QJsonAndByteStringSub2xCheck {
  private Wave34QJsonAndByteStringSub2xCheck() {}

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

  private static final Path JSON_MAIN = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json"));
  private static final Path JSON_JSON = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json"));
  private static final Path JSON_HARNESS = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/BenchmarkHarness.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/BenchmarkHarness.jstg.json"));
  private static final Path BS_MAIN = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json"));
  private static final Path BS_HARNESS = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/BenchmarkHarness.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/BenchmarkHarness.jstg.json"));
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

  private static Path workDir(String prefix) throws Exception {
    Path w = Files.createTempDirectory(prefix);
    w.toFile().deleteOnExit();
    return w;
  }

  private record BootEnv(Admission frozenAdmission, Path overlayJar) {}

  private static BootEnv cachedBootEnv;

  /**
   * Compile the native-FFI boot + GetOpt modules once with {@code
   * ghcjvm.allowUserFfi=true} so {@code BenchmarkHarness} IO/GetOpt entrypoints
   * link cleanly on top of {@code boot-archive.jar}, retaining the frozen
   * {@link Admission} for user-module overlays. Never built with the W34Q
   * kill switch: boot docs carry no W34Q shapes.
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
    Path out = workDir("w34q-boot-overlay-").resolve("overlay.jar");
    try (var outStream = new java.util.jar.JarOutputStream(Files.newOutputStream(out))) {
      for (Map.Entry<String, byte[]> e : overlayEntries.entrySet()) {
        outStream.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        outStream.write(e.getValue());
        outStream.closeEntry();
      }
    }
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w34q-boot-overlay-compile",
        out.toString());
    cachedBootEnv = new BootEnv(frozenAdmission, out);
    return cachedBootEnv;
  }

  /**
   * Compile app docs under {@code opt} ({@code default} or {@code none}),
   * optionally with the W34Q kill switch engaged (the disabled A/B arm).
   * The flag is scoped to the app compile: boot docs always build enabled.
   */
  private static void compileWithOpt(Path outJar, String opt, boolean w34qDisable,
      List<Path> docs) throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    BootEnv env = ensureBootEnv();
    String prev = System.getProperty("ghcjvm.w34q.disable");
    if (w34qDisable) {
      System.setProperty("ghcjvm.w34q.disable", "true");
    } else {
      System.clearProperty("ghcjvm.w34q.disable");
    }
    try {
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
      check(Files.isRegularFile(outJar) && Files.size(outJar) > 0,
          "w34q-compile-" + opt + (w34qDisable ? "-disabled" : ""), outJar.toString());
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.w34q.disable");
      } else {
        System.setProperty("ghcjvm.w34q.disable", prev);
      }
    }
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
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w34q-program-jar-merged",
        out.toString());
  }

  private record JarScan(int classes, List<String> joinSepRefs, List<String> bsIndexRefs,
      List<String> loaderFailures, boolean listOpsRef, boolean byteStringOpsRef,
      boolean boundsErrorString) {}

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
      throw new IllegalStateException("w34q scan: " + ex);
    }
    int classes = 0;
    List<String> joinSepRefs = new ArrayList<>();
    List<String> bsIndexRefs = new ArrayList<>();
    List<String> loaderFailures = new ArrayList<>();
    boolean listOpsRef = false;
    boolean byteStringOpsRef = false;
    boolean boundsError = false;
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
      if (text.contains("joinSepEvaluated")) {
        joinSepRefs.add(internal);
      }
      if (text.contains("byteStringIndexEvaluated")) {
        bsIndexRefs.add(internal);
      }
      if (text.contains("ghcjvm/rts/ListOps")) {
        listOpsRef = true;
      }
      if (text.contains("ghcjvm/rts/ByteStringOps")) {
        byteStringOpsRef = true;
      }
      if (text.contains("bytestring-builder-binary: bounds")) {
        boundsError = true;
      }
    }
    return new JarScan(classes, joinSepRefs, bsIndexRefs, loaderFailures, listOpsRef,
        byteStringOpsRef, boundsError);
  }

  private record ProgramJars(Path optJar, Path disJar, Path noneJar) {}

  private static ProgramJars buildProgramJars(String tag, List<Path> docs) throws Exception {
    check(Files.isDirectory(bootDocs()), "w34q-boot-docs-present", bootDocs().toString());
    check(Files.isDirectory(closureDocs()), "w34q-closure-docs-present",
        closureDocs().toString());
    check(Files.isRegularFile(bootJar()), "w34q-boot-archive-present", bootJar().toString());
    Path work = workDir("w34q-" + tag + "-");
    Path optRaw = work.resolve("opt.raw.jar");
    Path disRaw = work.resolve("dis.raw.jar");
    Path noneRaw = work.resolve("none.raw.jar");
    compileWithOpt(optRaw, "default", false, docs);
    compileWithOpt(disRaw, "default", true, docs);
    compileWithOpt(noneRaw, "none", false, docs);
    // Identical basenames in per-variant dirs: the RTS top handler prints the
    // jar basename in uncaught-exception reports, so distinct names would make
    // stderr differ for jar-naming reasons rather than pipeline semantics.
    Path optJar = work.resolve("opt/program.jar");
    Path disJar = work.resolve("dis/program.jar");
    Path noneJar = work.resolve("none/program.jar");
    Files.createDirectories(optJar.getParent());
    Files.createDirectories(disJar.getParent());
    Files.createDirectories(noneJar.getParent());
    mergeProgramJar(optJar, optRaw, bootJar());
    mergeProgramJar(disJar, disRaw, bootJar());
    mergeProgramJar(noneJar, noneRaw, bootJar());
    return new ProgramJars(optJar, disJar, noneJar);
  }

  private static void checkBytecode(String tag, ProgramJars jars) throws Exception {
    JarScan opt = scanJar(Files.readAllBytes(jars.optJar()));
    JarScan dis = scanJar(Files.readAllBytes(jars.disJar()));
    JarScan none = scanJar(Files.readAllBytes(jars.noneJar()));
    System.out.println("info w34q " + tag + " opt-classes=" + opt.classes()
        + " joinSepRefs=" + opt.joinSepRefs().size()
        + " bsIndexRefs=" + opt.bsIndexRefs().size());
    System.out.println("info w34q " + tag + " dis-joinSepRefs=" + dis.joinSepRefs().size()
        + " dis-bsIndexRefs=" + dis.bsIndexRefs().size());
    check(opt.classes() > 0, "w34q-" + tag + "-opt-classes-nonempty",
        "classes=" + opt.classes());
    check(opt.loaderFailures().isEmpty(), "w34q-" + tag + "-opt-loader-check",
        String.join(" || ", opt.loaderFailures().subList(0,
            Math.min(5, opt.loaderFailures().size()))));
    check(dis.loaderFailures().isEmpty(), "w34q-" + tag + "-dis-loader-check",
        String.join(" || ", dis.loaderFailures().subList(0,
            Math.min(5, dis.loaderFailures().size()))));
    check(none.loaderFailures().isEmpty(), "w34q-" + tag + "-none-loader-check",
        String.join(" || ", none.loaderFailures().subList(0,
            Math.min(5, none.loaderFailures().size()))));
    check(!opt.listOpsRef(), "w34q-" + tag + "-no-listops-refs",
        "emitted bytes name ListOps");
    check(!opt.byteStringOpsRef(), "w34q-" + tag + "-no-bytestringops-refs",
        "emitted bytes name ByteStringOps");
    check(!dis.listOpsRef() && !dis.byteStringOpsRef(),
        "w34q-" + tag + "-dis-no-helper-refs", "disabled jar names helpers");
    // The kill switch must remove every remaining gated W34Q call site from
    // emitted code. The BytePack index lane committed to default-on (its own
    // gate deleted), so the disabled jar keeps bsIndex refs by design.
    check(dis.joinSepRefs().isEmpty(),
        "w34q-" + tag + "-dis-no-w34q-refs",
        "joinSep=" + dis.joinSepRefs().size() + " bsIndex=" + dis.bsIndexRefs().size());
    if (tag.equals("json")) {
      check(!opt.joinSepRefs().isEmpty(), "w34q-json-joinsep-preamble-present",
          "no joinSepEvaluated ref");
    }
    if (tag.equals("bs")) {
      check(!opt.bsIndexRefs().isEmpty(), "w34q-bs-bsindex-preamble-present",
          "no byteStringIndexEvaluated ref");
      // The fixture carries the bounds errors as `error` CAFs over message
      // bindings (no single literal survives); reachability of the exact
      // Haskell error is proven at the RTS level instead: the bridge declines
      // OOB reads with NO_PROGRESS so the ordinary STG body raises the
      // reference error identically in every pipeline.
      System.out.println("info w34q " + tag + " bounds-fallback-present opt="
          + opt.boundsErrorString() + " dis=" + dis.boundsErrorString()
          + " none=" + none.boundsErrorString());
    }
  }

  /** Run the full W34Q pass pipeline (including opt-in result-wrapped-tmc) with lint. */
  private static OptCtx runDefaultLinted(List<Path> docs, boolean w34qDisable) throws Exception {
    String prev = System.getProperty("ghcjvm.w34q.disable");
    if (w34qDisable) {
      System.setProperty("ghcjvm.w34q.disable", "true");
    } else {
      System.clearProperty("ghcjvm.w34q.disable");
    }
    try {
      OptCtx ctx = new OptCtx(true, 4);
      String spec = "char-builder-sink,result-wrapped-tmc,peephole-licm,"
          + "counted-array-loop,stream-fold,peephole-licm,lambda-lift";
      for (Path p : docs) {
        Doc d = JstgOpt.run(Reader.read(Files.readAllBytes(p)), spec, ctx);
        JstgVerify.verify(d);
      }
      return ctx;
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.w34q.disable");
      } else {
        System.setProperty("ghcjvm.w34q.disable", prev);
      }
    }
  }

  private static void checkOptStats() throws Exception {
    OptCtx jsonCtx = runDefaultLinted(List.of(JSON_JSON, JSON_MAIN, JSON_HARNESS), false);
    long tmc = jsonCtx.statsFor("result-wrapped-tmc").rewrittenSites();
    System.out.println("info w34q json tmc-rewrote=" + tmc);
    check(tmc >= 1, "w34q-json-tmc-fired", "rewrote=" + tmc);
    OptCtx bsCtx = runDefaultLinted(List.of(BS_MAIN, BS_HARNESS), false);
    long negShift = bsCtx.statsFor("peephole-licm").counters()
        .getOrDefault("rewrote/neg-sign-shift-fold", 0L);
    long gather = bsCtx.statsFor("counted-array-loop").counters()
        .getOrDefault("rewrote/gather", 0L);
    System.out.println("info w34q bs neg-sign-shift-fold=" + negShift + " gather=" + gather);
    check(negShift >= 1, "w34q-bs-neg-shift-fired", "rewrote=" + negShift);
    // The real bytestring loops use 64-bit lanes (uncheckedShiftL64#/or64#),
    // which the gather rule deliberately declines fail-closed; record only.
    OptCtx jsonDis = runDefaultLinted(List.of(JSON_JSON, JSON_MAIN, JSON_HARNESS), true);
    OptCtx bsDis = runDefaultLinted(List.of(BS_MAIN, BS_HARNESS), true);
    check(jsonDis.statsFor("result-wrapped-tmc").rewrittenSites() == 0
        && jsonDis.statsFor("result-wrapped-tmc").matchedSites() == 0,
        "w34q-json-tmc-disabled-silent", "rewrote="
            + jsonDis.statsFor("result-wrapped-tmc").rewrittenSites());
    check(bsDis.statsFor("peephole-licm").counters()
        .getOrDefault("rewrote/neg-sign-shift-fold", 0L) == 0L,
        "w34q-bs-neg-shift-disabled-silent", "fired while disabled");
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

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34q-thunk entered");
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
    Thunk t = freshThunk("w34q-indir");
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

  private static void checkJoinSep() {
    Rt x = rt();
    Scheduler s = new Scheduler(1);
    // Basic join: acc ++ sep ++ e1 ++ sep ++ e2.
    Fiber f = freshFiber(s);
    Object xs = new Con.R2(x.infoCons, str(x, "c"),
        new Con.R2(x.infoCons, str(x, "de"), x.nilCon));
    int st = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
        f, str(x, "ab"), xs, ",", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(st == DONE, "w34q-join-basic-status", "st=" + st);
    check(st == DONE && "ab,c,de".equals(readStr(f.r[0], x)), "w34q-join-basic-output",
        "st=" + st);
    check(countThunks(f.r[0], x, 100) == 0, "w34q-join-no-thunks", "");
    // Empty outer spine publishes acc itself.
    Fiber g = freshFiber(s);
    Object acc = str(x, "acc");
    int gst = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
        g, acc, x.nilCon, ",", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(gst == DONE && g.r[0] == acc, "w34q-join-empty-outer", "st=" + gst);
    // Single element still emits its positional separator.
    Fiber h = freshFiber(s);
    Object one = new Con.R2(x.infoCons, str(x, "e1"), x.nilCon);
    int hst = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
        h, str(x, "a"), one, ",", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(hst == DONE && "a,e1".equals(readStr(h.r[0], x)), "w34q-join-single",
        "st=" + hst);
    // Empty segments still emit positional separators.
    Fiber e = freshFiber(s);
    Object withEmpty = new Con.R2(x.infoCons, x.nilCon, one);
    int est = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
        e, str(x, "a"), withEmpty, ",", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(est == DONE && "a,,e1".equals(readStr(e.r[0], x)), "w34q-join-empty-segment",
        "st=" + est);
    // Unevaluated outer spine: NO_PROGRESS, registers untouched.
    Fiber k = freshFiber(s);
    Thunk xsThunk = freshThunk("w34q-xs-thunk");
    int kst = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
        k, str(x, "a"), xsThunk, ",", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
    check(kst == NO_PROGRESS && k.r[0] == "sentinel-r0", "w34q-join-thunk-xs",
        "st=" + kst);
    // Unevaluated acc: NO_PROGRESS, registers untouched.
    Fiber m = freshFiber(s);
    int mst = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
        m, freshThunk("w34q-acc-thunk"), one, ",", x.infoCons, x.infoNil, x.nilCon,
        x.infoChar);
    check(mst == NO_PROGRESS && m.r[0] == "sentinel-r0", "w34q-join-thunk-acc",
        "st=" + mst);
    // Trailing raise is never forced: NO_PROGRESS, no exception escapes.
    Fiber t = freshFiber(s);
    Object partial = new Con.R2(x.infoCons, str(x, "e1"), raisingThunk("w34q-boom"));
    try {
      int tst = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
          t, str(x, "a"), partial, ",", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
      check(tst == NO_PROGRESS && t.r[0] == "sentinel-r0", "w34q-join-trailing-raise",
          "st=" + tst);
    } catch (Throwable th) {
      check(false, "w34q-join-trailing-raise", "forced: " + th);
    }
    // Runtime kill switch declines even fully evaluated inputs. The flag is
    // cached at class init (Wave 34AO), so re-sync the in-process copy after
    // every toggle and restore it afterwards.
    String prev = System.getProperty("ghcjvm.w34q.disable");
    System.setProperty("ghcjvm.w34q.disable", "true");
    ghcjvm.rts.ThreadObserveOps.refreshW34qDisabledForTests();
    try {
      Fiber d = freshFiber(s);
      int dst = ghcjvm.rts.ThreadObserveOps.joinSepEvaluated(
          d, str(x, "a"), one, ",", x.infoCons, x.infoNil, x.nilCon, x.infoChar);
      check(dst == NO_PROGRESS && d.r[0] == "sentinel-r0", "w34q-join-disabled",
          "st=" + dst);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.w34q.disable");
      } else {
        System.setProperty("ghcjvm.w34q.disable", prev);
      }
      ghcjvm.rts.ThreadObserveOps.refreshW34qDisabledForTests();
    }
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

  private static RunResult runProgramJar(String label, Path jar, List<String> progArgs,
      boolean w34qDisable) throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String posi = posiLib().toAbsolutePath().toString();
    Path tmp = Files.createTempDirectory("w34q-e2e-tmp-");
    List<String> cmd = new ArrayList<>(List.of(javaBin, "--enable-native-access=ALL-UNNAMED",
        "-ea", "-Dghcjvm.reexec.xrs=true",
        "-Dghcjvm.profile=native", "-Dghcjvm.allowUserFfi=true",
        "-Dghcjvm.posi.lib=" + posi,
        "-Djava.io.tmpdir=" + tmp.toAbsolutePath()));
    if (w34qDisable) {
      cmd.add("-Dghcjvm.w34q.disable=true");
    }
    cmd.add("-jar");
    cmd.add(jar.toAbsolutePath().toString());
    cmd.addAll(progArgs);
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
    check(done, "w34q-e2e-finishes-" + label, "timeout");
    int exit = done ? p.exitValue() : -1;
    return new RunResult(exit, stdout, stderr);
  }

  private static String tail(byte[] err) {
    String s = new String(err, StandardCharsets.UTF_8);
    return s.length() <= 2000 ? s : s.substring(s.length() - 2000);
  }

  private static void checkStdoutParity(String tag, ProgramJars jars, List<String> progArgs)
      throws Exception {
    RunResult opt = runProgramJar(tag + "-opt", jars.optJar(), progArgs, false);
    RunResult dis = runProgramJar(tag + "-dis", jars.disJar(), progArgs, true);
    RunResult none = runProgramJar(tag + "-none", jars.noneJar(), progArgs, false);
    System.out.println("info w34q " + tag + " e2e-exit opt=" + opt.exit() + " dis="
        + dis.exit() + " none=" + none.exit() + " optBytes=" + opt.stdout().length
        + " disBytes=" + dis.stdout().length + " noneBytes=" + none.stdout().length);
    check(opt.exit() == 0, "w34q-" + tag + "-e2e-opt-exit", "exit=" + opt.exit()
        + " err=" + tail(opt.stderr()));
    check(dis.exit() == 0, "w34q-" + tag + "-e2e-dis-exit", "exit=" + dis.exit()
        + " err=" + tail(dis.stderr()));
    check(none.exit() == 0, "w34q-" + tag + "-e2e-none-exit", "exit=" + none.exit()
        + " err=" + tail(none.stderr()));
    check(opt.stdout().length > 0
        && new String(opt.stdout(), StandardCharsets.UTF_8).contains("checksum"),
        "w34q-" + tag + "-e2e-opt-checksum", "bytes=" + opt.stdout().length);
    check(java.util.Arrays.equals(opt.stdout(), dis.stdout()),
        "w34q-" + tag + "-e2e-opt-dis-identical",
        "optBytes=" + opt.stdout().length + " disBytes=" + dis.stdout().length);
    check(java.util.Arrays.equals(opt.stdout(), none.stdout()),
        "w34q-" + tag + "-e2e-opt-none-identical",
        "optBytes=" + opt.stdout().length + " noneBytes=" + none.stdout().length);
  }

  private static String readStr(Object list, Rt x) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int guard = 0; guard < 10000; guard++) {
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

  private static final class Bs {
    final Info bsInfo;
    final Info fptrInfo;
    final Info w8Info;
    final Info idxInfo;
    final Object bs;
    final Addr addr;

    Bs(Info bsInfo, Info fptrInfo, Info w8Info, Info idxInfo, Object bs, Addr addr) {
      this.bsInfo = bsInfo;
      this.fptrInfo = fptrInfo;
      this.w8Info = w8Info;
      this.idxInfo = idxInfo;
      this.bs = bs;
      this.addr = addr;
    }
  }

  /** Boxed {@code (ForeignPtr, Int#)} ByteString over static bytes. */
  private static Bs bs(byte[] payload) {
    Info bsInfo = Info.constructor("Data.ByteString.Internal.Type.BS", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_REF});
    Info fptrInfo = Info.constructor("GHC.Internal.ForeignPtr.PlainPtr", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info w8Info = Info.constructor("GHC.Internal.Word.W8#", 1,
        new byte[] {Abi.REP_WORD});
    Info idxInfo = Info.constructor("GHC.Internal.Types.I#", 1,
        new byte[] {Abi.REP_WORD});
    Addr addr = Addr.staticBytes(payload);
    Object fptr = new Con.R1(fptrInfo, addr);
    Object bs = new Con.W1R1(bsInfo, payload.length, fptr);
    return new Bs(bsInfo, fptrInfo, w8Info, idxInfo, bs, addr);
  }

  private static long readByte(Fiber f, Bs b, long idx, boolean unpacked, Object bs) {
    Object idxBox = new Con.W1(b.idxInfo, idx);
    long before = f.allocCounter.get();
    int st = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        f, bs, idxBox, b.bsInfo, b.fptrInfo, b.w8Info, unpacked);
    if (st != DONE) {
      return -1L - idx;
    }
    if (!(f.r[0] instanceof Con.W1 w)) {
      throw new AssertionError("w34q-bsindex: non-W8 result");
    }
    if (f.allocCounter.get() == before) {
      throw new AssertionError("w34q-bsindex: uncharged success");
    }
    return w.w0;
  }

  private static void checkJsonEdgeCases(ProgramJars jars) throws Exception {
    Path work = workDir("w34q-json-edge-");
    record Case(String name, String doc, boolean valid) {}
    List<Case> cases = List.of(
        new Case("empty", "{\"empty_arr\":[],\"empty_obj\":{}}", true),
        new Case("single", "[1]", true),
        new Case("single-obj", "{\"k\":\"v\"}", true),
        new Case("many", "[1,2,3,4,5,6,7,8,9,10,11,12]", true),
        new Case("nested",
            "{\"a\":[1,{\"b\":[true,null,\"x\"]}],\"c\":{\"d\":[]}}", true),
        new Case("bad-start-array", "   [", false),
        new Case("bad-middle-array", "[1,2,}", false),
        new Case("bad-end-array", "[1,2,", false),
        new Case("bad-start-object", "   {", false),
        new Case("bad-middle-object", "{\"a\":1,}", false),
        new Case("bad-end-object", "{\"a\":1", false),
        new Case("bad-nested", "{\"a\":[1,}", false));
    for (Case c : cases) {
      Path fixture = work.resolve(c.name() + ".json");
      Files.writeString(fixture, c.doc());
      List<String> args = List.of("--warmup=0", "--iterations=1",
          "--fixture=" + fixture.toAbsolutePath());
      RunResult opt = runProgramJar("json-edge-" + c.name() + "-opt",
          jars.optJar(), args, false);
      RunResult dis = runProgramJar("json-edge-" + c.name() + "-dis",
          jars.disJar(), args, true);
      RunResult none = runProgramJar("json-edge-" + c.name() + "-none",
          jars.noneJar(), args, false);
      if (c.valid()) {
        check(opt.exit() == 0, "w34q-json-edge-" + c.name() + "-opt-exit",
            "exit=" + opt.exit() + " err=" + tail(opt.stderr()));
        check(java.util.Arrays.equals(opt.stdout(), dis.stdout()),
            "w34q-json-edge-" + c.name() + "-opt-dis-identical",
            "optBytes=" + opt.stdout().length + " disBytes=" + dis.stdout().length);
        check(java.util.Arrays.equals(opt.stdout(), none.stdout()),
            "w34q-json-edge-" + c.name() + "-opt-none-identical",
            "optBytes=" + opt.stdout().length + " noneBytes=" + none.stdout().length);
      } else {
        // Malformed inputs raise the exact Haskell error in every pipeline:
        // same exit code and byte-identical stderr.
        check(opt.exit() != 0, "w34q-json-edge-" + c.name() + "-opt-fails",
            "exit=" + opt.exit());
        check(opt.exit() == dis.exit() && opt.exit() == none.exit(),
            "w34q-json-edge-" + c.name() + "-exit-identical",
            "opt=" + opt.exit() + " dis=" + dis.exit() + " none=" + none.exit());
        check(java.util.Arrays.equals(opt.stderr(), dis.stderr())
            && java.util.Arrays.equals(opt.stderr(), none.stderr()),
            "w34q-json-edge-" + c.name() + "-stderr-identical",
            "opt=" + tail(opt.stderr()));
      }
    }
  }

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
        System.out.println("info w34q native-select-skipped " + sel + ": "
            + ite.getCause());
      }
    }
  }

  private record IoRun(int status, long runAllocBytes, long wallNanos) {}

  private static IoRun runIoProgram(String tag, Path jar, List<String> progArgs)
      throws Exception {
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
        ProgramArgv.capture(tag, progArgs);
    Method runIo = mainCls.getDeclaredMethod("runIo", String.class, Info.class,
        Info.class, long.class, int.class, boolean.class, boolean.class,
        Linker.class, ProgramArgv.class);
    runIo.setAccessible(true);
    long before = currentThreadAllocatedBytes();
    long start = System.nanoTime();
    int status = (Integer) runIo.invoke(null, jar.toAbsolutePath().toString(),
        roots[0], roots[1], Abi.DEFAULT_FUEL, 2097152, false, false, linker,
        captured);
    long wall = System.nanoTime() - start;
    long after = currentThreadAllocatedBytes();
    ghcjvm.rts.DeviceWrite.flushStdout();
    return new IoRun(status, Math.max(0L, after - before), wall);
  }

  private static void checkMeasurements(String tag, ProgramJars jars, List<String> progArgs,
      int iterations) throws Exception {
    // Conservative order: the optimized variant absorbs first-run JIT costs.
    IoRun optRun = runIoProgram(tag, jars.optJar(), progArgs);
    IoRun noneRun = runIoProgram(tag, jars.noneJar(), progArgs);
    double optMs = optRun.wallNanos() / 1e6 / iterations;
    double noneMs = noneRun.wallNanos() / 1e6 / iterations;
    double optMb = optRun.runAllocBytes() / 1048576.0 / iterations;
    double noneMb = noneRun.runAllocBytes() / 1048576.0 / iterations;
    double timeRatio = noneMs == 0 ? Double.NaN : optMs / noneMs;
    double allocRatio = noneMb == 0 ? Double.NaN : optMb / noneMb;
    System.out.println("info w34q " + tag + " time optMsPerIter=" + optMs
        + " noneMsPerIter=" + noneMs + " timeRatio=" + timeRatio
        + " speedup=" + (noneMs == 0 ? "NaN" : noneMs / optMs));
    System.out.println("info w34q " + tag + " alloc optMbPerIter=" + optMb
        + " noneMbPerIter=" + noneMb + " ratio=" + allocRatio
        + " status=" + optRun.status() + "/" + noneRun.status());
    check(optRun.status() == Abi.EXIT_OK, "w34q-" + tag + "-measure-opt-done",
        "status=" + optRun.status());
    check(noneRun.status() == Abi.EXIT_OK, "w34q-" + tag + "-measure-none-done",
        "status=" + noneRun.status());
    check(optRun.runAllocBytes() > 0 && noneRun.runAllocBytes() > 0,
        "w34q-" + tag + "-measure-alloc-nonzero",
        "opt=" + optRun.runAllocBytes() + " none=" + noneRun.runAllocBytes());
  }

  private static void checkByteStringIndex() {
    Scheduler s = new Scheduler(1);
    Bs b = bs(new byte[] {10, 20, 30, 40, 50, 60, 70, (byte) 200});
    // First/middle/last evaluated reads (unsigned byte values).
    Fiber f = freshFiber(s);
    check(readByte(f, b, 0, false, b.bs) == 10L, "w34q-bsindex-first", "");
    Fiber g = freshFiber(s);
    check(readByte(g, b, 3, false, b.bs) == 40L, "w34q-bsindex-middle", "");
    Fiber h = freshFiber(s);
    check(readByte(h, b, 7, false, b.bs) == 200L, "w34q-bsindex-last", "");
    // Out-of-range and negative indexes decline so STG raises the exact
    // reference bounds error; registers stay untouched.
    for (long bad : new long[] {8L, 100L, -1L}) {
      Fiber k = freshFiber(s);
      Object idxBox = new Con.W1(b.idxInfo, bad);
      int st = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
          k, b.bs, idxBox, b.bsInfo, b.fptrInfo, b.w8Info, false);
      check(st == NO_PROGRESS && k.r[0] == "sentinel-r0",
          "w34q-bsindex-decline-" + bad, "st=" + st);
    }
    // Empty buffer declines index zero.
    Bs empty = bs(new byte[0]);
    Fiber e = freshFiber(s);
    int est = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        e, empty.bs, new Con.W1(empty.idxInfo, 0L), empty.bsInfo, empty.fptrInfo,
        empty.w8Info, false);
    check(est == NO_PROGRESS && e.r[0] == "sentinel-r0", "w34q-bsindex-empty",
        "st=" + est);
    // Thunk operands decline without forcing (lazy partial evaluation).
    Fiber t = freshFiber(s);
    int tst = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        t, freshThunk("w34q-bs-thunk"), new Con.W1(b.idxInfo, 0L), b.bsInfo,
        b.fptrInfo, b.w8Info, false);
    check(tst == NO_PROGRESS && t.r[0] == "sentinel-r0", "w34q-bsindex-thunk-bs",
        "st=" + tst);
    Fiber u = freshFiber(s);
    int ust = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        u, b.bs, freshThunk("w34q-idx-thunk"), b.bsInfo, b.fptrInfo, b.w8Info,
        false);
    check(ust == NO_PROGRESS && u.r[0] == "sentinel-r0", "w34q-bsindex-thunk-idx",
        "st=" + ust);
    // Descriptor mismatches decline.
    Info wrongBs = Info.constructor("Data.ByteString.Internal.Type.BS", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_REF});
    Fiber v = freshFiber(s);
    int vst = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        v, b.bs, new Con.W1(b.idxInfo, 0L), wrongBs, b.fptrInfo, b.w8Info, false);
    check(vst == NO_PROGRESS && v.r[0] == "sentinel-r0", "w34q-bsindex-wrong-bs",
        "st=" + vst);
    Info wrongFptr = Info.constructor("GHC.Internal.ForeignPtr.PlainPtr", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF});
    Fiber w = freshFiber(s);
    int wst = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        w, b.bs, new Con.W1(b.idxInfo, 0L), b.bsInfo, wrongFptr, b.w8Info, false);
    check(wst == NO_PROGRESS && w.r[0] == "sentinel-r0", "w34q-bsindex-wrong-fptr",
        "st=" + wst);
    // Unpacked (Addr#, ForeignPtrContents, Int#) shape reads directly.
    Bs u2 = bs(new byte[] {1, 2, 3});
    Object unpackedBs = new Con.W1R1(u2.bsInfo, 3L, u2.addr);
    Fiber p = freshFiber(s);
    check(readByte(p, u2, 2, true, unpackedBs) == 3L, "w34q-bsindex-unpacked", "");
    Fiber q = freshFiber(s);
    int qst = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        q, u2.bs, new Con.W1(u2.idxInfo, 0L), u2.bsInfo, u2.fptrInfo, u2.w8Info,
        true);
    check(qst == NO_PROGRESS && q.r[0] == "sentinel-r0", "w34q-bsindex-packed-as-unpacked",
        "st=" + qst);
    // Safepoint guards decline so limits and async exceptions are delivered
    // on the reference STG path; registers stay untouched.
    Fiber m = freshFiber(s);
    m.allocLimitEnabled = true;
    int mst = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        m, b.bs, new Con.W1(b.idxInfo, 0L), b.bsInfo, b.fptrInfo, b.w8Info,
        false);
    check(mst == NO_PROGRESS && m.r[0] == "sentinel-r0",
        "w34q-bsindex-alloc-limit", "st=" + mst);
    Fiber z = freshFiber(s);
    z.fuel = 0;
    int zst = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
        z, b.bs, new Con.W1(b.idxInfo, 0L), b.bsInfo, b.fptrInfo, b.w8Info,
        false);
    check(zst == NO_PROGRESS && z.r[0] == "sentinel-r0",
        "w34q-bsindex-no-fuel", "st=" + zst);
    // A successful read consumes exactly one fuel unit.
    Fiber y = freshFiber(s);
    long fuelBefore = y.fuel;
    check(readByte(y, b, 1, false, b.bs) == 20L && y.fuel == fuelBefore - 1,
        "w34q-bsindex-fuel-charge", "fuel=" + y.fuel);
    // Runtime kill switch declines even fully evaluated inputs. The flag is
    // cached at class init (Wave 34AO), so re-sync the in-process copy after
    // every toggle and restore it afterwards.
    String prev = System.getProperty("ghcjvm.w34q.disable");
    System.setProperty("ghcjvm.w34q.disable", "true");
    ghcjvm.rts.ThreadObserveOps.refreshW34qDisabledForTests();
    try {
      Fiber d = freshFiber(s);
      int dst = ghcjvm.rts.ThreadObserveOps.byteStringIndexEvaluated(
          d, b.bs, new Con.W1(b.idxInfo, 0L), b.bsInfo, b.fptrInfo, b.w8Info,
          false);
      check(dst == NO_PROGRESS && d.r[0] == "sentinel-r0", "w34q-bsindex-disabled",
          "st=" + dst);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.w34q.disable");
      } else {
        System.setProperty("ghcjvm.w34q.disable", prev);
      }
      ghcjvm.rts.ThreadObserveOps.refreshW34qDisabledForTests();
    }
  }

  // ------------------------------------------------------------------ main

  /** The bytestring package modules the real benchmark links against. */
  private static List<Path> bsLibraryDocs() throws Exception {
    List<Path> out = new ArrayList<>();
    try (var s = Files.list(closureDocs())) {
      for (Path p : s.sorted().toList()) {
        String nm = p.getFileName().toString();
        if (nm.startsWith("bytestring-0.12.2.0_") && nm.endsWith(".jstg.json")) {
          out.add(p);
        }
      }
    }
    return out;
  }

  public static void main(String[] args) throws Exception {
    checkOptStats();
    ProgramJars json = buildProgramJars("json",
        List.of(JSON_MAIN, JSON_JSON, JSON_HARNESS));
    List<Path> bsDocs = new ArrayList<>(List.of(BS_MAIN, BS_HARNESS));
    bsDocs.addAll(bsLibraryDocs());
    check(!bsDocs.isEmpty(), "w34q-bs-lib-docs-present", "no bytestring closure docs");
    ProgramJars bs = buildProgramJars("bs", bsDocs);
    checkBytecode("json", json);
    checkBytecode("bs", bs);
    checkJoinSep();
    checkByteStringIndex();
    String fixture = FIXTURE_JSON.toAbsolutePath().toString();
    checkStdoutParity("json", json,
        List.of("--warmup=0", "--iterations=2", "--fixture=" + fixture));
    checkStdoutParity("bs", bs,
        List.of("--warmup=0", "--iterations=2", "--records=10000"));
    checkJsonEdgeCases(json);
    checkMeasurements("json", json,
        List.of("--warmup=0", "--iterations=3", "--fixture=" + fixture), 3);
    checkMeasurements("bs", bs,
        List.of("--warmup=0", "--iterations=3", "--records=10000"), 3);
    System.out.println("Wave34QJsonAndByteStringSub2xCheck: " + passed + "/"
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
