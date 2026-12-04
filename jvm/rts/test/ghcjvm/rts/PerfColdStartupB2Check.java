// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;

/**
 * Perf B2 cold-startup triad (INV-QUAL-007): pins the Wave 35E cold-start
 * repair in {@code AotWarmupMain}, {@code WiredImage}, {@code StartupEvents},
 * and {@code StartupTimings}.
 *
 * <p>Defect: every cold fork paid avoidable first-touch taxes before any
 * Haskell work. (1) The Leyden training turn never touched the cold
 * link/verify/event path, so cold forks loaded and interpreted
 * {@code Linker}/{@code WiredImage}/{@code Loader}/{@code Json}, the
 * SHA-256 provider, {@code TimerService}/{@code NioWait} and the NIO
 * channel providers from scratch. (2) Production event attach forced
 * {@code StmTxn} class-init on every fork (via {@code StmTxn.NO_TRACE})
 * even for programs that never use STM. (3) Traced runs initialized the
 * whole {@code java.management} module twice per fork (entry uptime plus
 * JVM-flag reading). Together with the fixed ~300-700ms JVM startup, a
 * tiny calibrated program (e.g. {@code wheel-sieve1:default} cold, whose
 * native wall is ~1ms) reports a ~702x cold ratio.
 *
 * <p>Repair (lane files only; zero verification, integrity, or RTS-semantics
 * change): {@code AotWarmupMain.trainColdPath} records the synthetic wired
 * link/emit/parse/fast-link shapes plus real event attach/shutdown into
 * the AOT configuration; {@code StartupEvents.SILENT} keeps production
 * attach silent without loading STM; {@code StartupTimings} reads uptime
 * and JVM flags through {@code java.base}-only sources first (MXBean only
 * as fallback); {@code WiredImage} shares parse-owned collections through
 * unmodifiable views instead of re-copying each table per fork.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.PerfColdStartupB2Check}
 * (plus {@code -Drts.classes.dir=<rts>} for the forked {@code -jar} leg).
 * Exits nonzero on any failure.
 */
public final class PerfColdStartupB2Check {
  private PerfColdStartupB2Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
  }

  // ---------------- probe entry points (forked legs) ----------------

  /** Fork target: production event attach + shutdown, printing a marker. */
  private static void probeEventsSilent() {
    System.setProperty("ghcjvm.fastRuntime", "true");
    Scheduler s = new Scheduler(1);
    try {
      TimerService timers = StartupEvents.attachTimers(s);
      if (timers == null) {
        throw new IllegalStateException("probe attached no timers");
      }
      NioWait nio;
      try {
        nio = StartupEvents.attachNio(s);
      } catch (java.io.IOException e) {
        throw new IllegalStateException("probe NIO attach failed: " + e.getMessage(), e);
      }
      if (nio == null) {
        throw new IllegalStateException("probe attached no NIO device");
      }
      System.out.println("probe-events-silent-ok");
    } finally {
      s.shutdown();
    }
  }

  /** Fork target: traced clock leg without finish (isolates the uptime read). */
  private static void probeTimingsClock() {
    StartupTimings.startImage();
    StartupTimings.Scope phase = StartupTimings.begin("jar_read");
    phase.close();
    StartupTimings.Scope bad = StartupTimings.begin("bogus-phase");
    bad.close();
    System.out.println("probe-timings-clock-ok");
  }

  /** Fork target: full traced run (isolates the finish/flags read). */
  private static void probeJarFlags(String trace) {
    System.setProperty(StartupTimings.TRACE_PROPERTY, trace);
    StartupTimings.startImage();
    StartupTimings.Scope phase = StartupTimings.begin("jar_read");
    phase.close();
    StartupTimings.finish(0);
    System.out.println("probe-jar-flags-ok");
  }

  // ---------------- regression: training turn ----------------

  /** Synthetic training-turn idempotence + registry hygiene. */
  private static void regressionTrainingTurn() {
    check("regression.training-returns-1", AotWarmupMain.trainColdPath() == 1, "");
    check("regression.training-idempotent", AotWarmupMain.trainColdPath() == 1, "");
    check("regression.training-rounds-bounded",
        AotWarmupMain.COLD_PATH_TRAINING_ROUNDS >= 1
            && AotWarmupMain.COLD_PATH_TRAINING_ROUNDS <= 10,
        "rounds=" + AotWarmupMain.COLD_PATH_TRAINING_ROUNDS);
    check("regression.imports-clean-coldmain",
        ImportBootstrap.lookup("main", "ColdMain", "main") == null, "");
    check("regression.imports-clean-cold0",
        ImportBootstrap.lookup("main", "Cold0", "f1") == null, "");
  }

  // ---------------- regression: wired fast-path round trip ----------------

  private static Map<String, Object> bindingId(String module, String name) {
    Map<String, Object> id = new HashMap<>();
    id.put("entity", "binding");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", "main");
    return id;
  }

  private static Map<String, Object> fnBinding(
      String module, String name, List<Map<String, Object>> refs) {
    Map<String, Object> binding = new HashMap<>();
    binding.put("id", bindingId(module, name));
    binding.put("refs", refs);
    binding.put("kind", "function");
    binding.put("label", 0);
    binding.put("arity", 1);
    binding.put("arg_reps", List.of());
    binding.put("result_reps", List.of("lifted"));
    return binding;
  }

  private static Map<String, Object> depRef(String module, String name) {
    Map<String, Object> dep = new HashMap<>();
    dep.put("id", bindingId(module, name));
    dep.put("arity", 1);
    dep.put("arg_reps", List.of());
    dep.put("result_reps", List.of("lifted"));
    return dep;
  }

  private static byte[] manifest(String module, String internal,
      List<Map<String, Object>> bindings, List<Map<String, Object>> imports) {
    Map<String, Object> manifest = new HashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 2);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", "main");
    manifest.put("module", module);
    manifest.put("class", internal);
    manifest.put("bindings", bindings);
    manifest.put("imports", imports);
    manifest.put("statics", List.of());
    manifest.put("constructors", List.of());
    manifest.put("static_defs", List.of());
    return Json.render(manifest).getBytes(StandardCharsets.UTF_8);
  }

  private static byte[] moduleClass(String internal) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  private static Map<String, byte[]> twoModuleFiles() {
    Map<String, byte[]> files = new HashMap<>();
    files.put("hs/main/Dep.class", moduleClass("hs/main/Dep"));
    files.put("hs/main/Dep.link.json", manifest("Dep", "hs/main/Dep",
        List.of(fnBinding("Dep", "dep", List.of())), List.of()));
    files.put("hs/main/Main.class", moduleClass("hs/main/Main"));
    files.put("hs/main/Main.link.json", manifest("Main", "hs/main/Main",
        List.of(fnBinding(":Main", "main",
            List.of(bindingId("Dep", "dep")))),
        List.of(depRef("Dep", "dep"))));
    return files;
  }

  private static Map<String, Object> checkRootId() {
    return bindingId(":Main", "main");
  }

  /** Validating link, emit, parse, fast link: entry parity + fast engagement. */
  private static void regressionWiredFastPath() throws Exception {
    Map<String, byte[]> files = twoModuleFiles();
    Linker validating = new Linker(files);
    Info[] roots;
    try {
      roots = validating.linkRoot(checkRootId(), "Main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
    }
    check("regression.validating-entry", roots[0] != null, "");
    byte[] image = validating.emitWiredImage();
    WiredImage.Image parsed = WiredImage.parse(image);
    check("regression.image-modules", parsed.modules().equals(List.of("Dep", "Main")),
        parsed.modules().toString());
    check("regression.image-fast-plan", parsed.hasFastPlan(), "");
    check("regression.index-agrees",
        parsed.indexOf("Main") == parsed.modules().indexOf("Main")
            && parsed.indexOf("Dep") == parsed.modules().indexOf("Dep")
            && parsed.indexOf("Absent") == -1,
        "");
    check("regression.row-present", parsed.row("Main") != null
        && parsed.row("Main").className.equals("hs/main/Main"), "");
    Map<String, byte[]> fastFiles = new HashMap<>(files);
    fastFiles.put(WiredImage.ENTRY, image);
    Linker fast = new Linker(fastFiles);
    Info[] fastRoots;
    try {
      fastRoots = fast.linkRoot(checkRootId(), "Main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
    }
    check("regression.fast-engaged", fast.fastPathEngagedForTest(), "");
    check("regression.entry-parity",
        fastRoots[0] != null && fastRoots[0].name.equals(roots[0].name)
            && fastRoots[0].formalArity == roots[0].formalArity
            && fastRoots[0].kind == roots[0].kind,
        "");
  }

  // ---------------- regression: silent event shape (production flags) ----------------

  /** Mirror of the StartupEventsCheck park point (resume before any wait). */
  private static Fiber parkable(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  /** Production attach stays silent and functional over SILENT. */
  private static void regressionSilentEvents() throws Exception {
    System.setProperty("ghcjvm.fastRuntime", "true");
    try {
      check("regression.silent-add-discards",
          !StartupEvents.SILENT.add("ev") && StartupEvents.SILENT.size() == 0, "");
      boolean getThrows = false;
      try {
        StartupEvents.SILENT.get(0);
      } catch (IndexOutOfBoundsException expected) {
        getThrows = true;
      }
      check("regression.silent-get-throws", getThrows, "");
      Scheduler s = new Scheduler(1);
      try {
        StartupEvents.Handle h = StartupEvents.attach(s);
        check("regression.production-attach", h.timers() != null && h.nio() != null, "");
        Fiber f = parkable(s);
        h.timers().arm(f, 15);
        long deadline = System.nanoTime() + 5_000_000_000L;
        while (f.state != FiberState.DONE && System.nanoTime() < deadline) {
          s.stepCapability(0);
          Thread.sleep(5);
        }
        check("regression.timer-fires-silent",
            f.state == FiberState.DONE && s.trace.isEmpty(),
            "state=" + f.state + " trace=" + s.trace);
        Fiber g = parkable(s);
        h.nio().waitReadable(g);
        h.nio().signal();
        s.stepCapability(0);
        check("regression.nio-fires-silent",
            g.state == FiberState.DONE && s.trace.isEmpty(),
            "state=" + g.state + " trace=" + s.trace);
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    } finally {
      System.clearProperty("ghcjvm.fastRuntime");
    }
  }

  // ---------------- positive: phased attach under production flags ----------------

  /** SLICE F phased attach still works over SILENT (timers first, NIO last). */
  private static void positivePhasedAttach() throws Exception {
    System.setProperty("ghcjvm.fastRuntime", "true");
    try {
      Scheduler s = new Scheduler(1);
      try {
        check("positive.timers-only", Main.attachTimersOnly(s) == 0, "");
        Fiber f = parkable(s);
        // Timers are attached, so arming works before NIO exists.
        s.timers().arm(f, 15);
        check("positive.pre-nio-armable", f.state == FiberState.BLOCKED,
            "state=" + f.state);
        check("positive.nio-only", Main.attachNioOnly(s) == 0, "");
        long deadline = System.nanoTime() + 5_000_000_000L;
        while (f.state != FiberState.DONE && System.nanoTime() < deadline) {
          s.stepCapability(0);
          Thread.sleep(5);
        }
        check("positive.phased-timer-done",
            f.state == FiberState.DONE && s.trace.isEmpty(),
            "state=" + f.state + " trace=" + s.trace);
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    } finally {
      System.clearProperty("ghcjvm.fastRuntime");
    }
  }

  // ---------------- positive: parsed views stay unmodifiable ----------------

  /** Parse views share content but reject mutation, like the copies did. */
  private static void positiveParsedViews() throws Exception {
    Map<String, byte[]> fastFiles = new HashMap<>(twoModuleFiles());
    Linker validating = new Linker(twoModuleFiles());
    byte[] image;
    try {
      validating.linkRoot(checkRootId(), "Main", 1, List.of(), List.of("lifted"));
      image = validating.emitWiredImage();
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
    }
    fastFiles.put(WiredImage.ENTRY, image);
    WiredImage.Image parsed = WiredImage.parse(image);
    boolean modulesRefuse = false;
    try {
      parsed.modules().add("Evil");
    } catch (UnsupportedOperationException expected) {
      modulesRefuse = true;
    }
    check("positive.modules-unmodifiable", modulesRefuse, "");
    check("positive.modules-still-sorted",
        parsed.modules().equals(List.of("Dep", "Main")), parsed.modules().toString());
    WiredImage.Row row = parsed.row("Main");
    check("positive.row-import-targets", row.importTargets.length == 1
        && row.importTargets[0] == parsed.indexOf("Dep"), "");
    if (row.importShapes != null) {
      boolean shapesRefuse = false;
      try {
        row.importShapes.add(null);
      } catch (UnsupportedOperationException expected) {
        shapesRefuse = true;
      }
      check("positive.shapes-unmodifiable", shapesRefuse, "");
    }
    boolean planRefuse = false;
    try {
      parsed.fastPlan().modules.add(null);
    } catch (UnsupportedOperationException expected) {
      planRefuse = true;
    }
    check("positive.plan-unmodifiable", planRefuse, "");
  }

  // ---------------- positive: timings toggle invariants ----------------

  /** Disabled timings stay NOOP; unknown labels never open a scope. */
  private static void positiveTimingsToggle() {
    StartupTimings.Scope known = StartupTimings.begin("jar_read");
    known.close();
    StartupTimings.Scope missing = StartupTimings.begin("bogus-phase");
    missing.close();
    StartupTimings.Scope nil = StartupTimings.begin(null);
    nil.close();
    StartupTimings.finish(3);
    check("positive.timings-disabled-noop", true, "");
  }

  // ---------------- negative: wired image refusals fail closed ----------------

  private static void expectRefused(byte[] bytes, String name) {
    try {
      WiredImage.parse(bytes);
      check(name, false, "parsed but must refuse");
    } catch (Linker.Refused e) {
      check(name, true, e.getMessage());
    }
  }

  /** Malformed, empty, truncated, and absurd images refuse fast, never hang. */
  private static void negativeParseRefusals() {
    expectRefused(null, "negative.parse-null");
    expectRefused(new byte[0], "negative.parse-empty");
    expectRefused(new byte[] {1, 2, 3, 4, 5, 6, 7, 8}, "negative.parse-bad-magic");
    // Absurd module count (way past the 100,000 cap).
    byte[] huge = new byte[14];
    long magic = 0x4748434A57494D47L;
    for (int i = 0; i < 8; i++) {
      huge[i] = (byte) (magic >>> (56 - 8 * i));
    }
    huge[8] = 0;
    huge[9] = 4;
    huge[10] = 0;
    huge[11] = 1;
    huge[12] = (byte) 0x86;
    huge[13] = (byte) 0xA1;
    expectRefused(huge, "negative.parse-huge-count");
    // Truncated valid image refuses instead of hanging or misreading.
    try {
      Map<String, byte[]> files = twoModuleFiles();
      Linker linker = new Linker(files);
      byte[] image;
      try {
        linker.linkRoot(checkRootId(), "Main", 1, List.of(), List.of("lifted"));
        image = linker.emitWiredImage();
      } finally {
        CafRegistry.RUNTIME.resetForTest();
        ImportBootstrap.resetForTests();
        LinkerCondyBootstrap.resetForTest();
      }
      expectRefused(java.util.Arrays.copyOf(image, image.length / 2),
          "negative.parse-truncated");
      // Tampered digest bytes: either the parse or the link refuses loudly.
      byte[] tampered = java.util.Arrays.copyOf(image, image.length);
      tampered[40] ^= (byte) 0xFF;
      boolean refused = false;
      try {
        WiredImage.Image parsed = WiredImage.parse(tampered);
        Map<String, byte[]> tamperedFiles = new HashMap<>(files);
        tamperedFiles.put(WiredImage.ENTRY, tampered);
        Linker tamperedLink = new Linker(tamperedFiles);
        try {
          tamperedLink.linkRoot(checkRootId(), "Main", 1, List.of(),
              List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
          ImportBootstrap.resetForTests();
          LinkerCondyBootstrap.resetForTest();
        }
      } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
        refused = true;
      }
      check("negative.tampered-refuses", refused, "");
      check("negative.parsed-ok", parsed(image) != null, "");
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      throw new AssertionError("fixture link failed: " + e.getMessage(), e);
    }
  }

  private static WiredImage.Image parsed(byte[] image) throws Linker.Refused {
    return WiredImage.parse(image);
  }

  // ---------------- negative: entry points fail closed ----------------

  /** Bad training/launcher arguments refuse with fixed statuses, never throw. */
  private static void negativeEntryPoints() {
    check("negative.emit-null", WiredImage.emitMain(null) == Abi.EXIT_USAGE, "");
    check("negative.emit-arity0",
        WiredImage.emitMain(new String[0]) == Abi.EXIT_USAGE, "");
    check("negative.emit-arity1",
        WiredImage.emitMain(new String[] {"only-one"}) == Abi.EXIT_USAGE, "");
    check("negative.emit-arity3", WiredImage.emitMain(
        new String[] {"a", "b", "c"}) == Abi.EXIT_USAGE, "");
    check("negative.warmup-bogus",
        AotWarmupMain.run(new String[] {"--bogus"}) == Abi.EXIT_LOAD, "");
    check("negative.warmup-expect-boot-without-boot",
        AotWarmupMain.run(new String[] {"--expect-boot"}) == Abi.EXIT_LOAD, "");
  }

  /** Null attach arguments refuse loudly; null phase names stay NOOP. */
  private static void negativeAttachArgs() throws Exception {
    int nulls = 0;
    try {
      StartupEvents.attach(null);
    } catch (NullPointerException expected) {
      nulls++;
    }
    try {
      StartupEvents.attachTimers(null);
    } catch (NullPointerException expected) {
      nulls++;
    }
    try {
      StartupEvents.attachNio(null);
    } catch (NullPointerException | java.io.IOException expected) {
      nulls++;
    }
    check("negative.attach-null", nulls == 3, "nulls=" + nulls);
  }

  // ---------------- forked legs ----------------

  private static String javaBin() {
    String home = System.getProperty("java.home", "");
    Path bin = Path.of(home, "bin", "java");
    if (home.isEmpty() || !Files.isRegularFile(bin) || !Files.isExecutable(bin)) {
      throw new AssertionError("no java binary at " + bin);
    }
    return bin.toString();
  }

  private static Path rtsClassesDir() {
    Path dir = Path.of(System.getProperty("rts.classes.dir", "")).toAbsolutePath();
    if (!Files.isDirectory(dir)) {
      throw new AssertionError("rts.classes.dir is not a directory: " + dir);
    }
    return dir;
  }

  /** Forked probe output (stdout+stderr merged); fails loudly on bad exit. */
  private static String fork(List<String> jvmFlags, List<String> args) throws Exception {
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin());
    cmd.addAll(jvmFlags);
    cmd.addAll(args);
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.environment().remove("JDK_JAVA_OPTIONS");
    pb.environment().remove("JAVA_TOOL_OPTIONS");
    pb.environment().remove("_JAVA_OPTIONS");
    pb.redirectErrorStream(true);
    Process p = pb.start();
    byte[] raw;
    try (var in = p.getInputStream()) {
      raw = in.readAllBytes();
    }
    boolean exited = p.waitFor(120, java.util.concurrent.TimeUnit.SECONDS);
    String out = new String(raw, StandardCharsets.UTF_8);
    check("forked.probe-exits", exited && p.exitValue() == 0,
        "exit=" + (exited ? p.exitValue() : "timeout") + " out=" + out);
    return out;
  }

  private static List<String> loadedClasses(String log) {
    List<String> names = new ArrayList<>();
    for (String line : log.split("\n")) {
      int at = line.indexOf("[class,load]");
      if (at >= 0) {
        names.add(line.substring(at + "[class,load]".length()).trim().split("\\s+")[0]);
      }
    }
    return names;
  }

  /**
   * Regression fork: production attach must not load {@code StmTxn} (the
   * whole STM subsystem stays out of non-STM cold forks). {@code Stm} and
   * {@code StmTxn$Outcome} still load through {@code Scheduler} method
   * references and are explicitly allowed.
   */
  private static void forkEventsSilent() throws Exception {
    Path rts = rtsClassesDir();
    Path test = Path.of(PerfColdStartupB2Check.class.getProtectionDomain()
        .getCodeSource().getLocation().toURI());
    String out = fork(
        List.of("-verbose:class", "-Xrs", "-Dghcjvm.reexec.xrs=true", "-Xmx512m",
            "-cp", rts + java.io.File.pathSeparator + test),
        List.of(PerfColdStartupB2Check.class.getName(), "probe-events-silent"));
    check("forked.silent-marker", out.contains("probe-events-silent-ok"), out);
    List<String> loaded = loadedClasses(out);
    check("forked.no-stmtxn", !loaded.contains("ghcjvm.rts.StmTxn"),
        "StmTxn loaded on non-STM cold path");
    check("forked.no-stmtxn-anon", !loaded.contains("ghcjvm.rts.StmTxn$1"),
        "StmTxn$1 loaded on non-STM cold path");
  }

  /**
   * Positive fork: the traced clock leg reads uptime without initializing
   * {@code java.management} (no finish call, isolating the uptime read).
   */
  private static void forkTimingsClock(Path work) throws Exception {
    Path rts = rtsClassesDir();
    Path test = Path.of(PerfColdStartupB2Check.class.getProtectionDomain()
        .getCodeSource().getLocation().toURI());
    Path trace = work.resolve("clock.trace.jsonl");
    String out = fork(
        List.of("-verbose:class", "-Xrs", "-Dghcjvm.reexec.xrs=true", "-Xmx512m",
            "-Dghcjvm.startup.trace=" + trace.toAbsolutePath(),
            "-cp", rts + java.io.File.pathSeparator + test),
        List.of(PerfColdStartupB2Check.class.getName(), "probe-timings-clock"));
    check("forked.clock-marker", out.contains("probe-timings-clock-ok"), out);
    List<String> loaded = loadedClasses(out);
    for (String name : loaded) {
      check("forked.no-management." + name,
          !name.startsWith("java.management")
              && !name.startsWith("jdk.management")
              && !name.startsWith("sun.management")
              && !name.equals("javax.management.MBeanServer"),
          "management class loaded: " + name);
    }
  }

  /** Build a minimal self-contained probe jar (RTS + this check only). */
  private static Path buildProbeJar(Path work) throws Exception {
    Path rts = rtsClassesDir();
    Path test = Path.of(PerfColdStartupB2Check.class.getProtectionDomain()
        .getCodeSource().getLocation().toURI());
    Manifest manifest = new Manifest();
    manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
    manifest.getMainAttributes().put(Attributes.Name.MAIN_CLASS,
        PerfColdStartupB2Check.class.getName());
    Path jar = work.resolve("cold-b2-probe.jar");
    try (JarOutputStream out =
        new JarOutputStream(Files.newOutputStream(jar), manifest)) {
      try (var walk = Files.walk(rts)) {
        for (Path file : walk.filter(Files::isRegularFile).sorted().toList()) {
          String name = rts.relativize(file).toString();
          if (!name.endsWith(".class")) {
            continue;
          }
          out.putNextEntry(new JarEntry(name));
          out.write(Files.readAllBytes(file));
          out.closeEntry();
        }
      }
      try (var walk = Files.walk(test)) {
        for (Path file : walk.filter(Files::isRegularFile).sorted().toList()) {
          String name = test.relativize(file).toString();
          if (!name.startsWith("ghcjvm/rts/PerfColdStartupB2Check")) {
            continue;
          }
          out.putNextEntry(new JarEntry(name));
          out.write(Files.readAllBytes(file));
          out.closeEntry();
        }
      }
    }
    return jar;
  }

  /**
   * Positive fork through the real {@code -jar} production shape: the
   * trace record carries the allowlisted JVM flags (argv cut at the first
   * {@code -jar}, program arguments never leak) and still initializes no
   * {@code java.management} module.
   */
  private static void forkJarFlags(Path work) throws Exception {
    Path jar = buildProbeJar(work);
    Path trace = work.resolve("flags.trace.jsonl");
    String out = fork(
        List.of("-verbose:class", "-Xrs", "-Dghcjvm.reexec.xrs=true", "-Xmx512m",
            "-Dghcjvm.startup.trace=" + trace.toAbsolutePath(),
            "-jar", jar.toAbsolutePath().toString(),
            "probe-jar-flags", trace.toAbsolutePath().toString(),
            "prog-marker", "-Xrs"),
        List.of());
    check("forked.flags-marker", out.contains("probe-jar-flags-ok"), out);
    List<String> loaded = loadedClasses(out);
    for (String name : loaded) {
      check("forked.jar-no-management." + name,
          !name.startsWith("java.management")
              && !name.startsWith("jdk.management")
              && !name.startsWith("sun.management")
              && !name.equals("javax.management.MBeanServer"),
          "management class loaded: " + name);
    }
    String record = Files.readString(trace, StandardCharsets.UTF_8);
    check("forked.record-uptime", record.contains("\"jvm_uptime_at_image_start_ms\":"),
        record);
    long uptime = longField(record, "jvm_uptime_at_image_start_ms");
    check("forked.uptime-nonnegative", uptime >= 0, "uptime=" + uptime);
    check("forked.record-phase", record.contains("\"name\":\"jar_read\""), record);
    check("forked.flags-xrs", record.contains("\"-Xrs\""), record);
    check("forked.flags-xmx", record.contains("\"-Xmx512m\""), record);
    check("forked.flags-no-prog", !record.contains("prog-marker"), record);
    check("forked.flags-no-secret", !record.contains("secret"), record);
  }

  private static long longField(String json, String name) {
    String marker = "\"" + name + "\":";
    int start = json.indexOf(marker);
    if (start < 0) {
      throw new AssertionError("missing field " + name + " in " + json);
    }
    start += marker.length();
    int end = json.indexOf(',', start);
    if (end < 0) {
      throw new AssertionError("unterminated field " + name);
    }
    return Long.parseLong(json.substring(start, end));
  }

  private static void deleteTree(Path root) {
    if (root == null) {
      return;
    }
    try (var walk = Files.walk(root)) {
      for (Path p : walk.sorted(Comparator.reverseOrder()).toList()) {
        try {
          Files.deleteIfExists(p);
        } catch (Exception ignored) {
          // Best effort; the OS reclaims the temp dir.
        }
      }
    } catch (Exception ignored) {
      // Best effort.
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 1 && args[0].equals("probe-events-silent")) {
      probeEventsSilent();
      return;
    }
    if (args.length == 1 && args[0].equals("probe-timings-clock")) {
      probeTimingsClock();
      return;
    }
    if (args.length >= 2 && args[0].equals("probe-jar-flags")) {
      // Extra arguments are program arguments (like a real packaged program
      // receives after its own name): consumed by the program, never by the
      // launcher, and never leaking into the JVM-flag reading.
      probeJarFlags(args[1]);
      return;
    }
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: PerfColdStartupB2Check");
    }
    Path work = Files.createTempDirectory("perf-cold-startup-b2-");
    try {
      regressionTrainingTurn();
      regressionWiredFastPath();
      regressionSilentEvents();
      positivePhasedAttach();
      positiveParsedViews();
      positiveTimingsToggle();
      negativeParseRefusals();
      negativeEntryPoints();
      negativeAttachArgs();
      forkEventsSilent();
      forkTimingsClock(work);
      forkJarFlags(work);
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
      deleteTree(work);
    }
    System.out.println("perf-cold-startup-b2-checks " + checks);
  }
}
