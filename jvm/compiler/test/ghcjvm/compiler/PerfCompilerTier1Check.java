// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.net.URL;
import java.net.URLClassLoader;
import javax.tools.JavaCompiler;
import javax.tools.StandardJavaFileManager;
import javax.tools.ToolProvider;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * Tier-1 compiler/perf regression gate (OPT-01 sharding, OPT-02-revert
 * single-dispatch guard, D-073, D-078, D-116, sharded dispatch, validator
 * D-115/D-118 inlined via reflective access to validator classes).
 */
public final class PerfCompilerTier1Check {
  private PerfCompilerTier1Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    shardConstants();
    familyPruning();
    importOrdinal();
    manifestIndex();
    dispatchLoop();
    shardedDispatch();
    validatorTier1();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void shardConstants() {
    check("tier1: RUN_SHARD_BLOCKS == 24", ClassLimits.RUN_SHARD_BLOCKS == 24,
        String.valueOf(ClassLimits.RUN_SHARD_BLOCKS));
    check("tier1: SHARD_BLOCKS == 1818 preserved", ClassLimits.SHARD_BLOCKS == 1818,
        String.valueOf(ClassLimits.SHARD_BLOCKS));
    // OPT-02 reverted: the per-block run sequence is back to tableswitch
    // slot (4) + aload_0/aload_2/invokevirtual/ireturn (6), so the bound is
    // exact again, not merely under the envelope.
    check("tier1: RUN_BYTES_PER_BLOCK_MAX == 10", ClassLimits.RUN_BYTES_PER_BLOCK_MAX == 10,
        String.valueOf(ClassLimits.RUN_BYTES_PER_BLOCK_MAX));
    check("tier1: run shard ~304B under FreqInlineSize and HugeMethodLimit",
        (long) ClassLimits.RUN_SHARD_BLOCKS * ClassLimits.RUN_BYTES_PER_BLOCK_MAX + 64
            <= HotMethodOutliner.FREQ_INLINE_SIZE
            && (long) ClassLimits.RUN_SHARD_BLOCKS * ClassLimits.RUN_BYTES_PER_BLOCK_MAX + 64 < 8000,
        "bytes=" + ((long) ClassLimits.RUN_SHARD_BLOCKS * ClassLimits.RUN_BYTES_PER_BLOCK_MAX + 64));
    int[][] counts = {{0, 1}, {1, 1}, {23, 1}, {24, 1}, {25, 2}, {48, 2}, {49, 3}};
    for (int[] c : counts) {
      check("tier1: run count n=" + c[0],
          ClassLimits.shardCount(c[0], ClassLimits.RUN_SHARD_BLOCKS) == c[1],
          "got " + ClassLimits.shardCount(c[0], ClassLimits.RUN_SHARD_BLOCKS));
    }
  }

  private static void familyPruning() {
    check("tier1: isArrayFamily newArray#", Primops.isArrayFamily("newArray#"), "flag");
    boolean noException = false;
    boolean noMutVar = false;
    boolean noMVar = false;
    boolean noStm = false;
    boolean noByteArray = false;
    try {
      Primops.class.getDeclaredMethod("isExceptionFamily", String.class);
    } catch (NoSuchMethodException e) {
      noException = true;
    }
    try {
      Primops.class.getDeclaredMethod("isMutVarFamily", String.class);
    } catch (NoSuchMethodException e) {
      noMutVar = true;
    }
    try {
      Primops.class.getDeclaredMethod("isMVarFamily", String.class);
    } catch (NoSuchMethodException e) {
      noMVar = true;
    }
    try {
      Primops.class.getDeclaredMethod("isStmFamily", String.class);
    } catch (NoSuchMethodException e) {
      noStm = true;
    }
    try {
      Primops.class.getDeclaredMethod("isByteArrayFamily", String.class);
    } catch (NoSuchMethodException e) {
      noByteArray = true;
    }
    check("tier1: D-116 isExceptionFamily removed", noException, "still present");
    check("tier1: D-116 isMutVarFamily removed", noMutVar, "still present");
    check("tier1: D-116 isMVarFamily removed", noMVar, "still present");
    check("tier1: D-116 isStmFamily removed", noStm, "still present");
    check("tier1: D-116 isByteArrayFamily removed", noByteArray, "still present");
  }

  private static void importOrdinal() {
    boolean hasIndex = false;
    try {
      for (var c : Codegen.Import.class.getRecordComponents()) {
        if (c.getName().equals("index")) {
          hasIndex = true;
        }
      }
    } catch (Exception e) {
      check("tier1: D-073 Import.index present", false, e.toString());
      return;
    }
    check("tier1: D-073 Import.index present", hasIndex, "no index component");
  }

  private static Ident top(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident local(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, -1);
  }

  private static Jstg.Lit numberLit(String type, String value) {
    return new Jstg.Lit("number", type, value, null, null, null, null, null);
  }

  private static Doc shardDoc(int n) {
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident f = top("f" + i);
      Binder dummy = new Binder(local("x" + i), List.of(Jstg.Rep.INT), false);
      binds.add(new Bind(new Binder(f, List.of(Jstg.Rep.INT), true),
          new Closure("reentrant", "none", List.of(), List.of(dummy),
              new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                  List.of(new Jstg.LitArg(numberLit("int", Integer.toString(i))),
                      new Jstg.LitArg(numberLit("int", "0"))),
                  List.of(Jstg.Rep.INT), null),
              List.of(Jstg.Rep.INT), false)));
    }
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static byte[] shardCompile(String tag, Doc doc, List<Verdict> orderOut, String[] manifestOut) {
    try {
      Admission admission = new Admission(Map.of("M", doc));
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      List<Verdict> order = new ArrayList<>();
      for (Item item : doc.bindings()) {
        BindGroup g = (BindGroup) item;
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
      for (Verdict v : order) {
        if (v.refusal() != null) {
          check(tag + ": admitted", false, v.id().pretty() + ": " + v.refusal());
          return null;
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] bytes = cg.compile();
      orderOut.addAll(order);
      manifestOut[0] = cg.manifest(order);
      return bytes;
    } catch (Throwable t) {
      check(tag + ": compiles", false, t.toString());
      return null;
    }
  }

  private static void manifestIndex() {
    List<Verdict> order = new ArrayList<>();
    String[] manifest = new String[1];
    byte[] bytes = shardCompile("tier1: manifest", shardDoc(10), order, manifest);
    if (bytes == null) {
      return;
    }
    check("tier1: D-078 manifest has 10 bindings", manifest[0] != null && manifest[0].contains("f9"),
        manifest[0] == null ? "null" : manifest[0].substring(0, Math.min(200, manifest[0].length())));
    try {
      Object parsed = Json.parse(manifest[0].getBytes(StandardCharsets.UTF_8));
      check("tier1: D-078 manifest parses", parsed != null, "null");
    } catch (Exception e) {
      check("tier1: D-078 manifest parses", false, e.toString());
    }
  }

  private static void dispatchLoop() {
    List<Verdict> order = new ArrayList<>();
    String[] manifest = new String[1];
    byte[] bytes = shardCompile("tier1: dispatch", shardDoc(3), order, manifest);
    if (bytes == null) {
      return;
    }
    try {
      ClassFile cf = ClassFile.of();
      cf.verify(bytes);
      check("tier1: dispatch verifies", true, "");
    } catch (Throwable t) {
      check("tier1: dispatch verifies", false, t.toString());
      return;
    }
    try {
      // OPT-02-revert guard: generated run/runRange$k dispatchers must touch
      // no Fiber state, so every block boundary returns to
      // Dispatcher.runInner, which owns the INV-RTS-002 block-boundary
      // async/delivery checks. Any re-introduced in-method loop reads
      // Fiber.next here and trips this check.
      List<String> fiberReads = new ArrayList<>();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        String name = m.methodName().stringValue();
        if (!name.equals("run") && !name.startsWith("runRange$") && !name.startsWith("runMid$")) {
          continue;
        }
        Optional<CodeModel> code = m.code();
        if (code.isEmpty()) {
          continue;
        }
        for (CodeElement el : code.get()) {
          if (el instanceof FieldInstruction fi
              && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
            fiberReads.add(name + " reads Fiber." + fi.field().name().stringValue());
          }
        }
      }
      check("tier1: run touches no Fiber state (single-dispatch, INV-RTS-002)",
          fiberReads.isEmpty(), String.join("; ", fiberReads));
    } catch (Throwable t) {
      check("tier1: dispatch structure", false, t.toString());
      return;
    }
    try {
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      jarFiles.put("hs/u/M.class", bytes);
      jarFiles.put("hs/u/M.link.json", manifest[0].getBytes(StandardCharsets.UTF_8));
      ghcjvm.rts.Linker linker = new ghcjvm.rts.Linker(jarFiles);
      for (int label : new int[] {0, 1, 2}) {
        ghcjvm.rts.Info entry = linker.link("M", "f" + label, 1, List.of("int"), List.of("int"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(0, 1)) {
          check("tier1: dispatch label " + label, false, "reserve: " + f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = 0;
        f.next = entry;
        int st = Dispatcher.run(f);
        check("tier1: dispatch label " + label + " reaches block",
            st == Abi.DONE && f.w[0] == label, "status=" + st + " w0=" + f.w[0]);
      }
    } catch (Throwable t) {
      check("tier1: dispatch loop link+run", false, t.toString());
    }
  }

  /**
   * Sharded dispatch coverage (P2: the runSharded shape above
   * RUN_SHARD_BLOCKS). A 260-block module must compile, verify, expose one
   * runRange$k helper per shard, link, and execute entries on both sides of
   * the shard boundary (shard 0 via f0, shard 1 via f259).
   */
  private static void shardedDispatch() {
    List<Verdict> order = new ArrayList<>();
    String[] manifest = new String[1];
    byte[] bytes = shardCompile("tier1: sharded", shardDoc(260), order, manifest);
    if (bytes == null) {
      return;
    }
    try {
      ClassFile.of().verify(bytes);
      check("tier1: sharded verifies", true, "");
    } catch (Throwable t) {
      check("tier1: sharded verifies", false, t.toString());
      return;
    }
    try {
      List<String> helpers = new ArrayList<>();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().startsWith("runRange$")) {
          helpers.add(m.methodName().stringValue());
        }
      }
      check("tier1: sharded exposes runRange$0 and runRange$1",
          helpers.contains("runRange$0") && helpers.contains("runRange$1"),
          String.valueOf(helpers));
    } catch (Throwable t) {
      check("tier1: sharded helpers", false, t.toString());
      return;
    }
    try {
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      jarFiles.put("hs/u/M.class", bytes);
      jarFiles.put("hs/u/M.link.json", manifest[0].getBytes(StandardCharsets.UTF_8));
      ghcjvm.rts.Linker linker = new ghcjvm.rts.Linker(jarFiles);
      for (int label : new int[] {0, 259}) {
        ghcjvm.rts.Info entry = linker.link("M", "f" + label, 1, List.of("int"), List.of("int"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(0, 1)) {
          check("tier1: sharded label " + label, false, "reserve: " + f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = 0;
        f.next = entry;
        int st = Dispatcher.run(f);
        check("tier1: sharded label " + label + " executes across shards",
            st == Abi.DONE && f.w[0] == label, "status=" + st + " w0=" + f.w[0]);
      }
    } catch (Throwable t) {
      check("tier1: sharded link+run", false, t.toString());
    }
  }

  /**
   * Validator tier-1 (D-115 pattern cache, D-118 missing field_reps)
   * inlined via reflective access to validator classes. Reflection keeps
   * this module compiling without validator on the compiler-test build
   * classpath; the gate fails closed when validator classes are absent
   * instead of silently skipping the D-115/D-118 assertions.
   *
   * <p>Resolution order: {@code PerfCompilerTier1Check.class.getClassLoader()}
   * first (validator on -cp), else a {@link URLClassLoader} over
   * {@code Path.of(System.getProperty("ghcjvm.build.root",
   * System.getenv().getOrDefault("BUILD_ROOT", ".build"))).resolve("jvm/validator")}
   * falling back to the packaged validator jar, and finally to an on-the-fly
   * {@code javax.tools} compilation of {@code jvm/validator/src} into a temp
   * dir (clean checkout where {@code validator-build-fast} has not run).
   */
  private static void validatorTier1() {
    ClassLoader loader = validatorLoader();
    if (loader == null) {
      check("tier1: validator classes on classpath", false,
          "ghcjvm.validator.Validator not found on -cp, no validator tree at "
              + "BUILD_ROOT/jvm/validator (or validator jar), and on-the-fly "
              + "fallback compilation failed, so D-115/D-118 cannot execute");
    } else {
    try {
      // Fail closed when any of the named validator contracts is absent.
      Class.forName("ghcjvm.validator.Validator", false, loader);
      Class<?> schemaClass = Class.forName("ghcjvm.validator.Schema", false, loader);
      Class<?> canonicalClass = Class.forName("ghcjvm.validator.Canonical", false, loader);
      Class<?> jstgSchemaClass = Class.forName("ghcjvm.validator.JstgSchema", false, loader);
      Class.forName("ghcjvm.validator.Structure", false, loader);
      Class<?> valueClass = Class.forName("ghcjvm.validator.Value", false, loader);
      Class<?> valueObjClass = Class.forName("ghcjvm.validator.Value$Obj", false, loader);
      Class<?> valueArrClass = Class.forName("ghcjvm.validator.Value$Arr", false, loader);
      Class<?> valueStrClass = Class.forName("ghcjvm.validator.Value$Str", false, loader);
      Class<?> valueNumClass = Class.forName("ghcjvm.validator.Value$Num", false, loader);
      Class<?> depthClass = Class.forName("ghcjvm.validator.Depth", false, loader);
      Class<?> semanticsClass = Class.forName("ghcjvm.validator.Semantics", false, loader);
      Class<?> findingClass = Class.forName("ghcjvm.validator.Finding", false, loader);
      validatorStaticReuse(jstgSchemaClass);
      validatorPatternCacheD115(schemaClass, jstgSchemaClass, valueClass, valueStrClass, depthClass);
      validatorIsValidFastPath(schemaClass, jstgSchemaClass, valueClass, valueStrClass, valueNumClass,
          depthClass);
      validatorCanonicalBuffers(canonicalClass, valueStrClass);
      validatorDuplicateConTagsAnyMatch(semanticsClass, valueObjClass, valueArrClass, valueStrClass,
          valueNumClass, depthClass, findingClass, valueClass);
      validatorTagToEnumD118(semanticsClass, valueObjClass, valueArrClass, valueStrClass,
          valueNumClass, depthClass, findingClass, valueClass);
    } catch (ClassNotFoundException e) {
      check("tier1: validator classes on classpath", false, e.toString());
    } catch (Exception e) {
      check("tier1: validator tier1", false, String.valueOf(e));
    }
    }
    validatorCleanCheckoutFallback();
  }

  private static ClassLoader validatorLoader() {
    try {
      Class.forName("ghcjvm.validator.Validator", false,
          PerfCompilerTier1Check.class.getClassLoader());
      return PerfCompilerTier1Check.class.getClassLoader();
    } catch (ClassNotFoundException expected) {
      // Fall through to the validator output tree.
    }
    try {
      String rootProp = System.getProperty("ghcjvm.build.root",
          System.getenv().getOrDefault("BUILD_ROOT", ".build"));
      Path root = Path.of(rootProp);
      Path validatorDir = root.resolve("jvm/validator");
      if (Files.isDirectory(validatorDir)) {
        return new URLClassLoader(new URL[] {validatorDir.toUri().toURL()},
            PerfCompilerTier1Check.class.getClassLoader());
      }
      Path jarFallback = root.resolve("jars/ghc-jvm-validator.jar");
      if (Files.isRegularFile(jarFallback)) {
        return new URLClassLoader(new URL[] {jarFallback.toUri().toURL()},
            PerfCompilerTier1Check.class.getClassLoader());
      }
      Path jarActual = root.resolve("jvm/ghc-jvm-validator.jar");
      if (Files.isRegularFile(jarActual)) {
        return new URLClassLoader(new URL[] {jarActual.toUri().toURL()},
            PerfCompilerTier1Check.class.getClassLoader());
      }
    } catch (Exception e) {
      return null;
    }
    // Clean checkout: no prebuilt validator tree or jar on disk
    // (validator-build-fast has not run). Compile the validator sources on
    // the fly into a temp dir and load from there.
    return compileValidatorFallback();
  }

  /**
   * Locate the validator source root (the {@code src} dir containing
   * {@code ghcjvm/validator/Validator.java}). Candidates are derived from the
   * build root (whose parent is the checkout when it is named {@code .build})
   * and from the JVM working directory. Returns {@code null} when no source
   * tree is found.
   */
  static Path locateValidatorSources() {
    List<Path> candidates = new ArrayList<>();
    try {
      String rootProp = System.getProperty("ghcjvm.build.root",
          System.getenv().getOrDefault("BUILD_ROOT", ".build"));
      Path root = Path.of(rootProp).toAbsolutePath().normalize();
      Path repo = root.getFileName() != null && root.getFileName().toString().equals(".build")
          ? root.getParent()
          : root;
      if (repo != null) {
        candidates.add(repo.resolve("jvm/validator/src"));
      }
    } catch (Exception ignored) {
      // Fall through to the working-directory candidate below.
    }
    try {
      candidates.add(Path.of(System.getProperty("user.dir", ".")).toAbsolutePath().normalize()
          .resolve("jvm/validator/src"));
    } catch (Exception ignored) {
      // No usable working directory; candidates list stands as-is.
    }
    for (Path src : candidates) {
      try {
        if (src != null && Files.isRegularFile(src.resolve("ghcjvm/validator/Validator.java"))) {
          return src;
        }
      } catch (Exception ignored) {
        // Try the next candidate.
      }
    }
    return null;
  }

  /**
   * Compile every {@code .java} file under {@code srcDir} into {@code outDir}
   * with the system Java compiler. The validator is pure JDK, so no classpath
   * is needed. Returns {@code true} only when compilation succeeds and the
   * compiled {@code Validator} class is present.
   */
  static boolean compileValidatorSources(Path srcDir, Path outDir) {
    JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
    if (compiler == null) {
      return false;
    }
    try (java.util.stream.Stream<Path> walk = Files.walk(srcDir)) {
      List<String> sources =
          walk.filter(p -> p.toString().endsWith(".java")).map(Path::toString).sorted().toList();
      if (sources.isEmpty()) {
        return false;
      }
      try (StandardJavaFileManager fm =
          compiler.getStandardFileManager(null, null, StandardCharsets.UTF_8)) {
        JavaCompiler.CompilationTask task = compiler.getTask(null, fm, null,
            List.of("-d", outDir.toString()), null, fm.getJavaFileObjectsFromStrings(sources));
        if (!Boolean.TRUE.equals(task.call())) {
          return false;
        }
      }
    } catch (Exception e) {
      return false;
    }
    return Files.isRegularFile(outDir.resolve("ghcjvm/validator/Validator.class"));
  }

  /**
   * Create a temp dir for on-the-fly validator compilation. The dir is removed
   * on JVM exit via a shutdown hook (plus best-effort {@code deleteOnExit}).
   */
  static Path newValidatorFallbackDir() throws java.io.IOException {
    Path tmp = Files.createTempDirectory("ghcjvm-validator-fallback-");
    tmp.toFile().deleteOnExit();
    Runtime.getRuntime().addShutdownHook(new Thread(() -> {
      try (java.util.stream.Stream<Path> walk = Files.walk(tmp)) {
        walk.sorted(java.util.Comparator.reverseOrder()).forEach(p -> {
          try {
            Files.deleteIfExists(p);
          } catch (Exception ignored) {
            // Best effort cleanup on exit.
          }
        });
      } catch (Exception ignored) {
        // Best effort cleanup on exit.
      }
    }));
    return tmp;
  }

  /**
   * Clean-checkout fallback for {@link #validatorLoader}: compile
   * {@code jvm/validator/src} on the fly into a temp dir (deleted on exit)
   * and return a {@link URLClassLoader} over it. Returns {@code null} when the
   * sources cannot be found, no system compiler is available, or compilation
   * fails.
   */
  static ClassLoader compileValidatorFallback() {
    try {
      Path src = locateValidatorSources();
      if (src == null) {
        return null;
      }
      Path tmp = newValidatorFallbackDir();
      if (!compileValidatorSources(src, tmp)) {
        return null;
      }
      URLClassLoader loader = new URLClassLoader(new URL[] {tmp.toUri().toURL()},
          PerfCompilerTier1Check.class.getClassLoader());
      // Fail closed unless the freshly compiled tree actually loads.
      Class.forName("ghcjvm.validator.Validator", false, loader);
      return loader;
    } catch (Exception e) {
      return null;
    }
  }

  /**
   * Unit assertion for the clean-checkout fallback path: compile the validator
   * sources into a fresh temp dir (ignoring any prebuilt tree or jar) and
   * drive one {@code Schema.isValid} probe through an isolated loader over
   * that dir. Fails closed when the sources, the system compiler, or the
   * probe result is missing.
   */
  private static void validatorCleanCheckoutFallback() {
    Path src = locateValidatorSources();
    if (src == null) {
      check("tier1: clean-checkout fallback sources present", false,
          "jvm/validator/src/ghcjvm/validator/Validator.java not found");
      return;
    }
    check("tier1: clean-checkout fallback sources present", true, "");
    if (ToolProvider.getSystemJavaCompiler() == null) {
      check("tier1: clean-checkout fallback system compiler present", false,
          "ToolProvider.getSystemJavaCompiler() returned null (JRE without javac?)");
      return;
    }
    check("tier1: clean-checkout fallback system compiler present", true, "");
    Path tmp;
    try {
      tmp = newValidatorFallbackDir();
    } catch (Exception e) {
      check("tier1: clean-checkout fallback temp dir", false, e.toString());
      return;
    }
    if (!compileValidatorSources(src, tmp)) {
      check("tier1: clean-checkout fallback compiles validator", false,
          "on-the-fly javac of jvm/validator/src failed");
      return;
    }
    check("tier1: clean-checkout fallback compiles validator", true, "");
    try {
      URL url = tmp.toUri().toURL();
      try (URLClassLoader loader = new URLClassLoader(new URL[] {url}, null)) {
        Class<?> validatorClass = Class.forName("ghcjvm.validator.Validator", false, loader);
        check("tier1: clean-checkout fallback loads Validator",
            validatorClass.getClassLoader() == loader, "wrong loader");
        Class<?> schemaClass = Class.forName("ghcjvm.validator.Schema", false, loader);
        Class<?> jstgSchemaClass = Class.forName("ghcjvm.validator.JstgSchema", false, loader);
        Class<?> valueClass = Class.forName("ghcjvm.validator.Value", false, loader);
        Class<?> valueStrClass = Class.forName("ghcjvm.validator.Value$Str", false, loader);
        Class<?> depthClass = Class.forName("ghcjvm.validator.Depth", false, loader);
        Method definitions = jstgSchemaClass.getDeclaredMethod("definitions");
        definitions.setAccessible(true);
        @SuppressWarnings("unchecked")
        Map<String, Object> defs = (Map<String, Object>) definitions.invoke(null);
        Object depth = newValidatorDepth(depthClass);
        Object str = newValidatorStr(valueStrClass, "fallback-ok");
        Method isValid = schemaClass.getDeclaredMethod("isValid", Map.class, Object.class,
            valueClass, depthClass, String.class);
        isValid.setAccessible(true);
        boolean valid = ((Boolean) isValid.invoke(null, defs,
            Map.of("type", "string", "minLength", 1L), str, depth, "#")).booleanValue();
        check("tier1: clean-checkout fallback validates", valid, "false");
      }
    } catch (Exception e) {
      check("tier1: clean-checkout fallback validates", false, e.toString());
    }
  }

  @SuppressWarnings("unchecked")
  private static void validatorStaticReuse(Class<?> jstgSchemaClass) {
    try {
      Method definitions = jstgSchemaClass.getDeclaredMethod("definitions");
      definitions.setAccessible(true);
      Object d1 = definitions.invoke(null);
      Object d2 = definitions.invoke(null);
      check("tier1: JstgSchema.definitions cached", d1 == d2, "new instance per call");
      Method root = jstgSchemaClass.getDeclaredMethod("root");
      root.setAccessible(true);
      Object r1 = root.invoke(null);
      Object r2 = root.invoke(null);
      check("tier1: JstgSchema.root cached", r1 == r2, "new instance per call");
    } catch (Exception e) {
      check("tier1: JstgSchema static reuse", false, e.toString());
    }
  }

  @SuppressWarnings("unchecked")
  private static void validatorPatternCacheD115(Class<?> schemaClass, Class<?> jstgSchemaClass,
      Class<?> valueClass, Class<?> valueStrClass, Class<?> depthClass) {
    try {
      Field cacheField = schemaClass.getDeclaredField("PATTERN_CACHE");
      cacheField.setAccessible(true);
      Object cacheObj = cacheField.get(null);
      Class<?> chm = Class.forName("java.util.concurrent.ConcurrentHashMap");
      if (!chm.isInstance(cacheObj)) {
        check("tier1: D-115 PATTERN_CACHE present", false, "missing or wrong type");
        return;
      }
      Map<Object, Object> cache = (Map<Object, Object>) cacheObj;
      int before = cache.size();
      Method definitions = jstgSchemaClass.getDeclaredMethod("definitions");
      definitions.setAccessible(true);
      Map<String, Object> defs = (Map<String, Object>) definitions.invoke(null);
      Object depth = newValidatorDepth(depthClass);
      Object instance = newValidatorStr(valueStrClass, "ab12");
      Map<String, Object> schema = Map.of("type", "string", "pattern", "^[a-z0-9]*$");
      Method isValid = schemaClass.getDeclaredMethod("isValid", Map.class, Object.class, valueClass,
          depthClass, String.class);
      isValid.setAccessible(true);
      boolean ok = ((Boolean) isValid.invoke(null, defs, schema, instance, depth, "#")).booleanValue();
      check("tier1: D-115 regex validates", ok, "false");
      check("tier1: D-115 pattern cached",
          cache.size() > before || cache.containsKey("^[a-z0-9]*$"),
          "size=" + cache.size());
    } catch (Exception e) {
      check("tier1: D-115 PATTERN_CACHE present", false, e.toString());
    }
  }

  @SuppressWarnings("unchecked")
  private static void validatorIsValidFastPath(Class<?> schemaClass, Class<?> jstgSchemaClass,
      Class<?> valueClass, Class<?> valueStrClass, Class<?> valueNumClass, Class<?> depthClass) {
    Method isValid;
    try {
      isValid = schemaClass.getDeclaredMethod("isValid", Map.class, Object.class, valueClass,
          depthClass, String.class);
      isValid.setAccessible(true);
    } catch (NoSuchMethodException e) {
      check("tier1: Schema.isValid present", false, "missing");
      return;
    }
    check("tier1: Schema.isValid present", true, "");
    try {
      Method definitions = jstgSchemaClass.getDeclaredMethod("definitions");
      definitions.setAccessible(true);
      Map<String, Object> defs = (Map<String, Object>) definitions.invoke(null);
      Object depth = newValidatorDepth(depthClass);
      Object str = newValidatorStr(valueStrClass, "hello");
      Map<String, Object> schema = Map.of("type", "string", "minLength", 1L);
      boolean valid = ((Boolean) isValid.invoke(null, defs, schema, str, depth, "#")).booleanValue();
      check("tier1: isValid agrees on valid", valid, "false");
      Object num = newValidatorNum(valueNumClass, 3);
      boolean rejects = ((Boolean) isValid.invoke(null, defs, schema, num, depth, "#")).booleanValue();
      check("tier1: isValid rejects wrong type", !rejects, "true");
      Map<String, Object> oneOf = Map.of("oneOf", List.of(Map.of("const", "a"), Map.of("const", "b"),
          Map.of("const", "c"), Map.of("const", "d"), Map.of("type", "string")));
      Object x = newValidatorStr(valueStrClass, "x");
      boolean oneOfOk =
          ((Boolean) isValid.invoke(null, defs, oneOf, x, depth, "#")).booleanValue();
      check("tier1: isValid oneOf valid Ident-like", oneOfOk, "false");
    } catch (Exception e) {
      check("tier1: Schema.isValid fast path", false, e.toString());
    }
  }

  private static void validatorCanonicalBuffers(Class<?> canonicalClass, Class<?> valueStrClass) {
    try {
      String text = "\"h\u00e9llo\"";
      byte[] data = text.getBytes(StandardCharsets.UTF_8);
      Method parse = canonicalClass.getMethod("parse", byte[].class);
      Object v = parse.invoke(null, (Object) data);
      boolean ok = false;
      String detail = String.valueOf(v);
      if (valueStrClass.isInstance(v)) {
        Method textMethod = valueStrClass.getMethod("text");
        Object t = textMethod.invoke(v);
        ok = "h\u00e9llo".equals(t);
        detail = String.valueOf(t);
      }
      check("tier1: Canonical parses UTF-8", ok, detail);
    } catch (Exception e) {
      check("tier1: Canonical parses UTF-8", false, e.toString());
    }
  }

  private static Object newValidatorDepth(Class<?> depthClass) throws Exception {
    Constructor<?> ctor = depthClass.getDeclaredConstructor();
    ctor.setAccessible(true);
    return ctor.newInstance();
  }

  private static Object newValidatorStr(Class<?> strClass, String text) throws Exception {
    Constructor<?> ctor = strClass.getDeclaredConstructor(String.class);
    ctor.setAccessible(true);
    return ctor.newInstance(text);
  }

  private static Object newValidatorNum(Class<?> numClass, int number) throws Exception {
    Constructor<?> ctor = numClass.getDeclaredConstructor(int.class);
    ctor.setAccessible(true);
    return ctor.newInstance(number);
  }

  private static Object newValidatorObj(Class<?> objClass, LinkedHashMap<String, Object> fields)
      throws Exception {
    Constructor<?> ctor = objClass.getDeclaredConstructor(LinkedHashMap.class);
    ctor.setAccessible(true);
    return ctor.newInstance(fields);
  }

  private static Object newValidatorArr(Class<?> arrClass, List<Object> items) throws Exception {
    Constructor<?> ctor = arrClass.getDeclaredConstructor(List.class);
    ctor.setAccessible(true);
    return ctor.newInstance(items);
  }

  private static LinkedHashMap<String, Object> validatorFields(Object... kv) {
    LinkedHashMap<String, Object> out = new LinkedHashMap<>();
    for (int k = 0; k < kv.length; k += 2) {
      out.put((String) kv[k], kv[k + 1]);
    }
    return out;
  }

  private static Object validatorDupTagDoc(Class<?> objClass, Class<?> strClass, Class<?> numClass,
      Class<?> arrClass, int entryTag) throws Exception {
    Object conId = newValidatorObj(objClass,
        validatorFields("entity", newValidatorStr(strClass, "constructor"), "module",
            newValidatorStr(strClass, "M"), "name", newValidatorStr(strClass, "C"), "ns",
            newValidatorStr(strClass, "d"), "unit", newValidatorStr(strClass, "u")));
    Object tyconId = newValidatorObj(objClass,
        validatorFields("entity", newValidatorStr(strClass, "tycon"), "module",
            newValidatorStr(strClass, "M"), "name", newValidatorStr(strClass, "T"), "ns",
            newValidatorStr(strClass, "t"), "unit", newValidatorStr(strClass, "u")));
    Object listed1 = newValidatorObj(objClass,
        validatorFields("id", conId, "tag", newValidatorNum(numClass, 1)));
    Object listed2 = newValidatorObj(objClass,
        validatorFields("id", conId, "tag", newValidatorNum(numClass, 2)));
    Object tyconEntry = newValidatorObj(objClass,
        validatorFields("id", tyconId, "constructors",
            newValidatorArr(arrClass, List.of(listed1, listed2))));
    Object conEntry = newValidatorObj(objClass, validatorFields("id", conId, "tycon", tyconId,
        "tag", newValidatorNum(numClass, entryTag)));
    Object module = newValidatorObj(objClass, validatorFields("unit",
        newValidatorStr(strClass, "u"), "name", newValidatorStr(strClass, "M")));
    return newValidatorObj(objClass,
        validatorFields("module", module, "bindings",
            newValidatorArr(arrClass, List.of()), "externals",
            newValidatorArr(arrClass, List.of()), "tycons",
            newValidatorArr(arrClass, List.of(tyconEntry)), "constructors",
            newValidatorArr(arrClass, List.of(conEntry)), "requires",
            newValidatorArr(arrClass, List.of())));
  }

  private static void validatorDuplicateConTagsAnyMatch(Class<?> semanticsClass, Class<?> objClass,
      Class<?> arrClass, Class<?> strClass, Class<?> numClass, Class<?> depthClass,
      Class<?> findingClass, Class<?> valueClass) {
    try {
      Method tables = semanticsClass.getDeclaredMethod("tables");
      tables.setAccessible(true);
      Constructor<?> ctor =
          semanticsClass.getDeclaredConstructor(objClass, List.class, depthClass);
      ctor.setAccessible(true);
      Method rule = findingClass.getMethod("rule");
      Method message = findingClass.getMethod("message");
      List<Object> findings = new ArrayList<>();
      Object doc2 = validatorDupTagDoc(objClass, strClass, numClass, arrClass, 2);
      Object sem2 = ctor.newInstance(doc2, findings, newValidatorDepth(depthClass));
      tables.invoke(sem2);
      boolean hasV93 = false;
      for (Object f : findings) {
        if ("V9.3".equals(rule.invoke(f))) {
          hasV93 = true;
        }
      }
      check("tier1: duplicate tycon tags any-match (entry tag 2)", !hasV93,
          "findings=" + findings);
      List<Object> findings3 = new ArrayList<>();
      Object doc3 = validatorDupTagDoc(objClass, strClass, numClass, arrClass, 3);
      Object sem3 = ctor.newInstance(doc3, findings3, newValidatorDepth(depthClass));
      tables.invoke(sem3);
      boolean fires = false;
      boolean namesFirst = false;
      for (Object f : findings3) {
        if ("V9.3".equals(rule.invoke(f))) {
          fires = true;
          Object msg = message.invoke(f);
          if (msg instanceof String s && s.contains("lists it with tag 1")) {
            namesFirst = true;
          }
        }
      }
      check("tier1: duplicate tycon tags mismatch fires V9.3", fires, "findings=" + findings3);
      check("tier1: duplicate tycon tags diagnostic names first tag", namesFirst,
          "findings=" + findings3);
    } catch (Exception e) {
      check("tier1: duplicate tycon tags any-match", false, e.toString());
    }
  }

  private static void validatorTagToEnumD118(Class<?> semanticsClass, Class<?> objClass,
      Class<?> arrClass, Class<?> strClass, Class<?> numClass, Class<?> depthClass,
      Class<?> findingClass, Class<?> valueClass) {
    try {
      Object conId = newValidatorObj(objClass,
          validatorFields("entity", newValidatorStr(strClass, "constructor"), "module",
              newValidatorStr(strClass, "M"), "name", newValidatorStr(strClass, "C"), "ns",
              newValidatorStr(strClass, "d"), "unit", newValidatorStr(strClass, "u")));
      Object tyconId = newValidatorObj(objClass,
          validatorFields("entity", newValidatorStr(strClass, "tycon"), "module",
              newValidatorStr(strClass, "M"), "name", newValidatorStr(strClass, "T"), "ns",
              newValidatorStr(strClass, "t"), "unit", newValidatorStr(strClass, "u")));
      Object conEntry = newValidatorObj(objClass,
          validatorFields("id", conId, "tycon", tyconId, "tag", newValidatorNum(numClass, 1),
              "rep_arity", newValidatorNum(numClass, 0)));
      Object listedCon = newValidatorObj(objClass,
          validatorFields("id", conId, "tag", newValidatorNum(numClass, 1)));
      Object tyconEntry = newValidatorObj(objClass, validatorFields("id", tyconId, "constructors",
          newValidatorArr(arrClass, List.of(listedCon))));
      Object module = newValidatorObj(objClass, validatorFields("unit",
          newValidatorStr(strClass, "u"), "name", newValidatorStr(strClass, "M")));
      Object doc = newValidatorObj(objClass,
          validatorFields("module", module, "bindings", newValidatorArr(arrClass, List.of()),
              "externals", newValidatorArr(arrClass, List.of()), "tycons",
              newValidatorArr(arrClass, List.of(tyconEntry)), "constructors",
              newValidatorArr(arrClass, List.of(conEntry)), "requires",
              newValidatorArr(arrClass, List.of())));
      List<Object> findings = new ArrayList<>();
      Object depth = newValidatorDepth(depthClass);
      Constructor<?> ctor =
          semanticsClass.getDeclaredConstructor(objClass, List.class, depthClass);
      ctor.setAccessible(true);
      Object sem = ctor.newInstance(doc, findings, depth);
      Object op = newValidatorObj(objClass, validatorFields("k",
          newValidatorStr(strClass, "primop"), "name", newValidatorStr(strClass, "tagToEnum#")));
      Object expr = newValidatorObj(objClass,
          validatorFields("e", newValidatorStr(strClass, "op"), "op", op, "args",
              newValidatorArr(arrClass, List.of(newValidatorNum(numClass, 0))), "result_reps",
              newValidatorArr(arrClass, List.of(newValidatorStr(strClass, "lifted"))),
              "result_tycon", tyconId));
      Method m = semanticsClass.getDeclaredMethod("opResultTycon", objClass, String.class);
      m.setAccessible(true);
      m.invoke(sem, expr, "#/rhs");
      Method rule = findingClass.getMethod("rule");
      boolean hasV66 = false;
      for (Object f : findings) {
        if ("V6.6".equals(rule.invoke(f))) {
          hasV66 = true;
        }
      }
      check("tier1: D-118 missing field_reps triggers V6.6", hasV66, "findings=" + findings);
    } catch (Exception e) {
      check("tier1: D-118 missing field_reps triggers V6.6", false, e.toString());
    }
  }
}
