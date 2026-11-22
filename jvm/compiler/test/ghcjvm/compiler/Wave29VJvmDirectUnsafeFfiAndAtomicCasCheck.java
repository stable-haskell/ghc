// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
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
 * Wave 29V: {@code $jvmDirect} unsafe-scalar FFI downcalls and atomic
 * {@code MutableByteArray#} CAS.
 *
 * <p>Covers the real {@code ffi-downcall-upcall} and
 * {@code atomic-primops-cas} tier-3 benchmarks (exported from the real
 * {@code Main.hs} sources at {@code -O2} through the pinned frontend)
 * plus a synthetic edge module exercising narrow signed/unsigned FFI
 * lanes, C side-effect non-replay across an unevaluated-thunk bounce,
 * and the pre-call async-exception gate:
 *
 * <ul>
 *   <li>Bytecode gate: every emitted class verifies under {@link Loader},
 *       and the {@code Main}/{@code W29VEdge} classes carry {@code
 *       $jvmDirect} methods ({@code fired > 0}) for the downcall loop,
 *       the CAS/fetch-add/read workers, and every narrow/tick/void edge
 *       driver except the firewall-refused replay loop.</li>
 *   <li>Differential gate: recompiling with {@code
 *       -Dghcjvm.w29v.disable=true} removes every W29V {@code $jvmDirect}
 *       method; end-to-end stdout stays byte-identical across the two
 *       pipelines with exit 0. The {@code callback} variant is the
 *       documented exception: general {@code "wrapper"} imports have no
 *       backend upcall lowering, so both pipelines refuse identically
 *       (same exit, byte-identical stderr fault) before any worker
 *       executes.</li>
 *   <li>Behavioral gates: narrow-lane boundary values agree with
 *       independent Java wrapping oracles; the C tick counter advances
 *       exactly once per iteration even across the thunk bounce; a
 *       pending {@code f.raised} yields before the C function executes
 *       (the pre-call {@code checkPostCall} precedes the first
 *       downcall in every fired worker, and a raised run commits
 *       nothing).</li>
 *   <li>Micro-benchmark: {@code unsafe-downcall} and {@code
 *       foreignptr-finalize} at {@code calls=10000} print exact
 *       {@code ms/iter} and the disabled/default speedup ratio.</li>
 * </ul>
 *
 * <p>Run: {@code java -Xmx2g -cp <classes>:<ghc-jar>
 * ghcjvm.compiler.Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck}.
 */
public final class Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck {
  private Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck() {}

  private static int passed;
  private static int total;

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok - " + name);
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (!cond) {
      throw new AssertionError("FAILED: " + name + " :: " + detail);
    }
    passed++;
    System.out.println("ok - " + name);
  }

  private static String firstExisting(String... candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p.toAbsolutePath().normalize().toString();
      }
    }
    throw new AssertionError(
        "FAILED: inputs :: missing candidate " + String.join(" / ", candidates));
  }

  private static Path workDir(String tag) throws Exception {
    Path w = Files.createTempDirectory(tag);
    w.toFile().deleteOnExit();
    return w;
  }

  private interface RunnableWithException {
    void run() throws Exception;
  }

  private static void withProperty(String key, String value, RunnableWithException body)
      throws Exception {
    String prev = System.getProperty(key);
    if (value == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, value);
    }
    try {
      body.run();
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  // ------------------------------------------------------------ toolchain
  //
  // Every lookup tries the worktree build first, then the main-checkout
  // build (the worktree lives at <root>/.worktrees/<name>, so ../.. from
  // the worktree root is the main checkout).

  private static Path frontendBin() {
    String fe = firstExisting(
        ".build/frontend/bin/ghc-jvm-frontend",
        "../../.build/frontend/bin/ghc-jvm-frontend");
    return Paths.get(fe);
  }

  private static Path toolsDir() {
    for (String c : new String[] {
        ".build/boot-archive/frontend-tools-path.txt",
        "../../.build/boot-archive/frontend-tools-path.txt"}) {
      Path p = Paths.get(c);
      if (Files.isRegularFile(p)) {
        try {
          String first = Files.readAllLines(p).get(0).trim();
          if (!first.isEmpty()) {
            return Paths.get(first).toAbsolutePath().normalize();
          }
        } catch (Exception ignored) {
        }
      }
    }
    return null;
  }

  private static String bootDocs() {
    return firstExisting(".build/boot-archive/docs", "../../.build/boot-archive/docs");
  }

  private static String closureDocs() {
    return firstExisting(".build/testsuite-closure", "../../.build/testsuite-closure");
  }

  private static String bootJar() {
    return firstExisting(
        ".build/boot-archive/boot-archive.jar", "../../.build/boot-archive/boot-archive.jar");
  }

  private static Path rtsJar() {
    return Paths.get(firstExisting(
        ".build/jvm/ghc-jvm-rts.jar", "../../.build/jvm/ghc-jvm-rts.jar"));
  }

  private static Path bcJar() {
    return Paths.get(firstExisting(
        ".build/deps/bcprov-jdk18on-1.83.jar", "../../.build/deps/bcprov-jdk18on-1.83.jar"));
  }

  private static Path posiLib() {
    return Paths.get(firstExisting(
        ".build/boot-archive/native/native/darwin64/libposixsignal.dylib",
        "../../.build/boot-archive/native/native/darwin64/libposixsignal.dylib",
        ".build/boot-archive/native/native/linux64/libposixsignal.so",
        "../../.build/boot-archive/native/native/linux64/libposixsignal.so"));
  }

  private static Path nativeJson() {
    return Paths.get(firstExisting(
        ".build/boot-archive/native/native.json",
        "../../.build/boot-archive/native/native.json"));
  }

  private static String ccCompiler() {
    String path = System.getenv("PATH");
    if (path == null) {
      return null;
    }
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      for (String dir : path.split(java.io.File.pathSeparator)) {
        Path p = Path.of(dir, cand);
        if (Files.isExecutable(p)) {
          return p.toString();
        }
      }
    }
    return null;
  }

  private static boolean isDarwin() {
    return System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
  }

  // ------------------------------------------------------- frontend + cc

  /** Export real {@code .hs} sources to JSTG at {@code -O2}. */
  private static List<Path> exportJstg(Path staging, List<Path> sources, String level)
      throws Exception {
    return exportJstg(staging, sources, level, List.of());
  }

  private static List<Path> exportJstg(
      Path staging, List<Path> sources, String level, List<String> extraFlags) throws Exception {
    Path jstgDir = staging.resolve("jstg");
    Path ghcDir = staging.resolve("ghc");
    Files.createDirectories(jstgDir);
    Files.createDirectories(ghcDir);
    List<String> argv = new ArrayList<>();
    argv.add(frontendBin().toString());
    argv.add("--jstg-out");
    argv.add(jstgDir.toString());
    argv.add("-no-link");
    argv.add("-outputdir");
    argv.add(ghcDir.toString());
    argv.add("-i" + staging.toString());
    argv.add("-" + level);
    argv.addAll(extraFlags);
    for (Path s : sources) {
      argv.add(s.toString());
    }
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.directory(staging.toFile());
    Map<String, String> env = pb.environment();
    Path tools = toolsDir();
    if (tools != null) {
      env.put("PATH", tools + java.io.File.pathSeparator + env.getOrDefault("PATH", ""));
    }
    Process p = pb.start();
    String err = new String(p.getErrorStream().readAllBytes(), StandardCharsets.UTF_8);
    boolean done = p.waitFor(4, TimeUnit.MINUTES);
    check(done, "w29v-frontend-finishes-" + staging.getFileName(), "timeout");
    int status = done ? p.exitValue() : -1;
    check(status == 0, "w29v-frontend-exit-" + staging.getFileName(),
        "status=" + status + " err=" + tail(err));
    List<Path> docs;
    try (var s = Files.list(jstgDir)) {
      docs = s.filter(q -> q.getFileName().toString().endsWith(".jstg.json")).sorted().toList();
    }
    check(!docs.isEmpty(), "w29v-frontend-emitted-" + staging.getFileName(), "no JSTG");
    return docs;
  }

  /** Compile C sources into one shared library ({@code -O2}, platform link flags). */
  private static Path compileCLib(Path dir, String name, Map<String, String> sources)
      throws Exception {
    Files.createDirectories(dir);
    String cc = ccCompiler();
    check(cc != null, "w29v-cc-found", "need cc/clang/gcc on PATH");
    List<Path> srcs = new ArrayList<>();
    for (Map.Entry<String, String> e : sources.entrySet()) {
      Path src = dir.resolve(e.getKey());
      Files.writeString(src, e.getValue());
      if (e.getKey().endsWith(".c")) {
        srcs.add(src);
      }
    }
    String libName = isDarwin() ? "lib" + name + ".dylib" : "lib" + name + ".so";
    Path lib = dir.resolve(libName);
    List<String> cmd = new ArrayList<>();
    cmd.add(cc);
    if (isDarwin()) {
      cmd.addAll(List.of("-dynamiclib", "-O2", "-o", lib.toString()));
    } else {
      cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", lib.toString()));
    }
    for (Path s : srcs) {
      cmd.add(s.toString());
    }
    Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    boolean done = p.waitFor(2, TimeUnit.MINUTES);
    check(done, "w29v-cc-finishes-" + name, "timeout");
    check(done && p.exitValue() == 0, "w29v-cc-" + name,
        "rc=" + (done ? p.exitValue() : -1) + " out=" + out);
    check(Files.isRegularFile(lib) && Files.size(lib) > 0, "w29v-cc-output-" + name,
        lib.toString());
    return lib;
  }

  private static String tail(String s) {
    return s.length() <= 2000 ? s : s.substring(s.length() - 2000);
  }

  // ------------------------------------------------- compile/link/verify

  private record BootEnv(Admission frozenAdmission, Path overlayJar) {}

  private static BootEnv cachedBootEnv;

  /**
   * Compile the native-FFI boot docs plus the closure-library modules the
   * benchmarks import ({@code GetOpt}, {@code Text.Printf}) once with
   * {@code ghcjvm.allowUserFfi=true} (mirroring
   * {@code Wave34PEvaluatedStringSinkAndReplaceCheck}), and retain the
   * frozen {@link Admission} so user-module overlays share identical
   * cross-module worker/info ordinals. The overlay carries real user-FFI
   * verdicts where {@code boot-archive.jar} records pure-profile stub
   * refusals; merges below overwrite boot with the overlay.
   */
  private static BootEnv ensureBootEnv() throws Exception {
    if (cachedBootEnv != null && Files.isRegularFile(cachedBootEnv.overlayJar())) {
      return cachedBootEnv;
    }
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Map<String, Doc> frozen = new LinkedHashMap<>();
    Map<String, Path> pathByMod = new LinkedHashMap<>();
    Map<String, byte[]> bytesByMod = new LinkedHashMap<>();
    try (var s = Files.list(Paths.get(bootDocs()))) {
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
      Path p = Paths.get(closureDocs()).resolve(clNm);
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
    Path out = workDir("w29v-boot-overlay-").resolve("overlay.jar");
    try (var outStream = new java.util.jar.JarOutputStream(Files.newOutputStream(out))) {
      for (Map.Entry<String, byte[]> e : overlayEntries.entrySet()) {
        outStream.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        outStream.write(e.getValue());
        outStream.closeEntry();
      }
    }
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w29v-boot-overlay-compile",
        out.toString());
    cachedBootEnv = new BootEnv(frozenAdmission, out);
    return cachedBootEnv;
  }

  /** Compile exported JSTG docs to a raw app jar (product path, in-process). */
  private static Path compileApp(List<Path> docs, String opt, Path outJar) throws Exception {
    return compileAppWithBootDocs(docs, opt, outJar, List.of(bootDocs(), closureDocs()));
  }

  private static Path compileAppWithBootDocs(
      List<Path> docs, String opt, Path outJar, List<String> bootDirs) throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    BootEnv env = ensureBootEnv();
    Map<String, Doc> appDocs = new LinkedHashMap<>();
    Map<String, Path> appPaths = new LinkedHashMap<>();
    Map<String, byte[]> appBytes = new LinkedHashMap<>();
    for (Path d : docs) {
      byte[] raw = Files.readAllBytes(d);
      Doc doc = JstgOpt.run(Reader.read(raw), opt, new OptCtx(false, 4));
      appDocs.put(doc.module(), doc);
      appPaths.put(doc.module(), d);
      appBytes.put(doc.module(), raw);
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
        "w29v-compile-" + outJar.getFileName(), outJar.toString());
    return outJar;
  }

  private static Map<String, byte[]> jarEntries(Path jar) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (!e.isDirectory()
            && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
          try (var in = jf.getInputStream(e)) {
            entries.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return entries;
  }

  /**
   * Link map for in-process runs. Merge order is boot, allowUserFfi
   * overlay, app raw, with {@code entries.put} (never {@code putIfAbsent})
   * so the overlay overwrites {@code boot-archive.jar}'s pure-profile stub
   * refusals (e.g. {@code Posix.Internals.$wsetNonBlockingFD}) and missing
   * closure identities (e.g. {@code Text.Printf}) with real verdicts.
   */
  private static Map<String, byte[]> linkEntries(Path rawJar) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(Paths.get(bootJar()), ensureBootEnv().overlayJar(), rawJar)) {
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (!e.isDirectory()
              && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
            try (var in = jf.getInputStream(e)) {
              entries.put(e.getName(), in.readAllBytes());
            }
          }
        }
      }
    }
    return entries;
  }

  private static void loaderCheckAll(Map<String, byte[]> entries, String skipPrefix) {
    List<String> failures = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (!e.getKey().endsWith(".class") || e.getKey().startsWith(skipPrefix)) {
        continue;
      }
      String internal = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        Loader.check(internal, internal, e.getValue());
        ClassFile.of().parse(e.getValue());
      } catch (Loader.Rejected rej) {
        failures.add(e.getKey() + ": " + rej);
      } catch (Exception ex) {
        failures.add(e.getKey() + ": classfile: " + ex);
      }
    }
    check(failures.isEmpty(), "w29v-loader-check",
        String.join(" || ", failures.subList(0, Math.min(5, failures.size()))));
    ok("w29v-loader-check-clean");
  }

  /** Every {@code $jvmDirect} method name in one class file. */
  private static List<String> directMethods(byte[] classBytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (var m : ClassFile.of().parse(classBytes).methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$jvmDirect")) {
        out.add(name);
      }
    }
    return out;
  }

  /** Disassemble one class to text (javap-equivalent structural scans). */
  private static String disassemble(byte[] classBytes, String internalName) throws Exception {
    Path tmp = Files.createTempDirectory("w29v-dis-");
    Path pkg = tmp;
    for (String part : internalName.split("/")) {
      pkg = pkg.resolve(part);
    }
    Files.createDirectories(pkg.getParent());
    Files.write(pkg.getFileName().toString().endsWith(".class") ? pkg : Path.of(pkg + ".class"),
        classBytes);
    String javaBin = System.getProperty("java.home") + "/bin/javap";
    Process p = new ProcessBuilder(javaBin, "-p", "-c",
        "-cp", tmp.toString(), internalName.replace('/', '.'))
        .redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    p.waitFor(2, TimeUnit.MINUTES);
    return out;
  }

  // ------------------------------------------------------- edge sources
  //
  // Synthetic edge module: narrow signed/unsigned downcall lanes, a tick
  // counter for non-replay, a pending-raise probe, and a void downcall.
  // Embedded so the check stays self-contained (no new tracked files).

  private static final String EDGE_HS = """
      {-# LANGUAGE MagicHash #-}
      {-# LANGUAGE UnboxedTuples #-}
      {-# LANGUAGE UnliftedFFITypes #-}
      module W29VEdge where

      import GHC.Prim
      import GHC.Exts (runRW#)
      import GHC.Types (Int (..), Word (..), IO (..))
      import GHC.Maybe (Maybe (..))
      import GHC.Int (Int8 (..), Int16 (..), Int32 (..))
      import GHC.Word (Word8 (..), Word16 (..), Word32 (..))

      foreign import ccall unsafe "w29v_narrow8" c_narrow8 :: Int8# -> Int8# -> IO Int8
      foreign import ccall unsafe "w29v_unarrow8" c_unarrow8 :: Word8# -> Word8# -> IO Word8
      foreign import ccall unsafe "w29v_narrow16" c_narrow16 :: Int16# -> Int16# -> IO Int16
      foreign import ccall unsafe "w29v_unarrow16" c_unarrow16 :: Word16# -> Word16# -> IO Word16
      foreign import ccall unsafe "w29v_narrow32" c_narrow32 :: Int32# -> Int32# -> IO Int32
      foreign import ccall unsafe "w29v_unarrow32" c_unarrow32 :: Word32# -> Word32# -> IO Word32
      foreign import ccall unsafe "w29v_tick" c_tick :: Word# -> IO Word
      foreign import ccall unsafe "w29v_void_nop" c_void :: Word# -> IO ()

      {-# NOINLINE narrowDrv8 #-}
      {-# NOINLINE narrowDrvU8 #-}
      {-# NOINLINE narrowDrv16 #-}
      {-# NOINLINE narrowDrvU16 #-}
      {-# NOINLINE narrowDrv32 #-}
      {-# NOINLINE narrowDrvU32 #-}
      {-# NOINLINE tickDrv #-}
      {-# NOINLINE mkLazy #-}
      {-# NOINLINE replayDrv #-}
      {-# NOINLINE asyncDrv #-}
      {-# NOINLINE voidDrv #-}
      narrowDrv8 :: Int8# -> Int8# -> Int# -> Int#
      narrowDrv8 a b n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_narrow8 a b of
              IO io -> case io s of
                (# s1, I8# r #) -> go s1 (acc +# int8ToInt# r) (i +# 1#)

      narrowDrvU8 :: Word8# -> Word8# -> Int# -> Int#
      narrowDrvU8 a b n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_unarrow8 a b of
              IO io -> case io s of
                (# s1, W8# r #) -> go s1 (acc +# word2Int# (word8ToWord# r)) (i +# 1#)

      narrowDrv16 :: Int16# -> Int16# -> Int# -> Int#
      narrowDrv16 a b n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_narrow16 a b of
              IO io -> case io s of
                (# s1, I16# r #) -> go s1 (acc +# int16ToInt# r) (i +# 1#)

      narrowDrvU16 :: Word16# -> Word16# -> Int# -> Int#
      narrowDrvU16 a b n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_unarrow16 a b of
              IO io -> case io s of
                (# s1, W16# r #) -> go s1 (acc +# word2Int# (word16ToWord# r)) (i +# 1#)

      narrowDrv32 :: Int32# -> Int32# -> Int# -> Int#
      narrowDrv32 a b n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_narrow32 a b of
              IO io -> case io s of
                (# s1, I32# r #) -> go s1 (acc +# int32ToInt# r) (i +# 1#)

      narrowDrvU32 :: Word32# -> Word32# -> Int# -> Int#
      narrowDrvU32 a b n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_unarrow32 a b of
              IO io -> case io s of
                (# s1, W32# r #) -> go s1 (acc +# word2Int# (word32ToWord# r)) (i +# 1#)

      tickDrv :: Word# -> Int# -> Int#
      tickDrv w n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_tick w of
              IO io -> case io s of
                (# s1, W# r #) -> go s1 (acc +# word2Int# r) (i +# 1#)

      mkLazy :: Word# -> Maybe Int
      mkLazy 0## = Nothing
      mkLazy x   = Just (I# (word2Int# x))

      replayDrv :: Word# -> Int# -> Int#
      replayDrv w n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_tick w of
              IO io -> case io s of
                (# s1, W# r #) -> case mkLazy r of
                  Nothing -> go s1 acc (i +# 1#)
                  Just (I# v) -> go s1 (acc +# v) (i +# 1#)

      asyncDrv :: Word# -> Int# -> Int# -> Int#
      asyncDrv w n k = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_tick w of
              IO io -> case io s of
                (# s1, W# r #) -> go s1 (acc +# word2Int# r +# k) (i +# 1#)

      voidDrv :: Word# -> Int# -> Int#
      voidDrv w n = runRW# (\\s0 -> go s0 0# 0#)
        where
          go s acc i = case i ==# n of
            1# -> acc
            _ -> case c_void w of
              IO io -> case io s of
                (# s1, _ #) -> go s1 (acc +# 1#) (i +# 1#)

      runVoid :: Word# -> IO Int
      runVoid w = IO $ \\s -> case c_void w of IO io -> case io s of (# s1, _ #) -> (# s1, I# 1# #)

      main :: IO ()
      main = do
        v <- runVoid 5##
        let r8 = narrowDrv8 (intToInt8# 1#) (intToInt8# 2#) 3#
            u8 = narrowDrvU8 (int8ToWord8# (intToInt8# 3#)) (int8ToWord8# (intToInt8# 4#)) 3#
            r16 = narrowDrv16 (intToInt16# 5#) (intToInt16# 6#) 3#
            u16 = narrowDrvU16 (int16ToWord16# (intToInt16# 7#)) (int16ToWord16# (intToInt16# 8#)) 3#
            r32 = narrowDrv32 (intToInt32# 9#) (intToInt32# 10#) 3#
            u32 = narrowDrvU32 (int32ToWord32# (intToInt32# 11#)) (int32ToWord32# (intToInt32# 12#)) 3#
            t1 = tickDrv 100## 2#
            t2 = replayDrv 200## 2#
            t3 = asyncDrv 300## 2# 10#
            v2 = voidDrv 7## 2#
        print (v, I# r8, I# u8, I# r16, I# u16, I# r32, I# u32, I# t1, I# t2, I# t3, I# v2)
      """;

  private static final String EDGE_C = """
      #include <stdint.h>
      static unsigned long w29v_counter = 0;
      int8_t w29v_narrow8(int8_t a, int8_t b) { return (int8_t)(a + b); }
      uint8_t w29v_unarrow8(uint8_t a, uint8_t b) { return (uint8_t)(a + b); }
      int16_t w29v_narrow16(int16_t a, int16_t b) { return (int16_t)(a + b); }
      uint16_t w29v_unarrow16(uint16_t a, uint16_t b) { return (uint16_t)(a + b); }
      int32_t w29v_narrow32(int32_t a, int32_t b) { return (int32_t)((uint32_t)a + (uint32_t)b); }
      uint32_t w29v_unarrow32(uint32_t a, uint32_t b) { return a + b; }
      uint32_t w29v_tick(uint32_t x) { return x + (uint32_t)(++w29v_counter); }
      void w29v_void_nop(uint32_t x) { (void)x; }
      """;

  // -------------------------------------------------- program packaging

  /**
   * Merge a raw app jar into a self-contained {@code java -jar} program:
   * app classes, boot classes, RTS + Bouncy Castle, entry/native
   * metadata, the POSIX signal library, and one optional user FFI dylib
   * under {@code META-INF/native/}.
   */
  private static Path packageProgram(
      Path rawJar, String entryModule, Path userDylib, Path outJar)
      throws Exception {
    // Merge order boot, overlay, raw, rts, bc with entries.put (never
    // putIfAbsent) so the allowUserFfi overlay overwrites boot-archive.jar's
    // pure-profile stub refusals and missing closure identities.
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(Paths.get(bootJar()), ensureBootEnv().overlayJar(), rawJar,
        rtsJar(), bcJar())) {
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          String nm = e.getName();
          String low = nm.toLowerCase(java.util.Locale.ROOT);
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
    // Overlay any overridden ghcjvm/rts/*.class directories first on
    // java.class.path so packaged -jar subprocesses execute the current RTS
    // under test.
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
    String entryJson = "{\"declaring_module\":\"" + entryModule
        + "\",\"entry\":{\"entity\":\"binding\","
        + "\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},"
        + "\"io\":true,\"schema\":1}\n";
    entries.put("META-INF/ghcjvm/entry.json", entryJson.getBytes(StandardCharsets.UTF_8));
    entries.put("META-INF/ghcjvm/native.json", Files.readAllBytes(nativeJson()));
    Path posi = posiLib();
    String posiEntry = posi.getFileName().toString().endsWith(".dylib")
        ? "NATIVE/native/darwin64/libposixsignal.dylib"
        : "NATIVE/native/linux64/libposixsignal.so";
    entries.put(posiEntry, Files.readAllBytes(posi));
    if (userDylib != null) {
      String ext = userDylib.getFileName().toString().endsWith(".dylib") ? ".dylib" : ".so";
      entries.put("META-INF/native/libffi_helper" + ext, Files.readAllBytes(userDylib));
    }
    java.util.jar.Manifest mf = new java.util.jar.Manifest(
        new java.io.ByteArrayInputStream(("Manifest-Version: 1.0\r\n"
            + "Main-Class: ghcjvm.rts.JarMain\r\n"
            + "Enable-Native-Access: ALL-UNNAMED\r\n"
            + "Multi-Release: true\r\n\r\n").getBytes(StandardCharsets.UTF_8)));
    Files.createDirectories(outJar.getParent());
    try (var out = new java.util.jar.JarOutputStream(Files.newOutputStream(outJar), mf)) {
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        out.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        out.write(e.getValue());
        out.closeEntry();
      }
    }
    check(Files.isRegularFile(outJar) && Files.size(outJar) > 0,
        "w29v-package-" + outJar.getFileName(), outJar.toString());
    return outJar;
  }

  private record RunResult(int exit, byte[] stdout, byte[] stderr) {}

  private static RunResult runProgramJar(Path jar, List<String> progArgs, long timeoutMinutes)
      throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    Path tmp = Files.createTempDirectory("w29v-e2e-tmp-");
    List<String> cmd = new ArrayList<>(List.of(javaBin, "-Xrs",
        "-Dghcjvm.reexec.xrs=true",
        "-Djava.io.tmpdir=" + tmp.toAbsolutePath(),
        "-Dghcjvm.profile=native", "-Dghcjvm.allowUserFfi=true",
        "-Dghcjvm.posi.lib=" + posiLib().toAbsolutePath(),
        "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
        "-jar", jar.toAbsolutePath().toString()));
    cmd.addAll(progArgs);
    Process p = new ProcessBuilder(cmd).start();
    byte[] stdout = p.getInputStream().readAllBytes();
    byte[] stderr = p.getErrorStream().readAllBytes();
    boolean done = false;
    try {
      done = p.waitFor(timeoutMinutes, TimeUnit.MINUTES);
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
    }
    if (!done) {
      p.destroyForcibly();
    }
    check(done, "w29v-e2e-finishes-" + jar.getFileName(), "timeout");
    return new RunResult(done ? p.exitValue() : -1, stdout, stderr);
  }

  private static void checkRunOk(RunResult r, String tag, Path jar) {
    check(r.exit() == 0, tag + "-exit",
        "exit=" + r.exit() + " err=" + tail(new String(r.stderr(), StandardCharsets.UTF_8)));
    check(r.stdout().length > 0, tag + "-stdout", "empty stdout");
  }

  // ------------------------------------------------- in-process execution

  @SuppressWarnings("unchecked")
  private static Map<String, Object> linkManifest(Map<String, byte[]> entries, String module) {
    String name = entries.keySet().stream()
        .filter(k -> k.endsWith("/" + module + ".link.json")).findFirst().orElse(null);
    check(name != null, "w29v-linkjson-" + module, "no link manifest");
    try {
      return (Map<String, Object>) (Map<String, ?>) ghcjvm.rts.Json.parse(entries.get(name));
    } catch (ghcjvm.rts.Json.Refused r) {
      throw new AssertionError("FAILED: w29v-linkjson-" + module + " :: " + r.getMessage());
    }
  }

  @SuppressWarnings("unchecked")
  private static String[] entryLanes(Map<String, Object> manifest, String entry) {
    Object bindings = manifest.get("bindings");
    check(bindings instanceof List, "w29v-bindings-" + entry, "no bindings list");
    for (Object b : (List<Object>) bindings) {
      if (!(b instanceof Map<?, ?> m)) {
        continue;
      }
      Object id = m.get("id");
      Object kind = m.get("kind");
      if (!(id instanceof Map<?, ?> idm) || !"function".equals(kind)) {
        continue;
      }
      if (entry.equals(String.valueOf(idm.get("name")))) {
        List<Object> args = (List<Object>) m.get("arg_reps");
        List<Object> res = (List<Object>) m.get("result_reps");
        check(args != null && res != null, "w29v-entrylanes-" + entry, "missing reps");
        List<String> all = new ArrayList<>();
        for (Object a : args) {
          all.add(String.valueOf(a));
        }
        all.add("|");
        for (Object r : res) {
          all.add(String.valueOf(r));
        }
        return all.toArray(new String[0]);
      }
    }
    throw new AssertionError("FAILED: w29v-entry-" + entry + " :: not exported");
  }

  /** Run one linked word-lane entry to completion, returning {@code f.w[0]}. */
  private static long runWordEntry(
      Map<String, byte[]> merged, String module, String entry, long[] args) throws Exception {
    Map<String, Object> manifest = linkManifest(merged, module);
    String[] lanes = entryLanes(manifest, entry);
    int split = 0;
    while (!lanes[split].equals("|")) {
      split++;
    }
    check(split == args.length, "w29v-arity-" + entry,
        "expected=" + split + " got=" + args.length);
    List<String> argLanes = List.of(lanes).subList(0, split);
    List<String> resLanes = List.of(lanes).subList(split + 1, lanes.length);
    Linker linker = new Linker(merged);
    Info info = linker.link(module, entry, split, argLanes, resLanes);
    Fiber f = new Fiber(1000, 1000, false);
    if (!f.reserve(64, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < args.length && i < f.w.length; i++) {
      f.w[i] = args[i];
    }
    f.next = info;
    int status = Abi.YIELD;
    int guard = 0;
    while (status == Abi.YIELD && guard++ < 10000000) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          entry + ": status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  // ------------------------------------------------------- benchmark gates

  private record Pipelines(Path work, Path defRaw, Path disRaw) {}

  /**
   * Compile app docs under the default and {@code ghcjvm.w29v.disable}
   * pipelines. Closure libraries ({@code Text.Printf}, {@code GetOpt})
   * ride the shared boot overlay, so no side jars are needed.
   */
  private static Pipelines compilePipelines(
      List<Path> docs, Path work, String tag, boolean allowDisabled) throws Exception {
    Path defRaw = compileApp(docs, "default", work.resolve(tag + "-def.raw.jar"));
    Path disRaw = defRaw;
    if (allowDisabled) {
      final Path[] dis = new Path[1];
      withProperty("ghcjvm.w29v.disable", "true",
          () -> dis[0] = compileApp(docs, "default", work.resolve(tag + "-dis.raw.jar")));
      disRaw = dis[0];
    }
    return new Pipelines(work, defRaw, disRaw);
  }

  private static String mainClass(Map<String, byte[]> entries, String module) {
    String name = entries.keySet().stream()
        .filter(k -> k.endsWith("/" + module + ".class")).findFirst().orElse(null);
    check(name != null, "w29v-mainclass-" + module, "missing class");
    return name;
  }

  /** Assert {@code $jvmDirect} fired on the module class and describe attribution. */
  private static List<String> checkFired(
      Map<String, byte[]> entries, String module, String tag, int minFired) throws Exception {
    String cls = mainClass(entries, module);
    List<String> methods = directMethods(entries.get(cls));
    System.out.println("info " + tag + " jvmdirect=" + methods);
    check(methods.size() >= minFired, tag + "-fired",
        "fired=" + methods.size() + " want>=" + minFired);
    Map<String, String> directs = manifestDirects(entries, cls);
    System.out.println("info " + tag + " workers=" + directs);
    return methods;
  }

  private static Pipelines ffiGates(Path work, Path ffiLib) throws Exception {
    Path stage = work.resolve("ffi-stage");
    Files.createDirectories(stage);
    Path benchDir = Paths.get(firstExisting(
        "benchmarks/suite/tier3/ffi-downcall-upcall",
        "../../benchmarks/suite/tier3/ffi-downcall-upcall"));
    Path harness = Paths.get(firstExisting(
        "benchmarks/harness/BenchmarkHarness.hs",
        "../../benchmarks/harness/BenchmarkHarness.hs"));
    Files.copy(benchDir.resolve("Main.hs"), stage.resolve("Main.hs"));
    Files.copy(harness, stage.resolve("BenchmarkHarness.hs"));
    List<Path> docs = exportJstg(stage,
        List.of(stage.resolve("Main.hs"), stage.resolve("BenchmarkHarness.hs")), "O2");
    Pipelines pipes = compilePipelines(docs, work, "ffi", true);
    Map<String, byte[]> defEntries = jarEntries(pipes.defRaw());
    Map<String, byte[]> disEntries = jarEntries(pipes.disRaw());
    loaderCheckAll(defEntries, "ghcjvm/");
    loaderCheckAll(disEntries, "ghcjvm/");
    // $jvmDirect fires on the tiled downcall loop (sff_jloop workers).
    checkFired(defEntries, "Main", "w29v-ffi-def", 1);
    check(disEntries.isEmpty() || directMethods(
        disEntries.get(mainClass(disEntries, "Main"))).isEmpty(), "w29v-ffi-dis-silent",
        "w29v-disabled build must not fire $jvmDirect on the FFI loop");
    // End-to-end across the runnable variants, both pipelines.
    String[][] variants = {
        {"unsafe-downcall", "--variant=unsafe-downcall"},
        {"safe-downcall", "--variant=safe-downcall"},
        {"foreignptr-finalize", "--variant=foreignptr-finalize"},
    };
    for (String[] v : variants) {
      Path defJar = packageProgram(pipes.defRaw(), "Main", ffiLib,
          work.resolve("ffi-" + v[0] + "-def.jar"));
      Path disJar = packageProgram(pipes.disRaw(), "Main", ffiLib,
          work.resolve("ffi-" + v[0] + "-dis.jar"));
      List<String> args = List.of("--warmup=0", "--iterations=2", "--seed=7",
          "--calls=500", v[1]);
      RunResult def = runProgramJar(defJar, args, 15);
      RunResult dis = runProgramJar(disJar, args, 15);
      checkRunOk(def, "w29v-ffi-" + v[0] + "-def", defJar);
      checkRunOk(dis, "w29v-ffi-" + v[0] + "-dis", disJar);
      check(java.util.Arrays.equals(def.stdout(), dis.stdout()),
          "w29v-ffi-" + v[0] + "-identical",
          "defBytes=" + def.stdout().length + " disBytes=" + dis.stdout().length);
      String out = new String(def.stdout(), StandardCharsets.UTF_8);
      check(out.contains("checksum"), "w29v-ffi-" + v[0] + "-checksum", "no checksum line");
    }
    // The callback variant uses `foreign import ccall "wrapper"`
    // (mkCallback). General wrapper imports have no upcall lowering in
    // this backend (only dedicated POSIX wrapper shapes plus the
    // RTS-intercepted "createAdjustor" spelling are supported), so both
    // pipelines refuse identically at symbol resolution, before any
    // $jvmDirect worker could execute. Assert the refusal itself is
    // byte-identical across pipelines: Wave 29V changes nothing there.
    {
      Path defJar = packageProgram(pipes.defRaw(), "Main", ffiLib,
          work.resolve("ffi-callback-def.jar"));
      Path disJar = packageProgram(pipes.disRaw(), "Main", ffiLib,
          work.resolve("ffi-callback-dis.jar"));
      List<String> args = List.of("--warmup=0", "--iterations=2", "--seed=7",
          "--calls=500", "--variant=callback");
      RunResult def = runProgramJar(defJar, args, 15);
      RunResult dis = runProgramJar(disJar, args, 15);
      check(def.exit() != 0, "w29v-ffi-callback-def-refuses", "exit=" + def.exit());
      check(dis.exit() != 0, "w29v-ffi-callback-dis-refuses", "exit=" + dis.exit());
      check(def.exit() == dis.exit(), "w29v-ffi-callback-exit-identical",
          "def=" + def.exit() + " dis=" + dis.exit());
      String defErr = new String(def.stderr(), StandardCharsets.UTF_8);
      String disErr = new String(dis.stderr(), StandardCharsets.UTF_8);
      check(defErr.contains("unresolved C symbol"), "w29v-ffi-callback-def-fault",
          tail(defErr));
      check(disErr.contains("unresolved C symbol"), "w29v-ffi-callback-dis-fault",
          tail(disErr));
      check(defErr.equals(disErr), "w29v-ffi-callback-stderr-identical",
          "defBytes=" + def.stderr().length + " disBytes=" + dis.stderr().length);
      check(java.util.Arrays.equals(def.stdout(), dis.stdout()),
          "w29v-ffi-callback-stdout-identical",
          "defBytes=" + def.stdout().length + " disBytes=" + dis.stdout().length);
    }
    ok("w29v-ffi-variants");
    return pipes;
  }

  private static void atomicGates(Path work) throws Exception {
    Path stage = work.resolve("atomic-stage");
    Files.createDirectories(stage);
    Path benchDir = Paths.get(firstExisting(
        "benchmarks/suite/tier3/atomic-primops-cas",
        "../../benchmarks/suite/tier3/atomic-primops-cas"));
    Path harness = Paths.get(firstExisting(
        "benchmarks/harness/BenchmarkHarness.hs",
        "../../benchmarks/harness/BenchmarkHarness.hs"));
    Files.copy(benchDir.resolve("Main.hs"), stage.resolve("Main.hs"));
    Files.copy(harness, stage.resolve("BenchmarkHarness.hs"));
    List<Path> docs = exportJstg(stage,
        List.of(stage.resolve("Main.hs"), stage.resolve("BenchmarkHarness.hs")), "O2");
    Pipelines pipes = compilePipelines(docs, work, "atomic", true);
    Map<String, byte[]> defEntries = jarEntries(pipes.defRaw());
    Map<String, byte[]> disEntries = jarEntries(pipes.disRaw());
    loaderCheckAll(defEntries, "ghcjvm/");
    loaderCheckAll(disEntries, "ghcjvm/");
    String cls = mainClass(defEntries, "Main");
    checkFired(defEntries, "Main", "w29v-atomic-def", 1);
    // The fired workers inline the atomic entry points (CAS loop, fetch-add,
    // atomic read): every family must appear across the $jvmDirect bodies.
    String asm = disassemble(defEntries.get(cls), cls.substring(0, cls.length() - 6));
    check(asm.contains("casWord") || asm.contains("casInt64")
        || asm.contains("casInt32"), "w29v-atomic-cas-inline", "no CAS in $jvmDirect class");
    check(asm.contains("fetchAddWord"), "w29v-atomic-fetchadd-inline", "no fetch-add");
    check(asm.contains("atomicReadWord"), "w29v-atomic-read-inline", "no atomic read");
    // newCell (newByteArray# + writeIntArray#) already fires $jvmDirect
    // on master, so the disabled build keeps firing workers: assert only
    // that no fired worker inlines a W29V atomic entry point.
    String disCls = mainClass(disEntries, "Main");
    List<String> disFired = directMethods(disEntries.get(disCls));
    System.out.println("info w29v-atomic-dis-fired=" + disFired.size());
    String disAsm = disassemble(disEntries.get(disCls),
        disCls.substring(0, disCls.length() - ".class".length()));
    int disAtomicFired = 0;
    for (String m : disFired) {
      String body = methodBody(disAsm, m);
      if (body != null && W29V_ATOMIC_TARGETS.stream().anyMatch(body::contains)) {
        disAtomicFired++;
      }
    }
    check(disAtomicFired == 0, "w29v-atomic-dis-silent",
        "w29v-disabled build fired " + disAtomicFired + " atomic $jvmDirect workers");
    // Multi-worker end-to-end: deterministic final value, both pipelines.
    List<String> args = List.of("--warmup=0", "--iterations=2", "--seed=11",
        "--workers=4", "--increments=300");
    Path defJar = packageProgram(pipes.defRaw(), "Main", null,
        work.resolve("atomic-def.jar"));
    Path disJar = packageProgram(pipes.disRaw(), "Main", null,
        work.resolve("atomic-dis.jar"));
    RunResult def = runProgramJar(defJar, args, 15);
    RunResult dis = runProgramJar(disJar, args, 15);
    checkRunOk(def, "w29v-atomic-def", defJar);
    checkRunOk(dis, "w29v-atomic-dis", disJar);
    check(java.util.Arrays.equals(def.stdout(), dis.stdout()), "w29v-atomic-identical",
        "defBytes=" + def.stdout().length + " disBytes=" + dis.stdout().length);
    String out = new String(def.stdout(), StandardCharsets.UTF_8);
    check(out.contains("checksum"), "w29v-atomic-checksum", "no checksum line");
    ok("w29v-atomic-e2e");
  }

  private static double[] benchMicros(Path jar, List<String> args) throws Exception {
    Path metrics = Files.createTempFile("w29v-metrics-", ".txt");
    List<String> full = new ArrayList<>(args);
    full.add("--metrics-out=" + metrics.toAbsolutePath());
    long t0 = System.nanoTime();
    RunResult r = runProgramJar(jar, full, 20);
    long wallNs = System.nanoTime() - t0;
    checkRunOk(r, "w29v-micro", jar);
    List<String> lines = Files.readAllLines(metrics);
    List<Double> samples = new ArrayList<>();
    for (String line : lines) {
      int k = line.indexOf("wall_ns=");
      if (k >= 0) {
        samples.add(Double.parseDouble(line.substring(k + 8).trim().split("\\s+")[0]) / 1e6);
      }
    }
    check(!samples.isEmpty(), "w29v-micro-samples", "no wall_ns samples in " + metrics);
    double mean = samples.stream().mapToDouble(Double::doubleValue).average().orElse(Double.NaN);
    return new double[] {mean, wallNs / 1e6};
  }

  private static void microGates(Path work, Path ffiLib, Pipelines ffiPipes) throws Exception {
    String[][] cases = {
        {"unsafe-downcall", "--variant=unsafe-downcall"},
        {"foreignptr-finalize", "--variant=foreignptr-finalize"},
    };
    for (String[] c : cases) {
      Path defJar = packageProgram(ffiPipes.defRaw(), "Main",
          ffiLib, work.resolve("micro-" + c[0] + "-def.jar"));
      Path disJar = packageProgram(ffiPipes.disRaw(), "Main",
          ffiLib, work.resolve("micro-" + c[0] + "-dis.jar"));
      List<String> args = List.of("--warmup=1", "--iterations=3", "--seed=3",
          "--calls=10000", c[1]);
      double[] def = benchMicros(defJar, args);
      double[] dis = benchMicros(disJar, args);
      double speedup = dis[0] / def[0];
      System.out.printf("info w29v-micro %s def=%.3fms/iter dis=%.3fms/iter speedup=%.3fx%n",
          c[0], def[0], dis[0], speedup);
      check(Double.isFinite(speedup) && speedup > 0, "w29v-micro-" + c[0] + "-reported",
          "speedup=" + speedup);
    }
    ok("w29v-micro-reported");
  }

  // ---------------------------------------------------------- edge gates

  private record EdgeBuild(
      Path defRaw, Path disRaw, Map<String, byte[]> defEntries, Map<String, byte[]> disEntries) {}

  private static EdgeBuild edgeBuild(Path work, Path edgeDylib) throws Exception {
    Path stage = work.resolve("edge-stage");
    Files.createDirectories(stage);
    Files.writeString(stage.resolve("W29VEdge.hs"), EDGE_HS);
    List<Path> docs = exportJstg(
        stage, List.of(stage.resolve("W29VEdge.hs")), "O2", List.of("-main-is", "W29VEdge"));
    Pipelines pipes = compilePipelines(docs, work, "edge", true);
    Map<String, byte[]> defEntries = jarEntries(pipes.defRaw());
    Map<String, byte[]> disEntries = jarEntries(pipes.disRaw());
    loaderCheckAll(defEntries, "ghcjvm/");
    loaderCheckAll(disEntries, "ghcjvm/");
    return new EdgeBuild(pipes.defRaw(), pipes.disRaw(), defEntries, disEntries);
  }

  /**
   * Assert the structural async contract on every fired worker that
   * inlines a user downcall: the pre-call {@code checkPostCall} precedes
   * the first downcall site (so a pending raise yields before C
   * executes), and a post-call gate follows the call.
   */
  private static void checkPreCallOrdering(
      Map<String, byte[]> entries, String module, List<String> symbols) throws Exception {
    String cls = mainClass(entries, module);
    String internal = cls.substring(0, cls.length() - ".class".length());
    String asm = disassemble(entries.get(cls), internal);
    int firedDowncallMethods = 0;
    for (String m : directMethods(entries.get(cls))) {
      String body = methodBody(asm, m);
      if (body == null) {
        continue;
      }
      boolean callsDowncall = symbols.stream().anyMatch(body::contains);
      if (!callsDowncall) {
        continue;
      }
      firedDowncallMethods++;
      int pre = body.indexOf("checkPostCall");
      int indy = body.indexOf("Dynamic");
      check(pre >= 0, "w29v-prefired-" + m, "no pre-call gate");
      check(indy >= 0, "w29v-indy-" + m, "no downcall site");
      check(pre < indy, "w29v-precall-before-c-" + m,
          "pre-call gate must precede the downcall");
      int post = body.indexOf("checkPostCall", indy);
      check(post > indy, "w29v-postcall-after-c-" + m, "no post-call gate");
    }
    check(firedDowncallMethods > 0, "w29v-prefired-any", "no fired downcall worker found");
    System.out.println("info w29v-prefired-methods=" + firedDowncallMethods);
    ok("w29v-precall-ordering");
  }

  private static String methodBody(String asm, String method) {
    String key = " " + method + "(";
    int at = asm.indexOf(key);
    if (at < 0) {
      return null;
    }
    int start = asm.lastIndexOf("\n  ", at);
    int end = asm.indexOf("\n  private ", at);
    int end2 = asm.indexOf("\n  public ", at);
    if (end < 0 || (end2 >= 0 && end2 < end)) {
      end = end2;
    }
    int end3 = asm.indexOf("\n  protected ", at);
    if (end < 0 || (end3 >= 0 && end3 < end)) {
      end = end3;
    }
    if (end < 0) {
      end = asm.length();
    }
    return asm.substring(Math.max(0, start), end);
  }

  /**
   * Count fired workers whose body references one of the symbols. Used to
   * attribute tick/narrow/void loops (and to prove the replay loop stayed
   * out: three tick users, exactly two tick workers fired).
   */
  private static int countFiredWith(
      Map<String, byte[]> entries, String module, List<String> symbols) throws Exception {
    String cls = mainClass(entries, module);
    String internal = cls.substring(0, cls.length() - ".class".length());
    String asm = disassemble(entries.get(cls), internal);
    int n = 0;
    List<String> hits = new ArrayList<>();
    for (String m : directMethods(entries.get(cls))) {
      String body = methodBody(asm, m);
      if (body != null && symbols.stream().anyMatch(body::contains)) {
        n++;
        hits.add(m);
      }
    }
    System.out.println("info w29v-count-" + module + "-symbols=" + symbols + " hits=" + hits);
    return n;
  }

  /** W29V atomic RTS entry points inlined only by W29V workers. */
  private static final List<String> W29V_ATOMIC_TARGETS = List.of("atomicReadWord",
      "atomicWriteWord", "casWord", "casInt64", "casInt32", "casInt8", "casInt16",
      "fetchAddWord", "fetchSubWord", "fetchAndWord", "fetchOrWord",
      "fetchXorWord");

  // Narrow-lane Java oracles (two's-complement wrap, then lane extend).
  private static long i8(long a, long b) {
    // C sums then wraps to int8_t per call; model the wrap exactly.
    return (byte) ((byte) a + (byte) b);
  }

  private static long u8(long a, long b) {
    return ((a & 0xFF) + (b & 0xFF)) & 0xFF;
  }

  private static long i16(long a, long b) {
    // C sums then wraps to int16_t per call; model the wrap exactly.
    return (short) ((short) a + (short) b);
  }

  private static long u16(long a, long b) {
    return ((a & 0xFFFF) + (b & 0xFFFF)) & 0xFFFF;
  }

  private static long i32(long a, long b) {
    return (int) a + (int) b;
  }

  private static long u32(long a, long b) {
    return ((a & 0xFFFFFFFFL) + (b & 0xFFFFFFFFL)) & 0xFFFFFFFFL;
  }

  private static void narrowGates(Map<String, byte[]> defMerged, Map<String, byte[]> disMerged)
      throws Exception {
    // (driver, a, b, oracle-kind); drivers sum f(a,b) over n=2 iterations.
    record Vec(String entry, long a, long b, String lane) {}
    List<Vec> vecs = List.of(
        new Vec("narrowDrv8", 0x80L, 0x80L, "i8"),
        new Vec("narrowDrv8", -1L, -1L, "i8"),
        new Vec("narrowDrv8", 0x7FL, -0x80L, "i8"),
        new Vec("narrowDrvU8", 0x80L, 0x80L, "u8"),
        new Vec("narrowDrvU8", 0xFFL, 0x1L, "u8"),
        new Vec("narrowDrvU8", 0xFFL, 0xFFL, "u8"),
        new Vec("narrowDrv16", 0x8000L, 0x8000L, "i16"),
        new Vec("narrowDrv16", -1L, 0x7FFFL, "i16"),
        new Vec("narrowDrvU16", 0x8000L, 0x8000L, "u16"),
        new Vec("narrowDrvU16", 0xFFFFL, 0x1L, "u16"),
        new Vec("narrowDrv32", 0x8000_0000L, 0x8000_0000L, "i32"),
        new Vec("narrowDrv32", -1L, 0x7FFFFFL, "i32"),
        new Vec("narrowDrvU32", 0x8000_0000L, 0x8000_0000L, "u32"),
        new Vec("narrowDrvU32", 0xFFFFFFFFL, 0x1L, "u32"));
    for (Vec v : vecs) {
      long f = switch (v.lane()) {
        case "i8" -> i8(v.a(), v.b());
        case "u8" -> u8(v.a(), v.b());
        case "i16" -> i16(v.a(), v.b());
        case "u16" -> u16(v.a(), v.b());
        case "i32" -> i32(v.a(), v.b());
        case "u32" -> u32(v.a(), v.b());
        default -> throw new IllegalStateException(v.lane());
      };
      long want = 2 * f;
      long def = runWordEntry(defMerged, "W29VEdge", v.entry(),
          new long[] {v.a(), v.b(), 2L});
      long dis = runWordEntry(disMerged, "W29VEdge", v.entry(),
          new long[] {v.a(), v.b(), 2L});
      check(def == want, "w29v-narrow-" + v.entry() + "-" + v.a() + "-" + v.b(),
          "def=" + def + " want=" + want);
      check(dis == want, "w29v-narrow-dis-" + v.entry() + "-" + v.a() + "-" + v.b(),
          "dis=" + dis + " want=" + want);
    }
    ok("w29v-narrow-values");
  }

  // The tick counter advances by exactly n per n-iteration driver call.
  // tickDrv(w,n) = sum_{i=1..n}(w + C0+i); diff of two runs = n*n.
  private static void tickParity(Map<String, byte[]> merged, String entry, long w, long n,
      int extra, String tag) throws Exception {
    long[] args = extra >= 0 ? new long[] {w, n, extra} : new long[] {w, n};
    long r1 = runWordEntry(merged, "W29VEdge", entry, args);
    long r2 = runWordEntry(merged, "W29VEdge", entry, args);
    long k = extra >= 0 ? extra : 0;
    check(r2 - r1 == n * n, tag + "-delta", "r1=" + r1 + " r2=" + r2 + " n=" + n);
    long c0 = (r1 - n * w - n * k - n * (n + 1) / 2) / n;
    check(n * c0 == r1 - n * w - n * k - n * (n + 1) / 2, tag + "-integral",
        "r1=" + r1 + " c0=" + c0);
    System.out.println("info " + tag + " c0=" + c0 + " r1=" + r1 + " r2=" + r2);
    ok(tag + "-exactly-once");
  }

  private static void nonReplayGates(Map<String, byte[]> defMerged, Map<String, byte[]> disMerged)
      throws Exception {
    // Structural: the replay loop (lifted case after the downcall) fires
    // no $jvmDirect worker of its own. Three tick users exist; exactly
    // the two straight-line ones fire.
    tickParity(defMerged, "replayDrv", 200L, 2L, -1, "w29v-replay-def");
    tickParity(disMerged, "replayDrv", 200L, 2L, -1, "w29v-replay-dis");
    tickParity(defMerged, "tickDrv", 100L, 2L, -1, "w29v-tick-def");
    tickParity(disMerged, "tickDrv", 100L, 2L, -1, "w29v-tick-dis");
  }

  /** Read the C tick counter via one tickDrv probe (see tickParity). */
  private static long tickC0(Map<String, byte[]> merged, long w, long n) throws Exception {
    long r = runWordEntry(merged, "W29VEdge", "tickDrv", new long[] {w, n});
    long num = r - n * w - n * (n + 1) / 2;
    check(num % n == 0, "w29v-async-tickc0-integral", "r=" + r + " w=" + w + " n=" + n);
    return num / n;
  }

  /** Outcome of one raised-fiber leg (see asyncGates). */
  private record RaisedOutcome(int status, String fault, long commitsDelta,
      boolean raisedIntact, long tickDelta) {}

  /**
   * One raised-fiber leg: {@code f.raised} set before first dispatch, so
   * the $jvmDirect pre-call gate must yield before C executes; the eager
   * re-execution runs the ticks, then delivers the uncaught exception at
   * the bare {@code Stop} frame ({@code FAULT}, never {@code RAISE}).
   * Returns the terminal status, fault text, commit delta, raised flag,
   * and C ticks executed during the leg (eager-only count).
   */
  private static RaisedOutcome raisedLeg(Map<String, byte[]> merged, String tag)
      throws Exception {
    Map<String, Object> manifest = linkManifest(merged, "W29VEdge");
    String[] lanes = entryLanes(manifest, "asyncDrv");
    int split = 0;
    while (!lanes[split].equals("|")) {
      split++;
    }
    List<String> argLanes = List.of(lanes).subList(0, split);
    List<String> resLanes = List.of(lanes).subList(split + 1, lanes.length);
    long c0Before = tickC0(merged, 300L, 2L);
    // Fresh guard era: earlier in-process legs leave dead fibers whose
    // collection timing is nondeterministic; without isolation a live
    // predecessor would read as a second fiber and the [P1] entry gate
    // would refuse. This leg dispatches exactly one live fiber, so the
    // era stays single-fiber-unbounded.
    RtsSwitchPoints.resetForTests();
    Linker linker = new Linker(merged);
    Info info = linker.link("W29VEdge", "asyncDrv", split, argLanes, resLanes);
    Fiber f = new Fiber(1000, 1000, false);
    if (!f.reserve(64, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 300L;
    f.w[1] = 2L;
    f.w[2] = 10L;
    f.next = info;
    f.raised = new HsException(HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow());
    long commitsBefore = f.jvmDirectCommits;
    int status = Abi.YIELD;
    int guard = 0;
    while (status == Abi.YIELD && guard++ < 10000000) {
      status = Dispatcher.run(f);
    }
    long c0After = tickC0(merged, 300L, 2L);
    System.out.println("info " + tag + " status=" + status + " fault=" + f.faultMessage()
        + " tickDelta=" + (c0After - c0Before - 2));
    return new RaisedOutcome(status, f.faultMessage(), f.jvmDirectCommits - commitsBefore,
        f.raised != null, c0After - c0Before - 2);
  }

  private static void asyncGates(Map<String, byte[]> defMerged, Map<String, byte[]> disMerged)
      throws Exception {
    // Value/parity first: the async driver sums (tick + k) per iteration.
    tickParity(defMerged, "asyncDrv", 300L, 2L, 10, "w29v-async-values");
    Map<String, Object> manifest = linkManifest(defMerged, "W29VEdge");
    String[] lanes = entryLanes(manifest, "asyncDrv");
    int split = 0;
    while (!lanes[split].equals("|")) {
      split++;
    }
    List<String> argLanes = List.of(lanes).subList(0, split);
    List<String> resLanes = List.of(lanes).subList(split + 1, lanes.length);
    // Control run: commits through $jvmDirect, counter advances by n=2.
    {
      // Fresh guard era: earlier in-process legs leave dead fibers whose
      // collection timing is nondeterministic; without isolation a live
      // predecessor would read as a second fiber and the [P1] entry gate
      // would refuse (0 commits). Each leg below dispatches exactly one
      // live fiber, so the era stays single-fiber-unbounded.
      RtsSwitchPoints.resetForTests();
      Linker linker = new Linker(defMerged);
      Info info = linker.link("W29VEdge", "asyncDrv", split, argLanes, resLanes);
      Fiber f = new Fiber(1000, 1000, false);
      if (!f.reserve(64, 64)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 300L;
      f.w[1] = 2L;
      f.w[2] = 10L;
      f.next = info;
      long commitsBefore = f.jvmDirectCommits;
      int status = Abi.YIELD;
      int guard = 0;
      while (status == Abi.YIELD && guard++ < 10000000) {
        status = Dispatcher.run(f);
      }
      check(status == Abi.DONE, "w29v-async-control-done", "status=" + status);
      check(f.jvmDirectCommits > commitsBefore, "w29v-async-control-commits",
          "no $jvmDirect commit");
    }
    // Raised runs, def vs dis differential parity: STOP has no Catch frame,
    // so the delivered raise unwinds to FAULT (never RAISE) identically on
    // both builds. Equal C-tick deltas prove the doomed speculation never
    // executed C (no double-execution of c_tick).
    RaisedOutcome defRaised = raisedLeg(defMerged, "w29v-async-raised-def");
    RaisedOutcome disRaised = raisedLeg(disMerged, "w29v-async-raised-dis");
    check(defRaised.status() == Abi.FAULT && disRaised.status() == Abi.FAULT,
        "w29v-async-raised-delivered",
        "def=" + defRaised.status() + " dis=" + disRaised.status());
    check(defRaised.fault() != null && defRaised.fault().contains("stackOverflow")
        && defRaised.fault().equals(disRaised.fault()),
        "w29v-async-raised-fault",
        "def=" + defRaised.fault() + " dis=" + disRaised.fault());
    check(defRaised.commitsDelta() == 0 && disRaised.commitsDelta() == 0,
        "w29v-async-no-commit", "doomed speculation must not commit");
    check(defRaised.raisedIntact() && disRaised.raisedIntact(),
        "w29v-async-raised-intact", "exception lost");
    check(defRaised.tickDelta() == disRaised.tickDelta(),
        "w29v-async-raised-no-double-exec",
        "defTicks=" + defRaised.tickDelta() + " disTicks=" + disRaised.tickDelta());
    ok("w29v-async-gates");
  }

  private static void edgeGates(EdgeBuild build, Path edgeDylib) throws Exception {
    Map<String, byte[]> defMerged = linkEntries(build.defRaw());
    Map<String, byte[]> disMerged = linkEntries(build.disRaw());
    List<String> methods = checkFired(build.defEntries(), "W29VEdge", "w29v-edge-def", 9);
    System.out.println("info w29v-edge-def methods=" + methods);
    // Master may fire $jvmDirect on pure workers even with w29v disabled;
    // assert only that no fired worker inlines a W29V unsafe downcall
    // (invokedynamic FFI site) or a W29V atomic.
    String disEdgeCls = mainClass(build.disEntries(), "W29VEdge");
    List<String> disEdgeFired = directMethods(build.disEntries().get(disEdgeCls));
    System.out.println("info w29v-edge-dis-fired=" + disEdgeFired.size());
    String disEdgeAsm = disassemble(build.disEntries().get(disEdgeCls),
        disEdgeCls.substring(0, disEdgeCls.length() - ".class".length()));
    int disEdgeW29v = 0;
    for (String m : disEdgeFired) {
      String body = methodBody(disEdgeAsm, m);
      if (body != null && (body.contains("Dynamic")
          || W29V_ATOMIC_TARGETS.stream().anyMatch(body::contains))) {
        disEdgeW29v++;
      }
    }
    check(disEdgeW29v == 0, "w29v-edge-dis-silent",
        "w29v-disabled build fired " + disEdgeW29v + " W29V $jvmDirect workers");
    // Attribution by inlined symbol: 6 narrow lanes + 2 tick loops fire;
    // the replay loop (lifted case after the downcall) stays out.
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_narrow8")) == 1, "w29v-edge-narrow8", "narrow8 worker missing");
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_unarrow8")) == 1, "w29v-edge-unarrow8", "unarrow8 worker missing");
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_narrow16")) == 1, "w29v-edge-narrow16", "narrow16 worker missing");
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_unarrow16")) == 1, "w29v-edge-unarrow16", "unarrow16 worker missing");
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_narrow32")) == 1, "w29v-edge-narrow32", "narrow32 worker missing");
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_unarrow32")) == 1, "w29v-edge-unarrow32", "unarrow32 worker missing");
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_tick")) == 2, "w29v-edge-tick-two",
        "want exactly tickDrv+asyncDrv (replay refused)");
    check(countFiredWith(build.defEntries(), "W29VEdge",
        List.of("w29v_void_nop")) == 1, "w29v-edge-void", "void worker missing");
    checkPreCallOrdering(build.defEntries(), "W29VEdge",
        List.of("w29v_narrow8", "w29v_unarrow8", "w29v_narrow16", "w29v_unarrow16",
            "w29v_narrow32", "w29v_unarrow32", "w29v_tick", "w29v_void_nop"));
    // In-process execution needs the user library on the lookup path.
    System.setProperty("ghcjvm.user.libs", edgeDylib.toAbsolutePath().toString());
    System.setProperty("ghcjvm.allowUserFfi", "true");
    narrowGates(defMerged, disMerged);
    nonReplayGates(defMerged, disMerged);
    asyncGates(defMerged, disMerged);
    ok("w29v-edge-gates");
  }

  private static void edgeE2EGates(Path work, EdgeBuild build, Path edgeDylib) throws Exception {
    Path defJar = packageProgram(build.defRaw(), "W29VEdge", edgeDylib,
        work.resolve("edge-def.jar"));
    Path disJar = packageProgram(build.disRaw(), "W29VEdge", edgeDylib,
        work.resolve("edge-dis.jar"));
    RunResult def = runProgramJar(defJar, List.of(), 15);
    RunResult dis = runProgramJar(disJar, List.of(), 15);
    checkRunOk(def, "w29v-edge-e2e-def", defJar);
    checkRunOk(dis, "w29v-edge-e2e-dis", disJar);
    check(java.util.Arrays.equals(def.stdout(), dis.stdout()), "w29v-edge-e2e-identical",
        "defBytes=" + def.stdout().length + " disBytes=" + dis.stdout().length);
    ok("w29v-edge-e2e");
  }

  @SuppressWarnings("unchecked")
  private static Map<String, String> manifestDirects(Map<String, byte[]> entries, String classEntry) {
    String linkEntry =
        classEntry.substring(0, classEntry.length() - ".class".length()) + ".link.json";
    byte[] raw = entries.get(linkEntry);
    if (raw == null) {
      return Map.of();
    }
    final Map<String, Object> manifest;
    try {
      manifest = (Map<String, Object>) (Map<String, ?>) ghcjvm.rts.Json.parse(raw);
    } catch (ghcjvm.rts.Json.Refused r) {
      throw new AssertionError("FAILED: w29v-manifest :: " + r.getMessage());
    }
    Object workers = manifest.get("workers");
    if (!(workers instanceof Map<?, ?> wm)) {
      return Map.of();
    }
    Map<String, String> out = new LinkedHashMap<>();
    for (var e : wm.entrySet()) {
      if (e.getValue() instanceof Map<?, ?> rec) {
        Object direct = rec.get("direct");
        if (direct != null) {
          out.put(String.valueOf(e.getKey()), String.valueOf(direct));
        }
      }
    }
    return out;
  }

  // ---------------------------------------------------------------- main

  public static void main(String[] args) throws Exception {
    boolean runMicro = !List.of(args).contains("--no-micro");
    // Native lookup for every in-process run below; child runs carry
    // their own embedded libraries.
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Path work = workDir("w29v-");
    System.out.println("info w29v-work=" + work.toAbsolutePath());
    // FFI helper C library (benchmark cbits, compiled once outside any
    // measured interval, like the bench harness immutable setup).
    Path benchCbits = Paths.get(firstExisting(
        "benchmarks/suite/tier3/ffi-downcall-upcall",
        "../../benchmarks/suite/tier3/ffi-downcall-upcall"));
    Path ffiLib = compileCLib(work.resolve("ffi-lib"), "ffi_helper", Map.of(
        "ffi_helper.c", Files.readString(benchCbits.resolve("ffi_helper.c")),
        "ffi_helper.h", Files.readString(benchCbits.resolve("ffi_helper.h"))));
    // Edge C library.
    Path edgeLib = compileCLib(work.resolve("edge-lib"), "w29v_edge",
        Map.of("w29v_edge.c", EDGE_C));
    // Closure libraries (Text.Printf, GetOpt) ride the shared boot
    // overlay compiled by ensureBootEnv; no side jars are needed.
    Pipelines ffiPipes = ffiGates(work, ffiLib);
    atomicGates(work);
    EdgeBuild edge = edgeBuild(work, edgeLib);
    edgeGates(edge, edgeLib);
    edgeE2EGates(work, edge, edgeLib);
    if (runMicro) {
      microGates(work, ffiLib, ffiPipes);
    }
    System.out.println("wave29v: " + passed + "/" + total + " checks passed");
    if (passed != total) {
      throw new AssertionError("wave29v: " + passed + "/" + total);
    }
  }
}
