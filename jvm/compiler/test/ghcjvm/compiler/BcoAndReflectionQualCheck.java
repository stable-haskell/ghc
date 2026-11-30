// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Phase 23 BCO / stack-inspection / closure-reflection / compact-region
 * registered-mode alignment and end-to-end {@code -O0}/{@code -O1} Haskell
 * qualification (Goals 0014 and 0028).
 *
 * <p>Part A proves the registered {@code Rep.LIFTED} BCO alignment live:
 * {@code BcoFamilyCheck} default plus {@code registered},
 * {@code AllocationCounterFamilyCheck} {@code registered}, and
 * {@code UnpackClosureEmitCheck} default plus {@code registered}. The checks
 * reset their counters on entry so sequential in-process legs stay exact.
 *
 * <p>Part B compiles and executes the six Haskell corpora at both
 * {@code -O0} and {@code -O1} through the bound frontend,
 * {@link Main#compile}, {@code boot-archive.jar}, and
 * {@code ghcjvm.rts.Main}: BCO entry/probe plus {@code --io} Main, apstack
 * miss arms, compact-region empty-region chain, heapclosure scalar shapes,
 * annotatestack {@code --io} Main, and the unpack/whereFrom companion. Source
 * fixtures are copied into temporary workdirs before compiling; the
 * on-disk fixtures under {@code tests/primops/fixtures} are never modified
 * (their SHA-256 is pinned by {@code tests/e2e/test_packaged_haskell_bco.py}).
 *
 * <p>Exits nonzero on any failure.
 */
public final class BcoAndReflectionQualCheck {
  private BcoAndReflectionQualCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok bco-reflection-qual: " + name);
    } else {
      System.out.println("FAIL bco-reflection-qual: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static final String INSTALL_PREFIX =
      "/private/tmp/jvm-ghc-install-0029-literal-caf-current-09dcd63";

  static Path firstPresent(Path... candidates) {
    for (Path p : candidates) {
      if (p != null && Files.isRegularFile(p)) {
        return p;
      }
    }
    return null;
  }

  static Path repoRoot() {
    try {
      Path cs =
          Path.of(
              BcoAndReflectionQualCheck.class
                  .getProtectionDomain()
                  .getCodeSource()
                  .getLocation()
                  .toURI());
      for (Path p = cs; p != null; p = p.getParent()) {
        if (Files.isRegularFile(p.resolve("tests/primops/fixtures/bco0/Bco0Entry.hs"))
            && Files.isRegularFile(p.resolve("Makefile"))) {
          return p;
        }
      }
    } catch (Exception e) {
      check("repo root resolves", false, String.valueOf(e));
    }
    Path cwd = Path.of("").toAbsolutePath();
    for (Path p = cwd; p != null; p = p.getParent()) {
      if (Files.isRegularFile(p.resolve("tests/primops/fixtures/bco0/Bco0Entry.hs"))
          && Files.isRegularFile(p.resolve("Makefile"))) {
        return p;
      }
    }
    return null;
  }

  /** Bound frontend binary, preferring the boot-archive frontend. */
  static Path resolveFrontend(Path root) {
    return firstPresent(
        root.resolve(".build/boot-archive/frontend/bin/ghc-jvm-frontend"),
        Path.of(INSTALL_PREFIX + "/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"),
        root.resolve(".build/frontend/bin/ghc-jvm-frontend"));
  }

  /**
   * Base JSTG closure root: the install {@code docs} directory backing
   * {@link Main#compile} (the {@code .build} tree carries no sibling docs).
   */
  static Path resolveBootClosureRoot(Path root) {
    Path bootJar =
        firstPresent(
            root.resolve(".build/boot-archive/boot-archive.jar"),
            Path.of(INSTALL_PREFIX + "/share/ghc-jvm/boot-archive.jar"));
    if (bootJar == null) {
      return null;
    }
    Path sibling = bootJar.getParent().resolve("docs");
    if (Files.isDirectory(sibling)) {
      return sibling;
    }
    Path installed = Path.of(INSTALL_PREFIX + "/share/ghc-jvm/docs");
    if (Files.isDirectory(installed)) {
      return installed;
    }
    return null;
  }

  static final class ProcResult {
    final int exit;
    final String stdout;
    final String stderr;

    ProcResult(int exit, String stdout, String stderr) {
      this.exit = exit;
      this.stdout = stdout;
      this.stderr = stderr;
    }
  }

  static ProcResult runProcess(List<String> argv, Path cwd, Path home, long timeoutSeconds)
      throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.directory(cwd.toFile());
    Map<String, String> env = pb.environment();
    env.put("HOME", home.toString());
    env.put("TMPDIR", home.toString());
    pb.redirectErrorStream(false);
    Process proc = pb.start();
    java.io.ByteArrayOutputStream outBuf = new java.io.ByteArrayOutputStream();
    java.io.ByteArrayOutputStream errBuf = new java.io.ByteArrayOutputStream();
    Thread outDrain =
        new Thread(
            () -> {
              try {
                proc.getInputStream().transferTo(outBuf);
              } catch (java.io.IOException e) {
                // Stream closed; partial output stands.
              }
            },
            "bco-qual-stdout-drain");
    outDrain.setDaemon(true);
    Thread errDrain =
        new Thread(
            () -> {
              try {
                proc.getErrorStream().transferTo(errBuf);
              } catch (java.io.IOException e) {
                // Stream closed; partial output stands.
              }
            },
            "bco-qual-stderr-drain");
    errDrain.setDaemon(true);
    outDrain.start();
    errDrain.start();
    boolean done = proc.waitFor(timeoutSeconds, java.util.concurrent.TimeUnit.SECONDS);
    if (!done) {
      proc.destroyForcibly();
      proc.waitFor(30, java.util.concurrent.TimeUnit.SECONDS);
      throw new AssertionError("process timed out after " + timeoutSeconds + "s: " + argv.get(0));
    }
    outDrain.join(30000);
    errDrain.join(30000);
    return new ProcResult(
        proc.exitValue(),
        outBuf.toString(StandardCharsets.UTF_8),
        errBuf.toString(StandardCharsets.UTF_8));
  }

  static Map<String, byte[]> readJar(Path jar) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (JarFile jf = new JarFile(jar.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var in = jf.getInputStream(entry)) {
            files.put(entry.getName(), in.readAllBytes());
          }
        }
      }
    }
    return files;
  }

  static String lastLines(String text, int keep) {
    String[] lines = text.split("\n");
    if (lines.length <= keep) {
      return text;
    }
    StringBuilder sb = new StringBuilder();
    for (int i = lines.length - keep; i < lines.length; i++) {
      sb.append(lines[i]).append('\n');
    }
    return sb.toString();
  }

  /** Run an {@code Int# -> Int#} entry via {@code ghcjvm.rts.Main}. */
  static ProcResult compileAndRun(
      Path program, String entry, String arg, Path rtsJar, Path work) throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    List<String> argv =
        List.of(
            javaBin, "-Xmx1g", "-cp", rtsJar.toString(), "ghcjvm.rts.Main",
            program.toString(), entry, arg);
    return runProcess(argv, work, work, 300);
  }

  /** Run an {@code --io --profile native Main.main} program. */
  static ProcResult compileAndRunIo(
      Path program, Path rtsJar, Path posiLib, Path work) throws Exception {
    String javaBin = System.getProperty("java.home") + "/bin/java";
    List<String> argv = new ArrayList<>();
    argv.add(javaBin);
    argv.add("--enable-native-access=ALL-UNNAMED");
    if (posiLib != null) {
      argv.add("-Dghcjvm.posi.lib=" + posiLib);
    }
    argv.add("-Xmx1g");
    argv.add("-cp");
    argv.add(rtsJar.toString());
    argv.add("ghcjvm.rts.Main");
    argv.add("--profile");
    argv.add("native");
    argv.add("--io");
    argv.add(program.toString());
    argv.add("Main.main");
    return runProcess(argv, work, work, 300);
  }

  static void expectEntry(
      String tag, Path program, String entry, String arg, String want, Path rtsJar, Path work)
      throws Exception {
    ProcResult r = compileAndRun(program, entry, arg, rtsJar, work);
    check(tag + " exits 0", r.exit == 0, "exit=" + r.exit + " stderr=" + lastLines(r.stderr, 8));
    check(tag + " prints expected", want.equals(r.stdout),
        "stdout=" + r.stdout + " stderr=" + lastLines(r.stderr, 8));
  }

  static void expectIo(String tag, Path program, String want, Path rtsJar, Path posiLib, Path work)
      throws Exception {
    ProcResult r = compileAndRunIo(program, rtsJar, posiLib, work);
    check(tag + " exits 0", r.exit == 0, "exit=" + r.exit + " stderr=" + lastLines(r.stderr, 8));
    check(tag + " prints expected", want.equals(r.stdout),
        "stdout=" + r.stdout + " stderr=" + lastLines(r.stderr, 8));
  }

  static void checkNoRefusals(String tag, Map<String, byte[]> entries, String key)
      throws Exception {
    byte[] raw = entries.get(key);
    check(tag + " manifest present", raw != null, key);
    if (raw == null) {
      return;
    }
    String text = new String(raw, StandardCharsets.UTF_8);
    check(tag + " admits with zero refused bindings", !text.contains("\"kind\":\"refused\""),
        text.length() > 2000 ? text.substring(text.length() - 2000) : text);
  }

  static List<Path> baseDocs(Path docsDir) throws Exception {
    List<Path> docs;
    try (var stream = Files.list(docsDir)) {
      docs =
          stream
              .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
              .sorted()
              .toList();
    }
    check("base docs present", docs.size() >= 200, docsDir + " count=" + docs.size());
    return docs;
  }

  static Path copyFixture(Path fixture, Path dir) throws Exception {
    Path dest = dir.resolve(fixture.getFileName());
    Files.copy(fixture, dest);
    return dest;
  }

  static List<Path> frontendCompile(
      Path frontend, String opt, List<Path> sources, Path run) throws Exception {
    Path jstgOut = run.resolve("jstg");
    Path ghcOut = run.resolve("ghc");
    Files.createDirectories(jstgOut);
    Files.createDirectories(ghcOut);
    List<String> feArgs = new ArrayList<>();
    feArgs.add(frontend.toString());
    feArgs.add("--jstg-out");
    feArgs.add(jstgOut.toString());
    feArgs.add(opt);
    feArgs.add("-no-link");
    feArgs.add("-outputdir");
    feArgs.add(ghcOut.toString());
    for (Path s : sources) {
      feArgs.add(s.toString());
    }
    ProcResult fe = runProcess(feArgs, run, run, 600);
    check("frontend " + run.getFileName() + " " + opt + " exits 0", fe.exit == 0,
        "exit=" + fe.exit + " stderr=" + fe.stderr);
    if (fe.exit != 0) {
      return null;
    }
    List<Path> fresh;
    try (var stream = Files.list(jstgOut)) {
      fresh =
          stream
              .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
              .sorted()
              .toList();
    }
    check("frontend " + run.getFileName() + " " + opt + " writes JSTG", !fresh.isEmpty(),
        "jstg=" + jstgOut);
    return fresh.isEmpty() ? null : fresh;
  }

  static Path buildProgram(
      List<Path> base, List<Path> fresh, Map<String, byte[]> bootEntries, Path run, String name)
      throws Exception {
    List<Path> docs = new ArrayList<>(base);
    docs.addAll(fresh);
    Map<String, byte[]> entries;
    try {
      entries = Main.compile(docs);
    } catch (Exception e) {
      check("compiler " + name + " compiles", false, String.valueOf(e));
      return null;
    }
    check("compiler " + name + " compiles", true, "");
    for (String key : entries.keySet()) {
      if (key.startsWith("hs/main/") && key.endsWith(".link.json")) {
        checkNoRefusals(name + " " + key, entries, key);
      }
    }
    Map<String, byte[]> merged = new LinkedHashMap<>(bootEntries);
    merged.putAll(entries);
    Path program = run.resolve(name + ".jar");
    Main.writeJar(program, merged);
    return program;
  }

  static void qualBco(
      Path root, Path work, Path frontend, List<Path> base, Map<String, byte[]> bootEntries,
      Path rtsJar, Path posiLib, String opt) throws Exception {
    Path run = work.resolve("bco-" + opt.substring(1));
    Files.createDirectories(run);
    Path srcDir = run.resolve("src");
    Files.createDirectories(srcDir);
    copyFixture(root.resolve("tests/primops/fixtures/bco0/Bco0Entry.hs"), srcDir);
    Files.copy(root.resolve("tests/primops/fixtures/bco0/Bco0Main.hs"), srcDir.resolve("Main.hs"));
    List<Path> sources =
        List.of(srcDir.resolve("Bco0Entry.hs"), srcDir.resolve("Main.hs"));
    List<Path> fresh = frontendCompile(frontend, opt, sources, run);
    if (fresh == null) {
      return;
    }
    Path program = buildProgram(base, fresh, bootEntries, run, "bco " + opt);
    if (program == null) {
      return;
    }
    expectEntry("bco entry 0 " + opt, program, "Bco0Entry.entry", "0", "42\n", rtsJar, run);
    expectEntry("bco entry 1 " + opt, program, "Bco0Entry.entry", "1", "42\n", rtsJar, run);
    expectEntry("bco probe 0 " + opt, program, "Bco0Entry.probeEntry", "0", "84\n", rtsJar, run);
    expectEntry("bco probe 1 " + opt, program, "Bco0Entry.probeEntry", "1", "1\n", rtsJar, run);
    expectIo("bco Main " + opt, program, "0 42\n1 42\n", rtsJar, posiLib, run);
  }

  static void qualApStack(
      Path root, Path work, Path frontend, List<Path> base, Map<String, byte[]> bootEntries,
      Path rtsJar, String opt) throws Exception {
    Path run = work.resolve("apstack-" + opt.substring(1));
    Files.createDirectories(run);
    Path srcDir = run.resolve("src");
    Files.createDirectories(srcDir);
    copyFixture(root.resolve("tests/primops/fixtures/apstack-val/Entry.hs"), srcDir);
    List<Path> sources = List.of(srcDir.resolve("Entry.hs"));
    List<Path> fresh = frontendCompile(frontend, opt, sources, run);
    if (fresh == null) {
      return;
    }
    Path program = buildProgram(base, fresh, bootEntries, run, "apstack " + opt);
    if (program == null) {
      return;
    }
    for (int i = 0; i < 12; i++) {
      expectEntry("apstack flag " + i + " " + opt, program, "Entry.flagEntry",
          String.valueOf(i), "0\n", rtsJar, run);
    }
    String[] wants = {"41\n", "22\n", "49\n"};
    for (int i = 0; i < 3; i++) {
      expectEntry("apstack value " + i + " " + opt, program, "Entry.valueEntry",
          String.valueOf(i), wants[i], rtsJar, run);
    }
  }

  static void qualCompact(
      Path root, Path work, Path frontend, List<Path> base, Map<String, byte[]> bootEntries,
      Path rtsJar, String opt) throws Exception {
    Path run = work.resolve("compact-" + opt.substring(1));
    Files.createDirectories(run);
    Path srcDir = run.resolve("src");
    Files.createDirectories(srcDir);
    copyFixture(root.resolve("tests/primops/fixtures/compact-region/CompactRegionEntry.hs"), srcDir);
    List<Path> sources = List.of(srcDir.resolve("CompactRegionEntry.hs"));
    List<Path> fresh = frontendCompile(frontend, opt, sources, run);
    if (fresh == null) {
      return;
    }
    Path program = buildProgram(base, fresh, bootEntries, run, "compact " + opt);
    if (program == null) {
      return;
    }
    String[] wants = {"4096\n", "8192\n", "12288\n", "134221824\n", "4096\n", "8192\n", "8192\n",
        "12288\n", "1032192\n", "1036288\n", "1040384\n", "4096\n"};
    for (int i = 0; i < wants.length; i++) {
      expectEntry("compact entry " + i + " " + opt, program, "CompactRegionEntry.entry",
          String.valueOf(i), wants[i], rtsJar, run);
    }
  }

  static void qualHeapClosure(
      Path root, Path work, Path frontend, List<Path> base, Map<String, byte[]> bootEntries,
      Path rtsJar, String opt) throws Exception {
    Path run = work.resolve("heapclosure-" + opt.substring(1));
    Files.createDirectories(run);
    Path srcDir = run.resolve("src");
    Files.createDirectories(srcDir);
    copyFixture(
        root.resolve("tests/primops/fixtures/heapclosure/HeapClosureScalarEntry.hs"), srcDir);
    List<Path> sources = List.of(srcDir.resolve("HeapClosureScalarEntry.hs"));
    List<Path> fresh = frontendCompile(frontend, opt, sources, run);
    if (fresh == null) {
      return;
    }
    Path program = buildProgram(base, fresh, bootEntries, run, "heapclosure " + opt);
    if (program == null) {
      return;
    }
    String[] entryWants = {"11\n", "108\n", "26\n"};
    for (int i = 0; i < 3; i++) {
      expectEntry("heapclosure entry " + i + " " + opt, program, "HeapClosureScalarEntry.entry",
          String.valueOf(i), entryWants[i], rtsJar, run);
    }
    String[] sizeWants = {"4\n", "2\n", "3\n"};
    for (int i = 0; i < 3; i++) {
      expectEntry("heapclosure size " + i + " " + opt, program, "HeapClosureScalarEntry.sizeEntry",
          String.valueOf(i), sizeWants[i], rtsJar, run);
    }
  }

  static void qualAnnotateStack(
      Path root, Path work, Path frontend, List<Path> base, Map<String, byte[]> bootEntries,
      Path rtsJar, Path posiLib, String opt) throws Exception {
    Path run = work.resolve("annotatestack-" + opt.substring(1));
    Files.createDirectories(run);
    Path srcDir = run.resolve("src");
    Files.createDirectories(srcDir);
    copyFixture(root.resolve("tests/primops/fixtures/annotatestack/AnnotateStackEntry.hs"), srcDir);
    Files.copy(root.resolve("tests/primops/fixtures/annotatestack/AnnotateStackNativeMain.hs"),
        srcDir.resolve("Main.hs"));
    List<Path> sources =
        List.of(srcDir.resolve("AnnotateStackEntry.hs"), srcDir.resolve("Main.hs"));
    List<Path> fresh = frontendCompile(frontend, opt, sources, run);
    if (fresh == null) {
      return;
    }
    Path program = buildProgram(base, fresh, bootEntries, run, "annotatestack " + opt);
    if (program == null) {
      return;
    }
    expectIo("annotatestack Main " + opt, program,
        "plain 42\nnested 42\nword 9\ncaught 1103\n", rtsJar, posiLib, run);
  }

  static final String UNPACK_QUAL_SOURCE =
      "-- SPDX-License-Identifier: Apache-2.0\n"
          + "{-# LANGUAGE MagicHash #-}\n"
          + "{-# LANGUAGE UnboxedTuples #-}\n"
          + "module Main where\n"
          + "\n"
          + "import GHC.Exts\n"
          + "import GHC.Prim\n"
          + "import GHC.Magic (dataToTag#)\n"
          + "import GHC.IO (IO(..))\n"
          + "import Foreign.Ptr (Ptr(..))\n"
          + "import Data.Word (Word(..), Word8, Word64)\n"
          + "import Data.IORef (newIORef, readIORef)\n"
          + "import UnpackClosureSlice (P(..), S1(..), S2(..), mkP, mkS1, mkS2)\n"
          + "\n"
          + "foreign import ccall unsafe \"malloc\" c_malloc :: Word64 -> IO (Ptr Word8)\n"
          + "foreign import ccall unsafe \"free\" c_free :: Ptr Word8 -> IO ()\n"
          + "\n"
          + "w64 :: ByteArray# -> Int# -> Word\n"
          + "w64 ba i = W# (word64ToWord# (indexWord64Array# ba i))\n"
          + "\n"
          + "assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()\n"
          + "assertEq label want got = if want == got then pure () else error \"assert failed\"\n"
          + "\n"
          + "{-# NOINLINE checkP #-}\n"
          + "checkP :: P -> IO ()\n"
          + "checkP p = case p of\n"
          + "  P _ _ _ -> case unpackClosure# p of\n"
          + "    (# _, dat, ptrs #) ->\n"
          + "      let nb = I# (sizeofByteArray# dat)\n"
          + "          np = I# (sizeofArray# ptrs)\n"
          + "          tag = I# (dataToTag# p)\n"
          + "          v1 = w64 dat 1#\n"
          + "          v2 = w64 dat 2#\n"
          + "          v3 = w64 dat 3#\n"
          + "          e1 = W# (int2Word# (-77#))\n"
          + "          e2 = (99 :: Word)\n"
          + "          e3 = W# (word64ToWord# (castDoubleToWord64# 3.5##))\n"
          + "      in do\n"
          + "        assertEq \"P bytes\" 32 nb\n"
          + "        assertEq \"P ptrs\" 0 np\n"
          + "        assertEq \"P w1\" e1 v1\n"
          + "        assertEq \"P w2\" e2 v2\n"
          + "        assertEq \"P w3\" e3 v3\n"
          + "        assertEq \"P tag\" 0 tag\n"
          + "\n"
          + "{-# NOINLINE checkS1 #-}\n"
          + "checkS1 :: S1 -> IO ()\n"
          + "checkS1 s = case s of\n"
          + "  S1 _ -> case unpackClosure# s of\n"
          + "    (# _, dat, ptrs #) ->\n"
          + "      let nb = I# (sizeofByteArray# dat)\n"
          + "          np = I# (sizeofArray# ptrs)\n"
          + "          tag = I# (dataToTag# s)\n"
          + "          v1 = w64 dat 1#\n"
          + "      in do\n"
          + "        assertEq \"S1 bytes\" 16 nb\n"
          + "        assertEq \"S1 ptrs\" 0 np\n"
          + "        assertEq \"S1 w1\" 42 v1\n"
          + "        assertEq \"S1 tag\" 0 tag\n"
          + "\n"
          + "{-# NOINLINE checkS2 #-}\n"
          + "checkS2 :: S2 -> IO ()\n"
          + "checkS2 s = case s of\n"
          + "  S2 _ _ -> case unpackClosure# s of\n"
          + "    (# _, dat, ptrs #) ->\n"
          + "      let nb = I# (sizeofByteArray# dat)\n"
          + "          np = I# (sizeofArray# ptrs)\n"
          + "          tag = I# (dataToTag# s)\n"
          + "          v1 = w64 dat 1#\n"
          + "          v2 = w64 dat 2#\n"
          + "          e2 = W# (word64ToWord# (castDoubleToWord64# 1.5##))\n"
          + "      in do\n"
          + "        assertEq \"S2 bytes\" 24 nb\n"
          + "        assertEq \"S2 ptrs\" 0 np\n"
          + "        assertEq \"S2 w1\" 7 v1\n"
          + "        assertEq \"S2 w2\" e2 v2\n"
          + "        assertEq \"S2 tag\" 0 tag\n"
          + "\n"
          + "{-# NOINLINE checkWhere #-}\n"
          + "checkWhere :: a -> Word -> IO ()\n"
          + "checkWhere x wantDesc = do\n"
          + "  ptr@(Ptr buf#) <- c_malloc 72\n"
          + "  hit <- IO $ \\s0 -> case whereFrom# x buf# s0 of\n"
          + "    (# s1, ok #) -> (# s1, I# ok #)\n"
          + "  desc <- IO $ \\s0 -> case indexWord32OffAddr# buf# 4# of\n"
          + "    w -> (# s0, W# (word32ToWord# w) #)\n"
          + "  c_free ptr\n"
          + "  assertEq \"whereFrom hit\" 1 hit\n"
          + "  assertEq \"whereFrom desc\" wantDesc desc\n"
          + "\n"
          + "main :: IO ()\n"
          + "main = do\n"
          + "  ref <- newIORef (0 :: Int)\n"
          + "  t <- readIORef ref\n"
          + "  let p = mkP (-77 + t) (fromIntegral (99 + t)) (3.5 + fromIntegral t)\n"
          + "      s1 = mkS1 (42 + t)\n"
          + "      s2 = mkS2 (fromIntegral (7 + t)) (1.5 + fromIntegral t)\n"
          + "  checkP p\n"
          + "  putStrLn \"unpack P ok bytes=32 ptrs=0 tag=0\"\n"
          + "  checkS1 s1\n"
          + "  putStrLn \"unpack S1 ok bytes=16 ptrs=0 tag=0\"\n"
          + "  checkS2 s2\n"
          + "  putStrLn \"unpack S2 ok bytes=24 ptrs=0 tag=0\"\n"
          + "  case p of P i w d -> checkWhere (P i w d) 7\n"
          + "  putStrLn \"wherefrom P ok hit=1 desc=7\"\n"
          + "  case s1 of S1 i -> checkWhere (S1 i) 3\n"
          + "  putStrLn \"wherefrom S1 ok hit=1 desc=3\"\n"
          + "  case s2 of S2 w d -> checkWhere (S2 w d) 6\n"
          + "  putStrLn \"wherefrom S2 ok hit=1 desc=6\"\n"
          + "  putStrLn \"UNPACK-QUAL ok\"\n";

  static final String UNPACK_QUAL_EXPECT =
      "unpack P ok bytes=32 ptrs=0 tag=0\n"
          + "unpack S1 ok bytes=16 ptrs=0 tag=0\n"
          + "unpack S2 ok bytes=24 ptrs=0 tag=0\n"
          + "wherefrom P ok hit=1 desc=7\n"
          + "wherefrom S1 ok hit=1 desc=3\n"
          + "wherefrom S2 ok hit=1 desc=6\n"
          + "UNPACK-QUAL ok\n";

  static void qualUnpackWhereFrom(
      Path root, Path work, Path frontend, List<Path> base, Map<String, byte[]> bootEntries,
      Path rtsJar, Path posiLib, String opt) throws Exception {
    Path run = work.resolve("unpack-" + opt.substring(1));
    Files.createDirectories(run);
    Path srcDir = run.resolve("src");
    Files.createDirectories(srcDir);
    copyFixture(root.resolve("tests/primops/fixtures/unpackclosure/UnpackClosureSlice.hs"), srcDir);
    Files.writeString(srcDir.resolve("UnpackAndWhereFromQual.hs"), UNPACK_QUAL_SOURCE,
        StandardCharsets.UTF_8);
    List<Path> sources = List.of(
        srcDir.resolve("UnpackClosureSlice.hs"), srcDir.resolve("UnpackAndWhereFromQual.hs"));
    List<Path> fresh = frontendCompile(frontend, opt, sources, run);
    if (fresh == null) {
      return;
    }
    Path program = buildProgram(base, fresh, bootEntries, run, "unpack " + opt);
    if (program == null) {
      return;
    }
    expectIo("unpack Main " + opt, program, UNPACK_QUAL_EXPECT, rtsJar, posiLib, run);
  }

  /** Runs the family legs, then all six Haskell corpora at both levels. */
  public static void main(String[] args) {
    FAILURES.clear();
    try {
      BcoFamilyCheck.main(new String[0]);
      BcoFamilyCheck.main(new String[] {"registered"});
      AllocationCounterFamilyCheck.main(new String[] {"registered"});
      UnpackClosureEmitCheck.main(new String[0]);
      UnpackClosureEmitCheck.main(new String[] {"registered"});
      Path work = Files.createTempDirectory("bco-reflection-qual-").toAbsolutePath();
      Path root = repoRoot();
      if (root == null) {
        check("repo root resolves", false, "no ancestor carries bco0 fixtures + Makefile");
      } else {
        Path frontend = resolveFrontend(root);
        check("toolchain frontend present", frontend != null && Files.isRegularFile(frontend),
            "frontend=" + frontend);
        Path docsDir = resolveBootClosureRoot(root);
        check("toolchain boot closure present", docsDir != null && Files.isDirectory(docsDir),
            "docsDir=" + docsDir);
        Path bootJar =
            firstPresent(
                root.resolve(".build/boot-archive/boot-archive.jar"),
                Path.of(INSTALL_PREFIX + "/share/ghc-jvm/boot-archive.jar"));
        check("toolchain boot jar present", bootJar != null && Files.isRegularFile(bootJar),
            "bootJar=" + bootJar);
        Path rtsClasses = root.resolve(".build/jvm/rts");
        Path rtsJar = Files.isDirectory(rtsClasses)
            ? rtsClasses
            : root.resolve(".build/jvm/ghc-jvm-rts.jar");
        check("rts classpath present", Files.exists(rtsJar), String.valueOf(rtsJar));
        Path prefixGuess = bootJar == null ? null : bootJar.getParent();
        if (prefixGuess != null && prefixGuess.getParent() != null
            && prefixGuess.getParent().getParent() != null) {
          prefixGuess = prefixGuess.getParent().getParent();
        }
        Path posiLib =
            firstPresent(
                // In-tree fast-build output sits beside the boot jar.
                bootJar == null ? null
                    : bootJar.getParent().resolve("native/native/darwin64/libposixsignal.dylib"),
                prefixGuess == null ? null
                    : prefixGuess.resolve("libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"),
                Path.of(INSTALL_PREFIX + "/libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"));
        check("native signal lib present", posiLib != null, "posiLib=" + posiLib);
        if (frontend != null && docsDir != null && bootJar != null
            && Files.exists(rtsJar) && posiLib != null) {
          List<Path> base = baseDocs(docsDir);
          Map<String, byte[]> bootEntries = readJar(bootJar);
          for (String opt : List.of("-O0", "-O1")) {
            qualBco(root, work, frontend, base, bootEntries, rtsJar, posiLib, opt);
            qualApStack(root, work, frontend, base, bootEntries, rtsJar, opt);
            qualCompact(root, work, frontend, base, bootEntries, rtsJar, opt);
            qualHeapClosure(root, work, frontend, base, bootEntries, rtsJar, opt);
            qualAnnotateStack(root, work, frontend, base, bootEntries, rtsJar, posiLib, opt);
            qualUnpackWhereFrom(root, work, frontend, base, bootEntries, rtsJar, posiLib, opt);
          }
        }
      }
    } catch (Throwable e) {
      check("check runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("BcoAndReflectionQualCheck: all checks passed");
    } else {
      System.out.println("BcoAndReflectionQualCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
