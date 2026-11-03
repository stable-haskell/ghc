// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import ghcjvm.rts.UnitPaths;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Phase 24 genuine multi-unit package qualification (Goals 0016 and 0026).
 *
 * <p>At both {@code -O0} and {@code -O1}, through the bound frontend,
 * {@link Main#compile}, {@code boot-archive.jar}, and
 * {@code ghcjvm.rts.Main}:
 *
 * <ol>
 *   <li>A genuine 3-unit pure multi-package DAG ({@code pkg-core-0.1.0.0}
 *   provides {@code PkgCore.Types}, {@code pkg-algo-0.1.0.0} provides
 *   {@code PkgAlgo.Compute}, {@code main} provides {@code Main}). Each unit
 *   is frontend-compiled in its own invocation with its own
 *   {@code -this-unit-id}; downstream units see upstream units as installed
 *   packages through a fresh {@code ghc-pkg} package database
 *   ({@code -package-db} plus {@code -package-id}), recached with the pinned
 *   GHC 9.14 oracle's own {@code ghc-pkg}. Each invocation natively writes
 *   only its own module document, and cross-unit references in the
 *   downstream documents name the owning unit (single-home-unit
 *   re-emission is gone: no post-hoc unit relocation, no import-hash
 *   pinning). The untouched documents plus the base docs go to
 *   {@link Main#compile}, which must emit per-unit classes with zero refused
 *   bindings in their {@code .link.json} manifests. The merged program runs
 *   {@code Main.main} to the exact expected output, which must equal both
 *   the genuine native GHC 9.14 oracle stdout and {@code DAG_EXPECT}.
 *   A second {@code Main.compile} over the same documents must be
 *   byte-identical entry for entry.</li>
 *   <li>Interface invalidation using only untouched frontend documents
 *   (zero JSON editing): (b1) an intra-unit stale interface refused by
 *   {@link Main#agree} naming the module, and (b2) a cross-unit stale
 *   constructor ABI refused by {@code Admission.Check#agree} naming the
 *   binding, the constructor, and both units.</li>
 *   <li>An {@code hs-boot} mutual-recursion package ({@code MutualA} /
 *   {@code MutualB} via {@code MutualA.hs-boot}) compiled at both levels
 *   and run to exact stdout, which must equal both the genuine native GHC
 *   9.14 oracle stdout and {@code MUTUAL_EXPECT}.</li>
 * </ol>
 *
 * <p>The oracle is the pinned GHC 9.14 tree itself: its root is resolved
 * dynamically by scanning the frontend binary bytes for
 * {@code /nix/store/[A-Za-z0-9._-]+-ghc-jvm-native-oracle-9.14} with
 * fallback to the pinned fallback path below. Its
 * {@code e4-host-ghc/bin/ghc-pkg} backs {@code recache}, and its
 * {@code bin/ghc} (with {@code PATH} prepended by the directory in
 * {@code .build/boot-archive/frontend-tools-path.txt} when present) runs
 * the genuine native differential oracle.
 *
 * <p>Versioned unit identifiers such as {@code pkg-core-0.1.0.0} contain
 * dots, which are illegal in single JVM internal class-path segments, so the
 * toolchain encodes dots in units as {@code zi} ({@link UnitPaths}):
 * {@code pkg-core-0.1.0.0} emits under
 * {@code hs/pkg-core-0zi1zi0zi0/...}. The assertions below name the
 * encoded paths; the task's {@code hs/pkg-core-0.1.0.0/...} shorthand
 * denotes the same per-unit classes before encoding.
 *
 * <p>Exits nonzero on any failure.
 */
public final class MultiUnitPackageQualCheck {
  private MultiUnitPackageQualCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok multi-unit-package-qual: " + name);
    } else {
      System.out.println("FAIL multi-unit-package-qual: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static final String INSTALL_PREFIX =
      "/private/tmp/jvm-ghc-install-0029-literal-caf-current-09dcd63";

  /** Pinned fallback oracle root when the frontend bytes carry no path. */
  static final String ORACLE_FALLBACK =
      "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14";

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
              MultiUnitPackageQualCheck.class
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

  /** Pinned GHC 9.14 oracle handles: its ghc, its ghc-pkg, PATH prepend. */
  static final class Oracle {
    final String root;
    final Path ghc;
    final Path ghcPkg;
    final String toolsDir;

    Oracle(String root, Path ghc, Path ghcPkg, String toolsDir) {
      this.root = root;
      this.ghc = ghc;
      this.ghcPkg = ghcPkg;
      this.toolsDir = toolsDir;
    }
  }

  /**
   * Resolve the oracle root dynamically by scanning the frontend binary
   * bytes for {@code /nix/store/[A-Za-z0-9._-]+-ghc-jvm-native-oracle-9.14},
   * falling back to {@link #ORACLE_FALLBACK}.
   */
  static Oracle resolveOracle(Path frontend, Path root) {
    String found = null;
    try {
      byte[] bytes = Files.readAllBytes(frontend);
      String text = new String(bytes, StandardCharsets.ISO_8859_1);
      Matcher m =
          Pattern.compile("/nix/store/[A-Za-z0-9._-]+-ghc-jvm-native-oracle-9\\.14")
              .matcher(text);
      if (m.find()) {
        found = m.group(0);
      }
    } catch (Exception e) {
      check("oracle scan frontend bytes", false, String.valueOf(e));
    }
    String oracleRoot = found != null ? found : ORACLE_FALLBACK;
    check("oracle root resolves", Files.isDirectory(Path.of(oracleRoot)), oracleRoot);
    Path ghc = Path.of(oracleRoot + "/bin/ghc");
    Path ghcPkg = Path.of(oracleRoot + "/e4-host-ghc/bin/ghc-pkg");
    check("oracle ghc present", Files.isRegularFile(ghc), ghc.toString());
    check("oracle ghc-pkg present", Files.isRegularFile(ghcPkg), ghcPkg.toString());
    String toolsDir = null;
    Path toolsFile = root.resolve(".build/boot-archive/frontend-tools-path.txt");
    if (Files.isRegularFile(toolsFile)) {
      try {
        for (String line : Files.readAllLines(toolsFile, StandardCharsets.UTF_8)) {
          String trimmed = line.trim();
          if (!trimmed.isEmpty()) {
            toolsDir = trimmed;
            break;
          }
        }
      } catch (Exception e) {
        check("oracle tools path reads", false, String.valueOf(e));
      }
      check("oracle tools path present", toolsDir != null, String.valueOf(toolsFile));
    }
    return new Oracle(oracleRoot, ghc, ghcPkg, toolsDir);
  }

  // ---------------------------------------------------------------- sources

  static final String CORE_TYPES_SOURCE =
      "module PkgCore.Types where\n"
          + "\n"
          + "data Tree a = Leaf a | Branch (Tree a) (Tree a)\n"
          + "\n"
          + "data Metric = Metric !Int !Int\n"
          + "\n"
          + "class Measurable a where\n"
          + "  measure :: a -> Metric\n"
          + "\n"
          + "instance Measurable Int where\n"
          + "  measure x = Metric x (x * 2)\n"
          + "\n"
          + "instance Measurable a => Measurable (Tree a) where\n"
          + "  measure (Leaf x) = measure x\n"
          + "  measure (Branch l r) =\n"
          + "    let Metric a b = measure l\n"
          + "        Metric c d = measure r\n"
          + "    in Metric (a + c) (b + d + 1)\n"
          + "\n"
          + "defaultBias :: Int\n"
          + "defaultBias = sum [1..10]\n";

  /** Modified PkgCore.Types v2: new export plus a changed binding. */
  static final String CORE_TYPES_V2_SOURCE =
      "module PkgCore.Types where\n"
          + "\n"
          + "data Tree a = Leaf a | Branch (Tree a) (Tree a)\n"
          + "\n"
          + "data Metric = Metric !Int !Int\n"
          + "\n"
          + "class Measurable a where\n"
          + "  measure :: a -> Metric\n"
          + "\n"
          + "instance Measurable Int where\n"
          + "  measure x = Metric x (x * 2)\n"
          + "\n"
          + "instance Measurable a => Measurable (Tree a) where\n"
          + "  measure (Leaf x) = measure x\n"
          + "  measure (Branch l r) =\n"
          + "    let Metric a b = measure l\n"
          + "        Metric c d = measure r\n"
          + "    in Metric (a + c) (b + d + 1)\n"
          + "\n"
          + "defaultBias :: Int\n"
          + "defaultBias = sum [1..11]\n"
          + "\n"
          + "extraExport :: Int\n"
          + "extraExport = 999\n";

  /** Modified PkgCore.Types v3: Metric gains a third strict field. */
  static final String CORE_TYPES_V3_SOURCE =
      "module PkgCore.Types where\n"
          + "\n"
          + "data Tree a = Leaf a | Branch (Tree a) (Tree a)\n"
          + "\n"
          + "data Metric = Metric !Int !Int !Int\n"
          + "\n"
          + "class Measurable a where\n"
          + "  measure :: a -> Metric\n"
          + "\n"
          + "instance Measurable Int where\n"
          + "  measure x = Metric x (x * 2) 0\n"
          + "\n"
          + "instance Measurable a => Measurable (Tree a) where\n"
          + "  measure (Leaf x) = measure x\n"
          + "  measure (Branch l r) =\n"
          + "    let Metric a b c = measure l\n"
          + "        Metric d e f = measure r\n"
          + "    in Metric (a + d) (b + e + 1) (c + f)\n"
          + "\n"
          + "defaultBias :: Int\n"
          + "defaultBias = sum [1..10]\n";

  static final String ALGO_COMPUTE_SOURCE =
      "module PkgAlgo.Compute where\n"
          + "\n"
          + "import PkgCore.Types (Tree(..), Metric(..), Measurable(..), defaultBias)\n"
          + "\n"
          + "treeScore :: Measurable a => Tree a -> Int\n"
          + "treeScore (Leaf x) =\n"
          + "  let Metric s n = measure x\n"
          + "  in s + n + defaultBias\n"
          + "treeScore (Branch l r) = treeScore l + treeScore r\n"
          + "\n"
          + "mirrorTree :: Tree a -> Tree a\n"
          + "mirrorTree (Leaf x) = Leaf x\n"
          + "mirrorTree (Branch l r) = Branch (mirrorTree r) (mirrorTree l)\n";

  static final String DAG_MAIN_SOURCE =
      "module Main where\n"
          + "\n"
          + "import PkgCore.Types (Tree(..), defaultBias)\n"
          + "import PkgAlgo.Compute (treeScore, mirrorTree)\n"
          + "\n"
          + "main :: IO ()\n"
          + "main = do\n"
          + "  let t = Branch (Leaf (1 :: Int)) (Branch (Leaf 2) (Leaf 3))\n"
          + "  putStrLn (\"score=\" ++ show (treeScore (mirrorTree t)))\n"
          + "  putStrLn (\"bias=\" ++ show defaultBias)\n";

  /** Native-differential expected output: score=183, bias=55. */
  static final String DAG_EXPECT = "score=183\nbias=55\n";

  static final String CORE_EXTRA_SOURCE =
      "module PkgCore.Extra where\n"
          + "\n"
          + "import PkgCore.Types (defaultBias)\n"
          + "\n"
          + "extraBias :: Int\n"
          + "extraBias = defaultBias + 1\n";

  static final String MUTUAL_A_BOOT_SOURCE =
      "module MutualA where\n"
          + "isEvenMutual :: Int -> Bool\n"
          + "collatzSteps :: Int -> Int\n";

  static final String MUTUAL_B_SOURCE =
      "module MutualB where\n"
          + "import {-# SOURCE #-} MutualA (isEvenMutual, collatzSteps)\n"
          + "isOddMutual :: Int -> Bool\n"
          + "isOddMutual n = not (isEvenMutual n)\n"
          + "collatzNext :: Int -> Int\n"
          + "collatzNext n = if isOddMutual n then 3 * n + 1 else n `div` 2\n"
          + "bounceSteps :: Int -> Int\n"
          + "bounceSteps n = if n <= 1 then 0 else 1 + collatzSteps (collatzNext n)\n";

  static final String MUTUAL_A_SOURCE =
      "module MutualA where\n"
          + "import MutualB (isOddMutual, bounceSteps)\n"
          + "isEvenMutual :: Int -> Bool\n"
          + "isEvenMutual n = if n == 0 then True else isOddMutual (n - 1)\n"
          + "collatzSteps :: Int -> Int\n"
          + "collatzSteps n = if n <= 1 then 0 else bounceSteps n\n";

  static final String MUTUAL_MAIN_SOURCE =
      "module Main where\n"
          + "import MutualA (isEvenMutual, collatzSteps)\n"
          + "import MutualB (isOddMutual, collatzNext)\n"
          + "main :: IO ()\n"
          + "main = do\n"
          + "  putStrLn (\"even10=\" ++ show (isEvenMutual 10))\n"
          + "  putStrLn (\"odd10=\" ++ show (isOddMutual 10))\n"
          + "  putStrLn (\"collatz7=\" ++ show (collatzSteps 7))\n"
          + "  putStrLn (\"next7=\" ++ show (collatzNext 7))\n";

  /** Native-differential expected output. */
  static final String MUTUAL_EXPECT = "even10=True\nodd10=False\ncollatz7=16\nnext7=22\n";

  // Owning units for the DAG documents.
  static final String CORE_UNIT = "pkg-core-0.1.0.0";
  static final String ALGO_UNIT = "pkg-algo-0.1.0.0";
  static final String MAIN_UNIT = "main";

  static String encodedClass(String unit, String module) {
    return UnitPaths.modulePrefix(unit, module);
  }

  // ---------------------------------------------------------------- helpers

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
            "multi-unit-qual-stdout-drain");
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
            "multi-unit-qual-stderr-drain");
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

  /**
   * Run a native oracle process with {@code PATH} prepended by the frontend
   * tools directory (the oracle GHC driver needs its toolchain on
   * {@code PATH}).
   */
  static ProcResult runNative(
      List<String> argv, Path cwd, Path home, String toolsDir, long timeoutSeconds)
      throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.directory(cwd.toFile());
    Map<String, String> env = pb.environment();
    env.put("HOME", home.toString());
    env.put("TMPDIR", home.toString());
    if (toolsDir != null) {
      String path = env.get("PATH");
      env.put("PATH", toolsDir + (path == null || path.isEmpty() ? "" : ":" + path));
    }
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
            "multi-unit-qual-native-stdout-drain");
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
            "multi-unit-qual-native-stderr-drain");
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

  /** Run an {@code --io --profile native Main.main} program. */
  static ProcResult runIoMain(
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

  /** Run the program and assert stdout equals both the oracle and expected outputs. */
  static void expectIoBoth(
      String tag, Path program, String nativeOut, String want,
      Path rtsJar, Path posiLib, Path work) throws Exception {
    ProcResult r = runIoMain(program, rtsJar, posiLib, work);
    check(tag + " exits 0", r.exit == 0, "exit=" + r.exit + " stderr=" + lastLines(r.stderr, 8));
    check(tag + " prints expected", want.equals(r.stdout),
        "stdout=" + r.stdout + " stderr=" + lastLines(r.stderr, 8));
    check(tag + " matches native oracle", nativeOut.equals(r.stdout),
        "jvm=" + r.stdout + " native=" + nativeOut);
  }

  /** Compile and run one program with the native oracle GHC; return stdout. */
  static String runNativeOracle(
      String tag, Oracle oracle, List<String> ghcArgs, Path run) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add(oracle.ghc.toString());
    argv.addAll(ghcArgs);
    ProcResult compile = runNative(argv, run, run, oracle.toolsDir, 600);
    check(tag + " native ghc exits 0", compile.exit == 0,
        "exit=" + compile.exit + " stderr=" + lastLines(compile.stderr, 12));
    if (compile.exit != 0) {
      return null;
    }
    String prog = null;
    for (int i = 0; i + 1 < argv.size(); i++) {
      if (argv.get(i).equals("-o")) {
        prog = argv.get(i + 1);
      }
    }
    check(tag + " native program path known", prog != null, String.valueOf(argv));
    if (prog == null) {
      return null;
    }
    ProcResult ran = runNative(List.of(prog), run, run, oracle.toolsDir, 300);
    check(tag + " native program exits 0", ran.exit == 0,
        "exit=" + ran.exit + " stderr=" + lastLines(ran.stderr, 8));
    if (ran.exit != 0) {
      return null;
    }
    return ran.stdout;
  }

  static void checkNoRefusals(String tag, Map<String, byte[]> entries, String key) {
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

  /**
   * Frontend-compile units. {@code ghcFlags} are passed through to GHC
   * (optimisation, {@code -this-unit-id}, {@code -package-db},
   * {@code -package-id}); {@code sources} are the compiled sources, and the
   * documents land in {@code jstgOut} with GHC artifacts in {@code ghcOut}.
   */
  static List<Path> frontendCompile(
      Path frontend, List<String> ghcFlags, List<Path> sources,
      Path jstgOut, Path ghcOut, Path run, String tag) throws Exception {
    Files.createDirectories(jstgOut);
    Files.createDirectories(ghcOut);
    List<String> feArgs = new ArrayList<>();
    feArgs.add(frontend.toString());
    feArgs.add("--jstg-out");
    feArgs.add(jstgOut.toString());
    feArgs.addAll(ghcFlags);
    feArgs.add("-no-link");
    feArgs.add("-outputdir");
    feArgs.add(ghcOut.toString());
    for (Path s : sources) {
      feArgs.add(s.toString());
    }
    ProcResult fe = runProcess(feArgs, run, run, 600);
    check("frontend " + tag + " exits 0", fe.exit == 0,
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
    check("frontend " + tag + " writes JSTG", !fresh.isEmpty(), "jstg=" + jstgOut);
    return fresh.isEmpty() ? null : fresh;
  }

  /** Select one module document by JSTG file name. */
  static Path selectDoc(List<Path> fresh, String fileName, String tag) {
    for (Path p : fresh) {
      if (p.getFileName().toString().equals(fileName)) {
        return p;
      }
    }
    check(tag + " selects " + fileName, false, "fresh=" + fresh);
    return null;
  }

  /** The unit a JSTG document was compiled under (module.unit). */
  static String docUnit(Path doc) throws Exception {
    Object parsed = Json.parse(Files.readAllBytes(doc));
    Map<String, Object> map = Json.obj(parsed, "doc unit");
    Map<String, Object> module = Json.obj(map.get("module"), "doc unit module");
    return Json.str(module.get("unit"), "doc unit value");
  }

  /** Write one installed-package .conf into the package database directory. */
  static void writePkgConf(
      Path pkgdb, String fileName, String name, String version, String id,
      String modules, Path importDirs, String depends) throws Exception {
    String conf =
        "name: " + name + "\n"
            + "version: " + version + "\n"
            + "id: " + id + "\n"
            + "key: " + id + "\n"
            + "exposed: True\n"
            + "exposed-modules: " + modules + "\n"
            + "import-dirs: " + importDirs + "\n"
            + "depends: " + depends + "\n";
    Files.writeString(pkgdb.resolve(fileName), conf, StandardCharsets.UTF_8);
  }

  /** Recache the package database with the oracle's own ghc-pkg. */
  static boolean recache(Oracle oracle, Path pkgdb, Path run, String tag) throws Exception {
    ProcResult r =
        runProcess(
            List.of(
                oracle.ghcPkg.toString(), "--package-db=" + pkgdb.toString(), "recache"),
            run, run, 300);
    check(tag + " ghc-pkg recache exits 0", r.exit == 0,
        "exit=" + r.exit + " stderr=" + lastLines(r.stderr, 8));
    return r.exit == 0;
  }

  static Map<String, byte[]> compileDocs(List<Path> docs, String tag) {
    try {
      Map<String, byte[]> entries = Main.compile(docs);
      check("compiler " + tag + " compiles", true, "");
      return entries;
    } catch (Exception e) {
      check("compiler " + tag + " compiles", false, String.valueOf(e));
      return null;
    }
  }

  /** Compile the DAG and assert its per-unit classes and manifests. */
  static Map<String, byte[]> buildDagProgram(
      List<Path> base, List<Path> dagDocs, String tag) {
    List<Path> docs = new ArrayList<>(base);
    docs.addAll(dagDocs);
    Map<String, byte[]> entries = compileDocs(docs, "dag " + tag);
    if (entries == null) {
      return null;
    }
    checkNoRefusals(
        "dag " + tag + " PkgCore.Types",
        entries,
        encodedClass(CORE_UNIT, "PkgCore.Types") + ".link.json");
    checkNoRefusals(
        "dag " + tag + " PkgAlgo.Compute",
        entries,
        encodedClass(ALGO_UNIT, "PkgAlgo.Compute") + ".link.json");
    checkNoRefusals(
        "dag " + tag + " Main", entries, encodedClass(MAIN_UNIT, "Main") + ".link.json");
    check("dag " + tag + " emits PkgCore.Types class",
        entries.containsKey(encodedClass(CORE_UNIT, "PkgCore.Types") + ".class"),
        encodedClass(CORE_UNIT, "PkgCore.Types"));
    check("dag " + tag + " emits PkgAlgo.Compute class",
        entries.containsKey(encodedClass(ALGO_UNIT, "PkgAlgo.Compute") + ".class"),
        encodedClass(ALGO_UNIT, "PkgAlgo.Compute"));
    check("dag " + tag + " emits Main class",
        entries.containsKey(encodedClass(MAIN_UNIT, "Main") + ".class"),
        encodedClass(MAIN_UNIT, "Main"));
    return entries;
  }

  static void writeSource(Path path, String content) throws Exception {
    Files.createDirectories(path.getParent());
    Files.writeString(path, content, StandardCharsets.UTF_8);
  }

  /** Assert a JSTG directory natively holds exactly one expected document. */
  static boolean expectSingleDoc(List<Path> fresh, String fileName, String tag) {
    boolean ok =
        fresh != null && fresh.size() == 1
            && fresh.get(0).getFileName().toString().equals(fileName);
    check(tag + " writes only " + fileName, ok, "fresh=" + fresh);
    return ok;
  }

  /** Leg (a): the genuine 3-unit pure multi-package DAG at one level. */
  static List<Path> qualDag(
      Path frontend, Oracle oracle, Path work, List<Path> base,
      Map<String, byte[]> bootEntries, Path rtsJar, Path posiLib, String opt)
      throws Exception {
    String tag = "dag " + opt;
    Path run = work.resolve("dag-" + opt.substring(1));
    Files.createDirectories(run);
    Path coreSrc = run.resolve("core-src/PkgCore/Types.hs");
    Path algoSrc = run.resolve("algo-src/PkgAlgo/Compute.hs");
    Path mainSrc = run.resolve("main-src/Main.hs");
    writeSource(coreSrc, CORE_TYPES_SOURCE);
    writeSource(algoSrc, ALGO_COMPUTE_SOURCE);
    writeSource(mainSrc, DAG_MAIN_SOURCE);
    Path coreSrcRoot = coreSrc.getParent().getParent();
    Path algoSrcRoot = algoSrc.getParent().getParent();
    Path mainSrcRoot = mainSrc.getParent().getParent();

    Path pkgdb = run.resolve("pkg.conf.d");
    Files.createDirectories(pkgdb);

    // Step 1: unit pkg-core-0.1.0.0.
    Path coreJstg = run.resolve("core/jstg");
    Path coreGhcOut = run.resolve("core/ghc");
    List<Path> coreFresh =
        frontendCompile(
            frontend, List.of(opt, "-this-unit-id", CORE_UNIT), List.of(coreSrc),
            coreJstg, coreGhcOut, run, tag + " core");
    if (!expectSingleDoc(coreFresh, "PkgCore.Types.jstg.json", tag + " core")
        || coreFresh == null) {
      return null;
    }
    Path coreDoc = coreFresh.get(0);
    check(tag + " core unit", CORE_UNIT.equals(docUnit(coreDoc)), docUnit(coreDoc));
    writePkgConf(pkgdb, "pkg-core-0.1.0.0.conf", "pkg-core", "0.1.0.0", CORE_UNIT,
        "PkgCore.Types", coreGhcOut, "base-4.22.0.0");
    if (!recache(oracle, pkgdb, run, tag + " core")) {
      return null;
    }

    // Step 2: unit pkg-algo-0.1.0.0 over the installed pkg-core.
    Path algoJstg = run.resolve("algo/jstg");
    Path algoGhcOut = run.resolve("algo/ghc");
    List<Path> algoFresh =
        frontendCompile(
            frontend,
            List.of(opt, "-this-unit-id", ALGO_UNIT,
                "-package-db", pkgdb.toString(), "-package-id", CORE_UNIT),
            List.of(algoSrc), algoJstg, algoGhcOut, run, tag + " algo");
    if (!expectSingleDoc(algoFresh, "PkgAlgo.Compute.jstg.json", tag + " algo")
        || algoFresh == null) {
      return null;
    }
    Path algoDoc = algoFresh.get(0);
    check(tag + " algo unit", ALGO_UNIT.equals(docUnit(algoDoc)), docUnit(algoDoc));
    String algoText = Files.readString(algoDoc, StandardCharsets.UTF_8);
    check(tag + " algo references " + CORE_UNIT, algoText.contains(CORE_UNIT), "no unit ref");
    writePkgConf(pkgdb, "pkg-algo-0.1.0.0.conf", "pkg-algo", "0.1.0.0", ALGO_UNIT,
        "PkgAlgo.Compute", algoGhcOut, "base-4.22.0.0 " + CORE_UNIT);
    if (!recache(oracle, pkgdb, run, tag + " algo")) {
      return null;
    }

    // Step 3: unit main over both installed packages.
    Path mainJstg = run.resolve("main/jstg");
    Path mainGhcOut = run.resolve("main/ghc");
    List<Path> mainFresh =
        frontendCompile(
            frontend,
            List.of(opt, "-package-db", pkgdb.toString(),
                "-package-id", CORE_UNIT, "-package-id", ALGO_UNIT),
            List.of(mainSrc), mainJstg, mainGhcOut, run, tag + " main");
    if (!expectSingleDoc(mainFresh, "Main.jstg.json", tag + " main") || mainFresh == null) {
      return null;
    }
    Path mainDoc = mainFresh.get(0);
    check(tag + " main unit", MAIN_UNIT.equals(docUnit(mainDoc)), docUnit(mainDoc));

    // Step 4: the untouched documents plus base docs compile, run, and rebuild.
    List<Path> dagDocs = List.of(coreDoc, algoDoc, mainDoc);
    Map<String, byte[]> entries = buildDagProgram(base, dagDocs, opt);
    if (entries == null) {
      return null;
    }
    Map<String, byte[]> merged = new LinkedHashMap<>(bootEntries);
    merged.putAll(entries);
    Path program = run.resolve("dag-" + opt.substring(1) + ".jar");
    Main.writeJar(program, merged);

    Path nativeObj = run.resolve("native-obj");
    Files.createDirectories(nativeObj);
    Path nativeProg = run.resolve("native-dag-" + opt.substring(1));
    String nativeOut =
        runNativeOracle(
            "dag " + opt, oracle,
            List.of("--make", opt, mainSrc.toString(), "-i" + coreSrcRoot,
                "-i" + algoSrcRoot, "-i" + mainSrcRoot,
                "-outputdir", nativeObj.toString(), "-o", nativeProg.toString()),
            run);
    if (nativeOut == null) {
      return null;
    }
    check(tag + " native oracle prints expected", DAG_EXPECT.equals(nativeOut),
        "native=" + nativeOut);
    if (!DAG_EXPECT.equals(nativeOut)) {
      return null;
    }
    expectIoBoth("dag Main " + opt, program, nativeOut, DAG_EXPECT, rtsJar, posiLib, run);

    // Deterministic rebuild: the same documents compile byte-identically.
    List<Path> docs = new ArrayList<>(base);
    docs.addAll(dagDocs);
    Map<String, byte[]> again = compileDocs(docs, "dag-rebuild " + opt);
    if (again == null) {
      return null;
    }
    boolean identical = entries.keySet().equals(again.keySet());
    if (identical) {
      for (String key : entries.keySet()) {
        if (!Arrays.equals(entries.get(key), again.get(key))) {
          identical = false;
          break;
        }
      }
    }
    check("dag-rebuild " + opt + " byte-identical",
        identical, "entry-count=" + entries.size() + "/" + again.size());
    return dagDocs;
  }

  /**
   * Leg (b): interface invalidation with untouched frontend documents only.
   *
   * <p>(b1) is the intra-unit stale interface: {@code PkgCore.Extra} compiled
   * against {@code PkgCore.Types} v1 is refused once the program holds
   * {@code PkgCore.Types} v2. (b2) is the cross-unit stale constructor ABI:
   * {@code PkgAlgo.Compute} (unit {@code pkg-algo-0.1.0.0}, compiled against
   * the 2-field {@code Metric}) is refused once the program holds the
   * 3-field {@code PkgCore.Types} v3 from unit {@code pkg-core-0.1.0.0}.
   */
  static void qualInterfaceInvalidation(
      Path frontend, Path work, String opt, Path algoDocFromDag) throws Exception {
    String tag = "invalidation " + opt;
    Path run = work.resolve("invalidation-" + opt.substring(1));
    Files.createDirectories(run);

    // Leg (b1): intra-unit stale interface.
    Path typesSrc = run.resolve("core-src/PkgCore/Types.hs");
    Path extraSrc = run.resolve("core-src/PkgCore/Extra.hs");
    writeSource(typesSrc, CORE_TYPES_SOURCE);
    writeSource(extraSrc, CORE_EXTRA_SOURCE);
    List<Path> bothFresh =
        frontendCompile(
            frontend, List.of(opt, "-this-unit-id", CORE_UNIT), List.of(typesSrc, extraSrc),
            run.resolve("both/jstg"), run.resolve("both/ghc"), run, tag + " both");
    if (bothFresh == null) {
      return;
    }
    Path typesDocV1 = selectDoc(bothFresh, "PkgCore.Types.jstg.json", tag + " v1");
    Path extraDocV1 = selectDoc(bothFresh, "PkgCore.Extra.jstg.json", tag + " v1");
    if (typesDocV1 == null || extraDocV1 == null) {
      return;
    }
    try {
      Main.compile(List.of(typesDocV1, extraDocV1));
      check(tag + " b1 control compiles", true, "");
    } catch (Admission.Inconsistent e) {
      check(tag + " b1 control compiles", false, "unexpected: " + e.getMessage());
      return;
    } catch (Exception e) {
      check(tag + " b1 control compiles", false, String.valueOf(e));
      return;
    }
    Path typesV2Src = run.resolve("core-v2-src/PkgCore/Types.hs");
    writeSource(typesV2Src, CORE_TYPES_V2_SOURCE);
    List<Path> v2Fresh =
        frontendCompile(
            frontend, List.of(opt, "-this-unit-id", CORE_UNIT), List.of(typesV2Src),
            run.resolve("v2/jstg"), run.resolve("v2/ghc"), run, tag + " v2");
    if (!expectSingleDoc(v2Fresh, "PkgCore.Types.jstg.json", tag + " v2") || v2Fresh == null) {
      return;
    }
    Path typesDocV2 = v2Fresh.get(0);
    String b1Message = null;
    try {
      Main.compile(List.of(typesDocV2, extraDocV1));
    } catch (Admission.Inconsistent e) {
      b1Message = e.getMessage();
    } catch (Exception e) {
      check(tag + " b1 refuses stale interface", false, "wrong exception: " + e);
      return;
    }
    check(tag + " b1 refuses stale interface",
        b1Message != null
            && b1Message.contains(
                "PkgCore.Extra: compiled against another version of module PkgCore.Types"),
        "message=" + b1Message);

    // Leg (b2): cross-unit stale constructor ABI.
    Path typesV3Src = run.resolve("core-v3-src/PkgCore/Types.hs");
    writeSource(typesV3Src, CORE_TYPES_V3_SOURCE);
    List<Path> v3Fresh =
        frontendCompile(
            frontend, List.of(opt, "-this-unit-id", CORE_UNIT), List.of(typesV3Src),
            run.resolve("v3/jstg"), run.resolve("v3/ghc"), run, tag + " v3");
    if (!expectSingleDoc(v3Fresh, "PkgCore.Types.jstg.json", tag + " v3") || v3Fresh == null) {
      return;
    }
    Path typesDocV3 = v3Fresh.get(0);
    check(tag + " b2 algo unit", ALGO_UNIT.equals(docUnit(algoDocFromDag)),
        docUnit(algoDocFromDag));
    check(tag + " b2 types unit", CORE_UNIT.equals(docUnit(typesDocV3)),
        docUnit(typesDocV3));
    String b2Message = null;
    try {
      Main.compile(List.of(typesDocV3, algoDocFromDag));
    } catch (Admission.Inconsistent e) {
      b2Message = e.getMessage();
    } catch (Exception e) {
      check(tag + " b2 refuses stale constructor", false, "wrong exception: " + e);
      return;
    }
    check(tag + " b2 refuses stale constructor",
        b2Message != null
            && b2Message.contains("PkgAlgo.Compute")
            && b2Message.contains("PkgCore.Types.Metric"),
        "message=" + b2Message);
  }

  /** Leg (c): hs-boot mutual recursion at one optimisation level. */
  static void qualHsBoot(
      Path frontend, Oracle oracle, Path work, List<Path> base,
      Map<String, byte[]> bootEntries, Path rtsJar, Path posiLib, String opt)
      throws Exception {
    String tag = "hs-boot " + opt;
    Path run = work.resolve("hsboot-" + opt.substring(1));
    Files.createDirectories(run);
    writeSource(run.resolve("src/MutualA.hs-boot"), MUTUAL_A_BOOT_SOURCE);
    writeSource(run.resolve("src/MutualB.hs"), MUTUAL_B_SOURCE);
    writeSource(run.resolve("src/MutualA.hs"), MUTUAL_A_SOURCE);
    writeSource(run.resolve("src/Main.hs"), MUTUAL_MAIN_SOURCE);
    List<Path> fresh =
        frontendCompile(
            frontend, List.of(opt, "-i" + run.resolve("src")),
            List.of(
                run.resolve("src/MutualA.hs"),
                run.resolve("src/MutualB.hs"),
                run.resolve("src/Main.hs")),
            run.resolve("jstg"), run.resolve("ghc"), run, tag);
    if (fresh == null) {
      return;
    }
    Path mutualA = selectDoc(fresh, "MutualA.jstg.json", tag);
    Path mutualB = selectDoc(fresh, "MutualB.jstg.json", tag);
    Path main = selectDoc(fresh, "Main.jstg.json", tag);
    if (mutualA == null || mutualB == null || main == null) {
      return;
    }
    List<Path> docs = new ArrayList<>(base);
    docs.add(mutualA);
    docs.add(mutualB);
    docs.add(main);
    Map<String, byte[]> entries = compileDocs(docs, tag);
    if (entries == null) {
      return;
    }
    checkNoRefusals(tag + " MutualA", entries, encodedClass(MAIN_UNIT, "MutualA") + ".link.json");
    checkNoRefusals(tag + " MutualB", entries, encodedClass(MAIN_UNIT, "MutualB") + ".link.json");
    checkNoRefusals(tag + " Main", entries, encodedClass(MAIN_UNIT, "Main") + ".link.json");
    Map<String, byte[]> merged = new LinkedHashMap<>(bootEntries);
    merged.putAll(entries);
    Path program = run.resolve("hsboot-" + opt.substring(1) + ".jar");
    Main.writeJar(program, merged);

    Path nativeObj = run.resolve("native-obj");
    Files.createDirectories(nativeObj);
    Path nativeProg = run.resolve("native-hsboot-" + opt.substring(1));
    String nativeOut =
        runNativeOracle(
            tag, oracle,
            List.of("--make", opt, run.resolve("src/Main.hs").toString(),
                "-i" + run.resolve("src"), "-outputdir", nativeObj.toString(),
                "-o", nativeProg.toString()),
            run);
    if (nativeOut == null) {
      return;
    }
    check(tag + " native oracle prints expected", MUTUAL_EXPECT.equals(nativeOut),
        "native=" + nativeOut);
    if (!MUTUAL_EXPECT.equals(nativeOut)) {
      return;
    }
    expectIoBoth(tag + " Main", program, nativeOut, MUTUAL_EXPECT, rtsJar, posiLib, run);
  }

  /** Runs the encoder spot checks, then the DAG, invalidation, and hs-boot legs. */
  public static void main(String[] args) {
    FAILURES.clear();
    try {
      // Unit encoding is load-bearing for every class path below.
      check("unit-path main identity",
          UnitPaths.encodeUnit("main").equals("main"), UnitPaths.encodeUnit("main"));
      check("unit-path pkg-core encoding",
          UnitPaths.encodeUnit("pkg-core-0.1.0.0").equals("pkg-core-0zi1zi0zi0"),
          UnitPaths.encodeUnit("pkg-core-0.1.0.0"));
      check("unit-path pkg-algo encoding",
          UnitPaths.encodeUnit("pkg-algo-0.1.0.0").equals("pkg-algo-0zi1zi0zi0"),
          UnitPaths.encodeUnit("pkg-algo-0.1.0.0"));
      check("unit-path ghc-internal encoding",
          UnitPaths.encodeUnit("ghc-internal").equals("ghc-internal"),
          UnitPaths.encodeUnit("ghc-internal"));
      checkRefusesEmpty();
      checkRefuses("control", "a\nb");
      checkRefuses("non-ascii", "pkg–core-0.1");
      checkLinkerRefusesInvalidUnit();
      Path work = Files.createTempDirectory("multi-unit-package-qual-").toAbsolutePath();
      try {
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
          Path rtsJar = root.resolve(".build/jvm/rts");
          if (!Files.exists(rtsJar)) {
            rtsJar = root.resolve(".build/jvm/ghc-jvm-rts.jar");
          }
          check("rts classpath present", Files.exists(rtsJar), String.valueOf(rtsJar));
          Path prefixGuess = bootJar == null ? null : bootJar.getParent();
          if (prefixGuess != null && prefixGuess.getParent() != null
              && prefixGuess.getParent().getParent() != null) {
            prefixGuess = prefixGuess.getParent().getParent();
          }
          Path posiLib =
              firstPresent(
                  prefixGuess == null ? null
                      : prefixGuess.resolve("libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"),
                  Path.of(INSTALL_PREFIX + "/libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"));
          check("native signal lib present", posiLib != null, "posiLib=" + posiLib);
          Oracle oracle = null;
          if (frontend != null) {
            oracle = resolveOracle(frontend, root);
          }
          if (frontend != null && docsDir != null && bootJar != null
              && Files.exists(rtsJar) && posiLib != null && oracle != null) {
            List<Path> base = baseDocs(docsDir);
            Map<String, byte[]> bootEntries = readJar(bootJar);
            for (String opt : List.of("-O0", "-O1")) {
              List<Path> dagDocs = qualDag(frontend, oracle, work, base, bootEntries,
                  rtsJar, posiLib, opt);
              if (dagDocs != null && dagDocs.size() == 3) {
                qualInterfaceInvalidation(frontend, work, opt, dagDocs.get(1));
              }
              qualHsBoot(frontend, oracle, work, base, bootEntries, rtsJar, posiLib, opt);
            }
          }
        }
      } finally {
        try (var walk = Files.walk(work)) {
          for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
            Files.deleteIfExists(p);
          }
        } catch (Exception ignored) {
          // Best-effort temp cleanup.
        }
      }
    } catch (Throwable e) {
      check("check runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("MultiUnitPackageQualCheck: all checks passed");
    } else {
      System.out.println("MultiUnitPackageQualCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }

  static void checkRefusesEmpty() {
    try {
      UnitPaths.encodeUnit("");
      check("unit-path refuses empty", false, "no exception");
    } catch (IllegalArgumentException e) {
      check("unit-path refuses empty",
          e.getMessage() != null && e.getMessage().contains("invalid unit identifier"),
          e.getMessage());
    }
  }

  static void checkRefuses(String name, String unit) {
    try {
      UnitPaths.encodeUnit(unit);
      check("unit-path refuses " + name, false, "no exception for " + unit);
    } catch (IllegalArgumentException e) {
      check("unit-path refuses " + name,
          e.getMessage() != null && e.getMessage().contains("invalid unit identifier"),
          e.getMessage());
    }
  }

  static void checkLinkerRefusesInvalidUnit() {
    String manifest =
        "{\"bindings\":[{\"arg_reps\":[\"int\"],\"arity\":1,\"id\":{\"entity\":\"binding\","
            + "\"module\":\"M\",\"name\":\"f\",\"ns\":\"v\",\"unit\":\"\"},"
            + "\"kind\":\"function\",\"label\":0,\"refs\":[],\"result_reps\":[\"int\"]}],"
            + "\"class\":\"hs//M\",\"constructors\":[],\"format\":\"ghc-jvm-link\","
            + "\"imports\":[],\"module\":\"M\",\"rts_abi\":\"" + ghcjvm.rts.Abi.RTS_ABI + "\","
            + "\"statics\":[],\"unit\":\"\",\"version\":2}";
    Map<String, byte[]> files = Map.of("hs//M.link.json", manifest.getBytes(StandardCharsets.UTF_8));
    try {
      new ghcjvm.rts.Linker(files).link("M", "f", 1, List.of("int"), List.of("int"));
      check("linker refuses empty manifest unit with typed Refused", false, "no exception");
    } catch (ghcjvm.rts.Linker.Refused e) {
      check("linker refuses empty manifest unit with typed Refused",
          e.getMessage() != null && e.getMessage().contains("invalid unit identifier"),
          e.getMessage());
    } catch (Throwable t) {
      check("linker refuses empty manifest unit with typed Refused", false, String.valueOf(t));
    }
  }
}
