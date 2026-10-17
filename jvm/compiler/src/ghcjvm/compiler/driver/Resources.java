// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Stream;

/**
 * Immutable resource bindings for one driver run, discovered from an
 * accepted install tree.
 *
 * <p>Discovery takes an install prefix ({@code GHC_JVM_HOME}) and
 * validates the accepted executable layout — the same tool table the
 * reference {@code executable} op requires (frontend, compiler jar,
 * RTS jar, Bouncy Castle provider, RTS class tree, native and license
 * trees, boot-library index, validator home with its recorded
 * {@code PYTHONPATH} and schema, recorded JDK, and recorded
 * frontend-tools {@code PATH}). A missing entry fails the whole
 * discovery loudly with the full missing list; there are no silent
 * defaults and no {@code PATH} fallback for tools.
 *
 * <p>The boot-library closure is snapshotted, not referenced: every
 * document the install index lists is re-hashed at discovery and the
 * {@code (path, sha256)} pairs are frozen into {@link #bootDocs}. A
 * missing, changed, or empty index refuses, exactly like the
 * reference index loader. Exact binding hashes (tool bytes) are
 * recorded alongside for the completion record. Bindings are absolute
 * (except the reference's own bare-{@code java} last resort, which the
 * Java 25 probe still gates), resolved once per run, and never
 * mutated.
 *
 * <p>Java selection mirrors the reference resolver: ambient
 * {@code JAVA_HOME} wins, else the install's recorded
 * {@code jdk-home.txt}, else bare {@code java} — and the pipeline
 * probes whatever that names for major 25 before any stage runs.
 *
 * <p>The validator {@code python} is the install wrapper's own
 * shebang interpreter ({@code <home>/bin/jvm-unknown-java25-ghc},
 * written absolute by {@code make install-demo}), so the installed
 * Python validator path is reused, never rewired or defaulted.
 */
public record Resources(
    Path installHome,
    Path frontendExe,
    Path javaExe,
    Path compilerJar,
    Path rtsJar,
    Path bcprovJar,
    Path rtsClasses,
    Path nativeDir,
    Path licensesDir,
    Path validatorHome,
    Path validatorPython,
    String validatorPythonPath,
    Path validatorSchema,
    List<String> frontendToolsDirs,
    Path bootlibIndex,
    List<BootDoc> bootDocs,
    Map<String, String> toolHashes) {
  public Resources {
    Objects.requireNonNull(installHome, "installHome");
    Objects.requireNonNull(frontendExe, "frontendExe");
    Objects.requireNonNull(javaExe, "javaExe");
    Objects.requireNonNull(compilerJar, "compilerJar");
    Objects.requireNonNull(rtsJar, "rtsJar");
    Objects.requireNonNull(bcprovJar, "bcprovJar");
    Objects.requireNonNull(rtsClasses, "rtsClasses");
    Objects.requireNonNull(nativeDir, "nativeDir");
    Objects.requireNonNull(licensesDir, "licensesDir");
    Objects.requireNonNull(validatorHome, "validatorHome");
    Objects.requireNonNull(validatorPython, "validatorPython");
    Objects.requireNonNull(validatorPythonPath, "validatorPythonPath");
    Objects.requireNonNull(validatorSchema, "validatorSchema");
    Objects.requireNonNull(frontendToolsDirs, "frontendToolsDirs");
    Objects.requireNonNull(bootlibIndex, "bootlibIndex");
    Objects.requireNonNull(bootDocs, "bootDocs");
    Objects.requireNonNull(toolHashes, "toolHashes");
    // Every tool binding is absolute except the reference's own
    // last-resort bare `java`, which the Java 25 probe still gates.
    for (Path p : new Path[] {
        installHome, frontendExe, compilerJar, rtsJar, bcprovJar,
        rtsClasses, nativeDir, licensesDir, validatorHome,
        validatorPython, validatorSchema, bootlibIndex}) {
      if (!p.isAbsolute()) {
        throw new IllegalArgumentException("resource binding must be absolute: " + p);
      }
    }
    if (bootDocs.isEmpty()) {
      throw new IllegalArgumentException("bootDocs must not be empty");
    }
    bootDocs = List.copyOf(bootDocs);
    frontendToolsDirs = List.copyOf(frontendToolsDirs);
    toolHashes = Map.copyOf(toolHashes);
  }

  /**
   * One snapshotted boot-library document: absolute path plus the
   * exact SHA-256 its bytes had at discovery.
   */
  public record BootDoc(Path path, String sha256) {
    public BootDoc {
      Objects.requireNonNull(path, "path");
      Objects.requireNonNull(sha256, "sha256");
      if (!path.isAbsolute()) {
        throw new IllegalArgumentException("boot doc path must be absolute: " + path);
      }
      if (!sha256.matches("[0-9a-f]{64}")) {
        throw new IllegalArgumentException("boot doc sha256 must be 64 lowercase hex: " + sha256);
      }
    }
  }

  /** Discovers bindings from the process environment. */
  public static Resources discover() throws IOException {
    return discover(System.getenv());
  }

  /** Discovers bindings from an explicit environment map (test seam). */
  static Resources discover(Map<String, String> env) throws IOException {
    String home = env.get("GHC_JVM_HOME");
    if (home == null || home.isBlank()) {
      throw new IOException(
          "GHC_JVM_HOME is not set; the driver discovers an install tree, never ambient tools");
    }
    return discover(Path.of(home), env);
  }

  /** Discovers bindings under an explicit install prefix. */
  static Resources discover(Path home, Map<String, String> env) throws IOException {
    Path lib = home.resolve("libexec").resolve("ghc-jvm");
    Path share = home.resolve("share").resolve("ghc-jvm");
    Path frontend = lib.resolve("frontend").resolve("bin").resolve("ghc-jvm-frontend");
    Path compilerJar = lib.resolve("jvm").resolve("ghc-jvm-compiler.jar");
    Path rtsJar = lib.resolve("jvm").resolve("ghc-jvm-rts.jar");
    Path bcprovJar = lib.resolve("deps").resolve("bcprov-jdk18on-1.83.jar");
    Path rtsClasses = lib.resolve("jvm").resolve("rts");
    Path nativeDir = lib.resolve("native");
    Path licenses = lib.resolve("licenses");
    Path bootlibIndex = share.resolve("bootlib.index.json");
    Path validatorPythonpath = lib.resolve("validator-pythonpath.txt");
    Path validatorSchema = lib.resolve("schemas").resolve("jstg-v2.schema.json");
    Path jdkHome = lib.resolve("jdk-home.txt");
    Path frontendTools = lib.resolve("frontend-tools-path.txt");
    Path jstg2 = lib.resolve("jstg2");
    List<String> missing = new ArrayList<>();
    List<Map.Entry<String, Path>> required = List.of(
        Map.entry("frontend", frontend),
        Map.entry("compiler.jar", compilerJar),
        Map.entry("rts.jar", rtsJar),
        Map.entry("bcprov.jar", bcprovJar),
        Map.entry("rts classes", rtsClasses),
        Map.entry("nativedir", nativeDir),
        Map.entry("licenses", licenses),
        Map.entry("bootlib.index.json", bootlibIndex),
        Map.entry("validator-pythonpath.txt", validatorPythonpath),
        Map.entry("jstg-v2.schema.json", validatorSchema),
        Map.entry("jdk-home.txt", jdkHome),
        Map.entry("frontend-tools-path.txt", frontendTools));
    for (Map.Entry<String, Path> entry : required) {
      if (!Files.exists(entry.getValue())) {
        missing.add(entry.getKey());
      }
    }
    if (!Files.isDirectory(jstg2)) {
      missing.add("jstg2 validator package");
    }
    if (!missing.isEmpty()) {
      throw new IOException(
          "install tree " + home + " is missing: " + String.join(", ", sorted(missing)));
    }
    List<String> toolsDirs = readFrontendTools(frontendTools);
    String pythonPath = readRecorded(validatorPythonpath);
    Path validatorPython = readWrapperPython(home);
    Path javaExe = resolveJava(env, jdkHome);
    List<BootDoc> bootDocs = loadBootlibDocs(bootlibIndex);
    Map<String, String> hashes = toolHashes(frontend, compilerJar, rtsJar, bcprovJar, jstg2, javaExe);
    return new Resources(
        home.toAbsolutePath(),
        frontend.toAbsolutePath(),
        javaExe,
        compilerJar.toAbsolutePath(),
        rtsJar.toAbsolutePath(),
        bcprovJar.toAbsolutePath(),
        rtsClasses.toAbsolutePath(),
        nativeDir.toAbsolutePath(),
        licenses.toAbsolutePath(),
        lib.toAbsolutePath(),
        validatorPython,
        pythonPath,
        validatorSchema.toAbsolutePath(),
        toolsDirs,
        bootlibIndex.toAbsolutePath(),
        bootDocs,
        hashes);
  }

  /**
   * The recorded frontend tool roots: one colon-separated line of
   * absolute, existing directories. Malformed or missing entries fail
   * closed, exactly like the reference record reader.
   */
  private static List<String> readFrontendTools(Path record) throws IOException {
    String raw;
    try {
      raw = Files.readString(record).strip();
    } catch (IOException e) {
      throw new IOException("frontend tools record unreadable: " + e.getMessage(), e);
    }
    List<String> dirs = new ArrayList<>();
    for (String entry : raw.split(java.util.regex.Pattern.quote(File.pathSeparator))) {
      if (!entry.isEmpty()) {
        dirs.add(entry);
      }
    }
    if (dirs.isEmpty()) {
      throw new IOException("frontend tools record is empty");
    }
    for (String dir : dirs) {
      if (!Path.of(dir).isAbsolute()) {
        throw new IOException("frontend tools record has a non-absolute entry: " + dir);
      }
      if (!Files.isDirectory(Path.of(dir))) {
        throw new IOException("frontend tools record names a missing dir: " + dir);
      }
    }
    return List.copyOf(dirs);
  }

  /** The recorded validator {@code PYTHONPATH} (empty when unrecorded). */
  private static String readRecorded(Path record) throws IOException {
    try {
      return Files.readString(record).strip();
    } catch (IOException e) {
      throw new IOException("validator pythonpath record unreadable: " + e.getMessage(), e);
    }
  }

  /**
   * The install wrapper's own shebang interpreter, which
   * {@code make install-demo} writes as an absolute path. The driver
   * reuses the installed Python binding; it never defaults one.
   */
  private static Path readWrapperPython(Path home) throws IOException {
    Path wrapper = home.resolve("bin").resolve("jvm-unknown-java25-ghc");
    String first;
    try (var lines = Files.lines(wrapper)) {
      first = lines.findFirst().orElseThrow(
          () -> new IOException("install wrapper is empty: " + wrapper));
    } catch (IOException e) {
      throw new IOException("install wrapper unreadable: " + wrapper + ": " + e.getMessage(), e);
    }
    if (!first.startsWith("#!")) {
      throw new IOException("install wrapper has no interpreter line: " + wrapper);
    }
    Path python = Path.of(first.substring(2).strip().split("\\s+")[0]);
    if (!python.isAbsolute()) {
      throw new IOException("install wrapper names a non-absolute python: " + first);
    }
    return python;
  }

  /**
   * Mirrors the reference resolver: ambient {@code JAVA_HOME} wins,
   * else the install's recorded JDK, else bare {@code java} (still
   * gated by the Java 25 probe before any stage runs).
   */
  private static Path resolveJava(Map<String, String> env, Path jdkHome) throws IOException {
    String javaHome = env.get("JAVA_HOME");
    if (javaHome != null && !javaHome.isBlank()) {
      return Path.of(javaHome).resolve("bin").resolve("java");
    }
    String recorded;
    try {
      recorded = Files.readString(jdkHome).strip();
    } catch (IOException e) {
      throw new IOException("JDK record unreadable: " + e.getMessage(), e);
    }
    if (!recorded.isEmpty()) {
      return Path.of(recorded).resolve("bin").resolve("java");
    }
    return Path.of("java");
  }

  /**
   * Re-verifies the validated boot-library snapshot. Mirrors the
   * reference index loader: schema 1, a non-empty doc list, and an
   * exact per-file SHA-256 over bytes read now. A missing, changed,
   * malformed, or empty index refuses; it never substitutes.
   */
  private static List<BootDoc> loadBootlibDocs(Path indexPath) throws IOException {
    Map<String, Object> index;
    try {
      index = Json.obj(Json.parse(Files.readString(indexPath)), "bootlib index");
    } catch (IOException e) {
      throw new IOException("bootlib index unreadable: " + e.getMessage(), e);
    }
    if (!(index.get("schema") instanceof Number schema) || schema.longValue() != 1) {
      throw new IOException("bootlib index has unknown schema; refusing to guess");
    }
    List<Object> rows;
    try {
      rows = Json.arr(index.get("docs"), "bootlib index docs");
    } catch (IOException e) {
      throw new IOException("bootlib index has unknown schema; refusing to guess");
    }
    Path root = indexPath.toAbsolutePath().getParent();
    List<BootDoc> docs = new ArrayList<>();
    for (Object row : rows) {
      String rel;
      String want;
      try {
        Map<String, Object> doc = Json.obj(row, "bootlib index row");
        rel = Json.str(doc.get("path"), "bootlib index row path");
        want = Json.str(doc.get("sha256"), "bootlib index row sha256");
      } catch (IOException e) {
        throw new IOException("bootlib index has a malformed row; refusing to guess", e);
      }
      Path file = Path.of(rel);
      if (!file.isAbsolute()) {
        file = root.resolve(rel);
      }
      if (!Files.isRegularFile(file)) {
        throw new IOException("bootlib doc missing: " + file);
      }
      String got = sha256Hex(file);
      if (!got.equals(want)) {
        throw new IOException("bootlib doc changed, refusing substitution: " + file);
      }
      docs.add(new BootDoc(file.toAbsolutePath(), got));
    }
    if (docs.isEmpty()) {
      throw new IOException("bootlib index lists no docs; refusing empty library");
    }
    return List.copyOf(docs);
  }

  /**
   * Exact binding hashes over the install's tool bytes, mirroring the
   * reference tool-hash record: content hashes for the frontend,
   * validator package, and jars, plus the resolved JVM path string.
   */
  private static Map<String, String> toolHashes(
      Path frontend, Path compilerJar, Path rtsJar, Path bcprovJar, Path jstg2, Path javaExe)
      throws IOException {
    Map<String, String> hashes = new LinkedHashMap<>();
    hashes.put("frontend", sha256Hex(frontend));
    MessageDigest validator;
    try {
      validator = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new IOException("SHA-256 unavailable", e);
    }
    try (Stream<Path> files = Files.list(jstg2)) {
      for (Path file : files.sorted().toList()) {
        String name = file.getFileName().toString();
        if (name.endsWith(".py") && !name.startsWith("test_")) {
          validator.update(name.getBytes(java.nio.charset.StandardCharsets.UTF_8));
          validator.update((byte) 0);
          validator.update(Files.readAllBytes(file));
          validator.update((byte) 0);
        }
      }
    }
    hashes.put("validator", HexFormat.of().formatHex(validator.digest()));
    hashes.put("compiler.jar", sha256Hex(compilerJar));
    hashes.put("rts.jar", sha256Hex(rtsJar));
    hashes.put("bcprov.jar", sha256Hex(bcprovJar));
    hashes.put("java", javaExe.toAbsolutePath().toString());
    return Map.copyOf(hashes);
  }

  /** Hex SHA-256 of a file's current bytes. */
  static String sha256Hex(Path file) throws IOException {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new IOException("SHA-256 unavailable", e);
    }
    byte[] bytes;
    try {
      bytes = Files.readAllBytes(file);
    } catch (IOException e) {
      throw new IOException("cannot read " + file + ": " + e.getMessage(), e);
    }
    return HexFormat.of().formatHex(digest.digest(bytes));
  }

  private static List<String> sorted(List<String> names) {
    List<String> copy = new ArrayList<>(names);
    copy.sort(String::compareTo);
    return copy;
  }
}
