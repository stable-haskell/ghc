// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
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
import java.util.stream.IntStream;

/**
 * Immutable resource bindings for one driver run, discovered from an
 * accepted install tree.
 *
 * <p>Discovery takes an install prefix ({@code GHC_JVM_HOME}) and
 * validates the accepted executable layout — the same tool table the
 * reference {@code executable} op requires (frontend, compiler jar,
 * RTS jar, Bouncy Castle provider, RTS class tree, native and license
 * trees, boot-library index, validator schema, recorded JDK, and recorded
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
 * <p>Validation is JVM-only: the independent {@code ghcjvm.validator}
 * implementation validates immutable boot plus fresh bytes in-process.
 * No Python interpreter, {@code PYTHONPATH}, validator package, or
 * wrapper interpreter is executed or required on this path; the old
 * Python install is preserved separately until parity and never
 * consulted here.
 *
 * <p>Note [Driver boot publish throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Cold end-to-end builds hash the same bytes several times: discovery
 * re-hashes every boot-library document and every tool jar, validation
 * re-fingerprints the snapshot around the schema pass, the driver hashes
 * the fresh documents for hooks and cache planning, the boot-archive
 * binding re-hashes its jar plus the index, and publish re-hashes the
 * staged output before the atomic rename. The digests are the provenance
 * (a missing, changed, or unreadable byte refuses or falls back exactly
 * as before), so this note removes copies and serial waits, never checks:
 * every digest still reads the current bytes on every build (streamed
 * 64 KiB input, no {@code readAllBytes} resizing copies, no size/mtime
 * memo that could replay a stale hash), independent files hash in
 * parallel while order-sensitive verification stays sequential in index
 * order (first-failure attribution is deterministic), and the lowercase
 * hex spellings are unchanged. Fail-closed behavior is identical: absent
 * or changed inputs refuse with the same messages, a mismatching boot
 * archive still falls back to the ordinary full compile, and publish
 * still hashes before the single atomic rename. See Note [Bound boot
 * archive reuse] in {@code BootArchive} for the lane shape this
 * preserves.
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
    Objects.requireNonNull(validatorSchema, "validatorSchema");
    Objects.requireNonNull(frontendToolsDirs, "frontendToolsDirs");
    Objects.requireNonNull(bootlibIndex, "bootlibIndex");
    Objects.requireNonNull(bootDocs, "bootDocs");
    Objects.requireNonNull(toolHashes, "toolHashes");
    // Every tool binding is absolute except the reference's own
    // last-resort bare `java`, which the Java 25 probe still gates.
    for (Path p : new Path[] {
        installHome, frontendExe, compilerJar, rtsJar, bcprovJar,
        rtsClasses, nativeDir, licensesDir,
        validatorSchema, bootlibIndex}) {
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
   * B-B3 shared hex codec: one immutable {@link HexFormat} for every
   * digest instead of a fresh codec per {@link #sha256Hex} call. The
   * lowercase hex spellings are unchanged.
   */
  private static final HexFormat HEX = HexFormat.of();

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
    Path validatorSchema = lib.resolve("schemas").resolve("jstg-v2.schema.json");
    Path jdkHome = lib.resolve("jdk-home.txt");
    Path frontendTools = lib.resolve("frontend-tools-path.txt");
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
        Map.entry("jstg-v2.schema.json", validatorSchema),
        Map.entry("jdk-home.txt", jdkHome),
        Map.entry("frontend-tools-path.txt", frontendTools));
    for (Map.Entry<String, Path> entry : required) {
      if (!Files.exists(entry.getValue())) {
        missing.add(entry.getKey());
      }
    }
    if (!missing.isEmpty()) {
      // B-B3: sort the owned missing list in place instead of copying
      // it into a sorted snapshot first. The refusal text is unchanged.
      missing.sort(String::compareTo);
      throw new IOException(
          "install tree " + home + " is missing: " + String.join(", ", missing));
    }
    List<String> toolsDirs = readFrontendTools(frontendTools);
    Path javaExe = resolveJava(env, jdkHome);
    List<BootDoc> bootDocs = loadBootlibDocs(bootlibIndex);
    Map<String, String> hashes = toolHashes(
        frontend, compilerJar, rtsJar, bcprovJar, validatorSchema, javaExe);
    String schemaHash = hashes.get("validator");
    String contractHash = ghcjvm.validator.Validator.SCHEMA_SHA256;
    if (!contractHash.equals(schemaHash)) {
      throw new IOException(
          "validator schema drift: install schema sha256 " + schemaHash
              + " != validator contract " + contractHash + "; refusing before frontend");
    }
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
    // Row parsing and existence stats stay sequential (cheap); only the
    // content hashing fans out. See Note [Driver boot publish throughput].
    List<Path> files = new ArrayList<>(rows.size());
    List<String> wants = new ArrayList<>(rows.size());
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
      files.add(file);
      wants.add(want);
    }
    if (files.isEmpty()) {
      throw new IOException("bootlib index lists no docs; refusing empty library");
    }
    String[] gots = new String[files.size()];
    IOException[] failures = new IOException[files.size()];
    IntStream.range(0, files.size()).parallel().forEach(i -> {
      try {
        gots[i] = sha256Hex(files.get(i));
      } catch (IOException e) {
        failures[i] = e;
      }
    });
    List<BootDoc> docs = new ArrayList<>(files.size());
    for (int i = 0; i < files.size(); i++) {
      if (failures[i] != null) {
        throw failures[i];
      }
      if (!gots[i].equals(wants.get(i))) {
        throw new IOException("bootlib doc changed, refusing substitution: " + files.get(i));
      }
      docs.add(new BootDoc(files.get(i).toAbsolutePath(), gots[i]));
    }
    return List.copyOf(docs);
  }

  /**
   * Exact binding hashes over the install's tool bytes: content hashes
   * for the frontend, validator schema, and jars, plus the resolved JVM
   * path string. The validator binding is the pinned contract data the
   * JVM validator binds by hash, never interpreter bytes.
   */
  private static Map<String, String> toolHashes(
      Path frontend, Path compilerJar, Path rtsJar, Path bcprovJar,
      Path validatorSchema, Path javaExe)
      throws IOException {
    // The five tool digests are independent; they hash in parallel and
    // assemble in the fixed key order. See Note [Driver boot publish
    // throughput].
    String[] names = {"frontend", "validator", "compiler.jar", "rts.jar", "bcprov.jar"};
    Path[] paths = {frontend, validatorSchema, compilerJar, rtsJar, bcprovJar};
    String[] digests = new String[names.length];
    IOException[] failures = new IOException[names.length];
    IntStream.range(0, names.length).parallel().forEach(i -> {
      try {
        digests[i] = sha256Hex(paths[i]);
      } catch (IOException e) {
        failures[i] = e;
      }
    });
    Map<String, String> hashes = new LinkedHashMap<>();
    for (int i = 0; i < names.length; i++) {
      if (failures[i] != null) {
        throw failures[i];
      }
      hashes.put(names[i], digests[i]);
    }
    hashes.put("java", javaExe.toAbsolutePath().toString());
    return Map.copyOf(hashes);
  }

  /**
   * Hex SHA-256 of a file's current bytes, streamed through a 64 KiB
   * buffer: the digest is byte-identical to hashing {@code
   * Files.readAllBytes} output, without materializing large jars in the
   * heap. Every call reads the current bytes (no size/mtime memo), so a
   * file changed since the last hash is always observed.
   * See Note [Driver boot publish throughput].
   */
  static String sha256Hex(Path file) throws IOException {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw new IOException("SHA-256 unavailable", e);
    }
    try (InputStream in = Files.newInputStream(file)) {
      byte[] buf = new byte[64 * 1024];
      int read;
      while ((read = in.read(buf)) != -1) {
        digest.update(buf, 0, read);
      }
    } catch (IOException e) {
      throw new IOException("cannot read " + file + ": " + e.getMessage(), e);
    }
    return HEX.formatHex(digest.digest());
  }

}
