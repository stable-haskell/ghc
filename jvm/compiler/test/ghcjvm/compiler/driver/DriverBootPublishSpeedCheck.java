// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;

/**
 * Focused discriminators for the driver boot/publish throughput slice
 * (lane {@code perf-driver-boot-publish-speed-p0}).
 *
 * <ul>
 *   <li>regression: the five owned driver sources carry the throughput
 *       Note anchor (definition in {@code Resources}, {@code See Note}
 *       elsewhere), and the hot hash paths stream (no {@code
 *       readAllBytes} heap copies in the file hasher, the archive
 *       discovery, or the multi-document hasher). The pre-change tree
 *       fails both legs (full-buffer hashing, no anchor).</li>
 *   <li>positive (+): streaming digests are byte-identical to one-shot
 *       digests over real committed fixtures plus buffer-boundary blobs;
 *       {@link DriverPipeline#hashDocuments} matches the sequential
 *       reference in document order and is stable under an 8-thread
 *       hammer; a valid bound archive discovers; publish returns the
 *       independent digest with an atomic rename and no leftover stage;
 *       discovery over a fake install tree admits 8 docs in index
 *       order.</li>
 *   <li>negative (-): a tampered/wrong-version/missing-sidecar/drifted
 *       archive resolves to absent (fail-open to the full compile, never
 *       an exception); missing inputs refuse loudly; a tampered or
 *       missing boot doc refuses discovery; {@code deleteTree(null)} is
 *       a silent no-op.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -Xverify:all -cp <rts>:<validator>:
 * <compiler>:<compiler-test> ghcjvm.compiler.driver.
 * DriverBootPublishSpeedCheck [schema]}. The optional schema path pins
 * the validator schema bytes for the fake install tree (sparse
 * checkouts provision it from {@code git show
 * HEAD:schemas/jstg-v2.schema.json}). Every leg is bounded; any hang
 * fails via the outer timeout.
 *
 * <p>See Note [Driver boot publish throughput] in {@code Resources}.
 */
public final class DriverBootPublishSpeedCheck {
  private static final String NOTE = "Driver boot publish throughput";

  private DriverBootPublishSpeedCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("driver-boot-publish-speed-check-");
    try {
      Path schema = schemaSource(args);
      regressionNoteAnchors();
      regressionNoResizingCopies();
      positiveStreamingDigestsMatchOneShot(scratch);
      positiveHashDocumentsOrderedAndStable(scratch);
      positiveDiscoverAndPublish(scratch, schema);
      negativeDiscoverRefusals(scratch, schema);
      negativeHashAndDocRefusals(scratch, schema);
      System.out.println("DriverBootPublishSpeedCheck: 7/7 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /**
   * The validator schema bytes for the fake install tree. Sparse
   * checkouts may not materialize {@code schemas/}; callers pin it
   * explicitly via {@code argv[0]} (the triad provisions it from {@code
   * git show HEAD:schemas/jstg-v2.schema.json}, byte-identical to the
   * tree). A bare run in a full checkout falls back to the tree path.
   */
  private static Path schemaSource(String[] args) {
    if (args != null && args.length > 0 && !args[0].isBlank()) {
      return Path.of(args[0]);
    }
    return repoRoot().resolve("schemas").resolve("jstg-v2.schema.json");
  }

  // -- regression: the failing-first structural pins ----------------------

  /** The throughput Note lives in {@code Resources}; owned files see it. */
  private static void regressionNoteAnchors() throws Exception {
    Path root = repoRoot();
    Path dir = root.resolve("jvm/compiler/src/ghcjvm/compiler/driver");
    String[] owned = {
        "BootArchive.java", "DriverPipeline.java", "Publish.java",
        "Resources.java", "SourceCompile.java"};
    for (String name : owned) {
      String text = Files.readString(dir.resolve(name), StandardCharsets.UTF_8);
      assertTrue(text.contains(NOTE), name + " carries the throughput anchor");
      if (name.equals("Resources.java")) {
        assertTrue(text.contains("Note [" + NOTE + "]"),
            "Resources.java defines Note [" + NOTE + "]");
      } else {
        assertTrue(text.contains("See Note [" + NOTE + "]"),
            name + " references Note [" + NOTE + "]");
      }
    }
    System.out.println("regression anchors: 5/5 owned files carry the Note");
  }

  /** Hot hash paths stream; the old full-buffer copies are gone. */
  private static void regressionNoResizingCopies() throws Exception {
    Path dir = repoRoot().resolve("jvm/compiler/src/ghcjvm/compiler/driver");
    String resources = Files.readString(
        dir.resolve("Resources.java"), StandardCharsets.UTF_8);
    assertTrue(resources.contains("newInputStream"),
        "Resources.sha256Hex streams instead of materializing");
    assertTrue(!resources.contains("Files.readAllBytes(file)"),
        "Resources file hasher performs no readAllBytes");
    String boot = Files.readString(
        dir.resolve("BootArchive.java"), StandardCharsets.UTF_8);
    assertTrue(boot.contains("Resources.sha256Hex(jar)"),
        "BootArchive streams the jar digest");
    assertTrue(boot.contains("Resources.sha256Hex(resources.bootlibIndex())"),
        "BootArchive streams the index digest");
    // The manifest JSON parse stays a tiny bounded document read (never
    // a digest pass); the removed shapes are the full-buffer digests.
    assertTrue(!boot.contains("sha256Hex(jarBytes)"),
        "BootArchive no longer digests a materialized jar copy");
    assertTrue(!boot.contains("sha256Hex(indexBytes)"),
        "BootArchive no longer digests a materialized index copy");
    String pipeline = Files.readString(
        dir.resolve("DriverPipeline.java"), StandardCharsets.UTF_8);
    assertTrue(pipeline.contains("Resources.sha256Hex(documents.get(i))"),
        "DriverPipeline hashes documents through the streaming hasher");
    assertTrue(!pipeline.contains("Files.readAllBytes(document)"),
        "DriverPipeline hashDocuments no longer materializes documents");
    System.out.println("regression streaming: hot hash paths stream, no heap copies");
  }

  // -- positive: byte-identical digests, order, atomic publish ------------

  /** Streaming == one-shot over real fixtures plus boundary blobs. */
  private static void positiveStreamingDigestsMatchOneShot(Path scratch) throws Exception {
    Path root = repoRoot();
    List<Path> corpus = new ArrayList<>(List.of(
        root.resolve(
            "jvm/compiler/test/ghcjvm/compiler/fixtures/stable/StableFreeOk.jstg.json"),
        root.resolve(
            "jvm/compiler/test/ghcjvm/compiler/fixtures/memmove-copy/MemmoveCopyOk.jstg.json"),
        root.resolve(
            "jvm/compiler/test/ghcjvm/compiler/fixtures/annotatereg/AnnotateRegOk.jstg.json"),
        root.resolve(
            "jvm/compiler/test/ghcjvm/compiler/fixtures/vecintdiv/IntDivInt64Ok.jstg.json")));
    for (Path fixture : corpus) {
      assertTrue(Files.isRegularFile(fixture), "committed fixture present: " + fixture);
    }
    // Buffer-boundary blobs around the 64 KiB streaming window, plus the
    // empty and 3 MiB shapes (never benchmark kernels: opaque bytes only,
    // hashed and compared, never compiled or emitted).
    int[] sizes = {0, 1, 63, 64 * 1024 - 1, 64 * 1024, 64 * 1024 + 1, 3 * 1024 * 1024};
    for (int i = 0; i < sizes.length; i++) {
      Path blob = scratch.resolve("blob-" + sizes[i] + ".bin");
      byte[] bytes = patternBytes(sizes[i], 0x9E3779B9 + i);
      Files.write(blob, bytes);
      corpus.add(blob);
    }
    for (Path file : corpus) {
      byte[] bytes = Files.readAllBytes(file);
      String oneShot = HexFormat.of().formatHex(
          MessageDigest.getInstance("SHA-256").digest(bytes));
      assertEquals(oneShot, Resources.sha256Hex(file),
          "streaming matches one-shot: " + file.getFileName());
      assertEquals(oneShot, BootArchive.sha256Hex(bytes),
          "bytes helper matches: " + file.getFileName());
      assertEquals(oneShot, Resources.sha256Hex(file),
          "repeat call deterministic: " + file.getFileName());
    }
    System.out.println(
        "positive digests: streaming == one-shot over " + corpus.size() + " files");
  }

  /** Ordered, deterministic, and hammer-stable multi-document hashing. */
  private static void positiveHashDocumentsOrderedAndStable(Path scratch) throws Exception {
    Path docs = scratch.resolve("fresh-docs");
    Files.createDirectories(docs);
    List<Path> fresh = new ArrayList<>();
    for (int i = 0; i < 24; i++) {
      Path doc = docs.resolve("mod-" + i + ".jstg.json");
      byte[] bytes = patternBytes(2048 + i * 37, 0x51F15EED + i);
      Files.write(doc, bytes);
      fresh.add(doc);
    }
    List<String> expect = new ArrayList<>();
    for (Path doc : fresh) {
      expect.add(HexFormat.of().formatHex(
          MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(doc))));
    }
    assertEquals(expect, DriverPipeline.hashDocuments(fresh), "ordered match to reference");
    assertEquals(expect, DriverPipeline.hashDocuments(fresh), "repeat call deterministic");
    assertEquals(List.of(), DriverPipeline.hashDocuments(List.of()), "empty input, empty output");
    ExecutorService pool = Executors.newFixedThreadPool(8);
    try {
      List<Callable<List<String>>> tasks = new ArrayList<>();
      for (int t = 0; t < 8; t++) {
        tasks.add(() -> DriverPipeline.hashDocuments(fresh));
      }
      for (Future<List<String>> done : pool.invokeAll(tasks)) {
        assertEquals(expect, done.get(), "8-thread hammer stable");
      }
    } finally {
      pool.shutdownNow();
    }
    System.out.println("positive hashDocuments: 24 docs ordered, deterministic, hammer-stable");
  }

  /** Valid archive discovers; publish is atomic with the true digest. */
  private static void positiveDiscoverAndPublish(Path scratch, Path schema) throws Exception {
    FakeHome home = FakeHome.create(scratch, 8, schema);
    String jarSha = Resources.sha256Hex(home.jar);
    String indexSha = Resources.sha256Hex(home.resources.bootlibIndex());
    home.writeManifest("boot-archive-manifest/2", jarSha, indexSha,
        Map.of("compiler.jar", home.resources.toolHashes().get("compiler.jar"),
            "frontend", home.resources.toolHashes().get("frontend")));
    assertEquals(java.util.Optional.of(home.jar.toAbsolutePath()),
        BootArchive.discover(home.resources), "valid bound archive discovers");
    // Discovery over a fake install tree admits every doc in index order.
    assertEquals(8, home.resources.bootDocs().size(), "fake tree admits 8 docs");
    for (int i = 0; i < 8; i++) {
      assertTrue(home.resources.bootDocs().get(i).path().getFileName().toString()
          .equals("doc-" + i + ".jstg.json"), "index order preserved at " + i);
    }
    // Publish round trip: digest before rename, atomic move, no remains.
    Path finalOut = scratch.resolve("hello.jar");
    Path stage = Publish.newPublishStage(finalOut, "check");
    Path staged = stage.resolve("out.jar");
    byte[] artifact = patternBytes(4096, 0xC0FFEE);
    Files.write(staged, artifact);
    String want = HexFormat.of().formatHex(
        MessageDigest.getInstance("SHA-256").digest(artifact));
    assertEquals(want, Publish.publish(staged, stage, finalOut.toAbsolutePath()),
        "publish returns the staged digest");
    assertEquals(want, Resources.sha256Hex(finalOut), "published bytes carry the digest");
    assertTrue(!Files.exists(stage), "publish stage removed");
    System.out.println("positive discover+publish: bound archive, atomic rename, true digest");
  }

  // -- negative: fail-open archive, fail-closed hashes and docs -----------

  /** Every archive mismatch falls back to absent, never throws. */
  private static void negativeDiscoverRefusals(Path scratch, Path schema) throws Exception {
    FakeHome home = FakeHome.create(scratch, 4, schema);
    String jarSha = Resources.sha256Hex(home.jar);
    String indexSha = Resources.sha256Hex(home.resources.bootlibIndex());
    Map<String, String> tools = Map.of(
        "compiler.jar", home.resources.toolHashes().get("compiler.jar"),
        "frontend", home.resources.toolHashes().get("frontend"));
    home.writeManifest("boot-archive-manifest/2", jarSha, indexSha, tools);
    assertTrue(BootArchive.discover(home.resources).isPresent(), "baseline present");
    // Tampered jar bytes against the recorded sidecar.
    Files.write(home.jar, new byte[] {1, 2, 3, 4}, java.nio.file.StandardOpenOption.APPEND);
    assertEquals(java.util.Optional.empty(), BootArchive.discover(home.resources),
        "tampered jar refuses open");
    System.out.println("tampered jar refuses open");
    Files.write(home.jar, home.jarBytes);
    assertTrue(BootArchive.discover(home.resources).isPresent(), "restored jar discovers");
    // Wrong manifest version.
    home.writeManifest("boot-archive-manifest/1", jarSha, indexSha, tools);
    assertEquals(java.util.Optional.empty(), BootArchive.discover(home.resources),
        "wrong manifest version refuses open");
    System.out.println("wrong manifest version refuses open");
    // Missing sidecar.
    home.writeManifest("boot-archive-manifest/2", jarSha, indexSha, tools);
    Files.delete(home.shaFile);
    assertEquals(java.util.Optional.empty(), BootArchive.discover(home.resources),
        "missing sidecar refuses open");
    System.out.println("missing sidecar refuses open");
    Files.writeString(home.shaFile, jarSha + "\n", StandardCharsets.UTF_8);
    // Drifted index.
    Files.write(home.resources.bootlibIndex(), new byte[] {9},
        java.nio.file.StandardOpenOption.APPEND);
    assertEquals(java.util.Optional.empty(), BootArchive.discover(home.resources),
        "drifted index refuses open");
    System.out.println("drifted index refuses open");
    // Producer binding skew.
    Files.write(home.resources.bootlibIndex(), home.indexBytes);
    home.writeManifest("boot-archive-manifest/2", jarSha, indexSha,
        Map.of("compiler.jar",
            "0000000000000000000000000000000000000000000000000000000000000000",
            "frontend", tools.get("frontend")));
    assertEquals(java.util.Optional.empty(), BootArchive.discover(home.resources),
        "producer skew refuses open");
    System.out.println("producer skew refuses open");
    // Non-JSON manifest bytes refuse open as well (Json.Refused path).
    Files.write(home.manifestFile, new byte[] {0, 1, 2, 3});
    assertEquals(java.util.Optional.empty(), BootArchive.discover(home.resources),
        "non-JSON manifest refuses open");
    System.out.println("non-JSON manifest refuses open");
    System.out.println("negative discover: 6/6 mismatches resolve to absent");
  }

  /** Missing and changed inputs refuse loudly; null trees are no-ops. */
  private static void negativeHashAndDocRefusals(Path scratch, Path schema) throws Exception {
    Path missing = scratch.resolve("never-written.bin");
    try {
      Resources.sha256Hex(missing);
      throw new IllegalStateException("FAILED missing file hashed without refusal");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("cannot read"),
          "missing file refuses: " + expected.getMessage());
    }
    try {
      DriverPipeline.hashDocuments(List.of(missing));
      throw new IllegalStateException("FAILED hashDocuments accepted a missing doc");
    } catch (IOException expected) {
      System.out.println("missing doc refuses: " + oneLine(expected.getMessage()));
    }
    // Changed boot doc refuses discovery with the pinned message.
    FakeHome home = FakeHome.create(scratch, 3, schema);
    Path victim = home.docDir.resolve("doc-1.jstg.json");
    Files.write(victim, new byte[] {7}, java.nio.file.StandardOpenOption.APPEND);
    try {
      Resources.discover(home.env);
      throw new IllegalStateException("FAILED changed boot doc admitted");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("bootlib doc changed"),
          "changed doc refuses: " + expected.getMessage());
      System.out.println("changed doc refuses: " + oneLine(expected.getMessage()));
    }
    // Missing boot doc refuses with the pinned message.
    Files.delete(home.docDir.resolve("doc-2.jstg.json"));
    try {
      Resources.discover(home.env);
      throw new IllegalStateException("FAILED missing boot doc admitted");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("bootlib doc missing"),
          "missing doc refuses: " + expected.getMessage());
    }
    // Best-effort tree removal tolerates null and absent roots.
    Publish.deleteTree(null);
    Publish.deleteTree(scratch.resolve("never-created-tree"));
    // Record contracts still reject malformed bindings.
    try {
      new Resources.BootDoc(Path.of("/absent").toAbsolutePath(), "NOTHEX");
      throw new IllegalStateException("FAILED BootDoc accepted non-hex sha");
    } catch (IllegalArgumentException expected) {
      System.out.println("BootDoc rejects non-hex: " + oneLine(expected.getMessage()));
    }
    System.out.println("negative refusals: missing/changed inputs fail closed");
  }

  // -- helpers ------------------------------------------------------------

  /** Minimal fake install tree exercising the real discovery entry point. */
  private static final class FakeHome {
    final Path home;
    final Path jar;
    final byte[] jarBytes;
    final Path shaFile;
    final Path manifestFile;
    final Path docDir;
    final byte[] indexBytes;
    final Resources resources;
    final Map<String, String> env;

    private FakeHome(Path home, Path jar, byte[] jarBytes, Path shaFile,
        Path manifestFile, Path docDir, byte[] indexBytes,
        Resources resources, Map<String, String> env) {
      this.home = home;
      this.jar = jar;
      this.jarBytes = jarBytes;
      this.shaFile = shaFile;
      this.manifestFile = manifestFile;
      this.docDir = docDir;
      this.indexBytes = indexBytes;
      this.resources = resources;
      this.env = env;
    }

    static FakeHome create(Path scratch, int docs, Path schema) throws Exception {
      Path home = scratch.resolve("fake-home-" + docs + "-" + System.nanoTime());
      Path lib = home.resolve("libexec").resolve("ghc-jvm");
      Path share = home.resolve("share").resolve("ghc-jvm");
      Files.createDirectories(lib.resolve("frontend").resolve("bin"));
      Files.createDirectories(lib.resolve("jvm").resolve("rts"));
      Files.createDirectories(lib.resolve("deps"));
      Files.createDirectories(lib.resolve("native"));
      Files.createDirectories(lib.resolve("licenses"));
      Files.createDirectories(lib.resolve("schemas"));
      Files.createDirectories(share);
      Path frontend = lib.resolve("frontend").resolve("bin").resolve("ghc-jvm-frontend");
      Path compilerJar = lib.resolve("jvm").resolve("ghc-jvm-compiler.jar");
      Path rtsJar = lib.resolve("jvm").resolve("ghc-jvm-rts.jar");
      Path bcprov = lib.resolve("deps").resolve("bcprov-jdk18on-1.83.jar");
      Path schemaTarget = lib.resolve("schemas").resolve("jstg-v2.schema.json");
      Files.write(frontend, "frontend-bytes".getBytes(StandardCharsets.UTF_8));
      Files.write(compilerJar, patternBytes(1024, 11));
      Files.write(rtsJar, patternBytes(2048, 12));
      Files.write(bcprov, patternBytes(512, 13));
      assertTrue(Files.isRegularFile(schema), "schema source present: " + schema);
      Files.copy(schema, schemaTarget);
      Files.writeString(lib.resolve("jdk-home.txt"), "/nonexistent-jdk\n",
          StandardCharsets.UTF_8);
      Files.writeString(lib.resolve("frontend-tools-path.txt"),
          scratch.toAbsolutePath() + "\n", StandardCharsets.UTF_8);
      Path docDir = share.resolve("docs");
      Files.createDirectories(docDir);
      StringBuilder index = new StringBuilder("{\"schema\":1,\"docs\":[");
      for (int i = 0; i < docs; i++) {
        Path doc = docDir.resolve("doc-" + i + ".jstg.json");
        Files.write(doc, patternBytes(256 + i, 100 + i));
        String sha = Resources.sha256Hex(doc);
        if (i > 0) {
          index.append(',');
        }
        index.append("{\"path\":\"docs/doc-").append(i)
            .append(".jstg.json\",\"sha256\":\"").append(sha).append("\"}");
      }
      index.append("]}");
      Path indexFile = share.resolve("bootlib.index.json");
      byte[] indexBytes = index.toString().getBytes(StandardCharsets.UTF_8);
      Files.write(indexFile, indexBytes);
      Path jar = share.resolve("boot-archive.jar");
      byte[] jarBytes = patternBytes(8192, 0xB007);
      Files.write(jar, jarBytes);
      Path shaFile = share.resolve("boot-archive.jar.sha256");
      Path manifestFile = share.resolve("boot-archive-manifest.json");
      Map<String, String> env = Map.of(
          "GHC_JVM_HOME", home.toAbsolutePath().toString(),
          "JAVA_HOME", "/nonexistent-jdk");
      Resources resources = Resources.discover(env);
      return new FakeHome(home, jar, jarBytes.clone(), shaFile, manifestFile,
          docDir, indexBytes.clone(), resources, env);
    }

    void writeManifest(String version, String jarSha, String indexSha,
        Map<String, String> producerInputs) throws Exception {
      StringBuilder inputs = new StringBuilder("[");
      boolean first = true;
      for (Map.Entry<String, String> entry : producerInputs.entrySet()) {
        if (!first) {
          inputs.append(',');
        }
        first = false;
        inputs.append("{\"name\":\"").append(entry.getKey())
            .append("\",\"sha256\":\"").append(entry.getValue()).append("\"}");
      }
      inputs.append(']');
      // Canonical JSON (see ghcjvm.rts.Json): object keys sort ascending
      // ("archive" < "index" < "manifest" < "producer_inputs").
      String manifest = "{\"archive\":{\"sha256\":\"" + jarSha
          + "\"},\"index\":{\"sha256\":\"" + indexSha + "\"},\"manifest\":\""
          + version + "\",\"producer_inputs\":" + inputs + "}";
      Files.write(manifestFile, manifest.getBytes(StandardCharsets.UTF_8));
      Files.writeString(shaFile, jarSha + "\n", StandardCharsets.UTF_8);
    }
  }

  /** Deterministic filler bytes (no benchmark kernels: opaque hash input). */
  private static byte[] patternBytes(int size, long seed) {
    byte[] bytes = new byte[size];
    long state = seed & 0xFFFFFFFFL;
    for (int i = 0; i < size; i++) {
      state = (state * 1103515245L + 12345L) & 0x7FFFFFFFL;
      bytes[i] = (byte) (state >>> 16);
    }
    return bytes;
  }

  /** Repo root resolved upward from the working directory. */
  private static Path repoRoot() {
    Path dir = Path.of("").toAbsolutePath();
    for (int i = 0; i < 8 && dir != null; i++) {
      if (Files.isRegularFile(
          dir.resolve("jvm/compiler/src/ghcjvm/compiler/driver/Resources.java"))) {
        return dir;
      }
      dir = dir.getParent();
    }
    throw new IllegalStateException(
        "cannot locate repo root from " + Path.of("").toAbsolutePath());
  }

  private static String oneLine(String text) {
    if (text == null || text.isEmpty()) {
      return "(no message)";
    }
    String line = text.contains("\n") ? text.substring(0, text.indexOf('\n')) : text;
    return line.length() <= 300 ? line : line.substring(0, 300);
  }

  private static void assertTrue(boolean condition, String label) {
    if (!condition) {
      throw new IllegalStateException("FAILED: " + label);
    }
  }

  private static void assertEquals(Object want, Object got, String label) {
    if (!Objects.equals(want, got)) {
      throw new IllegalStateException(
          "FAILED " + label + ": want=" + want + " got=" + got);
    }
  }

  private static void deleteTree(Path root) throws Exception {
    if (root == null || !Files.exists(root)) {
      return;
    }
    try (var walk = Files.walk(root)) {
      for (Path path :
          walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(path);
      }
    }
  }
}
