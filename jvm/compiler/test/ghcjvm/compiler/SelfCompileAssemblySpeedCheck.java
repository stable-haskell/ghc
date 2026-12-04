// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * Link/jar-assembly throughput audit for the {@code perf-self-compile-b2}
 * P0 slice: the allocation-free entry screening, the digest-reuse and
 * streaming assembly paths in {@link JarAsm}, plus the bounded-memory
 * validation in {@link AssembleExecutable}.
 *
 * <p>Every leg is load-independent (entry-name algebra, digest equality,
 * artifact byte-identity, refusal contracts) so the check is deterministic
 * on a shared host; wall-clock throughput is measured by the Python triad
 * on real compiler outputs. See Note [Allocation-Free Entry Screening],
 * Note [Assembly Digest Reuse], and Note [Assembly Streaming] in {@link
 * JarAsm}, and Note [Assembly Throughput] in {@link AssembleExecutable},
 * for the enforced contracts.
 *
 * <p>Failing-first: against pre-change {@code JarAsm} classes the
 * digest legs fail (the {@code assembleAndSha256} overload does not
 * exist) while the screening and refusal legs still pass.
 */
public final class SelfCompileAssemblySpeedCheck {
  private SelfCompileAssemblySpeedCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  /** Entry screening: normalization algebra and zero behavior drift. */
  private static void screening() throws Exception {
    check("normalize plain", "a/b".equals(JarAsm.normalizeEntryName("a/b", "probe")));
    check("normalize dot", "a/b".equals(JarAsm.normalizeEntryName("a/./b", "probe")));
    check("normalize empty-segments", "a/b".equals(JarAsm.normalizeEntryName("a//b", "probe")));
    check("normalize leading-dot", "a".equals(JarAsm.normalizeEntryName("./a", "probe")));
    check("normalize trailing-dot", "a".equals(JarAsm.normalizeEntryName("a/.", "probe")));
    check("normalize trailing-slash", "a".equals(JarAsm.normalizeEntryName("a/", "probe")));
    check("normalize versioned",
        "META-INF/versions/11/a/B.class"
            .equals(JarAsm.normalizeEntryName("META-INF/versions/./11//a/B.class", "probe")));
    for (String bad : new String[] {"", ".", "./", "/.", "a/.."}) {
      boolean refused = false;
      try {
        JarAsm.normalizeEntryName(bad, "probe");
      } catch (IllegalStateException e) {
        refused = e.getMessage().contains("empty after normalization");
      }
      // "a/.." keeps a live segment, so it normalizes instead of refusing.
      check("normalize " + (bad.equals("a/..") ? "keeps-live" : "refuses-empty") + " <" + bad + ">",
          bad.equals("a/..")
              ? "a/..".equals(JarAsm.normalizeEntryName(bad, "probe"))
              : refused);
    }
    // Rootedness is enforced by the assembler on hostile spellings.
    Path work = Files.createTempDirectory("selfcompile-screen");
    try {
      Path classes = work.resolve("classes");
      Path rts = work.resolve("rts");
      Files.createDirectories(classes);
      Files.createDirectories(rts);
      Files.write(classes.resolve("A.class"), new byte[] {(byte) 0xCA, (byte) 0xFE});
      Files.write(rts.resolve("R.class"), new byte[] {(byte) 0xCA, (byte) 0xFE});
      EntryRecord entry = EntryRecord.forMain("Main", true);
      Path evilDep = work.resolve("evil.jar");
      try (var out = Files.newOutputStream(evilDep);
          var zip = new ZipOutputStream(out)) {
        ZipEntry evil = new ZipEntry("../evil.txt");
        zip.putNextEntry(evil);
        zip.write(new byte[] {1});
        zip.closeEntry();
      }
      boolean refused = false;
      try {
        JarAsm.assemble(classes, rts, List.of(evilDep), entry, null, null, work.resolve("out.jar"));
      } catch (IllegalStateException e) {
        refused = e.getMessage().contains("escapes");
      }
      check("unsafe dep entry refuses", refused);
    } finally {
      deleteTree(work);
    }
  }

  /** Digest reuse: one write path, identical bytes, identical hash. */
  private static void digestReuse() throws Exception {
    Path work = Files.createTempDirectory("selfcompile-digest");
    try {
      Path classes = work.resolve("classes");
      Path rts = work.resolve("rts");
      Files.createDirectories(classes.resolve("hs/p"));
      Files.createDirectories(rts.resolve("ghcjvm/rts"));
      Files.write(classes.resolve("hs/p/Main.class"), new byte[] {(byte) 0xCA, (byte) 0xFE, 1, 2, 3});
      Files.write(rts.resolve("ghcjvm/rts/Code.class"),
          new byte[] {(byte) 0xCA, (byte) 0xFE, 4, 5, 6, 7});
      EntryRecord entry = EntryRecord.forMain("Main", true);
      Path plain = work.resolve("plain.jar");
      Path hashed = work.resolve("hashed.jar");
      JarAsm.assemble(classes, rts, List.of(), entry, null, null, plain);
      String sha;
      try {
        sha = JarAsm.assembleAndSha256(classes, rts, List.of(), entry, null, null, hashed);
      } catch (NoSuchMethodError e) {
        check("assembleAndSha256 exists", false);
        return;
      }
      check("assembleAndSha256 exists", true);
      check("digest path byte-identical",
          java.util.Arrays.equals(Files.readAllBytes(plain), Files.readAllBytes(hashed)));
      byte[] raw = Files.readAllBytes(hashed);
      String independent =
          HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(raw));
      check("digest matches independent SHA-256", independent.equals(sha));
      // Signing material, manifests, and module descriptors never ship.
      Path sigDep = work.resolve("sig.jar");
      try (var out = Files.newOutputStream(sigDep);
          var zip = new ZipOutputStream(out)) {
        putEntry(zip, "lib/A.class", new byte[] {9, 9});
        putEntry(zip, "META-INF/MANIFEST.MF", new byte[] {8});
        putEntry(zip, "META-INF/x.SF", new byte[] {7});
        putEntry(zip, "META-INF/x.sf", new byte[] {7});
        putEntry(zip, "META-INF/y.DSA", new byte[] {7});
        putEntry(zip, "META-INF/y.RSA", new byte[] {7});
        putEntry(zip, "META-INF/y.EC", new byte[] {7});
        putEntry(zip, "module-info.class", new byte[] {6});
      }
      Path merged = work.resolve("merged.jar");
      JarAsm.assemble(classes, rts, List.of(sigDep), entry, null, null, merged);
      List<String> names = JarAsm.verify(merged);
      check("dep class merged", names.contains("lib/A.class"));
      check("dep manifest replaced", names.contains("META-INF/MANIFEST.MF"));
      for (String stale : new String[] {
          "META-INF/x.SF", "META-INF/x.sf", "META-INF/y.DSA", "META-INF/y.RSA",
          "META-INF/y.EC", "module-info.class"}) {
        check("stale " + stale + " stripped", !names.contains(stale));
      }
      // Duplicates refuse fail-closed with attribution.
      Files.createDirectories(rts.resolve("hs/p"));
      Files.write(rts.resolve("hs/p/Main.class"), new byte[] {5});
      boolean dup = false;
      try {
        JarAsm.assemble(classes, rts, List.of(), entry, null, null, work.resolve("dup.jar"));
      } catch (IllegalStateException e) {
        dup = e.getMessage().contains("duplicate zip entry");
      }
      check("duplicate refuses", dup);
    } finally {
      deleteTree(work);
    }
  }

  private static void putEntry(ZipOutputStream zip, String name, byte[] bytes) throws Exception {
    ZipEntry entry = new ZipEntry(name);
    zip.putNextEntry(entry);
    zip.write(bytes);
    zip.closeEntry();
  }

  /** Validation stays fail-closed on the bounded-memory path. */
  private static void validationClosed() throws Exception {
    Path work = Files.createTempDirectory("selfcompile-validate");
    try {
      // Generated classes without any link namespace refuse (same
      // diagnostic as the historical retaining implementation).
      Path stage = work.resolve("stage");
      Files.createDirectories(stage.resolve("hs/p"));
      Files.write(stage.resolve("hs/p/Main.class"), new byte[] {(byte) 0xCA, (byte) 0xFE});
      boolean refused = false;
      try {
        AssembleExecutable.checkProgramJar(stageJar(work, stage));
      } catch (Exception e) {
        refused = true;
      }
      check("namespace-less program refuses", refused);
    } finally {
      deleteTree(work);
    }
  }

  /**
   * Pack a stage dir into a program jar the way {@code Main --jar} would
   * (entries plus no metadata), for the {@code checkProgramJar} leg.
   */
  private static Path stageJar(Path work, Path stage) throws Exception {
    Path jar = work.resolve("program.jar");
    try (var out = Files.newOutputStream(jar);
        var zip = new ZipOutputStream(out);
        var walk = Files.walk(stage)) {
      for (Path file : walk.filter(Files::isRegularFile).sorted().toList()) {
        String name = stage.relativize(file).toString().replace(java.io.File.separatorChar, '/');
        ZipEntry entry = new ZipEntry(name);
        zip.putNextEntry(entry);
        zip.write(Files.readAllBytes(file));
        zip.closeEntry();
      }
    }
    return jar;
  }

  /** Shared-core concurrency: parallel assemblies agree byte-for-byte. */
  private static void concurrentStable() throws Exception {
    Path work = Files.createTempDirectory("selfcompile-concurrent");
    try {
      Path classes = work.resolve("classes");
      Path rts = work.resolve("rts");
      Files.createDirectories(classes);
      Files.createDirectories(rts);
      Files.write(classes.resolve("A.class"), new byte[] {(byte) 0xCA, (byte) 0xFE, 1});
      Files.write(rts.resolve("R.class"), new byte[] {(byte) 0xCA, (byte) 0xFE, 2});
      EntryRecord entry = EntryRecord.forMain("Main", true);
      List<Callable<byte[]>> tasks = new ArrayList<>();
      for (int i = 0; i < 8; i++) {
        tasks.add(() -> {
          Path out = Files.createTempFile(work, "conc-", ".jar");
          JarAsm.assembleAndSha256(classes, rts, List.of(), entry, null, null, out);
          return Files.readAllBytes(out);
        });
      }
      ExecutorService pool = Executors.newFixedThreadPool(8);
      List<Future<byte[]>> done = pool.invokeAll(tasks);
      pool.shutdown();
      byte[] first = done.get(0).get();
      boolean same = true;
      for (int i = 1; i < done.size(); i++) {
        same &= java.util.Arrays.equals(first, done.get(i).get());
      }
      check("concurrent assemblies identical", same);
    } catch (NoSuchMethodError e) {
      check("concurrent assemblies identical (assembleAndSha256 runs)", false);
    } finally {
      deleteTree(work);
    }
  }

  private static void deleteTree(Path root) throws Exception {
    if (!Files.exists(root)) {
      return;
    }
    try (var walk = Files.walk(root)) {
      for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }

  /** Multi-release version admission parity (in-place scan vs split+parseInt outcomes). */
  private static void versionedParity() throws Exception {
    Path work = Files.createTempDirectory("selfcompile-versioned");
    try {
      Path classes = work.resolve("classes");
      Path rts = work.resolve("rts");
      Files.createDirectories(classes);
      Files.createDirectories(rts);
      Files.write(classes.resolve("A.class"), new byte[] {(byte) 0xCA, (byte) 0xFE});
      Files.write(rts.resolve("R.class"), new byte[] {(byte) 0xCA, (byte) 0xFE});
      EntryRecord entry = EntryRecord.forMain("Main", true);
      // Admitted spellings: 9, 11, explicit "+", and zero-padded
      // (parseInt accepts leading zeros and "+").
      for (String version : new String[] {"9", "11", "+9", "00000000009"}) {
        Path dep = work.resolve("v" + version.replace("+", "p") + ".jar");
        try (var out = Files.newOutputStream(dep);
            var zip = new ZipOutputStream(out)) {
          putEntry(zip, "META-INF/versions/" + version + "/V.class", new byte[] {1});
        }
        Path jar = work.resolve("vout-" + version.replace("+", "p") + ".jar");
        JarAsm.assemble(classes, rts, List.of(dep), entry, null, null, jar);
        check("versioned " + version + " admitted",
            JarAsm.verify(jar).contains("META-INF/versions/" + version + "/V.class"));
      }
      // Refused spellings: below 9, negative, non-numeric, overflow
      // past int range, and missing field (all fail closed as
      // ".class outside the rooted class tree").
      for (String version : new String[] {"8", "-9", "x", "99999999999", ""}) {
        Path dep = work.resolve("bad-" + (version.isEmpty() ? "empty" : version) + ".jar");
        String name = version.isEmpty()
            ? "META-INF/versions//V.class"
            : "META-INF/versions/" + version + "/V.class";
        try (var out = Files.newOutputStream(dep);
            var zip = new ZipOutputStream(out)) {
          putEntry(zip, name, new byte[] {1});
        }
        boolean refused = false;
        try {
          JarAsm.assemble(classes, rts, List.of(dep), entry, null, null,
              work.resolve("bad-out.jar"));
        } catch (IllegalStateException e) {
          refused = e.getMessage().contains("outside the rooted class tree");
        }
        check("versioned <" + version + "> refuses", refused);
      }
    } finally {
      deleteTree(work);
    }
  }

  /** Streaming assembly: file-backed native/license entries ship byte-identical. */
  private static void streamingFileEntries() throws Exception {
    Path work = Files.createTempDirectory("selfcompile-stream");
    try {
      Path classes = work.resolve("classes");
      Path rts = work.resolve("rts");
      Path nativeDir = work.resolve("native");
      Path licenses = work.resolve("licenses");
      Files.createDirectories(classes.resolve("hs/p"));
      Files.createDirectories(rts.resolve("ghcjvm/rts"));
      Files.createDirectories(nativeDir.resolve("lib"));
      Files.createDirectories(licenses.resolve("texts"));
      Files.write(classes.resolve("hs/p/Main.class"),
          new byte[] {(byte) 0xCA, (byte) 0xFE, 1, 2, 3});
      Files.write(rts.resolve("ghcjvm/rts/Code.class"),
          new byte[] {(byte) 0xCA, (byte) 0xFE, 4, 5, 6, 7});
      Files.write(nativeDir.resolve("native.json"), new byte[] {'{', '}'});
      byte[] blob = new byte[70000];
      for (int i = 0; i < blob.length; i++) {
        blob[i] = (byte) (i * 31 + 7);
      }
      Files.write(nativeDir.resolve("lib/big.so"), blob);
      Files.write(licenses.resolve("texts/NOTICE"), new byte[] {'o', 'k'});
      EntryRecord entry = EntryRecord.forMain("Main", true);
      Path plain = work.resolve("plain.jar");
      Path hashed = work.resolve("hashed.jar");
      JarAsm.assemble(classes, rts, List.of(), entry, nativeDir, licenses, plain);
      String sha = JarAsm.assembleAndSha256(classes, rts, List.of(), entry, nativeDir, licenses,
          hashed);
      check("streamed paths byte-identical",
          java.util.Arrays.equals(Files.readAllBytes(plain), Files.readAllBytes(hashed)));
      byte[] raw = Files.readAllBytes(hashed);
      String independent =
          HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(raw));
      check("streamed digest matches independent SHA-256", independent.equals(sha));
      try (var jar = new java.util.zip.ZipFile(hashed.toFile())) {
        byte[] roundTrip = jar.getInputStream(jar.getEntry("NATIVE/lib/big.so")).readAllBytes();
        check("streamed large entry round-trips", java.util.Arrays.equals(blob, roundTrip));
        List<String> names = JarAsm.verify(hashed);
        check("native.json mapped", names.contains("META-INF/ghcjvm/native.json"));
        check("license mapped", names.contains("META-INF/ghcjvm/licenses/texts/NOTICE"));
      }
    } finally {
      deleteTree(work);
    }
  }

  /** Runs every section. Returns the failure count. */
  public static int run() {
    checks = 0;
    failures = 0;
    // LinkageError is caught alongside Exception so a pre-change
    // classpath (missing the new overloads) reports failing legs
    // instead of crashing the harness.
    try {
      screening();
    } catch (Exception | LinkageError e) {
      check("screening section runs: " + e, false);
    }
    try {
      versionedParity();
    } catch (Exception | LinkageError e) {
      check("versioned section runs: " + e, false);
    }
    try {
      streamingFileEntries();
    } catch (Exception | LinkageError e) {
      check("streaming section runs: " + e, false);
    }
    try {
      digestReuse();
    } catch (Exception | LinkageError e) {
      check("digest section runs: " + e, false);
    }
    try {
      validationClosed();
    } catch (Exception | LinkageError e) {
      check("validation section runs: " + e, false);
    }
    try {
      concurrentStable();
    } catch (Exception | LinkageError e) {
      check("concurrency section runs: " + e, false);
    }
    System.out.println("checks=" + checks + " failures=" + failures);
    return failures;
  }

  public static void main(String[] args) {
    if (run() != 0) {
      System.exit(1);
    }
  }
}
