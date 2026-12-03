// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Intake-throughput audit for the {@code perf-bytecode-emit-cold} P0 slice:
 * the single-hash document intake in {@link DocMemo} and the buffered,
 * re-sort-free program-jar write in {@link Main#writeJar}.
 *
 * <p>Every leg is load-independent (hash equality, memo identity, jar
 * byte-identity, refusal contracts) so the check is deterministic on a
 * shared host; wall-clock compile throughput is measured by the Python
 * triad on real multi-module JSTG inputs. See
 * Note [Intake Memo Hash Reuse] in DocMemo and
 * Note [Program JAR Write Throughput] in Main.
 *
 * <p>Failing-first: against pre-change {@code DocMemo} classes the API
 * legs fail (no {@code hashOf}, no two-arg {@code parse}/{@code optimize},
 * no cached digest) and the memo-identity legs fail downstream, while the
 * refusal legs still pass.
 */
public final class DocMemoIntakeCheck {
  private DocMemoIntakeCheck() {}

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

  /** Minimal canonical empty-module document for the given module identity. */
  private static byte[] probeDoc(String unit, String name) {
    // Canonical JSON: code-point-sorted keys, no whitespace outside strings.
    String json = "{\"bindings\":[],\"constructors\":[],\"externals\":[],\"format\":\"jstg\","
        + "\"interface\":{\"hash\":\"00000000000000000000000000000000\",\"imports\":[]},"
        + "\"module\":{\"name\":\"" + name + "\",\"unit\":\"" + unit + "\"},"
        + "\"opt\":\"-O1\",\"opt_flags\":[],"
        + "\"producer\":{\"frontend\":\"ghc-jvm-frontend\",\"ghc\":\"9.14\"},"
        + "\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
        + "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\",\"word_bits\":64},"
        + "\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}";
    return json.getBytes(StandardCharsets.UTF_8);
  }

  private static final byte[] DOC_A = probeDoc("probe", "Probe");
  private static final byte[] DOC_B = probeDoc("probe", "ProbeB");

  /** Independent oracle: fresh JCA lookup plus fresh HexFormat per hash. */
  private static String directHex(byte[] bytes) throws Exception {
    java.security.MessageDigest digest =
        java.security.MessageDigest.getInstance("SHA-256");
    return java.util.HexFormat.of().formatHex(digest.digest(bytes));
  }

  private static void apiPresent() {
    try {
      check("hashOf present",
          DocMemo.class.getDeclaredMethod("hashOf", byte[].class) != null);
    } catch (ReflectiveOperationException e) {
      check("hashOf present", false);
    }
    try {
      check("parse(bytes,hash) present",
          DocMemo.class.getDeclaredMethod("parse", byte[].class, String.class) != null);
    } catch (ReflectiveOperationException e) {
      check("parse(bytes,hash) present", false);
    }
    try {
      check("optimize(parsed,hash,spec,ctx) present",
          DocMemo.class.getDeclaredMethod("optimize", Doc.class, String.class,
              String.class, OptCtx.class) != null);
    } catch (ReflectiveOperationException e) {
      check("optimize(parsed,hash,spec,ctx) present", false);
    }
    try {
      check("SHA256_CACHED present",
          DocMemo.class.getDeclaredField("SHA256_CACHED") != null);
    } catch (ReflectiveOperationException e) {
      check("SHA256_CACHED present", false);
    }
    try {
      check("HEX present", DocMemo.class.getDeclaredField("HEX") != null);
    } catch (ReflectiveOperationException e) {
      check("HEX present", false);
    }
  }

  private static void hashContracts() {
    try {
      String first = DocMemo.hashOf(DOC_A);
      String second = DocMemo.hashOf(DOC_A);
      check("hashOf deterministic", first.equals(second));
      check("hashOf matches independent oracle", first.equals(directHex(DOC_A)));
      check("hashOf distinguishes documents", !first.equals(DocMemo.hashOf(DOC_B)));
      check("hashOf is 64 lowercase hex", first.matches("[0-9a-f]{64}"));
    } catch (Throwable t) {
      check("hash contracts run: " + t.getClass().getSimpleName(), false);
    }
  }

  private static void memoIdentity() {
    try {
      String hash = DocMemo.hashOf(DOC_A);
      Doc oneArg = DocMemo.parse(DOC_A);
      Doc twoArg = DocMemo.parse(DOC_A, hash);
      check("parse memoized (==)", oneArg == DocMemo.parse(DOC_A));
      check("parse one-arg shares two-arg memo", oneArg == twoArg);
      Doc other = DocMemo.parse(DOC_B);
      check("distinct documents stay distinct", other != oneArg
          && other.module().equals("ProbeB")
          && oneArg.module().equals("Probe"));
      check("re-parse returns shared instance", DocMemo.parse(DOC_A) == oneArg);
      OptCtx ctx = new OptCtx(false, 4);
      Doc optOne = DocMemo.optimize(oneArg, DOC_A, "none", ctx);
      Doc optTwo = DocMemo.optimize(oneArg, hash, "none", new OptCtx(false, 4));
      check("optimize memoized (==)", optOne == DocMemo.optimize(oneArg, DOC_A, "none", ctx));
      check("optimize one-arg shares two-arg memo", optOne == optTwo);
    } catch (Throwable t) {
      check("memo identity runs: " + t.getClass().getSimpleName(), false);
    }
  }

  private static void concurrentStable() {
    ExecutorService pool = Executors.newFixedThreadPool(8);
    try {
      String hash = DocMemo.hashOf(DOC_A);
      Doc expected = DocMemo.parse(DOC_A, hash);
      List<Callable<Boolean>> tasks = new ArrayList<>();
      for (int t = 0; t < 8; t++) {
        tasks.add(() -> {
          for (int round = 0; round < 25; round++) {
            Doc p = DocMemo.parse(DOC_A, hash);
            Doc o = DocMemo.optimize(p, hash, "none", new OptCtx(false, 4));
            if (p != expected || o == null) {
              return false;
            }
          }
          return true;
        });
      }
      for (Future<Boolean> f : pool.invokeAll(tasks)) {
        check("intake memo stable under concurrent use", f.get());
      }
    } catch (Throwable t) {
      check("concurrency section runs: " + t.getClass().getSimpleName(), false);
    } finally {
      pool.shutdownNow();
    }
  }

  private static void refusalsClosed() {
    byte[] truncated = new byte[DOC_A.length / 2];
    System.arraycopy(DOC_A, 0, truncated, 0, truncated.length);
    boolean refusedTwice = false;
    try {
      try {
        DocMemo.parse(truncated);
      } catch (Json.Refused first) {
        try {
          DocMemo.parse(truncated);
        } catch (Json.Refused second) {
          refusedTwice = true;
        }
      }
      check("truncated document refuses and is never cached", refusedTwice);
    } catch (Throwable t) {
      check("truncated refusal runs: " + t.getClass().getSimpleName(), false);
    }
    try {
      DocMemo.parse("not json".getBytes(StandardCharsets.UTF_8));
      check("non-JSON refuses", false);
    } catch (Json.Refused expected) {
      check("non-JSON refuses", true);
    } catch (Throwable t) {
      check("non-JSON refuses (threw " + t.getClass().getSimpleName() + ")", false);
    }
    try {
      DocMemo.parse(DOC_A);
      check("valid document still parses after refusals", true);
    } catch (Throwable t) {
      check("valid document still parses after refusals", false);
    }
  }

  private static Map<String, byte[]> sampleEntries() {
    Map<String, byte[]> entries = new TreeMap<>();
    byte[] cls = {(byte) 0xCA, (byte) 0xFE, (byte) 0xBA, (byte) 0xBE, 0, 1, 2, 3};
    entries.put("hs/probe/Probe.class", cls);
    entries.put("hs/probe/Probe.link.json", "{\"module\":\"Probe\"}".getBytes(StandardCharsets.UTF_8));
    entries.put("hs/probe/Aux.class", cls);
    return entries;
  }

  /** The pre-change algorithm: unbuffered sink over a fresh re-sort copy. */
  private static void referenceWriteJar(Path jar, Map<String, byte[]> entries) throws Exception {
    Path parent = jar.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Path tmp = Files.createTempFile(parent, "ref-", ".tmp");
    try {
      try (java.io.OutputStream os = Files.newOutputStream(tmp);
          ZipOutputStream zip = new ZipOutputStream(os)) {
        for (Map.Entry<String, byte[]> e : new TreeMap<>(entries).entrySet()) {
          ZipEntry z = new ZipEntry(e.getKey());
          z.setTimeLocal(Main.ENTRY_TIME);
          zip.putNextEntry(z);
          zip.write(e.getValue());
          zip.closeEntry();
        }
      }
      Files.move(tmp, jar, java.nio.file.StandardCopyOption.REPLACE_EXISTING,
          java.nio.file.StandardCopyOption.ATOMIC_MOVE);
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  private static List<String> zipOrder(Path jar) throws Exception {
    List<String> names = new ArrayList<>();
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      var entries = zip.entries();
      while (entries.hasMoreElements()) {
        names.add(entries.nextElement().getName());
      }
    }
    return names;
  }

  private static void writeJarContracts() {
    try {
      Path work = Files.createTempDirectory("intake-writejar-");
      try {
        Map<String, byte[]> sorted = sampleEntries();
        Path actual = work.resolve("actual.jar");
        Main.writeJar(actual, sorted);
        Path reference = work.resolve("reference.jar");
        referenceWriteJar(reference, sorted);
        check("writeJar matches unbuffered re-sort reference bytes",
            java.util.Arrays.equals(Files.readAllBytes(actual), Files.readAllBytes(reference)));
        check("writeJar emits sorted order",
            zipOrder(actual).equals(new ArrayList<>(sorted.keySet())));
        // Unsorted input still sorts (slow path preserves exact behavior).
        Map<String, byte[]> shuffled = new LinkedHashMap<>();
        List<Map.Entry<String, byte[]>> flipped = new ArrayList<>(sorted.entrySet());
        java.util.Collections.reverse(flipped);
        for (Map.Entry<String, byte[]> e : flipped) {
          shuffled.put(e.getKey(), e.getValue());
        }
        Path fromUnsorted = work.resolve("unsorted.jar");
        Main.writeJar(fromUnsorted, shuffled);
        check("writeJar sorts unsorted maps",
            java.util.Arrays.equals(Files.readAllBytes(fromUnsorted), Files.readAllBytes(reference)));
        // Custom-comparator maps still sort naturally (no aliasing).
        Map<String, byte[]> reversed = new TreeMap<>(java.util.Collections.reverseOrder());
        reversed.putAll(sorted);
        Path fromReversed = work.resolve("reversed.jar");
        Main.writeJar(fromReversed, reversed);
        check("writeJar sorts custom-comparator maps naturally",
            java.util.Arrays.equals(Files.readAllBytes(fromReversed), Files.readAllBytes(reference)));
        Path again = work.resolve("again.jar");
        Main.writeJar(again, sorted);
        check("writeJar deterministic",
            java.util.Arrays.equals(Files.readAllBytes(again), Files.readAllBytes(actual)));
      } finally {
        try (var walk = Files.walk(work)) {
          for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
            Files.deleteIfExists(p);
          }
        }
      }
    } catch (Throwable t) {
      check("writeJar contracts run: " + t.getClass().getSimpleName(), false);
    }
  }

  /** Runs every section. Returns the failure count. */
  public static int run() {
    checks = 0;
    failures = 0;
    try {
      apiPresent();
    } catch (Exception e) {
      check("api section runs: " + e, false);
    }
    try {
      hashContracts();
    } catch (Exception e) {
      check("hash section runs: " + e, false);
    }
    try {
      memoIdentity();
    } catch (Exception e) {
      check("memo section runs: " + e, false);
    }
    try {
      concurrentStable();
    } catch (Exception e) {
      check("concurrency section runs: " + e, false);
    }
    try {
      refusalsClosed();
    } catch (Exception e) {
      check("refusal section runs: " + e, false);
    }
    try {
      writeJarContracts();
    } catch (Exception e) {
      check("writeJar section runs: " + e, false);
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
