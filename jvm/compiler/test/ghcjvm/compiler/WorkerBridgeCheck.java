// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Native-worker bridge substitution probes.
 *
 * <p>Frozen seam (asserted exactly): a sidecar sibling {@code
 * <doc>.worker.json} with exact keys {@code
 * worker/doc_sha256/source_sha256/t1} selects one worker by full
 * identity; the T1 must be exactly {@code (param 0) (const 1) (add 0
 * 1)} with root 2 and the worker short name; the document hash must
 * match the compiled bytes. Absent sidecar: the reference route
 * lowers the binding with no receipt. Present-but-invalid sidecar:
 * the module fails loudly. Wrong worker identity: no substitution
 * (reference route, no receipt, no refusal).
 *
 * <p>The Ok fixture entry is the byte-shape of the real O1 {@code
 * $wplusOne} worker (bare primop op, raw-word formal); only the
 * binder identity is renamed. Self-contained gate entry with {@code
 * main}: nonzero exit on any failure.
 */
public final class WorkerBridgeCheck {
  private WorkerBridgeCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok worker-bridge: " + name);
    } else {
      System.out.println("FAIL worker-bridge: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Path workerFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/worker-bridge/" + name);
  }

  static String sha256Hex(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  static String sidecarName(String docName) {
    return docName.endsWith(".jstg.json")
        ? docName.substring(0, docName.length() - ".jstg.json".length()) + ".worker.json"
        : docName + ".worker.json";
  }

  static Map<String, byte[]> compileJar(Path src, String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    Path jstg = dir.resolve(src.getFileName());
    Files.copy(src, jstg);
    Path sibling = src.toAbsolutePath().getParent().resolve(sidecarName(src.getFileName().toString()));
    if (Files.isRegularFile(sibling)) {
      Files.copy(sibling, dir.resolve(sibling.getFileName()));
    }
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return jarFiles;
  }

  static void writeSidecar(Path dir, String docName, String workerJson, String docSha,
      String sourceSha, String t1) throws Exception {
    String side = sidecarName(docName);
    String json = "{\"doc_sha256\":" + Json.render(docSha)
        + ",\"source_sha256\":" + Json.render(sourceSha)
        + ",\"t1\":" + Json.render(t1)
        + ",\"worker\":" + workerJson + "}";
    Files.writeString(dir.resolve(side), json, StandardCharsets.UTF_8);
  }

  static final String WORKER =
      "{\"module\":\"WorkerOk\",\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"}";
  static final String T1_OK = "(irv0 0 entry (param 0) (const 1) (add 0 1))";
  static final String SOURCE_SHA =
      "0000000000000000000000000000000000000000000000000000000000000000";

  static Path stageFixture(String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    Files.copy(workerFixture("WorkerOk.jstg.json"), dir.resolve("WorkerOk.jstg.json"));
    return dir;
  }

  @SuppressWarnings("unchecked")
  static void assertReceipt(Map<String, byte[]> jar, byte[] docBytes, String t1) throws Exception {
    byte[] receipt = jar.get("META-INF/ghcjvm/lowering-receipt.json");
    byte[] jstg = jar.get("META-INF/ghcjvm/jstg.json");
    check("receipt present", receipt != null, "missing");
    check("jstg bytes present", jstg != null && java.util.Arrays.equals(jstg, docBytes), "mismatch");
    if (receipt == null) {
      return;
    }
    Object parsed = Json.parse(receipt);
    Map<String, Object> m = (Map<String, Object>) parsed;
    check("receipt schema", Integer.valueOf(1).equals(((Number) m.get("schema")).intValue())
        || Long.valueOf(1L).equals(m.get("schema")), String.valueOf(m.get("schema")));
    Map<String, Object> w = (Map<String, Object>) m.get("worker");
    check("receipt worker", "main".equals(w.get("unit")) && "WorkerOk".equals(w.get("module"))
        && "entry".equals(w.get("name")) && "v".equals(w.get("ns")), String.valueOf(w));
    check("receipt doc hash", sha256Hex(docBytes).equals(m.get("doc_sha256")), String.valueOf(m.get("doc_sha256")));
    check("receipt source hash", SOURCE_SHA.equals(m.get("source_sha256")), String.valueOf(m.get("source_sha256")));
    check("receipt t1", t1.equals(m.get("t1")), String.valueOf(m.get("t1")));
    byte[] cls = jar.get(String.valueOf(m.get("class")));
    check("receipt class hash", cls != null && sha256Hex(cls).equals(m.get("class_sha256")),
        String.valueOf(m.get("class_sha256")));
  }

  static void expectModuleFailure(Path jstg, String needle, String label) {
    String failed;
    try {
      Main.compile(List.of(jstg));
      failed = null;
    } catch (Exception e) {
      failed = String.valueOf(e.getMessage());
    }
    check(label, failed != null && failed.contains(needle), String.valueOf(failed));
  }

  static void workerBridge() throws Exception {
    Path dir = stageFixture("worker-ok-");
    Path jstg = dir.resolve("WorkerOk.jstg.json");
    byte[] docBytes = Files.readAllBytes(jstg);
    Map<String, byte[]> jar = compileJar(jstg, "worker-noref-");
    String manifest = jar.get("hs/main/WorkerOk.link.json") == null ? null
        : new String(jar.get("hs/main/WorkerOk.link.json"), StandardCharsets.UTF_8);
    check("no-sidecar admits", manifest != null && !manifest.contains("refused"),
        String.valueOf(manifest));
    check("no-sidecar emits no receipt", !jar.containsKey("META-INF/ghcjvm/lowering-receipt.json")
        && !jar.containsKey("META-INF/ghcjvm/jstg.json"), jar.keySet().toString());
    Object entry = new Linker(jar).link("WorkerOk", "entry", 1, List.of("int"), List.of("int"));
    check("no-sidecar links", entry != null, "entry is null");

    Path dir2 = stageFixture("worker-sub-");
    Path jstg2 = dir2.resolve("WorkerOk.jstg.json");
    byte[] docBytes2 = Files.readAllBytes(jstg2);
    writeSidecar(dir2, "WorkerOk.jstg.json", WORKER, sha256Hex(docBytes2), SOURCE_SHA, T1_OK);
    Map<String, byte[]> jar2 = compileJar(jstg2, "worker-sub-");
    String manifest2 = new String(jar2.get("hs/main/WorkerOk.link.json"), StandardCharsets.UTF_8);
    check("substituted admits", !manifest2.contains("refused"), manifest2);
    byte[] code = jar2.get("hs/main/WorkerOk.class");
    check("substituted class emitted", code != null && code.length > 100, "missing class bytes");
    assertReceipt(jar2, docBytes2, T1_OK);
    Object entry2 = new Linker(jar2).link("WorkerOk", "entry", 1, List.of("int"), List.of("int"));
    check("substituted links", entry2 != null, "entry is null");

    Path dir3 = stageFixture("worker-decoy-");
    Path jstg3 = dir3.resolve("WorkerOk.jstg.json");
    byte[] docBytes3 = Files.readAllBytes(jstg3);
    writeSidecar(dir3, "WorkerOk.jstg.json",
        "{\"module\":\"WorkerOk\",\"name\":\"other\",\"ns\":\"v\",\"unit\":\"main\"}",
        sha256Hex(docBytes3), SOURCE_SHA, "(irv0 0 other (param 0) (const 1) (add 0 1))");
    Map<String, byte[]> jar3 = compileJar(jstg3, "worker-decoy-");
    check("wrong identity falls back without receipt",
        !jar3.containsKey("META-INF/ghcjvm/lowering-receipt.json"), jar3.keySet().toString());

    Path dir4 = stageFixture("worker-stale-");
    Path jstg4 = dir4.resolve("WorkerOk.jstg.json");
    writeSidecar(dir4, "WorkerOk.jstg.json", WORKER,
        "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff", SOURCE_SHA, T1_OK);
    expectModuleFailure(jstg4, "doc hash mismatch", "stale sidecar fails module");

    Path dir5 = stageFixture("worker-x2-");
    Path jstg5 = dir5.resolve("WorkerOk.jstg.json");
    byte[] docBytes5 = Files.readAllBytes(jstg5);
    writeSidecar(dir5, "WorkerOk.jstg.json", WORKER, sha256Hex(docBytes5), SOURCE_SHA,
        "(irv0 0 entry (param 0) (const 2) (add 0 1))");
    expectModuleFailure(jstg5, "not the gated x+1 worker", "x+2 T1 fails module");

    Path dir6 = stageFixture("worker-badjson-");
    Path jstg6 = dir6.resolve("WorkerOk.jstg.json");
    Files.writeString(dir6.resolve("WorkerOk.worker.json"), "{nope", StandardCharsets.UTF_8);
    expectModuleFailure(jstg6, "refused", "malformed sidecar fails module");
  }

  /** Runs the bridge section. Exits nonzero on any failure. */
  public static void main(String[] args) {
    try {
      workerBridge();
    } catch (Exception e) {
      check("bridge section runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WorkerBridgeCheck: all checks passed");
    } else {
      System.out.println("WorkerBridgeCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
