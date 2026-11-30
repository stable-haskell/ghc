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
 * the module fails loudly. A present sidecar selecting no admitted
 * worker (or emitting no substitution) fails the module: only an
 * absent sidecar takes the reference route.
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
    check("receipt keys", m.keySet().equals(java.util.Set.of("schema", "worker", "source_sha256",
        "jstg_sha256", "t1", "emitted_class", "class_sha256")), m.keySet().toString());
    check("receipt schema", Integer.valueOf(1).equals(((Number) m.get("schema")).intValue())
        || Long.valueOf(1L).equals(m.get("schema")), String.valueOf(m.get("schema")));
    Map<String, Object> w = (Map<String, Object>) m.get("worker");
    check("receipt worker", "main".equals(w.get("unit")) && "WorkerOk".equals(w.get("module"))
        && "entry".equals(w.get("name")) && "v".equals(w.get("ns")), String.valueOf(w));
    check("receipt jstg hash", sha256Hex(jstg).equals(m.get("jstg_sha256")), String.valueOf(m.get("jstg_sha256")));
    check("receipt source hash", SOURCE_SHA.equals(m.get("source_sha256")), String.valueOf(m.get("source_sha256")));
    check("receipt t1", t1.equals(m.get("t1")), String.valueOf(m.get("t1")));
    byte[] cls = jar.get(String.valueOf(m.get("emitted_class")));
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
    // A present sidecar that selects no admitted worker fails the
    // module: only an ABSENT sidecar takes the reference route.
    expectModuleFailure(jstg3, "no binding main:WorkerOk:other:v", "wrong identity fails module");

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

    // Source-shape negatives: the sidecar T1 stays exactly T1_OK
    // with a matching document hash, but the admitted DOCUMENT no
    // longer carries the gated x+1 worker body. Each must fail
    // the module at the independent source-shape proof (never a
    // silent reference substitution, never a receipt).
    expectSourceCase("src-littwo-", "x+2 source fails module", "source is not the gated x+1 worker",
        e -> strMap(listMap(bodyArgs(e), "args", 1, "args[1]"), "lit", "lit").put("value", "2"));
    expectSourceCase("src-varvar-", "x+x source fails module", "source is not the gated x+1 worker", e -> {
      Map<String, Object> b0 = listMap(bodyArgs(e), "args", 0, "args[0]");
      Map<String, Object> b1 = listMap(bodyArgs(e), "args", 1, "args[1]");
      b1.clear();
      b1.put("var", new LinkedHashMap<>(strMap(b0, "var", "var")));
    });
    expectSourceCase("src-minus-", "x-# source fails module", "source is not the gated x+1 worker",
        e -> strMap(bodyMap(e), "op", "op").put("name", "-#"));
    expectSourceCase("src-wordformal-", "word formal source fails module",
        "source is not the gated x+1 worker",
        e -> listMap(rhsArgs(e), "args", 0, "args[0]").put("reps", List.of("word")));
    // A genuine capture: a valid full-identity free variable the
    // Reader accepts. The default pipeline's pre-verify
    // (JstgVerify before pass char-builder-sink) refuses the
    // non-local free variable before WorkerBridge.select runs, so
    // the end-to-end needle pins the pre-verify refusal; the
    // independent bridge-gate proof below pins the WorkerBridge
    // empty-capture refusal on the same bytes.
    EntryEdit captured = e -> rhsMap(e).put("free", List.of(new LinkedHashMap<>(Map.of(
        "entity", "binding", "module", "WorkerOk", "name", "cap",
        "ns", "v", "unit", "main", "ord", 9))));
    expectSourceCase("src-captured-", "captured source fails module",
        "non-local free variable", captured);
    expectGateCase("captured bridge gate refuses", "source is not the gated x+1 worker", captured);
    expectSourceCase("src-updatable-", "updatable source fails module",
        "source is not the gated x+1 worker", e -> rhsMap(e).put("update", "updatable"));
    expectSourceCase("src-doubleresult-", "double result source fails module",
        "source is not the gated x+1 worker",
        e -> bodyMap(e).put("result_reps", List.of("double")));
    expectSourceCase("src-decoymodule-", "same-name other-module source finds no binding",
        "no binding main:WorkerOk:entry:v",
        e -> strMap(binderMap(e), "id", "id").put("module", "Other"));

    // Ambiguous identity: two top-level entries carry the selected
    // identity. The default pipeline's pre-verify (JstgVerify before
    // pass char-builder-sink) refuses the duplicate top-level
    // binding before WorkerBridge.select runs, so the end-to-end
    // needle pins the pre-verify refusal; the independent
    // bridge-gate proof below pins the WorkerBridge ambiguity
    // refusal on the same bytes instead of picking one.
    {
      Path adir = Files.createTempDirectory("src-ambiguous-");
      Map<String, Object> adoc = mutableDoc(Files.readAllBytes(workerFixture("WorkerOk.jstg.json")));
      Map<String, Object> agroup = groupMap(adoc);
      List<Object> abinds = bindsList(agroup);
      abinds.add(abinds.get(0));
      byte[] abytes = Json.render(adoc).getBytes(StandardCharsets.UTF_8);
      Path ajstg = adir.resolve("WorkerOk.jstg.json");
      Files.write(ajstg, abytes);
      writeSidecar(adir, "WorkerOk.jstg.json", WORKER, sha256Hex(abytes), SOURCE_SHA, T1_OK);
      expectModuleFailure(ajstg, "duplicate top-level binding", "ambiguous source identity fails module");
      expectGateRefusal("ambiguous bridge gate refuses", "ambiguous binding", abytes);
    }

    // Bridge-gate positive: the unmutated Ok document passes the
    // independent source-shape proof directly (the substituted
    // end-to-end case above exercises the same gate in situ).
    expectGateAccepts("ok bridge gate accepts");
  }

  /** Functional mutation of the single worker entry of a fresh fixture copy. */
  interface EntryEdit {
    void apply(Map<String, Object> entry) throws Exception;
  }

  /** Deep mutable copy: the reader returns unmodifiable views, but cases mutate. */
  @SuppressWarnings("unchecked")
  static Object mutableCopy(Object v) {
    if (v instanceof Map<?, ?> m) {
      Map<String, Object> out = new LinkedHashMap<>();
      for (Map.Entry<?, ?> kv : m.entrySet()) {
        out.put((String) kv.getKey(), mutableCopy(kv.getValue()));
      }
      return out;
    }
    if (v instanceof List<?> l) {
      List<Object> out = new ArrayList<>();
      for (Object x : l) {
        out.add(mutableCopy(x));
      }
      return out;
    }
    return v;
  }

  /** Fresh mutable copy of the Ok worker document for case mutation. */
  @SuppressWarnings("unchecked")
  static Map<String, Object> mutableDoc(byte[] bytes) throws Exception {
    return (Map<String, Object>) mutableCopy(parseDoc(bytes));
  }

  static void expectSourceCase(String prefix, String label, String needle, EntryEdit edit) throws Exception {
    byte[] bytes = mutatedBytes(edit);
    Path dir = Files.createTempDirectory(prefix);
    Path jstg = dir.resolve("WorkerOk.jstg.json");
    Files.write(jstg, bytes);
    writeSidecar(dir, "WorkerOk.jstg.json", WORKER, sha256Hex(bytes), SOURCE_SHA, T1_OK);
    expectModuleFailure(jstg, needle, label);
  }

  /** Fresh Ok worker document bytes with one functional entry mutation applied. */
  static byte[] mutatedBytes(EntryEdit edit) throws Exception {
    Map<String, Object> doc = mutableDoc(Files.readAllBytes(workerFixture("WorkerOk.jstg.json")));
    Map<String, Object> group = groupMap(doc);
    List<Object> binds = bindsList(group);
    @SuppressWarnings("unchecked")
    Map<String, Object> entry = (Map<String, Object>) binds.get(0);
    edit.apply(entry);
    return Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Independent bridge-gate proof for one mutated shape: invokes
   * {@link WorkerBridge#gateSourceShape} directly (bypassing the
   * optimizer pre-verify) and pins the WorkerBridge refusal. This
   * keeps the bridge layer's own fail-closed strings covered even
   * when the end-to-end compile refuses earlier at pre-verify.
   */
  static void expectGateCase(String label, String needle, EntryEdit edit) throws Exception {
    expectGateRefusal(label, needle, mutatedBytes(edit));
  }

  /** Direct bridge-gate refusal on explicit document bytes. */
  static void expectGateRefusal(String label, String needle, byte[] docBytes) {
    String failed;
    try {
      WorkerBridge.gateSourceShape(docBytes, "main", "WorkerOk", "entry", "v",
          Path.of("WorkerOk.worker.json"));
      failed = null;
    } catch (Exception e) {
      failed = String.valueOf(e.getMessage());
    }
    check(label, failed != null && failed.contains(needle), String.valueOf(failed));
  }

  /** Direct bridge-gate acceptance of the unmutated Ok document. */
  static void expectGateAccepts(String label) throws Exception {
    byte[] bytes = Files.readAllBytes(workerFixture("WorkerOk.jstg.json"));
    String failed;
    try {
      WorkerBridge.gateSourceShape(bytes, "main", "WorkerOk", "entry", "v",
          Path.of("WorkerOk.worker.json"));
      failed = null;
    } catch (Exception e) {
      failed = String.valueOf(e.getMessage());
    }
    check(label, failed == null, String.valueOf(failed));
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> parseDoc(byte[] bytes) throws Exception {
    return (Map<String, Object>) Json.parse(bytes);
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> groupMap(Map<String, Object> doc) {
    return (Map<String, Object>) ((List<Object>) doc.get("bindings")).get(0);
  }

  @SuppressWarnings("unchecked")
  static List<Object> bindsList(Map<String, Object> group) {
    return (List<Object>) group.get("binds");
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> strMap(Map<String, Object> m, String key, String what) {
    Object v = m.get(key);
    if (!(v instanceof Map)) {
      throw new IllegalStateException("no map at " + what);
    }
    return (Map<String, Object>) v;
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> listMap(List<Object> xs, String what, int i, String item) {
    Object v = xs.get(i);
    if (!(v instanceof Map)) {
      throw new IllegalStateException("no map at " + what + "[" + i + "]");
    }
    return (Map<String, Object>) v;
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> binderMap(Map<String, Object> entry) {
    return (Map<String, Object>) entry.get("binder");
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> rhsMap(Map<String, Object> entry) {
    return (Map<String, Object>) entry.get("rhs");
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> bodyMap(Map<String, Object> entry) {
    return (Map<String, Object>) ((Map<String, Object>) entry.get("rhs")).get("body");
  }

  @SuppressWarnings("unchecked")
  static List<Object> bodyArgs(Map<String, Object> entry) {
    return (List<Object>) ((Map<String, Object>) ((Map<String, Object>) entry.get("rhs")).get("body"))
        .get("args");
  }

  @SuppressWarnings("unchecked")
  static List<Object> rhsArgs(Map<String, Object> entry) {
    return (List<Object>) ((Map<String, Object>) entry.get("rhs")).get("args");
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
