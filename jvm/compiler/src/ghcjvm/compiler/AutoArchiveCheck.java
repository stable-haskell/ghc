// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.io.IOException;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.reflect.AccessFlag;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.zip.ZipException;
import java.util.zip.ZipFile;

/**
 * Read-only binding of a fresh plan-target record to the successful ordinary
 * compiler archive. This is not a JSTG validator or a source/doc hash provider.
 * Haskell owns those byte bindings, full document validation, classification,
 * selection, replay and atomic publication. No class is defined or executed.
 * Link inspection is scoped to recorded owners using the current writer's
 * exact {@code owner + ".link.json"} resource key, then binds the actual
 * manifest contents. Unrelated boot manifests are never read. The recorded
 * class ZIP key remains independent of this writer-owned link key.
 *
 * <p>{@code AutoArchiveCheck ABSOLUTE_RECORD_FILE ABSOLUTE_ORDINARY_JAR} emits
 * no stdout. Status 0 is silent on both streams; 2 is usage, 3 is content
 * refusal, and 4 is IO/unreadable/oversized input. The parent retains its
 * existing CPU/wall/heap/complete-tree/filesystem/network limits.
 */
public final class AutoArchiveCheck {
  private AutoArchiveCheck() {}

  private static final int RECORD_LIMIT = 1 << 20;
  private static final int LINK_LIMIT = 1 << 20;
  private static final int CLASS_LIMIT = 16 << 20;
  private static final int ROW_LIMIT = 1024;
  private static final String ENTRY = "META-INF/ghcjvm/entry.json";
  private static final String BLOCK_DESCRIPTOR = "(Lghcjvm/rts/Fiber;)I";
  private static final Set<String> RECORD_KEYS =
      Set.of("plan_targets_v", "entry_doc", "doc_sha256", "targets");
  private static final Set<String> ROW_KEYS =
      Set.of("worker", "owner", "method", "bank_x", "bank_y", "class");
  private static final Set<String> ID_KEYS = Set.of("entity", "unit", "module", "name", "ns");
  private static final Set<String> INTERNAL_ID_KEYS =
      Set.of("entity", "unit", "module", "name", "ns", "ord");
  /**
   * Schema 2 worker shapes (frozen identity seam): the schema 1 shapes
   * above plus the binder's optional parent, preserved exactly (any
   * string, including empty). The binding/ns gate below is unchanged:
   * this check still validates every raw ALL-row record/archive/link
   * mapping independently, and link-map equality stays exact with the
   * parent compared on both sides.
   */
  private static final Set<String> ID_PARENT_KEYS =
      Set.of("entity", "unit", "module", "name", "ns", "parent");
  private static final Set<String> INTERNAL_ID_PARENT_KEYS =
      Set.of("entity", "unit", "module", "name", "ns", "ord", "parent");
  /** Stable namespace forms (normative JSTG schema); unknown ns refuses. */
  private static final Set<String> NS_FORMS = Set.of("v", "d", "t", "tv", "f");

  private record Row(Map<String, Object> worker, String owner, String method, String classEntry) {}
  private record Record(String module, List<Row> rows) {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  /** Package test seam; never exits, writes files or changes global streams. */
  static int run(String[] argv) {
    if (argv == null || argv.length != 2 || argv[0] == null || argv[1] == null) {
      return diagnostic(2, "usage: AutoArchiveCheck ABSOLUTE_RECORD_FILE ABSOLUTE_ORDINARY_JAR");
    }
    Path recordFile;
    Path jarFile;
    try {
      recordFile = Path.of(argv[0]);
      jarFile = Path.of(argv[1]);
      if (!recordFile.isAbsolute() || !jarFile.isAbsolute()) {
        return diagnostic(2, "both input paths must be absolute");
      }
    } catch (InvalidPathException e) {
      return diagnostic(2, "invalid input path");
    }
    try {
      byte[] recordBytes = readFile(recordFile, RECORD_LIMIT);
      Record record = decodeRecord(recordBytes);
      if (!Files.isRegularFile(jarFile)) {
        throw new IOException("archive is not a readable regular file");
      }
      try (JarFile jar = new JarFile(jarFile.toFile(), false, ZipFile.OPEN_READ, JarFile.baseVersion())) {
        inspect(record, jar);
      }
      // Bind this inspection to the same record snapshot throughout. This is
      // NOT a digest of the original JSTG bytes, which this API never receives.
      MessageDigest sha = MessageDigest.getInstance("SHA-256");
      require(MessageDigest.isEqual(sha.digest(recordBytes),
          sha.digest(readFile(recordFile, RECORD_LIMIT))), "target record changed during inspection");
      return 0;
    } catch (Json.Refused | IllegalArgumentException e) {
      return diagnostic(3, e.getMessage());
    } catch (ZipException e) {
      return diagnostic(3, "malformed ZIP content");
    } catch (IOException | SecurityException | NoSuchAlgorithmException e) {
      return diagnostic(4, "IO/unreadable/oversized input: " + e.getMessage());
    } catch (RuntimeException e) {
      return diagnostic(3, "malformed archive metadata");
    }
  }

  private static int diagnostic(int status, String message) {
    String source = message == null ? "refused" : message;
    StringBuilder bounded = new StringBuilder("ghc-jvm-auto-archive-check: ");
    for (int i = 0; i < Math.min(source.length(), 256); i++) {
      char c = source.charAt(i);
      bounded.append(c >= 32 && c < 127 ? c : '?');
    }
    System.err.println(bounded);
    return status;
  }

  private static void require(boolean condition, String message) throws Json.Refused {
    if (!condition) {
      throw new Json.Refused(message);
    }
  }

  private static byte[] readFile(Path path, int limit) throws IOException {
    if (!Files.isRegularFile(path) || Files.size(path) > limit) {
      throw new IOException("input is not a regular file within its byte cap");
    }
    try (InputStream input = Files.newInputStream(path)) {
      return read(input, limit);
    }
  }

  private static byte[] read(InputStream input, int limit) throws IOException {
    byte[] bytes = input.readNBytes(limit + 1);
    if (bytes.length > limit) {
      throw new IOException("input exceeds its byte cap");
    }
    return bytes;
  }

  private static byte[] zipBytes(JarFile jar, JarEntry entry, int limit) throws IOException, Json.Refused {
    require(entry != null && !entry.isDirectory(), "missing or directory ZIP entry");
    if (entry.getSize() > limit) {
      throw new IOException("ZIP entry exceeds its byte cap");
    }
    try (InputStream input = jar.getInputStream(entry)) {
      return read(input, limit);
    }
  }

  private static Map<String, Object> object(Object value) throws Json.Refused {
    return Json.obj(value, "archive binding object");
  }

  private static Map<String, Object> parse(byte[] bytes) throws Json.Refused {
    return object(Json.parse(bytes, 128));
  }

  private static String string(Object value) throws Json.Refused {
    return Json.str(value, "archive binding string");
  }

  /**
   * GENERAL raw record/link identity (frozen identity seam) with record
   * version context. This is deliberately NOT selected-worker admission
   * — record rows may legitimately carry non-v namespaces/field parents
   * (entry labels cover every unrefused closure binding), and narrowing
   * here would refuse those legitimate rows. The selected native worker
   * stays parent-absent ns=v under the unchanged plan gates
   * Haskell-side; here, exact link-map equality below remains the
   * binding proof for every row.
   *
   * <p>Version context is load-bearing, never advisory: schema 1 rows
   * are value-only (ns=v, no parent — the frozen historical shape), so
   * a v1 record carrying fields or parents refuses here rather than
   * silently widening. Schema 2 rows follow the complete stable rule:
   * parent (any string, empty valid) if and only if ns=f.
   */
  private static Map<String, Object> identity(Object value, boolean schema2) throws Json.Refused {
    Map<String, Object> id = object(value);
    boolean parented = id.containsKey("parent");
    if (!schema2) {
      require(id.keySet().equals(id.containsKey("ord") ? INTERNAL_ID_KEYS : ID_KEYS),
          "worker identity keys are not exact");
      require("binding".equals(id.get("entity")) && "v".equals(id.get("ns")),
          "worker is not a value binding");
    } else {
      require(id.keySet().equals(id.containsKey("ord")
          ? (parented ? INTERNAL_ID_PARENT_KEYS : INTERNAL_ID_KEYS)
          : (parented ? ID_PARENT_KEYS : ID_KEYS)),
          "worker identity keys are not exact");
      require("binding".equals(id.get("entity")) && NS_FORMS.contains(id.get("ns")),
          "worker identity is not a stable namespace form");
      require("f".equals(id.get("ns")) == parented,
          "worker parent is required if and only if ns=f");
    }
    for (String key : List.of("unit", "module", "name")) {
      require(!string(id.get(key)).isEmpty(), "worker identity has an empty field");
    }
    if (id.containsKey("ord")) {
      require(id.get("ord") instanceof Integer && (Integer) id.get("ord") >= 0,
          "worker ordinal is not a nat0..2147483647 integer");
    }
    if (parented) {
      require(id.get("parent") instanceof String, "worker parent is not a string");
    }
    return id;
  }

  private static boolean internalName(String name) {
    return !name.isEmpty() && !name.startsWith("/") && !name.endsWith("/")
        && !name.contains("//") && name.indexOf('.') < 0 && name.indexOf(';') < 0
        && name.indexOf('[') < 0 && name.indexOf('\0') < 0;
  }

  private static int label(String method) throws Json.Refused {
    require(method.length() >= 2 && method.charAt(0) == 'b', "method is not b<label>");
    String digits = method.substring(1);
    require(digits.length() <= 10 && (digits.equals("0") || digits.charAt(0) >= '1'
        && digits.charAt(0) <= '9'), "method label is not canonical");
    for (int i = 0; i < digits.length(); i++) {
      require(digits.charAt(i) >= '0' && digits.charAt(i) <= '9', "method label is not decimal");
    }
    try {
      return Integer.parseInt(digits);
    } catch (NumberFormatException e) {
      throw new Json.Refused("method label exceeds int32");
    }
  }

  private static Record decodeRecord(byte[] bytes) throws Json.Refused {
    Map<String, Object> record = parse(bytes);
    require(record.keySet().equals(RECORD_KEYS), "target record keys are not exact or record is a budget marker");
    // Schema 1 stays frozen and decodable; schema 2 adds the optional
    // worker parent. No other version is admitted.
    boolean schema2 = Integer.valueOf(2).equals(record.get("plan_targets_v"));
    require(Integer.valueOf(1).equals(record.get("plan_targets_v")) || schema2,
        "target record version mismatch");
    String module = string(record.get("entry_doc"));
    require(!module.isEmpty(), "empty entry document");
    String docSha = string(record.get("doc_sha256"));
    require(docSha.matches("[0-9a-fA-F]{64}"), "malformed document hash assertion");
    List<Object> values = Json.arr(record.get("targets"), "target rows");
    require(!values.isEmpty() && values.size() <= ROW_LIMIT, "target count is outside 1..1024");
    List<Row> rows = new ArrayList<>();
    Set<Map<String, Object>> workers = new HashSet<>();
    Set<List<String>> methods = new HashSet<>();
    for (Object value : values) {
      Map<String, Object> row = object(value);
      require(row.keySet().equals(ROW_KEYS), "target row keys are not exact");
      Map<String, Object> worker = identity(row.get("worker"), schema2);
      String owner = string(row.get("owner"));
      String method = string(row.get("method"));
      label(method);
      String classEntry = string(row.get("class"));
      require(internalName(owner) && classEntry.endsWith(".class")
          && internalName(classEntry.substring(0, classEntry.length() - 6)), "invalid owner or class entry format");
      require(Integer.valueOf(0).equals(row.get("bank_x"))
          && Integer.valueOf(1).equals(row.get("bank_y")), "target banks are not (0,1)");
      require(workers.add(worker) && methods.add(List.of(owner, method)), "duplicate target identity or method");
      rows.add(new Row(worker, owner, method, classEntry));
    }
    return new Record(module, rows);
  }

  private static void inspect(Record record, JarFile jar) throws IOException, Json.Refused {
    Set<String> names = new HashSet<>();
    Map<String, JarEntry> entries = new HashMap<>();
    Set<String> links = new HashSet<>();
    Set<String> needed = new HashSet<>();
    needed.add(ENTRY);
    for (Row row : record.rows()) {
      needed.add(row.classEntry());
      // Main emits this exact key from cg.className, the actual class owner.
      // It is NOT derived from the document name or the independent class ZIP
      // entry. Actual class bytes are checked against row.owner below before
      // any selected manifest is accepted.
      String link = row.owner() + ".link.json";
      links.add(link);
      needed.add(link);
    }
    var enumeration = jar.entries();
    while (enumeration.hasMoreElements()) {
      JarEntry entry = enumeration.nextElement();
      require(names.add(entry.getName()), "duplicate ZIP entry");
      if (needed.contains(entry.getName())) {
        entries.put(entry.getName(), entry);
      }
    }
    Map<String, Object> entry = parse(zipBytes(jar, entries.get(ENTRY), LINK_LIMIT));
    require(entry.keySet().equals(Set.of("schema", "declaring_module", "entry", "io"))
        && Integer.valueOf(1).equals(entry.get("schema")) && Boolean.TRUE.equals(entry.get("io")),
        "missing compiler-recorded IO entry");
    require(record.module().equals(string(entry.get("declaring_module"))), "entry declaring module mismatch");
    // The compiler-recorded entry stays schema-1 pinned: value-only,
    // parent-absent root-main, enforced again by the exact map below.
    Map<String, Object> root = identity(entry.get("entry"), false);
    require(root.equals(Map.of("entity", "binding", "unit", "main", "module", ":Main",
        "name", "main", "ns", "v")), "entry is not the pinned root-main identity");

    Map<String, List<Row>> byClass = new HashMap<>();
    for (Row row : record.rows()) {
      byClass.computeIfAbsent(row.classEntry(), ignored -> new ArrayList<>()).add(row);
    }
    for (var group : byClass.entrySet()) {
      var model = ClassFile.of().parse(zipBytes(jar, entries.get(group.getKey()), CLASS_LIMIT));
      for (Row row : group.getValue()) {
        require(model.thisClass().asInternalName().equals(row.owner()), "recorded owner differs from actual class bytes");
        int hits = 0;
        for (var method : model.methods()) {
          if (method.methodName().stringValue().equals(row.method())
              && method.methodType().stringValue().equals(BLOCK_DESCRIPTOR)) {
            require(method.flags().has(AccessFlag.PRIVATE) && !method.flags().has(AccessFlag.STATIC)
                && method.code().isPresent(), "target is not a private instance block with code");
            hits++;
          }
        }
        require(hits == 1, "target method does not exist exactly once");
      }
    }

    Map<Row, Integer> hits = new HashMap<>();
    int rootHits = 0;
    for (String link : links) {
      Map<String, Object> manifest = parse(zipBytes(jar, entries.get(link), LINK_LIMIT));
      require(record.module().equals(manifest.get("module")), "selected link declaring module mismatch");
      require("ghc-jvm-link".equals(manifest.get("format"))
          && Integer.valueOf(2).equals(manifest.get("version")), "invalid declaring link manifest header");
      String owner = string(manifest.get("class"));
      require(link.equals(owner + ".link.json"), "selected link class differs from its verified owner");
      for (Object value : Json.arr(manifest.get("bindings"), "link bindings")) {
        Map<String, Object> binding = object(value);
        Object id = binding.get("id");
        if (root.equals(id)) {
          callable(binding);
          rootHits++;
        }
        for (Row row : record.rows()) {
          if (row.owner().equals(owner) && row.worker().equals(id)) {
            callable(binding);
            require(Integer.valueOf(label(row.method())).equals(binding.get("label")), "target differs from actual link label");
            hits.merge(row, 1, Integer::sum);
          }
        }
      }
    }
    require(rootHits == 1, "entry has no unique admitted root in its declaring link manifest");
    for (Row row : record.rows()) {
      require(Integer.valueOf(1).equals(hits.get(row)), "target is missing, ambiguous or ghost in actual link metadata");
    }
  }

  private static void callable(Map<String, Object> binding) throws Json.Refused {
    require(("function".equals(binding.get("kind")) || "caf".equals(binding.get("kind")))
        && !binding.containsKey("refusal"),
        "link binding is not an admitted callable");
    require(binding.get("label") instanceof Integer, "link binding has no canonical label");
  }
}
