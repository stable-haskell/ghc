// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.prune;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Focused checks for the metadata-prune-transport adapter (Goal 0029 V1
 * record). Tests only: exercises {@link MetadataArchive} entry points
 * directly against small fixture JARs staged under {@code /tmp}. No
 * network, no repository suites, no installs, no spawned processes.
 *
 * <p>Legs pin the frozen contract: closed-argv usage/exit codes, bounded
 * snapshot discipline (SHA mismatch refuses, outputs never clobber),
 * canonical EXPORT shape with unchanged entry bytes, mechanical apply
 * verification (ordered-subsequence deletion only; inserted, changed,
 * reordered, and unkeyable-static deletions refuse), exact count
 * recomputation, byte-denominated caps with overflow-safe sums, the
 * numeric-1/boolean-true boundary, and the schema:true entry rejection.
 * A root-drop plan STAGES successfully here by design (stage-only tool);
 * the mandatory production Linker postvalidation downstream must refuse
 * it. Success-path stdout/stderr emptiness and copied-JAR launches
 * belong to acceptance, not to these legs.
 */
public final class MetadataArchiveCheck {
  private MetadataArchiveCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static final String ROOT_ID =
      "{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String LEAF_ID =
      "{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"leaf\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String STATIC_ID =
      "{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"static\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String DEAD_ID =
      "{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"dead\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String OTHER_ID =
      "{\"entity\":\"binding\",\"module\":\"Other\",\"name\":\"other\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String CTOR_ID =
      "{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"Pair\",\"ns\":\"d\",\"unit\":\"main\"}";

  private static final String ENTRY_JSON =
      "{\"declaring_module\":\"Main\",\"entry\":" + ROOT_ID + ",\"io\":true,\"schema\":1}";

  private static final String MAIN_LINK_JSON =
      "{\"bindings\":["
          + "{\"id\":" + ROOT_ID + ",\"kind\":\"function\",\"refs\":[" + STATIC_ID + ","
          + LEAF_ID + "," + CTOR_ID + "]},"
          + "{\"id\":" + LEAF_ID + ",\"kind\":\"function\",\"refs\":[]},"
          + "{\"id\":" + STATIC_ID + ",\"kind\":\"static\",\"refs\":[]},"
          + "{\"id\":" + DEAD_ID + ",\"kind\":\"function\",\"refs\":[]}],"
          + "\"class\":\"hs/main/Main\","
          + "\"constructors\":[{\"field_reps\":[\"lifted\"],\"id\":" + CTOR_ID + ",\"tag\":1}],"
          + "\"format\":\"ghc-jvm-link\","
          + "\"module\":\"Main\","
          + "\"rts_abi\":\"ghc-jvm-rts-0.4-draft\","
          + "\"static_defs\":["
          + "{\"args\":[],\"con\":" + CTOR_ID + ",\"id\":" + STATIC_ID + "},"
          + "{\"args\":[],\"con\":" + CTOR_ID + "}],"
          + "\"unit\":\"main\",\"version\":2}";

  private static final String OTHER_LINK_JSON =
      "{\"bindings\":["
          + "{\"id\":" + OTHER_ID + ",\"kind\":\"function\",\"refs\":[]}],"
          + "\"class\":\"hs/other/Other\","
          + "\"constructors\":[],"
          + "\"format\":\"ghc-jvm-link\","
          + "\"module\":\"Other\","
          + "\"rts_abi\":\"ghc-jvm-rts-0.4-draft\","
          + "\"static_defs\":{\"opaque\":[1,2]},"
          + "\"unit\":\"main\",\"version\":2}";

  private static final String MAIN_CLASS_PAYLOAD = "unchanged-main-class-payload";
  private static final String NATIVE_PAYLOAD = "unchanged-native-payload";

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int runAll() {
    FAILURES.clear();
    runLeg("usage exits", MetadataArchiveCheck::usageExits);
    runLeg("export refusals", MetadataArchiveCheck::exportRefusals);
    runLeg("export happy path", MetadataArchiveCheck::exportHappy);
    runLeg("export existing output", MetadataArchiveCheck::exportExistingOutput);
    runLeg("export schema-true entry", MetadataArchiveCheck::exportSchemaTrueEntry);
    runLeg("apply happy path", MetadataArchiveCheck::applyHappy);
    runLeg("apply root drop stages", MetadataArchiveCheck::applyRootDropStages);
    runLeg("apply structural refusals", MetadataArchiveCheck::applyStructuralRefusals);
    runLeg("apply wrapper refusals", MetadataArchiveCheck::applyWrapperRefusals);
    runLeg("count boundaries", MetadataArchiveCheck::countBoundaries);
    runLeg("byte guards", MetadataArchiveCheck::byteGuards);
    runLeg("depth pre-scan", MetadataArchiveCheck::depthPreScan);
    runLeg("link-count cap", MetadataArchiveCheck::linkCountCap);
    return FAILURES.size();
  }

  private static void runLeg(String name, ThrowingRunnable leg) {
    try {
      leg.run();
    } catch (Exception e) {
      check(name, false, e.toString());
    }
  }

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  public static void main(String[] args) {
    int n = runAll();
    System.out.println("MetadataArchiveCheck: " + (n == 0 ? "all legs passed" : n + " failures"));
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static Path scratch(String prefix) throws Exception {
    return Files.createTempDirectory(prefix);
  }

  private static void writeEntry(
      ZipOutputStream out, String name, byte[] payload, int method) throws Exception {
    ZipEntry entry = new ZipEntry(name);
    entry.setMethod(method);
    if (method == ZipEntry.STORED) {
      entry.setSize(payload.length);
      java.util.zip.CRC32 crc = new java.util.zip.CRC32();
      crc.update(payload);
      entry.setCrc(crc.getValue());
    }
    out.putNextEntry(entry);
    out.write(payload);
    out.closeEntry();
  }

  /** Minimal two-module executable fixture: one dead binding, one unkeyable static row. */
  private static Path writeFixture(Path dir, String fileName, String entryJson) throws Exception {
    Path jar = dir.resolve(fileName);
    try (ZipOutputStream out =
        new ZipOutputStream(Files.newOutputStream(jar))) {
      writeEntry(out, Pruner.ENTRY_PATH,
          entryJson.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "hs/main/Main.class",
          MAIN_CLASS_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.STORED);
      writeEntry(out, "hs/main/Main.link.json",
          MAIN_LINK_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "hs/other/Other.link.json",
          OTHER_LINK_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "NATIVE/native.json",
          NATIVE_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
    }
    return jar;
  }

  private static String sha256Hex(byte[] bytes) throws Exception {
    byte[] digest = MessageDigest.getInstance("SHA-256").digest(bytes);
    StringBuilder sb = new StringBuilder(64);
    for (byte b : digest) {
      sb.append(Character.forDigit((b >> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> parseDoc(byte[] raw, String what) {
    Object value = CanonicalJson.parseCanonical(raw, what);
    if (!(value instanceof Map<?, ?>)) {
      throw new PruneError(what + ": expected object");
    }
    return (Map<String, Object>) value;
  }

  private static byte[] readEntry(Path jar, String name) throws Exception {
    try (ZipFile archive = new ZipFile(jar.toFile())) {
      Enumeration<? extends ZipEntry> entries = archive.entries();
      while (entries.hasMoreElements()) {
        ZipEntry info = entries.nextElement();
        if (info.getName().equals(name) && !info.isDirectory()) {
          return Pruner.readFully(archive.getInputStream(info), 1L << 26, name);
        }
      }
    }
    throw new PruneError("missing entry " + name);
  }

  private static List<String> entryNames(Path jar) throws Exception {
    List<String> names = new ArrayList<>();
    try (ZipFile archive = new ZipFile(jar.toFile())) {
      Enumeration<? extends ZipEntry> entries = archive.entries();
      while (entries.hasMoreElements()) {
        names.add(entries.nextElement().getName());
      }
    }
    return names;
  }

  private static void usageExits() {
    check("bare argv is usage", MetadataArchive.run(new String[0]) == 2, "");
    check("unknown command is usage",
        MetadataArchive.run(new String[] {"pack"}) == 2, "");
    check("unknown option is usage",
        MetadataArchive.run(new String[] {"export", "--bogus", "x"}) == 2, "");
    check("missing value is usage",
        MetadataArchive.run(new String[] {"export", "--program"}) == 2, "");
    check("missing out is usage",
        MetadataArchive.run(new String[] {"export", "--program", "a", "--validated-sha256",
            "0".repeat(64)}) == 2, "");
    check("bad sha is usage",
        MetadataArchive.run(new String[] {"export", "--program", "a", "--validated-sha256",
            "xyz", "--out", "b"}) == 2, "");
    check("export rejects --plan",
        MetadataArchive.run(new String[] {"export", "--program", "a", "--validated-sha256",
            "0".repeat(64), "--out", "b", "--plan", "c"}) == 2, "");
    check("apply requires --plan",
        MetadataArchive.run(new String[] {"apply", "--program", "a", "--validated-sha256",
            "0".repeat(64), "--out", "b"}) == 2, "");
  }

  private static void exportRefusals() throws Exception {
    Path dir = scratch("ghcjvm-archive-refuse-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    Path missing = dir.resolve("absent.jar");
    Path out = dir.resolve("out.json");
    check("missing program refuses",
        MetadataArchive.run(new String[] {"export", "--program", missing.toString(),
            "--validated-sha256", sha, "--out", out.toString()}) == 1, "");
    check("missing program writes nothing", !Files.exists(out), "");
    String bad = "0".repeat(64);
    check("sha mismatch refuses",
        MetadataArchive.run(new String[] {"export", "--program", source.toString(),
            "--validated-sha256", bad, "--out", out.toString()}) == 1, "");
    check("sha mismatch writes nothing", !Files.exists(out), "");
  }

  private static void exportHappy() throws Exception {
    Path dir = scratch("ghcjvm-archive-export-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    byte[] sourceBytes = Files.readAllBytes(source);
    String sha = sha256Hex(sourceBytes);
    Path out = dir.resolve("export.json");
    check("export exits 0",
        MetadataArchive.run(new String[] {"export", "--program", source.toString(),
            "--validated-sha256", sha, "--out", out.toString()}) == 0, "");
    Map<String, Object> doc = parseDoc(Files.readAllBytes(out), "export");
    check("export format",
        "ghc-jvm-metadata-prune-export".equals(doc.get("format")), String.valueOf(doc.get("format")));
    check("export version is numeric 1",
        BigInteger.ONE.equals(doc.get("version")), String.valueOf(doc.get("version")));
    check("export sha", sha.equals(doc.get("program_sha256")), "");
    byte[] entryRaw = readEntry(source, Pruner.ENTRY_PATH);
    check("export entry is the original string",
        new String(entryRaw, StandardCharsets.UTF_8).equals(doc.get("entry")), "");
    Object linksRaw = doc.get("links");
    List<String> paths = new ArrayList<>();
    boolean contentsOk = linksRaw instanceof List<?> links && links.size() == 2;
    if (contentsOk) {
      for (Object linkRaw : links) {
        if (!(linkRaw instanceof Map<?, ?> link)) {
          contentsOk = false;
          break;
        }
        Object path = link.get("path");
        Object metadata = link.get("metadata");
        if (!(path instanceof String ps) || !(metadata instanceof String ms)) {
          contentsOk = false;
          break;
        }
        paths.add(ps);
        byte[] original = readEntry(source, ps);
        if (!new String(original, StandardCharsets.UTF_8).equals(ms)) {
          contentsOk = false;
        }
      }
    }
    check("export links carry original metadata in order", contentsOk, String.valueOf(paths));
    check("export links are archive ordered",
        paths.equals(List.of("hs/main/Main.link.json", "hs/other/Other.link.json")),
        String.valueOf(paths));
  }

  private static void exportExistingOutput() throws Exception {
    Path dir = scratch("ghcjvm-archive-clobber-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    Path out = dir.resolve("export.json");
    Files.writeString(out, "pinned");
    check("existing output refuses",
        MetadataArchive.run(new String[] {"export", "--program", source.toString(),
            "--validated-sha256", sha, "--out", out.toString()}) == 1, "");
    check("existing output left unchanged",
        "pinned".equals(Files.readString(out)), Files.readString(out));
  }

  private static void exportSchemaTrueEntry() throws Exception {
    // A schema:true spelling is valid canonical JSON but dies on this
    // transport boundary (JNum1 required); the historical Python port is
    // untouched by this refusal.
    String boolEntry =
        "{\"declaring_module\":\"Main\",\"entry\":" + ROOT_ID + ",\"io\":true,\"schema\":true}";
    Path dir = scratch("ghcjvm-archive-boolentry-");
    Path source = writeFixture(dir, "program.jar", boolEntry);
    String sha = sha256Hex(Files.readAllBytes(source));
    Path out = dir.resolve("export.json");
    check("schema:true entry refuses",
        MetadataArchive.run(new String[] {"export", "--program", source.toString(),
            "--validated-sha256", sha, "--out", out.toString()}) == 1, "");
    check("schema:true entry writes nothing", !Files.exists(out), "");
  }

  /** Plan metadata strings keyed by link path; flags select single-fault mutations. */
  private static Map<String, String> planMetadata(
      boolean dropDead, boolean dropRoot, boolean dropUnkeyableStatic,
      boolean changeStaticShape, boolean insertRow, boolean changeRow, boolean reorder) {
    Map<String, Object> main = parseDoc(
        MAIN_LINK_JSON.getBytes(StandardCharsets.UTF_8), "fixture main");
    Object bindingsRaw = main.get("bindings");
    if (!(bindingsRaw instanceof List<?> bindingsList)) {
      throw new PruneError("fixture bindings must be an array");
    }
    List<Object> bindings = new ArrayList<>();
    for (Object binding : bindingsList) {
      bindings.add(binding);
    }
    bindings.removeIf(row -> {
      if (!(row instanceof Map<?, ?> bm) || !(bm.get("id") instanceof Map<?, ?> id)) {
        return false;
      }
      String name = String.valueOf(id.get("name"));
      return (dropDead && "dead".equals(name)) || (dropRoot && "main".equals(name));
    });
    if (insertRow) {
      Map<String, Object> extra = new LinkedHashMap<>();
      extra.put("id", Map.of("entity", "binding", "module", "Main",
          "name", "inserted", "ns", "v", "unit", "main"));
      extra.put("kind", "function");
      extra.put("refs", List.of());
      bindings.add(extra);
    }
    if (changeRow) {
      for (int i = 0; i < bindings.size(); i++) {
        Object row = bindings.get(i);
        if (row instanceof Map<?, ?> bm && bm.get("id") instanceof Map<?, ?> id
            && "leaf".equals(String.valueOf(id.get("name")))) {
          Map<String, Object> changed = new LinkedHashMap<>();
          for (Map.Entry<?, ?> field : bm.entrySet()) {
            changed.put(String.valueOf(field.getKey()), field.getValue());
          }
          changed.put("kind", "thunk");
          bindings.set(i, changed);
        }
      }
    }
    if (reorder && bindings.size() >= 2) {
      Object first = bindings.remove(0);
      bindings.add(first);
    }
    main.put("bindings", bindings);
    Object staticDefs = main.get("static_defs");
    if (changeStaticShape) {
      main.put("static_defs", Map.of("opaque", List.of(9)));
    } else if (staticDefs instanceof List<?> rows) {
      List<Object> kept = new ArrayList<>();
      for (Object row : rows) {
        if (!dropUnkeyableStatic || (row instanceof Map<?, ?> rm && rm.containsKey("id"))) {
          kept.add(row);
        }
      }
      main.put("static_defs", kept);
    }
    Map<String, String> out = new LinkedHashMap<>();
    out.put("hs/main/Main.link.json", CanonicalJson.render(main));
    out.put("hs/other/Other.link.json", OTHER_LINK_JSON);
    return out;
  }

  private static String planJson(String sha, Map<String, String> metadata,
      String modules, String origB, String keptB, String origS, String keptS,
      boolean swapOrder, boolean duplicatePath, boolean versionTrue) {
    List<Object> links = new ArrayList<>();
    List<String> paths = new ArrayList<>(metadata.keySet());
    if (swapOrder && paths.size() == 2) {
      String first = paths.remove(0);
      paths.add(first);
    }
    for (String path : paths) {
      Map<String, Object> link = new LinkedHashMap<>();
      link.put("path", path);
      link.put("metadata", metadata.get(path));
      links.add(link);
    }
    if (duplicatePath && !paths.isEmpty()) {
      Map<String, Object> dup = new LinkedHashMap<>();
      dup.put("path", paths.get(0));
      dup.put("metadata", metadata.get(paths.get(0)));
      links.add(dup);
    }
    Map<String, Object> counts = new LinkedHashMap<>();
    counts.put("modules", modules);
    counts.put("original_bindings", origB);
    counts.put("kept_bindings", keptB);
    counts.put("original_static_defs", origS);
    counts.put("kept_static_defs", keptS);
    Map<String, Object> plan = new LinkedHashMap<>();
    plan.put("format", "ghc-jvm-metadata-prune-plan");
    plan.put("version", versionTrue ? Boolean.TRUE : BigInteger.ONE);
    plan.put("program_sha256", sha);
    plan.put("links", links);
    plan.put("counts", counts);
    return CanonicalJson.render(plan);
  }

  private static List<String> stagedBindingNames(Path staged) throws Exception {
    byte[] linkRaw = readEntry(staged, "hs/main/Main.link.json");
    Map<String, Object> doc = parseDoc(linkRaw, "staged link");
    List<String> names = new ArrayList<>();
    if (doc.get("bindings") instanceof List<?> bindings) {
      for (Object binding : bindings) {
        if (binding instanceof Map<?, ?> bm && bm.get("id") instanceof Map<?, ?> id) {
          names.add(String.valueOf(id.get("name")));
        }
      }
    }
    return names;
  }

  private static int runApply(Path dir, Path source, String sha, String planText, String stagedName) {
    try {
      Path plan = dir.resolve("plan.json");
      Files.writeString(plan, planText);
      Path staged = dir.resolve(stagedName);
      return MetadataArchive.run(new String[] {"apply", "--program", source.toString(),
          "--validated-sha256", sha, "--plan", plan.toString(), "--out", staged.toString()});
    } catch (Exception e) {
      throw new PruneError("apply harness failed: " + e, e);
    }
  }

  private static void applyHappy() throws Exception {
    Path dir = scratch("ghcjvm-archive-apply-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    // Fixture: modules 2, bindings 4+1, static rows 2+0(non-array).
    Map<String, String> metadata =
        planMetadata(true, false, false, false, false, false, false);
    String plan = planJson(sha, metadata, "2", "5", "4", "2", "2", false, false, false);
    check("apply happy exits 0", runApply(dir, source, sha, plan, "staged.jar") == 0, "");
    Path staged = dir.resolve("staged.jar");
    List<String> names = stagedBindingNames(staged);
    check("apply drops dead binding",
        names.equals(List.of("main", "leaf", "static")), String.valueOf(names));
    check("apply keeps unkeyable static row",
        parseDoc(readEntry(staged, "hs/main/Main.link.json"), "staged")
            .get("static_defs") instanceof List<?> rows && rows.size() == 2,
        "");
    check("apply preserves non-array static_defs verbatim",
        Map.of("opaque", List.of(BigInteger.ONE, BigInteger.TWO)).equals(
            parseDoc(readEntry(staged, "hs/other/Other.link.json"), "staged other")
                .get("static_defs")),
        "");
    check("apply keeps entry bytes identical",
        java.util.Arrays.equals(readEntry(staged, Pruner.ENTRY_PATH),
            readEntry(source, Pruner.ENTRY_PATH)),
        "");
    check("apply preserves class payload",
        MAIN_CLASS_PAYLOAD.equals(new String(
            readEntry(staged, "hs/main/Main.class"), StandardCharsets.UTF_8)), "");
    check("apply preserves native payload",
        NATIVE_PAYLOAD.equals(new String(
            readEntry(staged, "NATIVE/native.json"), StandardCharsets.UTF_8)), "");
    check("apply retains archive order",
        entryNames(staged).equals(entryNames(source)), String.valueOf(entryNames(staged)));
  }

  private static void applyRootDropStages() throws Exception {
    // Stage-only by design: the mechanical check passes a root-drop plan,
    // and the mandatory production Linker postvalidation downstream must
    // refuse the staged output before it is usable or published.
    Path dir = scratch("ghcjvm-archive-rootdrop-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    Map<String, String> metadata =
        planMetadata(true, true, false, false, false, false, false);
    String plan = planJson(sha, metadata, "2", "5", "3", "2", "2", false, false, false);
    check("apply root-drop stages", runApply(dir, source, sha, plan, "staged.jar") == 0, "");
    check("apply root-drop drops root",
        !stagedBindingNames(dir.resolve("staged.jar")).contains("main"), "");
  }

  private static void applyStructuralRefusals() throws Exception {
    Path dir = scratch("ghcjvm-archive-structural-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    // Each mutation refuses with exit 1 and writes no staged file.
    check("inserted row refuses",
        runApply(dir, source, sha,
            planJson(sha, planMetadata(true, false, false, false, true, false, false),
                "2", "5", "5", "2", "2", false, false, false),
            "s1.jar") == 1, "");
    check("inserted row writes nothing", !Files.exists(dir.resolve("s1.jar")), "");
    check("changed row refuses",
        runApply(dir, source, sha,
            planJson(sha, planMetadata(true, false, false, false, false, true, false),
                "2", "5", "4", "2", "2", false, false, false),
            "s2.jar") == 1, "");
    check("reordered rows refuse",
        runApply(dir, source, sha,
            planJson(sha, planMetadata(true, false, false, false, false, false, true),
                "2", "5", "4", "2", "2", false, false, false),
            "s3.jar") == 1, "");
    check("unkeyable static deletion refuses",
        runApply(dir, source, sha,
            planJson(sha, planMetadata(true, false, true, false, false, false, false),
                "2", "5", "4", "2", "1", false, false, false),
            "s4.jar") == 1, "");
    check("non-array static_defs change refuses",
        runApply(dir, source, sha,
            planJson(sha, planMetadata(true, false, false, true, false, false, false),
                "2", "5", "4", "2", "2", false, false, false),
            "s5.jar") == 1, "");
    check("path order mismatch refuses",
        runApply(dir, source, sha,
            planJson(sha, planMetadata(true, false, false, false, false, false, false),
                "2", "5", "4", "2", "2", true, false, false),
            "s6.jar") == 1, "");
    check("count mismatch refuses",
        runApply(dir, source, sha,
            planJson(sha, planMetadata(true, false, false, false, false, false, false),
                "2", "5", "9", "2", "2", false, false, false),
            "s7.jar") == 1, "");
    check("wrong plan sha refuses",
        runApply(dir, source, sha,
            planJson("0".repeat(64), planMetadata(true, false, false, false, false, false, false),
                "2", "5", "4", "2", "2", false, false, false),
            "s8.jar") == 1, "");
  }

  private static void applyWrapperRefusals() throws Exception {
    Path dir = scratch("ghcjvm-archive-wrapper-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    Map<String, String> metadata =
        planMetadata(true, false, false, false, false, false, false);
    check("boolean version refuses",
        runApply(dir, source, sha,
            planJson(sha, metadata, "2", "5", "4", "2", "2", false, false, true),
            "w1.jar") == 1, "");
    check("duplicate path refuses",
        runApply(dir, source, sha,
            planJson(sha, metadata, "2", "5", "4", "2", "2", false, true, false),
            "w2.jar") == 1, "");
    Map<String, String> missing = new LinkedHashMap<>(metadata);
    missing.remove("hs/other/Other.link.json");
    check("missing path refuses",
        runApply(dir, source, sha,
            planJson(sha, missing, "1", "4", "3", "2", "2", false, false, false),
            "w3.jar") == 1, "");
  }

  private static void countBoundaries() {
    check("zero count accepted",
        BigInteger.ZERO.equals(MetadataArchive.requireCount("0", "c")), "");
    check("max u64 count accepted",
        new BigInteger("18446744073709551615")
            .equals(MetadataArchive.requireCount("18446744073709551615", "c")),
        "");
    for (String bad : new String[] {"", " ", "007", "-1", "+1", "1 ", "1.0",
        "18446744073709551616", "99999999999999999999999999"}) {
      boolean refused = false;
      try {
        MetadataArchive.requireCount(bad, "c");
      } catch (PruneError e) {
        refused = true;
      }
      check("count refused: '" + bad + "'", refused, "");
    }
  }

  private static void byteGuards() {
    try {
      MetadataArchive.requireBytes(64L * 1024 * 1024, 64L * 1024 * 1024, "b");
      check("exact cap accepted", true, "");
    } catch (PruneError e) {
      check("exact cap accepted", false, e.getMessage());
    }
    for (long[] kase : new long[][] {{-1, 10}, {11, 10}, {Long.MAX_VALUE, 10}}) {
      boolean refused = false;
      try {
        MetadataArchive.requireBytes(kase[0], kase[1], "b");
      } catch (PruneError e) {
        refused = true;
      }
      check("bytes refused: " + kase[0] + "/" + kase[1], refused, "");
    }
    check("capped sum exact",
        Pruner.addCapped(60L * 1024 * 1024, 4L * 1024 * 1024, 64L * 1024 * 1024, "s")
            == 64L * 1024 * 1024,
        "");
    for (long[][] kase : new long[][][] {
        {{64L * 1024 * 1024, 1}, {64L * 1024 * 1024}},
        {{Long.MAX_VALUE - 1, 5}, {Long.MAX_VALUE}},
        {{Long.MAX_VALUE, Long.MAX_VALUE}, {Long.MAX_VALUE}}}) {
      boolean refused = false;
      try {
        Pruner.addCapped(kase[0][0], kase[0][1], kase[1][0], "s");
      } catch (PruneError e) {
        refused = true;
      }
      check("sum refused, never wraps", refused, "");
    }
  }

  private static void depthPreScan() {
    check("depth 128 parses",
        MetadataArchive.parseBounded(
            ("[".repeat(128) + "]".repeat(128)).getBytes(StandardCharsets.UTF_8), "d")
            instanceof List, "");
    boolean refused = false;
    try {
      MetadataArchive.parseBounded(
          ("[".repeat(129) + "]".repeat(129)).getBytes(StandardCharsets.UTF_8), "d");
    } catch (PruneError e) {
      refused = true;
    }
    check("depth 129 refuses before parsing", refused, "");
    check("brackets inside strings do not count",
        MetadataArchive.parseBounded(
            "{\"a\":\"[[[[\"}".getBytes(StandardCharsets.UTF_8), "d") instanceof Map, "");
    boolean escapedOk = false;
    try {
      MetadataArchive.parseBounded(
          "{\"a\":\"\\\\[[\"}".getBytes(StandardCharsets.UTF_8), "d");
      escapedOk = true;
    } catch (PruneError e) {
      escapedOk = false;
    }
    check("escapes do not confuse the pre-scan", escapedOk, "");
  }

  private static void linkCountCap() throws Exception {
    // Drives the production apply path: the 4097-link wrapper parses, then
    // the link-count guard fires before any metadata string is decoded.
    Path dir = scratch("ghcjvm-archive-linkcap-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    StringBuilder links = new StringBuilder("[");
    for (int i = 0; i < 4097; i++) {
      if (i > 0) {
        links.append(',');
      }
      links.append("{\"metadata\":\"{}\",\"path\":\"m").append(i).append(".link.json\"}");
    }
    links.append(']');
    String plan = "{\"counts\":{\"kept_bindings\":\"0\",\"kept_static_defs\":\"0\","
        + "\"modules\":\"4097\",\"original_bindings\":\"0\",\"original_static_defs\":\"0\"},"
        + "\"format\":\"ghc-jvm-metadata-prune-plan\",\"links\":" + links + ","
        + "\"program_sha256\":\"" + sha + "\",\"version\":1}";
    check("4097 links refuse", runApply(dir, source, sha, plan, "capped.jar") == 1, "");
    check("4097 links write nothing", !Files.exists(dir.resolve("capped.jar")), "");
  }
}
