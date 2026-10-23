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
 *
 * <p>Correction legs pin the four review findings: guaranteed atomic
 * create-if-absent publication (post-preparation winner, dangling alias,
 * staged-JAR winner), the entry budget enforced during enumeration
 * (unit boundaries plus a 65537-entry JAR), the bounded read metering
 * actual bytes against the remaining budget under lied central-directory
 * sizes (10 and 0, per-entry and total, with an unbounded control), exact
 * UTF-8/rendered pre-measurement against the real encoder and renderer,
 * and the export-path 4096/4097 link-count boundary.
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
    runLeg("wide and sibling depth", MetadataArchiveCheck::wideAndSiblingDepth);
    runLeg("link-count cap", MetadataArchiveCheck::linkCountCap);
    runLeg("publish no-clobber", MetadataArchiveCheck::publishNoClobber);
    runLeg("staged winner refuses", MetadataArchiveCheck::stagedWinnerRefuses);
    runLeg("entry budget during enumeration", MetadataArchiveCheck::entryBudgetDuringEnumeration);
    runLeg("bounded read actual bytes", MetadataArchiveCheck::boundedReadActualBytes);
    runLeg("size premeasurement", MetadataArchiveCheck::sizePremeasurement);
    runLeg("export link-count boundary", MetadataArchiveCheck::exportLinkCountBoundary);
    runLeg("export size prediction", MetadataArchiveCheck::exportSizePrediction);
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
    boolean contentsOk = linksRaw instanceof List<?> && ((List<?>) linksRaw).size() == 2;
    List<?> links = contentsOk ? (List<?>) linksRaw : List.of();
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
      main.put("static_defs", Map.of("opaque", List.of(BigInteger.valueOf(9))));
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

  private static void wideAndSiblingDepth() {
    // More than 128 containers, but only two containers open at once.
    // These independently catch missing '}' and missing ']' decrements.
    String siblings = "[" + "{},".repeat(255) + "{}]";
    Object arrays = MetadataArchive.parseBounded(
        siblings.getBytes(StandardCharsets.UTF_8), "wide array");
    check("256 sibling objects stay at depth 2",
        arrays instanceof List<?> values && values.size() == 256
            && values.stream().allMatch(Map.of()::equals), "");
    StringBuilder object = new StringBuilder("{");
    for (int i = 0; i < 256; i++) {
      if (i > 0) {
        object.append(',');
      }
      object.append('"').append('k').append(1000 + i).append("\":[]");
    }
    object.append('}');
    Object fields = MetadataArchive.parseBounded(
        object.toString().getBytes(StandardCharsets.UTF_8), "wide object");
    check("256 sibling arrays stay at depth 2",
        fields instanceof Map<?, ?> values && values.size() == 256
            && values.values().stream().allMatch(List.of()::equals), "");

    String branch = "[".repeat(127) + "]".repeat(127);
    Object deepSiblings = MetadataArchive.parseBounded(
        ("[" + branch + "," + branch + "]").getBytes(StandardCharsets.UTF_8), "siblings");
    check("two depth-128 branches independently fit",
        deepSiblings instanceof List<?> values && values.size() == 2, "");
    boolean refused = false;
    try {
      MetadataArchive.parseBounded(
          ("[" + "{},".repeat(256) + "[".repeat(128) + "]".repeat(128) + "]")
              .getBytes(StandardCharsets.UTF_8), "late depth");
    } catch (PruneError e) {
      refused = "late depth: JSON nesting exceeds 128".equals(e.getMessage());
    }
    check("depth 129 after wide siblings still refuses", refused, "");

    String quoted = "{[}]".repeat(256) + "\\\"" + "{[}]".repeat(256) + "\\";
    Map<String, Object> escaped = Map.of("a", quoted);
    check("many braces, escaped quote and backslashes stay inside string",
        escaped.equals(MetadataArchive.parseBounded(
            CanonicalJson.render(escaped).getBytes(StandardCharsets.UTF_8), "escaped braces")), "");
    for (int depth : new int[] {128, 129}) {
      String inner = "[".repeat(depth) + "]".repeat(depth);
      Map<String, Object> wrapper = Map.of("metadata", inner);
      check("inner depth " + depth + " does not count toward wrapper",
          wrapper.equals(MetadataArchive.parseBounded(
              CanonicalJson.render(wrapper).getBytes(StandardCharsets.UTF_8), "wrapper")), "");
    }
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
    // Pin the intended guard: the old depth bug also returned status 1 here.
    String reason = null;
    try {
      MetadataArchive.applyPlan(source, sha, dir.resolve("plan.json"), dir.resolve("capped-direct.jar"));
    } catch (PruneError e) {
      reason = e.getMessage();
    }
    check("4097 links reach the link-count guard",
        "plan document exceeds 4096 links".equals(reason), String.valueOf(reason));
    check("direct link-count refusal writes nothing", !Files.exists(dir.resolve("capped-direct.jar")), "");
  }

  private static void publishNoClobber() throws Exception {
    Path dir = scratch("ghcjvm-archive-publish-");
    // Direct primitive: the first publication wins with exact bytes and the
    // staging name is unlinked.
    Path stage = dir.resolve("stage.tmp");
    Files.write(stage, "winner".getBytes(StandardCharsets.UTF_8));
    Path dst = dir.resolve("out.json");
    MetadataArchive.publishFresh(stage, dst, "test");
    check("publish creates destination",
        "winner".equals(Files.readString(dst)), Files.readString(dst));
    check("publish unlinks staging", !Files.exists(stage), "");
    // A second publication onto the winner refuses; winner bytes unchanged.
    Path stage2 = dir.resolve("stage2.tmp");
    Files.write(stage2, "loser".getBytes(StandardCharsets.UTF_8));
    boolean refused = false;
    try {
      MetadataArchive.publishFresh(stage2, dst, "test");
    } catch (PruneError e) {
      refused = true;
    }
    check("second publish refuses", refused, "");
    check("winner bytes unchanged",
        "winner".equals(Files.readString(dst)), Files.readString(dst));
    Files.deleteIfExists(stage2);
    // Winner created after fresh-output preparation but before commit (the
    // exact TOCTOU window the old atomic-move publication lost): writeFresh
    // must refuse, leave the winner intact, and clean its own staging.
    Path dst2 = dir.resolve("out2.json");
    MetadataArchive.freshOutput(dst2, "test");
    Files.writeString(dst2, "racer");
    boolean raceRefused = false;
    try {
      MetadataArchive.writeFresh("late".getBytes(StandardCharsets.UTF_8), dst2, "test");
    } catch (PruneError e) {
      raceRefused = true;
    }
    check("post-preparation winner refuses", raceRefused, "");
    check("racer bytes unchanged",
        "racer".equals(Files.readString(dst2)), Files.readString(dst2));
    try (var listed = Files.list(dir)) {
      check("refusal cleans staging",
          listed.map(p -> p.getFileName().toString()).sorted().toList()
              .equals(List.of("out.json", "out2.json")),
          "");
    }
    // A dangling output alias refuses at preparation: nothing is ever
    // published through a symlink.
    Path dangling = dir.resolve("dangling.json");
    Files.createSymbolicLink(dangling, Path.of("nowhere.json"));
    boolean danglingRefused = false;
    try {
      MetadataArchive.freshOutput(dangling, "test");
    } catch (PruneError e) {
      danglingRefused = true;
    }
    check("dangling output alias refuses", danglingRefused, "");
  }

  private static void stagedWinnerRefuses() throws Exception {
    // End-to-end staged-JAR winner: the second apply onto a published
    // staged JAR refuses with the winner byte-identical.
    Path dir = scratch("ghcjvm-archive-stagedwinner-");
    Path source = writeFixture(dir, "program.jar", ENTRY_JSON);
    String sha = sha256Hex(Files.readAllBytes(source));
    Map<String, String> metadata =
        planMetadata(true, false, false, false, false, false, false);
    String plan = planJson(sha, metadata, "2", "5", "4", "2", "2", false, false, false);
    check("first stage exits 0", runApply(dir, source, sha, plan, "staged.jar") == 0, "");
    byte[] winner = Files.readAllBytes(dir.resolve("staged.jar"));
    check("second stage refuses", runApply(dir, source, sha, plan, "staged.jar") == 1, "");
    check("staged winner unchanged",
        java.util.Arrays.equals(winner, Files.readAllBytes(dir.resolve("staged.jar"))), "");
  }

  private static void entryBudgetDuringEnumeration() throws Exception {
    Pruner.ArchiveCaps tiny = new Pruner.ArchiveCaps(2, Long.MAX_VALUE, Long.MAX_VALUE);
    boolean belowOk = true;
    try {
      Pruner.requireEntryBudget(0, tiny);
      Pruner.requireEntryBudget(1, tiny);
    } catch (PruneError e) {
      belowOk = false;
    }
    check("budget below cap passes", belowOk, "");
    boolean atCapRefused = false;
    try {
      Pruner.requireEntryBudget(2, tiny);
    } catch (PruneError e) {
      atCapRefused = true;
    }
    check("budget at cap refuses before collecting", atCapRefused, "");
    boolean unboundedOk = true;
    try {
      Pruner.requireEntryBudget(Integer.MAX_VALUE - 1, Pruner.UNBOUNDED);
    } catch (PruneError e) {
      unboundedOk = false;
    }
    check("unbounded budget never fires", unboundedOk, "");
    // Integration: the 65537th entry refuses DURING enumeration instead of
    // after accumulating every name.
    Path dir = scratch("ghcjvm-archive-entrybudget-");
    Path jar = dir.resolve("many.jar");
    try (ZipOutputStream out = new ZipOutputStream(Files.newOutputStream(jar))) {
      for (int i = 0; i < 65537; i++) {
        writeEntry(out, "e" + i, new byte[0], ZipEntry.STORED);
      }
    }
    boolean manyRefused = false;
    String message = "";
    try {
      Pruner.readProgram(Files.readAllBytes(jar), MetadataArchive.ARCHIVE_CAPS);
    } catch (PruneError e) {
      manyRefused = true;
      message = e.getMessage();
    }
    check("65537 entries refuse", manyRefused, message);
    check("refusal names the entry cap", message.contains("65536"), message);
  }

  private static int zipU16(byte[] raw, int at) {
    return (raw[at] & 0xFF) | ((raw[at + 1] & 0xFF) << 8);
  }

  private static long zipU32(byte[] raw, int at) {
    return ((long) zipU16(raw, at)) | ((long) zipU16(raw, at + 2) << 16);
  }

  /**
   * Rewrite one central-directory uncompressed-size field: the declared
   * size lies while the local data, CRC, and actual bytes stay intact, so
   * declared sizes are never trusted by the bounded read.
   */
  private static byte[] withPatchedSize(byte[] jar, String target, long fakeSize) {
    int eocd = -1;
    for (int i = jar.length - 22; i >= 0 && i >= jar.length - 22 - 65557; i--) {
      if (jar[i] == 0x50 && jar[i + 1] == 0x4b && jar[i + 2] == 0x05 && jar[i + 3] == 0x06) {
        eocd = i;
        break;
      }
    }
    if (eocd < 0) {
      throw new PruneError("no end-of-central-directory");
    }
    int count = zipU16(jar, eocd + 10);
    int central = (int) zipU32(jar, eocd + 16);
    byte[] out = jar.clone();
    int p = central;
    for (int i = 0; i < count; i++) {
      if (!(out[p] == 0x50 && out[p + 1] == 0x4b && out[p + 2] == 0x01 && out[p + 3] == 0x02)) {
        throw new PruneError("bad central header");
      }
      int nameLen = zipU16(out, p + 28);
      int extraLen = zipU16(out, p + 30);
      int commentLen = zipU16(out, p + 32);
      String name = new String(out, p + 46, nameLen, StandardCharsets.UTF_8);
      if (name.equals(target)) {
        out[p + 24] = (byte) fakeSize;
        out[p + 25] = (byte) (fakeSize >>> 8);
        out[p + 26] = (byte) (fakeSize >>> 16);
        out[p + 27] = (byte) (fakeSize >>> 24);
        return out;
      }
      p += 46 + nameLen + extraLen + commentLen;
    }
    throw new PruneError("entry not found: " + target);
  }

  private static void boundedReadActualBytes() throws Exception {
    Path dir = scratch("ghcjvm-archive-boundedread-");
    // Big DEFLATED native payload: 20000 real bytes (the inflater ignores
    // the central-directory size, so a patched declaration exercises the
    // actual-bytes-vs-remaining path).
    byte[] big = new byte[20000];
    for (int i = 0; i < big.length; i++) {
      big[i] = (byte) ('a' + (i % 26));
    }
    Path jar = dir.resolve("program.jar");
    try (ZipOutputStream out = new ZipOutputStream(Files.newOutputStream(jar))) {
      writeEntry(out, Pruner.ENTRY_PATH,
          ENTRY_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "hs/main/Main.class",
          MAIN_CLASS_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.STORED);
      writeEntry(out, "hs/main/Main.link.json",
          MAIN_LINK_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "hs/other/Other.link.json",
          OTHER_LINK_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "NATIVE/native.json", big, ZipEntry.DEFLATED);
    }
    byte[] honest = Files.readAllBytes(jar);
    long prefix = ENTRY_JSON.getBytes(StandardCharsets.UTF_8).length
        + MAIN_CLASS_PAYLOAD.getBytes(StandardCharsets.UTF_8).length
        + MAIN_LINK_JSON.getBytes(StandardCharsets.UTF_8).length
        + OTHER_LINK_JSON.getBytes(StandardCharsets.UTF_8).length;
    for (long fakeSize : new long[] {10, 0}) {
      byte[] lied = withPatchedSize(honest, "NATIVE/native.json", fakeSize);
      try (ZipFile check = new ZipFile(
          Files.write(dir.resolve("lied" + fakeSize + ".jar"), lied).toFile())) {
        check("declared size lies: " + fakeSize,
            check.getEntry("NATIVE/native.json").getSize() == fakeSize, "");
      }
      // Remaining budget covers the honest prefix plus 50 bytes: the 20000
      // actual bytes refuse, naming the understated entry.
      Pruner.ArchiveCaps totalCaps = new Pruner.ArchiveCaps(
          Integer.MAX_VALUE, Long.MAX_VALUE, prefix + 50);
      String totalMessage = refuseMessage(lied, totalCaps);
      check("understated size refuses against remaining: " + fakeSize,
          totalMessage.contains("NATIVE/native.json")
              && totalMessage.contains("bounded allocation profile"),
          totalMessage);
      // Per-entry budget above every honest payload: the declared 10/0
      // passes the early check, then the streaming read refuses on the
      // 20000 actual bytes, naming the understated entry.
      long maxHonest = Math.max(
          ENTRY_JSON.getBytes(StandardCharsets.UTF_8).length,
          Math.max(MAIN_CLASS_PAYLOAD.getBytes(StandardCharsets.UTF_8).length,
              Math.max(MAIN_LINK_JSON.getBytes(StandardCharsets.UTF_8).length,
                  OTHER_LINK_JSON.getBytes(StandardCharsets.UTF_8).length)));
      Pruner.ArchiveCaps entryCaps = new Pruner.ArchiveCaps(
          Integer.MAX_VALUE, maxHonest + 50, Long.MAX_VALUE);
      String entryMessage = refuseMessage(lied, entryCaps);
      check("understated size refuses against per-entry budget: " + fakeSize,
          entryMessage.contains("NATIVE/native.json")
              && entryMessage.contains("bounded allocation profile"),
          entryMessage);
      // Control: the same lied JAR under UNBOUNDED reads fully (CRC intact)
      // and then refuses on the size mismatch, proving the fixture is
      // otherwise valid.
      String unboundedMessage = refuseMessage(lied, Pruner.UNBOUNDED);
      check("unbounded detects the size lie: " + fakeSize,
          unboundedMessage.contains("NATIVE/native.json")
              && unboundedMessage.contains("corrupt ZIP payload"),
          unboundedMessage);
    }
    // Small profiles against the honest standard fixture: the honestly
    // declared entry.json refuses against a 32-byte per-entry cap and
    // against a 60-byte total budget.
    Path std = writeFixture(dir, "std.jar", ENTRY_JSON);
    byte[] stdBytes = Files.readAllBytes(std);
    String perEntryMessage = refuseMessage(stdBytes,
        new Pruner.ArchiveCaps(Integer.MAX_VALUE, 32, Long.MAX_VALUE));
    check("honest payload refuses small per-entry cap",
        perEntryMessage.contains(Pruner.ENTRY_PATH), perEntryMessage);
    String totalMessage = refuseMessage(stdBytes,
        new Pruner.ArchiveCaps(Integer.MAX_VALUE, Long.MAX_VALUE, 60));
    check("honest payload refuses small total budget",
        totalMessage.contains(Pruner.ENTRY_PATH), totalMessage);
  }

  private static String refuseMessage(byte[] jar, Pruner.ArchiveCaps caps) {
    try {
      Pruner.readProgram(jar, caps);
    } catch (PruneError e) {
      return e.getMessage();
    } catch (Exception e) {
      return "unexpected: " + e;
    }
    return "accepted";
  }

  private static String printable(String s) {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c >= 0x20 && c < 0x7F) {
        sb.append(c);
      } else {
        sb.append(String.format("\\u%04x", (int) c));
      }
    }
    return sb.toString();
  }

  private static void sizePremeasurement() {
    // utf8Length is exact for every code-point class, measured against the
    // real encoder, so the check itself cannot drift from the product.
    for (String s : new String[] {"abc", "é", "€", "𝄞", "\ud800", "\udc00", "a\ud800b\udc00c𝄞€é"}) {
      long predicted = MetadataArchive.utf8Length(s);
      long actual = s.getBytes(StandardCharsets.UTF_8).length;
      check("utf8Length exact: " + printable(s), predicted == actual,
          predicted + " vs " + actual);
    }
    // escapedUtf8Size is exact against the real renderer (plus 2 quotes).
    for (String s : new String[] {"abc", "a\"b\\c", "a\nb\tc", "€𝄞", "\u007f", "\u0000", ""}) {
      long predicted =
          2 + MetadataArchive.escapedUtf8Size(s.getBytes(StandardCharsets.UTF_8));
      long actual =
          CanonicalJson.render(s).getBytes(StandardCharsets.UTF_8).length;
      check("escapedUtf8Size exact: " + printable(s), predicted == actual,
          predicted + " vs " + actual);
    }
    // Decoded-document, aggregate, and outer-output caps: exact acceptance
    // with +1 refusal, using the factored cap helpers (no allocation).
    check("decoded doc exact accepted",
        acceptsBytes(MetadataArchive.DECODED_DOC_MAX, MetadataArchive.DECODED_DOC_MAX), "");
    check("decoded doc +1 refuses",
        refusesBytes(MetadataArchive.DECODED_DOC_MAX + 1, MetadataArchive.DECODED_DOC_MAX), "");
    check("aggregate exact accepted",
        Pruner.addCapped(MetadataArchive.DECODED_SUM_MAX - 1, 1,
            MetadataArchive.DECODED_SUM_MAX, "s") == MetadataArchive.DECODED_SUM_MAX,
        "");
    check("aggregate +1 refuses",
        refusesSum(MetadataArchive.DECODED_SUM_MAX, 1, MetadataArchive.DECODED_SUM_MAX), "");
    check("outer output exact accepted",
        acceptsBytes(MetadataArchive.TRANSPORT_FILE_MAX, MetadataArchive.TRANSPORT_FILE_MAX), "");
    check("outer output +1 refuses",
        refusesBytes(MetadataArchive.TRANSPORT_FILE_MAX + 1, MetadataArchive.TRANSPORT_FILE_MAX),
        "");
  }

  private static boolean acceptsBytes(long size, long cap) {
    try {
      MetadataArchive.requireBytes(size, cap, "b");
      return true;
    } catch (PruneError e) {
      return false;
    }
  }

  private static boolean refusesBytes(long size, long cap) {
    return !acceptsBytes(size, cap);
  }

  private static boolean refusesSum(long total, long addend, long cap) {
    try {
      Pruner.addCapped(total, addend, cap, "s");
      return false;
    } catch (PruneError e) {
      return true;
    }
  }

  private static void exportLinkCountBoundary() throws Exception {
    // Export-path link count: exactly 4096 tiny links export, the 4097th
    // refuses before any metadata string is collected.
    for (int count : new int[] {4096, 4097}) {
      Path dir = scratch("ghcjvm-archive-exportlinks-");
      Path jar = dir.resolve("program.jar");
      try (ZipOutputStream out = new ZipOutputStream(Files.newOutputStream(jar))) {
        writeEntry(out, Pruner.ENTRY_PATH,
            ENTRY_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
        for (int i = 0; i < count; i++) {
          // Minimal valid manifest: readProgram requires a non-empty module
          // name, ghc-jvm-link version 2, a non-empty RTS ABI, and bindings
          // and constructors arrays (empty here). Keys are already canonical
          // order; modules are unique per link.
          String link = "{\"bindings\":[],\"constructors\":[],\"format\":\"ghc-jvm-link\","
              + "\"module\":\"M" + i + "\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"version\":2}";
          writeEntry(out, "hs/m" + i + ".link.json",
              link.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
        }
      }
      String sha = sha256Hex(Files.readAllBytes(jar));
      Path out = dir.resolve("export.json");
      int code = MetadataArchive.run(new String[] {"export", "--program", jar.toString(),
          "--validated-sha256", sha, "--out", out.toString()});
      if (count == 4096) {
        check("4096 links export exits 0", code == 0, "code " + code);
      } else {
        check("4097 links export refuses", code == 1, "code " + code);
        check("4097 links export writes nothing", !Files.exists(out), "");
      }
    }
  }

  /**
   * Independent composite check for the export size prediction: decompose
   * small export-shaped documents (skeleton + escaped body sizes + link
   * templates + commas) and require byte-equality with the real renderer,
   * which is the ground truth. Tricky contents (quotes, backslash,
   * controls, non-ASCII, empty) across 0/1/2 links pin the composition:
   * the parent formula's two erroneous -2 terms fail the no-link case by
   * exactly 4 bytes (recorded ASCII counterexample: actual 321B vs
   * predicted 317B for a 64-hex SHA plus the recorded entry root).
   */
  private static void exportSizePrediction() {
    String sha =
        "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
    String entry =
        "{\"declaring_module\":\"Main\",\"entry\":{},\"io\":true,\"schema\":1}";
    checkExportPrediction("no links", sha, entry, List.of());
    checkExportPrediction("one tricky link", sha, entry,
        List.<String[]>of(new String[] {"hs/a.link.json", "q\"b\\c\n€"}));
    checkExportPrediction("two links incl empty metadata", sha, entry,
        List.of(new String[] {"hs/a.link.json", "{\"bindings\":[]}"},
            new String[] {"hs/b.link.json", ""}));
  }

  private static void checkExportPrediction(
      String label, String sha, String entry, List<String[]> links) {
    Map<String, Object> skeleton = new LinkedHashMap<>();
    skeleton.put("format", "ghc-jvm-metadata-prune-export");
    skeleton.put("version", BigInteger.ONE);
    skeleton.put("program_sha256", "");
    skeleton.put("entry", "");
    skeleton.put("links", List.of());
    long skeletonSize =
        CanonicalJson.render(skeleton).getBytes(StandardCharsets.UTF_8).length;
    List<Object> renderedLinks = new ArrayList<>(links.size());
    long predicted = skeletonSize
        + MetadataArchive.escapedUtf8Size(sha.getBytes(StandardCharsets.UTF_8))
        + MetadataArchive.escapedUtf8Size(entry.getBytes(StandardCharsets.UTF_8));
    for (String[] link : links) {
      Map<String, Object> item = new LinkedHashMap<>();
      item.put("path", link[0]);
      item.put("metadata", link[1]);
      renderedLinks.add(item);
      predicted += 25
          + MetadataArchive.escapedUtf8Size(link[0].getBytes(StandardCharsets.UTF_8))
          + MetadataArchive.escapedUtf8Size(link[1].getBytes(StandardCharsets.UTF_8));
    }
    if (!links.isEmpty()) {
      predicted += links.size() - 1;
    }
    Map<String, Object> doc = new LinkedHashMap<>();
    doc.put("format", "ghc-jvm-metadata-prune-export");
    doc.put("version", BigInteger.ONE);
    doc.put("program_sha256", sha);
    doc.put("entry", entry);
    doc.put("links", renderedLinks);
    long actual =
        CanonicalJson.render(doc).getBytes(StandardCharsets.UTF_8).length;
    check("export prediction exact: " + label, predicted == actual,
        predicted + " vs " + actual);
  }
}
