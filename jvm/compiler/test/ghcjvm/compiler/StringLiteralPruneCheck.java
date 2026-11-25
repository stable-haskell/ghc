// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann. Apache-2.0.
//
// StringLiteralPruneCheck: top-level and expression string literals must
// survive whole-program pruning when reachable (dom-lt: pruning failed with
// "reachable binding is missing: $lit..." when a reachable binding referenced
// a literal the manifest did not define), while genuinely missing bindings
// must still be refused.

package ghcjvm.compiler;

import ghcjvm.compiler.prune.Pruner;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Focused regression check for string-literal retention across pruning. */
public final class StringLiteralPruneCheck {
  private StringLiteralPruneCheck() {}

  private static final String FIXTURES = "jvm/compiler/test/ghcjvm/compiler/fixtures/string-prune";
  private static final String W5_FIXTURES = "jvm/compiler/test/ghcjvm/compiler/fixtures/wave5-closure";

  public static void main(String[] args) throws Exception {
    int failures = run();
    if (failures != 0) {
      System.out.println("STRING-LITERAL-PRUNE-CHECK: FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("STRING-LITERAL-PRUNE-CHECK: PASS");
  }

  /** Runs every leg; returns the failure count (0 is green). */
  public static int run() {
    int failures = 0;
    failures += leg("manifest consistency", StringLiteralPruneCheck::manifestConsistency);
    failures += leg("manifest refused row", StringLiteralPruneCheck::manifestRefusedRow);
    failures += leg("prune walk", StringLiteralPruneCheck::pruneWalk);
    failures += leg("prune walk negative", StringLiteralPruneCheck::pruneWalkNegative);
    failures += leg("program prune", StringLiteralPruneCheck::programPrune);
    failures += leg("linker true refusal", StringLiteralPruneCheck::linkerTrueRefusal);
    failures += leg("all forms consistency", StringLiteralPruneCheck::allFormsConsistency);
    return failures;
  }

  private interface Leg {
    void run() throws Exception;
  }

  private static int leg(String name, Leg leg) {
    try {
      leg.run();
      System.out.println("string-prune[" + name + "]: ok");
      return 0;
    } catch (AssertionError | Exception e) {
      System.out.println("string-prune[" + name + "]: FAIL: " + e.getMessage());
      return 1;
    }
  }

  private static Path fixtureDir() {
    Path direct = Path.of(FIXTURES);
    if (Files.isDirectory(direct)) {
      return direct;
    }
    return Path.of("test", FIXTURES);
  }

  private static Path stageFixtures(String... names) throws Exception {
    Path tmp = Files.createTempDirectory("strprune");
    for (String name : names) {
      Files.copy(fixtureDir().resolve(name), tmp.resolve(name));
    }
    return tmp;
  }

  private static Path w5FixtureDir() {
    Path direct = Path.of(W5_FIXTURES);
    if (Files.isDirectory(direct)) {
      return direct;
    }
    return Path.of("test", W5_FIXTURES);
  }

  // Wave 5 closure fixtures: synthetic `$lit` literals nested in every
  // admittable expression form (case scrutinees in the dom-lt
  // pattern-failure shape, App and ConE arguments, static constructor
  // arguments, closure bodies, cross-module top-level and worker
  // literals) stay internally consistent: every manifest ref names a
  // defined binding, and every referenced `$lit` has an addr definition.
  // Detailed retention legs (prune walk, production pruner, worker
  // resolution, negatives) live in Wave5OptimizedClosureCheck; this leg
  // guards the shared guarantee in this check too.
  private static void allFormsConsistency() throws Exception {
    Path tmp = Files.createTempDirectory("strprune-w5");
    List<Path> paths = new ArrayList<>();
    for (String name : List.of("W5Lib.jstg.json", "W5Main.jstg.json")) {
      Files.copy(w5FixtureDir().resolve(name), tmp.resolve(name));
      paths.add(tmp.resolve(name));
    }
    Map<String, byte[]> entries = Main.compile(paths);
    Map<String, Map<String, Object>> byId = new LinkedHashMap<>();
    int manifests = 0;
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      manifests++;
      byId.putAll(bindingsById(parseManifest(e.getValue())));
    }
    if (manifests != 2) {
      throw new AssertionError("expected 2 link manifests, got " + manifests);
    }
    List<String> dangling = new ArrayList<>();
    for (Map<String, Object> body : byId.values()) {
      for (String rk : refKeys(body)) {
        if (!byId.containsKey(rk)) {
          dangling.add(Json.render(body.get("id")) + " -> " + rk);
        }
      }
    }
    if (!dangling.isEmpty()) {
      throw new AssertionError("dangling refs: " + dangling);
    }
    int lits = 0;
    for (Map.Entry<String, Map<String, Object>> e : byId.entrySet()) {
      if (e.getKey().contains("\"name\":\"$lit")) {
        lits++;
        if (!"addr".equals(e.getValue().get("kind"))) {
          throw new AssertionError(
              "literal kind is " + e.getValue().get("kind") + ", want addr: " + e.getKey());
        }
      }
    }
    if (lits < 7) {
      throw new AssertionError("too few synthetic literals defined: " + lits);
    }
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> parseManifest(byte[] bytes) throws Json.Refused {
    return (Map<String, Object>) Json.parse(bytes, Json.MAX_MANIFEST_DEPTH);
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Map<String, Object>> bindingsById(Map<String, Object> manifest) {
    Map<String, Map<String, Object>> out = new LinkedHashMap<>();
    for (Object b : (List<Object>) manifest.get("bindings")) {
      Map<String, Object> body = (Map<String, Object>) b;
      out.put(Json.render(body.get("id")), body);
    }
    return out;
  }

  @SuppressWarnings("unchecked")
  private static List<String> refKeys(Map<String, Object> body) {
    List<String> out = new ArrayList<>();
    Object refs = body.get("refs");
    if (refs instanceof List) {
      for (Object r : (List<Object>) refs) {
        if (r instanceof Map && "binding".equals(((Map<String, Object>) r).get("entity"))) {
          out.add(Json.render(r));
        }
      }
    }
    return out;
  }

  private static Map<String, byte[]> linkManifests(Map<String, byte[]> entries) {
    Map<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (e.getKey().endsWith(".link.json")) {
        out.put(e.getKey(), e.getValue());
      }
    }
    return out;
  }

  private static Map<String, byte[]> compileStaged(String... names) throws Exception {
    Path tmp = stageFixtures(names);
    List<Path> paths = new ArrayList<>();
    for (String name : names) {
      paths.add(tmp.resolve(name));
    }
    return Main.compile(paths);
  }

  // Every manifest ref must name a binding the program defines (manifests are
  // internally consistent: refs subset of the program-wide binding ids). The
  // dom-lt failure was a manifest whose refs named a $lit literal binding it
  // never emitted.
  private static void manifestConsistency() throws Exception {
    Map<String, byte[]> entries = compileStaged("StrLib.jstg.json", "StrMain.jstg.json");
    Map<String, byte[]> manifests = linkManifests(entries);
    if (manifests.size() != 2) {
      throw new AssertionError("expected 2 link manifests, got " + manifests.size());
    }
    Map<String, Map<String, Object>> byId = new LinkedHashMap<>();
    for (byte[] bytes : manifests.values()) {
      byId.putAll(bindingsById(parseManifest(bytes)));
    }
    List<String> dangling = new ArrayList<>();
    for (Map<String, Object> body : byId.values()) {
      for (String rk : refKeys(body)) {
        if (!byId.containsKey(rk)) {
          dangling.add(Json.render(body.get("id")) + " -> " + rk);
        }
      }
    }
    if (!dangling.isEmpty()) {
      throw new AssertionError("dangling refs: " + dangling);
    }
    // The inline case-scrutinee literal (the dom-lt shape) is materialized.
    String inlineLit =
        "{\"entity\":\"binding\",\"module\":\"StrMain\","
            + "\"name\":\"$lit696e6c696e6520646f6d2d6c74\",\"ns\":\"v\",\"unit\":\"main\"}";
    if (!byId.containsKey(inlineLit)) {
      throw new AssertionError("inline $lit binding missing from StrMain manifest");
    }
    Map<String, Object> lit = byId.get(inlineLit);
    if (!"addr".equals(lit.get("kind"))) {
      throw new AssertionError("inline $lit kind is " + lit.get("kind") + ", want addr");
    }
  }

  // The refused binding keeps its row (kind refused, true refusal) but must
  // not carry refs to bindings the manifest never emitted: its expression
  // literal was never materialized because its code was skipped.
  private static void manifestRefusedRow() throws Exception {
    Map<String, byte[]> entries = compileStaged("StrRefused.jstg.json");
    Map<String, byte[]> manifests = linkManifests(entries);
    if (manifests.size() != 1) {
      throw new AssertionError("expected 1 link manifest, got " + manifests.size());
    }
    Map<String, Object> manifest = parseManifest(manifests.values().iterator().next());
    Map<String, Map<String, Object>> byId = bindingsById(manifest);
    String badKey =
        "{\"entity\":\"binding\",\"module\":\"StrRefused\",\"name\":\"bad\",\"ns\":\"v\",\"unit\":\"main\"}";
    Map<String, Object> bad = byId.get(badKey);
    if (bad == null) {
      throw new AssertionError("refused bad row missing from manifest");
    }
    if (!"refused".equals(bad.get("kind"))) {
      throw new AssertionError("bad row kind is " + bad.get("kind") + ", want refused");
    }
    String refusal = String.valueOf(bad.get("refusal"));
    if (!refusal.contains("frobnicator#")) {
      throw new AssertionError("bad row refusal lost the true cause: " + refusal);
    }
    for (String rk : refKeys(bad)) {
      if (!byId.containsKey(rk)) {
        throw new AssertionError("refused row carries dangling ref " + rk);
      }
    }
    if (!refKeys(bad).isEmpty()) {
      throw new AssertionError("refused row keeps refs " + refKeys(bad) + ", want none");
    }
  }

  // The batch-driver reachability walk (the dom-lt throw site) accepts the
  // program: every reachable top-level and expression string is indexed, and
  // the walk reaches them.
  private static void pruneWalk() throws Exception {
    Map<String, byte[]> entries =
        compileStaged("StrLib.jstg.json", "StrMain.jstg.json", "StrRefused.jstg.json");
    Map<String, byte[]> emitted = linkManifests(entries);
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(Map.of());
    var reached = UpstreamTestsuiteBatchDriver.computeReached(emitted, prune);
    List<String> want =
        List.of(
            "{\"entity\":\"binding\",\"module\":\"StrLib\",\"name\":\"greeting\",\"ns\":\"v\",\"unit\":\"main\"}",
            "{\"entity\":\"binding\",\"module\":\"StrMain\",\"name\":\"banner\",\"ns\":\"v\",\"unit\":\"main\"}",
            "{\"entity\":\"binding\",\"module\":\"StrMain\","
                + "\"name\":\"$lit696e6c696e6520646f6d2d6c74\",\"ns\":\"v\",\"unit\":\"main\"}");
    for (String key : want) {
      if (!reached.contains(key)) {
        throw new AssertionError("reachable string not reached: " + key);
      }
    }
  }

  // A genuinely missing binding still refuses loudly.
  private static void pruneWalkNegative() throws Exception {
    Map<String, Object> ghost = new LinkedHashMap<>();
    ghost.put("entity", "binding");
    ghost.put("module", "StrMain");
    ghost.put("name", "ghost");
    ghost.put("ns", "v");
    ghost.put("unit", "main");
    Map<String, Object> body = new LinkedHashMap<>();
    body.put("id", ghost);
    body.put("refs", List.of());
    body.put("kind", "function");
    Map<String, Object> manifest = new LinkedHashMap<>();
    manifest.put("bindings", List.of(body));
    Map<String, byte[]> emitted =
        Map.of(
            "hs/main/StrMain.link.json",
            Json.render(manifest).getBytes(StandardCharsets.UTF_8));
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(Map.of());
    // Seed the walk with a ref the program never defines.
    Map<String, Object> seederBody = new LinkedHashMap<>();
    Map<String, Object> seederId = new LinkedHashMap<>(ghost);
    seederId.put("name", "seeder");
    seederBody.put("id", seederId);
    Map<String, Object> missing = new LinkedHashMap<>();
    missing.put("entity", "binding");
    missing.put("module", "StrMain");
    missing.put("name", "gone");
    missing.put("ns", "v");
    missing.put("unit", "main");
    seederBody.put("refs", List.of(missing));
    seederBody.put("kind", "function");
    Map<String, Object> seederManifest = new LinkedHashMap<>();
    seederManifest.put("bindings", List.of(seederBody));
    Map<String, byte[]> withSeeder = new LinkedHashMap<>(emitted);
    withSeeder.put(
        "hs/main/Seeder.link.json",
        Json.render(seederManifest).getBytes(StandardCharsets.UTF_8));
    try {
      UpstreamTestsuiteBatchDriver.computeReached(withSeeder, prune);
    } catch (java.io.IOException e) {
      if (e.getMessage() != null && e.getMessage().contains("reachable binding is missing")) {
        return;
      }
      throw new AssertionError("wrong io-error: " + e.getMessage());
    }
    throw new AssertionError("ghost ref did not refuse");
  }

  private static String sha256Hex(byte[] bytes) throws Exception {
    MessageDigest digest = MessageDigest.getInstance("SHA-256");
    byte[] sum = digest.digest(bytes);
    StringBuilder sb = new StringBuilder();
    for (byte x : sum) {
      sb.append(String.format("%02x", x));
    }
    return sb.toString();
  }

  // The production program pruner keeps reachable strings (same-module,
  // cross-module, inline expression) and drops dead bindings, without
  // throwing on the refused fixture's stripped refs.
  private static void programPrune() throws Exception {
    Map<String, byte[]> entries =
        compileStaged("StrLib.jstg.json", "StrMain.jstg.json", "StrRefused.jstg.json");
    Path tmp = Files.createTempDirectory("strprune-jar");
    Path source = tmp.resolve("program.jar");
    Main.writeJar(source, entries);
    Path pruned = tmp.resolve("program-pruned.jar");
    Map<String, Object> stats =
        Pruner.pruneProgramJar(source, pruned, sha256Hex(Files.readAllBytes(source)));
    long original = ((Number) stats.get("original_bindings")).longValue();
    if (original < 6) {
      throw new AssertionError("too few bindings in: " + original);
    }
    byte[] mainLink = null;
    try (java.util.zip.ZipFile archive = new java.util.zip.ZipFile(pruned.toFile())) {
      var items = archive.entries();
      while (items.hasMoreElements()) {
        var info = items.nextElement();
        if (!info.isDirectory() && info.getName().endsWith("StrMain.link.json")) {
          mainLink = archive.getInputStream(info).readAllBytes();
        }
      }
    }
    if (mainLink == null) {
      throw new AssertionError("pruned jar lost StrMain.link.json");
    }
    Map<String, Map<String, Object>> byId = bindingsById(parseManifest(mainLink));
    List<String> keep =
        List.of(
            "{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"}",
            "{\"entity\":\"binding\",\"module\":\"StrMain\",\"name\":\"banner\",\"ns\":\"v\",\"unit\":\"main\"}",
            "{\"entity\":\"binding\",\"module\":\"StrMain\","
                + "\"name\":\"$lit696e6c696e6520646f6d2d6c74\",\"ns\":\"v\",\"unit\":\"main\"}");
    for (String key : keep) {
      if (!byId.containsKey(key)) {
        throw new AssertionError("pruned manifest dropped reachable " + key);
      }
    }
    for (String key : byId.keySet()) {
      if (key.contains("\"name\":\"dead\"") || key.contains("\"name\":\"dusty\"")) {
        throw new AssertionError("pruned manifest kept dead " + key);
      }
    }
  }

  // Linking a program that reaches the refused binding reports the genuine
  // refusal, never a missing identity for its unmaterialized literal.
  private static void linkerTrueRefusal() throws Exception {
    Map<String, byte[]> entries = compileStaged("StrRefused.jstg.json");
    Map<String, byte[]> jarFiles = new LinkedHashMap<>(entries);
    try {
      new Linker(jarFiles).link("StrRefused", "entry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused e) {
      if (e.getMessage() != null && e.getMessage().contains("frobnicator#")) {
        return;
      }
      throw new AssertionError("wrong refusal: " + e.getMessage());
    }
    throw new AssertionError("refused binding linked cleanly");
  }
}
