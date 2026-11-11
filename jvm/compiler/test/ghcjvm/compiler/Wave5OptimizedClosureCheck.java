// Copyright (c) 2026 Moritz Angermann. Apache-2.0.
//
// Wave5OptimizedClosureCheck: Wave 5 (`WT-W5-OPTIMIZED-CLOSURE`) closure
// completeness and synthetic-literal retention.
//
// `spectral/dom-lt` at `-O1` failed whole-program pruning with
// "reachable binding is missing: $lit..." for a synthetic expression
// literal, and `shootout/fasta` at `-O1` referenced the bytestring
// specialization worker `packChars_$spackChunks` missing from the `-O1`
// closure. The fixtures below (`fixtures/wave5-closure/`, generated once
// by a throwaway script, checked in as data like the `string-prune`
// fixtures) pin the compiler side of that contract at fixture scale:
//
// + every synthetic `$lit` nested in any admittable expression form
//   (case scrutinee bodies in the dom-lt pattern-failure shape, App and
//   ConE arguments, top-level and let-bound static constructor arguments,
//   closure bodies, cross-module top-level and worker literals) is
//   defined in `Codegen.manifest()`, is reached by the prune walk, and
//   is kept by `Pruner.pruneProgramJar`;
// + a cross-module `$`-named specialization-style worker resolves exactly
//   like any other binding when its defining module is present;
// - a genuinely missing binding (even a worker-shaped `$s` ghost) still
//   refuses loudly with `reachable binding is missing` (INV-TEST-003:
//   missing-binding errors are never silenced);
// - refused bindings keep their row and report the genuine refusal.
//
// Full-program execution proof (dom-lt `7` bytes, fasta byte-identical
// output) lives in the batch-driver/nofib runs, not here: these legs run
// hermetically on fixtures through `Main.compile`.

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

/** Focused Wave 5 checks for optimized-closure literal/worker retention. */
@SuppressWarnings("unchecked")
public final class Wave5OptimizedClosureCheck {
  private Wave5OptimizedClosureCheck() {}

  private static final String FIXTURES = "jvm/compiler/test/ghcjvm/compiler/fixtures/wave5-closure";

  public static void main(String[] args) throws Exception {
    int failures = run();
    if (failures != 0) {
      System.out.println("WAVE5-OPTIMIZED-CLOSURE-CHECK: FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("WAVE5-OPTIMIZED-CLOSURE-CHECK: PASS");
  }

  /** Runs every leg; returns the failure count (0 is green). */
  public static int run() {
    int failures = 0;
    failures += leg("manifest consistency", Wave5OptimizedClosureCheck::manifestConsistency);
    failures += leg("worker resolution", Wave5OptimizedClosureCheck::workerResolution);
    failures += leg("prune walk", Wave5OptimizedClosureCheck::pruneWalk);
    failures += leg("program prune", Wave5OptimizedClosureCheck::programPrune);
    failures += leg("pruner ghost refuses", Wave5OptimizedClosureCheck::prunerGhostRefuses);
    failures += leg("refused true cause", Wave5OptimizedClosureCheck::refusedTrueCause);
    return failures;
  }

  private interface Leg {
    void run() throws Exception;
  }

  private static int leg(String name, Leg leg) {
    try {
      leg.run();
      System.out.println("wave5-closure[" + name + "]: ok");
      return 0;
    } catch (AssertionError | Exception e) {
      System.out.println("wave5-closure[" + name + "]: FAIL: " + e.getMessage());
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
    Path tmp = Files.createTempDirectory("w5closure");
    for (String name : names) {
      Files.copy(fixtureDir().resolve(name), tmp.resolve(name));
    }
    return tmp;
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

  private static String key(String module, String name) {
    return "{\"entity\":\"binding\",\"module\":\""
        + module + "\",\"name\":\"" + name + "\",\"ns\":\"v\",\"unit\":\"main\"}";
  }

  private static String litKey(String module, String text) {
    StringBuilder hex = new StringBuilder();
    for (byte x : text.getBytes(StandardCharsets.UTF_8)) {
      hex.append(String.format("%02x", x));
    }
    return key(module, "$lit" + hex);
  }

  private static final List<String> W5_LITS =
      List.of(
          litKey("W5Lib", "worker lit"),
          litKey("W5Main", "static arg"),
          litKey("W5Main", "lit body"),
          litKey("W5Main", "callee lit"),
          litKey("W5Main", "app arg"),
          litKey("W5Main", "caller addr"),
          litKey("W5Main", "con arg"));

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

  // Every manifest ref names a binding the program defines, and every
  // synthetic literal nested in any admittable form is defined as an
  // addr binding: case scrutinees (the dom-lt pattern-failure shape),
  // App/ConE arguments, static constructor arguments, closure bodies,
  // and cross-module top-level/worker literals.
  private static void manifestConsistency() throws Exception {
    Map<String, byte[]> entries = compileStaged("W5Lib.jstg.json", "W5Main.jstg.json");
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
    for (String lit : W5_LITS) {
      Map<String, Object> row = byId.get(lit);
      if (row == null) {
        throw new AssertionError("synthetic literal missing from manifest: " + lit);
      }
      if (!"addr".equals(row.get("kind"))) {
        throw new AssertionError("literal kind is " + row.get("kind") + ", want addr: " + lit);
      }
    }
    // The top-level static constructor keeps its row and its static_defs
    // row names the synthetic literal edge.
    String statik = key("W5Main", "mkBoxStatic");
    Map<String, Object> srow = byId.get(statik);
    if (srow == null || !"static".equals(srow.get("kind"))) {
      throw new AssertionError("static binding row missing or not static: " + statik);
    }
    boolean staticDefFound = false;
    for (byte[] bytes : manifests.values()) {
      Map<String, Object> manifest = parseManifest(bytes);
      Object defs = manifest.get("static_defs");
      if (defs instanceof List) {
        for (Object d : (List<Object>) defs) {
          if (d instanceof Map && statik.equals(Json.render(((Map<String, Object>) d).get("id")))) {
            staticDefFound = true;
            String rendered = Json.render(d);
            if (!rendered.contains(litKey("W5Main", "static arg"))) {
              throw new AssertionError("static_defs row lost the literal edge: " + rendered);
            }
          }
        }
      }
    }
    if (!staticDefFound) {
      throw new AssertionError("static_defs row missing for " + statik);
    }
    if (!byId.containsKey(key(":Main", "main"))) {
      throw new AssertionError("entry :Main.main missing from manifest");
    }
  }

  // A cross-module `$`-named specialization-style worker resolves exactly
  // like any other binding when its defining module is present (the fasta
  // `-O1` shape: `packChars_$spackChunks`): the caller refs it, the
  // defining manifest rows it as a function with its arity, and the
  // top-level string item it is called on rows as an addr binding.
  private static void workerResolution() throws Exception {
    Map<String, byte[]> entries = compileStaged("W5Lib.jstg.json", "W5Main.jstg.json");
    Map<String, byte[]> manifests = linkManifests(entries);
    Map<String, Map<String, Object>> byId = new LinkedHashMap<>();
    for (byte[] bytes : manifests.values()) {
      byId.putAll(bindingsById(parseManifest(bytes)));
    }
    String worker = key("W5Lib", "packChars_$spackChunks");
    Map<String, Object> wrow = byId.get(worker);
    if (wrow == null) {
      throw new AssertionError("worker binding missing from manifest: " + worker);
    }
    if (!"function".equals(wrow.get("kind"))) {
      throw new AssertionError("worker kind is " + wrow.get("kind") + ", want function");
    }
    if (!Integer.valueOf(2).equals(((Number) wrow.get("arity")).intValue())) {
      throw new AssertionError("worker arity is " + wrow.get("arity") + ", want 2");
    }
    Map<String, Object> caller = byId.get(key("W5Main", "fWorkerCall"));
    if (caller == null || !refKeys(caller).contains(worker)) {
      throw new AssertionError("fWorkerCall does not ref the worker");
    }
    Map<String, Object> banner = byId.get(key("W5Lib", "banner"));
    if (banner == null || !"addr".equals(banner.get("kind"))) {
      throw new AssertionError("top-level banner row missing or not addr");
    }
    Map<String, Object> topUse = byId.get(key("W5Main", "fTopUse"));
    if (topUse == null || !refKeys(topUse).contains(key("W5Lib", "banner"))) {
      throw new AssertionError("fTopUse does not ref the banner");
    }
  }

  // The batch-driver reachability walk (the dom-lt throw site) reaches the
  // entry, every exercised form, the worker, the banner, every synthetic
  // literal, and the static, without refusing.
  private static void pruneWalk() throws Exception {
    Map<String, byte[]> entries =
        compileStaged("W5Lib.jstg.json", "W5Main.jstg.json", "W5Refused.jstg.json");
    Map<String, byte[]> emitted = linkManifests(entries);
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(Map.of());
    var reached = UpstreamTestsuiteBatchDriver.computeReached(emitted, prune);
    List<String> want = new ArrayList<>();
    want.add(key(":Main", "main"));
    want.add(key("W5Main", "fLitE"));
    want.add(key("W5Main", "fAppArg"));
    want.add(key("W5Main", "fTopUse"));
    want.add(key("W5Main", "fWorkerCall"));
    want.add(key("W5Main", "fConE"));
    want.add(key("W5Main", "fStaticUse"));
    want.add(key("W5Main", "mkBoxStatic"));
    want.add(key("W5Lib", "packChars_$spackChunks"));
    want.add(key("W5Lib", "banner"));
    want.addAll(W5_LITS);
    for (String k : want) {
      if (!reached.contains(k)) {
        throw new AssertionError("reachable binding not reached: " + k);
      }
    }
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

  // The production program pruner keeps the entry, every exercised form,
  // the worker, the banner, every synthetic literal, and the static,
  // while dropping the dead function and the dusty string.
  private static void programPrune() throws Exception {
    Map<String, byte[]> entries =
        compileStaged("W5Lib.jstg.json", "W5Main.jstg.json", "W5Refused.jstg.json");
    Path tmp = Files.createTempDirectory("w5prune-jar");
    Path source = tmp.resolve("program.jar");
    Main.writeJar(source, entries);
    Path pruned = tmp.resolve("program-pruned.jar");
    Map<String, Object> stats =
        Pruner.pruneProgramJar(source, pruned, sha256Hex(Files.readAllBytes(source)));
    long original = ((Number) stats.get("original_bindings")).longValue();
    if (original < 20) {
      throw new AssertionError("too few bindings in: " + original);
    }
    Map<String, Map<String, Object>> byId = new LinkedHashMap<>();
    try (java.util.zip.ZipFile archive = new java.util.zip.ZipFile(pruned.toFile())) {
      var items = archive.entries();
      while (items.hasMoreElements()) {
        var info = items.nextElement();
        if (!info.isDirectory() && info.getName().endsWith(".link.json")) {
          byId.putAll(bindingsById(parseManifest(archive.getInputStream(info).readAllBytes())));
        }
      }
    }
    List<String> keep = new ArrayList<>();
    keep.add(key(":Main", "main"));
    keep.add(key("W5Main", "fLitE"));
    keep.add(key("W5Main", "fAppArg"));
    keep.add(key("W5Main", "fTopUse"));
    keep.add(key("W5Main", "fWorkerCall"));
    keep.add(key("W5Main", "fConE"));
    keep.add(key("W5Main", "fStaticUse"));
    keep.add(key("W5Main", "mkBoxStatic"));
    keep.add(key("W5Lib", "packChars_$spackChunks"));
    keep.add(key("W5Lib", "banner"));
    keep.addAll(W5_LITS);
    for (String k : keep) {
      if (!byId.containsKey(k)) {
        throw new AssertionError("pruned manifest dropped reachable " + k);
      }
    }
    for (String k : byId.keySet()) {
      if (k.contains("\"name\":\"dead\"") || k.contains("\"name\":\"dusty\"")) {
        throw new AssertionError("pruned manifest kept dead " + k);
      }
    }
  }

  // A genuinely missing binding still refuses loudly at the production
  // pruner layer, even when it wears a specialization-worker disguise
  // (INV-TEST-003: missing-binding errors are never silenced to make a
  // gate pass).
  private static void prunerGhostRefuses() throws Exception {
    Map<String, byte[]> entries = compileStaged("W5Lib.jstg.json", "W5Main.jstg.json");
    Map<String, Object> ghost = new LinkedHashMap<>();
    ghost.put("entity", "binding");
    ghost.put("module", "W5Lib");
    ghost.put("name", "packChars_$sghostChunks");
    ghost.put("ns", "v");
    ghost.put("unit", "main");
    Map<String, byte[]> tampered = new LinkedHashMap<>(entries);
    boolean tamperedRow = false;
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (!e.getKey().endsWith("W5Main.link.json")) {
        continue;
      }
      Map<String, Object> manifest = parseManifest(e.getValue());
      // `Json.parse` maps are unmodifiable: rebuild the row and the
      // manifest instead of mutating them in place.
      List<Object> bindings = new ArrayList<>();
      for (Object b : (List<Object>) manifest.get("bindings")) {
        Map<String, Object> body = (Map<String, Object>) b;
        if (key("W5Main", "fWorkerCall").equals(Json.render(body.get("id")))) {
          Map<String, Object> copy = new LinkedHashMap<>(body);
          List<Object> refs = new ArrayList<>((List<Object>) body.get("refs"));
          refs.add(ghost);
          copy.put("refs", refs);
          body = copy;
          tamperedRow = true;
        }
        bindings.add(body);
      }
      Map<String, Object> rebuilt = new LinkedHashMap<>(manifest);
      rebuilt.put("bindings", bindings);
      tampered.put(e.getKey(), Json.render(rebuilt).getBytes(StandardCharsets.UTF_8));
    }
    if (!tamperedRow) {
      throw new AssertionError("fWorkerCall row not found for tampering");
    }
    Path tmp = Files.createTempDirectory("w5ghost-jar");
    Path source = tmp.resolve("program.jar");
    Main.writeJar(source, tampered);
    Path pruned = tmp.resolve("program-pruned.jar");
    try {
      Pruner.pruneProgramJar(source, pruned, sha256Hex(Files.readAllBytes(source)));
    } catch (RuntimeException | java.io.IOException e) {
      if (e.getMessage() != null && e.getMessage().contains("reachable binding is missing")) {
        return;
      }
      throw new AssertionError("wrong refusal: " + e.getMessage());
    }
    throw new AssertionError("ghost worker ref did not refuse");
  }

  // Linking a program that reaches the refused binding reports the genuine
  // refusal, never a missing identity for its unmaterialized literal.
  private static void refusedTrueCause() throws Exception {
    Map<String, byte[]> entries = compileStaged("W5Refused.jstg.json");
    Map<String, byte[]> manifests = linkManifests(entries);
    if (manifests.size() != 1) {
      throw new AssertionError("expected 1 link manifest, got " + manifests.size());
    }
    Map<String, Object> manifest = parseManifest(manifests.values().iterator().next());
    Map<String, Map<String, Object>> byId = bindingsById(manifest);
    String badKey = key("W5Refused", "bad");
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
    if (!refKeys(bad).isEmpty()) {
      throw new AssertionError("refused row keeps refs " + refKeys(bad) + ", want none");
    }
    Map<String, byte[]> jarFiles = new LinkedHashMap<>(entries);
    try {
      new Linker(jarFiles).link("W5Refused", "entry", 1, List.of("int"), List.of("int"));
    } catch (Linker.Refused e) {
      if (e.getMessage() != null && e.getMessage().contains("frobnicator#")) {
        return;
      }
      throw new AssertionError("wrong refusal: " + e.getMessage());
    }
    throw new AssertionError("refused binding linked cleanly");
  }
}
