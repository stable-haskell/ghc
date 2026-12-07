// SPDX-License-Identifier: Apache-2.0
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
//   closure bodies, cross-module top-level and worker literals,
//   `W5LetOp` let-bound `ConRhs` arguments and admitted `OpE` arguments)
//   is defined in `Codegen.manifest()`, is reached by the prune walk,
//   and is kept by `Pruner.pruneProgramJar`;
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
//
// Root-cause note (Dec 2026): the generalized `small-wrapper-inline`
// pass beta-reduces tiny callees into `:Main.main` at the default `-O1`
// spec, which erased the direct call edges above and surfaced as three
// prune-layer symptoms at once (reachable `fLitE`/`fLetCon` dropped,
// ghost on `fWorkerCall` never visited). The fixtures keep every
// exercised form byte-identical in place; each exercised callee only
// routes its result tail through one small *used* local identity
// closure. A nested closure disqualifies the callee from wrapper
// registration (`hasClosure`, independent of the node budget), so the
// `-O1` call graph survives however the inline budget moves -- the way
// real dom-lt/fasta callees (large, carrying locals) always did. The
// `call edges survive -O1` leg pins that mechanism directly, so a
// future optimizer change that re-eats the edges fails loudly here
// instead of as a prune-drop symptom.
//
// INV-QUAL-007 triad for this defect: `call edges survive -O1` is the
// exact failing-first regression reproducer (direct edges absent before
// the fixture repair, present after); `pruned execution` is the
// positive end-to-end proof (the pruned program still links and runs
// with identical results); `unreachable ghost silent` is the negative
// boundary (a ghost edge on an unreachable row is dropped silently,
// proving refusal follows reachability and is never blanket).

package ghcjvm.compiler;

import ghcjvm.compiler.prune.Pruner;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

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
    failures += leg("let-op literals", Wave5OptimizedClosureCheck::letOpLiterals);
    failures += leg("call edges survive -O1", Wave5OptimizedClosureCheck::callEdgesSurviveOpt);
    failures += leg("pruned execution", Wave5OptimizedClosureCheck::prunedExecution);
    failures += leg("unreachable ghost silent", Wave5OptimizedClosureCheck::unreachableGhostSilent);
    failures += leg("concurrent init", Wave5OptimizedClosureCheck::concurrentInit);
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

  // `W5LetOp`: the two expression forms the header names but no fixture
  // covered — a `LetE` binding a `ConRhs` whose argument is a string
  // literal (`fLetCon`), and an admitted `OpE` carrying string literal
  // arguments (`fOpLit`, `eqAddr#`), both reached through `:Main.main`.
  // Every `$lit` is defined as an addr binding in `Codegen.manifest()`,
  // is reached by the prune walk, is kept by the production pruner, and
  // the compiled program links and executes cleanly (`fLetCon` threads
  // its int argument through the let-bound box; `fOpLit` compares two
  // distinct literals, so it returns 0).
  private static void letOpLiterals() throws Exception {
    Map<String, byte[]> entries = compileStaged("W5LetOp.jstg.json");
    Map<String, byte[]> manifests = linkManifests(entries);
    if (manifests.size() != 1) {
      throw new AssertionError("expected 1 link manifest, got " + manifests.size());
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
    String letLit = litKey("W5LetOp", "let con arg");
    String opLitA = litKey("W5LetOp", "op lit a");
    String opLitB = litKey("W5LetOp", "op lit b");
    for (String lit : List.of(letLit, opLitA, opLitB)) {
      Map<String, Object> row = byId.get(lit);
      if (row == null) {
        throw new AssertionError("synthetic literal missing from manifest: " + lit);
      }
      if (!"addr".equals(row.get("kind"))) {
        throw new AssertionError("literal kind is " + row.get("kind") + ", want addr: " + lit);
      }
    }
    Map<String, Object> flet = byId.get(key("W5LetOp", "fLetCon"));
    if (flet == null || !refKeys(flet).contains(letLit)) {
      throw new AssertionError("fLetCon does not ref its let-bound constructor literal");
    }
    Map<String, Object> fop = byId.get(key("W5LetOp", "fOpLit"));
    if (fop == null
        || !refKeys(fop).contains(opLitA)
        || !refKeys(fop).contains(opLitB)) {
      throw new AssertionError("fOpLit does not ref both admitted primop literals");
    }
    if (!byId.containsKey(key(":Main", "main"))) {
      throw new AssertionError("entry :Main.main missing from manifest");
    }
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(Map.of());
    var reached = UpstreamTestsuiteBatchDriver.computeReached(manifests, prune);
    for (String k : List.of(
        key(":Main", "main"),
        key("W5LetOp", "fLetCon"),
        key("W5LetOp", "fOpLit"),
        letLit,
        opLitA,
        opLitB)) {
      if (!reached.contains(k)) {
        throw new AssertionError("reachable binding not reached: " + k);
      }
    }
    Path tmp = Files.createTempDirectory("w5letop-jar");
    Path source = tmp.resolve("program.jar");
    Main.writeJar(source, entries);
    Path pruned = tmp.resolve("program-pruned.jar");
    Pruner.pruneProgramJar(source, pruned, sha256Hex(Files.readAllBytes(source)));
    Map<String, Map<String, Object>> kept = new LinkedHashMap<>();
    try (java.util.zip.ZipFile archive = new java.util.zip.ZipFile(pruned.toFile())) {
      var items = archive.entries();
      while (items.hasMoreElements()) {
        var info = items.nextElement();
        if (!info.isDirectory() && info.getName().endsWith(".link.json")) {
          kept.putAll(bindingsById(parseManifest(archive.getInputStream(info).readAllBytes())));
        }
      }
    }
    for (String k : List.of(
        key(":Main", "main"),
        key("W5LetOp", "fLetCon"),
        key("W5LetOp", "fOpLit"),
        letLit,
        opLitA,
        opLitB)) {
      if (!kept.containsKey(k)) {
        throw new AssertionError("pruned manifest dropped reachable " + k);
      }
    }
    Info letEntry = new Linker(entries).link("W5LetOp", "fLetCon", 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = 41;
    f.next = letEntry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new AssertionError(
          "fLetCon faults: status=" + status + " fault=" + f.faultMessage());
    }
    if (f.w[0] != 41) {
      throw new AssertionError("fLetCon(41) returned " + f.w[0] + ", want 41");
    }
    if (f.stackDepthRefs() != 0 || f.stackDepthWords() != 0) {
      throw new AssertionError("fLetCon leaves explicit stack behind");
    }
    Info opEntry = new Linker(entries).link("W5LetOp", "fOpLit", 1, List.of("int"), List.of("int"));
    Fiber g = new Fiber(1000, 1 << 20, true);
    g.pushInfo(Stop.frame(0, 1));
    g.w[0] = 7;
    g.next = opEntry;
    int opStatus = Dispatcher.run(g);
    if (opStatus != Abi.DONE || g.faultMessage() != null) {
      throw new AssertionError(
          "fOpLit faults: status=" + opStatus + " fault=" + g.faultMessage());
    }
    if (g.w[0] != 0) {
      throw new AssertionError("fOpLit returned " + g.w[0] + ", want 0 (distinct literals)");
    }
    if (g.stackDepthRefs() != 0 || g.stackDepthWords() != 0) {
      throw new AssertionError("fOpLit leaves explicit stack behind");
    }
  }

  // INV-QUAL-007 regression: the exact failing-first reproducer for the
  // Dec 2026 `small-wrapper-inline` generalization. At the default `-O1`
  // spec `:Main.main` must keep a direct manifest call edge to every
  // exercised callee; when the inliner beta-reduces a callee into the
  // entry, its edge vanishes here first (before any prune symptom).
  private static void callEdgesSurviveOpt() throws Exception {
    Map<String, byte[]> entries = compileStaged("W5Lib.jstg.json", "W5Main.jstg.json");
    Map<String, Map<String, Object>> byId = new LinkedHashMap<>();
    for (byte[] bytes : linkManifests(entries).values()) {
      byId.putAll(bindingsById(parseManifest(bytes)));
    }
    Map<String, Object> main = byId.get(key(":Main", "main"));
    if (main == null) {
      throw new AssertionError("entry :Main.main missing from manifest");
    }
    List<String> refs = refKeys(main);
    for (String k : List.of(
        key("W5Main", "fLitE"),
        key("W5Main", "fAppArg"),
        key("W5Main", "fTopUse"),
        key("W5Main", "fWorkerCall"),
        key("W5Main", "fConE"),
        key("W5Main", "fStaticUse"))) {
      if (!refs.contains(k)) {
        throw new AssertionError(
            "default -O1 entry lost its call edge to " + k
                + " (callee beta-reduced into :Main.main?)");
      }
    }
    Map<String, byte[]> lopEntries = compileStaged("W5LetOp.jstg.json");
    Map<String, Map<String, Object>> lopById = new LinkedHashMap<>();
    for (byte[] bytes : linkManifests(lopEntries).values()) {
      lopById.putAll(bindingsById(parseManifest(bytes)));
    }
    Map<String, Object> lopMain = lopById.get(key(":Main", "main"));
    if (lopMain == null) {
      throw new AssertionError("entry :Main.main missing from W5LetOp manifest");
    }
    List<String> lopRefs = refKeys(lopMain);
    for (String k : List.of(key("W5LetOp", "fLetCon"), key("W5LetOp", "fOpLit"))) {
      if (!lopRefs.contains(k)) {
        throw new AssertionError(
            "default -O1 entry lost its call edge to " + k
                + " (callee beta-reduced into :Main.main?)");
      }
    }
  }

  // INV-QUAL-007 positive: the pruned program still links and runs with
  // results identical to the unpruned program (`fLetCon` threads 41,
  // `fOpLit` returns 0 for distinct literals), proving pruning kept
  // behavior, not just rows.
  private static void prunedExecution() throws Exception {
    Map<String, byte[]> entries = compileStaged("W5LetOp.jstg.json");
    Path tmp = Files.createTempDirectory("w5prunedexec-jar");
    Path source = tmp.resolve("program.jar");
    Main.writeJar(source, entries);
    Path pruned = tmp.resolve("program-pruned.jar");
    Pruner.pruneProgramJar(source, pruned, sha256Hex(Files.readAllBytes(source)));
    Map<String, byte[]> prunedFiles = new LinkedHashMap<>();
    try (java.util.zip.ZipFile archive = new java.util.zip.ZipFile(pruned.toFile())) {
      var items = archive.entries();
      while (items.hasMoreElements()) {
        var info = items.nextElement();
        if (!info.isDirectory()) {
          prunedFiles.put(info.getName(), archive.getInputStream(info).readAllBytes());
        }
      }
    }
    Info letEntry =
        new Linker(prunedFiles).link("W5LetOp", "fLetCon", 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = 41;
    f.next = letEntry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new AssertionError(
          "pruned fLetCon faults: status=" + status + " fault=" + f.faultMessage());
    }
    if (f.w[0] != 41) {
      throw new AssertionError("pruned fLetCon(41) returned " + f.w[0] + ", want 41");
    }
    if (f.stackDepthRefs() != 0 || f.stackDepthWords() != 0) {
      throw new AssertionError("pruned fLetCon leaves explicit stack behind");
    }
    Info opEntry =
        new Linker(prunedFiles).link("W5LetOp", "fOpLit", 1, List.of("int"), List.of("int"));
    Fiber g = new Fiber(1000, 1 << 20, true);
    g.pushInfo(Stop.frame(0, 1));
    g.w[0] = 7;
    g.next = opEntry;
    int opStatus = Dispatcher.run(g);
    if (opStatus != Abi.DONE || g.faultMessage() != null) {
      throw new AssertionError(
          "pruned fOpLit faults: status=" + opStatus + " fault=" + g.faultMessage());
    }
    if (g.w[0] != 0) {
      throw new AssertionError("pruned fOpLit returned " + g.w[0] + ", want 0 (distinct literals)");
    }
    if (g.stackDepthRefs() != 0 || g.stackDepthWords() != 0) {
      throw new AssertionError("pruned fOpLit leaves explicit stack behind");
    }
  }

  // INV-QUAL-007 negative: a worker-disguised ghost edge on an
  // UNREACHABLE row (`dead`, dropped by construction) prunes silently:
  // the production pruner still succeeds and the dead row stays dropped.
  // Refusal follows reachability (see `prunerGhostRefuses` for the
  // reachable side); it is never blanket.
  private static void unreachableGhostSilent() throws Exception {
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
        if (key("W5Main", "dead").equals(Json.render(body.get("id")))) {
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
      throw new AssertionError("dead row not found for tampering");
    }
    Path tmp = Files.createTempDirectory("w5deadghost-jar");
    Path source = tmp.resolve("program.jar");
    Main.writeJar(source, tampered);
    Path pruned = tmp.resolve("program-pruned.jar");
    // Must succeed, not refuse: the ghost rides an unreachable row.
    Pruner.pruneProgramJar(source, pruned, sha256Hex(Files.readAllBytes(source)));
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
    for (String k : byId.keySet()) {
      if (k.contains("\"name\":\"dead\"") || k.contains("ghostChunks")) {
        throw new AssertionError("pruned manifest kept unreachable " + k);
      }
    }
    if (!byId.containsKey(key(":Main", "main"))) {
      throw new AssertionError("entry :Main.main missing after silent drop");
    }
  }

  // Parallel closure compilation must not deadlock: threads racing
  // `Codegen.ensureHandlers()`, `Primops.spec(...)`, and full
  // `Main.compile(...)` all finish, and `Codegen.HANDLERS` stays
  // non-empty afterwards. A cold JVM invocation of the production
  // `Main --jar` entry over the same fixture proves first-use
  // initialization outside this already-warm JVM too.
  private static void concurrentInit() throws Exception {
    Path tmp = stageFixtures("W5LetOp.jstg.json");
    Path module = tmp.resolve("W5LetOp.jstg.json");
    int threads = 8;
    ExecutorService pool = Executors.newFixedThreadPool(threads);
    try {
      CountDownLatch start = new CountDownLatch(1);
      List<Future<?>> futures = new ArrayList<>();
      for (int t = 0; t < threads; t++) {
        futures.add(
            pool.submit(
                () -> {
                  start.await();
                  for (int i = 0; i < 20; i++) {
                    Codegen.ensureHandlers();
                    if (!Primops.supported("eqAddr#")) {
                      throw new AssertionError("eqAddr# unsupported mid-race");
                    }
                    Primops.Spec spec = Primops.spec("eqAddr#");
                    if (spec.arity() != 2) {
                      throw new AssertionError("eqAddr# arity moved to " + spec.arity());
                    }
                    // A handler-wired primop alongside the Spec-path `eqAddr#`
                    // the compiled fixture uses: `yield#` is wired through
                    // `ConcurrencyFamily` (see `ConcurrencyCheck`).
                    Primops.Spec control = Primops.spec("yield#");
                    if (control.arity() != 1) {
                      throw new AssertionError("yield# arity moved to " + control.arity());
                    }
                    Map<String, byte[]> got = Main.compile(List.of(module));
                    if (got.isEmpty()) {
                      throw new AssertionError("race compile emitted nothing");
                    }
                  }
                  return null;
                }));
      }
      start.countDown();
      for (Future<?> future : futures) {
        try {
          future.get(120, TimeUnit.SECONDS);
        } catch (java.util.concurrent.ExecutionException e) {
          Throwable cause = e.getCause() != null ? e.getCause() : e;
          if (cause instanceof AssertionError a) {
            throw a;
          }
          throw new AssertionError("race worker failed: " + cause);
        } catch (java.util.concurrent.TimeoutException e) {
          throw new AssertionError("race worker timed out (deadlock)");
        }
      }
    } finally {
      pool.shutdownNow();
    }
    Field handlersField = Codegen.class.getDeclaredField("HANDLERS");
    handlersField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Handler> handlers = (Map<String, Handler>) handlersField.get(null);
    if (handlers.isEmpty()) {
      throw new AssertionError("Codegen.HANDLERS is empty after the race");
    }
    // `eqAddr#` lowers through the `Primops` Spec path (`EqAddrFamily`
    // owns the emitter; only the 36 S2 families populate `HANDLERS`),
    // so the wiring probe uses the handler-dispatched `yield#`.
    if (!handlers.containsKey("yield#")) {
      throw new AssertionError("Codegen.HANDLERS lost yield# after the race");
    }
    String javaBin = System.getProperty("java.home") + "/bin/java";
    String classPath = System.getProperty("java.class.path");
    Path out = Files.createTempFile("w5letop-cold", ".jar");
    Process cold =
        new ProcessBuilder(
                javaBin,
                "-cp",
                classPath,
                "ghcjvm.compiler.Main",
                "--jar",
                out.toString(),
                module.toString())
            .redirectErrorStream(true)
            .start();
    boolean done = cold.waitFor(120, TimeUnit.SECONDS);
    if (!done) {
      cold.destroyForcibly();
      throw new AssertionError("cold JVM compile timed out (deadlock)");
    }
    String log = new String(cold.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    if (cold.exitValue() != 0) {
      throw new AssertionError("cold JVM compile failed: " + log);
    }
    if (Files.size(out) == 0) {
      throw new AssertionError("cold JVM compile wrote an empty jar");
    }
  }
}
