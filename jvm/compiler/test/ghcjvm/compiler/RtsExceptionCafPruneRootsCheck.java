// SPDX-License-Identifier: Apache-2.0
// Regression check: batch-driver per-test pruning roots the RTS
// exception CAFs (see UpstreamTestsuiteBatchDriver.computeReached).
//
// A packaged program jar whose metadata drops an RTS exception CAF
// (blockedIndefinitelyOnMVar, divZeroException, ...) degrades every
// async delivery of that RTS placeholder: the production Linker finds
// no extra root, CafRegistry lookup misses, and the raw Con.C0
// placeholder is installed as the catch# handler argument. A Haskell
// handler typed at a single-constructor exception (notably the top
// handler's SomeException case: one constructor, tag 1, three reference
// fields) then checkcasts the nullary placeholder to the wide shape
// and faults with ClassCastException during fault recovery instead of
// reporting the real exception.
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** File-local triad for the RTS exception CAF prune roots (INV-QUAL-007). */
public final class RtsExceptionCafPruneRootsCheck {
  private RtsExceptionCafPruneRootsCheck() {}

  private static int checks;

  private static void check(String name, boolean condition, String detail) {
    checks++;
    if (!condition) {
      throw new AssertionError("FAIL recr: " + name + ": " + detail);
    }
    System.out.println("ok recr: " + name);
  }

  private static Map<String, Object> bindingId(String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", "main");
    return id;
  }

  private static Map<String, Object> cafBinding(String module, String name, List<Object> refs) {
    Map<String, Object> b = new LinkedHashMap<>();
    b.put("id", bindingId(module, name));
    b.put("kind", "caf");
    b.put("refs", refs);
    return b;
  }

  private static byte[] manifest(String module, List<Object> bindings) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("format", "ghc-jvm-link");
    m.put("version", 2);
    m.put("unit", "main");
    m.put("module", module);
    m.put("class", "hs/test/" + module);
    m.put("bindings", bindings);
    m.put("imports", List.of());
    m.put("constructors", List.of());
    m.put("statics", List.of());
    return Json.render(m).getBytes(java.nio.charset.StandardCharsets.UTF_8);
  }

  private static String excKey(String module, String name) {
    return UpstreamTestsuiteBatchDriver.renderKey(bindingId(module, name));
  }

  /** One synthetic boot module holding a caf-kind RTS exception identity. */
  private static Map<String, byte[]> sharedWithCaf(
      String module, String name, List<Object> refs) {
    Map<String, byte[]> shared = new LinkedHashMap<>();
    shared.put("hs/test/" + module + ".link.json",
        manifest(module, List.of(cafBinding(module, name, refs))));
    shared.put("hs/test/" + module + ".class",
        ("class-bytes:" + module).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return shared;
  }

  /** Minimal emitted test manifest referencing nothing (roots come from the driver). */
  private static Map<String, byte[]> emittedTest() {
    Map<String, Object> mainId = bindingId("Main", "main");
    Map<String, Object> main = new LinkedHashMap<>();
    main.put("id", mainId);
    main.put("kind", "function");
    main.put("refs", List.of());
    Map<String, Object> manifest = new LinkedHashMap<>();
    manifest.put("bindings", List.of(main));
    Map<String, byte[]> emitted = new LinkedHashMap<>();
    emitted.put("t.link.json",
        Json.render(manifest).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return emitted;
  }

  /** Regression: a caf-kind blockedIndefinitelyOnMVar is reached unreferenced. */
  private static void regressionCafRooted() throws Exception {
    Map<String, byte[]> shared = sharedWithCaf(
        "GHC.Internal.IO.Exception", "blockedIndefinitelyOnMVar", List.of());
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
    Set<String> reached = UpstreamTestsuiteBatchDriver.computeReached(emittedTest(), prune);
    String key = excKey("GHC.Internal.IO.Exception", "blockedIndefinitelyOnMVar");
    check("regression caf-kind blockedIndefinitelyOnMVar rooted", reached.contains(key),
        "pruned away; async delivery installs the raw placeholder");
  }

  /** Regression: applyPruning keeps the rooted CAF binding in the manifest. */
  private static void regressionPrunedManifestKeepsCaf() throws Exception {
    Map<String, byte[]> shared = sharedWithCaf(
        "GHC.Internal.IO.Exception", "blockedIndefinitelyOnMVar", List.of());
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
    Set<String> reached = UpstreamTestsuiteBatchDriver.computeReached(emittedTest(), prune);
    Map<String, byte[]> merged = new LinkedHashMap<>(shared);
    UpstreamTestsuiteBatchDriver.applyPruning(
        merged, Set.of("hs/test/GHC.Internal.IO.Exception.link.json"), prune, reached,
        Set.of());
    Object parsed = Json.parse(
        merged.get("hs/test/GHC.Internal.IO.Exception.link.json"), Json.MAX_MANIFEST_DEPTH);
    @SuppressWarnings("unchecked")
    List<Object> bindings = (List<Object>) ((Map<String, Object>) parsed).get("bindings");
    boolean kept = false;
    for (Object b : bindings) {
      @SuppressWarnings("unchecked")
      Map<String, Object> entry = (Map<String, Object>) b;
      @SuppressWarnings("unchecked")
      Map<String, Object> id = (Map<String, Object>) entry.get("id");
      if ("blockedIndefinitelyOnMVar".equals(id.get("name"))) {
        kept = true;
      }
    }
    check("regression pruned manifest keeps the CAF binding", kept, "binding dropped");
  }

  /** Positive: all nine RTS exception identities are rooted when present. */
  private static void positiveAllNineRooted() throws Exception {
    String[][] pairs = {
      {"GHC.Internal.Exception.Type", "underflowException"},
      {"GHC.Internal.Exception.Type", "overflowException"},
      {"GHC.Internal.Exception.Type", "divZeroException"},
      {"GHC.Internal.Control.Exception.Base", "nonTermination"},
      {"GHC.Internal.IO.Exception", "stackOverflow"},
      {"GHC.Internal.IO.Exception", "heapOverflow"},
      {"GHC.Internal.IO.Exception", "allocationLimitExceeded"},
      {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnMVar"},
      {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnSTM"},
    };
    Map<String, List<Object>> byModule = new LinkedHashMap<>();
    for (String[] pair : pairs) {
      byModule.computeIfAbsent(pair[0], k -> new ArrayList<>())
          .add(cafBinding(pair[0], pair[1], List.of()));
    }
    Map<String, byte[]> shared = new LinkedHashMap<>();
    for (Map.Entry<String, List<Object>> e : byModule.entrySet()) {
      shared.put("hs/test/" + e.getKey() + ".link.json", manifest(e.getKey(), e.getValue()));
      shared.put("hs/test/" + e.getKey() + ".class",
          ("class-bytes:" + e.getKey()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    }
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
    Set<String> reached = UpstreamTestsuiteBatchDriver.computeReached(emittedTest(), prune);
    List<String> missing = new ArrayList<>();
    for (String[] pair : pairs) {
      if (!reached.contains(excKey(pair[0], pair[1]))) {
        missing.add(pair[0] + "." + pair[1]);
      }
    }
    check("positive all nine RTS exception CAFs rooted", missing.isEmpty(),
        "missing: " + missing);
  }

  /** Positive: absent identities are skipped without tripping D-139 refusal. */
  private static void positiveAbsentSkipped() throws Exception {
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(Map.of());
    Set<String> reached = UpstreamTestsuiteBatchDriver.computeReached(emittedTest(), prune);
    check("positive absent identities skipped cleanly", reached != null, "no reached set");
  }

  /** Positive: the walk follows a rooted CAF's transitive binding references. */
  private static void positiveTransitiveFollowed() throws Exception {
    String module = "GHC.Internal.Exception.Type";
    Map<String, Object> dictId = bindingId(module, "$fExceptionDict");
    Map<String, Object> dict = new LinkedHashMap<>();
    dict.put("id", dictId);
    dict.put("kind", "caf");
    dict.put("refs", List.of());
    Map<String, byte[]> shared = new LinkedHashMap<>();
    String link = "hs/test/" + module + ".link.json";
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("format", "ghc-jvm-link");
    m.put("version", 2);
    m.put("unit", "main");
    m.put("module", module);
    m.put("class", "hs/test/" + module);
    m.put("bindings", List.of(
        cafBinding(module, "divZeroException", List.of(dictId)), dict));
    m.put("imports", List.of());
    m.put("constructors", List.of());
    m.put("statics", List.of());
    shared.put(link, Json.render(m).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    shared.put("hs/test/" + module + ".class",
        "class-bytes".getBytes(java.nio.charset.StandardCharsets.UTF_8));
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
    Set<String> reached = UpstreamTestsuiteBatchDriver.computeReached(emittedTest(), prune);
    String dictKey = UpstreamTestsuiteBatchDriver.renderKey(dictId);
    check("positive transitive binding reference followed", reached.contains(dictKey),
        "dependency of a rooted CAF pruned");
  }

  /** Negative: a function-kind binding with an RTS identity is never rooted. */
  private static void negativeFunctionKindDecoy() throws Exception {
    String module = "GHC.Internal.Exception.Type";
    Map<String, Object> decoy = new LinkedHashMap<>();
    decoy.put("id", bindingId(module, "divZeroException"));
    decoy.put("kind", "function");
    decoy.put("refs", List.of());
    Map<String, byte[]> shared = new LinkedHashMap<>();
    String link = "hs/test/" + module + ".link.json";
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("format", "ghc-jvm-link");
    m.put("version", 2);
    m.put("unit", "main");
    m.put("module", module);
    m.put("class", "hs/test/" + module);
    m.put("bindings", List.of(decoy));
    m.put("imports", List.of());
    m.put("constructors", List.of());
    m.put("statics", List.of());
    shared.put(link, Json.render(m).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    UpstreamTestsuiteBatchDriver.PruneIndex prune =
        UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
    Set<String> reached = UpstreamTestsuiteBatchDriver.computeReached(emittedTest(), prune);
    String key = excKey(module, "divZeroException");
    check("negative function-kind decoy never rooted", !reached.contains(key),
        "non-caf binding treated as an extra root");
  }

  /** Negative: a rooted CAF with a genuinely missing dependency still refuses. */
  private static void negativeBrokenTransitiveRefuses() throws Exception {
    Map<String, Object> ghostId = bindingId("Ghost", "gone");
    boolean refused = false;
    try {
      Map<String, byte[]> shared = sharedWithCaf(
          "GHC.Internal.IO.Exception", "stackOverflow", List.of(ghostId));
      UpstreamTestsuiteBatchDriver.PruneIndex prune =
          UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
      UpstreamTestsuiteBatchDriver.computeReached(emittedTest(), prune);
    } catch (java.io.IOException e) {
      refused = e.getMessage() != null && e.getMessage().contains("reachable binding is missing");
    }
    check("negative broken transitive dependency refuses fail-closed", refused,
        "incomplete reachability set admitted");
  }

  public static void main(String[] args) throws Exception {
    regressionCafRooted();
    regressionPrunedManifestKeepsCaf();
    positiveAllNineRooted();
    positiveAbsentSkipped();
    positiveTransitiveFollowed();
    negativeFunctionKindDecoy();
    negativeBrokenTransitiveRefuses();
    System.out.println("rts-exception-caf-prune-roots-cases ok (" + checks + " checks)");
  }
}
