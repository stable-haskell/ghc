// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Focused regression check for batch-driver {@code .link.json} pruning.
 *
 * <p>Guards the 70-to-167-module closure regression: boot manifests that
 * define constructors but keep no bindings must leave {@code program.jar}
 * entirely unless a surviving manifest still names their constructor
 * module. Otherwise the {@code Linker} registers every constructor of
 * every retained manifest at cold startup and small tests blow the
 * timeout.
 */
public final class UpstreamPruneCheck {
  private UpstreamPruneCheck() {}

  private static int checks;

  public static void main(String[] args) throws Exception {
    conModulesShapes();
    dropUnneededConTables();
    keepNeededConTables();
    emptyPrunedIsMinimal();
    System.out.println("UpstreamPruneCheck: " + checks + " checks passed");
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

  private static Map<String, Object> conId(String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", "main");
    return id;
  }

  private static Map<String, Object> constructor(String module, String name) {
    Map<String, Object> c = new LinkedHashMap<>();
    c.put("id", conId(module, name));
    c.put("tag", 1);
    c.put("field_reps", List.of("lifted"));
    return c;
  }

  private static byte[] manifest(String module, List<Object> bindings, List<Object> constructors,
      List<Object> statics, List<Object> defs, Map<String, Object> extra) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("format", "ghc-jvm-link");
    m.put("version", 2);
    m.put("unit", "main");
    m.put("module", module);
    m.put("class", "hs/test/" + module);
    m.put("bindings", bindings);
    m.put("imports", List.of());
    m.put("constructors", constructors);
    m.put("statics", statics);
    if (defs != null) {
      m.put("static_defs", defs);
    }
    if (extra != null) {
      m.putAll(extra);
    }
    return Json.render(m).getBytes(StandardCharsets.UTF_8);
  }

  private static String linkPath(String module) {
    return "hs/test/" + module + ".link.json";
  }

  private static String classPath(String module) {
    return "hs/test/" + module + ".class";
  }

  /** Synthetic boot closure: one flush root plus referenced, dead, live and con-free modules. */
  private static Map<String, byte[]> sharedBoot() {
    Map<String, byte[]> shared = new LinkedHashMap<>();
    // Flush root: GHC.Internal.TopHandler.flushStdHandles is a prune root.
    Map<String, Object> flushBinding = new LinkedHashMap<>();
    flushBinding.put("id", bindingId("GHC.Internal.TopHandler", "flushStdHandles"));
    Map<String, Object> flushDef = new LinkedHashMap<>();
    flushDef.put("id", bindingId("GHC.Internal.TopHandler", "sd1"));
    flushDef.put("con", conId("FlushCon", "MkF"));
    Map<String, Object> flushArg = new LinkedHashMap<>();
    flushArg.put("kind", "constructor");
    flushArg.put("static", conId("FlushCon", "MkF"));
    flushDef.put("args", List.of(flushArg));
    Map<String, Object> flushStatic = new LinkedHashMap<>();
    flushStatic.put("id", conId("FlushCon", "MkF"));
    flushStatic.put("kind", "constructor");
    putModule(shared, "GHC.Internal.TopHandler", List.of(flushBinding),
        List.of(constructor("GHC.Internal.TopHandler", "OwnCon")), List.of(flushStatic),
        List.of(flushDef), null);
    // Referenced only through the flush root's constructor table.
    Map<String, Object> noise = new LinkedHashMap<>();
    noise.put("clabels", List.of("cb_flushcon"));
    noise.put("exports", List.of("MkF"));
    noise.put("closures", List.of("caf1"));
    putModule(shared, "FlushCon", List.of(), List.of(constructor("FlushCon", "MkF")), List.of(),
        List.of(), noise);
    // Constructor-only and referenced by nothing: must vanish entirely.
    putModule(shared, "DeadMod", List.of(), List.of(constructor("DeadMod", "MkD")), List.of(),
        List.of(), null);
    // Live module reached through a non-flush binding.
    Map<String, Object> liveBinding = new LinkedHashMap<>();
    liveBinding.put("id", bindingId("BootA", "b"));
    Map<String, Object> liveDef = new LinkedHashMap<>();
    liveDef.put("id", bindingId("BootA", "sd"));
    liveDef.put("con", conId("BootA", "MkA"));
    liveDef.put("args", List.of());
    putModule(shared, "BootA", List.of(liveBinding), List.of(constructor("BootA", "MkA")),
        List.of(), List.of(liveDef), null);
    // No constructors at all: nothing to keep when unreached.
    Map<String, Object> bareBinding = new LinkedHashMap<>();
    bareBinding.put("id", bindingId("NoCon", "n"));
    putModule(shared, "NoCon", List.of(bareBinding), List.of(), List.of(), null, null);
    return shared;
  }

  private static void putModule(Map<String, byte[]> shared, String module,
      List<Object> bindings, List<Object> constructors, List<Object> statics, List<Object> defs,
      Map<String, Object> extra) {
    shared.put(linkPath(module),
        manifest(module, bindings, constructors, statics, defs, extra));
    shared.put(classPath(module), ("class-bytes:" + module).getBytes(StandardCharsets.UTF_8));
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> parse(byte[] bytes) throws Json.Refused {
    Object parsed = Json.parse(bytes, Json.MAX_MANIFEST_DEPTH);
    if (!(parsed instanceof Map)) {
      throw new AssertionError("manifest is not an object");
    }
    return (Map<String, Object>) parsed;
  }

  private static void conModulesShapes() throws Exception {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("constructors", List.of(constructor("CMod", "MkC")));
    Map<String, Object> st = new LinkedHashMap<>();
    st.put("id", conId("SMod", "MkS"));
    st.put("kind", "constructor");
    Map<String, Object> stOther = new LinkedHashMap<>();
    stOther.put("id", bindingId("BMod", "x"));
    stOther.put("kind", "static");
    m.put("statics", List.of(st, stOther));
    Map<String, Object> def = new LinkedHashMap<>();
    def.put("con", conId("DMod", "MkD"));
    Map<String, Object> conArg = new LinkedHashMap<>();
    conArg.put("kind", "constructor");
    conArg.put("static", conId("AMod", "MkA2"));
    Map<String, Object> bindArg = new LinkedHashMap<>();
    bindArg.put("kind", "binding");
    bindArg.put("static", bindingId("BMod", "y"));
    def.put("args", List.of(conArg, bindArg));
    m.put("static_defs", List.of(def));
    Set<String> got = UpstreamTestsuiteBatchDriver.conModulesOf(m);
    check("con-modules cover constructors, statics and static defs",
        got.equals(Set.of("CMod", "SMod", "DMod", "AMod")), got.toString());
  }

  private static UpstreamTestsuiteBatchDriver.PruneIndex index() throws Exception {
    return UpstreamTestsuiteBatchDriver.buildPruneIndex(sharedBoot());
  }

  private static Set<String> reached(UpstreamTestsuiteBatchDriver.PruneIndex prune) {
    Set<String> reached = new HashSet<>(prune.flushReached);
    reached.add(Json.render(bindingId("BootA", "b")));
    return reached;
  }

  private static void dropUnneededConTables() throws Exception {
    UpstreamTestsuiteBatchDriver.PruneIndex prune = index();
    check("flush root keeps its binding",
        prune.manifests.get(linkPath("GHC.Internal.TopHandler")).flushHasKept,
        prune.flushReached.toString());
    check("flush constructor modules recorded",
        prune.flushConModules.contains("FlushCon"), prune.flushConModules.toString());
    Map<String, byte[]> merged = new LinkedHashMap<>(sharedBoot());
    UpstreamTestsuiteBatchDriver.applyPruning(
        merged, Set.of(), prune, reached(prune), Set.of());
    check("dead constructor table leaves the jar", !merged.containsKey(linkPath("DeadMod")),
        merged.keySet().toString());
    check("dead class bytes leave the jar", !merged.containsKey(classPath("DeadMod")),
        merged.keySet().toString());
    check("con-free manifest leaves the jar", !merged.containsKey(linkPath("NoCon")),
        merged.keySet().toString());
    check("con-free class bytes leave the jar", !merged.containsKey(classPath("NoCon")),
        merged.keySet().toString());
    check("referenced constructor table stays",
        merged.containsKey(linkPath("FlushCon")), merged.keySet().toString());
    check("referenced class bytes still pruned away",
        !merged.containsKey(classPath("FlushCon")), merged.keySet().toString());
    check("flush root manifest stays",
        merged.containsKey(linkPath("GHC.Internal.TopHandler")), merged.keySet().toString());
    Map<String, Object> bootA = parse(merged.get(linkPath("BootA")));
    check("live module keeps its binding", ((List<?>) bootA.get("bindings")).size() == 1,
        bootA.toString());
  }

  private static void keepNeededConTables() throws Exception {
    UpstreamTestsuiteBatchDriver.PruneIndex prune = index();
    // The test's own manifest names DeadMod.MkD: DeadMod must keep its table.
    Map<String, Object> testDef = new LinkedHashMap<>();
    testDef.put("id", bindingId("Test", "t"));
    testDef.put("con", conId("DeadMod", "MkD"));
    testDef.put("args", List.of());
    Map<String, byte[]> emitted = new HashMap<>();
    emitted.put("hs/test/Test.link.json",
        manifest("Test", List.of(), List.of(constructor("Test", "T")), List.of(),
            List.of(testDef), null));
    Set<String> testCons = UpstreamTestsuiteBatchDriver.collectTestConModules(emitted);
    check("test constructor modules collected",
        testCons.equals(Set.of("Test", "DeadMod")), testCons.toString());
    Map<String, byte[]> merged = new LinkedHashMap<>(sharedBoot());
    UpstreamTestsuiteBatchDriver.applyPruning(
        merged, Set.of(), prune, reached(prune), testCons);
    check("test-referenced constructor table stays",
        merged.containsKey(linkPath("DeadMod")), merged.keySet().toString());
    Map<String, Object> dead = parse(merged.get(linkPath("DeadMod")));
    check("staying table keeps only constructors",
        ((List<?>) dead.get("bindings")).isEmpty()
            && ((List<?>) dead.get("constructors")).size() == 1,
        dead.toString());
  }

  private static void emptyPrunedIsMinimal() throws Exception {
    UpstreamTestsuiteBatchDriver.PruneIndex prune = index();
    Map<String, byte[]> merged = new LinkedHashMap<>(sharedBoot());
    UpstreamTestsuiteBatchDriver.applyPruning(
        merged, Set.of(), prune, reached(prune), Set.of());
    Map<String, Object> flushCon = parse(merged.get(linkPath("FlushCon")));
    check("empty pruned manifest drops clabels/exports/closures",
        ((List<?>) flushCon.get("clabels")).isEmpty()
            && ((List<?>) flushCon.get("exports")).isEmpty()
            && ((List<?>) flushCon.get("closures")).isEmpty(),
        flushCon.toString());
    check("empty pruned manifest drops bindings/imports/statics",
        ((List<?>) flushCon.get("bindings")).isEmpty()
            && ((List<?>) flushCon.get("imports")).isEmpty()
            && ((List<?>) flushCon.get("statics")).isEmpty(),
        flushCon.toString());
  }

  private static void check(String name, boolean condition, String detail) {
    if (!condition) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
