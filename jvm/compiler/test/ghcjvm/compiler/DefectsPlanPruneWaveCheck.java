// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanCollection;
import ghcjvm.compiler.plan.PlanDecode;
import ghcjvm.compiler.plan.PlanRefused;
import ghcjvm.compiler.plan.PlanVerify;
import ghcjvm.compiler.prune.PruneError;
import ghcjvm.compiler.prune.Pruner;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Wave regression for defects D-162, D-163, D-173, and D-181.
 *
 * <p>D-162: only {@code kind:"bind"} groups count (walked via {@code
 * binds}; {@code kind:"string"} stays ignored). Group-level {@code
 * binder}/{@code rhs} does not exist in JSTG v2, so any group carrying
 * it (with or without {@code binds}, under any {@code kind}) refuses
 * with {@code no admitted binding} in both decoy directions, while the
 * valid {@code kind:"bind"} shape keeps selecting.
 *
 * <p>D-163/D-173: one canonical decimal rule ({@code b0} or {@code
 * b[1-9][0-9]*} within {@code int}) is shared by {@link PlanVerify},
 * {@link PlanBridge}, and {@link PlanCollection}, so no name accepted
 * by one can fail another on method-name syntax.
 *
 * <p>D-181: under {@code ghcjvm.allowUserFfi} (or with an embedded
 * {@code META-INF/native/lib*} entry, which forces that flag on at
 * launch) pruning retains the RTS exception CAFs and non-{@code
 * base} {@code $fstableZC} exports the production Linker reaches —
 * including a caf-flavoured export, the {@code basement} unit
 * boundary, and a helper only an extra root references (proving the
 * closure is transitive) — while ord-bearing and base-family
 * exports stay pruned; the pruned jar is then loaded through {@link
 * Linker} and its real extra-root walk to prove {@code
 * reachExtraExceptionRoots} still resolves them.
 */
public final class DefectsPlanPruneWaveCheck {
  private DefectsPlanPruneWaveCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static byte[] utf8(String text) {
    return text.getBytes(StandardCharsets.UTF_8);
  }

  // ---- minimal canonical single-method plan + admitted document ----

  private static final String SRC = "e".repeat(64);
  private static final String WORKER_TMPL =
      "{\"module\":\"Main\",\"name\":\"%%W%%\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String METHOD_TMPL = "{\"name\":\"%%M%%\",\"owner\":\"hs/main/Main\"}";
  private static final String L0 =
      "{\"initialized\":[0,1],\"name\":\"L0\",\"op\":\"label\"}";
  private static final String GET =
      "{\"descriptor\":\"[J\",\"name\":\"w\",\"op\":\"getfield\","
          + "\"owner\":\"ghcjvm/rts/Fiber\"}";
  private static final String LINEAR = L0 + ",{\"op\":\"aload\",\"slot\":1}," + GET
      + ",{\"op\":\"ldc_int\",\"value\":1},{\"op\":\"laload\"},"
      + "{\"op\":\"lstore\",\"slot\":2},{\"op\":\"lload\",\"slot\":2},"
      + "{\"op\":\"lload\",\"slot\":2},{\"op\":\"ladd\"},"
      + "{\"op\":\"lstore\",\"slot\":2},{\"op\":\"aload\",\"slot\":1}," + GET
      + ",{\"op\":\"ldc_int\",\"value\":0},{\"op\":\"lload\",\"slot\":2},"
      + "{\"op\":\"lastore\"},{\"op\":\"ldc_int\",\"value\":2},"
      + "{\"op\":\"ireturn\"}";

  private static String shaHex(byte[] bytes) throws Exception {
    byte[] digest = MessageDigest.getInstance("SHA-256").digest(bytes);
    StringBuilder sb = new StringBuilder(64);
    for (byte b : digest) {
      sb.append(Character.forDigit((b >> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  private static String planFor(String docHex, String worker, String method) {
    String w = WORKER_TMPL.replace("%%W%%", worker);
    String admission = "{\"doc_sha256\":\"" + docHex
        + "\",\"gate\":\"native-plan-v1\",\"source_sha256\":\"" + SRC
        + "\",\"worker\":" + w + "}";
    return "{\"admission\":" + admission + ",\"code\":[" + LINEAR + "],"
        + "\"descriptor\":\"(Lghcjvm/rts/Fiber;)I\","
        + "\"doc_sha256\":\"" + docHex + "\","
        + "\"limits\":{\"max_instructions\":64,\"max_labels\":16,\"max_slots\":16},"
        + "\"method\":" + METHOD_TMPL.replace("%%M%%", method) + ","
        + "\"plan_schema\":1,\"profile\":\"mplan-blockInt-v1\",\"regions\":[],"
        + "\"reserved\":[{\"cat\":1,\"role\":\"receiver\",\"slot\":0,\"type\":\"ref\"},"
        + "{\"cat\":1,\"role\":\"fiber\",\"slot\":1,\"type\":\"ref\"}],"
        + "\"slots\":[{\"cat\":2,\"start\":2,\"type\":\"long\"}],"
        + "\"source_meta\":{},\"source_sha256\":\"" + SRC + "\",\"worker\":" + w + "}";
  }

  private static final String WPLUS_ID =
      "{\"module\":\"Main\",\"name\":\"wplus\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String WOTHER_ID =
      "{\"module\":\"Main\",\"name\":\"wother\",\"ns\":\"v\",\"unit\":\"main\"}";

  private static String entryFor(String id) {
    return "{\"binder\":{\"id\":" + id + "},\"rhs\":{\"kind\":\"closure\"}}";
  }

  private static boolean verifyAccepts(String planJson) {
    try {
      Plan.PlanData decoded = PlanDecode.decode(planJson);
      PlanVerify.verify(decoded);
      return true;
    } catch (PlanRefused expected) {
      return false;
    }
  }

  private static boolean selectAccepts(String planJson, String docJson) throws Exception {
    return selectRefusal(planJson, docJson) == null;
  }

  /**
   * Runs bridge selection; returns the refusal message, or null when the
   * sidecar selects. Unexpected throwables propagate and fail the caller.
   */
  private static String selectRefusal(String planJson, String docJson) throws Exception {
    byte[] doc = utf8(docJson);
    byte[] raw = utf8(planJson);
    try {
      PlanBridge.validateBytes(Path.of("M.plan.json"), raw, doc);
      return null;
    } catch (Codegen.Failure expected) {
      return String.valueOf(expected.getMessage());
    }
  }

  private static String planForDoc(String docJson, String worker, String method)
      throws Exception {
    return planFor(shaHex(utf8(docJson)), worker, method);
  }

  // ---- D-162: mixed bind groups refuse ----

  private static void d162() throws Exception {
    String binds =
        "{\"binds\":[" + entryFor(WPLUS_ID) + "],\"kind\":\"bind\",\"rec\":false}";
    // NB: group keys in canonical (sorted) order: the RTS JSON reader
    // refuses unsorted keys at parse, so only a sorted group reaches
    // the D-162 presence gate.
    String legacyGroup =
        "{\"binder\":{\"id\":" + WPLUS_ID + "},\"rhs\":{\"kind\":\"closure\"}}";
    String bindKindLegacy = "{\"binder\":{\"id\":" + WPLUS_ID
        + "},\"kind\":\"bind\",\"rhs\":{\"kind\":\"closure\"}}";
    String noKindBinds = "{\"binds\":[" + entryFor(WPLUS_ID) + "]}";
    String wrongKindBinds =
        "{\"binds\":[" + entryFor(WPLUS_ID) + "],\"kind\":\"rec\"}";
    String stringGroup = "{\"binder\":{\"id\":" + WOTHER_ID
        + "},\"bytes\":\"AA==\",\"kind\":\"string\"}";
    String mixedBindsWorker = "{\"binder\":{\"id\":" + WOTHER_ID + "},\"binds\":["
        + entryFor(WPLUS_ID) + "],\"kind\":\"bind\",\"rhs\":{\"kind\":\"closure\"}}";
    String mixedGroupWorker = "{\"binder\":{\"id\":" + WPLUS_ID + "},\"binds\":["
        + entryFor(WOTHER_ID) + "],\"kind\":\"bind\",\"rhs\":{\"kind\":\"closure\"}}";

    String docBinds = "{\"bindings\":[" + binds + "]}";
    check("D-162 binds-list binding selects",
        selectAccepts(planForDoc(docBinds, "wplus", "b0"), docBinds));

    String docStringPlus = "{\"bindings\":[" + stringGroup + "," + binds + "]}";
    check("D-162 string group ignored alongside binds selects",
        selectAccepts(planForDoc(docStringPlus, "wplus", "b0"), docStringPlus));
    String docStringOnly = "{\"bindings\":[" + stringGroup + "]}";
    check("D-162 string-only doc counts no bindings",
        !selectAccepts(planForDoc(docStringOnly, "wplus", "b0"), docStringOnly));

    String docLegacy = "{\"bindings\":[" + legacyGroup + "]}";
    String refusalLegacy =
        selectRefusal(planForDoc(docLegacy, "wplus", "b0"), docLegacy);
    check("D-162 group-level binder/rhs without binds refuses",
        refusalLegacy != null && refusalLegacy.contains("no admitted binding"),
        refusalLegacy);
    String docBindKindLegacy = "{\"bindings\":[" + bindKindLegacy + "]}";
    String refusalBindKind =
        selectRefusal(planForDoc(docBindKindLegacy, "wplus", "b0"), docBindKindLegacy);
    check("D-162 group-level binder/rhs with kind bind refuses",
        refusalBindKind != null && refusalBindKind.contains("no admitted binding"),
        refusalBindKind);
    String docNoKind = "{\"bindings\":[" + noKindBinds + "]}";
    String refusalNoKind =
        selectRefusal(planForDoc(docNoKind, "wplus", "b0"), docNoKind);
    check("D-162 binds with missing kind refuses",
        refusalNoKind != null && refusalNoKind.contains("no admitted binding"),
        refusalNoKind);
    String docWrongKind = "{\"bindings\":[" + wrongKindBinds + "]}";
    String refusalWrongKind =
        selectRefusal(planForDoc(docWrongKind, "wplus", "b0"), docWrongKind);
    check("D-162 binds with wrong kind refuses",
        refusalWrongKind != null && refusalWrongKind.contains("no admitted binding"),
        refusalWrongKind);

    String docMixedA = "{\"bindings\":[" + mixedBindsWorker + "]}";
    String refusalA =
        selectRefusal(planForDoc(docMixedA, "wplus", "b0"), docMixedA);
    check("D-162 worker only inside binds plus group-level decoy refuses",
        refusalA != null && refusalA.contains("no admitted binding"), refusalA);
    String docMixedB = "{\"bindings\":[" + mixedGroupWorker + "]}";
    String refusalB =
        selectRefusal(planForDoc(docMixedB, "wplus", "b0"), docMixedB);
    check("D-162 group-level worker plus binds refuses",
        refusalB != null && refusalB.contains("no admitted binding"), refusalB);

    String docZero = "{\"bindings\":[]}";
    check("D-162 zero bindings refuses",
        !selectAccepts(planForDoc(docZero, "wplus", "b0"), docZero));
    String docAmbig = "{\"bindings\":[" + binds + "," + binds + "]}";
    check("D-162 ambiguous binding refuses",
        !selectAccepts(planForDoc(docAmbig, "wplus", "b0"), docAmbig));
  }

  // ---- D-163/D-173: one canonical method-name rule ----

  private static final String[][] NAMES = {
    {"b0", "accept"}, {"b1", "accept"}, {"b9", "accept"},
    {"b2147483647", "accept"},
    {"b01", "refuse"}, {"b00", "refuse"}, {"b2147483648", "refuse"},
    {"bA", "refuse"}, {"b_0", "refuse"}, {"b$x", "refuse"},
    {"b12a", "refuse"}, {"run", "refuse"}, {"b", "refuse"},
    {"", "refuse"}, {"b99999999999", "refuse"},
  };

  private static void d163d173() throws Exception {
    // JSTG v2 admits bindings only under kind "bind" (D-162).
    String doc = "{\"bindings\":[{\"binds\":[" + entryFor(WPLUS_ID)
        + "],\"kind\":\"bind\",\"rec\":false}]}";
    for (String[] row : NAMES) {
      String name = row[0];
      boolean expected = "accept".equals(row[1]);
      String plan = planForDoc(doc, "wplus", name);
      boolean verified = verifyAccepts(plan);
      check("D-173 verify " + (expected ? "accepts " : "refuses ") + show(name),
          verified == expected);
      boolean selected = selectAccepts(plan, doc);
      check("D-163 bridge agrees on " + show(name),
          selected == expected && selected == verified);
    }
    check("D-173 canonical b2147483647 verifies",
        verifyAccepts(planForDoc(doc, "wplus", "b2147483647")));
    check("D-173 non-canonical b01 refuses verify",
        !verifyAccepts(planForDoc(doc, "wplus", "b01")));
    check("D-173 out-of-range b2147483648 refuses verify",
        !verifyAccepts(planForDoc(doc, "wplus", "b2147483648")));
  }

  private static String show(String name) {
    return name.isEmpty() ? "<empty>" : name;
  }

  private static String collectionOf(String first, String second) {
    return "{\"method_plan_collection_schema\":1,\"plans\":[\"" + escape(first)
        + "\",\"" + escape(second) + "\"]}";
  }

  private static String escape(String text) {
    return text.replace("\\", "\\\\").replace("\"", "\\\"");
  }

  private static void d173Collection() throws Exception {
    // Two canonical members in numeric order clear the collection boundary.
    String docHex = "c".repeat(64);
    String first = planFor(docHex, "wcol0", "b0");
    String second = planFor(docHex, "wcol1", "b1");
    PlanCollection.Pair pair =
        PlanCollection.decode(utf8(collectionOf(first, second)));
    check("D-173 canonical pair clears collection",
        pair.plans().size() == 2
            && pair.plans().get(0).method().name().equals("b0")
            && pair.plans().get(1).method().name().equals("b1"));
    String hiFirst = planFor(docHex, "wcol0", "b2147483646");
    String hiSecond = planFor(docHex, "wcol1", "b2147483647");
    check("D-173 int-max pair clears collection",
        PlanCollection.decode(utf8(collectionOf(hiFirst, hiSecond)))
            .plans().size() == 2);
    boolean b01Refused = false;
    try {
      PlanCollection.decode(
          utf8(collectionOf(first, planFor(docHex, "wcol1", "b01"))));
    } catch (PlanRefused expected) {
      b01Refused = true;
    }
    check("D-173 b01 member refuses at collection", b01Refused);
    boolean bARefused = false;
    try {
      PlanCollection.decode(
          utf8(collectionOf(first, planFor(docHex, "wcol1", "bA"))));
    } catch (PlanRefused expected) {
      bARefused = true;
    }
    check("D-173 bA member refuses at collection", bARefused);
  }

  // ---- D-181: prune keeps the linker's extra exception roots ----

  private static final String[][] EXCEPTION_CAFS = {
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

  private static String cafId(String module, String name) {
    return "{\"entity\":\"binding\",\"module\":\"" + module + "\",\"name\":\""
        + name + "\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
  }

  private static String id(String module, String name, String unit) {
    return "{\"entity\":\"binding\",\"module\":\"" + module + "\",\"name\":\""
        + name + "\",\"ns\":\"v\",\"unit\":\"" + unit + "\"}";
  }

  private static String ordId(String module, String name, String unit, int ord) {
    return "{\"entity\":\"binding\",\"module\":\"" + module + "\",\"name\":\""
        + name + "\",\"ns\":\"v\",\"ord\":" + ord + ",\"unit\":\"" + unit + "\"}";
  }

  private static String binding(String idJson, String kind, String refsJson) {
    return "{\"id\":" + idJson + ",\"kind\":\"" + kind + "\",\"refs\":" + refsJson
        + "}";
  }

  private static String manifest(String module, String bindingsJson) {
    return "{\"bindings\":[" + bindingsJson + "],\"constructors\":[],"
        + "\"format\":\"ghc-jvm-link\",\"module\":\"" + module + "\","
        + "\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"unit\":\"main\",\"version\":2}";
  }

  private static final String LEAF_ID = id("Main", "leaf", "main");
  private static final String DEAD_ID = id("Main", "dead", "main");
  private static final String MAIN_ID =
      "{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\","
          + "\"unit\":\"main\"}";
  private static final String ENTRY_JSON = "{\"declaring_module\":\"Main\",\"entry\":"
      + MAIN_ID + ",\"io\":true,\"schema\":1}";

  private static String mainManifest() {
    return manifest("Main",
        binding(MAIN_ID, "function", "[" + LEAF_ID + "]") + ","
            + binding(LEAF_ID, "function", "[]") + ","
            + binding(DEAD_ID, "function", "[]"));
  }

  private static String cafManifest(String module, String... names) {
    StringBuilder bindings = new StringBuilder();
    for (int i = 0; i < names.length; i++) {
      if (i != 0) {
        bindings.append(',');
      }
      bindings.append(binding(cafId(module, names[i]), "caf", "[]"));
    }
    return manifest(module, bindings.toString());
  }

  private static final String EXTRA_LEAF_ID = id("MyLib", "extraLeaf", "mylib");

  private static String myLibManifest() {
    // $fstableZCfoo reaches extraLeaf, which main never names: extraLeaf
    // survives only when the Pruner closure is transitive through extra
    // roots. The caf-flavoured $fstableZCcaf is the second accepted export
    // shape; the ord-bearing and static rows must NOT count as extra roots.
    return manifest("MyLib",
        binding(id("MyLib", "$fstableZCfoo", "mylib"), "function",
            "[" + EXTRA_LEAF_ID + "]") + ","
            + binding(id("MyLib", "$fstableZCcaf", "mylib"), "caf", "[]") + ","
            + binding(EXTRA_LEAF_ID, "function", "[]") + ","
            + binding(
                ordId("MyLib", "$fstableZCord", "mylib", 7), "function", "[]")
            + ","
            + binding(id("MyLib", "$fstableZCstatic", "mylib"), "static", "[]"));
  }

  private static String baseLibManifest() {
    return manifest("BaseLib",
        binding(id("BaseLib", "$fstableZCbase", "base"), "function", "[]"));
  }

  private static String basementLibManifest() {
    // D-084 boundary: unit "basement" merely starts with "base" but is
    // neither "base" nor "base-*", so its $fstableZC export IS an extra
    // root, like the production Linker walk.
    return manifest("BasementLib",
        binding(id("BasementLib", "$fstableZCkeep", "basement"), "function",
            "[]"));
  }

  private static String base420LibManifest() {
    // A versioned base unit IS the base library: excluded, like Linker.
    return manifest("Base420Lib",
        binding(id("Base420Lib", "$fstableZCold", "base-4.20.0.0"), "function",
            "[]"));
  }

  private static String ghcInternalLibManifest() {
    // The ghc-internal unit is excluded, like Linker.
    return manifest("GhcInternalLib",
        binding(id("GhcInternalLib", "$fstableZCguts", "ghc-internal"),
            "function", "[]"));
  }

  private static Path writeProgramJar(Path dir, String fileName, boolean nativeLib)
      throws Exception {
    Path jar = dir.resolve(fileName);
    try (ZipOutputStream out = new ZipOutputStream(Files.newOutputStream(jar))) {
      entry(out, "META-INF/ghcjvm/entry.json", utf8(ENTRY_JSON));
      entry(out, "Main.link.json", utf8(mainManifest()));
      entry(out, "GHC.Internal.IO.Exception.link.json",
          utf8(cafManifest("GHC.Internal.IO.Exception", "stackOverflow",
              "heapOverflow", "allocationLimitExceeded",
              "blockedIndefinitelyOnMVar", "blockedIndefinitelyOnSTM")));
      entry(out, "GHC.Internal.Exception.Type.link.json",
          utf8(cafManifest("GHC.Internal.Exception.Type", "underflowException",
              "overflowException", "divZeroException")));
      entry(out, "GHC.Internal.Control.Exception.Base.link.json",
          utf8(cafManifest(
              "GHC.Internal.Control.Exception.Base", "nonTermination")));
      entry(out, "MyLib.link.json", utf8(myLibManifest()));
      entry(out, "BaseLib.link.json", utf8(baseLibManifest()));
      entry(out, "BasementLib.link.json", utf8(basementLibManifest()));
      entry(out, "Base420Lib.link.json", utf8(base420LibManifest()));
      entry(out, "GhcInternalLib.link.json", utf8(ghcInternalLibManifest()));
      if (nativeLib) {
        entry(out, "META-INF/native/libffi.so", utf8("native-stub"));
      }
    }
    return jar;
  }

  private static void entry(ZipOutputStream out, String name, byte[] payload)
      throws Exception {
    out.putNextEntry(new ZipEntry(name));
    out.write(payload);
    out.closeEntry();
  }

  private static Map<String, List<String>> prunedBindingNames(Path jar)
      throws Exception {
    Map<String, List<String>> names = new LinkedHashMap<>();
    try (ZipFile archive = new ZipFile(jar.toFile())) {
      Enumeration<? extends ZipEntry> entries = archive.entries();
      while (entries.hasMoreElements()) {
        ZipEntry info = entries.nextElement();
        if (info.isDirectory() || !info.getName().endsWith(".link.json")) {
          continue;
        }
        byte[] raw = archive.getInputStream(info).readAllBytes();
        Object parsed = Json.parse(raw, Json.MAX_MANIFEST_DEPTH);
        Map<?, ?> doc = (Map<?, ?>) parsed;
        List<String> ids = new ArrayList<>();
        for (Object item : (List<?>) doc.get("bindings")) {
          Map<?, ?> body = (Map<?, ?>) item;
          Map<?, ?> bindingId = (Map<?, ?>) body.get("id");
          ids.add(String.valueOf(bindingId.get("name")));
        }
        names.put(info.getName(), ids);
      }
    }
    return names;
  }

  private static List<String> allNames(Map<String, List<String>> byManifest) {
    List<String> out = new ArrayList<>();
    for (List<String> ids : byManifest.values()) {
      out.addAll(ids);
    }
    return out;
  }

  private static void checkExtrasKept(Path pruned, Map<String, Object> stats,
      String tag) throws Exception {
    Map<String, List<String>> names = prunedBindingNames(pruned);
    List<String> all = allNames(names);
    check("D-181 " + tag + " keeps main closure", all.contains("main")
        && all.contains("leaf"), all.toString());
    boolean cafs = true;
    for (String[] pair : EXCEPTION_CAFS) {
      cafs = cafs && all.contains(pair[1]);
    }
    check("D-181 " + tag + " keeps all 9 RTS exception CAFs", cafs,
        all.toString());
    check("D-181 " + tag + " keeps non-base $fstableZC export",
        all.contains("$fstableZCfoo"), all.toString());
    check("D-181 " + tag + " keeps caf $fstableZC export",
        all.contains("$fstableZCcaf"), all.toString());
    check("D-181 " + tag + " keeps basement $fstableZC export",
        all.contains("$fstableZCkeep"), all.toString());
    check("D-181 " + tag + " keeps transitive extraLeaf",
        all.contains("extraLeaf"), all.toString());
    check("D-181 " + tag + " drops dead bindings",
        !all.contains("dead") && !all.contains("$fstableZCstatic"),
        all.toString());
    check("D-181 " + tag + " drops base $fstableZC export",
        !all.contains("$fstableZCbase"), all.toString());
    check("D-181 " + tag + " drops base-4.20.0.0 $fstableZC export",
        !all.contains("$fstableZCold"), all.toString());
    check("D-181 " + tag + " drops ghc-internal $fstableZC export",
        !all.contains("$fstableZCguts"), all.toString());
    check("D-181 " + tag + " drops ord $fstableZC export",
        !all.contains("$fstableZCord"), all.toString());
    check("D-181 " + tag + " reports kept bindings",
        stats.get("kept_bindings").toString().equals("15"), String.valueOf(
            stats.get("kept_bindings")));
  }

  private static void checkLinkerResolvesExtras(Path pruned, String tag)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (ZipFile archive = new ZipFile(pruned.toFile())) {
      Enumeration<? extends ZipEntry> entries = archive.entries();
      while (entries.hasMoreElements()) {
        ZipEntry info = entries.nextElement();
        if (!info.isDirectory()) {
          files.put(info.getName(),
              archive.getInputStream(info).readAllBytes());
        }
      }
    }
    // hasBinding is the public probe over findEntry: the pruned jar must
    // resolve the same extra roots the production Linker reaches.
    Linker linker = new Linker(files);
    boolean cafs = true;
    for (String[] pair : EXCEPTION_CAFS) {
      cafs = cafs && linker.hasBinding(pair[0], pair[1]);
    }
    check("D-181 " + tag + " Linker finds all 9 exception CAFs", cafs);
    check("D-181 " + tag + " Linker finds non-base $fstableZC export",
        linker.hasBinding("MyLib", "$fstableZCfoo"));
    check("D-181 " + tag + " Linker finds caf $fstableZC export",
        linker.hasBinding("MyLib", "$fstableZCcaf"));
    check("D-181 " + tag + " Linker finds basement $fstableZC export",
        linker.hasBinding("BasementLib", "$fstableZCkeep"));
    check("D-181 " + tag + " Linker finds transitive extraLeaf",
        linker.hasBinding("MyLib", "extraLeaf"));
    check("D-181 " + tag + " Linker keeps the live leaf",
        linker.hasBinding("Main", "leaf"));
    check("D-181 " + tag + " Linker drops the dead binding",
        !linker.hasBinding("Main", "dead"));
    check("D-181 " + tag + " Linker drops the base $fstableZC export",
        !linker.hasBinding("BaseLib", "$fstableZCbase"));
    check("D-181 " + tag + " Linker drops the ord $fstableZC export",
        !linker.hasBinding("MyLib", "$fstableZCord"));
    check("D-181 " + tag + " Linker drops the base-4.20.0.0 $fstableZC export",
        !linker.hasBinding("Base420Lib", "$fstableZCold"));
    check("D-181 " + tag + " Linker drops the ghc-internal $fstableZC export",
        !linker.hasBinding("GhcInternalLib", "$fstableZCguts"));
    // Drive the actual link-path walk (the private method every linkRoot /
    // link entry point calls) instead of only probing findEntry. Full
    // linkRoot / link instantiation needs Codegen-emitted classes per
    // module, which this metadata-level wave check does not synthesize, so
    // the walk itself is the deepest honest link-path probe here.
    List<String> starts = new ArrayList<>(List.of("Main"));
    List<String> extras = linkExtraExceptionRoots(linker, starts);
    Set<String> expected = new HashSet<>();
    for (String[] pair : EXCEPTION_CAFS) {
      expected.add(pair[0] + "." + pair[1] + ":caf");
    }
    expected.add("MyLib.$fstableZCfoo:function");
    expected.add("MyLib.$fstableZCcaf:caf");
    expected.add("BasementLib.$fstableZCkeep:function");
    check("D-181 " + tag + " link walk resolves 12 production extras",
        new HashSet<>(extras).equals(expected), extras.toString());
    for (String dropped : List.of("MyLib.$fstableZCord", "MyLib.$fstableZCstatic",
        "BaseLib.$fstableZCbase", "Base420Lib.$fstableZCold",
        "GhcInternalLib.$fstableZCguts")) {
      boolean absent = true;
      for (String identity : extras) {
        absent = absent && !identity.startsWith(dropped + ":");
      }
      check("D-181 " + tag + " link walk skips " + dropped, absent,
          extras.toString());
    }
    check("D-181 " + tag + " link walk reaches extra modules",
        starts.contains("MyLib") && starts.contains("BasementLib"),
        starts.toString());
    boolean transitive = false;
    for (String reached : linkerReachable(linker)) {
      transitive = transitive || reached.contains("extraLeaf");
    }
    check("D-181 " + tag + " link walk transitively reaches extraLeaf",
        transitive);
  }

  /**
   * Invoke the production link-path extra-root walk on a fresh session.
   * Returns {@code module.name:kind} identities for every extra root the
   * production Linker would reach (and transitively follow) from the
   * pruned jar under {@code ghcjvm.allowUserFfi}.
   */
  private static List<String> linkExtraExceptionRoots(Linker linker,
      List<String> starts) throws Exception {
    Method walk =
        Linker.class.getDeclaredMethod("reachExtraExceptionRoots", List.class);
    walk.setAccessible(true);
    List<?> found = (List<?>) walk.invoke(linker, starts);
    Method moduleOf = null;
    Method entryOf = null;
    List<String> identities = new ArrayList<>();
    for (Object binding : found) {
      if (moduleOf == null) {
        moduleOf = binding.getClass().getDeclaredMethod("module");
        moduleOf.setAccessible(true);
        entryOf = binding.getClass().getDeclaredMethod("entry");
        entryOf.setAccessible(true);
      }
      String module = (String) moduleOf.invoke(binding);
      @SuppressWarnings("unchecked")
      Map<String, Object> entry = (Map<String, Object>) entryOf.invoke(binding);
      @SuppressWarnings("unchecked")
      Map<String, Object> bid = (Map<String, Object>) entry.get("id");
      identities.add(module + "." + bid.get("name") + ":" + entry.get("kind"));
    }
    return identities;
  }

  @SuppressWarnings("unchecked")
  private static Set<String> linkerReachable(Linker linker) throws Exception {
    Field reached = Linker.class.getDeclaredField("reachable");
    reached.setAccessible(true);
    return new HashSet<>((Set<String>) reached.get(linker));
  }

  private static final class PruneResult {
    final Path pruned;
    final Map<String, Object> stats;

    PruneResult(Path pruned, Map<String, Object> stats) {
      this.pruned = pruned;
      this.stats = stats;
    }
  }

  private static PruneResult prune(Path source, Path dest) throws Exception {
    byte[] bytes = Files.readAllBytes(source);
    MessageDigest sha = MessageDigest.getInstance("SHA-256");
    StringBuilder hex = new StringBuilder(64);
    for (byte b : sha.digest(bytes)) {
      hex.append(Character.forDigit((b >> 4) & 0xF, 16));
      hex.append(Character.forDigit(b & 0xF, 16));
    }
    Map<String, Object> stats =
        Pruner.pruneProgramJar(source, dest, hex.toString());
    return new PruneResult(dest, stats);
  }

  private static void d181() throws Exception {
    Path dir = Files.createTempDirectory("defects-plan-prune-wave-");
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    try {
      // Flag on: extras survive even though main never names them.
      System.setProperty("ghcjvm.allowUserFfi", "true");
      Path source = writeProgramJar(dir, "program.jar", false);
      PruneResult kept = prune(source, dir.resolve("pruned.jar"));
      checkExtrasKept(kept.pruned, kept.stats, "allowUserFfi");
      checkLinkerResolvesExtras(kept.pruned, "allowUserFfi");
    } finally {
      restoreFlag(prev);
    }
    // Flag off, no embedded native library: extras are pruned away. The
    // flag is cleared explicitly so an ambient -Dghcjvm.allowUserFfi=true
    // in the caller JVM cannot invalidate these legs.
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      Path plain = writeProgramJar(dir, "plain.jar", false);
      PruneResult dropped = prune(plain, dir.resolve("plain-pruned.jar"));
      Map<String, List<String>> names = prunedBindingNames(dropped.pruned);
      List<String> all = allNames(names);
      check("D-181 no-flag keeps main closure", all.contains("main")
          && all.contains("leaf"), all.toString());
      check("D-181 no-flag drops unreferenced stackOverflow",
          !all.contains("stackOverflow"), all.toString());
      check("D-181 no-flag drops unreferenced $fstableZCfoo",
          !all.contains("$fstableZCfoo"), all.toString());
      check("D-181 no-flag drops unreferenced $fstableZCcaf",
          !all.contains("$fstableZCcaf"), all.toString());
      check("D-181 no-flag drops unreferenced $fstableZCkeep",
          !all.contains("$fstableZCkeep"), all.toString());
      check("D-181 no-flag drops transitively unreferenced extraLeaf",
          !all.contains("extraLeaf"), all.toString());
      check("D-181 no-flag reports kept bindings",
          dropped.stats.get("kept_bindings").toString().equals("2"),
          String.valueOf(dropped.stats.get("kept_bindings")));
    } finally {
      restoreFlag(prev);
    }
    // Flag off but an embedded native library forces the flag on at
    // launch (Main.readArchive), so the extras must survive pruning. Prune
    // with the flag cleared to prove the embedded-library path; the link
    // leg below then runs with the flag forced on, like production launch.
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      Path nativeJar = writeProgramJar(dir, "native.jar", true);
      PruneResult nativeKept =
          prune(nativeJar, dir.resolve("native-pruned.jar"));
      checkExtrasKept(nativeKept.pruned, nativeKept.stats, "embedded-native-lib");
    } finally {
      restoreFlag(prev);
    }
    try {
      System.setProperty("ghcjvm.allowUserFfi", "true");
      checkLinkerResolvesExtras(dir.resolve("native-pruned.jar"),
          "embedded-native-lib");
    } finally {
      restoreFlag(prev);
    }
  }

  private static void restoreFlag(String prev) {
    if (prev == null) {
      System.clearProperty("ghcjvm.allowUserFfi");
    } else {
      System.setProperty("ghcjvm.allowUserFfi", prev);
    }
  }

  public static void main(String[] args) throws Exception {
    d162();
    d163d173();
    d173Collection();
    d181();
    System.out.println(
        "DefectsPlanPruneWaveCheck: " + checks + " checks, " + failures
            + " failures");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
