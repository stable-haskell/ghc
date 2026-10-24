// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.CafRegistry;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Driver for {@link ModuleEnvelopeMain}: assembles the hello-slice
 * envelope in memory from the five committed {@code b0..b4} vectors
 * plus the pinned tables, runs the envelope pipeline, and drives the
 * REAL Linker static path ({@code new Linker(files)} plus {@code
 * link}) with the envelope-built class and manifest.
 *
 * <p>The envelope extras no committed fixture pins down (function
 * arities, representation rows, the entry-to-CAF ref edge) are check
 * plants, documented below: Haskell owns the true values, and the
 * check needs self-consistent ones for the entry-shape and
 * formal-arity gates. Everything the slice pins (hashes, identities,
 * labels, the CAF key, the entry root) is asserted, not planted.
 *
 * <p>Coverage: the envelope pipeline end to end (entries, exact names,
 * manifest gates, entry record), the atomic JAR append (fresh create,
 * owned-name collision leaves the input untouched, usage rows), the
 * Linker constructor gates, class verification and instantiation, the
 * own-CAF fill with the second-cell guard, and registry identity
 * stability across links. Honest boundaries: cross-module CAF fills,
 * static-constructor builds, and guest execution are out of this
 * single-module slice (no second module, no static defs, no fiber is
 * ever run), as is the true Haskell-owned rep/arity content, which
 * the check plants self-consistently.
 *
 * <p>Run from the worktree root (no JVM executes in the authoring
 * sandbox; Root compiles and runs):
 * {@code javac --release 25 -Xlint:all -Werror -cp $RTS_CLASSES -d /tmp/menv-check
 * jvm/compiler/src/ghcjvm/compiler/finished/FinishedModuleReplay.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleCodeWriter.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleEnvelopeMain.java
 * jvm/compiler/src/ghcjvm/compiler/finished/ModuleEnvelopeMainCheck.java}
 * then {@code java -cp $RTS_CLASSES:/tmp/menv-check
 * ghcjvm.compiler.finished.ModuleEnvelopeMainCheck
 * tests/e2e/fixtures-finished-method/hello-tail-methods}.
 */
public final class ModuleEnvelopeMainCheck {
  private ModuleEnvelopeMainCheck() {}

  private static int checks;
  private static int failures;

  /** Counts one named check, echoing the plan check idiom. */
  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
    }
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  /** Makes one pinned seven-field binding identity. */
  private static Map<String, Object> id(String unit, String module, String name) {
    Map<String, Object> out = new LinkedHashMap<>();
    out.put("entity", "binding");
    out.put("unit", unit);
    out.put("module", module);
    out.put("name", name);
    out.put("ns", "v");
    return out;
  }

  /** The exact CAF binding identity of method b0. */
  private static Map<String, Object> cafId() {
    return id("main", "Main", "main2");
  }

  /**
   * One envelope binding row. Rep and arity values for the four
   * function rows are check plants (self-consistent for the
   * entry-shape and formal-arity gates); labels, kinds, identities,
   * and the entry-to-CAF ref edge are slice truth.
   */
  private static Map<String, Object> bindingRow(
      Map<String, Object> binding, List<Object> refs, String kind, int label) {
    Map<String, Object> row = new LinkedHashMap<>();
    row.put("id", binding);
    row.put("refs", new ArrayList<>(refs));
    row.put("kind", kind);
    row.put("label", label);
    if (kind.equals("function")) {
      row.put("arity", 1);
      row.put("arg_reps", List.of("lifted"));
      row.put("result_reps", List.of("lifted"));
    }
    return row;
  }

  /** Assembles the hello-slice envelope from the decoded vectors. */
  private static Map<String, Object> envelope(
      List<Map<String, Object>> methods, String docHash, String srcHash) {
    Map<String, Object> env = new LinkedHashMap<>();
    env.put("envelope_schema", 1);
    env.put("profile", "finished-module-v1");
    env.put("coverage", "full");
    env.put("doc_hash", docHash);
    env.put("source_hash", srcHash);
    env.put("unit", "main");
    env.put("module", "Main");
    env.put("owner", "hs.main.Main");
    env.put("class", "hs/main/Main");
    env.put("entry_label", 4);
    Map<String, Object> entry = new LinkedHashMap<>();
    entry.put("entity", "binding");
    entry.put("unit", "main");
    entry.put("module", ":Main");
    entry.put("name", "main");
    entry.put("ns", "v");
    env.put("entry", entry);
    env.put("methods", new ArrayList<>(methods));
    String cafKey;
    try {
      cafKey = Json.render(cafId());
    } catch (IllegalArgumentException e) {
      throw new IllegalStateException("caf id is not canonical JSON");
    }
    Object cafRef;
    try {
      cafRef = Json.parse(cafKey.getBytes(StandardCharsets.UTF_8));
    } catch (Json.Refused e) {
      throw new IllegalStateException("caf id does not re-parse");
    }
    List<Object> refsToCaf = List.of(cafRef);
    List<Object> rows = new ArrayList<>();
    rows.add(bindingRow(id("main", "Main", "main2"), List.of(), "caf", 0));
    rows.add(bindingRow(id("main", "Main", "main1"), List.of(), "function", 1));
    rows.add(bindingRow(id("main", "Main", "main"), refsToCaf, "function", 2));
    rows.add(bindingRow(id("main", "Main", "main4"), List.of(), "function", 3));
    rows.add(bindingRow(id("main", ":Main", "main"), List.of(), "function", 4));
    env.put("binding_rows", rows);
    List<Object> imports = new ArrayList<>();
    imports.add(importRow(id("ghc-internal", "GHC.Internal.CString", "unpackCString#")));
    imports.add(importRow(id("ghc-internal", "GHC.Internal.IO.Handle.Text", "hPutStr2")));
    imports.add(importRow(id("ghc-internal", "GHC.Internal.TopHandler", "runMainIO1")));
    env.put("imports", imports);
    List<Object> statics = new ArrayList<>();
    statics.add(staticRow(id("main", "Main", "main3"), "binding"));
    statics.add(staticRow(
        id("ghc-internal", "GHC.Internal.IO.Handle.FD", "stdout"), "binding"));
    statics.add(staticRow(cafId(), "caf"));
    // Unreached and inert for this link: the True constructor static is
    // carried as a plain binding row so the check plants no guessed
    // constructor descriptor; constructor-kind coverage stays an honest
    // boundary (no static defs in this slice).
    statics.add(staticRow(id("ghc-internal", "GHC.Internal.Types", "True"), "binding"));
    env.put("statics", statics);
    env.put("data_bindings", List.of(
        id("main", "Main", "$trModule2"),
        id("main", "Main", "$trModule4"),
        id("main", "Main", "main3"),
        id("main", "Main", "$trModule3"),
        id("main", "Main", "$trModule1"),
        id("main", "Main", "$trModule")));
    env.put("constructors", List.of());
    env.put("static_defs", List.of());
    return env;
  }

  /** One import row; shape extras are check plants (unreached). */
  private static Map<String, Object> importRow(Map<String, Object> binding) {
    Map<String, Object> row = new LinkedHashMap<>();
    row.put("id", binding);
    row.put("arity", 1);
    row.put("arg_reps", List.of("lifted"));
    row.put("result_reps", List.of("lifted"));
    return row;
  }

  /** One static-slot row. */
  private static Map<String, Object> staticRow(Map<String, Object> binding, String kind) {
    Map<String, Object> row = new LinkedHashMap<>();
    row.put("id", binding);
    row.put("kind", kind);
    return row;
  }

  /** Reads the five vectors and returns their parsed documents. */
  private static List<Map<String, Object>> readMethods(Path dir) throws Exception {
    List<Map<String, Object>> methods = new ArrayList<>();
    for (int n = 0; n < 5; n++) {
      byte[] json = Files.readAllBytes(dir.resolve("b" + n + ".json"));
      Object parsed = Json.parse(json);
      methods.add(Json.obj(parsed, "b" + n));
    }
    return methods;
  }

  /** Runs the Linker assertions against the envelope-built entries. */
  private static void linkerChecks(Map<String, byte[]> entries) throws Exception {
    byte[] cls = entries.get("hs/main/Main.class");
    byte[] manifestBytes = entries.get("hs/main/Main.link.json");
    check("class parses with superclass ghcjvm.rts.Code",
        ClassFile.of().parse(cls).superclass()
            .map(s -> s.asInternalName().equals("ghcjvm.rts.Code")).orElse(false));
    Map<String, Object> manifest = Json.obj(
        Json.parse(manifestBytes), "manifest");
    check("manifest header mirrors Codegen.manifest",
        "ghc-jvm-link".equals(Json.str(manifest.get("format"), "format"))
            && Json.num(manifest.get("version"), "version") == 2
            && Abi.RTS_ABI.equals(Json.str(manifest.get("rts_abi"), "rts_abi"))
            && "main".equals(Json.str(manifest.get("unit"), "unit"))
            && "Main".equals(Json.str(manifest.get("module"), "module"))
            && "hs/main/Main".equals(Json.str(manifest.get("class"), "class")));
    List<Object> bindings = Json.arr(manifest.get("bindings"), "bindings");
    Map<String, Object> first = Json.obj(bindings.get(0), "bindings[0]");
    check("first binding row is the CAF at label 0",
        "caf".equals(Json.str(first.get("kind"), "kind"))
            && Json.num(first.get("label"), "label") == 0);
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put("hs/main/Main.class", cls);
    files.put("hs/main/Main.link.json", manifestBytes);
    Linker linker = new Linker(files);
    Info entry = linker.link("Main", "main", 1, List.of("lifted"), List.of("lifted"));
    check("link resolves the Main.main entry", entry != null);
    check("entry is a FUNCTION of formal arity 1",
        entry != null && entry.kind == Abi.FUNCTION && entry.formalArity == 1
            && entry.wordArgs == 0 && entry.refArgs == 0);
    // The canonical full-identity key: the binding module plus the
    // canonical render, the exact bytes the constructor emits (Codegen
    // line 791) and the Linker resolves the resident under
    // (cafKey(module, key) = module + "." + key).
    String fullKey;
    try {
      fullKey = "Main." + Json.render(cafId());
    } catch (IllegalArgumentException e) {
      throw new IllegalStateException("caf id is not canonical JSON");
    }
    Object resident = CafRegistry.RUNTIME.get(fullKey);
    check("CAF resident registers under the canonical full-identity key",
        resident != null);
    // A second Linker over the same entries reuses the resident: the
    // constructor's putIfAbsent and the fillCafs second-cell guard agree
    // on the same cell instead of minting a second one.
    Linker again = new Linker(files);
    Info second =
        again.link("Main", "main", 1, List.of("lifted"), List.of("lifted"));
    check("second link reuses the CAF resident",
        second != null && CafRegistry.RUNTIME.get(fullKey) == resident);
  }

  /** A manifest whose CAF binding row is tampered must refuse at link. */
  private static void tamperedLinkCheck(Map<String, byte[]> entries) {
    String manifest = new String(
        entries.get("hs/main/Main.link.json"), StandardCharsets.UTF_8);
    // The first caf row is the b0 binding row (bindings sort before
    // statics in the rendered manifest); flipping it to static keeps
    // the static slot reachable but breaks the CAF join.
    String tampered = manifest.replaceFirst("\"kind\":\"caf\"", "\"kind\":\"static\"");
    check("tamper fixture differs", !tampered.equals(manifest));
    if (tampered.equals(manifest)) {
      return;
    }
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put("hs/main/Main.class", entries.get("hs/main/Main.class"));
    files.put("hs/main/Main.link.json",
        tampered.getBytes(StandardCharsets.UTF_8));
    try {
      new Linker(files).link("Main", "main", 1, List.of("lifted"), List.of("lifted"));
      check("tampered manifest refuses at link", false);
    } catch (Linker.Refused expected) {
      boolean named = expected.getMessage() != null
          && expected.getMessage().contains("is declared a CAF");
      if (!named) {
        System.out.println("  refusal misses the CAF join: " + expected.getMessage());
      }
      check("tampered manifest refuses at link", named);
    } catch (Loader.Rejected | Json.Refused | RuntimeException e) {
      System.out.println("  unexpected failure: " + e);
      check("tampered manifest refuses at link", false);
    }
  }

  /** A refused binding row refuses the envelope before any manifest. */
  private static void refusedRowCheck(String envelopeJson) {
    String tampered = envelopeJson.replaceFirst(
        "\"kind\":\"caf\"", "\"kind\":\"refused\"");
    check("refused-row fixture differs", !tampered.equals(envelopeJson));
    if (tampered.equals(envelopeJson)) {
      return;
    }
    try {
      ModuleEnvelopeMain.buildEntries(
          tampered.getBytes(StandardCharsets.UTF_8));
      check("refused binding row refused", false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      check("refused binding row refused", true);
    } catch (RuntimeException e) {
      System.out.println("  unexpected failure: " + e);
      check("refused binding row refused", false);
    }
  }

  /** A method row label that disagrees with the decoded index refuses. */
  private static void labelMutantCheck(String envelopeJson) {
    String tampered = envelopeJson.replaceFirst(
        "\"kind\":\"caf\",\"label\":0", "\"kind\":\"caf\",\"label\":1");
    check("label-mutant fixture differs", !tampered.equals(envelopeJson));
    if (tampered.equals(envelopeJson)) {
      return;
    }
    try {
      ModuleEnvelopeMain.buildEntries(
          tampered.getBytes(StandardCharsets.UTF_8));
      check("mutated CAF label refused", false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      boolean named = expected.getMessage() != null
          && expected.getMessage().contains("label");
      if (!named) {
        System.out.println("  refusal misses the label: " + expected.getMessage());
      }
      check("mutated CAF label refused", named);
    } catch (RuntimeException e) {
      System.out.println("  unexpected failure: " + e);
      check("mutated CAF label refused", false);
    }
  }

  /** Exercises the atomic JAR append: create, collide, usage. */
  private static void jarChecks(String envelopeJson, Path scratch) throws Exception {
    Path jar = scratch.resolve("program.jar");
    Path envelopeFile = scratch.resolve("envelope.json");
    Files.write(envelopeFile, envelopeJson.getBytes(StandardCharsets.UTF_8));
    check("usage without envelope is exit 2",
        ModuleEnvelopeMain.run(new String[] {"--jar", jar.toString()}) == 2);
    check("unknown option is exit 2",
        ModuleEnvelopeMain.run(new String[] {
            "--jar", jar.toString(), "--envelope", envelopeFile.toString(),
            "--nope"}) == 2);
    check("envelope append is exit 0",
        ModuleEnvelopeMain.run(new String[] {
            "--jar", jar.toString(), "--envelope", envelopeFile.toString()}) == 0);
    byte[] sealed = Files.readAllBytes(jar);
    try (java.util.zip.ZipFile zip = new java.util.zip.ZipFile(jar.toFile())) {
      check("jar holds exactly the three owned entries",
          zip.size() == 3
              && zip.getEntry("hs/main/Main.class") != null
              && zip.getEntry("hs/main/Main.link.json") != null
              && zip.getEntry("META-INF/ghcjvm/entry.json") != null);
    }
    Map<String, Object> record =
        Json.obj(Json.parse(readEntry(jar)), "entry.json");
    check("entry record mirrors Main.recordEntry",
        "Main".equals(Json.str(record.get("declaring_module"), "declaring_module"))
            && Json.obj(record.get("entry"), "entry").get("module").equals(":Main")
            && Boolean.TRUE.equals(record.get("io"))
            && Json.num(record.get("schema"), "schema") == 1);
    check("second append refuses the owned collision",
        ModuleEnvelopeMain.run(new String[] {
            "--jar", jar.toString(), "--envelope", envelopeFile.toString()}) == 1);
    check("collision leaves the input jar untouched",
        java.util.Arrays.equals(sealed, Files.readAllBytes(jar)));
  }

  /** Reads one entry's bytes from a JAR file. */
  private static byte[] readEntry(Path jar) throws Exception {
    try (java.util.zip.ZipFile zip = new java.util.zip.ZipFile(jar.toFile())) {
      java.util.zip.ZipEntry entry = zip.getEntry("META-INF/ghcjvm/entry.json");
      if (entry == null) {
        throw new IllegalStateException("jar is missing the entry record");
      }
      try (java.io.InputStream data = zip.getInputStream(entry)) {
        return data.readAllBytes();
      }
    }
  }

  /**
   * Run only under the caller's admitted bounded native/JVM test
   * controller.
   */
  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args.length > 0
        ? args[0]
        : "tests/e2e/fixtures-finished-method/hello-tail-methods");
    List<Map<String, Object>> methods = readMethods(dir);
    check("decode b0..b4 vectors", methods.size() == 5);
    if (methods.size() != 5) {
      throw new AssertionError("cannot check the envelope without five methods");
    }
    String docHash = Json.str(methods.get(0).get("doc_sha256"), "doc_sha256");
    String srcHash = Json.str(methods.get(0).get("source_sha256"), "source_sha256");
    Map<String, Object> env = envelope(methods, docHash, srcHash);
    String envelopeJson;
    try {
      envelopeJson = Json.render(env);
    } catch (IllegalArgumentException e) {
      throw new IllegalStateException("envelope is not canonical JSON: " + e);
    }
    Map<String, byte[]> entries =
        ModuleEnvelopeMain.buildEntries(envelopeJson.getBytes(StandardCharsets.UTF_8));
    check("envelope builds the three owned entries",
        entries.size() == 3
            && entries.containsKey("hs/main/Main.class")
            && entries.containsKey("hs/main/Main.link.json")
            && entries.containsKey("META-INF/ghcjvm/entry.json"));
    try {
      linkerChecks(entries);
    } catch (Linker.Refused | Loader.Rejected | Json.Refused | RuntimeException e) {
      check("linker static path completes", false);
      System.out.println("  link failed: " + e);
    }
    tamperedLinkCheck(entries);
    refusedRowCheck(envelopeJson);
    labelMutantCheck(envelopeJson);
    Path scratch = Files.createTempDirectory("envelope-main-check");
    try {
      jarChecks(envelopeJson, scratch);
    } finally {
      Files.deleteIfExists(scratch.resolve("program.jar"));
      Files.deleteIfExists(scratch.resolve("program.jar.tmp"));
      Files.deleteIfExists(scratch.resolve("envelope.json"));
      Files.deleteIfExists(scratch);
    }
    if (failures != 0) {
      throw new AssertionError(
          failures + " of " + checks + " envelope checks failed");
    }
    System.out.println("ModuleEnvelopeMainCheck: " + checks + " checks passed");
  }
}
