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
import java.util.stream.Stream;

/**
 * Driver for {@link ModuleEnvelopeMain} with two modes, both driving
 * the REAL Linker static path ({@code new Linker(files)} plus {@code
 * link}) with the envelope-built class and manifest.
 *
 * <p>Smoke mode (default): assembles a minimal hello-slice envelope in
 * memory from the five committed {@code b0..b4} vectors plus the
 * pinned tables, in wire v2 shape, and runs the envelope pipeline.
 * The envelope extras no committed fixture pins down (function
 * arities, representation rows, import rows, static kinds, the
 * entry-to-CAF ref edge) are labeled check plants, documented on
 * {@code envelope} below: Haskell owns the true values, and the smoke
 * needs self-consistent ones for the entry-shape and formal-arity
 * gates. Everything the slice pins (hashes, identities, labels, the
 * CAF key, the entry root) is asserted, not planted.
 *
 * <p>Actual-output mode ({@code --envelope PATH}): feeds
 * caller-supplied Haskell-produced bytes (from the Haskell
 * {@code --write-envelope} mode) through the FULL
 * decode→build→manifest→entry pipeline on those exact bytes, then the
 * same Linker static path with call parameters read off the envelope
 * itself. No planted arities, reps, or keys: this mode, not the smoke
 * fixture, is the real Linker and root acceptance.
 *
 * <p>Coverage: the envelope pipeline end to end (entries, exact names,
 * manifest gates, entry record), the atomic JAR append (fresh create,
 * owned-name collision / symlinked output / corrupt original each
 * refuse with the input untouched and no temp left behind, usage
 * rows), the Linker constructor gates, class verification and
 * instantiation, the own-CAF fill with the second-cell guard, and
 * registry identity stability across links. Honest boundaries:
 * cross-module CAF fills, static-constructor builds, and guest
 * execution are out of this single-module slice (no second module, no
 * fiber is ever run); the smoke fixture additionally omits real
 * address/static document rows, constructors, and static defs, and
 * plants reps and static kinds, so only the actual-output run accepts
 * the true Haskell-owned content.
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
 * tests/e2e/fixtures-finished-method/hello-tail-methods} for smoke, or
 * {@code java -cp $RTS_CLASSES:/tmp/menv-check
 * ghcjvm.compiler.finished.ModuleEnvelopeMainCheck --envelope ENVELOPE.json}
 * for actual-output acceptance.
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
   * One smoke manifest binding row. Rep and arity values for the four
   * function rows are smoke plants (self-consistent for the
   * entry-shape and formal-arity gates); labels, kinds, identities,
   * and the entry-to-CAF ref edge are slice truth. The caf row carries
   * no {@code result_reps}, matching what the producer emits.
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

  /**
   * Assembles the hello-slice SMOKE envelope from the decoded vectors,
   * in wire v2 shape (nested {@code manifest}, {@code doc_sha256} /
   * {@code source_sha256}, slash owner, {@code entry} as {@code
   * declaring_module} plus {@code id}, raw top-level identity lists).
   *
   * <p>Labeled limits of this synthetic fixture: five method binding
   * rows only (the real address and static document rows are omitted),
   * no constructors, no static defs, and planted function arities,
   * representation rows, import rows, and static kinds — Haskell owns
   * the true values. Labels, row kinds (within the v2 vocabulary),
   * identities, the entry-to-CAF ref edge, and the {@code Main.main}
   * method versus packaged {@code :Main.main} entry distinction are
   * slice truth, asserted downstream. Real Linker and root acceptance
   * — full manifests, real reps, real static defs — comes only from
   * the {@code --envelope} actual-output run, and say so: that mode,
   * not this fixture, is the acceptance.
   */
  private static Map<String, Object> envelope(
      List<Map<String, Object>> methods, String docHash, String srcHash) {
    Map<String, Object> env = new LinkedHashMap<>();
    env.put("envelope_schema", 1);
    env.put("profile", "finished-module-v1");
    env.put("coverage", "full");
    env.put("doc_sha256", docHash);
    env.put("source_sha256", srcHash);
    env.put("unit", "main");
    env.put("module", "Main");
    env.put("owner", "hs/main/Main");
    env.put("class", "hs/main/Main");
    env.put("entry_label", 4);
    Map<String, Object> entryId = new LinkedHashMap<>();
    entryId.put("entity", "binding");
    entryId.put("unit", "main");
    entryId.put("module", ":Main");
    entryId.put("name", "main");
    entryId.put("ns", "v");
    Map<String, Object> entry = new LinkedHashMap<>();
    entry.put("declaring_module", "Main");
    entry.put("id", entryId);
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
    List<Object> importRows = new ArrayList<>();
    importRows.add(importRow(id("ghc-internal", "GHC.Internal.CString", "unpackCString#")));
    importRows.add(importRow(id("ghc-internal", "GHC.Internal.IO.Handle.Text", "hPutStr2")));
    importRows.add(importRow(id("ghc-internal", "GHC.Internal.TopHandler", "runMainIO1")));
    List<Object> staticRows = new ArrayList<>();
    staticRows.add(staticRow(id("main", "Main", "main3"), "binding"));
    staticRows.add(staticRow(
        id("ghc-internal", "GHC.Internal.IO.Handle.FD", "stdout"), "binding"));
    staticRows.add(staticRow(cafId(), "caf"));
    // Unreached and inert for this link: the True constructor static is
    // carried as a plain binding row so the smoke plants no guessed
    // constructor descriptor or static def; constructor-kind coverage
    // stays an honest boundary of the smoke (only the actual-output
    // run sees real constructors and static defs).
    staticRows.add(staticRow(id("ghc-internal", "GHC.Internal.Types", "True"), "binding"));
    Map<String, Object> manifest = new LinkedHashMap<>();
    manifest.put("bindings", rows);
    manifest.put("imports", importRows);
    manifest.put("statics", staticRows);
    manifest.put("constructors", List.of());
    manifest.put("static_defs", List.of());
    env.put("imports", List.of(
        id("ghc-internal", "GHC.Internal.CString", "unpackCString#"),
        id("ghc-internal", "GHC.Internal.IO.Handle.Text", "hPutStr2"),
        id("ghc-internal", "GHC.Internal.TopHandler", "runMainIO1")));
    env.put("manifest", manifest);
    env.put("statics", List.of(
        id("main", "Main", "main3"),
        id("ghc-internal", "GHC.Internal.IO.Handle.FD", "stdout"),
        cafId(),
        id("ghc-internal", "GHC.Internal.Types", "True")));
    env.put("data_bindings", List.of(
        id("main", "Main", "$trModule2"),
        id("main", "Main", "$trModule4"),
        id("main", "Main", "main3"),
        id("main", "Main", "$trModule3"),
        id("main", "Main", "$trModule1"),
        id("main", "Main", "$trModule")));
    return env;
  }

  /** One smoke manifest import row; arity and reps are smoke plants (unreached by truth). */
  private static Map<String, Object> importRow(Map<String, Object> binding) {
    Map<String, Object> row = new LinkedHashMap<>();
    row.put("id", binding);
    row.put("arity", 1);
    row.put("arg_reps", List.of("lifted"));
    row.put("result_reps", List.of("lifted"));
    return row;
  }

  /** One smoke manifest static-slot row; the kind is a smoke plant (Haskell owns the true static kinds). */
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
            .map(s -> s.asInternalName().equals("ghcjvm/rts/Code")).orElse(false));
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

  /**
   * Acceptance on ACTUAL Haskell-produced envelope bytes (the Haskell
   * {@code --write-envelope} mode): runs the FULL
   * decode→build→manifest→entry pipeline on caller-supplied bytes,
   * then the REAL Linker static path with the envelope-built class and
   * manifest. Every call parameter is read off the envelope itself —
   * the entry's declaring module, name, arity, and reps from its own
   * manifest row, CAF keys from the manifest caf rows — so no planted
   * arities, reps, or keys appear: this mode, not the smoke fixture,
   * is the real Linker and root acceptance.
   */
  private static void realInputChecks(byte[] envelopeBytes) throws Exception {
    Map<String, byte[]> entries;
    try {
      entries = ModuleEnvelopeMain.buildEntries(envelopeBytes);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("real envelope builds entries", false);
      System.out.println("  build refused: " + e.getMessage());
      return;
    }
    String classEntry = null;
    String linkEntry = null;
    boolean shaped = entries.size() == 3
        && entries.containsKey("META-INF/ghcjvm/entry.json");
    for (String name : entries.keySet()) {
      if (name.equals("META-INF/ghcjvm/entry.json")) {
        continue;
      } else if (name.endsWith(".class") && classEntry == null) {
        classEntry = name;
      } else if (name.endsWith(".link.json") && linkEntry == null) {
        linkEntry = name;
      } else {
        shaped = false;
      }
    }
    check("real envelope builds the three owned entries",
        shaped && classEntry != null && linkEntry != null);
    if (classEntry == null || linkEntry == null) {
      return;
    }
    byte[] cls = entries.get(classEntry);
    byte[] manifestBytes = entries.get(linkEntry);
    check("class parses with superclass ghcjvm.rts.Code",
        ClassFile.of().parse(cls).superclass()
            .map(s -> s.asInternalName().equals("ghcjvm/rts/Code")).orElse(false));
    Map<String, Object> manifest = Json.obj(
        Json.parse(manifestBytes), "manifest");
    String unit = Json.str(manifest.get("unit"), "unit");
    String module = Json.str(manifest.get("module"), "module");
    String className = Json.str(manifest.get("class"), "class");
    check("manifest header mirrors Codegen.manifest",
        "ghc-jvm-link".equals(Json.str(manifest.get("format"), "format"))
            && Json.num(manifest.get("version"), "version") == 2
            && Abi.RTS_ABI.equals(Json.str(manifest.get("rts_abi"), "rts_abi"))
            && !unit.isEmpty() && !module.isEmpty()
            && (className + ".class").equals(classEntry)
            && (className + ".link.json").equals(linkEntry));
    Map<String, Object> env = Json.obj(Json.parse(envelopeBytes), "envelope");
    Map<String, Object> envEntry = Json.obj(env.get("entry"), "entry");
    String declaringModule =
        Json.str(envEntry.get("declaring_module"), "declaring_module");
    Map<String, Object> entryId = Json.obj(envEntry.get("id"), "id");
    Map<String, Object> record = Json.obj(
        Json.parse(entries.get("META-INF/ghcjvm/entry.json")), "entry.json");
    check("entry record renders the envelope-carried id",
        declaringModule.equals(
            Json.str(record.get("declaring_module"), "declaring_module"))
            && entryId.equals(Json.obj(record.get("entry"), "entry"))
            && Boolean.TRUE.equals(record.get("io"))
            && Json.num(record.get("schema"), "schema") == 1);
    List<Object> bindings = Json.arr(manifest.get("bindings"), "bindings");
    String entryKey;
    try {
      entryKey = Json.render(entryId);
    } catch (IllegalArgumentException e) {
      check("entry id is canonical JSON", false);
      return;
    }
    check("entry id is canonical JSON", true);
    Map<String, Object> entryRow = null;
    for (Object box : bindings) {
      Map<String, Object> row = Json.obj(box, "bindings[]");
      try {
        if (entryKey.equals(Json.render(row.get("id")))) {
          entryRow = row;
        }
      } catch (IllegalArgumentException e) {
        // A non-canonical row id fails the link below, loudly.
      }
    }
    boolean entryIsFunction = false;
    if (entryRow != null) {
      try {
        entryIsFunction =
            "function".equals(Json.str(entryRow.get("kind"), "kind"));
      } catch (Json.Refused | RuntimeException e) {
        entryIsFunction = false;
      }
    }
    check("manifest carries the entry binding row",
        entryRow != null && entryIsFunction);
    if (entryRow == null || !entryIsFunction) {
      return;
    }
    String entryName = Json.str(entryId.get("name"), "name");
    int arity = Json.num(entryRow.get("arity"), "arity");
    List<String> argReps = repStrings(entryRow.get("arg_reps"), "arg_reps");
    List<String> resultReps = entryRow.containsKey("result_reps")
        ? repStrings(entryRow.get("result_reps"), "result_reps")
        : List.of();
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(classEntry, cls);
    files.put(linkEntry, manifestBytes);
    try {
      Linker linker = new Linker(files);
      Info entry =
          linker.link(declaringModule, entryName, arity, argReps, resultReps);
      check("link resolves the envelope entry", entry != null);
      Map<String, Object> residents = new LinkedHashMap<>();
      boolean registered = true;
      for (Object box : bindings) {
        Map<String, Object> row = Json.obj(box, "bindings[]");
        if (!"caf".equals(Json.str(row.get("kind"), "kind"))) {
          continue;
        }
        Map<String, Object> cafId = Json.obj(row.get("id"), "id");
        String fullKey =
            Json.str(cafId.get("module"), "module") + "." + Json.render(cafId);
        Object resident = CafRegistry.RUNTIME.get(fullKey);
        if (resident == null) {
          System.out.println("  missing CAF resident " + fullKey);
          registered = false;
        } else {
          residents.put(fullKey, resident);
        }
      }
      check("CAF residents register under canonical full-identity keys",
          registered);
      // A second Linker over the same entries reuses every resident:
      // the constructor's putIfAbsent and the fillCafs second-cell
      // guard agree on the same cells instead of minting new ones.
      Linker again = new Linker(files);
      Info second =
          again.link(declaringModule, entryName, arity, argReps, resultReps);
      boolean stable = second != null;
      for (Map.Entry<String, Object> resident : residents.entrySet()) {
        if (CafRegistry.RUNTIME.get(resident.getKey()) != resident.getValue()) {
          System.out.println("  CAF resident moved " + resident.getKey());
          stable = false;
        }
      }
      check("second link reuses the CAF residents", stable);
    } catch (Linker.Refused | Loader.Rejected | Json.Refused | RuntimeException e) {
      check("linker static path completes", false);
      System.out.println("  link failed: " + e);
    }
  }

  /** Reads a representation list off parsed JSON (every element a string). */
  private static List<String> repStrings(Object value, String what) throws Json.Refused {
    List<Object> raw = Json.arr(value, what);
    List<String> out = new ArrayList<>();
    for (Object item : raw) {
      out.add(Json.str(item, what));
    }
    return out;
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

  /** Asserts the scratch dir holds no envelope temp leftovers. */
  private static void assertNoTemps(String name, Path dir) throws Exception {
    boolean clean = true;
    try (Stream<Path> listed = Files.list(dir)) {
      for (Path p : listed.toList()) {
        String n = p.getFileName().toString();
        if (n.startsWith(".envelope") || n.endsWith(".new") || n.endsWith(".tmp")) {
          System.out.println("  leftover temp: " + n);
          clean = false;
        }
      }
    }
    check(name + " leaves no temp behind", clean);
  }

  /** A symlinked JAR output refuses without following the link. */
  private static void symlinkJarCheck(Path envelopeFile, Path scratch) throws Exception {
    Path target = scratch.resolve("link-target.jar");
    byte[] before = new byte[] {1, 2, 3, 4};
    Files.write(target, before);
    Path aliased = scratch.resolve("aliased.jar");
    Files.createSymbolicLink(aliased, target.getFileName());
    try {
      check("symlinked jar refuses",
          ModuleEnvelopeMain.run(new String[] {
              "--jar", aliased.toString(),
              "--envelope", envelopeFile.toString()}) == 1);
      check("symlink target untouched",
          java.util.Arrays.equals(before, Files.readAllBytes(target)));
      check("symlink left in place", Files.isSymbolicLink(aliased));
      assertNoTemps("symlink refusal", scratch);
    } finally {
      Files.deleteIfExists(aliased);
      Files.deleteIfExists(target);
    }
  }

  /** A corrupt original JAR refuses with the input preserved. */
  private static void corruptJarCheck(Path envelopeFile, Path scratch) throws Exception {
    Path bad = scratch.resolve("corrupt.jar");
    byte[] junk = "not a zip".getBytes(StandardCharsets.UTF_8);
    Files.write(bad, junk);
    try {
      check("corrupt jar refuses",
          ModuleEnvelopeMain.run(new String[] {
              "--jar", bad.toString(),
              "--envelope", envelopeFile.toString()}) == 1);
      check("corrupt jar untouched",
          java.util.Arrays.equals(junk, Files.readAllBytes(bad)));
      assertNoTemps("corrupt refusal", scratch);
    } finally {
      Files.deleteIfExists(bad);
    }
  }

  /** Exercises the atomic JAR append: create, collide, symlink, corrupt, usage. */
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
    assertNoTemps("collision", scratch);
    symlinkJarCheck(envelopeFile, scratch);
    corruptJarCheck(envelopeFile, scratch);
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
    Path envelopePath = null;
    for (int i = 0; i < args.length; i++) {
      if (args[i].equals("--envelope")) {
        if (i + 1 >= args.length) {
          throw new IllegalArgumentException(
              "usage: ModuleEnvelopeMainCheck [--envelope ENVELOPE.json | VECTORDIR]");
        }
        envelopePath = Path.of(args[i + 1]);
      }
    }
    if (envelopePath != null) {
      // Actual-output acceptance on caller-supplied Haskell-produced
      // bytes; the smoke fixture never runs in this mode.
      realInputChecks(Files.readAllBytes(envelopePath));
      if (failures != 0) {
        throw new AssertionError(
            failures + " of " + checks + " envelope checks failed");
      }
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " checks passed");
      return;
    }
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
      Files.deleteIfExists(scratch.resolve("envelope.json"));
      try (Stream<Path> listed = Files.list(scratch)) {
        for (Path p : listed.toList()) {
          String n = p.getFileName().toString();
          if (n.startsWith(".envelope") || n.endsWith(".tmp")) {
            Files.deleteIfExists(p);
          }
        }
      }
      Files.deleteIfExists(scratch);
    }
    if (failures != 0) {
      throw new AssertionError(
          failures + " of " + checks + " envelope checks failed");
    }
    System.out.println("ModuleEnvelopeMainCheck: " + checks + " checks passed");
  }
}
