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
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

/**
 * Driver for {@link ModuleEnvelopeMain} with two modes, both driving
 * the REAL Linker static path ({@code new Linker(files)}): smoke via
 * {@code link} on the envelope-built class and manifest alone,
 * actual-output via {@code linkRoot} on the envelope-built entries
 * bound together with REAL program-JAR contents.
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
 * <p>Actual-output mode ({@code --envelope PATH --program-jar
 * PROGRAM.jar}): feeds caller-supplied Haskell-produced bytes (from
 * the Haskell {@code --write-envelope} mode) through the FULL
 * decode→build→manifest→entry pipeline on those exact bytes, binds
 * the REAL boot/already-built program-JAR contents as the Linker
 * inputs (envelope-built entries win on name collision), then starts
 * the module through the exact packaged-{@code Main} startup
 * convention: {@code linkRoot(recordedRoot, declaringModule, 1, [],
 * ["lifted"])} with the recorded entry-record root. No planted
 * arities, reps, keys, boot rows, or placeholder manifests, and no
 * calling convention inferred from the row under test: this mode,
 * not the smoke fixture, is the real Linker and root acceptance.
 *
 * <p>Coverage: the envelope pipeline end to end (entries, exact names,
 * manifest gates, entry record), the atomic JAR append (fresh create,
 * owned-name collision / symlinked output / corrupt original each
 * refuse with the input untouched and no temp left behind, usage
 * rows), repeatable envelopes in argv order (entryless library shape,
 * second-entry and duplicate-class refusals in both orders), the
 * Linker constructor gates, class verification and
 * instantiation, the own-CAF fill with the second-cell guard, and
 * registry identity stability across links. Honest boundaries:
 * cross-module CAF fills, static-constructor builds, and guest
 * execution are out of this single-module slice (no second module, no
 * fiber is ever run); the smoke fixture additionally omits real
 * address/static document rows, constructors, and static defs, and
 * plants reps and static kinds, so only the actual-output run accepts
 * the true Haskell-owned content. The actual-output run's import
 * closure comes from the caller-supplied program JAR: real
 * boot/dependency contents must exist at Root qualification and are
 * never synthesized here.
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
 * ghcjvm.compiler.finished.ModuleEnvelopeMainCheck --envelope ENVELOPE.json
 * --program-jar PROGRAM.jar}
 * For a focused native local-module consumer check without guest execution,
 * use {@code --native-local-envelopes MAIN_ENVELOPE.json GREETING_ENVELOPE.json}
 * with the source-bound Haskell-produced envelopes.
 * A focused captured-thunk regression over the real native Main envelope
 * runs as {@code --captured-thunk-envelope MAIN.json}.
 * A focused sat-group regression over the real Phase 1B block envelopes
 * runs as {@code --sat-group-envelopes HELPER.json MAIN.json}.
 * for actual-output acceptance (PROGRAM.jar carries the real
 * boot/already-built import closure; Root supplies it).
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
   * {@code --write-envelope} mode) plus REAL program-JAR contents
   * (the boot/already-built {@code programJar}): runs the FULL
   * decode→build→manifest→entry pipeline on caller-supplied bytes,
   * binds every program-JAR entry as a Linker input (envelope-built
   * entries win on name collision; no boot row or placeholder
   * manifest is ever synthesized), then starts the module through
   * the exact packaged-{@code Main} startup convention ({@code
   * Main.runPackaged}): {@code linkRoot(recordedRoot,
   * declaringModule, 1, [], ["lifted"])} with the recorded
   * entry-record root. The calling convention is pinned by startup,
   * never inferred from the row under test: a manifest row that
   * disagrees refuses loudly at link. Only CAF keys still come from
   * the manifest caf rows, for the resident checks.
   */
  private static void realInputChecks(byte[] envelopeBytes, Path programJar) throws Exception {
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
    // The recorded root: the entry record mirrors Main.recordEntry and
    // is what packaged Main startup links (never the envelope copy).
    String rootDeclaring =
        Json.str(record.get("declaring_module"), "declaring_module");
    Map<String, Object> rootId = Json.obj(record.get("entry"), "entry");
    check("entry record renders the envelope-carried id",
        declaringModule.equals(rootDeclaring)
            && entryId.equals(rootId)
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
    // The REAL import closure: every boot/already-built program-JAR
    // entry becomes a Linker input (the Main.readJar shape the Linker
    // constructor takes), with the envelope-built class, manifest, and
    // entry record winning on name collision. Missing imports refuse
    // loudly at link; nothing here invents them.
    Map<String, byte[]> files = readProgramJar(programJar);
    files.put(classEntry, cls);
    files.put(linkEntry, manifestBytes);
    files.put("META-INF/ghcjvm/entry.json",
        entries.get("META-INF/ghcjvm/entry.json"));
    try {
      // The exact packaged-Main startup convention (Main.runPackaged):
      // the recorded root identity plus its declaring module, formal
      // arity 1, no physical args, one lifted result. The convention
      // is pinned, never inferred from the row under test.
      Linker linker = new Linker(files);
      Info[] roots =
          linker.linkRoot(rootId, rootDeclaring, 1, List.of(), List.of("lifted"));
      Info entry = roots[0];
      check("linkRoot resolves the recorded envelope root", entry != null);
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
      Info[] againRoots =
          again.linkRoot(rootId, rootDeclaring, 1, List.of(), List.of("lifted"));
      Info second = againRoots[0];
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

  /**
   * Reads REAL program-JAR contents as Linker inputs: every
   * non-directory entry by name, mirroring {@code Main.readJar}
   * (which lives in another package). A duplicate entry refuses
   * loudly; nothing is synthesized.
   */
  private static Map<String, byte[]> readProgramJar(Path jar) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (java.util.zip.ZipFile zip = new java.util.zip.ZipFile(jar.toFile())) {
      java.util.Enumeration<? extends java.util.zip.ZipEntry> found = zip.entries();
      while (found.hasMoreElements()) {
        java.util.zip.ZipEntry e = found.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        if (files.containsKey(e.getName())) {
          throw new java.io.IOException(
              "program jar has duplicate entry " + e.getName());
        }
        try (java.io.InputStream data = zip.getInputStream(e)) {
          files.put(e.getName(), data.readAllBytes());
        }
      }
    }
    return files;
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

  /**
   * The entryless (library) variant of the smoke envelope: the executable
   * shape minus {@code entry} and {@code entry_label}.
   */
  private static Map<String, Object> libraryEnvelope(
      List<Map<String, Object>> methods, String docHash, String srcHash) {
    Map<String, Object> env = envelope(methods, docHash, srcHash);
    env.remove("entry");
    env.remove("entry_label");
    return env;
  }

  /** Asserts the given envelopes refuse with a message naming the needle. */
  private static void refuseContaining(
      List<byte[]> envelopes, String needle, String name) {
    try {
      ModuleEnvelopeMain.buildEntries(envelopes);
      check(name, false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      boolean named = expected.getMessage() != null
          && expected.getMessage().contains(needle);
      if (!named) {
        System.out.println(
            "  refusal misses " + needle + ": " + expected.getMessage());
      }
      check(name, named);
    } catch (RuntimeException e) {
      System.out.println("  unexpected failure: " + e);
      check(name, false);
    }
  }

  /** An entryless envelope builds class and link only, no entry record. */
  private static void entrylessCheck(String libraryJson) throws Exception {
    Map<String, byte[]> entries;
    try {
      entries = ModuleEnvelopeMain.buildEntries(
          libraryJson.getBytes(StandardCharsets.UTF_8));
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("entryless envelope builds class and link only", false);
      System.out.println("  build refused: " + e.getMessage());
      return;
    }
    check("entryless envelope builds class and link only",
        entries.size() == 2
            && entries.containsKey("hs/main/Main.class")
            && entries.containsKey("hs/main/Main.link.json")
            && !entries.containsKey(ModuleEnvelopeMain.ENTRY_RESOURCE));
    if (entries.size() != 2) {
      return;
    }
    try {
      linkerChecks(entries);
    } catch (Exception e) {
      check("linker static path completes", false);
      System.out.println("  link failed: " + e);
    }
  }

  /**
   * Consume the actual Haskell-produced local-module envelopes without
   * linking/running a guest program. Main must own no CAF, Greeting its
   * real greeting CAF. No smoke envelope or invented methods enter here.
   */
  private static void nativeLocalEnvelopeChecks(Path mainPath, Path helperPath) throws Exception {
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(
        List.of(Files.readAllBytes(helperPath), Files.readAllBytes(mainPath)));
    check("native local envelopes produce both exact modules and one entry",
        entries.keySet().equals(Set.of("hs/main/Main.class", "hs/main/Main.link.json",
            "hs/main/Greeting.class", "hs/main/Greeting.link.json",
            ModuleEnvelopeMain.ENTRY_RESOURCE)));
    Map<String, Object> mainLink = Json.obj(
        Json.parse(entries.get("hs/main/Main.link.json")), "Main link");
    Map<String, Object> helperLink = Json.obj(
        Json.parse(entries.get("hs/main/Greeting.link.json")), "Greeting link");
    int mainCafs = 0;
    boolean reachesGreeting = false;
    for (Object value : Json.arr(mainLink.get("bindings"), "bindings")) {
      Map<String, Object> binding = Json.obj(value, "binding");
      if ("caf".equals(binding.get("kind"))) {
        mainCafs++;
      }
      if (id("main", "Main", "main1").equals(binding.get("id"))) {
        reachesGreeting = Json.arr(binding.get("refs"), "refs")
            .contains(id("main", "Greeting", "greeting"));
      }
    }
    int helperCafs = 0;
    for (Object value : Json.arr(helperLink.get("bindings"), "bindings")) {
      Map<String, Object> binding = Json.obj(value, "binding");
      if ("caf".equals(binding.get("kind"))) {
        helperCafs++;
        check("native helper CAF keeps its defining identity",
            id("main", "Greeting", "greeting").equals(binding.get("id")));
      }
    }
    check("native Main has no fake own CAF", mainCafs == 0);
    check("native Main retains local Greeting reachability", reachesGreeting);
    check("native Greeting retains one own CAF", helperCafs == 1);
    for (String module : List.of("Main", "Greeting")) {
      var model = ClassFile.of().parse(entries.get("hs/main/" + module + ".class"));
      // This generated class is intentionally absent from the host classpath.
      // Supply only its actual recorded parent; resolve RTS/JDK classes normally.
      var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
              model.superclass().orElseThrow().asSymbol()))
              .orElse(ClassHierarchyResolver.defaultResolver())));
      var verificationErrors = verifier.verify(model);
      if (!verificationErrors.isEmpty()) {
        System.out.println("  " + module + " verification: " + verificationErrors);
      }
      check("native " + module + " class verifies", verificationErrors.isEmpty());
      int registrations = 0;
      int thunkFactories = 0;
      for (var method : model.methods()) {
        if (method.methodName().stringValue().equals("<init>")) {
          for (var element : method.code().orElseThrow().elementList()) {
            if (element instanceof InvokeInstruction invoke) {
              if (invoke.method().name().stringValue().equals("putIfAbsent")) {
                registrations++;
              }
              if (invoke.method().name().stringValue().equals("cafThunk")) {
                thunkFactories++;
              }
            }
          }
        }
      }
      int expected = module.equals("Main") ? 0 : 1;
      check("native " + module + " constructor registers exactly its own CAF population",
          registrations == expected && thunkFactories == expected);
    }
  }

  /** Strict full-closure diagnostic: retain the bad JAR, overlay only fresh native entries. */
  private static void nativeLocalLinkProbe(Path mainPath, Path helperPath, Path failedJar)
      throws Exception {
    Map<String, byte[]> original = readProgramJar(failedJar);
    try {
      linkRecordedRoot(original);
      check("retained local JAR reproduces value-as-function import refusal", false);
    } catch (Linker.Refused refused) {
      check("retained local JAR reproduces value-as-function import refusal",
          refused.getMessage().equals(
              "Main imports GHC.Internal.IO.Handle.FD.stdout, which is not a function"));
      System.out.println("  retained refusal: " + refused.getMessage());
    }
    nativeLocalEnvelopeChecks(mainPath, helperPath);
    Map<String, byte[]> fresh = ModuleEnvelopeMain.buildEntries(
        List.of(Files.readAllBytes(helperPath), Files.readAllBytes(mainPath)));
    Map<String, byte[]> overlaid = new LinkedHashMap<>(original);
    overlaid.putAll(fresh);
    Info[] roots = linkRecordedRoot(overlaid);
    check("fresh native local metadata links against the retained actual boot closure",
        roots.length > 0 && roots[0] != null);
    // No Fiber is run. This proves the strict Linker/constructor path only;
    // fresh installed compilation and copied-JAR execution remain separate.
  }

  private static Info[] linkRecordedRoot(Map<String, byte[]> files) throws Exception {
    Map<String, Object> record = Json.obj(
        Json.parse(files.get(ModuleEnvelopeMain.ENTRY_RESOURCE)), "entry record");
    if (Json.num(record.get("schema"), "schema") != 1
        || !Boolean.TRUE.equals(record.get("io"))) {
      throw new IllegalArgumentException("program JAR does not carry the recorded IO entry");
    }
    Map<String, Object> root = Json.obj(record.get("entry"), "entry");
    String declaring = Json.str(record.get("declaring_module"), "declaring_module");
    return new Linker(files).linkRoot(root, declaring, 1, List.of(), List.of("lifted"));
  }

  /**
   * Repeatable {@code --envelope} collects in argv order, even with
   * {@code --jar} interleaved: two copies refuse the duplicate class
   * and create no jar, while the single-envelope control still appends.
   */
  private static void multiEnvelopeJarChecks(String envelopeJson, Path scratch)
      throws Exception {
    Path execFile = scratch.resolve("multi-exec.json");
    Files.write(execFile, envelopeJson.getBytes(StandardCharsets.UTF_8));
    Path jar = scratch.resolve("multi.jar");
    try {
      check("interleaved envelopes refuse the duplicate class",
          ModuleEnvelopeMain.run(new String[] {
              "--envelope", execFile.toString(), "--jar", jar.toString(),
              "--envelope", execFile.toString()}) == 1);
      check("duplicate refusal creates no jar", !Files.exists(jar));
      assertNoTemps("multi refusal", scratch);
      Path single = scratch.resolve("multi-single.jar");
      try {
        check("single envelope still appends",
            ModuleEnvelopeMain.run(new String[] {
                "--jar", single.toString(),
                "--envelope", execFile.toString()}) == 0);
        try (java.util.zip.ZipFile zip =
            new java.util.zip.ZipFile(single.toFile())) {
          check("single jar holds the three owned entries",
              zip.size() == 3
                  && zip.getEntry("hs/main/Main.class") != null
                  && zip.getEntry("hs/main/Main.link.json") != null
                  && zip.getEntry("META-INF/ghcjvm/entry.json") != null);
        }
      } finally {
        Files.deleteIfExists(single);
      }
      assertNoTemps("multi append", scratch);
    } finally {
      Files.deleteIfExists(execFile);
      Files.deleteIfExists(jar);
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

  /** Parses a fresh mutable copy of the real Haskell-produced envelope. */
  private static Map<String, Object> sourceEnvelope(byte[] bytes) throws Json.Refused {
    return Json.obj(
        mutableJson(ModuleEnvelopeMain.EnvelopeJson.parse(
            new String(bytes, StandardCharsets.UTF_8))),
        "source envelope");
  }

  /** Recursively copies the parser's immutable JSON values for one mutant. */
  private static Object mutableJson(Object value) {
    if (value instanceof Map<?, ?> map) {
      Map<String, Object> copy = new LinkedHashMap<>();
      for (Map.Entry<?, ?> entry : map.entrySet()) {
        copy.put((String) entry.getKey(), mutableJson(entry.getValue()));
      }
      return copy;
    }
    if (value instanceof List<?> list) {
      List<Object> copy = new ArrayList<>();
      for (Object element : list) copy.add(mutableJson(element));
      return copy;
    }
    return value;
  }

  /** Finds the first closure static row in a mutable source-envelope copy. */
  private static int firstClosureStatic(Map<String, Object> envelope) throws Json.Refused {
    Map<String, Object> manifest = Json.obj(envelope.get("manifest"), "manifest");
    List<Object> rows = Json.arr(manifest.get("statics"), "manifest.statics");
    for (int i = 0; i < rows.size(); i++) {
      Map<String, Object> row = Json.obj(rows.get(i), "manifest.statics[" + i + "]");
      if ("closure".equals(Json.str(row.get("kind"), "static.kind"))) return i;
    }
    return -1;
  }

  /** Changes the same identity in the raw table and manifest row when requested. */
  private static void changeClosureIdentity(
      Map<String, Object> envelope, int index, String field, Object value,
      boolean changeRawTable) throws Json.Refused {
    Map<String, Object> manifest = Json.obj(envelope.get("manifest"), "manifest");
    List<Object> rows = Json.arr(manifest.get("statics"), "manifest.statics");
    Map<String, Object> row = Json.obj(rows.get(index), "manifest.statics[" + index + "]");
    Json.obj(row.get("id"), "manifest static id").put(field, value);
    if (changeRawTable) {
      List<Object> raw = Json.arr(envelope.get("statics"), "statics");
      Json.obj(raw.get(index), "static id").put(field, value);
    }
  }

  /** A source envelope mutant must fail as a closed envelope refusal. */
  private static void expectSourceEnvelopeRefused(
      String name, Map<String, Object> envelope) {
    try {
      ModuleEnvelopeMain.buildEntries(
          ModuleEnvelopeMain.renderMethodJson(envelope)
              .getBytes(StandardCharsets.UTF_8));
      check(name, false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      check(name, true);
    }
  }

  /** A source envelope mutant must fail with a message naming the checked rule. */
  private static void expectSourceEnvelopeRefusedContaining(
      String name, Map<String, Object> envelope, String fragment) {
    try {
      ModuleEnvelopeMain.buildEntries(
          ModuleEnvelopeMain.renderMethodJson(envelope)
              .getBytes(StandardCharsets.UTF_8));
      check(name, false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      boolean matches = expected.getMessage() != null
          && expected.getMessage().contains(fragment);
      if (!matches) {
        System.out.println("  refusal misses " + fragment + ": " + expected.getMessage());
      }
      check(name, matches);
    }
  }

  private static List<FinishedModuleReplay.FinishedMethod> finishedMethods(
      Map<String, Object> envelope) throws Json.Refused {
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (Object row : Json.arr(envelope.get("methods"), "methods")) {
      methods.add(FinishedModuleReplay.decode(Json.render(row)));
    }
    return List.copyOf(methods);
  }

  private static List<PrivateInfoContext> privateInfoContexts(
      Map<String, Object> envelope) throws Json.Refused {
    List<PrivateInfoContext> contexts = new ArrayList<>();
    for (Object value : Json.arr(envelope.get("private_infos"), "private_infos")) {
      Map<String, Object> row = Json.obj(value, "private-info row");
      Map<String, Object> owner = Json.obj(row.get("owner"), "private-info owner");
      FinishedModuleReplay.Binding binding = new FinishedModuleReplay.Binding(
          Json.str(owner.get("entity"), "owner.entity"), Json.str(owner.get("unit"), "owner.unit"),
          Json.str(owner.get("module"), "owner.module"), Json.str(owner.get("name"), "owner.name"),
          Json.str(owner.get("ns"), "owner.ns"), Json.num(owner.get("ord"), "owner.ord"),
          owner.containsKey("parent") ? Json.str(owner.get("parent"), "owner.parent") : null);
      Map<String, Object> local = Json.obj(row.get("local"), "private-info local");
      var localKey = new PrivateInfoContext.LocalKey(
          Json.str(local.get("entity"), "local.entity"), Json.str(local.get("ns"), "local.ns"),
          Json.str(local.get("name"), "local.name"), Json.num(local.get("ord"), "local.ord"),
          local.containsKey("parent") ? Json.str(local.get("parent"), "local.parent") : null);
      List<Integer> path = new ArrayList<>();
      for (Object component : Json.arr(row.get("path"), "private-info path")) {
        path.add(Json.num(component, "private-info path component"));
      }
      contexts.add(new PrivateInfoContext(binding, localKey, path,
          Json.num(row.get("label"), "private-info label"),
          Json.num(row.get("info_index"), "private-info info_index")));
    }
    return List.copyOf(contexts);
  }

  private static FinishedModuleReplay.FinishedMethod withCode(
      FinishedModuleReplay.FinishedMethod method, List<FinishedModuleReplay.Op> code) {
    return new FinishedModuleReplay.FinishedMethod(method.binding(), method.owner(), method.name(),
        method.descriptor(), method.docHash(), method.srcHash(), method.maxLocals(),
        method.infos(), code);
  }

  private static FinishedModuleReplay.FinishedMethod withInfos(
      FinishedModuleReplay.FinishedMethod method, List<FinishedModuleReplay.MethodInfo> infos) {
    return new FinishedModuleReplay.FinishedMethod(method.binding(), method.owner(), method.name(),
        method.descriptor(), method.docHash(), method.srcHash(), method.maxLocals(), infos,
        method.code());
  }

  private static void expectReplayRefused(String name,
      FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.FinishedMethod> scope,
      List<PrivateInfoContext> contexts) {
    try {
      FinishedModuleReplay.verify(method, scope, contexts);
      check(name, false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      check(name, true);
    }
  }

  private static void expectReplayRefusedContaining(String name,
      FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.FinishedMethod> scope,
      List<PrivateInfoContext> contexts, String fragment) {
    try {
      FinishedModuleReplay.verify(method, scope, contexts);
      check(name, false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      boolean matches = expected.getMessage() != null && expected.getMessage().contains(fragment);
      if (!matches) System.out.println("  refusal misses " + fragment + ": " + expected.getMessage());
      check(name, matches);
    }
  }

  private static int privateThunkTargetOperand(
      FinishedModuleReplay.FinishedMethod method) {
    List<FinishedModuleReplay.Op> code = method.code();
    for (int i = 0; i + 4 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.NewOp("ghcjvm.rts.Thunk"))
          && code.get(i + 4) instanceof FinishedModuleReplay.LdcIntOp) return i + 4;
    }
    throw new AssertionError("no private thunk allocation in " + method.name());
  }

  private static List<FinishedModuleReplay.FinishedMethod> replaceMethod(
      List<FinishedModuleReplay.FinishedMethod> scope, int index,
      FinishedModuleReplay.FinishedMethod replacement) {
    List<FinishedModuleReplay.FinishedMethod> out = new ArrayList<>(scope);
    out.set(index, replacement);
    return List.copyOf(out);
  }

  private static void privateThunkReplayGateChecks(
      Map<String, Object> envelope) throws Json.Refused {
    List<FinishedModuleReplay.FinishedMethod> scope = finishedMethods(envelope);
    List<PrivateInfoContext> contexts = privateInfoContexts(envelope);
    FinishedModuleReplay.FinishedMethod entry = scope.get(0);
    try {
      FinishedModuleReplay.verify(entry, scope, contexts);
      check("actual private allocation passes typed-context verifier", true);
    } catch (FinishedModuleReplay.FinishedRefused failure) {
      System.out.println("  actual typed-context verify refused: " + failure.getMessage());
      check("actual private allocation passes typed-context verifier", false);
    }
    try {
      FinishedModuleReplay.verify(entry, scope);
      check("actual private allocation refuses without typed context", false);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      check("actual private allocation refuses without typed context", true);
    }

    int targetOperand = privateThunkTargetOperand(entry);
    List<FinishedModuleReplay.Op> primaryTarget = new ArrayList<>(entry.code());
    primaryTarget.set(targetOperand, new FinishedModuleReplay.LdcIntOp(0));
    expectReplayRefused("private allocation cannot target the public primary Info",
        withCode(entry, primaryTarget), scope, contexts);

    FinishedModuleReplay.FinishedMethod resume1 = scope.get(1);
    List<FinishedModuleReplay.Op> currentTarget = new ArrayList<>(resume1.code());
    currentTarget.set(privateThunkTargetOperand(resume1), new FinishedModuleReplay.LdcIntOp(1));
    expectReplayRefused("private allocation cannot target its current Info",
        withCode(resume1, currentTarget), scope, contexts);

    FinishedModuleReplay.FinishedMethod resume2 = scope.get(2);
    List<FinishedModuleReplay.Op> backwardTarget = new ArrayList<>(resume2.code());
    backwardTarget.set(privateThunkTargetOperand(resume2), new FinishedModuleReplay.LdcIntOp(1));
    expectReplayRefused("private allocation cannot target a backward private Info",
        withCode(resume2, backwardTarget), scope, contexts);

    List<FinishedModuleReplay.MethodInfo> captured = new ArrayList<>(resume1.infos());
    FinishedModuleReplay.MethodInfo info = captured.get(0);
    captured.set(0, new FinishedModuleReplay.MethodInfo(info.index(), info.kind(), info.name(),
        info.formalArity(), info.incomingW(), info.incomingR(), info.savedW(), info.savedR(), true));
    expectReplayRefused("private target must remain a closed THUNK0 without captures",
        entry, replaceMethod(scope, 1, withInfos(resume1, captured)), contexts);

    List<FinishedModuleReplay.Op> wrongConstructor = new ArrayList<>(entry.code());
    int alloc = privateThunkTargetOperand(entry) - 4;
    wrongConstructor.set(alloc + 6,
        new FinishedModuleReplay.InvokeOp("invokespecial", "ghcjvm.rts.Thunk", "<init>",
            "(Ljava/lang/Object;)V"));
    expectReplayRefused("private allocation constructor descriptor is exact",
        withCode(entry, wrongConstructor), scope, contexts);

    List<FinishedModuleReplay.Op> wrongRoot = new ArrayList<>(entry.code());
    wrongRoot.set(alloc + 9, new FinishedModuleReplay.LoadOp("aload", 2));
    expectReplayRefused("private allocation immediately roots the allocated thunk",
        withCode(entry, wrongRoot), scope, contexts);

    List<FinishedModuleReplay.Op> wrongFrame = new ArrayList<>(entry.code());
    wrongFrame.set(alloc + 12,
        new FinishedModuleReplay.InvokeOp("invokestatic", "ghcjvm.rts.ApplyFrame", "word",
            "()Lghcjvm/rts/Info;"));
    expectReplayRefused("private allocation pushes the REF apply frame immediately",
        withCode(entry, wrongFrame), scope, contexts);

    List<FinishedModuleReplay.Op> insufficientReserve = new ArrayList<>(entry.code());
    insufficientReserve.set(3, new FinishedModuleReplay.LdcIntOp(3));
    expectReplayRefused("private allocation requires all four REF reserve slots",
        withCode(entry, insufficientReserve), scope, contexts);

    List<FinishedModuleReplay.Op> lateReserve = new ArrayList<>(entry.code());
    List<FinishedModuleReplay.Op> reservePrefix = new ArrayList<>(lateReserve.subList(1, 10));
    lateReserve.subList(1, 10).clear();
    lateReserve.add(19, new FinishedModuleReplay.LabelOp("after_con_root"));
    lateReserve.addAll(20, reservePrefix);
    expectReplayRefused("private allocation refuses reservation after earlier allocation",
        withCode(entry, lateReserve), scope, contexts);

    List<FinishedModuleReplay.Op> thirdFrame = new ArrayList<>(entry.code());
    List<FinishedModuleReplay.Op> duplicateWindow = new ArrayList<>(
        entry.code().subList(alloc, alloc + 14));
    duplicateWindow.set(4, new FinishedModuleReplay.LdcIntOp(2));
    thirdFrame.addAll(alloc + 14, duplicateWindow);
    expectReplayRefusedContaining(
        "private allocation refuses a third full THUNK REF frame under four-slot reserve",
        withCode(entry, thirdFrame), scope, contexts,
        "straight-line two-REF-frame reservation");

    List<FinishedModuleReplay.Op> backedge = new ArrayList<>(entry.code());
    backedge.add(10, new FinishedModuleReplay.GotoOp("b0"));
    expectReplayRefusedContaining("private allocation refuses a post-ready backedge",
        withCode(entry, backedge), scope, contexts,
        "straight-line two-REF-frame reservation");
  }

  /** Native cgrun005 private infos stay owner-bound and non-public. */
  private static void sourcePrivateInfoChecks(Path path) throws Exception {
    byte[] source = Files.readAllBytes(path);
    Map<String, Object> envelope = sourceEnvelope(source);
    check("private-info actual envelope bytes are pinned",
        sha256(source).equals("c3cf7cecd62dfb7700c5965e218de18d9965b86e769507a021752a3121a8ed54"));
    check("private-info fixture source hash is pinned",
        "19c9379d2a97451a1d04023a41365341444bfb9f362ab2361bdd310be271d401"
            .equals(envelope.get("source_sha256")));
    check("private-info fixture document hash is pinned",
        "01dc31e549c4740fd4206167ad89f9e165ea6e0feba4cdc19652180337d7145e"
            .equals(envelope.get("doc_sha256")));
    List<Object> contexts = Json.arr(envelope.get("private_infos"), "private_infos");
    check("cgrun005 envelope carries three private-info contexts", contexts.size() == 3);
    Map<String, Object> first = Json.obj(contexts.get(0), "private_infos[0]");
    Map<String, Object> firstOwner = Json.obj(first.get("owner"), "private_infos[0].owner");
    check("private-info owner is the public main_sat binding",
        "main_sat".equals(firstOwner.get("name")) && Integer.valueOf(0).equals(firstOwner.get("ord")));
    boolean exactContexts = contexts.size() == 3;
    List<List<Integer>> expectedPaths = List.of(
        List.of(1), List.of(1, 0, 1), List.of(1, 0, 1, 0, 1));
    List<Integer> expectedOrdinals = List.of(1, 3, 5);
    for (int n = 0; n < Math.min(contexts.size(), expectedPaths.size()); n++) {
      Map<String, Object> row = Json.obj(contexts.get(n), "private-info row");
      Map<String, Object> local = Json.obj(row.get("local"), "private-info local");
      exactContexts &= firstOwner.equals(row.get("owner"))
          && Integer.valueOf(n + 1).equals(row.get("label"))
          && Integer.valueOf(n + 1).equals(row.get("info_index"))
          && "main_sat".equals(local.get("name"))
          && expectedOrdinals.get(n).equals(local.get("ord"))
          && expectedPaths.get(n).equals(row.get("path"));
    }
    check("private-info rows pin owner, local ordinals, labels and lexical paths",
        contexts.size() == 3 && exactContexts);
    privateThunkReplayGateChecks(envelope);
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(source);
    String internal = ((String) envelope.get("owner"));
    byte[] classBytes = entries.get(internal + ".class");
    check("private-info consumer emits a class and public link",
        entries.containsKey(internal + ".class") && entries.containsKey(internal + ".link.json"));
    java.lang.classfile.ClassModel model = ClassFile.of().parse(classBytes);
    var verifier = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.of(List.of(), Map.of(model.thisClass().asSymbol(),
            model.superclass().orElseThrow().asSymbol()))
            .orElse(ClassHierarchyResolver.defaultResolver())));
    var errors = verifier.verify(model);
    if (!errors.isEmpty()) System.out.println("  private-info class verification: " + errors);
    check("private-info consumer class verifies", errors.isEmpty());
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() { super(ModuleEnvelopeMainCheck.class.getClassLoader()); }
      Class<?> define() { return defineClass(internal.replace('/', '.'), classBytes, 0, classBytes.length); }
    }
    Class<?> generated = new GeneratedLoader().define();
    Object instance = generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[Json.arr(envelope.get("imports"), "imports").size()],
            new Object[Json.arr(envelope.get("statics"), "statics").size()],
            new Info[Json.arr(Json.obj(envelope.get("manifest"), "manifest").get("constructors"),
                "manifest.constructors").size()]);
    var infoLookup = generated.getMethod("info", int.class);
    List<Object> staticRows = Json.arr(envelope.get("statics"), "statics");
    int ownerSlot = staticRows.indexOf(firstOwner);
    long ownerStaticRows = staticRows.stream().filter(firstOwner::equals).count();
    var staticsField = generated.getDeclaredField("statics");
    staticsField.setAccessible(true);
    Object[] staticCells = (Object[]) staticsField.get(instance);
    Info ownerInfo = (Info) infoLookup.invoke(instance, 0);
    check("private methods share one public owner static slot",
        ownerStaticRows == 1 && ownerSlot >= 0 && ownerSlot < staticCells.length
            && staticCells[ownerSlot] instanceof ghcjvm.rts.Thunk thunk
            && thunk.info == ownerInfo);
    List<Integer> privateLabels = new ArrayList<>();
    for (Object value : contexts) {
      Map<String, Object> context = Json.obj(value, "private-info row");
      int label = Json.num(context.get("label"), "private-info.label");
      Info info = (Info) infoLookup.invoke(instance, label);
      check("private-info label " + label + " is allocated as a thunk Info",
          info.kind == Abi.THUNK && info.label == label);
      privateLabels.add(label);
    }
    Map<String, Object> link = Json.obj(Json.parse(entries.get(internal + ".link.json")), "link");
    int ownerCafRows = 0;
    for (Object value : Json.arr(link.get("bindings"), "link.bindings")) {
      Map<String, Object> row = Json.obj(value, "public binding row");
      if ("caf".equals(row.get("kind"))
          && firstOwner.equals(row.get("id"))) {
        ownerCafRows++;
        check("public CAF row points to its owner entry, not a private info",
            Integer.valueOf(0).equals(row.get("label")));
      }
      check("private labels do not appear as public entry labels",
          row.get("label") == null || !privateLabels.contains(row.get("label")));
    }
    check("private infos do not create public CAF rows", ownerCafRows == 1);

    Map<String, Object> badPath = sourceEnvelope(source);
    Json.obj(Json.arr(badPath.get("private_infos"), "private_infos").get(0), "private row")
        .put("path", List.of(2));
    expectSourceEnvelopeRefused("private-info rejects non-binary path components", badPath);

    Map<String, Object> duplicate = sourceEnvelope(source);
    List<Object> duplicateRows = Json.arr(duplicate.get("private_infos"), "private_infos");
    duplicateRows.add(mutableJson(duplicateRows.get(0)));
    expectSourceEnvelopeRefused("private-info rejects duplicated local context", duplicate);

    Map<String, Object> foreignOwner = sourceEnvelope(source);
    Map<String, Object> foreignRow = Json.obj(
        Json.arr(foreignOwner.get("private_infos"), "private_infos").get(0), "private row");
    Json.obj(foreignRow.get("owner"), "private owner").put("unit", "foreign-unit");
    expectSourceEnvelopeRefused("private-info rejects foreign owner identity", foreignOwner);

    Map<String, Object> mismatch = sourceEnvelope(source);
    Json.obj(Json.arr(mismatch.get("private_infos"), "private_infos").get(0), "private row")
        .put("info_index", 17);
    expectSourceEnvelopeRefused("private-info rejects label/index disagreement", mismatch);

    Map<String, Object> unknownContextField = sourceEnvelope(source);
    Json.obj(Json.arr(unknownContextField.get("private_infos"), "private_infos").get(0),
        "private row").put("module", "Main");
    expectSourceEnvelopeRefused("private-info row rejects unrecognized identity fields",
        unknownContextField);

    Map<String, Object> badKind = sourceEnvelope(source);
    List<Object> badMethods = Json.arr(badKind.get("methods"), "methods");
    Map<String, Object> privateMethod = Json.obj(badMethods.get(1), "private method");
    Json.obj(Json.arr(privateMethod.get("infos"), "private infos").get(0), "private info")
        .put("kind", "function");
    expectSourceEnvelopeRefused("private-info method must retain THUNK0 runtime kind", badKind);

    Map<String, Object> missing = sourceEnvelope(source);
    Json.arr(missing.get("private_infos"), "private_infos").remove(1);
    expectSourceEnvelopeRefused("private-info refuses missing private allocation context", missing);

    Map<String, Object> interleaved = sourceEnvelope(source);
    List<Object> methodRows = Json.arr(interleaved.get("methods"), "methods");
    Object publicRow = methodRows.get(4);
    methodRows.remove(4);
    methodRows.add(2, publicRow);
    expectSourceEnvelopeRefused("private-info methods must remain contiguous after owner", interleaved);

    Map<String, Object> empty = sourceEnvelope(source);
    empty.put("private_infos", List.of());
    expectSourceEnvelopeRefused("empty private-info field must be omitted", empty);

    Map<String, Object> publicLeak = sourceEnvelope(source);
    Map<String, Object> publicManifest = Json.obj(publicLeak.get("manifest"), "manifest");
    List<Object> publicRows = Json.arr(publicManifest.get("bindings"), "bindings");
    Map<String, Object> ownerRow = null;
    for (Object row : publicRows) {
      Map<String, Object> binding = Json.obj(row, "binding row");
      if ("caf".equals(binding.get("kind"))
          && "main_sat".equals(Json.obj(binding.get("id"), "binding id").get("name"))) {
        ownerRow = Json.obj(mutableJson(binding), "owner row copy");
        break;
      }
    }
    if (ownerRow == null) {
      check("private-info public leak mutation has an owner manifest row", false);
    } else {
      ownerRow.put("label", 1);
      publicRows.add(ownerRow);
      expectSourceEnvelopeRefused("private-info label cannot be published as a second CAF row",
          publicLeak);
    }
  }

  private static String sha256(byte[] bytes) {
    try {
      return java.util.HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
    } catch (NoSuchAlgorithmException e) {
      throw new AssertionError("SHA-256 is required by the JDK", e);
    }
  }

  /** Original native cgrun constructor against the independent Linker key. */
  private static void sourceCafOwnerChecks(Path path) throws Exception {
    byte[] source = Files.readAllBytes(path);
    Map<String, Object> envelope = sourceEnvelope(source);
    check("CAF owner fixture original native document hash", envelope.get("doc_sha256").equals(
        "3c260d0dc1a50513cfedc06547a73762a7d77bff6d29eabfaa6119a49555055a"));
    check("CAF owner fixture original Haskell source hash", envelope.get("source_sha256").equals(
        "834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e"));
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(source);
    String binary = ((String) envelope.get("owner")).replace('/', '.');
    byte[] bytes = entries.get(binary.replace('.', '/') + ".class");
    class GeneratedLoader extends ClassLoader {
      GeneratedLoader() { super(ModuleEnvelopeMainCheck.class.getClassLoader()); }
      Class<?> define() { return defineClass(binary, bytes, 0, bytes.length); }
    }
    Class<?> cls = new GeneratedLoader().define();
    List<Object> statics = Json.arr(envelope.get("statics"), "statics");
    Object instance = cls.getConstructor(Info[].class, Object[].class, Info[].class).newInstance(
        new Info[Json.arr(envelope.get("imports"), "imports").size()], new Object[statics.size()], new Info[0]);
    var field = cls.getDeclaredField("statics"); field.setAccessible(true);
    Object[] cells = (Object[]) field.get(instance);
    var keyMethod = Linker.class.getDeclaredMethod("cafKey", String.class, String.class);
    keyMethod.setAccessible(true);
    Map<String, Object> manifest = Json.obj(envelope.get("manifest"), "manifest");
    int count = 0;
    int aliases = 0;
    for (Object value : Json.arr(manifest.get("bindings"), "bindings")) {
      Map<String, Object> row = Json.obj(value, "binding");
      if (!"caf".equals(row.get("kind"))) continue;
      Map<String, Object> id = Json.obj(row.get("id"), "binding.id");
      String expected = (String) keyMethod.invoke(null, envelope.get("module"), Json.render(id));
      int slot = statics.indexOf(id);
      Object resident = slot < 0 ? null : cells[slot];
      Info info = (Info) cls.getMethod("info", int.class).invoke(instance, row.get("label"));
      check("native CAF exact slot is independent Linker resident " + id.get("module"),
          resident instanceof ghcjvm.rts.Thunk thunk && thunk.info == info
              && CafRegistry.RUNTIME.get(expected) == resident);
      count++;
      if (":Main".equals(id.get("module"))) {
        aliases++;
        String wrong = (String) keyMethod.invoke(null, ":Main", Json.render(id));
        check("native :Main identity uses Main header owner without rewriting identity",
            expected.startsWith("Main.{") && expected.contains("\"module\":\":Main\"")
                && CafRegistry.RUNTIME.get(wrong) != resident);
      }
    }
    check("native owner proof covers both CAFs and the recorded :Main alias", count == 2 && aliases == 1);
  }

  /** Complete native case envelope with one row per source binding. */
  private static void sourceRefCaseEnvelopeChecks(Path path) throws Exception {
    byte[] source = Files.readAllBytes(path);
    Map<String, Object> envelope = sourceEnvelope(source);
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(source);
    check("native REF case executable emits class/link/entry", entries.size() == 3
        && entries.containsKey("hs/main/Main.class")
        && entries.containsKey("META-INF/ghcjvm/entry.json"));
    Map<String, Object> link = Json.obj(Json.parse(entries.get("hs/main/Main.link.json")), "link");
    List<Object> outputBindings = Json.arr(link.get("bindings"), "link.bindings");
    long functions = outputBindings.stream().filter(item ->
        item instanceof Map<?, ?> row && "function".equals(row.get("kind"))).count();
    check("native REF case keeps six function rows for twelve methods", functions == 6
        && Json.arr(envelope.get("methods"), "methods").size() == 12);
    boolean emptyResult = false;
    for (Object value : outputBindings) {
      Map<String, Object> row = Json.obj(value, "binding");
      Map<String, Object> id = Json.obj(row.get("id"), "id");
      if ("main2".equals(id.get("name")) && "Main".equals(id.get("module"))) {
        emptyResult = row.get("arity").equals(2)
            && Json.arr(row.get("arg_reps"), "arg_reps").equals(List.of("lifted"))
            && Json.arr(row.get("result_reps"), "result_reps").isEmpty();
      }
    }
    check("native REF entry retains logical arity and zero result reps", emptyResult);
    Map<String, Object> library = sourceEnvelope(source);
    library.remove("entry");
    library.remove("entry_label");
    Map<String, byte[]> helper = ModuleEnvelopeMain.buildEntries(Json.render(library).getBytes(StandardCharsets.UTF_8));
    check("native REF case library retains complete class without entry", helper.size() == 2
        && java.util.Arrays.equals(entries.get("hs/main/Main.class"), helper.get("hs/main/Main.class")));
    for (String field : List.of("label", "arity", "arg_reps", "result_reps")) {
      Map<String, Object> mutant = sourceEnvelope(source);
      Map<String, Object> row = refCaseBinding(mutant);
      row.put(field, switch (field) {
        case "label" -> 1; // The first resume cannot masquerade as its entry.
        case "arity" -> 0;
        case "arg_reps" -> List.of();
        default -> List.of("word"); // int results stay admitted (readerChild).
      });
      expectSourceEnvelopeRefused("native REF entry rejects forged " + field, mutant);
    }
    // The pinned producer also spells reference-bank arguments
    // unlifted (unboxed-but-heap carriers such as MVar#) and addr:
    // both stay recorded in link metadata in a zero-incomingW row
    // at the same count. These positives pin metadata admission
    // only; runtime publication is a separate installed-program
    // acceptance.
    for (String carrier : List.of("unlifted", "addr")) {
      Map<String, Object> admitted = sourceEnvelope(source);
      refCaseBinding(admitted).put("arg_reps", List.of(carrier));
      Map<String, byte[]> admittedEntries = null;
      try {
        admittedEntries = ModuleEnvelopeMain.buildEntries(
            Json.render(admitted).getBytes(StandardCharsets.UTF_8));
      } catch (FinishedModuleReplay.FinishedRefused refused) {
        admittedEntries = null;
      }
      check("native REF link metadata records the " + carrier + " reference carrier",
          admittedEntries != null && admittedEntries.containsKey("hs/main/Main.class"));
    }
    // Word/int ride the word bank, a wrong count breaks the
    // incomingR contract, and void never survives erasure: all stay
    // refused in a zero-incomingW row. The result rides its own
    // lane, so a zero-incomingW entry may still return the
    // word-bank int the producer records (readerChild's Int#).
    Map<String, Object> intResult = sourceEnvelope(source);
    refCaseBinding(intResult).put("result_reps", List.of("int"));
    Map<String, byte[]> intEntries = null;
    try {
      intEntries = ModuleEnvelopeMain.buildEntries(
          Json.render(intResult).getBytes(StandardCharsets.UTF_8));
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      intEntries = null;
    }
    check("native REF link metadata records the word-bank int result",
        intEntries != null && intEntries.containsKey("hs/main/Main.class"));
    // Word/int args stay refused in a zero-incomingW row.
    for (Map.Entry<String, Object> forged : List.of(
        Map.entry("word rep", (Object) List.of("word")),
        Map.entry("wrong reference count", (Object) List.of("lifted", "lifted")),
        Map.entry("un-erased void", (Object) List.of("void")))) {
      Map<String, Object> mutant = sourceEnvelope(source);
      refCaseBinding(mutant).put("arg_reps", forged.getValue());
      expectSourceEnvelopeRefused(
          "native REF entry rejects " + forged.getKey(), mutant);
    }
    Map<String, Object> missingResult = sourceEnvelope(source);
    refCaseBinding(missingResult).remove("result_reps");
    expectSourceEnvelopeRefused("native REF entry requires known result contract", missingResult);
    Map<String, Object> duplicate = sourceEnvelope(source);
    Map<String, Object> manifest = Json.obj(duplicate.get("manifest"), "manifest");
    Json.arr(manifest.get("bindings"), "bindings").add(refCaseBinding(duplicate));
    expectSourceEnvelopeRefused("native REF duplicate source row refuses", duplicate);
    Map<String, Object> missing = sourceEnvelope(source);
    Map<String, Object> missingManifest = Json.obj(missing.get("manifest"), "manifest");
    Json.arr(missingManifest.get("bindings"), "bindings").remove(refCaseBinding(missing));
    expectSourceEnvelopeRefused("native REF missing entry row refuses", missing);
    Map<String, Object> foreign = sourceEnvelope(source);
    Json.obj(refCaseBinding(foreign).get("id"), "id").put("name", "foreign");
    expectSourceEnvelopeRefused("native REF foreign source row refuses", foreign);
    Map<String, Object> droppedResume = sourceEnvelope(source);
    Json.arr(droppedResume.get("methods"), "methods").remove(3);
    expectSourceEnvelopeRefused("native REF omitted resume refuses at mechanical join", droppedResume);
    Map<String, Object> extraResume = sourceEnvelope(source);
    List<Object> methods = Json.arr(extraResume.get("methods"), "methods");
    methods.add(3, methods.get(3));
    expectSourceEnvelopeRefused("native REF extra resume refuses at mechanical join", extraResume);
  }

  /**
   * Parked private-function ownership: the exact parked envelope plus
   * the source-proven sat row admits the single $wprog entry (the
   * private action method leaves row ownership), while every forged
   * aspect refuses. The row values mirror the native derivation
   * exactly; source identity itself is pinned natively.
   */
  private static void sourceParkedPrivateChecks(Path path) throws Exception {
    byte[] source = Files.readAllBytes(path);
    Map<String, Object> envelope = sourceEnvelope(source);
    // The scheduling-spine scopes route every parked suspension
    // group past the generic REF lane: the private sat-action row
    // owns $wprog's contract while the spine scopes own the frame
    // geometry, and the pipeline emits. Pin the exact handoff: the
    // three parked entries keep their source-placed labels.
    try {
      Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(
          Json.render(envelope).getBytes(StandardCharsets.UTF_8));
      Map<String, Object> link = Json.obj(
          Json.parse(entries.get("hs/main/Main.link.json")), "link");
      boolean awaitEntry = false;
      boolean readerEntry = false;
      boolean wprogEntry = false;
      for (Object value : Json.arr(link.get("bindings"), "link.bindings")) {
        Map<String, Object> row = Json.obj(value, "binding");
        if (!"function".equals(row.get("kind"))) continue;
        String name = Json.str(Json.obj(row.get("id"), "id").get("name"), "id.name");
        if ("awaitPark".equals(name)) awaitEntry = row.get("label").equals(0);
        if ("readerChild".equals(name)) readerEntry = row.get("label").equals(5);
        if ("$wprog".equals(name)) wprogEntry = row.get("label").equals(11);
      }
      check("parked awaitPark link row keeps its entry label", awaitEntry);
      check("parked readerChild link row keeps its entry label", readerEntry);
      check("parked $wprog link row keeps its entry label", wprogEntry);
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      check("parked envelope builds through the scheduling spine (got: "
          + refused.getMessage() + ")", false);
    }
    // Without the private row the sat action is still owned, now by
    // its spine-private exclusion; the envelope keeps building with
    // the same entry label. Without the scopes the groups fall back
    // to the generic REF lane and refuse: the scopes carry the
    // scheduling route, never the row alone.
    try {
      Map<String, Object> noRow = sourceEnvelope(source);
      noRow.remove("local_function_infos");
      Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(
          Json.render(noRow).getBytes(StandardCharsets.UTF_8));
      Map<String, Object> link = Json.obj(
          Json.parse(entries.get("hs/main/Main.link.json")), "link");
      boolean wprogEntry = false;
      for (Object value : Json.arr(link.get("bindings"), "link.bindings")) {
        Map<String, Object> row = Json.obj(value, "binding");
        if ("function".equals(row.get("kind"))
            && "$wprog".equals(Json.obj(row.get("id"), "id").get("name"))) {
          wprogEntry = row.get("label").equals(11);
        }
      }
      check("parked $wprog builds without the private row via spine privacy", wprogEntry);
    } catch (FinishedModuleReplay.FinishedRefused refused) {
      check("parked $wprog builds without the private row via spine privacy (got: "
          + refused.getMessage() + ")", false);
    }
    Map<String, Object> noScopes = sourceEnvelope(source);
    noScopes.remove("spine_scopes");
    expectSourceEnvelopeRefused("parked envelope without scopes refuses the generic lane", noScopes);
    Map<String, Object> base = sourceEnvelope(source);
    Map<String, Object> row = parkedPrivateRow(base);
    row.put("label", 19);
    row.put("info_index", 19);
    expectSourceEnvelopeRefused("parked private row rejects a wrong placement", base);
    Map<String, Object> owner = sourceEnvelope(source);
    Json.obj(parkedPrivateRow(owner).get("owner"), "owner").put("name", "prog");
    expectSourceEnvelopeRefused("parked private row rejects a wrong owner", owner);
    Map<String, Object> formal = sourceEnvelope(source);
    parkedPrivateRow(formal).put("formal_reps", List.of("lifted"));
    expectSourceEnvelopeRefused("parked private row rejects a lifted formal", formal);
    Map<String, Object> result = sourceEnvelope(source);
    parkedPrivateRow(result).put("result_reps", List.of("lifted"));
    expectSourceEnvelopeRefused("parked private row rejects a lifted result", result);
    Map<String, Object> capture = sourceEnvelope(source);
    Json.obj(Json.arr(parkedPrivateRow(capture).get("physical_captures"),
        "physical_captures").get(0), "capture").put("rep", "int");
    expectSourceEnvelopeRefused("parked private row rejects a word capture", capture);
    Map<String, Object> banks = sourceEnvelope(source);
    parkedPrivateRow(banks).put("incoming_r", 2);
    expectSourceEnvelopeRefused("parked private row rejects wrong banks", banks);
    Map<String, Object> journey = sourceEnvelope(source);
    parkedPrivateRow(journey).put("path", List.of());
    expectSourceEnvelopeRefused("parked private row rejects an empty path", journey);
  }

  private static Map<String, Object> parkedPrivateRow(Map<String, Object> envelope) throws Json.Refused {
    List<Object> rows = Json.arr(envelope.get("local_function_infos"), "local_function_infos");
    if (rows.size() != 1) throw new AssertionError("parked envelope lacks exactly one private-function row");
    return Json.obj(rows.get(0), "private row");
  }

  private static Map<String, Object> refCaseBinding(Map<String, Object> envelope) throws Json.Refused {
    Map<String, Object> manifest = Json.obj(envelope.get("manifest"), "manifest");
    for (Object value : Json.arr(manifest.get("bindings"), "bindings")) {
      Map<String, Object> row = Json.obj(value, "binding");
      Map<String, Object> id = Json.obj(row.get("id"), "id");
      if ("main2".equals(id.get("name")) && "Main".equals(id.get("module"))) return row;
    }
    throw new AssertionError("native REF fixture lacks Main.main2");
  }

  /** Exercises closure-role admission against exact native producer output. */
  private static void sourceClosureEnvelopeChecks(Path path) throws Exception {
    byte[] source = Files.readAllBytes(path);
    Map<String, Object> executable = sourceEnvelope(source);
    Map<String, Object> manifest = Json.obj(executable.get("manifest"), "manifest");
    List<Object> statics = Json.arr(manifest.get("statics"), "manifest.statics");
    int closures = 0;
    for (Object value : statics) {
      Map<String, Object> row = Json.obj(value, "manifest static");
      if ("closure".equals(row.get("kind"))) closures++;
    }
    check("native envelope has exactly three closure statics", closures == 3);
    Map<String, byte[]> executableEntries = ModuleEnvelopeMain.buildEntries(source);
    check("native closure executable envelope builds all three entries",
        executableEntries.size() == 3
            && executableEntries.containsKey("hs/main/Main.class")
            && executableEntries.containsKey("hs/main/Main.link.json")
            && executableEntries.containsKey("META-INF/ghcjvm/entry.json"));

    Map<String, Object> library = sourceEnvelope(source);
    library.remove("entry");
    library.remove("entry_label");
    Map<String, byte[]> libraryEntries = ModuleEnvelopeMain.buildEntries(
        Json.render(library).getBytes(StandardCharsets.UTF_8));
    check("native closure entryless envelope builds class and link only",
        libraryEntries.size() == 2
            && libraryEntries.containsKey("hs/main/Main.class")
            && libraryEntries.containsKey("hs/main/Main.link.json")
            && !libraryEntries.containsKey("META-INF/ghcjvm/entry.json"));

    int closureIndex = firstClosureStatic(sourceEnvelope(source));
    check("native envelope has a closure row to mutate", closureIndex >= 0);
    if (closureIndex < 0) return;

    Map<String, Object> wrongEntity = sourceEnvelope(source);
    changeClosureIdentity(wrongEntity, closureIndex, "entity", "constructor", true);
    expectSourceEnvelopeRefused("closure static rejects a non-binding entity", wrongEntity);

    Map<String, Object> wrongNamespace = sourceEnvelope(source);
    changeClosureIdentity(wrongNamespace, closureIndex, "ns", "d", true);
    expectSourceEnvelopeRefused("closure static rejects a non-value namespace", wrongNamespace);

    Map<String, Object> badOrdinal = sourceEnvelope(source);
    changeClosureIdentity(badOrdinal, closureIndex, "ord", 7, false);
    expectSourceEnvelopeRefused("closure static ordinal must match its raw table identity",
        badOrdinal);

    Map<String, Object> unknownKind = sourceEnvelope(source);
    Map<String, Object> unknownManifest = Json.obj(unknownKind.get("manifest"), "manifest");
    Map<String, Object> unknownRow = Json.obj(
        Json.arr(unknownManifest.get("statics"), "manifest.statics").get(closureIndex),
        "manifest static");
    unknownRow.put("kind", "future-callable");
    expectSourceEnvelopeRefused("closure static kind remains closed", unknownKind);

    Map<String, Object> recordMismatch = sourceEnvelope(source);
    changeClosureIdentity(recordMismatch, closureIndex, "name", "$fDifferent", false);
    expectSourceEnvelopeRefused("closure static identity must match its raw table record",
        recordMismatch);
  }

  /** Finds the single declared info of captured body {@code b<label>}. */
  private static Map<String, Object> capturedBodyInfo(
      Map<String, Object> envelope, int label) throws Json.Refused {
    for (Object value : Json.arr(envelope.get("methods"), "methods")) {
      Map<String, Object> method = Json.obj(value, "methods[]");
      if (("b" + label).equals(method.get("name"))) {
        List<Object> infos = Json.arr(method.get("infos"), "methods[].infos");
        if (infos.size() == 1
            && Json.num(Json.obj(infos.get(0), "methods[].infos[]").get("index"),
                "captured info.index") == label) {
          return Json.obj(infos.get(0), "methods[].infos[]");
        }
      }
    }
    throw new AssertionError("captured-thunk fixture lacks method b" + label);
  }

  /**
   * Captured-thunk regression over the real native-produced Main
   * envelope: the eight ({@code $wmain}, label) pairs must validate
   * through the SAME production entrypoint the mechanical emission
   * uses ({@code ModuleEnvelopeMain.buildEntries}), and synthetic
   * in-memory mutations of a parsed copy must each refuse.
   */
  private static void sourceCapturedThunkChecks(Path path) throws Exception {
    byte[] source = Files.readAllBytes(path);
    Map<String, Object> envelope = sourceEnvelope(source);
    List<Object> pairs =
        Json.arr(envelope.get("captured_thunk_infos"), "captured_thunk_infos");
    check("captured-thunk envelope carries eight native pairs", pairs.size() == 8);
    List<Integer> labels = new ArrayList<>();
    boolean exact = pairs.size() == 8;
    for (Object value : pairs) {
      Map<String, Object> row = Json.obj(value, "captured_thunk_infos[]");
      Map<String, Object> owner =
          Json.obj(row.get("owner"), "captured_thunk_infos[].owner");
      exact &= "binding".equals(owner.get("entity")) && "main".equals(owner.get("unit"))
          && "Main".equals(owner.get("module")) && "$wmain".equals(owner.get("name"))
          && "v".equals(owner.get("ns"));
      labels.add(Json.num(row.get("label"), "captured_thunk_infos[].label"));
    }
    check("captured-thunk pairs pin the native $wmain owner and labels",
        exact && labels.equals(List.of(25, 26, 28, 29, 31, 32, 34, 35)));
    Map<String, byte[]> entries;
    try {
      entries = ModuleEnvelopeMain.buildEntries(source);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      System.out.println("  captured-thunk envelope build refused: " + e.getMessage());
      check("captured-thunk envelope builds through the production entrypoint", false);
      return;
    }
    check("captured-thunk envelope builds through the production entrypoint", true);
    check("captured-thunk executable emits class, link and entry",
        entries.size() == 3
            && entries.containsKey("hs/main/Main.class")
            && entries.containsKey("hs/main/Main.link.json")
            && entries.containsKey(ModuleEnvelopeMain.ENTRY_RESOURCE));
    boolean geometry = true;
    for (int label : labels) {
      Map<String, Object> info = capturedBodyInfo(envelope, label);
      geometry &= "thunk".equals(info.get("kind"))
          && Integer.valueOf(1).equals(info.get("formal_arity"))
          && Integer.valueOf(1).equals(info.get("incoming_w"))
          && Integer.valueOf(0).equals(info.get("incoming_r"))
          && Integer.valueOf(1).equals(info.get("saved_w"))
          && Integer.valueOf(0).equals(info.get("saved_r"))
          && Boolean.TRUE.equals(info.get("capture_words_full_width"));
    }
    check("captured-thunk labels resolve to capture-geometry thunk bodies", geometry);

    Map<String, Object> missing = sourceEnvelope(source);
    Json.arr(missing.get("captured_thunk_infos"), "captured_thunk_infos").remove(0);
    expectSourceEnvelopeRefused(
        "captured-thunk refuses a missing pair for one captured body", missing);

    Map<String, Object> duplicate = sourceEnvelope(source);
    List<Object> duplicateRows =
        Json.arr(duplicate.get("captured_thunk_infos"), "captured_thunk_infos");
    duplicateRows.add(mutableJson(duplicateRows.get(0)));
    expectSourceEnvelopeRefused(
        "captured-thunk refuses a duplicate owner and label pair", duplicate);

    Map<String, Object> foreign = sourceEnvelope(source);
    Json.obj(Json.obj(Json.arr(foreign.get("captured_thunk_infos"),
        "captured_thunk_infos").get(0), "captured-thunk row").get("owner"),
        "captured-thunk owner").put("name", "foreign");
    expectSourceEnvelopeRefused("captured-thunk refuses a foreign owner", foreign);

    Map<String, Object> unrecorded = sourceEnvelope(source);
    Json.obj(Json.arr(unrecorded.get("captured_thunk_infos"),
        "captured_thunk_infos").get(0), "captured-thunk row").put("label", 99);
    expectSourceEnvelopeRefused("captured-thunk refuses an unrecorded label", unrecorded);

    Map<String, Object> returnPoint = sourceEnvelope(source);
    Json.obj(Json.arr(returnPoint.get("captured_thunk_infos"),
        "captured_thunk_infos").get(0), "captured-thunk row").put("label", 27);
    expectSourceEnvelopeRefused(
        "captured-thunk refuses a return-point label as captured", returnPoint);

    Map<String, Object> function = sourceEnvelope(source);
    Json.obj(Json.arr(function.get("captured_thunk_infos"),
        "captured_thunk_infos").get(0), "captured-thunk row").put("label", 20);
    expectSourceEnvelopeRefused(
        "captured-thunk refuses a function label as captured", function);

    Map<String, Object> narrow = sourceEnvelope(source);
    capturedBodyInfo(narrow, 25).put("capture_words_full_width", false);
    expectSourceEnvelopeRefused(
        "captured-thunk refuses non-full-width capture geometry", narrow);

    Map<String, Object> arity = sourceEnvelope(source);
    capturedBodyInfo(arity, 25).put("formal_arity", 0);
    expectSourceEnvelopeRefused("captured-thunk refuses wrong capture arity", arity);

    Map<String, Object> absent = sourceEnvelope(source);
    absent.remove("captured_thunk_infos");
    expectSourceEnvelopeRefused(
        "captured-thunk field absence refuses on the Main envelope", absent);
  }

  /** Finds the single group row owned by the named binding, or fails. */
  private static Map<String, Object> groupRow(
      Map<String, Object> envelope, String ownerName) throws Json.Refused {
    for (Object value : Json.arr(envelope.get("main_group_infos"), "main_group_infos")) {
      Map<String, Object> row = Json.obj(value, "main_group_infos[]");
      if (ownerName.equals(Json.obj(row.get("owner"), "owner").get("name"))) {
        return row;
      }
    }
    throw new AssertionError("sat-group fixture lacks group owner " + ownerName);
  }

  /** Renders every listed group owner of one envelope as canonical JSON. */
  private static List<String> groupOwners(Map<String, Object> envelope) throws Json.Refused {
    List<String> owners = new ArrayList<>();
    for (Object value : Json.arr(envelope.get("main_group_infos"), "main_group_infos")) {
      Map<String, Object> row = Json.obj(value, "main_group_infos[]");
      try {
        owners.add(Json.render(row.get("owner")));
      } catch (IllegalArgumentException e) {
        throw new IllegalStateException("group owner is not canonical JSON");
      }
    }
    return owners;
  }

  /** Renders every emitted function-row id of one link manifest. */
  private static List<String> emittedFunctionIds(byte[] linkBytes) throws Json.Refused {
    List<String> ids = new ArrayList<>();
    Map<String, Object> link = Json.obj(Json.parse(linkBytes), "link");
    for (Object value : Json.arr(link.get("bindings"), "bindings")) {
      Map<String, Object> row = Json.obj(value, "bindings[]");
      if ("function".equals(row.get("kind"))) {
        try {
          ids.add(Json.render(row.get("id")));
        } catch (IllegalArgumentException e) {
          throw new IllegalStateException("link row id is not canonical JSON");
        }
      }
    }
    return ids;
  }

  /** Returns the module.name strings in the refs of the named binding row. */
  private static Set<String> emittedBindingRefNames(byte[] linkBytes, String bindingName)
      throws Json.Refused {
    Map<String, Object> link = Json.obj(Json.parse(linkBytes), "link");
    for (Object value : Json.arr(link.get("bindings"), "bindings")) {
      Map<String, Object> row = Json.obj(value, "bindings[]");
      Map<String, Object> id = Json.obj(row.get("id"), "binding.id");
      if (bindingName.equals(id.get("name"))) {
        Set<String> names = new java.util.LinkedHashSet<>();
        for (Object refObj : Json.arr(row.get("refs"), "binding.refs")) {
          Map<String, Object> ref = Json.obj(refObj, "binding.refs[]");
          names.add(ref.get("module") + "." + ref.get("name"));
        }
        return names;
      }
    }
    return Set.of();
  }

  /**
   * Sat-group regression over the real Phase 1B block envelopes: the
   * entryless Helper (CatchStmEntry, 48 methods, 13 group rows with the
   * sat pairs [3,4]/[4], [17,18]/[18] and [26..30]/[27,28]) plus the
   * executable Main (42 methods, 14 groups incl. the interleaved
   * {@code $wmain} order and the nullary-terminal {@code main1}/b38
   * resume), built through the SAME multi-envelope production
   * entrypoint the mechanical emission uses
   * ({@code ModuleEnvelopeMain.buildEntries(List)}), with synthetic
   * in-memory mutations of parsed copies for the negatives (the files
   * are only ever read).
   */
  private static void sourceSatGroupChecks(Path helperPath, Path mainPath) throws Exception {
    byte[] helperBytes = Files.readAllBytes(helperPath);
    byte[] mainBytes = Files.readAllBytes(mainPath);
    String helperName = helperPath.getFileName().toString();
    String mainName = mainPath.getFileName().toString();
    Map<String, Object> helper = sourceEnvelope(helperBytes);
    Map<String, Object> main = sourceEnvelope(mainBytes);
    check("sat-group " + helperName + " carries 48 methods and 13 group rows",
        Json.arr(helper.get("methods"), "methods").size() == 48
            && Json.arr(helper.get("main_group_infos"), "main_group_infos").size() == 13);
    check("sat-group " + mainName + " carries 42 methods and 14 group rows",
        Json.arr(main.get("methods"), "methods").size() == 42
            && Json.arr(main.get("main_group_infos"), "main_group_infos").size() == 14);
    check("sat-group " + helperName + " is the entryless library half",
        !helper.containsKey("entry") && !helper.containsKey("entry_label"));
    Map<String, Object> mainEntry = Json.obj(main.get("entry"), "entry");
    check("sat-group " + mainName + " carries the :Main.main entry at label 41",
        "Main".equals(Json.str(mainEntry.get("declaring_module"), "declaring_module"))
            && Json.num(main.get("entry_label"), "entry_label") == 41);
    Map<String, byte[]> entries;
    try {
      entries = ModuleEnvelopeMain.buildEntries(List.of(helperBytes, mainBytes));
    } catch (FinishedModuleReplay.FinishedRefused e) {
      System.out.println("  sat-group envelope build refused: " + e.getMessage());
      check("sat-group envelopes build through the production multi-envelope entrypoint",
          false);
      return;
    }
    check("sat-group envelopes build through the production multi-envelope entrypoint", true);
    check("sat-group emission holds both classes, both link manifests and the entry record",
        entries.keySet().equals(Set.of(
            "hs/main/CatchStmEntry.class", "hs/main/CatchStmEntry.link.json",
            "hs/main/Main.class", "hs/main/Main.link.json",
            ModuleEnvelopeMain.ENTRY_RESOURCE)));
    if (!entries.keySet().equals(Set.of(
        "hs/main/CatchStmEntry.class", "hs/main/CatchStmEntry.link.json",
        "hs/main/Main.class", "hs/main/Main.link.json",
        ModuleEnvelopeMain.ENTRY_RESOURCE))) {
      return;
    }
    // The Helper sat pairs: every sat-listed label resolves to a
    // <owner>_sat FUNCTION with refs-only formal 1|2 geometry.
    List<Integer> satLabels = new ArrayList<>();
    boolean satGeometry = true;
    for (Object value : Json.arr(helper.get("main_group_infos"), "main_group_infos")) {
      Map<String, Object> row = Json.obj(value, "main_group_infos[]");
      Map<String, Object> owner = Json.obj(row.get("owner"), "owner");
      List<Object> sats = row.containsKey("sat_labels")
          ? Json.arr(row.get("sat_labels"), "sat_labels") : List.of();
      for (Object sat : sats) {
        int label = Json.num(sat, "sat label");
        satLabels.add(label);
        Map<String, Object> info = capturedBodyInfo(helper, label);
        int formal = Json.num(info.get("formal_arity"), "sat formal_arity");
        satGeometry &= "function".equals(info.get("kind"))
            && (owner.get("name") + "_sat").equals(info.get("name"))
            && (formal == 1 || formal == 2)
            && Json.num(info.get("incoming_w"), "sat incoming_w") == 0
            && Json.num(info.get("incoming_r"), "sat incoming_r") == formal
            && Json.num(info.get("saved_w"), "sat saved_w") == 0
            && Json.num(info.get("saved_r"), "sat saved_r") == 0
            && Boolean.FALSE.equals(info.get("capture_words_full_width"));
      }
    }
    check("sat-group " + helperName + " pins the four sat labels [4, 18, 27, 28]",
        satLabels.equals(List.of(4, 18, 27, 28)) && satGeometry);
    // The Main $wmain row rides interleaved with its captured labels
    // cross-checked, never sat-listed; main1 closes on the
    // nullary-terminal b38 resume profile (1,0,0,0,0).
    Map<String, Object> wmain = groupRow(main, "$wmain");
    check("sat-group " + mainName + " keeps the interleaved $wmain order without sat labels",
        List.of(20, 21, 22, 23, 24, 27, 25, 26, 30, 28, 29, 33, 31, 32, 36, 34, 35)
            .equals(wmain.get("labels"))
            && !wmain.containsKey("sat_labels"));
    Map<String, Object> main1 = groupRow(main, "main1");
    Map<String, Object> resume38 = capturedBodyInfo(main, 38);
    check("sat-group " + mainName + " keeps the nullary-terminal resume b38 profile (1,0,0,0,0)",
        List.of(37, 38).equals(main1.get("labels"))
            && "return-point".equals(resume38.get("kind"))
            && Integer.valueOf(1).equals(resume38.get("formal_arity"))
            && Integer.valueOf(0).equals(resume38.get("incoming_w"))
            && Integer.valueOf(0).equals(resume38.get("incoming_r"))
            && Integer.valueOf(0).equals(resume38.get("saved_w"))
            && Integer.valueOf(0).equals(resume38.get("saved_r")));
    int mainSats = 0;
    for (Object value : Json.arr(main.get("main_group_infos"), "main_group_infos")) {
      Map<String, Object> row = Json.obj(value, "main_group_infos[]");
      if (row.containsKey("sat_labels")) {
        mainSats += Json.arr(row.get("sat_labels"), "sat_labels").size();
      }
    }
    check("sat-group " + mainName + " lists no sat labels (captured rows ride captured_thunk_infos)",
        mainSats == 0);
    // Group resolution through the production output: every listed
    // owner is admitted as an emitted function row of its module.
    List<String> helperFunctions =
        emittedFunctionIds(entries.get("hs/main/CatchStmEntry.link.json"));
    check("sat-group " + helperName + " admits every listed owner as an emitted function row",
        helperFunctions.containsAll(groupOwners(helper)));
    List<String> mainFunctions = emittedFunctionIds(entries.get("hs/main/Main.link.json"));
    check("sat-group " + mainName + " admits every listed owner as an emitted function row",
        mainFunctions.containsAll(groupOwners(main)));
    Map<String, Object> record = Json.obj(
        Json.parse(entries.get(ModuleEnvelopeMain.ENTRY_RESOURCE)), "entry.json");
    check("sat-group entry record carries the Main :Main.main root",
        "Main".equals(Json.str(record.get("declaring_module"), "declaring_module"))
            && ":Main".equals(Json.obj(record.get("entry"), "entry").get("module")));
    byte[] mainLink = entries.get("hs/main/Main.link.json");
    byte[] helperLink = entries.get("hs/main/CatchStmEntry.link.json");
    check("sat-group Main.link.json preserves reachability from main1 through $wmain and $wrun*",
        emittedBindingRefNames(mainLink, "main1").contains("Main.$wmain")
            && emittedBindingRefNames(mainLink, "$wmain").containsAll(List.of(
                "Main.$wrunSuccess", "Main.$wrunDiscards", "Main.$wrunWrites", "Main.$wrunBypass",
                "Main.main5", "GHC.Internal.IO.Handle.Text.hPutStr2", "GHC.Internal.IO.Handle.FD.stdout"))
            && emittedBindingRefNames(mainLink, "$wrunSuccess")
                .contains("CatchStmEntry.$wentrySuccess"));
    check("sat-group CatchStmEntry.link.json preserves sat and CAF body reachability refs",
        emittedBindingRefNames(helperLink, "successProtected")
                .containsAll(List.of("CatchStmEntry.bomb", "CatchStmEntry.$wsuccessBody"))
            && emittedBindingRefNames(helperLink, "$wsuccessBody").contains("CatchStmEntry.lvl")
            && emittedBindingRefNames(helperLink, "discardProtected")
                .containsAll(List.of("CatchStmEntry.discardHandler", "CatchStmEntry.discardBody"))
            && emittedBindingRefNames(helperLink, "discardBody")
                .containsAll(List.of("CatchStmEntry.lvl3", "CatchStmEntry.lvl4"))
            && emittedBindingRefNames(helperLink, "writeProtected")
                .containsAll(List.of(
                    "CatchStmEntry.$wwriteHandler", "CatchStmEntry.discardBody"))
            && emittedBindingRefNames(helperLink, "$wwriteHandler").contains("CatchStmEntry.lvl")
            && emittedBindingRefNames(helperLink, "lvl3").contains("CatchStmEntry.lvl2"));

    Map<String, Object> arityForge = sourceEnvelope(helperBytes);
    capturedBodyInfo(arityForge, 4).put("formal_arity", 3);
    expectSourceEnvelopeRefusedContaining(
        "sat-group " + helperName + " refuses sat arity forgery (formal 3)",
        arityForge, "not a sat FUNCTION method");

    Map<String, Object> incomingForge = sourceEnvelope(helperBytes);
    capturedBodyInfo(incomingForge, 4).put("incoming_w", 1);
    expectSourceEnvelopeRefusedContaining(
        "sat-group " + helperName + " refuses sat incoming-words forgery",
        incomingForge, "not a sat FUNCTION method");

    Map<String, Object> nameForge = sourceEnvelope(helperBytes);
    capturedBodyInfo(nameForge, 4).put("name", "successProtected");
    expectSourceEnvelopeRefusedContaining(
        "sat-group " + helperName + " refuses sat name without the _sat suffix",
        nameForge, "not a sat FUNCTION method");

    Map<String, Object> entrySat = sourceEnvelope(helperBytes);
    Json.obj(Json.arr(entrySat.get("main_group_infos"), "main_group_infos").get(0),
        "main_group_infos[0]").put("sat_labels", List.of(3));
    expectSourceEnvelopeRefusedContaining(
        "sat-group " + helperName + " refuses a sat label naming the entry label",
        entrySat, "sat_labels");

    Map<String, Object> duplicate = sourceEnvelope(helperBytes);
    List<Object> duplicateRows =
        Json.arr(duplicate.get("main_group_infos"), "main_group_infos");
    duplicateRows.add(mutableJson(duplicateRows.get(0)));
    expectSourceEnvelopeRefusedContaining(
        "sat-group " + helperName + " refuses a duplicate group owner row",
        duplicate, "duplicates a main-group owner");

    // The forged resume keeps every other bank of b29 and only lifts
    // the formal arity to 5: it breaks the resume equation without
    // ever taking the legitimate nullary-terminal (1,0W0R,0W0R) shape
    // that main1/b38 proves, so the refusal must stand.
    Map<String, Object> resumeForge = sourceEnvelope(helperBytes);
    capturedBodyInfo(resumeForge, 29).put("formal_arity", 5);
    expectSourceEnvelopeRefusedContaining(
        "sat-group " + helperName + " refuses a forged resume formal arity",
        resumeForge, "resume geometry disagrees");

    Map<String, Object> absent = sourceEnvelope(helperBytes);
    absent.remove("main_group_infos");
    expectSourceEnvelopeRefused(
        "sat-group " + helperName + " refuses without main_group_infos (old multiple-entry refusal)",
        absent);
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
    check("usage without jar is exit 2",
        ModuleEnvelopeMain.run(new String[] {
            "--envelope", envelopeFile.toString()}) == 2);
    check("dangling envelope value is exit 2",
        ModuleEnvelopeMain.run(new String[] {
            "--jar", jar.toString(), "--envelope"}) == 2);
    check("dangling jar value is exit 2",
        ModuleEnvelopeMain.run(new String[] {"--jar"}) == 2);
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
    if (args.length == 2 && args[0].equals("--native-private-info-envelope")) {
      sourcePrivateInfoChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native private-info checks failed");
      }
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " native private-info checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--native-ref-case-envelope")) {
      sourceRefCaseEnvelopeChecks(Path.of(args[1]));
      if (failures != 0) throw new AssertionError(failures + " of " + checks + " native REF case envelope checks failed");
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " native REF case checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--parked-private-function-envelope")) {
      sourceParkedPrivateChecks(Path.of(args[1]));
      if (failures != 0) throw new AssertionError(failures + " of " + checks + " parked private-function checks failed");
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " parked private-function checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--caf-owner-envelope")) {
      sourceCafOwnerChecks(Path.of(args[1]));
      if (failures != 0) throw new AssertionError(failures + " of " + checks + " source CAF owner checks failed");
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " source CAF owner checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--closure-envelope")) {
      sourceClosureEnvelopeChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " source closure checks failed");
      }
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " source closure checks passed");
      return;
    }
    if (args.length == 2 && args[0].equals("--captured-thunk-envelope")) {
      sourceCapturedThunkChecks(Path.of(args[1]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " captured-thunk checks failed");
      }
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " captured-thunk checks passed");
      return;
    }
    if (args.length == 3 && args[0].equals("--sat-group-envelopes")) {
      sourceSatGroupChecks(Path.of(args[1]), Path.of(args[2]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " sat-group checks failed");
      }
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " sat-group checks passed");
      return;
    }
    if (args.length == 4 && args[0].equals("--native-local-link-probe")) {
      nativeLocalLinkProbe(Path.of(args[1]), Path.of(args[2]), Path.of(args[3]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native local link checks failed");
      }
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " native local link checks passed");
      return;
    }
    // Focused source-consumer check, not --program-jar execution acceptance.
    if (args.length == 3 && args[0].equals("--native-local-envelopes")) {
      nativeLocalEnvelopeChecks(Path.of(args[1]), Path.of(args[2]));
      if (failures != 0) {
        throw new AssertionError(failures + " of " + checks + " native local checks failed");
      }
      System.out.println("ModuleEnvelopeMainCheck: " + checks + " native local checks passed");
      return;
    }
    Path envelopePath = null;
    Path programJarPath = null;
    for (int i = 0; i < args.length; i++) {
      if (args[i].equals("--envelope")) {
        if (i + 1 >= args.length) {
          throw new IllegalArgumentException(
              "usage: ModuleEnvelopeMainCheck [--envelope ENVELOPE.json --program-jar PROGRAM.jar | VECTORDIR]");
        }
        envelopePath = Path.of(args[i + 1]);
      } else if (args[i].equals("--program-jar")) {
        if (i + 1 >= args.length) {
          throw new IllegalArgumentException(
              "usage: ModuleEnvelopeMainCheck [--envelope ENVELOPE.json --program-jar PROGRAM.jar | VECTORDIR]");
        }
        programJarPath = Path.of(args[i + 1]);
      }
    }
    if (programJarPath != null && envelopePath == null) {
      throw new IllegalArgumentException(
          "usage: ModuleEnvelopeMainCheck [--envelope ENVELOPE.json --program-jar PROGRAM.jar | VECTORDIR]");
    }
    if (envelopePath != null) {
      if (programJarPath == null) {
        throw new IllegalArgumentException(
            "--envelope requires --program-jar PROGRAM.jar with the real boot/already-built program contents");
      }
      // Actual-output acceptance on caller-supplied Haskell-produced
      // bytes plus real program-JAR contents; the smoke fixture never
      // runs in this mode.
      realInputChecks(Files.readAllBytes(envelopePath), programJarPath);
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
    String libraryJson;
    try {
      libraryJson = Json.render(libraryEnvelope(methods, docHash, srcHash));
    } catch (IllegalArgumentException e) {
      throw new IllegalStateException(
          "library envelope is not canonical JSON: " + e);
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
    entrylessCheck(libraryJson);
    byte[] execBytes = envelopeJson.getBytes(StandardCharsets.UTF_8);
    byte[] libBytes = libraryJson.getBytes(StandardCharsets.UTF_8);
    refuseContaining(
        List.of(execBytes, execBytes), "entry", "two entries refuse");
    refuseContaining(List.of(libBytes, libBytes),
        "duplicate", "duplicate library class refuses");
    refuseContaining(List.of(libBytes, execBytes),
        "duplicate", "library then executable refuses");
    refuseContaining(List.of(execBytes, libBytes),
        "duplicate", "executable then library refuses");
    Path scratch = Files.createTempDirectory("envelope-main-check");
    try {
      jarChecks(envelopeJson, scratch);
      multiEnvelopeJarChecks(envelopeJson, scratch);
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
