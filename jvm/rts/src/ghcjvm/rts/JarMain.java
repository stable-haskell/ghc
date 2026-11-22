// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.net.URISyntaxException;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * Packaged executable entry point (Goal 0028 packaging): the {@code
 * Main-Class} of a {@code java -jar Hello.jar} program. Runs the actual
 * compiled Haskell program through the recorded root identity and the
 * SAME {@link Main#runPackaged} path as unpackaged {@code --io} —
 * explicit stack, Loader/Linker validation, normal shutdown — never a
 * bypass, never numbered-inference, never user entry selection.
 *
 * <p>Strict order: (1) {@link Reexec#ensureGrants} FIRST (genuine exec
 * for {@code -Xrs} when the marker is absent; precedes ANY native
 * selection or process-lifetime pipe creation); (2) {@link
 * NativeAssets#bindPackagedAssets} (selected packaged assets only, no
 * repository/Nix/tmp-build paths); (3) read and validate {@code
 * META-INF/ghcjvm/entry.json} (schema 1, io true, exact root identity +
 * declaring module); (4) {@link Main#runPackaged} with profile {@code
 * native} and argv0 = jar path. A SIGNAL outcome is delivered HERE at
 * this true outer boundary (after cleanup + unbind inside runIo), or
 * faults loudly on a refused route.
 *
 * <p>The user command is only {@code java -jar}. No custom classpath,
 * no manual {@code -D}, no wrapper, no manual VM flags: the manifest
 * carries {@code Enable-Native-Access: ALL-UNNAMED} and {@code -Xrs}
 * arrives via the re-exec above.
 */
public final class JarMain {
  private JarMain() {}

  /** Program-entry resource, recorded by the compiler at build time. */
  static final String ENTRY_RESOURCE = "META-INF/ghcjvm/entry.json";

  /**
   * System property naming the program JAR explicitly (Wave 19-5 shared
   * Leyden {@code -XX:AOTCache} launches): {@code -cp
   * <shared-rts-boot.jar>:<program.jar>
   * -Dghcjvm.app.jar=<program.jar> ghcjvm.rts.JarMain}. When
   * {@code JarMain} is loaded from the shared cache JAR, its own code
   * source points at the shared JAR, not the program — so the program JAR
   * (entry metadata, user modules, native assets) must come from this
   * property (or {@link #APP_JAR_ENV}) instead of the code source.
   */
  static final String APP_JAR_PROPERTY = "ghcjvm.app.jar";

  /** Environment fallback for {@link #APP_JAR_PROPERTY}. */
  static final String APP_JAR_ENV = "GHC_JVM_APP_JAR";

  /**
   * Resolve the program JAR: explicit {@code -Dghcjvm.app.jar} wins, then
   * {@code GHC_JVM_APP_JAR}, else the code-source JAR (classic
   * {@code java -jar} layout where {@code JarMain} lives in the program).
   * An explicitly named but missing JAR is a loud load refusal, never a
   * silent fallback to the wrong archive.
   */
  static Path resolveAppJar(Path selfJar) {
    String prop = System.getProperty(APP_JAR_PROPERTY);
    if (prop != null && !prop.isBlank()) {
      return requireAppJar("-D" + APP_JAR_PROPERTY, prop);
    }
    String env = System.getenv(APP_JAR_ENV);
    if (env != null && !env.isBlank()) {
      return requireAppJar(APP_JAR_ENV, env);
    }
    return selfJar;
  }

  /** Resolve one explicit program-JAR pointer (fail-closed, never null). */
  static Path requireAppJar(String what, String raw) {
    Path named;
    try {
      named = Path.of(raw);
    } catch (RuntimeException e) {
      throw new IllegalStateException(
          "REFUSED: " + what + " is not a valid path: " + e.getMessage());
    }
    if (!named.toFile().isFile()) {
      throw new IllegalStateException(
          "REFUSED: " + what + " is not an existing regular file: " + raw);
    }
    return named;
  }

  public static void main(String[] argv) {
    StartupTimings.startImage();
    int status = run(argv);
    // True process-exit boundary (packaged twin of Main.main): run() has
    // returned, so any signal delivery attempt already ran inside it; a
    // real signal died first and never reaches here, while a surviving
    // fallback (the helper's 255) still flushes. C flush first, then the
    // coalesced stdout drain (already done in runIo; a no-op when empty),
    // then the Java streams, mirroring Main.main; the C result is discarded
    // and the requested status is preserved.
    Main.flushLibcStdioForProcessExit();
    DeviceWrite.flushStdout();
    System.out.flush();
    System.err.flush();
    StartupTimings.finish(status);
    System.exit(status);
  }

  static int run(String[] argv) {
    Path selfJar;
    try {
      selfJar = Path.of(JarMain.class.getProtectionDomain()
          .getCodeSource().getLocation().toURI());
    } catch (URISyntaxException | SecurityException e) {
      System.err.println("ghc-jvm: cannot locate launcher jar: " + e);
      return Abi.EXIT_LOAD;
    }
    if (!selfJar.toFile().isFile()) {
      System.err.println("ghc-jvm: launcher is not a packaged jar: " + selfJar);
      return Abi.EXIT_LOAD;
    }
    List<String> args = Arrays.asList(argv.clone());
    // (1) -Xrs grant FIRST, before any native selection or pipe creation.
    try {
      int grant = Reexec.ensureGrants(selfJar, args);
      if (grant != Reexec.CONTINUE_IN_PROCESS) {
        System.err.println("ghc-jvm: re-exec protocol violation: " + grant);
        return Abi.EXIT_LOAD;
      }
    } catch (IllegalStateException | NullPointerException e) {
      System.err.println("ghc-jvm: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    // Packaged fast-runtime unlock (Perf Wave 9-6 Part A): enable the
    // pure-performance RTS paths (discarding trace, 20M step cap,
    // stop-on-root-done, fast inbox/AsyncHarness) for every real
    // `java -jar` execution WITHOUT granting user C FFI permission.
    // Set BEFORE Main/Scheduler/Capability/AsyncHarness/Dispatcher/Apply/
    // Pap/Thunk initialize (their FAST flags read at construction). Never
    // touches `ghcjvm.allowUserFfi`: jars without embedded native libs keep
    // the fail-closed Loader/FFI rules. Standalone `java -jar` process:
    // `run` holds for the whole program until `main` calls `System.exit`.
    if (System.getProperty("ghcjvm.fastRuntime") == null) {
      System.setProperty("ghcjvm.fastRuntime", "true");
    }
    // (1b) Program JAR: explicit -Dghcjvm.app.jar / GHC_JVM_APP_JAR for
    // shared-cache -cp launches (JarMain loaded from the shared JAR),
    // else the code-source JAR (classic java -jar layout).
    Path appJar;
    try {
      appJar = resolveAppJar(selfJar);
    } catch (IllegalStateException e) {
      System.err.println("ghc-jvm: " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    // (2) Packaged native assets for this platform. The owned dir is
    // captured: after the lanes bind successfully the extracted FILES
    // are unlinked (the loaded library stays usable through the global
    // arena binding and the process-lifetime pipe), so even signal death
    // leaves zero residue with no hook dependence. Failure paths after
    // a successful bind release too.
    Path ownedDir;
    StartupTimings.Scope nativePhase = StartupTimings.begin("rts_init");
    try {
      try {
        ownedDir = bindProgramAssets(selfJar, appJar);
      } catch (IllegalStateException | NullPointerException e) {
        System.err.println("ghc-jvm: " + e.getMessage());
        return Abi.EXIT_LOAD;
      }
      try {
        NativeBootstrap.selectNative();
        NativeBootstrap.selectSignalNative();
      } catch (IllegalStateException e) {
        NativeAssets.releasePackagedAssets(ownedDir);
        System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
        return Abi.EXIT_LOAD;
      }
      NativeAssets.releasePackagedAssets(ownedDir);
    } finally {
      nativePhase.close();
    }
    // (3) Recorded program entry + (4) the program, sharing ONE Wave 35C
    // lazy jar view: the central directory scans once, entry.json inflates
    // through the same fetch path the linker uses, and runPackaged links
    // from the same open view (no second scan, no eager 66 MB inflation).
    // The view closes after the program returns; planning caches every byte
    // it needs before the Haskell run starts.
    Main.LazyJar lazy;
    StartupTimings.Scope jarScanPhase = StartupTimings.begin("jar_read");
    try {
      lazy = Main.LazyJar.scan(appJar.toAbsolutePath().toString());
    } catch (IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } finally {
      jarScanPhase.close();
    }
    int status;
    try {
      Map<String, Object> rootId;
      String declaringModule;
      StartupTimings.Scope entryMetadataPhase = StartupTimings.begin("metadata_parse");
      try {
        byte[] raw;
        try {
          raw = lazy.fetch(ENTRY_RESOURCE);
        } catch (IOException e) {
          System.err.println("ghc-jvm: link refused: jar has no " + ENTRY_RESOURCE);
          return Abi.EXIT_LINK;
        }
        // Reader tolerance: the frozen fixture form is canonical bytes plus
        // a trailing LF; strip trailing ASCII whitespace before the strict
        // parse so whitespace never masks the intended semantic refusal.
        // Content validation below stays exact (keys/identity/shape).
        int end = raw.length;
        while (end > 0
            && (raw[end - 1] == ' ' || raw[end - 1] == '\t'
                || raw[end - 1] == '\n' || raw[end - 1] == '\r')) {
          end--;
        }
        Map<String, Object> record =
            Json.obj(Json.parse(Arrays.copyOf(raw, end)), "entry.json");
        String entryRefusal = checkEntryRecord(record);
        if (entryRefusal != null) {
          System.err.println("ghc-jvm: link refused: entry.json: " + entryRefusal);
          return Abi.EXIT_LINK;
        }
        declaringModule = (String) record.get("declaring_module");
        rootId = Json.obj(record.get("entry"), "entry");
      } catch (Json.Refused e) {
        System.err.println("ghc-jvm: link refused: entry.json: " + e.getMessage());
        return Abi.EXIT_LINK;
      } finally {
        entryMetadataPhase.close();
      }
      // (4) The program, through the recorded root. argv0 = program jar path
      // (the app JAR, not the shared cache JAR, so runPackaged links user
      // modules from the program archive in -cp shared:program launches).
      // (Native selection already succeeded above; runPackaged re-selects
      // idempotently and keeps the fail-closed gate for direct callers.)
      status = Main.runPackaged(
          lazy, appJar.toAbsolutePath().toString(), rootId, declaringModule, "native",
          args.toArray(new String[0]));
    } finally {
      lazy.close();
    }
    if (status == Main.SIGNAL_TERMINAL_PENDING) {
      // SOLE packaged delivery site (with Main.main): cleanup done and
      // carrier unbound inside runIo; die by the signal now.
      System.out.flush();
      System.err.flush();
      StartupTimings.finishSignalPending();
      status = Main.deliverSignalTerminal();
    }
    return Main.hsExit(status);
  }

  /**
   * Bind packaged native assets for a launch: the program JAR wins when it
   * carries the native index (full self-contained program JAR); a
   * user-only program JAR without one falls back to the shared cache JAR
   * (which carries {@code NATIVE/} in shared-cache {@code -cp} launches).
   * Any other bind refusal (missing asset, hash mismatch, unreadable jar)
   * still fails loudly — only the absent-index case falls back, never a
   * corrupt asset.
   */
  static Path bindProgramAssets(Path selfJar, Path appJar) {
    if (appJar.equals(selfJar) || hasNativeIndex(appJar)) {
      return NativeAssets.bindPackagedAssets(appJar);
    }
    return NativeAssets.bindPackagedAssets(selfJar);
  }

  /** Whether {@code jar} carries the packaged native-asset index. */
  static boolean hasNativeIndex(Path jar) {
    try (JarFile jf = new JarFile(jar.toFile())) {
      return jf.getJarEntry(NativeAssets.INDEX_ENTRY) != null;
    } catch (IOException | SecurityException e) {
      return false;
    }
  }

  /**
   * Strict entry-record validation: exact top-level keys, schema 1, io
   * true, non-empty declaring module, and the EXACT fixed {@code
   * main/:Main.main} root identity (binding, unit main, module :Main,
   * name main, ns v; no ord, no extra keys). Mutated metadata can
   * therefore never redirect the launcher at a different binding (such
   * as the raw user action) and bypass the recorded runMainIO wrapper.
   * Null when valid, else the specific reason.
   */
  static String checkEntryRecord(Map<String, Object> record) {
    if (!record.keySet().equals(Set.of("declaring_module", "entry", "io", "schema"))) {
      Set<String> unexpected = new java.util.TreeSet<>(record.keySet());
      unexpected.removeAll(Set.of("declaring_module", "entry", "io", "schema"));
      Set<String> missing = new java.util.TreeSet<>(
          Set.of("declaring_module", "entry", "io", "schema"));
      missing.removeAll(record.keySet());
      return "top-level keys must be exactly declaring_module/entry/io/schema"
          + " (unexpected " + unexpected + ", missing " + missing + ")";
    }
    if (!(record.get("schema") instanceof Integer schema) || schema != 1) {
      return "schema must be 1";
    }
    if (!(record.get("io") instanceof Boolean io) || !io) {
      return "io must be true";
    }
    if (!(record.get("declaring_module") instanceof String dm) || dm.isEmpty()) {
      return "declaring_module must be a non-empty string";
    }
    if (!(record.get("entry") instanceof Map)) {
      return "entry must be an object";
    }
    @SuppressWarnings("unchecked")
    Map<String, Object> id = (Map<String, Object>) record.get("entry");
    if (!id.keySet().equals(Set.of("entity", "module", "name", "ns", "unit"))) {
      Set<String> unexpected = new java.util.TreeSet<>(id.keySet());
      unexpected.removeAll(Set.of("entity", "module", "name", "ns", "unit"));
      return "entry keys must be exactly entity/module/name/ns/unit, unexpected " + unexpected;
    }
    if (!"binding".equals(id.get("entity"))
        || !"main".equals(id.get("unit"))
        || !":Main".equals(id.get("module"))
        || !"main".equals(id.get("name"))
        || !"v".equals(id.get("ns"))) {
      return "entry must be the exact main/:Main.main identity";
    }
    return null;
  }
}
