// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.io.InputStream;
import java.net.URISyntaxException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * The launcher for the Goal 0022 corpus protocol.
 *
 * <pre>
 * java -cp ghc-jvm-rts.jar ghcjvm.rts.Main [--stack-limit SLOTS] [--fuel N]
 *     [--check-live-extent] [--stats] [--link-only] [--boot-jar BOOT.jar] PROGRAM.jar Module.entry N
 * java -cp ghc-jvm-rts.jar ghcjvm.rts.Main [--stack-limit SLOTS] [--fuel N]
 *     [--check-live-extent] [--stats] [--link-only] [--boot-jar BOOT.jar] --io PROGRAM.jar Module.main
 * </pre>
 *
 * <p>{@code --link-only} links and loads the program, then exits without
 * running it; the driver uses it to refuse a program at build time.
 *
 * <p>Without {@code --io}, {@code entry} must take one {@code Int#} and return
 * one. The launcher links the program, pushes a stop frame, passes {@code N}
 * in the first word register, runs the dispatcher, and prints the result in
 * decimal.
 *
 * <p>{@code --io} runs {@code Main.main} as {@code IO ()}. The entry takes one
 * zero-width state token and returns one lifted value. The launcher passes no
 * {@code Int#} and does not print that value. This is target-defined. It is
 * not {@code runMainIO}. Bytes the program writes go to file descriptor 1;
 * this path does not print them itself.
 *
 * <p>Exit status (Abi): 0 success; 1 uncaught Haskell exception
 * ({@link TopHandler}, GHC's {@code exit 1}); 2 usage; 3 link refused; 4
 * runtime fault, including an uncaught stack-limit overflow; 5 a class or
 * manifest failed its checks. Manifest and link-time host failures stay on
 * 3 or 5 (RC-9/RC-10/L20-2).
 *
 * <p>Every exit path flushes {@code System.out} and {@code System.err} via
 * {@link #hsExit} before the status is returned. That is the launcher's
 * own Java streams only (decimal results, diagnostics, usage); it is not
 * GHC's {@code hs_exit}. The Haskell {@code flushStdHandles} action
 * over the {@code stdout}/{@code stderr} Handle buffers runs as a
 * second IO root before teardown (see {@code runIo}): the actual
 * compiled {@code GHC.Internal.TopHandler.flushStdHandles} closure
 * from the program's own closure, on the same live session. Programs
 * whose closure lacks that binding skip flushing (stats-only note);
 * their block-buffered Handles behave as before. Coalesced fd-1 bytes
 * (W19-2 {@code DeviceWrite} stdout buffering) drain in {@code runIo}
 * teardown, {@code hsExit}, and at JVM exit; direct fd writes
 * (FdWrite, fd-2 DeviceWrite) stay unbuffered host streams.
 */
public final class Main {
  private Main() {}

  public static void main(String[] argv) {
    // Wave 35D Leyden training entry: the shared-cache record/create
    // runs {@code ghcjvm.rts.Main --train-boot} on the shared jar (no
    // program) to precompile the RTS turn plus every {@code hs/*} boot
    // class. This branch runs before any launcher state so training
    // never touches program argv handling or signal plumbing.
    if (argv.length == 1 && "--train-boot".equals(argv[0])) {
      System.exit(trainBoot());
    }
    // SLICE F slim cold training entry: the shared-cache record/create
    // runs {@code ghcjvm.rts.Main --train-boot-core} instead (see
    // {@link #trainBootCore}): the same RTS turn plus only the core
    // Prelude classes, so the archived {@code .aot} stays small and
    // {@code Create VM} stays fast while the shared jar keeps every
    // {@code hs/*} boot class for uncached fallback.
    if (argv.length == 1 && "--train-boot-core".equals(argv[0])) {
      System.exit(trainBootCore());
    }
    int status = guardTopLevel(() -> run(argv));
    if (status == SIGNAL_TERMINAL_PENDING) {
      // SOLE host-smashing delivery site (with the packaged JarMain
      // boundary): cleanup done and carrier unbound inside runIo; die
      // by the signal now, or fault loudly on a refused route. A real
      // signal dies first here and never reaches the C flush below; a
      // surviving delivery (the helper's 255) still flushes.
      status = deliverSignalTerminal();
    }
    // True process-exit boundary (with the packaged JarMain boundary):
    // flush libc stdio AFTER the run and any signal delivery attempt,
    // immediately before System.exit. Fast exits flush too.
    flushLibcStdioForProcessExit();
    // Process-exit service teardown: stop the signal/semaphore wait
    // lanes (per-scheduler waiters were already detached at scheduler
    // shutdown; the daemon worker is the only remaining service). See
    // Note [Lane-close failures preserve decided exit]: a lane-close
    // failure is diagnosed on stderr but never replaces the status the
    // Haskell turn already decided.
    status = closeWaitLanesPreservingStatus(
        status, SignalWaitOps::close, SemaphoreWaitOps::close);
    System.exit(hsExit(status));
  }

  /**
   * Wave 35D Leyden shared-cache training turn (record/create entry):
   * the mandatory RTS turn ({@link AotWarmupMain#trainRts}) plus
   * verification and definition of every {@code hs/**} boot-archive
   * class visible from this code source through the real {@link Loader}
   * path, so the record run precompiles the representative {@code
   * hs/ghc-internal/*} and {@code hs/base/*} classes cold starts would
   * otherwise define from program bytes on every fork. Prints the {@code
   * aot-warmup-ok} marker and returns 0. A missing boot archive or a
   * failed check is a loud load refusal ({@link Abi#EXIT_LOAD}), never a
   * silent partial training.
   */
  static int trainBoot() {
    try {
      if (AotWarmupMain.trainRts() != 1) {
        System.err.println("ghc-jvm: aot-train refused: RTS turn mismatch");
        return Abi.EXIT_LOAD;
      }
      Map<String, byte[]> files = readOwnBootClasses();
      Map<String, byte[]> linkJsons = readOwnBootLinkJsons();
      List<String> mains = new ArrayList<>();
      for (String name : files.keySet()) {
        if (!name.contains("$")) {
          mains.add(name);
        }
      }
      mains.sort(null);
      if (mains.isEmpty()) {
        System.err.println("ghc-jvm: aot-train refused: no hs/* boot module classes visible");
        return Abi.EXIT_LOAD;
      }
      Loader loader = new Loader(files);
      for (String internal : files.keySet()) {
        int dollar = internal.indexOf('$');
        String prefix = dollar >= 0 ? internal.substring(0, dollar) : internal;
        loader.verify(internal, prefix);
      }
      loader.load(mains.get(0), mains.get(0));
      ClassLoader appLoader = Main.class.getClassLoader();
      List<String> allBoot = new ArrayList<>(files.keySet());
      allBoot.sort(null);
      for (String internal : allBoot) {
        // Every verified hs/* class and companion carries no <clinit>, so
        // initialize=true is side-effect-free while forcing HotSpot link/verify
        // during -XX:AOTMode=record so -XX:AOTCache archives pre-verified Klasses.
        Class<?> cls = Class.forName(internal.replace('/', '.'), true, appLoader);
        if (!WiredImage.sameCodeSource(cls, Main.class)) {
          System.err.println("ghc-jvm: aot-train refused: shadowed boot class " + internal);
          return Abi.EXIT_LOAD;
        }
      }
      // Wave 35D v4: verify BOTH the hs/**.class and hs/**.link.json
      // entries against the shared boot-digest table (exact ZIP entry
      // paths as keys). A count or digest mismatch is a loud load
      // failure, never a partial training run.
      Map<String, byte[]> bootDigests = WiredImage.readBootDigestsFromSameCodeSource(Main.class);
      if (!bootDigests.isEmpty()) {
        if (bootDigests.size() != files.size() + linkJsons.size()) {
          System.err.println("ghc-jvm: aot-train refused: boot-digests count mismatch");
          return Abi.EXIT_LOAD;
        }
        for (Map.Entry<String, byte[]> e : files.entrySet()) {
          byte[] recorded = bootDigests.get(e.getKey() + ".class");
          if (recorded == null
              || !java.security.MessageDigest.isEqual(WiredImage.sha256(e.getValue()), recorded)) {
            System.err.println(
                "ghc-jvm: aot-train refused: boot-digests digest mismatch for " + e.getKey());
            return Abi.EXIT_LOAD;
          }
        }
        for (Map.Entry<String, byte[]> e : linkJsons.entrySet()) {
          byte[] recorded = bootDigests.get(e.getKey());
          if (recorded == null
              || !java.security.MessageDigest.isEqual(WiredImage.sha256(e.getValue()), recorded)) {
            System.err.println(
                "ghc-jvm: aot-train refused: boot-digests digest mismatch for " + e.getKey());
            return Abi.EXIT_LOAD;
          }
        }
      }
      // Wave 35D linker warmup: when the TopHandler manifest ships in this
      // code source, run the real linkRoot + emitWiredImage + parse loop so
      // HotSpot C2 compiles Linker, WiredImage, the CAF registry, the
      // condy bootstraps, and the boot Code constructors into the AOT
      // cache. Each iteration relinks from scratch with a fresh registry.
      if (hasBootTopHandler(files, linkJsons)) {
        int trained = trainLinkerWarmup();
        if (trained < 0) {
          return Abi.EXIT_LOAD;
        }
        System.out.println("aot-link-ok iters=" + trained);
      }
      // Run AotWarmupMain.trainRts() so JEP 515 archives Tier-4 C2 profiles
      // for Dispatcher, Fiber, RtsSwitchPoints (single-capability /
      // single-fiber speculation), and BigNatOps (12,000 arithmetic/show +
      // 16,000 counted-loop rounds) alongside the pre-verified boot classes
      // and C2-compiled Linker/WiredImage path above.
      int rts = AotWarmupMain.trainRts();
      long sum = AotWarmupMain.WARMUP_N * (AotWarmupMain.WARMUP_N + 1) / 2;
      System.out.println("aot-warmup-ok rts=" + rts + " boot=" + files.size() + " sum=" + sum);
      return Abi.EXIT_OK;
    } catch (Loader.Rejected | IOException | ClassNotFoundException | LinkageError e) {
      System.err.println("ghc-jvm: aot-train load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } catch (Linker.Refused | Json.Refused e) {
      System.err.println("ghc-jvm: aot-train refused: " + e.getMessage());
      return Abi.EXIT_LINK;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: aot-train failed: " + e);
      return Abi.EXIT_LOAD;
    }
  }

  /**
   * SLICE F slim cold Leyden shared-cache training turn (record/create
   * entry {@code --train-boot-core}): the mandatory RTS turn ({@link
   * AotWarmupMain#trainRts}) plus verification and definition of ONLY the
   * core Prelude boot classes ({@link AotWarmupMain#BOOT_TRAINING_CLASSES})
   * through the real {@link Loader} path. The full {@code --train-boot}
   * above defines all {@code hs/*} boot classes into the record run,
   * archiving a {@code ~125 MiB} {@code .aot} whose {@code Create VM} costs
   * {@code 472-666ms}; the slim turn archives {@code ~19-30 MiB} with
   * {@code Create VM} under {@code 90ms} while every uncached class still
   * loads from the unchanged shared jar on demand (an AOT cache is purely
   * an optimization, never a correctness input). Prints the {@code
   * aot-warmup-ok} marker and returns 0. A missing core class or a failed
   * check is a loud load refusal ({@link Abi#EXIT_LOAD}), never a silent
   * partial training.
   */
  static int trainBootCore() {
    try {
      if (AotWarmupMain.trainRts() != 1) {
        System.err.println("ghc-jvm: aot-train refused: RTS turn mismatch");
        return Abi.EXIT_LOAD;
      }
      Map<String, byte[]> files = readCoreBootClasses();
      Map<String, byte[]> linkJsons = readCoreBootLinkJsons(files.keySet());
      if (files.isEmpty()) {
        System.err.println("ghc-jvm: aot-train refused: no core hs/* boot module classes visible");
        return Abi.EXIT_LOAD;
      }
      Loader loader = new Loader(files);
      for (String internal : files.keySet()) {
        int dollar = internal.indexOf('$');
        String prefix = dollar >= 0 ? internal.substring(0, dollar) : internal;
        loader.verify(internal, prefix);
      }
      List<String> mains = new ArrayList<>(files.keySet());
      mains.sort(null);
      loader.load(mains.get(0), mains.get(0));
      ClassLoader appLoader = Main.class.getClassLoader();
      for (String internal : mains) {
        // Every core hs/* class and companion carries no <clinit>, so
        // initialize=true is side-effect-free while forcing HotSpot link/verify
        // during -XX:AOTMode=record so -XX:AOTCache archives pre-verified Klasses.
        Class<?> cls = Class.forName(internal.replace('/', '.'), true, appLoader);
        if (!WiredImage.sameCodeSource(cls, Main.class)) {
          System.err.println("ghc-jvm: aot-train refused: shadowed boot class " + internal);
          return Abi.EXIT_LOAD;
        }
      }
      // Core-scoped boot-digest check (same table as the full turn, subset
      // of entries): a count or digest mismatch is a loud load failure,
      // never a partial training run.
      Map<String, byte[]> bootDigests = WiredImage.readBootDigestsFromSameCodeSource(Main.class);
      if (!bootDigests.isEmpty()) {
        for (Map.Entry<String, byte[]> e : files.entrySet()) {
          byte[] recorded = bootDigests.get(e.getKey() + ".class");
          if (recorded == null
              || !java.security.MessageDigest.isEqual(WiredImage.sha256(e.getValue()), recorded)) {
            System.err.println(
                "ghc-jvm: aot-train refused: boot-digests digest mismatch for " + e.getKey());
            return Abi.EXIT_LOAD;
          }
        }
        for (Map.Entry<String, byte[]> e : linkJsons.entrySet()) {
          byte[] recorded = bootDigests.get(e.getKey());
          if (recorded == null
              || !java.security.MessageDigest.isEqual(WiredImage.sha256(e.getValue()), recorded)) {
            System.err.println(
                "ghc-jvm: aot-train refused: boot-digests digest mismatch for " + e.getKey());
            return Abi.EXIT_LOAD;
          }
        }
      }
      // Same closing RTS turn as the full path, so JEP 515 archives Tier-4
      // C2 profiles for Dispatcher, Fiber, RtsSwitchPoints, and BigNatOps
      // alongside the pre-verified core boot classes above. Deliberately no
      // linker warmup here: linking warms the same classes the use-time
      // cold link compiles on demand, and skipping it keeps the record
      // turn (and the archive) small.
      int rts = AotWarmupMain.trainRts();
      long sum = AotWarmupMain.WARMUP_N * (AotWarmupMain.WARMUP_N + 1) / 2;
      System.out.println("aot-warmup-ok rts=" + rts + " boot=" + files.size() + " sum=" + sum);
      return Abi.EXIT_OK;
    } catch (Loader.Rejected | IOException | ClassNotFoundException | LinkageError e) {
      System.err.println("ghc-jvm: aot-train load failed: " + e.getMessage());
      return Abi.EXIT_LOAD;
    } catch (Linker.Refused | Json.Refused e) {
      System.err.println("ghc-jvm: aot-train refused: " + e.getMessage());
      return Abi.EXIT_LINK;
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: aot-train failed: " + e);
      return Abi.EXIT_LOAD;
    }
  }

  /**
   * Read ONLY the core Prelude boot classes for {@link #trainBootCore}:
   * one {@code JarFile} pass fetching the indexed entries by exact name
   * (or a classes-directory read of the same relative paths), never a
   * full central-directory walk over all {@code hs/*} boot modules.
   */
  private static Map<String, byte[]> readCoreBootClasses() throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    Path root;
    try {
      root = Path.of(
          Main.class.getProtectionDomain().getCodeSource().getLocation().toURI());
    } catch (URISyntaxException | RuntimeException e) {
      throw new IOException("cannot locate code source: " + e.getMessage());
    }
    if (Files.isDirectory(root)) {
      for (String internal : AotWarmupMain.BOOT_TRAINING_CLASSES) {
        Path p = root.resolve(internal + ".class");
        if (Files.isRegularFile(p)) {
          files.put(internal, Files.readAllBytes(p));
        }
      }
    } else {
      try (JarFile jf = new JarFile(root.toFile())) {
        for (String internal : AotWarmupMain.BOOT_TRAINING_CLASSES) {
          JarEntry e = jf.getJarEntry(internal + ".class");
          if (e == null || e.isDirectory()) {
            continue;
          }
          try (InputStream in = jf.getInputStream(e)) {
            files.put(internal, in.readAllBytes());
          }
        }
      }
    }
    return files;
  }

  /**
   * Read the {@code .link.json} manifests for exactly the core classes in
   * {@code coreKeys} (same single-archive shape as {@link
   * #readCoreBootClasses}; absent manifests simply yield an empty map and
   * the digest check covers classes only).
   */
  private static Map<String, byte[]> readCoreBootLinkJsons(Set<String> coreKeys)
      throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    Path root;
    try {
      root = Path.of(
          Main.class.getProtectionDomain().getCodeSource().getLocation().toURI());
    } catch (URISyntaxException | RuntimeException e) {
      throw new IOException("cannot locate code source: " + e.getMessage());
    }
    List<String> ordered = new ArrayList<>(coreKeys);
    ordered.sort(null);
    if (Files.isDirectory(root)) {
      for (String internal : ordered) {
        Path p = root.resolve(internal + ".link.json");
        if (Files.isRegularFile(p)) {
          files.put(internal + ".link.json", Files.readAllBytes(p));
        }
      }
    } else {
      try (JarFile jf = new JarFile(root.toFile())) {
        for (String internal : ordered) {
          JarEntry e = jf.getJarEntry(internal + ".link.json");
          if (e == null || e.isDirectory()) {
            continue;
          }
          try (InputStream in = jf.getInputStream(e)) {
            files.put(internal + ".link.json", in.readAllBytes());
          }
        }
      }
    }
    return files;
  }

  /**
   * Wave 35D: whether this code source carries the TopHandler boot
   * manifest (class plus {@code .link.json}) for the linker warmup.
   */
  private static boolean hasBootTopHandler(
      Map<String, byte[]> files, Map<String, byte[]> linkJsons) {
    for (String prefix : files.keySet()) {
      if (prefix.endsWith("GHC/Internal/TopHandler")
          && linkJsons.containsKey(prefix + ".link.json")) {
        return true;
      }
    }
    return false;
  }

  /**
   * Wave 35D: link {@code GHC.Internal.TopHandler.flushStdHandles} in a
   * warmup loop so the record run C2-compiles the link path. Returns the
   * iteration count, or -1 after printing a loud load failure.
   */
  private static int trainLinkerWarmup() {
    Path root;
    try {
      root = Path.of(
          Main.class.getProtectionDomain().getCodeSource().getLocation().toURI());
    } catch (URISyntaxException | RuntimeException e) {
      System.err.println("ghc-jvm: aot-train load failed: cannot locate code source");
      return -1;
    }
    boolean isJar = Files.isRegularFile(root);
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    // The validating emit runs under the FFI-superset polarity (like
    // WiredImage.emit at packaging), so the warmup trains the same shape.
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      if (isJar) {
        try (LazyJar lazy = LazyJar.scan(root.toString())) {
          for (int i = 0; i < 10; i++) {
            CafRegistry.RUNTIME.resetForTest();
            try {
              Linker linker = new Linker(lazy);
              linker.linkTrainTopHandlerRoot();
              byte[] image = linker.emitWiredImage();
              WiredImage.Image parsed = WiredImage.parse(image);
              if (parsed.modules().isEmpty()) {
                System.err.println("ghc-jvm: aot-train refused: empty wired image");
                return -1;
              }
            } catch (Linker.Refused | Json.Refused | Loader.Rejected e) {
              System.err.println("ghc-jvm: aot-train link warmup failed: " + e.getMessage());
              return -1;
            } finally {
              CafRegistry.RUNTIME.resetForTest();
              ImportBootstrap.resetForTests();
            }
          }
          // Wave 33E-P2: train the fast link (linkRootFast on the
          // just-emitted image, which matches the train root, so the
          // fast path engages) plus one deferred demand wave, so the
          // record run profiles WiredImage.parse, the integer side
          // tables, Info.initPackedInfos, lazy proxies, and wave
          // define/fill/patch instead of only the validating link.
          if (!trainFastLink(lazy)) {
            return -1;
          }
        } catch (IOException e) {
          System.err.println("ghc-jvm: aot-train link warmup failed: " + e.getMessage());
          return -1;
        }
        return 10;
      }
      // Development classes directory: eager files map (same entry names).
      Map<String, byte[]> files = new HashMap<>();
      try (var walk = Files.walk(root)) {
        for (Path p : walk.filter(Files::isRegularFile).sorted().toList()) {
          String rel = root.relativize(p).toString();
          if (rel.startsWith("hs/") && (rel.endsWith(".class") || rel.endsWith(".link.json"))) {
            files.put(rel, Files.readAllBytes(p));
          }
        }
      } catch (IOException e) {
        System.err.println("ghc-jvm: aot-train link warmup failed: " + e.getMessage());
        return -1;
      }
      for (int i = 0; i < 10; i++) {
        CafRegistry.RUNTIME.resetForTest();
        try {
          Linker linker = new Linker(files);
          linker.linkTrainTopHandlerRoot();
          byte[] image = linker.emitWiredImage();
          WiredImage.Image parsed = WiredImage.parse(image);
          if (parsed.modules().isEmpty()) {
            System.err.println("ghc-jvm: aot-train refused: empty wired image");
            return -1;
          }
        } catch (Linker.Refused | Json.Refused | Loader.Rejected e) {
          System.err.println("ghc-jvm: aot-train link warmup failed: " + e.getMessage());
          return -1;
        } finally {
          CafRegistry.RUNTIME.resetForTest();
          ImportBootstrap.resetForTests();
        }
      }
      return 10;
    } finally {
      if (savedFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedFfi);
      }
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
    }
  }

  /**
   * Wave 33E-P2: run the fast link ({@code linkRootFast}) twenty times
   * over an in-memory image staged from the scanned jar (wired
   * image plus every {@code hs/**} class and link manifest), then
   * materialize one deferred demand wave. The image was just emitted
   * for the train root, so the fast path always engages; without this
   * the record run would profile only the validating link. Returns
   * false after printing a loud failure (fail-closed: a half-trained
   * cache is worse than none).
   */
  private static boolean trainFastLink(LazyJar lazy) {
    Map<String, byte[]> fastFiles = new HashMap<>();
    try {
      Linker probe = new Linker(lazy);
      byte[] image;
      try {
        probe.linkTrainTopHandlerRoot();
        image = probe.emitWiredImage();
      } finally {
        CafRegistry.RUNTIME.resetForTest();
        ImportBootstrap.resetForTests();
      }
      fastFiles.put("META-INF/ghcjvm/wired-image.bin", image);
      for (String name : lazy.entryNames()) {
        if (name.startsWith("hs/")
            && (name.endsWith(".class") || name.endsWith(".link.json"))) {
          fastFiles.put(name, lazy.fetch(name));
        }
      }
    } catch (Linker.Refused | Json.Refused | Loader.Rejected | IOException e) {
      System.err.println("ghc-jvm: aot-train fast-link staging failed: " + e.getMessage());
      return false;
    }
    for (int i = 0; i < 20; i++) {
      CafRegistry.RUNTIME.resetForTest();
      try {
        Linker fastLinker = new Linker(fastFiles);
        fastLinker.linkTrainTopHandlerRoot();
        if (!fastLinker.fastPathEngagedForTest()) {
          System.err.println("ghc-jvm: aot-train fast-link fell back to validating link");
          return false;
        }
        // Train one demand wave (define/fill/patch) when the train root
        // leaves anything deferred; all-eager images skip this leg.
        java.util.List<String> deferred =
            new java.util.ArrayList<>(fastLinker.deferredShards());
        deferred.sort(null);
        if (!deferred.isEmpty()) {
          fastLinker.materializeWave(deferred.get(0));
        }
      } catch (Linker.Refused | Json.Refused | Loader.Rejected e) {
        System.err.println("ghc-jvm: aot-train fast-link warmup failed: " + e.getMessage());
        return false;
      } finally {
        CafRegistry.RUNTIME.resetForTest();
        ImportBootstrap.resetForTests();
      }
    }
    return true;
  }

  /**
   * Read every {@code hs/**.class} entry from this code source (jar or
   * classes directory), keyed by internal name. Empty when the code
   * source carries no boot archive (development RTS directories), which
   * the caller refuses loudly so training can never pass half-blind.
   */
  private static Map<String, byte[]> readOwnBootClasses() throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    Path root;
    try {
      root = Path.of(
          Main.class.getProtectionDomain().getCodeSource().getLocation().toURI());
    } catch (URISyntaxException | RuntimeException e) {
      throw new IOException("cannot locate code source: " + e.getMessage());
    }
    if (Files.isDirectory(root)) {
      List<Path> paths;
      try (var walk = Files.walk(root)) {
        paths = walk.filter(Files::isRegularFile).sorted().toList();
      }
      for (Path p : paths) {
        String rel = root.relativize(p).toString();
        if (!rel.startsWith("hs/") || !rel.endsWith(".class")) {
          continue;
        }
        files.put(rel.substring(0, rel.length() - ".class".length()), Files.readAllBytes(p));
      }
    } else {
      try (JarFile jf = new JarFile(root.toFile())) {
        Enumeration<JarEntry> entries = jf.entries();
        while (entries.hasMoreElements()) {
          JarEntry e = entries.nextElement();
          if (e.isDirectory() || !e.getName().startsWith("hs/") || !e.getName().endsWith(".class")) {
            continue;
          }
          try (InputStream in = jf.getInputStream(e)) {
            files.put(e.getName().substring(0, e.getName().length() - ".class".length()),
                in.readAllBytes());
          }
        }
      }
    }
    return files;
  }

  /**
   * Read every {@code hs/**.link.json} entry from this code source (jar
   * or classes directory), keyed by exact entry path. Empty when the code
   * source carries no boot manifests; the digest check then covers classes
   * only when the embedded table is likewise class-only.
   */
  private static Map<String, byte[]> readOwnBootLinkJsons() throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    Path root;
    try {
      root = Path.of(
          Main.class.getProtectionDomain().getCodeSource().getLocation().toURI());
    } catch (URISyntaxException | RuntimeException e) {
      throw new IOException("cannot locate code source: " + e.getMessage());
    }
    if (Files.isDirectory(root)) {
      List<Path> paths;
      try (var walk = Files.walk(root)) {
        paths = walk.filter(Files::isRegularFile).sorted().toList();
      }
      for (Path p : paths) {
        String rel = root.relativize(p).toString();
        if (!rel.startsWith("hs/") || !rel.endsWith(".link.json")) {
          continue;
        }
        files.put(rel, Files.readAllBytes(p));
      }
    } else {
      try (JarFile jf = new JarFile(root.toFile())) {
        Enumeration<JarEntry> entries = jf.entries();
        while (entries.hasMoreElements()) {
          JarEntry e = entries.nextElement();
          if (e.isDirectory() || !e.getName().startsWith("hs/") || !e.getName().endsWith(".link.json")) {
            continue;
          }
          try (InputStream in = jf.getInputStream(e)) {
            files.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return files;
  }

  /**
   * Flush buffered C stdio at the true process-exit boundary via {@code
   * fflush(NULL)} ({@link LibcStdioOps#flushAllForProcessExit}). Guarded
   * on the stdio native profile (pure runs have no C stream); the C
   * flush result is discarded and the requested exit status is
   * preserved. This is the outer process boundary only: never an
   * embedded {@code run}/{@code runPackaged}/{@code runIo} path, never
   * {@link #hsExit}, never the scheduler, never a hook, never
   * per-putchar, never pre-signal. Package-visible for the packaged
   * JarMain boundary, which shares this exact helper.
   */
  static void flushLibcStdioForProcessExit() {
    if (LibcStdioOps.isNativeProfile()) {
      LibcStdioOps.flushAllForProcessExit();
    }
  }

  /**
   * WT-W6: flush pending C stdio before the launcher's own Java output, so a
   * C {@code printf("hello")} without newline followed by Haskell output is
   * ordered. Drains {@link MallocOps#flushCStdioIfNeeded} first, then the
   * Java streams.
   */
  public static void flushLauncherOutput() {
    MallocOps.flushCStdioIfNeeded();
    System.out.flush();
    MallocOps.flushCStdioIfNeeded();
    System.err.flush();
  }

  /**
   * Flush the launcher's own {@code System.out} and {@code System.err}
   * (decimal results, diagnostics, usage) on every exit path and return
   * the status unchanged. Java streams only: the Haskell
   * {@code stdout}/{@code stderr} Handle buffers are flushed by H3's
   * {@code flushStdHandles}, not here.
   */
  static int hsExit(int status) {
    // W19-2: drain coalesced stdout on every exit path (covers the non-io
    // run shape, where no Haskell flush exists; a no-op when empty).
    DeviceWrite.flushStdout();
    flushLauncherOutput();
    return status;
  }

  /**
   * Top-level host-fault guard for the two CLI boundaries ({@link #main}
   * and the packaged {@code JarMain.main}): runs {@code action} (the
   * {@link #run} turn) and maps any escaping host {@link Throwable} to
   * the typed {@code ghc-jvm: fault:} diagnostic plus {@link
   * Abi#EXIT_FAULT}, after best-effort draining everything the program
   * already emitted (C stdio, then coalesced fd-1 stdout) ahead of the
   * fault line (WT-W6 order). A success value passes through unchanged,
   * and the in-process {@link #SIGNAL_TERMINAL_PENDING} sentinel is
   * untouched (still claimed by the outer boundary). Without this guard
   * a host fault that no inner seam maps -- heap exhaustion under the
   * fixed test caps, linkage/initialization errors, a JIT host fault on
   * a GraalVM run, or the in-process SIGNAL-routing tripwire -- escapes
   * to the JVM default handler: the coalesced stdout is lost and the
   * process dies with an unmapped status instead of a flushed,
   * diagnosed fault.
   */
  static int guardTopLevel(Callable<Integer> action) {
    try {
      return action.call();
    } catch (HeapOverflowExit e) {
      // See Note [Heap-overflow exit] below: decided exit, not a fault.
      MallocOps.flushCStdioIfNeeded();
      DeviceWrite.flushStdout();
      reportHeapOverflow(e.fiber());
      return Abi.EXIT_HEAP_OVERFLOW;
    } catch (Throwable t) {
      MallocOps.flushCStdioIfNeeded();
      DeviceWrite.flushStdout();
      System.err.println("ghc-jvm: fault: " + t);
      return Abi.EXIT_FAULT;
    }
  }

  /**
   * Note [Lane-close failures preserve decided exit]: the exit status
   * reaching this boundary was already decided by the Haskell turn
   * (success, {@code exitWith} code, uncaught fault, usage/link/load
   * refusal). Lane teardown is best-effort cleanup after that decision,
   * so a lane-close exception -- e.g. {@code SemaphoreWaitOps.close}
   * throwing {@code IllegalStateException} when its worker misses the
   * drain deadline, or {@code SignalWaitOps.close} faulting while
   * settling a waiter -- must neither replace the decided status with
   * an uncaught JVM failure nor skip the other lane's close. Each lane
   * closes independently; every failure is diagnosed on {@code
   * System.err} with the lane name and the throwable (stack trace
   * included, so nothing is lost) and the decided status is returned
   * unchanged. The sole exception is a fatal {@link Error} (linkage,
   * out-of-memory, ...): when the decided status is success there is
   * no Haskell verdict to preserve, so the fatal close failure maps
   * to {@link Abi#EXIT_FAULT} instead of a false success, mirroring
   * {@link #guardTopLevel}. Package-visible for {@code
   * ExitClose70Check}, which drives it with throwing lane stubs plus
   * the real process path.
   */
  static int closeWaitLanesPreservingStatus(
      int status, Runnable signalClose, Runnable semaphoreClose) {
    Throwable fatal = closeOneWaitLane("signal", signalClose, null);
    fatal = closeOneWaitLane("semaphore", semaphoreClose, fatal);
    if (fatal != null && status == Abi.EXIT_OK) {
      return Abi.EXIT_FAULT;
    }
    return status;
  }

  /** Close one lane; diagnose any failure and keep the first fatal Error. */
  private static Throwable closeOneWaitLane(
      String lane, Runnable close, Throwable priorFatal) {
    try {
      close.run();
      return priorFatal;
    } catch (Throwable t) {
      System.err.println("ghc-jvm: lane close failed (" + lane + "): " + t);
      t.printStackTrace(System.err);
      if (priorFatal == null && t instanceof Error) {
        return t;
      }
      if (priorFatal != null && priorFatal != t) {
        priorFatal.addSuppressed(t);
      }
      return priorFatal;
    }
  }

  static int run(String[] argv) {
    // Fresh invocation, fresh terminal state: clear FIRST, before any
    // parsing/linking/running, so a pending SIGNAL cell left by an
    // earlier embedded run — including one that failed before runIo —
    // can never leak into (or out of) this run. Main.run/runIo/main
    // support ONE active invocation process-wide (the scheduler,
    // registries, and this cell are process-global); concurrent runs
    // are unsupported and must be serialized by the host. Under that
    // contract this clear + runIo publish + outer claim is robust and
    // the claim needs no further atomicity.
    signalTerminalRequest = null;
    int stackLimit = Abi.DEFAULT_STACK_LIMIT;
    long fuel = Abi.DEFAULT_FUEL;
    boolean checking = false;
    boolean stats = false;
    boolean linkOnly = false;
    boolean io = false;
    String profile = "pure";
    String bootJar = null;
    int i = 0;
    try {
      for (; i < argv.length && argv[i].startsWith("--"); i++) {
        switch (argv[i]) {
          case "--stack-limit" -> stackLimit = Integer.parseInt(argv[++i]);
          case "--fuel" -> fuel = Long.parseLong(argv[++i]);
          case "--check-live-extent" -> checking = true;
          case "--stats" -> stats = true;
          case "--link-only" -> linkOnly = true;
          case "--boot-jar" -> {
            if (bootJar != null) return hsExit(usage("duplicate --boot-jar"));
            bootJar = argv[++i];
            if (bootJar.isEmpty() || bootJar.startsWith("--")) {
              return hsExit(usage("--boot-jar requires a file"));
            }
          }
          case "--io" -> io = true;
          case "--profile" -> profile = argv[++i];
          default -> {
            return hsExit(usage("unknown option " + argv[i]));
          }
        }
      }
    } catch (NumberFormatException | ArrayIndexOutOfBoundsException e) {
      return hsExit(usage("bad option value"));
    }
    if (!profile.equals("pure") && !profile.equals("native")) {
      return hsExit(usage("profile must be pure|native"));
    }
    // Explicit profile choice only: pure (default) selects nothing, native
    // binds the Hello-critical lanes once on the startup thread, before
    // link and long before any capability exists. The auxiliary lanes
    // (termios, iconv, libm) plus the explicit signal pair follow after
    // link (see below), so the scan/link window never pays for them; the
    // signal pair must never bind before the auxiliary lanes (its terminal
    // lane requires their proven term provider). A selection failure is an
    // environment failure (fail-closed gates, missing libc,
    // missing -Dghcjvm.posi.lib), never a silent pure run.
    if (profile.equals("native")) {
      try {
        NativeBootstrap.selectNativeCritical();
      } catch (IllegalStateException e) {
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
        return hsExit(Abi.EXIT_LOAD);
      }
    }
    // Trailing tokens past the launcher selectors are the program's run
    // options ({@code +RTS ... -RTS}, {@code GHCRTS}): pinned bracket
    // parsing (RtsFlags) applies the executed flags and returns the real
    // program args. Rejecting them here was the w273-s3c exit-2 cluster
    // (T12870a/d/g, T14497-compact, traceEvent).
    List<String> progArgs = List.of();
    if (io) {
      if (argv.length - i < 2) {
        return hsExit(usage("expected PROGRAM.jar Module.main"));
      }
    } else if (argv.length - i < 3) {
      return hsExit(usage("expected PROGRAM.jar Module.entry N"));
    }
    String jar = argv[i];
    String entry = argv[i + 1];
    long n = 0;
    int trailingFrom = i + 2;
    if (!io) {
      try {
        n = Long.parseLong(argv[i + 2]);
      } catch (NumberFormatException e) {
        return hsExit(usage("N must be a decimal Int#"));
      }
      trailingFrom = i + 3;
    }
    try {
      RtsFlags.applyLaunchProperties();
      RtsFlags.applyEnv();
      progArgs = RtsFlags.parse(
          java.util.Arrays.asList(argv).subList(trailingFrom, argv.length));
    } catch (IllegalStateException e) {
      return hsExit(usage(e.getMessage()));
    }
    int dot = entry.lastIndexOf('.');
    if (dot <= 0 || dot == entry.length() - 1) {
      return hsExit(usage("entry must be Module.name"));
    }
    Info entryInfo;
    Info flushInfo = null;
    Linker linker;
    try (LazyJar lazy = LazyJar.scan(jar, bootJar)) {
      linker = new Linker(lazy);
      if (io) {
        // Union link: the shutdown flush root (when the program
        // exports it) joins main's reachability in this single
        // plan/instantiate/fill pass, sharing one session/CAFs.
        Info[] roots = linker.linkUnion(
            entry.substring(0, dot), entry.substring(dot + 1), 1, List.of(), List.of("lifted"),
            "GHC.Internal.TopHandler", "flushStdHandles", 1, List.of(), List.of("lifted"));
        entryInfo = roots[0];
        flushInfo = roots[1];
      } else {
        entryInfo = linker.link(entry.substring(0, dot), entry.substring(dot + 1), 1, List.of("int"), List.of("int"));
      }
    } catch (Linker.Refused e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: link refused: " + e.getMessage() + " (jar: " + jar + ")");
      return hsExit(Abi.EXIT_LINK);
    } catch (Loader.Rejected | Json.Refused | IOException e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return hsExit(Abi.EXIT_LOAD);
    } catch (LinkageError e) {
      // Residual host linkage failures during link (not the run path) stay on
      // the typed exit-5 contract; Loader.load already maps most of these.
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e);
      return hsExit(Abi.EXIT_LOAD);
    } catch (StackOverflowError e) {
      // Deep module graphs must be work-listed (RC-10); a residual host overflow
      // at link time is still a load failure, never an undocumented exit 1.
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: host StackOverflowError while linking");
      return hsExit(Abi.EXIT_LOAD);
    } catch (RuntimeException e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e);
      return hsExit(Abi.EXIT_LOAD);
    }
    // SLICE F deferred lanes: termios/iconv/libm plus the signal pair bind
    // here, after link and before any run (link-only included, preserving
    // the pinned end state that selection completes even when nothing
    // runs). The scan/link window above never pays for these lanes; any
    // failure keeps the exact startup refusal (never a silent pure run).
    if (profile.equals("native")) {
      try {
        NativeBootstrap.selectNativeAuxiliary();
        NativeBootstrap.selectSignalNative();
      } catch (IllegalStateException e) {
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
        return hsExit(Abi.EXIT_LOAD);
      }
    }
    if (linkOnly) {
      return hsExit(Abi.EXIT_OK);
    }
    if (io) {
      // The direct `--io` CLI is a real program boundary (same as the
      // packaged JarMain/runPackaged path below): capture argv so
      // getProgArgv/getArgs/getProgName observe the program instead of
      // faulting on a null holder. The capture is process-lifetime, never
      // closed mid-run, matching runPackaged; an invalid argv fails fast
      // before driving, exactly like runPackaged.
      final ProgramArgv programArgv;
      try {
        programArgv = ProgramArgv.capture(jar, progArgs);
      } catch (IllegalStateException e) {
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: " + e.getMessage());
        return hsExit(Abi.EXIT_LOAD);
      }
      int status = runIo(jar, entryInfo, flushInfo, fuel, stackLimit, checking, stats, linker,
          programArgv);
      // No delivery here: run() is embeddable (StartupCheck and
      // friends call it in-process) and must never reset/unblock/kill
      // its host. A SIGNAL outcome passes through as
      // SIGNAL_TERMINAL_PENDING for the true outer boundary to claim;
      // embedded hosts must route it to deliverSignalTerminal (or
      // discard it by starting a fresh run, which clears the cell).
      return hsExit(status);
    }
    Fiber f;
    try {
      f = new Fiber(fuel, stackLimit, checking);
    } catch (IllegalArgumentException e) {
      return hsExit(usage(e.getMessage()));
    }
    if (!f.reserve(0, 1)) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: " + f.faultMessage());
      return hsExit(Abi.EXIT_FAULT);
    }
    if (io) {
      f.pushInfo(Stop.frame(0, 1));
    } else {
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = n;
    }
    f.next = entryInfo;
    int status;
    try {
      status = Dispatcher.run(f);
    } catch (StackOverflowError e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: host StackOverflowError, which ADR 0012 forbids");
      return hsExit(Abi.EXIT_FAULT);
    } catch (HeapOverflowExit e) {
      // See Note [Heap-overflow exit]: report only, no fault line.
      DeviceWrite.flushStdout();
      reportHeapOverflow(e.fiber());
      return hsExit(Abi.EXIT_HEAP_OVERFLOW);
    } catch (RuntimeException | Error e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: " + e);
      return hsExit(Abi.EXIT_FAULT);
    }
    if (stats) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: yields=" + f.yields + " frames=" + f.framesPushed + " jvmDirect=" + f.jvmDirectEnters + "/" + f.jvmDirectCommits + "/" + f.jvmDirectAborts);
    }
    if (status != Abi.DONE) {
      return hsExit(classify(f, status, jarBase(jar)));
    }
    if (!io) {
      MallocOps.flushCStdioIfNeeded();
      System.out.println(f.w[0]);
      // CCS prof ways (Slice 7+1): the Int#-entry success path runs the
      // same at-exit .prof seam as the IO lane (mapIoOutcome). Gated:
      // with profiling off the seam writes nothing and records nothing,
      // so non-profiling runs stay byte-identical; a failed report write
      // faults exactly like the IO lane's cleanup failure.
      java.util.List<String> profDiags = new java.util.ArrayList<>();
      ProfReportEmitter.maybeWriteLiveProfAtExit(jarBase(jar), profDiags);
      if (!profDiags.isEmpty()) {
        for (String d : profDiags) {
          MallocOps.flushCStdioIfNeeded();
          System.err.println("ghc-jvm: cleanup: " + d);
        }
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: fault: startup clean but cleanup failed");
        return hsExit(Abi.EXIT_FAULT);
      }
    }
    return hsExit(Abi.EXIT_OK);
  }

  /**
   * Run the packaged program whose entry is the recorded root identity
   * (Goal 0028 packaging): the {@code JarMain} launcher reads {@code
   * META-INF/ghcjvm/entry.json}, binds packaged native assets, then
   * enters here. Links via {@link Linker#linkRoot} (exact identity +
   * declaring module, union flush root, no CLI entry parsing) and drives
   * the SAME {@link #runIo} path as {@code --io}: explicit stack,
   * Loader/Linker validation, normal shutdown. Embeddable like {@link
   * #run}: never delivers a host signal itself; a SIGNAL outcome passes
   * through as {@link #SIGNAL_TERMINAL_PENDING} for the true outer
   * boundary (the launcher's {@code main}) to claim. One active
   * invocation process-wide, same contract as {@link #run}.
   *
   * @param jarPath the packaged jar (program metadata source and argv0)
   * @param rootId the recorded root identity object (entity/unit/module/name/ns, no ord)
   * @param declaringModule the manifest module declaring the root
   * @param profile {@code "pure"} or {@code "native"} (native binds lanes + signal pair)
   * @param args program arguments (argv0 excluded; argv0 is the jar path)
   */
  static int runPackaged(
      String jarPath, Map<String, Object> rootId, String declaringModule,
      String profile, String[] args) {
    // Wave 35C: the packaged path owns one central-directory scan; entry
    // metadata comes from the caller's view when it already holds one
    // (JarMain shares its scan instead of reopening the jar).
    // As in JarMain, jar_read covers the scan only. The jar itself stays
    // open for lazy entry reads during metadata parsing and linking.
    try {
      LazyJar lazy;
      StartupTimings.Scope jarReadPhase = StartupTimings.begin("jar_read");
      try {
        lazy = LazyJar.scan(jarPath);
      } finally {
        jarReadPhase.close();
      }
      try (lazy) {
        return runPackaged(lazy, jarPath, rootId, declaringModule, profile, args);
      }
    } catch (IOException e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return hsExit(Abi.EXIT_LOAD);
    } catch (RuntimeException e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e);
      return hsExit(Abi.EXIT_LOAD);
    }
  }

  /**
   * Wave 35C shared-scan packaged entry: links from the caller's already
   * open {@link LazyJar} (no second central-directory scan, no eager
   * inflation). The jar stays open through {@link #linkRoot} — planning
   * caches every byte it needs — and the caller closes it afterwards.
   * Uses {@link Abi#DEFAULT_STACK_LIMIT}.
   */
  static int runPackaged(
      LazyJar lazy, String jarPath, Map<String, Object> rootId, String declaringModule,
      String profile, String[] args) {
    return runPackaged(lazy, jarPath, rootId, declaringModule, profile, args,
        Abi.DEFAULT_STACK_LIMIT);
  }

  /**
   * Packaged entry with an explicit stack limit in slots per lane (the
   * ``+RTS -K<size>`` lane: {@code JarMain} passes the validated
   * {@code -Dghcjvm.rts.stackLimit} value here) and the embedded
   * allocation-limit grace. A non-positive limit refuses fail-closed
   * with {@link Abi#EXIT_LOAD} before touching the jar; the limit
   * otherwise flows to the same explicit-stack {@link #runIo} path as
   * {@link Abi#DEFAULT_STACK_LIMIT}.
   */
  static int runPackaged(
      LazyJar lazy, String jarPath, Map<String, Object> rootId, String declaringModule,
      String profile, String[] args, int stackLimit) {
    return runPackaged(lazy, jarPath, rootId, declaringModule, profile, args, stackLimit,
        Scheduler.EMBEDDED_ALLOC_LIMIT_GRACE);
  }

  /**
   * Packaged entry with an explicit stack limit and an explicit
   * allocation-limit grace in bytes (the ``+RTS -xq<size>`` lane:
   * {@code JarMain} passes the validated block-rounded
   * {@code -Dghcjvm.rts.allocLimitGrace} value here, beside the stack
   * limit). A grace below one pinned block refuses fail-closed with
   * {@link Abi#EXIT_LOAD} before touching the jar; the grace
   * otherwise flows to {@link #runIo} and is retained immutably by
   * the owning scheduler.
   */
  static int runPackaged(
      LazyJar lazy, String jarPath, Map<String, Object> rootId, String declaringModule,
      String profile, String[] args, int stackLimit, long allocLimitGrace) {
    signalTerminalRequest = null;
    if (stackLimit <= 0) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: stack limit must be positive: " + stackLimit);
      return hsExit(Abi.EXIT_LOAD);
    }
    if (allocLimitGrace < JarMain.ALLOC_LIMIT_GRACE_BLOCK_BYTES) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: allocation-limit grace must be at least one block (4096 bytes): "
          + allocLimitGrace);
      return hsExit(Abi.EXIT_LOAD);
    }
    long fuel = Abi.DEFAULT_FUEL;
    if (!profile.equals("pure") && !profile.equals("native")) {
      return hsExit(usage("profile must be pure|native"));
    }
    if (profile.equals("native")) {
      StartupTimings.Scope nativePhase = StartupTimings.begin("rts_init");
      try {
        // SLICE F: Hello-critical lanes bind here; termios/iconv/libm plus
        // the signal pair follow after link, before the run (below) — the
        // signal pair must never bind before the auxiliary lanes.
        NativeBootstrap.selectNativeCritical();
      } catch (IllegalStateException e) {
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
        return hsExit(Abi.EXIT_LOAD);
      } finally {
        nativePhase.close();
      }
    }
    // Program argv capture (argv0 = jar path, program args only): fail
    // fast and loud on invalid argv before linking; the holder is
    // retained on the scheduler through teardown (never closed mid-run).
    ProgramArgv programArgv;
    try {
      programArgv = ProgramArgv.capture(jarPath, List.of(args));
    } catch (IllegalStateException e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: " + e.getMessage());
      return hsExit(Abi.EXIT_LOAD);
    }
    Info entryInfo;
    Info flushInfo;
    Linker linker;
    // Central-directory scan already done by the caller: zero entry
    // inflation up front. Manifests and reachable classes inflate on demand
    // inside the scopes below; planning caches every byte it needs, so the
    // caller may close the jar once linkRoot returns.
    try {
      StartupTimings.Scope metadataPhase = StartupTimings.begin("metadata_parse");
      try {
        linker = new Linker(lazy);
      } finally {
        metadataPhase.close();
      }
      StartupTimings.Scope linkPhase = StartupTimings.begin("reachability_linking");
      try {
      Info[] roots = linker.linkRoot(
          rootId, declaringModule, 1, List.of(), List.of("lifted"));
      entryInfo = roots[0];
      flushInfo = roots[1];
      } finally {
        linkPhase.close();
      }
    } catch (Linker.Refused e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: link refused: " + e.getMessage()
          + " (jar: " + jarPath + ")");
      return hsExit(Abi.EXIT_LINK);
    } catch (Loader.Rejected | Json.Refused e) {
      // Wave 35C: the caller owns the jar view, so fetch failures already
      // surface as Loader.Rejected (load failed, exit 5); no raw
      // IOException escapes the lazy link path.
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return hsExit(Abi.EXIT_LOAD);
    } catch (LinkageError e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e);
      return hsExit(Abi.EXIT_LOAD);
    } catch (StackOverflowError e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: host StackOverflowError while linking");
      return hsExit(Abi.EXIT_LOAD);
    } catch (RuntimeException e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: load failed: " + e);
      return hsExit(Abi.EXIT_LOAD);
    }
    // SLICE F deferred lanes (see run()): termios/iconv/libm plus the
    // signal pair bind after link, before the run. Same refusal contract
    // as the early selection above (fail-closed, never silent pure).
    if (profile.equals("native")) {
      try {
        NativeBootstrap.selectNativeAuxiliary();
        NativeBootstrap.selectSignalNative();
      } catch (IllegalStateException e) {
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: native profile selection failed: " + e.getMessage());
        return hsExit(Abi.EXIT_LOAD);
      }
    }
    int status = runIo(
        jarPath, entryInfo, flushInfo, fuel, stackLimit, false, false, linker, programArgv,
        allocLimitGrace);
    // No delivery here: see run(). SIGNAL passes through as PENDING.
    return hsExit(status);
  }

  /**
   * Mutable root-drive cursor for {@link #awaitForeignRoot} (Goal 0028
   * cancel-drive): the shared step count plus the terminal step flag the
   * SR1 guard reads. Package-visible for the {@code W1SchedAcceptBridge}
   * cancel-drive probes, which enter the real wait-beat loop at the
   * documented pre-state (run queue idle, {@code more == false}).
   */
  static final class DriveState {
    int steps;
    boolean more;
  }

  /**
   * In-process sentinel: runIo finished cleanup for a SIGNAL exit and the
   * outer CLI boundary must deliver it. Never a real exit status, never
   * mapped in-process.
   */
  static final int SIGNAL_TERMINAL_PENDING = Integer.MIN_VALUE;

  /**
   * Process-owned pending signal terminal, published by runIo alongside
   * {@link #SIGNAL_TERMINAL_PENDING} and consumed once by {@link
   * #deliverSignalTerminal} at a true outer boundary ({@link #main} or
   * the packaged JarMain). Cleared at every runIo start so a pending
   * cell can never leak across repeated embedded invocations.
   * Volatile: written before runIo returns, read after the carrier
   * unbind.
   */
  static volatile RuntimeExitControl.Request signalTerminalRequest;
  static volatile String activeProgramName = "ghc-jvm";
  static volatile long lastRootBytesAllocated;

  /** Mutable outcome of one --io bootstrap attempt (Goal 0024 D2/D5). Package-visible for {@code MainAttachCheck} outcome-precedence pins. */
  static final class IoOutcome {
    boolean owned;
    Throwable loopCause;
    boolean guardBreach;
    RuntimeExitControl.Request exitRequest;
    boolean saved;
    boolean snapshotFailed;
    String snapshotDiag;
    int lastReturned;
    FiberState state;
    String fault;
    // Typed heap-overflow evidence copied from the fiber at snapshot time
    // (see Note [Heap-overflow exit]); the fault text above never decides.
    boolean heapOverflow;
    boolean uncaught;
    Integer exitCode;
    Object payload;
    final java.util.List<String> cleanupDiags = new java.util.ArrayList<>();
  }

  /**
   * Bootstrap event attach (sched-repair review). Returns 0 on success.
   * Checked and unchecked attach faults (selector/provider init throws
   * either) map to the typed status-4 diagnostic path — never an uncaught
   * host trace. On failure, acquired services are closed through the
   * existing {@link Scheduler#shutdown} (safe pre-root: null-guarded
   * services, empty registry); the primary diagnostic is preserved if
   * cleanup also fails. A failed {@code NioWait} constructor's unpublished
   * partial resources are its own constructor repair, not Main's.
   * Package-visible for {@code MainAttachCheck}.
   */
  static int attachEvents(Scheduler s) {
    try {
      StartupEvents.attach(s);
      return 0;
    } catch (java.io.IOException e) {
      return attachFailed(s, "event manager unavailable: " + e.getMessage());
    } catch (RuntimeException | Error e) {
      return attachFailed(s, "event manager unavailable: " + e);
    }
  }

  /**
   * SLICE F phased attach, timers half: attaches only the real-mode {@link
   * TimerService} (pure allocation, no OS channels). Same typed status-4
   * failure mapping as {@link #attachEvents}. Package-visible for the
   * checks.
   */
  static int attachTimersOnly(Scheduler s) {
    try {
      StartupEvents.attachTimers(s);
      return 0;
    } catch (RuntimeException | Error e) {
      return attachFailed(s, "event manager unavailable: " + e);
    }
  }

  /**
   * SLICE F phased attach, NIO half: creates and attaches the sandboxed
   * {@code NioWait} device (the {@code Selector}/{@code Pipe} pair) at the
   * last responsible moment before the run. Same typed status-4 failure
   * mapping as {@link #attachEvents} (checked and unchecked faults alike).
   * Package-visible for the checks.
   */
  static int attachNioOnly(Scheduler s) {
    try {
      StartupEvents.attachNio(s);
      return 0;
    } catch (java.io.IOException e) {
      return attachFailed(s, "event manager unavailable: " + e.getMessage());
    } catch (RuntimeException | Error e) {
      return attachFailed(s, "event manager unavailable: " + e);
    }
  }

  private static int attachFailed(Scheduler s, String detail) {
    MallocOps.flushCStdioIfNeeded();
    System.err.println("ghc-jvm: fault: " + detail);
    if (s != null) {
      try {
        s.shutdown();
      } catch (Throwable t) {
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: cleanup failed during event attach: " + t);
      }
    }
    return Abi.EXIT_FAULT;
  }

  /**
   * Create the startup root OS-bound and attach the main task (Goal 0028
   * Hello slice). Closes D-STARTUP-BIND for the synthetic --io bootstrap:
   * a native threaded main is bound (RtsMain:74-77, RtsAPI:563-564,
   * Schedule:2696-2705). The startup carrier thread is the main task
   * carrier in this single-capability bootstrap. Precheck, root creation,
   * attach, and install publish in one {@link RtsLock#LOCK} window with
   * all fallible prerequisites validated first, so a duplicate start
   * refuses without leaking an extra READY root (lock order RtsLock -&gt;
   * task monitor). Package-visible for {@code BoundMainStartupCheck}.
   */
  static Fiber startBoundRoot(
      Scheduler s, long fuel, int stackLimit, boolean checking, Info entry) {
    if (s == null) {
      throw new NullPointerException("startBoundRoot scheduler");
    }
    if (fuel <= 0 || stackLimit <= 0) {
      throw new IllegalArgumentException("fuel and stack limit must be positive");
    }
    if (entry == null) {
      throw new IllegalArgumentException("startBoundRoot entry");
    }
    if (Thread.currentThread().isVirtual()) {
      throw new IllegalStateException("startBoundRoot: startup carrier must be a platform thread");
    }
    synchronized (RtsLock.LOCK) {
      if (s.mainTask() != null) {
        throw new IllegalStateException("startBoundRoot: main task already started");
      }
      Fiber f = s.newRoot(0, fuel, stackLimit, checking, entry, true);
      BoundTask main = new BoundTask();
      main.attach(f, Thread.currentThread());
      s.installMainTask(main);
      return f;
    }
  }

  /**
   * Synthetic single-capability --io bootstrap (Goal 0024 D2/D3-final/D4/
   * D5). Builds Scheduler(1), spawns the configured root, runs the guarded
   * self-binding stepCapability(0) loop (100000-step cap), snapshots the
   * outcome BEFORE cleanup, then drains/shuts down under the owned carrier
   * only. No pre-bind, step(), runUntilIdle, or pump. Outer-finally always
   * unbinds; bind conflicts never drain another owner. Package-visible for
   * {@code MainAttachCheck}.
   */
  static int runIo(
      String jar, Info entryInfo, Info flushInfo, long fuel, int stackLimit, boolean checking,
      boolean stats, Linker linker, ProgramArgv programArgv) {
    return runIo(jar, entryInfo, flushInfo, fuel, stackLimit, checking, stats, linker,
        programArgv, Scheduler.EMBEDDED_ALLOC_LIMIT_GRACE);
  }

  /**
   * Same {@code --io} bootstrap with an explicit allocation-limit
   * grace in bytes (the packaged {@code +RTS -xq<size>} lane: the
   * validated value arrives beside the stack limit through
   * {@link #runPackaged}). The grace is retained immutably by the
   * scheduler constructed here; the legacy overload above supplies
   * the embedded 300 KiB default.
   */
  static int runIo(
      String jar, Info entryInfo, Info flushInfo, long fuel, int stackLimit, boolean checking,
      boolean stats, Linker linker, ProgramArgv programArgv, long allocLimitGrace) {
    StartupTimings.Scope rtsInitPhase = StartupTimings.begin("rts_init");
    Scheduler s;
    Fiber f;
    try {
      try {
        s = new Scheduler(1, allocLimitGrace);
      } catch (RuntimeException e) {
        MallocOps.flushCStdioIfNeeded();
        System.err.println("ghc-jvm: fault: " + e);
        return Abi.EXIT_FAULT;
      }
      // Goal 0024 weak family: the snapshot taker reads program statics
      // from the attached linker. (The non-io path has no Scheduler, so
      // weak passes need --io context; explicit finalize stays available.)
      s.attachProgram(linker);
      // Belch program-name metadata (default-hook "prog: " prefix source).
      s.programName = jarBase(jar);
      activeProgramName = s.programName;
      // Captured argv retained for the whole run (null when uncaptured).
      s.programArgv = programArgv;
      try {
        f = startBoundRoot(s, fuel, stackLimit, checking, entryInfo);
      } catch (IllegalArgumentException e) {
        return usage(e.getMessage());
      }
      // Root validated first: invalid fuel/stack-limit returns usage before
      // any event resource exists (sched-repair review). Attach faults map
      // to the typed status-4 path with bootstrap cleanup. SLICE F: timers
      // attach here; the Selector/Pipe pair follows immediately pre-run
      // (see below), so the startup window never pays for NIO channels.
      int attached = attachTimersOnly(s);
      if (attached != 0) {
        return attached;
      }
    } finally {
      rtsInitPhase.close();
    }
    // SLICE F deferred NIO: Selector/Pipe init at the last responsible
    // moment — after link, argv capture, and timers, immediately before the
    // first dispatch step (the first point any fiber could block). Same
    // typed status-4 failure mapping as the eager path; nothing between
    // the timers attach above and this point touches the scheduler.
    int nioAttached = attachNioOnly(s);
    if (nioAttached != 0) {
      return nioAttached;
    }
    IoOutcome o = new IoOutcome();
    StartupTimings.Scope shutdownPhase = null;
    try {
      try {
        DriveState d = new DriveState();
        int stepCap = stepCap();
        boolean stopOnRootDone = isFastRuntime();
        StartupTimings.Scope runMainPhase =
            StartupTimings.begin("haskell_run_main_io");
        try {
          while (d.steps < stepCap
              && s.exitRequest == null
              && (!stopOnRootDone || f.state != FiberState.DONE)) {
            // Wave 29U: chained single-lock batch — up to stepCap - d.steps
            // hops per driver round-trip (D-114: steps + ran <= stepCap).
            int ran = s.stepCapabilityBatch(0, f, stopOnRootDone, stepCap - d.steps);
            d.more = ran > 0;
            if (ran == 0) {
              break;
            }
            d.steps += ran;
          }
          if (!stopOnRootDone || f.state != FiberState.DONE) {
            awaitForeignRoot(s, f, d);
          }
          if (d.steps >= stepCap
              && d.more
              && (!stopOnRootDone || f.state != FiberState.DONE)
              && !s.caps.get(0).runq.isEmpty()) {
            // 100000 successes executed with work still pending: breach without
            // executing step 100001 (SR1; frozen cap is exactly 100000).
            o.guardBreach = true;
          }
        } catch (Throwable t) {
          o.loopCause = t;
        } finally {
          runMainPhase.close();
        }
        if (ownedBySelf(s)) {
          try {
            takeSnapshot(s, f, o);
            o.saved = true;
          } catch (Throwable t) {
            o.snapshotFailed = true;
            o.snapshotDiag = "snapshot failed: " + t;
          }
        }
        // An uncaught Haskell raise also sets Fiber.fault. Follow the
        // USER outcome precedence of mapIoOutcome, then settle its
        // payload here before flushing Haskell handles: either a lazy
        // ErrorCall message (forced cell-by-cell by the terminal) or a
        // genuine outer SomeException with a linked renderer (rendered
        // by that renderer inside the same terminal). Settling can
        // itself perform buffered IO or raise a replacement exception.
        // ExitCode precedence is untouched above (o.exitCode gates both
        // forks), as are the handler mask, step-cap fallback, and the
        // flush that follows.
        if (ownedBySelf(s)
            && o.saved
            && o.uncaught
            && o.loopCause == null
            && !o.guardBreach
            && o.exitCode == null
            && s.exitRequest == null
            && d.steps < stepCap
            && (hasLazyErrorCallMessage(o.payload)
                || hasRenderableOuterSomeException(o.payload, linker))) {
          DriveState td = new DriveState();
          td.steps = d.steps;
          try {
            MallocOps.AdjustorTerminalCode code =
                MallocOps.newAdjustorTerminalCode(HsException.USER);
            Fiber tf;
            synchronized (RtsLock.LOCK) {
              // The terminal entry consumes its own frame. Leave the
              // Stop frame below it, exactly as for a callback terminal.
              // Publish the full handoff before a carrier can dequeue it.
              tf = s.newRoot(0, fuel, stackLimit, checking, Stop.frame(0, 1), false);
              // See Note [Terminal exception masks] in MallocOps.
              tf.mask = MallocOps.AdjustorTerminalCode.handlerMask(f.mask);
              if (tf.reserve(0, 1)) {
                tf.pushInfo(code.frame());
                tf.writeHandoffRef0(o.payload);
                tf.next = (o.payload instanceof Thunk || o.payload instanceof ApStack)
                    ? ReEnter.frame() : code.frame();
              }
            }
            driveFlushLoop(s, tf, d, td, stepCap, stopOnRootDone, null);
            if (flushBreach(td.steps >= stepCap, d, td, tf, stopOnRootDone, s)) {
              o.cleanupDiags.add("lazy ErrorCall terminal step cap exhausted");
            } else if (s.exitRequest != null
                && s.exitRequest.kind() == RuntimeExitControl.Kind.EXIT
                && s.exitRequest.value() == TopHandler.EXIT_UNCAUGHT) {
              ProfReportEmitter.emitUncaughtToStderr(f);
            }
          } catch (Throwable t) {
            o.cleanupDiags.add("lazy ErrorCall terminal failed: " + t);
          }
        }
        // Pinned shutdown order (RtsStartup.c:628-650, :813-819): the
        // actual compiled GHC.Internal.TopHandler.flushStdHandles IO
        // (TopHandler.hs:253-270: flushes BOTH stdout/stderr with its
        // exception/finalizer semantics; normal runMainIO does not
        // itself flush, TopHandler.hs:105) runs BEFORE
        // event-manager/scheduler teardown, on the same live session:
        // same Scheduler, same CAFs, same global state. Its Info
        // comes from the union pre-execution link (no second link:
        // re-linking re-instantiates and trips double-build guards).
        // A null flushInfo (binding absent from the jar metadata)
        // skips flushing with a stats-only note: closure-absent
        // programs keep behaving exactly as before this slice (known
        // limitation, not a fault). The flush shares main's
        // 100000-step SR1 cap (steps keeps counting) and the same
        // fuel/stack-limit/checking root shape. On a clean main the
        // flush outcome is adopted (EPIPE-silent and uncaught rules
        // flow through the same mapIoOutcome); after a failed main
        // the flush is best-effort and never masks the primary
        // outcome (cap exhaustion included: diagnostic only).
        shutdownPhase = StartupTimings.begin("shutdown");
        if (flushInfo == null) {
          if (stats) {
            MallocOps.flushCStdioIfNeeded();
            System.err.println("ghc-jvm: no flushStdHandles closure; skip shutdown flush");
          }
        } else if (ownedBySelf(s)
            && o.loopCause == null
            && !o.guardBreach
            && (s.exitRequest == null || !s.exitRequest.fast())) {
          // Fast exit skips the compiled flush entirely (native fast skips
          // hs_exit_); safe exit runs it with overtake checks below.
          RuntimeExitControl.Request exitReq = s.exitRequest;
          boolean mainClean = o.saved
              && o.lastReturned == Abi.DONE
              && o.state == FiberState.DONE
              && o.fault == null
              && !o.uncaught;
          try {
            Fiber ff = s.newRoot(0, fuel, stackLimit, checking, flushInfo, false);
            DriveState fd = new DriveState();
            fd.steps = d.steps;
            driveFlushLoop(s, ff, d, fd, stepCap, stopOnRootDone, exitReq);
            boolean breach = flushBreach(fd.steps >= stepCap, d, fd, ff, stopOnRootDone, s);
            if (breach && mainClean) {
              o.guardBreach = true;
            } else if (breach) {
              o.cleanupDiags.add("post-failure flush step cap exhausted");
            } else if (mainClean) {
              takeSnapshot(s, ff, o);
            } else {
              IoOutcome fo = new IoOutcome();
              takeSnapshot(s, ff, fo);
              if (!(fo.lastReturned == Abi.DONE
                  && fo.state == FiberState.DONE
                  && fo.fault == null
                  && !fo.uncaught)) {
                o.cleanupDiags.add("post-failure flush did not complete clean: status="
                    + fo.lastReturned + " state=" + fo.state
                    + (fo.fault == null ? "" : " fault=" + fo.fault));
              }
            }
          } catch (Throwable t) {
            if (mainClean) {
              o.loopCause = t;
            } else {
              o.cleanupDiags.add("post-failure flush threw: " + t);
            }
          }
        }
      } finally {
        boolean owned = ownedBySelf(s);
        o.owned = owned;
        // W19-2: drain coalesced stdout before teardown on every runIo
        // outcome (normal, fault, signal, breach): the lanes are still
        // alive here, and the Haskell flushStdHandles (when it ran) already
        // ordered Handle bytes ahead of this drain. A drain failure only
        // lands in this thread's DeviceErrno cell: EPIPE there is as silent
        // as the native silent-exit rule (no message, status from the
        // already-snapshotted outcome).
        DeviceWrite.flushStdout();
        if (owned) {
          if (!o.saved) {
            try {
              takeSnapshot(s, f, o);
              o.saved = true;
            } catch (Throwable t) {
              o.snapshotFailed = true;
              o.snapshotDiag = "snapshot failed: " + t;
            }
          }
          try {
            s.drainOwnerInbox(s.caps.get(0));
          } catch (Throwable t) {
            o.cleanupDiags.add("drain failed: " + t);
          }
          try {
            s.shutdown();
          } catch (Throwable t) {
            o.cleanupDiags.add("shutdown failed: " + t);
          }
          // bound-stop68: a bound carrier that refused shutdown
          // quiescence (wedged in native code) may still dispatch
          // Haskell state, so the global C-finalizer drain is gated
          // off fail-closed and the live carriers are named here.
          if (!s.shutdownLiveBoundCarriers().isEmpty()) {
            o.cleanupDiags.add(
                "bound carriers still live at shutdown: " + s.shutdownLiveBoundCarriers());
          }
          // Safe-exit C-finalizer drain (native hs_exit_ order: flush,
          // stop, active C finalizers, then status). Fast skips it.
          // Overtake-aware: a newer request abandons remaining cleanup.
          // Bound-stop68: skipped entirely until live bound carriers
          // quiesce (see {@link Scheduler#quiesceBoundCarriers}).
          RuntimeExitControl.Request termReq = s.exitRequest;
          if (s.shutdownBoundQuiesced()
              && ((termReq != null && !termReq.fast())
                  || (termReq == null && isFastRuntime()))) {
            drainCFinalizersOnce(s, o, termReq);
            termReq = s.exitRequest;
          }
          o.exitRequest = termReq;
        }
      }
      if (o.exitRequest != null && o.exitRequest.kind() == RuntimeExitControl.Kind.SIGNAL) {
        // Real signal terminal: cleanup done, carrier unbinds in the
        // finally below; the outer CLI boundary delivers after that.
        // In-process mapping must never see (or pretend) this outcome.
        if (stats) {
          MallocOps.flushCStdioIfNeeded();
          System.err.println("ghc-jvm: yields=" + f.yields + " frames=" + f.framesPushed + " jvmDirect=" + f.jvmDirectEnters + "/" + f.jvmDirectCommits + "/" + f.jvmDirectAborts);
        }
        printCleanupDiags(o);
        signalTerminalRequest = o.exitRequest;
        lastRootBytesAllocated = Math.max(0L, -f.allocCounter.get());
        return SIGNAL_TERMINAL_PENDING;
      }
      lastRootBytesAllocated = Math.max(0L, -f.allocCounter.get());
      return mapIoOutcome(jar, f, o, stats);
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        if (shutdownPhase != null) shutdownPhase.close();
      }
    }
  }

  /**
   * Wait-beat loop for a run-queue-idle root: take one {@link
   * #waitForeignRoot} beat per iteration and re-step after every hold,
   * charging each successful dispatch to the shared 100000-step SR1 cap
   * in {@code d}. Terminal {@code d.more} keeps the exact meaning the
   * SR1 guard reads (set only by the last step). Package-visible: the
   * {@code W1SchedAcceptBridge} cancel-drive probes enter here at the
   * documented pre-state instead of duplicating the caller path.
   */
  static void awaitForeignRoot(Scheduler s, Fiber f, DriveState d) {
    awaitForeignRoot(s, f, d, null);
  }

  /**
   * Post-main shutdown-flush drive: the production flush loop runIo
   * executes after the main drive (same SR1 step cap, shared
   * terminal flag). Resets both drive flags, steps the flush fiber to
   * the cap, waits foreign roots, and folds the flush steps back into
   * the shared cursor. Package-visible: the real drive/flush path calls
   * this, and the tier-1 D-154 regression probe enters here (never a
   * hand-rolled reset) to prove the production code itself clears a
   * stale main-drive flag before a zero-trip flush loop.
   */
  static void driveFlushLoop(Scheduler s, Fiber ff, DriveState d, DriveState fd,
      int stepCap, boolean stopOnRootDone, RuntimeExitControl.Request exitReq) {
    // D-154: a flush that never steps must not count the main
    // drive's stale `d.more`. The main drive may end at stepCap
    // with its root DONE (stopOnRootDone) and `d.more == true`
    // from its last step; the flush loop below runs 0 times
    // (`fd.steps >= stepCap` on entry) and `flushBreach` would
    // read the stale flag as a flush breach. Reset the shared
    // terminal flag (and the fresh flush drive flag) so a breach
    // requires actual flush progress: D-114 still fires when the
    // cap is crossed inside the flush loop (`d.more`) or its
    // foreign wait (`fd.more` via awaitForeignRoot).
    d.more = false;
    fd.more = false;
    while (fd.steps < stepCap
        && s.exitRequest == exitReq
        && (!stopOnRootDone || ff.state != FiberState.DONE)
        && (d.more = s.stepCapability(0))) {
      fd.steps++;
    }
    if (!stopOnRootDone || ff.state != FiberState.DONE) {
      awaitForeignRoot(s, ff, fd, exitReq);
    }
    d.steps = fd.steps;
  }

  /**
   * D-114: the flush step-cap breach guard reads the terminal step flag
   * from BOTH the main drive and the foreign-wait drive. A step cap
   * crossed inside the foreign wait stores its last {@code stepCapability}
   * result on {@code fd.more}; checking only {@code d.more} would miss
   * the breach. Package-visible for the tier-1 regression probe.
   */
  static boolean flushBreach(boolean capped, DriveState d, DriveState fd, Fiber ff,
      boolean stopOnRootDone, Scheduler s) {
    boolean more = d.more || (fd != null && fd.more);
    return capped && more && (!stopOnRootDone || ff.state != FiberState.DONE)
        && !s.caps.get(0).runq.isEmpty();
  }

  /**
   * Pure-performance fast path (Perf Wave 9-6 Part A), committed on
   * (w271-s3a): completes the w263b-02 retirement {@link
   * Scheduler#isFastRuntime} already folded, so the root-drive step cap
   * and stop-on-root-done no longer depend on the retired startup
   * property being armed (the {@code -cp ghcjvm.rts.Main} lane never
   * arms it, which capped concurrent roots at the 100k-step slow lane).
   * Never a permission check: Loader/FFI verification still reads
   * {@code ghcjvm.allowUserFfi} alone.
   */
  static boolean isFastRuntime() {
    return true;
  }

  private static int stepCap() {
    return isFastRuntime() ? 20_000_000 : 100_000;
  }

  /**
   * Identity-aware wait: breaks early only when the published exit request
   * differs from {@code active} (overtake). A pre-existing safe request
   * still waits normally; only a NEWER request terminates the wait.
   */
  static void awaitForeignRoot(
      Scheduler s, Fiber f, DriveState d, RuntimeExitControl.Request active) {
    // SAFE-foreign rootdrive: the step loop ends when no run-queue
    // work remains, but the root may be BLOCKED on a live foreign
    // lane whose completion re-enqueues it. Wait (drain + re-step)
    // until the root is terminal; any other idle-nonterminal root
    // still faults at mapping below.
    int stepCap = stepCap();
    boolean stopOnRootDone = isFastRuntime();
    for (;;) {
      while (d.steps < stepCap && !d.more && s.exitRequest == active && waitForeignRoot(s, f)) {
        while (d.steps < stepCap
            && s.exitRequest == active
            && (!stopOnRootDone || f.state != FiberState.DONE)
            && (d.more = s.stepCapability(0))) {
          d.steps++;
        }
        if (stopOnRootDone && f.state == FiberState.DONE) {
          return;
        }
      }
      if (stopOnRootDone && f.state == FiberState.DONE) {
        return;
      }
      if (d.steps >= stepCap || d.more) {
        return;
      }
      // Cancel-drive release guard: the beat releases on a cancelled
      // timer whose wake is posted-but-unapplied (C3b), and on every
      // other idle root. A posted wake can still complete a root
      // BLOCKED behind the cancelled waiter, so drain the owner inbox
      // and re-step before releasing: only a pass with no dispatch
      // releases. Each dispatch charges the shared SR1 cap and
      // re-enters the beat, since fresh waits may hold again. A
      // cleanup drain after the snapshot could not repair the verdict;
      // this one precedes it. Drain/dispatch run outside RtsLock, as
      // in the beat.
      // Overtake: an exit that arrived at the false-wait/
      // cancel-release boundary ends the wait NOW. The release
      // guard below must not drain or dispatch unrelated Haskell
      // work up to the cap after a NEWER request published; the
      // caller re-reads s.exitRequest and terminates instead. The
      // final re-step loop is identity-gated for the same reason:
      // an exit published mid-drain stops further dispatch,
      // including safe-flush overtake.
      if (s.exitRequest != active) {
        return;
      }
      boolean progressed = false;
      s.drainOwnerInbox(s.caps.get(0));
      while (d.steps < stepCap
          && s.exitRequest == active
          && (!stopOnRootDone || f.state != FiberState.DONE)
          && (d.more = s.stepCapability(0))) {
        d.steps++;
        progressed = true;
      }
      if (stopOnRootDone && f.state == FiberState.DONE) {
        return;
      }
      if (!progressed && s.serviceIdleAllowUserFfi(f)) {
        while (d.steps < stepCap
            && s.exitRequest == active
            && (!stopOnRootDone || f.state != FiberState.DONE)
            && (d.more = s.stepCapability(0))) {
          d.steps++;
          progressed = true;
        }
        if (stopOnRootDone && f.state == FiberState.DONE) {
          return;
        }
      }
      if (!progressed) {
        return;
      }
    }
  }

  /**
   * One foreign-wait beat for a run-queue-idle root. Returns true when
   * the root is BLOCKED on a live foreign lane (row-specific until a
   * generic pending registry exists) or its scheduler owns a pending
   * timer (owned-handle scan, child timers included) after draining
   * the owner inbox, so the caller re-steps; false otherwise. The wait
   * ends when the lane completes (re-enqueue), the timer fires
   * (re-enqueue via the re-step poll ingress), faults (DONE via owner
   * cleanup), or dies (DONE via owner cleanup). No product timeout is
   * invented here: bounding a stuck launch is the external driver's
   * job (process timeouts, supervision caps), not product semantics,
   * and the first-use bind path (library load plus probes) is cold
   * work the product must not pretend is bounded. Runs on the bound
   * carrier; the drain is owner-legal. Package-visible test seam.
   */
  static boolean waitForeignRoot(Scheduler s, Fiber f) {
    // Scheduler-owned fd/safeio/strerror/timer pending holds an idle NONTERMINAL root
    // only: a DONE root with a never-ready forked child must still complete
    // (shutdown detaches the children); otherwise Main would wait
    // forever past main completion. Unrelated schedulers' requests
    // never hold this root (hasPendingFor is scheduler-scoped; the
    // timer scan is service-scoped via edge.resource == s.timers()).
    // Timer pending is owned-handle persistence, NOT edge BLOCKED state:
    // selection settles the edge before posting, so an edge-list
    // predicate would misread the in-flight completion gap. The
    // handle/token (blockedOn/waitToken) persists until the owner
    // applyWake/close-apply clears it, and the root holds across that
    // whole gap regardless of edge state or posted flags: a selected
    // completion (fired, cancelled, or closed) is still pending until
    // the owner applies it. Due timers fire via the caller's re-step
    // poll ingress.
    boolean waiting;
    synchronized (RtsLock.LOCK) {
      waiting =
          (f.state == FiberState.BLOCKED
                  && (f.blockedOn instanceof StrerrorOps.StrerrorLane
                      || f.blockedOn instanceof FdWaitOps.FdWaitLane
                      || f.blockedOn instanceof SafeIoOps.SafeIoLane
                      || f.blockedOn instanceof OpenRequestOps.OpenLane
                      || f.blockedOn instanceof ProcessWaitOps.ProcessLane
                      || f.blockedOn instanceof SignalWaitOps.SignalLane
                      || f.blockedOn instanceof BoundEntryOps.Lane
                      || f.blockedOn instanceof SemaphoreWaitOps.SemaphoreLane
                      || f.blockedOn instanceof OfdWaitOps.OfdLane))
              || (f.state != FiberState.DONE && FdWaitOps.hasPendingFor(s))
              || (f.state != FiberState.DONE && SafeIoOps.hasPendingFor(s))
              || (f.state != FiberState.DONE && OpenRequestOps.hasPendingFor(s))
              || (f.state != FiberState.DONE && ProcessWaitOps.hasPendingFor(s))
              || (f.state != FiberState.DONE && SignalWaitOps.hasPendingFor(s))
              || (f.state != FiberState.DONE && SemaphoreWaitOps.hasPendingFor(s))
              || (f.state != FiberState.DONE && OfdWaitOps.hasPendingFor(s))
              // D-127: a sibling fiber linked on the strerror lane holds the
              // idle foreign wait too, even when the root itself is not
              // blocked on strerror.
              || (f.state != FiberState.DONE && StrerrorOps.hasPendingFor(s))
              // Check the whole registry only if no foreign lane holds the root.
              || (f.state != FiberState.DONE && s.timers() != null
                  && s.hasUnmaskedTimerWaiter(s.timers()));
    }
    if (!waiting) {
      return false;
    }
    s.parkForRootMessage(1_000_000L);
    s.signalIngress.pollIngress();
    s.drainOwnerInbox(s.caps.get(0));
    return true;
  }

  /**
   * Safe-exit active C-finalizer drain: take-and-clear each registered
   * weak's C finalizers exactly once (takeover: a second take observes
   * empty) and run them newest-first. Overtake-aware: abandons remaining
   * entries when a newer exit request publishes. Failures are cleanup
   * diagnostics, never masking the requested status; this drains C
   * finalizers only, not every Haskell finalizer.
   */
  static void drainCFinalizersOnce(
      Scheduler s, IoOutcome o, RuntimeExitControl.Request active) {
    for (Weak w : Weak.snapshotRegistry()) {
      if (s.exitRequest != active) {
        o.cleanupDiags.add("exit overtake during C-finalizer drain; remaining skipped");
        return;
      }
      java.util.List<Weak.CFinalizer> due;
      try {
        due = Weak.takeCFinalizers(w);
      } catch (Throwable t) {
        o.cleanupDiags.add("C-finalizer take failed: " + t);
        continue;
      }
      if (due.isEmpty()) {
        continue;
      }
      try {
        Weak.runCFinalizers(due);
      } catch (Throwable t) {
        o.cleanupDiags.add("C finalizer failed: " + t);
      }
    }
  }

  /**
   * D2 snapshot: raw status + state + fault + uncaught evidence, pre-cleanup.
   * Package-visible for the {@code W1SchedAcceptBridge} cancel-drive probes,
   * which assert the real snapshot/mapping verdict for the driven root.
   */
  static void takeSnapshot(Scheduler s, Fiber f, IoOutcome o) {
    o.lastReturned = s.rootDispatchStatus(f);
    o.state = f.state;
    o.fault = f.faultMessage();
    o.heapOverflow = f.heapOverflowFault();
    o.uncaught = TopHandler.isUncaughtHaskell(f);
    o.payload = f.raised == null ? null : f.raised.payload();
    o.exitCode = o.uncaught ? TopHandler.exitCode(o.payload, s) : null;
  }

  /**
   * Exact lazy-payload detection for the terminal fork: the payload
   * resolves through evaluated-thunk/{@code SomeException} layers (the same
   * bounded chase {@code TopHandler} uses for display) to an {@code ErrorCall}
   * whose {@code String} field is present but not yet materialized. Pure
   * inspection only: nothing here forces a cell, so materialized messages,
   * unreadable fields, exit codes, and every non-{@code ErrorCall} payload
   * keep the existing single-print mapping untouched.
   */
  private static boolean hasLazyErrorCallMessage(Object payload) {
    try {
      return hasLazyErrorCallMessage0(payload);
    } catch (RuntimeException unreadable) {
      return false;
    }
  }

  private static boolean hasLazyErrorCallMessage0(Object payload) {
    Object cur = TopHandler.chaseEvaluatedThunk(payload);
    for (int layer = 0; layer < 4; layer++) {
      Object next = TopHandler.chaseEvaluatedThunk(MallocOps.unwrapSomeException(cur));
      if (next == cur) {
        break;
      }
      cur = next;
    }
    if (!(cur instanceof Con con) || con.info == null
        || !TopHandler.isErrorCallName(con.info.name)) {
      return false;
    }
    Object field = TopHandler.errorCallField(con);
    return field != null && TopHandler.materializedHsString(field) == null;
  }

  /**
   * Direct-render fork for the same terminal: the payload's genuine
   * outermost value (evaluated thunks chased only — pure inspection,
   * no cell forced here) is a {@code SomeException} constructor and
   * this program's linker has a {@code displayExceptionWithInfo}
   * renderer. Materialized {@code ErrorCall}s and every other
   * exception type reach the real Haskell renderer (message plus any
   * original exception context) instead of the Java-side report,
   * which knows only the type line and a materialized message.
   * Materialization itself is deferred: the renderer is ENTERed as
   * scheduled work by the terminal fiber driven below, never invoked
   * or recursed into from this predicate, and this call site holds
   * no scheduler lock (the main drive has ended and the snapshot is
   * taken). Absent renderer, a non-{@code SomeException} outer
   * (including an unevaluated thunk, which nothing here forces), or
   * any unreadable shape fails closed to the pre-existing mapping.
   * ExitCode payloads never reach this predicate: the caller's
   * {@code o.exitCode == null} gate keeps their silent precedence.
   */
  private static boolean hasRenderableOuterSomeException(Object payload, Linker linker) {
    try {
      if (linker == null
          || !MallocOps.isSomeExceptionCon(TopHandler.chaseEvaluatedThunk(payload))) {
        return false;
      }
      return linker.exceptionRenderer() != null;
    } catch (RuntimeException unreadable) {
      return false;
    }
  }

  /**
   * Map the snapshot to a process status (Goal 0024 D2/D5). Loop/guard cause
   * wins; snapshot failure counts cleanup-phase; a retry-captured primary
   * survives snapshot-failure-ever (SR4) while failure-ever still turns a
   * clean 0 into 4. Unsaved-at-mapping is never inferred clean.
   * Package-visible for {@code MainAttachCheck} outcome-precedence pins.
   */
  static int mapIoOutcome(String jar, Fiber f, IoOutcome o, boolean stats) {
    if (stats) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: yields=" + f.yields + " frames=" + f.framesPushed + " jvmDirect=" + f.jvmDirectEnters + "/" + f.jvmDirectCommits + "/" + f.jvmDirectAborts);
    }
    int exit;
    if (!o.owned) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: bind conflict on cap0");
      exit = Abi.EXIT_FAULT;
    } else if (o.loopCause != null) {
      exit = mapLoopCause(o.loopCause);
    } else if (o.guardBreach) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: step guard breach: over 100000 successful steps");
      exit = Abi.EXIT_FAULT;
    } else if (!o.saved) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println(
          "ghc-jvm: fault: " + (o.snapshotDiag == null ? "snapshot unsaved" : o.snapshotDiag));
      exit = Abi.EXIT_FAULT;
    } else if (o.exitRequest != null
        && o.exitRequest.kind() == RuntimeExitControl.Kind.EXIT) {
      exit = o.exitRequest.value();
    } else if (o.exitRequest != null) {
      // Signal terminals never map in-process: runIo routes them to
      // the outer CLI boundary (cleanup + unbind first, then
      // deliverSignalTerminal). Reaching here is a routing bug — fail
      // closed rather than silently pretending an exit status.
      throw new AssertionError(
          "SIGNAL exit reached in-process mapping (SIG " + o.exitRequest.value() + ")");
    } else if (o.exitCode != null
        || (o.uncaught && (o.exitCode = TopHandler.exitCode(o.payload, f == null ? null : f.scheduler)) != null)) {
      // Uncaught ExitCode: native real_handler exits silently with n.
      exit = o.exitCode;
    } else if (o.lastReturned == Abi.DONE
        && o.state == FiberState.DONE
        && o.fault == null
        && !o.uncaught) {
      exit = Abi.EXIT_OK;
    } else if (o.uncaught) {
      MallocOps.flushCStdioIfNeeded();
      System.err.print(TopHandler.report(jarBase(jar), o.payload));
      // Slice 3 (+RTS -xc): append the CCS backtrace behind the
      // top-handler line. Gated (one volatile read when OFF); never
      // throws, so the primary uncaught outcome always stands.
      ProfReportEmitter.emitUncaughtToStderr(f);
      exit = Abi.EXIT_UNCAUGHT;
    } else if (o.fault != null && o.heapOverflow) {
      // See Note [Heap-overflow exit]: report only, no fault line.
      reportHeapOverflow(f);
      exit = Abi.EXIT_HEAP_OVERFLOW;
    } else if (o.fault != null) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: " + o.fault);
      exit = (Boolean.getBoolean("ghcjvm.checkPrimBounds")
              && isPrimBoundsFault(o.fault))
          ? 134
          : Abi.EXIT_FAULT;
    } else if (o.lastReturned == Abi.FAULT) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: bare FAULT");
      exit = Abi.EXIT_FAULT;
    } else {
      MallocOps.flushCStdioIfNeeded();
      System.err.println(
          "ghc-jvm: fault: root idle nonterminal: status=" + o.lastReturned + " state=" + o.state);
      exit = Abi.EXIT_FAULT;
    }
    if (o.snapshotFailed && o.snapshotDiag != null) {
      o.cleanupDiags.add(o.snapshotDiag);
    }
    // Slice 3 (+RTS -p): snapshot the live CCS counters to the -po
    // report path on every owned outcome. Gated (one volatile read
    // when OFF); failures land in cleanupDiags and never mask the
    // primary exit.
    ProfReportEmitter.maybeWriteLiveProfAtExit(jarBase(jar), o.cleanupDiags);
    if (exit == Abi.EXIT_OK && o.exitCode == null && (o.snapshotFailed || !o.cleanupDiags.isEmpty())) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: startup clean but cleanup failed");
      exit = Abi.EXIT_FAULT;
    }
    printCleanupDiags(o);
    return exit;
  }

  /** Print one outcome's cleanup diagnostics, shared by mapping and the signal route. */
  private static void printCleanupDiags(IoOutcome o) {
    for (String d : o.cleanupDiags) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: cleanup: " + d);
    }
  }

  /**
   * Outer-CLI signal-terminal delivery (Goal 0028 exit path): consume
   * the pending SIGNAL request published by runIo (cleanup done,
   * carrier unbound) and die BY the signal via {@link SignalTerminal}.
   * The ONLY caller is the {@code --io} CLI boundary. A missing
   * request or a refused delivery route is a loud fault, never a
   * silent status: surviving delivery returns the helper's 255.
   * Package-visible for the routing probes (which never kill: they
   * cover the null-cell and pure-profile legs only).
   */
  static int deliverSignalTerminal() {
    RuntimeExitControl.Request req = signalTerminalRequest;
    signalTerminalRequest = null;
    if (req == null || req.kind() != RuntimeExitControl.Kind.SIGNAL) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: signal terminal delivery with no SIGNAL request");
      return Abi.EXIT_FAULT;
    }
    try {
      return SignalTerminal.exitBySignal(req.value());
    } catch (IllegalStateException e) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: signal terminal delivery refused: " + e.getMessage());
      return Abi.EXIT_FAULT;
    }
  }

  /**
   * F7 ownership check via existing fields only; shared normal/finally guardrail.
   * Package-visible for the {@code W1SchedAcceptBridge} cancel-drive probes,
   * which replicate runIo's owned-path snapshot verdict for the driven root.
   */
  static boolean ownedBySelf(Scheduler s) {
    return s.caps.get(0).carrier == Thread.currentThread();
  }

  /*
   * Note [Prim-bounds fault shapes]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Under `-fcheck-prim-bounds` (upstream `check_bounds_test`) a bounds
   * violation aborts with exit 134. The RTS bounds lanes refuse with
   * `IndexOutOfBoundsException` (including the
   * `ArrayIndexOutOfBoundsException` / `StringIndexOutOfBoundsException`
   * subclasses a plain array lane can surface — the old exact-prefix
   * test missed those and fell through to exit 4) or, for out-of-int
   * sizes, with the `size ` / `length ` `ArithmeticException` refusals
   * of `ByteArrayOps.checkSize` / `ByteArrayAddrCopyOps.checkedLen`.
   * Fault strings are `String.valueOf(e)`, so the check is by exact
   * class-name prefix plus those two refusal messages; every other
   * fault shape keeps the plain exit-4 mapping.
   */
  static boolean isPrimBoundsFault(String fault) {
    return fault != null
        && (fault.startsWith("java.lang.IndexOutOfBoundsException")
            || fault.startsWith("java.lang.ArrayIndexOutOfBoundsException")
            || fault.startsWith("java.lang.StringIndexOutOfBoundsException")
            || fault.startsWith("java.lang.ArithmeticException: size ")
            || fault.startsWith("java.lang.ArithmeticException: length "));
  }

  /** Throwable form of {@link #isPrimBoundsFault(String)} (loop-cause arm). */
  static boolean isPrimBoundsFault(Throwable t) {
    if (t instanceof IndexOutOfBoundsException) {
      return true;
    }
    if (t instanceof ArithmeticException) {
      String message = t.getMessage();
      return message != null
          && (message.startsWith("size ") || message.startsWith("length "));
    }
    return false;
  }

  /*
   * Note [Heap-overflow exit]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~
   * A refused guest allocation (over-capacity charged byte-array size,
   * refused before allocation) mints {@code HeapOverflowExit} at the
   * allocating lane ({@link AllocationCharge}); the Scheduler fault arms
   * record the fiber's typed heap-overflow mark without printing a fault
   * line and publish {@link Abi#EXIT_HEAP_OVERFLOW} to the scheduler exit
   * status. The process boundary here emits the native report
   * ({@link HeapOverflowReportOps}: the {@code reportHeapOverflow()} leg
   * of pinned {@code exitHeapOverflow()}, {@code rts/RtsUtils.c}) and
   * exits {@link Abi#EXIT_HEAP_OVERFLOW} (251), exactly the pinned
   * overflow1 shape {@code "<prog>: Out of memory\n\n"}. The report is
   * emitted exactly once, at this boundary, after the C-stdio flush the
   * other fault arms perform; no {@code ghc-jvm: fault:} line is printed
   * on any lane. Heap-overflow wins over the prim-bounds mapping (the
   * signal's {@code "size "} message would otherwise match it under
   * {@code -fcheck-prim-bounds}): the typed checks here are ordered
   * before the prim-bounds string test.
   *
   * <p>Evidence is typed only, never fault-message text: the Throwable
   * test below (direct-dispatch lanes), the fiber's package-private
   * heap-overflow mark copied into {@link IoOutcome} by
   * {@link #takeSnapshot} (scheduler lanes), and the scheduler exit
   * status the fault arms publish. No fault-string prefix is ever
   * matched, so a lookalike fault text cannot spoof exit 251.
   */
  private static boolean isHeapOverflowFault(Throwable t) {
    return t instanceof HeapOverflowExit;
  }

  /** Emit the heap-overflow report for {@code f} (null fiber: bare body). Never throws. */
  private static void reportHeapOverflow(Fiber f) {
    MallocOps.flushCStdioIfNeeded();
    HeapOverflowReportOps.reportOverflow(f);
  }

  /** D3/D5 loop-cause mapping: bind conflict, host Error (SOE kept), or seam fault. */
  private static int mapLoopCause(Throwable t) {
    if (isHeapOverflowFault(t)) {
      // See Note [Heap-overflow exit]: report only, no fault line.
      reportHeapOverflow(((HeapOverflowExit) t).fiber());
      return Abi.EXIT_HEAP_OVERFLOW;
    }
    if (Boolean.getBoolean("ghcjvm.checkPrimBounds") && isPrimBoundsFault(t)) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: " + t);
      return 134;
    }
    if (t instanceof IllegalStateException) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: bind conflict on cap0");
      return Abi.EXIT_FAULT;
    }
    if (t instanceof StackOverflowError) {
      MallocOps.flushCStdioIfNeeded();
      System.err.println("ghc-jvm: fault: host StackOverflowError, which ADR 0012 forbids");
      return Abi.EXIT_FAULT;
    }
    MallocOps.flushCStdioIfNeeded();
    System.err.println("ghc-jvm: fault: " + t);
    return Abi.EXIT_FAULT;
  }

  /**
   * Map a finished fiber to a process status. An uncaught Haskell exception
   * takes the top-handler path (exit 1). Anything else is an RTS fault (exit 4).
   */
  static int classify(Fiber f, int status, String prog) {
    if (status == Abi.DONE) {
      MallocOps.flushCStdioIfNeeded();
      System.out.println(f.w[0]);
      return hsExit(Abi.EXIT_OK);
    }
    if (TopHandler.isUncaughtHaskell(f)) {
      Integer code = TopHandler.exitCode(f.raised.payload(), f.scheduler);
      if (code != null) {
        return hsExit(code);
      }
      MallocOps.flushCStdioIfNeeded();
      System.err.print(TopHandler.report(prog, f.raised.payload()));
      return hsExit(Abi.EXIT_UNCAUGHT);
    }
    if (f.heapOverflowFault()) {
      // See Note [Heap-overflow exit]: report only, no fault line.
      reportHeapOverflow(f);
      return hsExit(Abi.EXIT_HEAP_OVERFLOW);
    }
    MallocOps.flushCStdioIfNeeded();
    System.err.println("ghc-jvm: fault: " + f.faultMessage());
    return hsExit(Abi.EXIT_FAULT);
  }

  /** Basename of the program jar, without {@code .jar}, for {@code errorBelch}. */
  static String jarBase(String path) {
    int slash = Math.max(path.lastIndexOf('/'), path.lastIndexOf('\\'));
    String base = slash >= 0 ? path.substring(slash + 1) : path;
    if (base.endsWith(".jar")) {
      base = base.substring(0, base.length() - 4);
    }
    return base.isEmpty() ? "ghc-jvm" : base;
  }

  private static int usage(String message) {
    MallocOps.flushCStdioIfNeeded();
    System.err.println("ghc-jvm: " + message);
    MallocOps.flushCStdioIfNeeded();
    System.err.println(
        "usage: ghcjvm.rts.Main [--stack-limit SLOTS] [--fuel N] [--check-live-extent] [--stats] [--link-only] [--boot-jar BOOT.jar] [--io] [--profile pure|native] PROGRAM.jar Module.entry N");
    return hsExit(Abi.EXIT_USAGE);
  }

  /**
   * Largest single inflated ZIP entry {@link #readJar} accepts. Far above
   * any real guest class or link manifest; bounds one entry's allocation.
   */
  static final int MAX_JAR_ENTRY_BYTES = 64 << 20;

  /** Cap on total inflated bytes across one program jar (ZIP-bomb guard). */
  static final long MAX_JAR_BYTES = 1L << 30;

  /** Cap on file entries in one program jar (central-directory sanity). */
  static final int MAX_JAR_ENTRIES = 200_000;

  /**
   * Entry prefixes never inflated by {@link #readJarFiltered} (W21-2
   * cold-start floor): the fat JAR's {@code org/bouncycastle/} classes (~6,000
   * never linked; guest code cannot name them under the loader allowlist),
   * {@code ghcjvm/rts/} classes (~200 duplicates of the RTS already on the
   * app classpath; generated code resolves the RTS through the parent
   * loader), and {@code NATIVE/} dylibs (consumed by {@link NativeAssets}
   * through its own {@code JarFile}, never through this map). Every other
   * entry — guest {@code .class}, {@code .link.json}, {@code
   * META-INF/ghcjvm/*}, {@code META-INF/native/lib*} (user FFI registration),
   * manifests — is retained, so {@link Linker} observes exactly the entries
   * it inspects.
   */
  static final Set<String> READJAR_FILTERED_SKIP_PREFIXES =
      Set.of("org/bouncycastle/", "ghcjvm/rts/", "NATIVE/");

  /**
   * SLICE F: entry prefixes the single-pass {@link LazyJar#scan} never
   * stores sizes for. Filtered prefixes (above) can never be fetched, and
   * {@code META-INF/} housekeeping (manifest, signatures, module info)
   * outside {@code META-INF/ghcjvm/} (entry metadata, boot digests) and
   * {@code META-INF/native/} (user FFI registration) is never fetched on
   * the product path either. Names still enter {@link LazyJar#names} for
   * identical duplicate/cap refusal; only the size map (and any later
   * inflation) skips them, so one central-directory walk serves scan,
   * duplicate refusal, and budgeting with no second pass.
   */
  static boolean isScanSkippedPrefix(String name) {
    if (isFilteredJarPrefix(name)) {
      return true;
    }
    if (!name.startsWith("META-INF/")) {
      return false;
    }
    return !name.startsWith("META-INF/ghcjvm/") && !name.startsWith("META-INF/native/");
  }

  static Map<String, byte[]> readJar(String path) throws IOException {
    return readJarInternal(path, false);
  }

  /**
   * Product startup reader: like {@link #readJar} but entries under {@link
   * #READJAR_FILTERED_SKIP_PREFIXES} are never inflated or stored (their
   * names still count toward the entry cap and still refuse duplicates, so a
   * malformed fat JAR is refused identically). Registration of {@code
   * META-INF/native/lib*} user libraries is unchanged (that prefix is never
   * skipped).
   */
  static Map<String, byte[]> readJarFiltered(String path) throws IOException {
    return readJarInternal(path, true);
  }

  /**
   * Wave 35C cold-startup fast path: an on-demand program-jar view. {@link
   * #scan} walks only the central directory (names and declared sizes, zero
   * entry inflation), enforcing the same duplicate/cap refusals as {@link
   * #readJarInternal}; {@link #fetch} inflates one entry with the exact same
   * per-entry checks (exact-sized single allocation, truncated/trailing/
   * oversize refusals) and the same cumulative {@link #MAX_JAR_BYTES} cap.
   * {@link Linker} therefore inflates only manifests plus the reachable
   * modules' classes instead of all ~205 modules (~66 MB) up front. A small
   * program reaches a fraction of the archive, so most entries are never
   * inflated and never defined. Missing entries (including filtered-prefix
   * entries, which are never fetched) refuse on demand, never synthesized.
   */
  static final class LazyJar implements AutoCloseable {
    private final JarFile jar;
    private JarFile boot;
    private final Set<String> bootNames = new HashSet<>();
    private final Map<String, Long> sizes;
    private final Set<String> names;
    private final Set<String> registeredNativeLibs = new HashSet<>();
    private long inflatedTotal;
    private int inflatedEntries;
    private boolean closed;

    private LazyJar(JarFile jar, int capacity) {
      this.jar = jar;
      this.names = new HashSet<>(capacity);
      this.sizes = new HashMap<>(capacity);
    }

    /*
     * Note [Sized Entry Tables]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~
     * The central-directory walk inserts every entry name twice (once
     * into `names`, once as a `sizes` key when not filtered). Default
     * capacities rehash repeatedly on a multi-thousand-entry program jar,
     * copying thousands of live strings per resize on the cold path.
     * Sizing both tables from `JarFile.size()` (already known after the
     * central-directory parse, so this costs no extra I/O) makes every
     * insert amortized O(1) with zero rehashes; contents and iteration
     * behavior are unchanged (no workload or symbol special-casing).
     */
    /** Bucket capacity for the entry tables (never huge, never tiny). */
    private static int tableCapacity(JarFile jar) {
      int entries;
      try {
        entries = Math.max(0, jar.size());
      } catch (RuntimeException e) {
        return 16;
      }
      long want = (long) entries * 2L + 16L;
      return want > (1 << 20) ? (1 << 20) : (int) want;
    }

    /**
     * Scan the central directory of {@code path} without inflating guest/boot
     * entries. Duplicates and entry-count overflow refuse exactly like {@link
     * #readJarInternal} (names still count toward the cap and still refuse
     * duplicates even under filtered prefixes). Any embedded user FFI
     * libraries ({@code META-INF/native/lib*}) are fetched and registered in
     * deterministic name order right here (zero entries on pure jars) because
     * neither {@code JarMain} nor {@code Linker} explicitly fetches them.
     * Entry tables are sized up front (See Note [Sized Entry Tables]).
     */
    static LazyJar scan(String path) throws IOException {
      return scan(path, null);
    }

    // Note [Explicit production boot companion]
    // Classpath lookup cannot supply Linker manifests. Scan the two
    // archives as one definition space, without granting the companion
    // any launcher, native library or parent-loader privileges. Both
    // use the same entry and inflation caps. Reject collisions before
    // fetching any embedded library from the application.
    static LazyJar scan(String path, String bootPath) throws IOException {
      JarFile jf = new JarFile(path);
      LazyJar lazy = new LazyJar(jf, tableCapacity(jf));
      try {
        List<String> nativeLibs = new ArrayList<>();
        Enumeration<JarEntry> entries = jf.entries();
        int count = 0;
        while (entries.hasMoreElements()) {
          JarEntry e = entries.nextElement();
          if (!e.isDirectory()) {
            if (++count > MAX_JAR_ENTRIES) {
              throw new IOException("program jar has too many entries");
            }
            String name = e.getName();
            if (!lazy.names.add(name)) {
              throw new IOException("program jar has duplicate entry " + name);
            }
            // SLICE F single-pass trim: skipped prefixes keep refusal
            // parity (counted + duplicate-checked above) but store no
            // size and are never inflated.
            if (!isScanSkippedPrefix(name)) {
              lazy.sizes.put(name, e.getSize());
            }
            if (name.startsWith("META-INF/native/lib")) {
              nativeLibs.add(name);
            }
          }
        }
        if (bootPath != null) lazy.addBoot(bootPath);
        if (!nativeLibs.isEmpty()) {
          nativeLibs.sort(null);
          for (String lib : nativeLibs) {
            lazy.fetch(lib);
          }
        }
      } catch (IOException | RuntimeException e) {
        lazy.close();
        throw e;
      }
      return lazy;
    }

    private void addBoot(String path) throws IOException {
      boot = new JarFile(path);
      Enumeration<JarEntry> entries = boot.entries();
      while (entries.hasMoreElements()) {
        JarEntry e = entries.nextElement();
        String name = e.getName();
        if (!name.startsWith("hs/") || name.contains("//") || name.contains("/../")
            || name.contains("/./") || name.indexOf('\\') >= 0
            || !(name.endsWith(".class") || name.endsWith(".link.json"))
            || e.getMethod() != JarEntry.STORED) {
          throw new IOException("unexpected production boot entry " + name);
        }
        if (names.size() >= MAX_JAR_ENTRIES) throw new IOException("program jar has too many entries");
        if (!names.add(name)) throw new IOException("duplicate boot entry " + name);
        bootNames.add(name);
        sizes.put(name, e.getSize());
      }
      if (bootNames.isEmpty()) throw new IOException("empty production boot archive");
      for (String name : bootNames) {
        String sibling = name.endsWith(".class")
            ? name.substring(0, name.length() - ".class".length()) + ".link.json"
            : name.substring(0, name.length() - ".link.json".length()) + ".class";
        if (!bootNames.contains(sibling)) throw new IOException("missing boot entry " + sibling);
      }
    }

    /*
     * Note [Zero-Copy Entry-Name View]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * The cold link walks every archive entry name twice (linker
     * construction, companion sweep). The legacy accessor copied the whole
     * central-directory name set per walk (~10-20k strings on a fat
     * program jar, twice per link). The set is populated once by {@link
     * #scan} before the view escapes and never mutated afterwards
     * (`fetch` only reads it), so sharing an unmodifiable live view is
     * exact: every caller to date iterates it once without retaining or
     * mutating it. Callers must not retain the view past {@link #close}.
     */
    /** Live entry-name view (central-directory order is not assumed). */
    Set<String> entryNames() {
      return java.util.Collections.unmodifiableSet(names);
    }

    /** Whether {@code name} is present (filtered prefixes included). */
    boolean contains(String name) {
      return names.contains(name);
    }

    /** Entries inflated so far (proves the lazy win in checks). */
    int inflatedEntries() {
      return inflatedEntries;
    }

    /** Inflated bytes so far (proves the lazy win in checks). */
    long inflatedBytes() {
      return inflatedTotal;
    }

    /**
     * Inflate one entry with the exact {@link #readJarInternal} checks.
     * Filtered-prefix entries and absent names refuse (never synthesized);
     * {@code META-INF/native/lib*} registration side effects match the
     * eager reader.
     */
    synchronized byte[] fetch(String name) throws IOException {
      if (closed) {
        throw new IOException("program jar reader is closed: " + name);
      }
      if (!names.contains(name) || isFilteredJarPrefix(name)) {
        throw new IOException("program jar has no readable entry " + name);
      }
      return fetchChecked(name);
    }

    /**
     * SLICE F: inflate one entry WITHOUT the filtered-prefix refusal, for
     * the launcher-internal {@code NATIVE/} asset bind (which pins every
     * byte against the signed {@code native.json} index instead of the
     * program-linker allowlist). Same per-entry size, truncation, and
     * cumulative caps as {@link #fetch}; absent names still refuse.
     * Package-private: same-package launcher wiring only.
     */
    synchronized byte[] fetchAsset(String name) throws IOException {
      if (closed) {
        throw new IOException("program jar reader is closed: " + name);
      }
      if (!names.contains(name)) {
        throw new IOException("program jar has no readable entry " + name);
      }
      return fetchChecked(name);
    }

    /** Shared inflate path behind {@link #fetch} and {@link #fetchAsset}. */
    private synchronized byte[] fetchChecked(String name) throws IOException {
      if (closed) {
        throw new IOException("program jar reader is closed: " + name);
      }
      JarFile source = bootNames.contains(name) ? boot : jar;
      JarEntry e = source.getJarEntry(name);
      if (e == null) {
        throw new IOException("program jar entry vanished: " + name);
      }
      byte[] bytes;
      try (var in = source.getInputStream(e)) {
        long size = sizes.getOrDefault(name, -1L);
        if (size >= 0 && size <= MAX_JAR_ENTRY_BYTES) {
          bytes = new byte[(int) size];
          int read = in.readNBytes(bytes, 0, (int) size);
          if (read != (int) size) {
            throw new IOException("program jar entry truncated: " + name);
          }
          if (in.read() != -1) {
            throw new IOException("program jar entry has trailing bytes: " + name);
          }
        } else if (size > MAX_JAR_ENTRY_BYTES) {
          throw new IOException("program jar entry too large: " + name);
        } else {
          bytes = readBounded(in, name);
        }
      }
      inflatedTotal += bytes.length;
      if (inflatedTotal > MAX_JAR_BYTES) {
        throw new IOException("program jar exceeds size cap");
      }
      inflatedEntries++;
      if (name.startsWith("META-INF/native/lib") && registeredNativeLibs.add(name)) {
        System.setProperty("ghcjvm.allowUserFfi", "true");
        MallocOps.registerEmbeddedLibrary(name, bytes);
      }
      return bytes;
    }

    @Override
    public synchronized void close() {
      if (!closed) {
        closed = true;
        if (boot != null) {
          try {
            boot.close();
          } catch (IOException ignored) {
            // Always close the application as well.
          }
        }
        try {
          jar.close();
        } catch (IOException ignored) {
          // Best effort; link already cached every byte it needs.
        }
      }
    }
  }

  private static Map<String, byte[]> readJarInternal(String path, boolean filtered)
      throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    Set<String> seen = new HashSet<>();
    try (JarFile jf = new JarFile(path)) {
      Enumeration<JarEntry> entries = jf.entries();
      int count = 0;
      long total = 0;
      while (entries.hasMoreElements()) {
        JarEntry e = entries.nextElement();
        if (!e.isDirectory()) {
          if (++count > MAX_JAR_ENTRIES) {
            throw new IOException("program jar has too many entries");
          }
          String name = e.getName();
          if (!seen.add(name)) {
            throw new IOException("program jar has duplicate entry " + name);
          }
          if (filtered && isFilteredJarPrefix(name)) {
            continue;
          }
          byte[] bytes;
          try (var in = jf.getInputStream(e)) {
            long size = e.getSize();
            if (size >= 0 && size <= MAX_JAR_ENTRY_BYTES) {
              // WT-7-5: exact-sized single allocation from the central
              // directory size: no 8 KiB chunk list, no Arrays.copyOfRange.
              bytes = new byte[(int) size];
              int read = in.readNBytes(bytes, 0, (int) size);
              if (read != (int) size) {
                throw new IOException("program jar entry truncated: " + name);
              }
              if (in.read() != -1) {
                throw new IOException("program jar entry has trailing bytes: " + name);
              }
            } else if (size > MAX_JAR_ENTRY_BYTES) {
              throw new IOException("program jar entry too large: " + name);
            } else {
              bytes = readBounded(in, name);
            }
          }
          total += bytes.length;
          if (total > MAX_JAR_BYTES) {
            throw new IOException("program jar exceeds size cap");
          }
          files.put(name, bytes);
          if (name.startsWith("META-INF/native/lib")) {
            System.setProperty("ghcjvm.allowUserFfi", "true");
            MallocOps.registerEmbeddedLibrary(name, bytes);
          }
        }
      }
    }
    return files;
  }

  private static boolean isFilteredJarPrefix(String name) {
    for (String prefix : READJAR_FILTERED_SKIP_PREFIXES) {
      if (name.startsWith(prefix)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Bounded fallback for entries with unknown declared size: chunked read
   * capped at {@link #MAX_JAR_ENTRY_BYTES}, so a missing size can neither
   * over-allocate nor silently truncate.
   */
  private static byte[] readBounded(java.io.InputStream in, String name) throws IOException {
    java.io.ByteArrayOutputStream buf = new java.io.ByteArrayOutputStream();
    byte[] chunk = new byte[8192];
    long n = 0;
    int r;
    while ((r = in.read(chunk)) != -1) {
      n += r;
      if (n > MAX_JAR_ENTRY_BYTES) {
        throw new IOException("program jar entry too large: " + name);
      }
      buf.write(chunk, 0, r);
    }
    return buf.toByteArray();
  }
}
