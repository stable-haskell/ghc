// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import java.io.BufferedReader;
import java.io.InputStreamReader;
import java.io.IOException;
import java.io.OutputStream;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.ArrayDeque;
import java.util.Arrays;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.jar.JarFile;
import java.util.zip.Deflater;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * Phase 27 warm-JVM batch driver for the upstream GHC testsuite campaign.
 *
 * <p>Calling {@code Main.compile(docs)} from scratch for every test re-parses
 * and re-compiles all 210 boot documents (207 install {@code baseDocs} + 3
 * {@code closureDocs}), which costs ~45 seconds per test. This driver instead:
 *
 * <ol>
 *   <li>Once at startup (~15 seconds total): resolves the toolchain with the
 *       same lookup paths as {@link BootClosureServicesCheck}, reads
 *       {@code bootEntries} from the boot jar, parses all 207
 *       {@code baseDocs} + 3 {@code closureDocs} once into an immutable
 *       {@code Map<String, Doc> frozenBootProgram}, compiles the 3
 *       {@code closureDocs} once against
 *       {@code Admission.forFrozenProgram(frozenBootProgram)} via
 *       {@code Main.compileModule(...)} and merges them into
 *       {@code sharedBootEntries}, so the 210 boot modules are never
 *       re-parsed or re-compiled again during the batch.
 *   <li>For each test case (one JSON object per line on stdin, prepared by
 *       {@code scripts/run_upstream_testsuite_campaign.py} after running
 *       {@code ghc-jvm-frontend}): parses only the test's newly emitted
 *       {@code .jstg.json} files, builds {@code program = frozenBootProgram
 *       + test docs}, runs {@code Admission.forFrozenProgram(program)} and
 *       {@code Main.compileModule(...)} only for the test's own docs, merges
 *       {@code sharedBootEntries} + the test's entries into the requested
 *       {@code program.jar} (ZipOutputStream at level 1, ~15ms), and prints
 *       one JSON result line on stdout.
 * </ol>
 *
 * <p>Request line: {@code {"id": "...", "jstg": ["a.jstg.json", ...],
 * "out": "program.jar"}} or {@code {"cmd": "quit"}}. Response line:
 * {@code {"id": "...", "status": "ok|parse-refused|admission-refused|
 * codegen-failed|io-error", "message": "...", "modules": [...],
 * "refused": ["..."], "jar": "program.jar"|null}}. The startup line is
 * {@code {"event": "ready", ...}} and carries the resolved toolchain paths
 * (frontend, boot jar, RTS jar, Bouncy Castle jar, POSIX signal library) so
 * the campaign script uses driver-resolved paths. A fatal startup problem
 * prints {@code {"event": "fatal", "message": "..."}} and exits 1.
 *
 * <p>Phase 28 adds two stock-testsuite modes: a compile-only request
 * ({@code "compile_only": true} with no {@code out}, answered
 * {@code ok/compiled-only} without writing a JAR) and a multi-client TCP
 * loopback server ({@code --port <port>}, {@code 0} for an ephemeral
 * port, plus optional {@code --port-file <path>}; the ready line then
 * also carries {@code port} and {@code compiler_test_cp}). Both keep
 * full backward compatibility with the stdin/stdout batch mode above.
 *
 * <p>Exits 0 on EOF or {@code quit}; nonzero on fatal startup failure only.
 * Per-test failures are reported as result lines, never as process exits.
 */
public final class UpstreamTestsuiteBatchDriver {
  private UpstreamTestsuiteBatchDriver() {}

  /**
   * Wave 7-1 full boot refresh: every {@code baseDocs} module is recompiled
   * with current {@code Codegen} (with {@code ghcjvm.allowUserFfi=true}) so
   * no test links stale pre-Wave-1 bytecode from {@code .build/boot-archive}.
   *
   * <p>Explicit minimal exclusion set, consulted by the refresh loop below:
   * a module lands here only when it refuses whole-module compilation with
   * current {@code Codegen} (e.g. an unsupported low-level module that
   * relies on prebuilt boot entries), with the exact reason recorded beside
   * it; excluded modules keep their prebuilt boot entries. Empirically empty:
   * 207/207 {@code baseDocs} compile cleanly (single-threaded in ~7s, faster
   * in parallel), with only 14 per-binding refusals across 6 modules
   * ({@code GHC.Internal.Bignum.BigNat.bigNatSub[Word]#},
   * {@code Bignum.Natural.naturalSub}, {@code Bignum.WordArray},
   * {@code Event.Manager.step4/step5/$wstep}, {@code Heap.Closures.$w$cshowsPrec/areBoxesEqual1},
   * {@code Stack.CloneStack.cloneThreadStack1}, {@code IO.Handle.Text.lvl14#0/hGetContents'13},
   * {@code System.Environment.ExecutablePath.executablePath1/2}) — each
   * identical to the refusal the Oct-28 prebuilt link manifest already
   * records, so the linker resolves them exactly as before. Those
   * per-binding refusals emit no code and are recorded in the refreshed
   * link manifest; the linker only refuses a program when a refused binding
   * is actually reachable (same rule as before the refresh).
   */
  static final Set<String> DO_NOT_REFRESH_BOOT_MODULES = Set.of();

  /**
   * Optional install-tree prefix from the environment. {@code .build/}
   * paths are always checked first; this only supplies the install-tree
   * fallback that the old hardcoded literal used to name.
   */
  static Path installPrefix() {
    String home = System.getenv("GHC_JVM_HOME");
    if (home != null && !home.isBlank()) {
      return Path.of(home);
    }
    String prefix = System.getenv("GHC_JVM_INSTALL_PREFIX");
    if (prefix != null && !prefix.isBlank()) {
      return Path.of(prefix);
    }
    return null;
  }

  static Path firstPresent(Path... candidates) {
    for (Path p : candidates) {
      if (p != null && Files.isRegularFile(p)) {
        return p;
      }
    }
    return null;
  }

  static Path repoRoot() {
    try {
      Path cs =
          Path.of(
              UpstreamTestsuiteBatchDriver.class
                  .getProtectionDomain()
                  .getCodeSource()
                  .getLocation()
                  .toURI());
      for (Path p = cs; p != null; p = p.getParent()) {
        if (Files.isRegularFile(p.resolve("tests/boot-closure-services/FingerprintTypeableQual.hs"))
            && Files.isRegularFile(p.resolve("Makefile"))) {
          return p;
        }
      }
    } catch (Exception e) {
      // Fall through to the cwd scan below.
    }
    Path cwd = Path.of("").toAbsolutePath();
    for (Path p = cwd; p != null; p = p.getParent()) {
      if (Files.isRegularFile(p.resolve("tests/boot-closure-services/FingerprintTypeableQual.hs"))
          && Files.isRegularFile(p.resolve("Makefile"))) {
        return p;
      }
    }
    return null;
  }

  static Map<String, byte[]> readJar(Path jar) throws IOException {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (JarFile jf = new JarFile(jar.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var in = jf.getInputStream(entry)) {
            files.put(entry.getName(), in.readAllBytes());
          }
        }
      }
    }
    return files;
  }

  // ------------------------------------------------------------ tiny JSON

  /** Escape a string as a JSON string literal (no surrounding quotes). */
  static String esc(String s) {
    StringBuilder sb = new StringBuilder(s.length() + 8);
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      switch (c) {
        case '"' -> sb.append("\\\"");
        case '\\' -> sb.append("\\\\");
        case '\n' -> sb.append("\\n");
        case '\r' -> sb.append("\\r");
        case '\t' -> sb.append("\\t");
        default -> {
          if (c < 0x20) {
            sb.append(String.format("\\u%04x", (int) c));
          } else {
            sb.append(c);
          }
        }
      }
    }
    return sb.toString();
  }

  static String oneLine(String s) {
    return s.replace('\r', ' ').replace('\n', ' ');
  }

  static final class Request {
    String id;
    List<String> jstg = new ArrayList<>();
    String out;
    String statsJson;
    boolean quit;
    boolean compileOnly;
  }

  /**
   * Minimal JSON object parser for campaign request lines: string values for
   * {@code id}/{@code out}/{@code cmd} and an array of strings for
   * {@code jstg}. Anything else in the line is ignored.
   */
  static Request parseRequest(String line) throws IOException {
    Request r = new Request();
    int n = line.length();
    int i = 0;
    while (i < n) {
      char c = line.charAt(i);
      if (c != '"') {
        i++;
        continue;
      }
      int[] pos = {i};
      String key = parseString(line, pos);
      i = pos[0];
      while (i < n && line.charAt(i) != ':') {
        i++;
      }
      i++;
      while (i < n && Character.isWhitespace(line.charAt(i))) {
        i++;
      }
      if (i >= n) {
        break;
      }
      if (line.charAt(i) == '"') {
        pos[0] = i;
        String value = parseString(line, pos);
        i = pos[0];
        if (key.equals("id")) {
          r.id = value;
        } else if (key.equals("out")) {
          r.out = value;
        } else if (key.equals("stats_json")) {
          r.statsJson = value;
        } else if (key.equals("cmd") && value.equals("quit")) {
          r.quit = true;
        }
      } else if (line.charAt(i) == '[' && key.equals("jstg")) {
        i++;
        while (true) {
          while (i < n && line.charAt(i) != '"' && line.charAt(i) != ']') {
            i++;
          }
          if (i >= n || line.charAt(i) == ']') {
            if (i < n) {
              i++;
            }
            break;
          }
          pos[0] = i;
          r.jstg.add(parseString(line, pos));
          i = pos[0];
        }
      } else if (key.equals("compile_only")
          && (line.charAt(i) == 't' || line.charAt(i) == 'f')) {
        if (line.startsWith("true", i)) {
          r.compileOnly = true;
          i += 4;
        } else if (line.startsWith("false", i)) {
          r.compileOnly = false;
          i += 5;
        } else {
          i++;
        }
      } else {
        i++;
      }
    }
    if (!r.quit && (r.id == null || (!r.compileOnly && r.out == null) || r.jstg.isEmpty())) {
      throw new IOException("request needs id, jstg[], and out: " + line);
    }
    return r;
  }

  static String parseString(String line, int[] pos) throws IOException {
    int i = pos[0];
    if (line.charAt(i) != '"') {
      throw new IOException("expected string at " + i);
    }
    i++;
    StringBuilder sb = new StringBuilder();
    int n = line.length();
    while (i < n) {
      char c = line.charAt(i);
      if (c == '"') {
        pos[0] = i + 1;
        return sb.toString();
      }
      if (c == '\\') {
        i++;
        if (i >= n) {
          break;
        }
        char e = line.charAt(i);
        switch (e) {
          case '"' -> sb.append('"');
          case '\\' -> sb.append('\\');
          case '/' -> sb.append('/');
          case 'n' -> sb.append('\n');
          case 'r' -> sb.append('\r');
          case 't' -> sb.append('\t');
          case 'u' -> {
            if (i + 4 >= n) {
              throw new IOException("bad unicode escape");
            }
            sb.append((char) Integer.parseInt(line.substring(i + 1, i + 5), 16));
            i += 4;
          }
          default -> sb.append(e);
        }
        i++;
      } else {
        sb.append(c);
        i++;
      }
    }
    throw new IOException("unterminated string");
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] argv) throws Exception {
    Path bootJarArg = null;
    Path docsDirArg = null;
    List<String> closureArg = new ArrayList<>();
    Integer portArg = null;
    Path portFileArg = null;
    for (int i = 0; i < argv.length; i++) {
      if (argv[i].equals("--boot-jar") && i + 1 < argv.length) {
        bootJarArg = Path.of(argv[++i]);
      } else if (argv[i].equals("--docs") && i + 1 < argv.length) {
        docsDirArg = Path.of(argv[++i]);
      } else if (argv[i].equals("--closure-doc") && i + 1 < argv.length) {
        closureArg.add(argv[++i]);
      } else if (argv[i].equals("--port") && i + 1 < argv.length) {
        try {
          portArg = Integer.valueOf(argv[++i]);
        } catch (NumberFormatException e) {
          System.err.println("upstream-batch-driver: bad --port value");
          System.out.println("{\"event\":\"fatal\",\"message\":\"bad --port value\"}");
          System.out.flush();
          System.exit(1);
        }
      } else if (argv[i].equals("--port-file") && i + 1 < argv.length) {
        portFileArg = Path.of(argv[++i]);
      } else {
        System.err.println("upstream-batch-driver: unknown option " + argv[i]);
        System.out.println("{\"event\":\"fatal\",\"message\":\"unknown option " + esc(argv[i]) + "\"}");
        System.out.flush();
        System.exit(1);
      }
    }
    Path root = repoRoot();
    if (root == null) {
      fatal("repo root not found (no ancestor carries tests/boot-closure-services + Makefile)");
      return;
    }
    Path cwd = Path.of("").toAbsolutePath();
    Path prefix = installPrefix();
    Path bootJar =
        bootJarArg != null
            ? bootJarArg
            : firstPresent(
                root.resolve(".build/boot-archive/boot-archive.jar"),
                cwd.resolve(".build/boot-archive/boot-archive.jar"),
                prefix == null ? null : prefix.resolve("boot-archive.jar"),
                prefix == null ? null : prefix.resolve("share/ghc-jvm/boot-archive.jar"));
    if (bootJar == null) {
      fatal("boot-archive.jar not found under .build/boot-archive"
          + (prefix == null ? " (set GHC_JVM_HOME or GHC_JVM_INSTALL_PREFIX for an install tree)"
                            : " or " + prefix));
      return;
    }
    Path docsDir = docsDirArg;
    if (docsDir == null) {
      Path sibling = bootJar.getParent().resolve("docs");
      Path prefixDocs =
          prefix == null ? null : prefix.resolve("share/ghc-jvm/docs");
      docsDir =
          Files.isDirectory(sibling)
              ? sibling
              : (prefixDocs != null && Files.isDirectory(prefixDocs) ? prefixDocs : sibling);
    }
    if (!Files.isDirectory(docsDir)) {
      fatal("boot docs directory not found: " + docsDir);
      return;
    }
    List<Path> baseDocs;
    try (var stream = Files.list(docsDir)) {
      baseDocs =
          stream
              .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
              .sorted()
              .toList();
    }
    if (baseDocs.size() < 200) {
      fatal("too few base docs: " + docsDir + " count=" + baseDocs.size());
      return;
    }
    java.util.Set<String> baseNames = new java.util.HashSet<>();
    for (Path p : baseDocs) {
      baseNames.add(p.getFileName().toString());
    }
    List<Path> closureDocs;
    if (!closureArg.isEmpty()) {
      closureDocs = new ArrayList<>();
      for (String s : closureArg) {
        closureDocs.add(Path.of(s));
      }
    } else {
      closureDocs = new ArrayList<>();
      closureDocs.add(
          root.resolve("tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"));
      closureDocs.add(
          root.resolve("tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json"));
      closureDocs.add(
          root.resolve("s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json"));
      Path extraClosureDir = root.resolve(".build/testsuite-closure");
      if (Files.isDirectory(extraClosureDir)) {
        // Filename-level coordination with the vendored defaults above
        // (single-provider rule owned by scripts/build_testsuite_closure.py
        // via DRIVER_VENDORED_CLOSURE_MODULES): a testsuite-closure file
        // reusing a selected filename is benign only when it carries the
        // exact same bytes (harmless double materialization); genuinely
        // different bytes under one filename stay a fail-closed conflict.
        Map<String, Path> closureFileNames = new LinkedHashMap<>();
        for (Path p : closureDocs) {
          closureFileNames.put(p.getFileName().toString(), p);
        }
        try (java.util.stream.Stream<Path> s = Files.list(extraClosureDir)) {
          for (Path p : s.filter(q -> q.getFileName().toString().endsWith(".jstg.json"))
              .sorted()
              .toList()) {
            String name = p.getFileName().toString();
            Path prev = closureFileNames.get(name);
            if (prev != null) {
              byte[] prevBytes;
              byte[] curBytes;
              try {
                prevBytes = Files.readAllBytes(prev);
                curBytes = Files.readAllBytes(p);
              } catch (IOException e) {
                fatal("cannot read conflicting closure doc " + name + ": " + e.getMessage());
                return;
              }
              if (Arrays.equals(prevBytes, curBytes)) {
                continue;
              }
              fatal("conflicting closure doc " + name + " (" + prev + " vs " + p + ")");
              return;
            }
            closureFileNames.put(name, p);
            closureDocs.add(p);
          }
        } catch (IOException e) {
          fatal("cannot list extra closure dir " + extraClosureDir + ": " + e.getMessage());
          return;
        }
      }
    }
    for (Path p : closureDocs) {
      if (!Files.isRegularFile(p)) {
        fatal("closure doc missing: " + p);
        return;
      }
      if (baseNames.contains(p.getFileName().toString())) {
        fatal("closure refresh still needed (install now ships it): " + p.getFileName());
        return;
      }
    }

    // Toolchain paths for the campaign runner (same lookups as
    // BootClosureServicesCheck): the driver resolves once, the script reuses.
    Path frontend =
        firstPresent(
            root.resolve(".build/boot-archive/frontend/bin/ghc-jvm-frontend"),
            root.resolve(".build/frontend/bin/ghc-jvm-frontend"),
            cwd.resolve(".build/boot-archive/frontend/bin/ghc-jvm-frontend"),
            cwd.resolve(".build/frontend/bin/ghc-jvm-frontend"),
            prefix == null
                ? null
                : prefix.resolve("libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"));
    Path rtsJar =
        firstPresent(
            root.resolve(".build/jvm/ghc-jvm-rts.jar"),
            cwd.resolve(".build/jvm/ghc-jvm-rts.jar"));
    Path bcJar =
        firstPresent(
            root.resolve(".build/deps/bcprov-jdk18on-1.83.jar"),
            cwd.resolve(".build/deps/bcprov-jdk18on-1.83.jar"));
    Path prefixGuess = bootJar.getParent();
    for (int k = 0; k < 2 && prefixGuess != null && prefixGuess.getParent() != null; k++) {
      prefixGuess = prefixGuess.getParent();
    }
    Path posiLib =
        firstPresent(
            bootJar.getParent() == null
                ? null
                : bootJar.getParent().resolve("native/native/darwin64/libposixsignal.dylib"),
            prefixGuess == null
                ? null
                : prefixGuess.resolve("libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"),
            prefix == null
                ? null
                : prefix.resolve("libexec/ghc-jvm/native/native/darwin64/libposixsignal.dylib"));
    if (frontend == null || rtsJar == null || bcJar == null || posiLib == null) {
      fatal("toolchain incomplete: frontend=" + frontend + " rtsJar=" + rtsJar + " bcJar=" + bcJar
          + " posiLib=" + posiLib);
      return;
    }

    // Once per batch: read the boot jar and parse all boot + closure documents.
    Map<String, byte[]> bootEntries = readJar(bootJar);
    Map<String, Doc> frozenBootProgram = new LinkedHashMap<>();
    Map<String, byte[]> bootBytesByModule = new LinkedHashMap<>();
    Set<Path> skippedDuplicatePaths = new HashSet<>();
    Map<Path, byte[]> bootBytesByPath = new LinkedHashMap<>();
    Map<Path, Doc> bootDocByPath = new LinkedHashMap<>();
    List<Path> allBoot = new ArrayList<>(baseDocs);
    allBoot.addAll(closureDocs);
    Main.OptSettings bootOpt = Main.OptSettings.current();
    boolean bootLint = "true".equalsIgnoreCase(System.getProperty("ghcjvm.opt.lint"));
    for (Path p : allBoot) {
      byte[] bytes;
      try {
        bytes = Files.readAllBytes(p);
      } catch (IOException e) {
        fatal("cannot read boot doc " + p + ": " + e.getMessage());
        return;
      }
      Doc d;
      try {
        d = Reader.read(bytes);
        d = JstgOpt.run(d, bootOpt.spec, new OptCtx(bootLint, 4));
      } catch (Json.Refused | RuntimeException e) {
        fatal("boot doc refused " + p.getFileName() + ": " + e.getMessage());
        return;
      }
      // Module-level coordination: two different files declaring the same
      // module stay a fail-closed startup refusal, but an exact byte
      // duplicate (harmless double materialization under different names)
      // deduplicates to the first copy instead of refusing a healthy tree.
      byte[] prevBytes = bootBytesByModule.get(d.module());
      if (prevBytes != null) {
        if (!Arrays.equals(prevBytes, bytes)) {
          fatal("duplicate boot module " + d.module());
          return;
        }
        skippedDuplicatePaths.add(p);
        bootBytesByPath.put(p, bytes);
        bootDocByPath.put(p, frozenBootProgram.get(d.module()));
        continue;
      }
      bootBytesByModule.put(d.module(), bytes);
      frozenBootProgram.put(d.module(), d);
      bootBytesByPath.put(p, bytes);
      bootDocByPath.put(p, d);
    }
    Map<String, Doc> frozen =
        Collections.unmodifiableMap(new LinkedHashMap<>(frozenBootProgram));

    // The frozen boot program must agree with itself before admission runs
    // on it, exactly as the committed compiler path does (Main.compile).
    try {
      Main.agree(frozen);
    } catch (Admission.Inconsistent e) {
      fatal("frozen boot program inconsistent: " + oneLine(String.valueOf(e.getMessage())));
      return;
    }

    // Once per batch: compile the closure docs against the frozen program
    // and merge them into the shared boot entries, plus recompile ALL
    // supported boot modules (Wave 7-1 full refresh) so tests link current
    // Wave 1-6 bytecode instead of stale pre-Wave-1 boot-archive classes.
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Map<String, byte[]> sharedBootEntries = new LinkedHashMap<>(bootEntries);
    Admission frozenAdmission;
    try {
      frozenAdmission = Admission.forFrozenProgram(frozen);
      List<Path> refreshPaths = new ArrayList<>();
      for (Path p : baseDocs) {
        Doc d = bootDocByPath.get(p);
        if (d != null && !DO_NOT_REFRESH_BOOT_MODULES.contains(d.module())) {
          refreshPaths.add(p);
        }
      }
      if (refreshPaths.size() + DO_NOT_REFRESH_BOOT_MODULES.size() != baseDocs.size()) {
        fatal("boot refresh coverage gap: refresh=" + refreshPaths.size() + " excluded="
            + DO_NOT_REFRESH_BOOT_MODULES.size() + " baseDocs=" + baseDocs.size());
        return;
      }
      List<Path> compileTargets = new ArrayList<>(closureDocs.size() + refreshPaths.size());
      for (Path p : closureDocs) {
        if (!skippedDuplicatePaths.contains(p)) {
          compileTargets.add(p);
        }
      }
      compileTargets.addAll(refreshPaths);
      long refreshStart = System.nanoTime();
      compileIntoCacheParallel(frozenAdmission, compileTargets, bootDocByPath, bootBytesByPath);
      System.err.println("upstream-batch-driver: boot refresh modules=" + refreshPaths.size()
          + " excluded=" + DO_NOT_REFRESH_BOOT_MODULES.size() + " ms="
          + ((System.nanoTime() - refreshStart) / 1_000_000));
      for (Path p : closureDocs) {
        // Byte-identical duplicates already merged under the canonical path
        // above; re-merging them would trip the collision check against
        // their own just-added entries.
        if (skippedDuplicatePaths.contains(p)) {
          continue;
        }
        Doc d = bootDocByPath.get(p);
        Map<String, byte[]> emitted = CLOSURE_CLASS_CACHE.get(d.module());
        for (Map.Entry<String, byte[]> e : emitted.entrySet()) {
          if (sharedBootEntries.containsKey(e.getKey())) {
            fatal("closure entry collides with boot jar: " + e.getKey());
            return;
          }
        }
        sharedBootEntries.putAll(emitted);
      }
      for (Path p : refreshPaths) {
        Doc d = bootDocByPath.get(p);
        Map<String, byte[]> emitted = CLOSURE_CLASS_CACHE.get(d.module());
        sharedBootEntries.putAll(emitted);
      }
    } catch (Json.Refused | Codegen.Failure | Admission.Inconsistent e) {
      fatal("closure compile failed: " + oneLine(String.valueOf(e.getMessage())));
      return;
    }
    Map<String, byte[]> shared =
        Collections.unmodifiableMap(new LinkedHashMap<>(sharedBootEntries));
    PruneIndex prune;
    try {
      prune = buildPruneIndex(shared);
    } catch (Json.Refused e) {
      fatal("boot link-manifest prune index failed: " + oneLine(String.valueOf(e.getMessage())));
      return;
    }
    System.err.println("upstream-batch-driver: prune index boot_bindings=" + prune.byKey.size()
        + " boot_manifests=" + prune.manifests.size() + " flush_roots=" + prune.flushKeys.size());
    if (Codegen.closedWorldEnabled()) {
      Map<String, byte[]> linkJson = new LinkedHashMap<>();
      for (Map.Entry<String, byte[]> e : shared.entrySet()) {
        if (e.getKey().endsWith(".link.json")) {
          linkJson.put(e.getKey(), e.getValue());
        }
      }
      CLOSED_WORLD_WORKERS = Codegen.CrossJarWorkers.indexOfManifests(linkJson);
      System.err.println("upstream-batch-driver: closed-world workers="
          + CLOSED_WORLD_WORKERS.size());
    }

    ServerSocket server = null;
    int boundPort = -1;
    if (portArg != null) {
      try {
        server = new ServerSocket(portArg, 64, InetAddress.getByName("127.0.0.1"));
      } catch (IOException e) {
        fatal("cannot bind 127.0.0.1:" + portArg + ": " + e.getMessage());
        return;
      }
      boundPort = server.getLocalPort();
      if (portFileArg != null) {
        try {
          Files.writeString(portFileArg, Integer.toString(boundPort), StandardCharsets.UTF_8);
        } catch (IOException e) {
          try {
            server.close();
          } catch (IOException ignored) {
            // Best effort: the bind already failed from the caller's view.
          }
          fatal("cannot write --port-file " + portFileArg + ": " + e.getMessage());
          return;
        }
      }
    }

    String ready =
        "{\"event\":\"ready\",\"boot_docs\":" + baseDocs.size() + ",\"closure_docs\":"
            + closureDocs.size() + ",\"shared_entries\":" + shared.size()
            + ",\"frontend\":\"" + esc(frontend.toString()) + "\""
            + ",\"boot_jar\":\"" + esc(bootJar.toString()) + "\""
            + ",\"rts_jar\":\"" + esc(rtsJar.toString()) + "\""
            + ",\"bc_jar\":\"" + esc(bcJar.toString()) + "\""
            + ",\"posi_lib\":\"" + esc(posiLib.toString()) + "\""
            + ",\"java_bin\":\"" + esc(System.getProperty("java.home") + "/bin/java") + "\"";
    if (server != null) {
      ready += ",\"port\":" + boundPort
          + ",\"compiler_test_cp\":\"" + esc(root.resolve(".build/jvm/compiler-test").toString())
          + "\"";
    }
    ready += "}";
    System.out.println(ready);
    System.out.flush();

    if (server != null) {
      serveTcp(server, frozen, frozenAdmission, shared, prune);
      return;
    }

    BufferedReader in =
        new BufferedReader(new InputStreamReader(System.in, StandardCharsets.UTF_8));
    String line;
    while ((line = in.readLine()) != null) {
      if (line.isBlank()) {
        continue;
      }
      Request req;
      try {
        req = parseRequest(line);
      } catch (IOException e) {
        System.out.println(
            "{\"id\":null,\"status\":\"io-error\",\"message\":\"bad request: "
                + esc(oneLine(e.getMessage())) + "\",\"modules\":[],\"refused\":[],\"jar\":null}");
        System.out.flush();
        continue;
      }
      if (req.quit) {
        break;
      }
      System.out.println(handle(req, frozen, frozenAdmission, shared, prune));
      System.out.flush();
    }
  }

  /**
   * Phase 28 multi-client TCP loopback mode for stock {@code runtests.py}
   * ({@code --threads=8}): one warm JVM serves concurrent per-test
   * compilations from the stock {@code $HC} wrapper over
   * {@code 127.0.0.1}. Each connection carries JSON request lines and
   * receives one JSON response line per request. A {@code quit} request
   * closes the server socket (breaking the accept loop), shuts the pool
   * down, and returns for a clean exit 0.
   */
  static void serveTcp(ServerSocket server, Map<String, Doc> frozen,
      Admission frozenAdmission, Map<String, byte[]> shared, PruneIndex prune) {
    ExecutorService pool =
        Executors.newFixedThreadPool(
            8, r -> new Thread(null, r, "upstream-batch-worker", 64L * 1024L * 1024L));
    try {
      while (true) {
        Socket sock;
        try {
          sock = server.accept();
        } catch (IOException e) {
          break;
        }
        pool.execute(() -> serveTcpClient(sock, server, frozen, frozenAdmission, shared, prune));
      }
    } finally {
      pool.shutdown();
    }
  }

  static void serveTcpClient(Socket sock, ServerSocket server, Map<String, Doc> frozen,
      Admission frozenAdmission, Map<String, byte[]> shared, PruneIndex prune) {
    try (sock;
        BufferedReader r = new BufferedReader(
            new InputStreamReader(sock.getInputStream(), StandardCharsets.UTF_8))) {
      OutputStream o = sock.getOutputStream();
      String line;
      while ((line = r.readLine()) != null) {
        if (line.isBlank()) {
          continue;
        }
        Request req;
        try {
          req = parseRequest(line);
        } catch (IOException e) {
          writeTcpLine(o,
              "{\"id\":null,\"status\":\"io-error\",\"message\":\"bad request: "
                  + esc(oneLine(e.getMessage())) + "\",\"modules\":[],\"refused\":[],\"jar\":null}");
          continue;
        }
        if (req.quit) {
          try {
            server.close();
          } catch (IOException e) {
            System.err.println("upstream-batch-driver: server close: " + oneLine(e.toString()));
          }
          break;
        }
        writeTcpLine(o, handle(req, frozen, frozenAdmission, shared, prune));
      }
    } catch (IOException e) {
      System.err.println("upstream-batch-driver: client: " + oneLine(e.toString()));
    }
  }

  static void writeTcpLine(OutputStream o, String line) throws IOException {
    o.write((line + "\n").getBytes(StandardCharsets.UTF_8));
    o.flush();
  }

  /** Module name of a JSTG document without keeping the parsed doc. */
  static String docModule(byte[] bytes) throws Json.Refused {
    return Reader.read(bytes).module();
  }

  private static final java.util.concurrent.ConcurrentHashMap<String, Map<String, byte[]>>
      CLOSURE_CLASS_CACHE = new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * Track C closed-world static worker index over the link closure this
   * driver links against (the freshly emitted boot manifests in {@code
   * shared}: the exact bytes about to be linked, so zero version skew by
   * construction). Assigned once at startup before serving; attached per
   * request to that request's overlay admission (never to the shared
   * frozen admission), so concurrent batch compiles cannot observe each
   * other's closures. Empty unless the driver JVM runs with
   * {@code -Dghcjvm.codegen.closedWorld=true} (then settable for the
   * experiment through {@code GHC_JVM_COMPILER_JAVA_OPTS}).
   */
  private static volatile Map<String, Codegen.CrossJarWorkers.Entry> CLOSED_WORLD_WORKERS =
      Map.of();

  static void compileIntoCacheParallel(
      Admission frozenAdmission,
      List<Path> targets,
      Map<Path, Doc> docByPath,
      Map<Path, byte[]> bytesByPath)
      throws Json.Refused, Codegen.Failure {
    List<Path> uncached = new ArrayList<>();
    for (Path p : targets) {
      Doc d = docByPath.get(p);
      if (d != null && !CLOSURE_CLASS_CACHE.containsKey(d.module())) {
        uncached.add(p);
      }
    }
    if (uncached.isEmpty()) {
      return;
    }
    int threads = Math.min(4, Math.max(1, uncached.size()));
    ExecutorService pool =
        Executors.newFixedThreadPool(
            threads, r -> new Thread(null, r, "upstream-closure-compile", 64L * 1024L * 1024L));
    List<java.util.concurrent.Future<?>> futures = new ArrayList<>(uncached.size());
    try {
      for (Path p : uncached) {
        futures.add(
            pool.submit(
                () -> {
                  Doc d = docByPath.get(p);
                  byte[] bytes = bytesByPath.get(p);
                  Map<String, byte[]> emitted =
                      Main.compileModule(frozenAdmission, d, null, p, bytes, null);
                  CLOSURE_CLASS_CACHE.put(d.module(), Collections.unmodifiableMap(emitted));
                  return null;
                }));
      }
      for (java.util.concurrent.Future<?> f : futures) {
        try {
          f.get();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          throw new Codegen.Failure("interrupted during closure compilation");
        } catch (java.util.concurrent.ExecutionException e) {
          Throwable cause = e.getCause();
          if (cause instanceof Json.Refused jr) {
            throw jr;
          }
          if (cause instanceof Codegen.Failure cf) {
            throw cf;
          }
          if (cause instanceof RuntimeException re) {
            throw re;
          }
          if (cause instanceof Error err) {
            throw err;
          }
          throw new Codegen.Failure(String.valueOf(cause));
        }
      }
    } finally {
      pool.shutdownNow();
    }
  }

  static void agreeOverlay(Map<String, Doc> frozen, Map<String, Doc> testDocs) {
    Set<String> testUnits = new HashSet<>();
    for (Doc d : testDocs.values()) {
      testUnits.add(d.unit());
      for (Map.Entry<String, String> imp : new TreeMap<>(d.iface().imports()).entrySet()) {
        Doc dep = testDocs.getOrDefault(imp.getKey(), frozen.get(imp.getKey()));
        if (dep != null
            && dep.unit().equals(d.unit())
            && !dep.iface().hash().equals(imp.getValue())) {
          throw new Admission.Inconsistent(
              d.module()
                  + ": compiled against another version of module "
                  + imp.getKey()
                  + " (its document records interface "
                  + imp.getValue()
                  + ", and "
                  + imp.getKey()
                  + "'s document has "
                  + dep.iface().hash()
                  + ")");
        }
      }
    }
    for (Doc d : frozen.values()) {
      if (!testUnits.contains(d.unit())) {
        continue;
      }
      for (Map.Entry<String, String> imp : new TreeMap<>(d.iface().imports()).entrySet()) {
        Doc dep = testDocs.get(imp.getKey());
        if (dep != null
            && dep.unit().equals(d.unit())
            && !dep.iface().hash().equals(imp.getValue())) {
          throw new Admission.Inconsistent(
              d.module()
                  + ": compiled against another version of module "
                  + imp.getKey()
                  + " (its document records interface "
                  + imp.getValue()
                  + ", and "
                  + imp.getKey()
                  + "'s document has "
                  + dep.iface().hash()
                  + ")");
        }
      }
    }
  }

  // --------------------------------------- in-memory .link.json pruning

  /**
   * Reachability pruning over boot {@code .link.json} manifests.
   *
   * <p>Every cold {@code ghcjvm.rts.Main} subprocess parses every
   * {@code .link.json} in {@code program.jar} before linking anything.
   * Shipping all 47MB / ~56k unpruned boot bindings costs ~8-12s of
   * {@code Json.parse} per test. This index parses each boot manifest
   * once at startup and rebuilds a pruned manifest per test (bindings
   * and {@code static_defs} filtered to the set transitively reachable
   * from the test's own bindings plus
   * {@code GHC.Internal.TopHandler.flushStdHandles}), matching
   * {@code scripts/prune_executable_metadata.py} (other fields,
   * constructors, imports, statics, and class bytes untouched).
   */
  static final class BootBinding {
    String key;
    String module;
    Map<String, Object> entry;
    List<String> refKeys = new ArrayList<>();
    boolean alwaysKeep;
  }

  static final class BootManifest {
    String linkPath;
    String classPath;
    String module;
    Map<String, Object> manifest;
    byte[] emptyPrunedBytes;
    byte[] flushPrunedBytes;
    boolean flushHasKept;
    /** "module" strings of every constructor this manifest names (constructors, statics, static_defs). */
    Set<String> referencedConModules = new HashSet<>();
    List<BootBinding> bindings = new ArrayList<>();
    List<Map<String, Object>> staticDefs = new ArrayList<>();
    List<String> staticKeys = new ArrayList<>();
  }

  static final class PruneIndex {
    Map<String, BootBinding> byKey = new HashMap<>();
    Map<String, String> moduleByKey = new HashMap<>();
    Map<String, BootManifest> manifests = new LinkedHashMap<>();
    List<String> flushKeys = new ArrayList<>();
    Set<String> flushReached = new HashSet<>();
    /** Union of referencedConModules across manifests with flushHasKept. */
    Set<String> flushConModules = new HashSet<>();
  }

  /**
   * "module" strings of constructors named by one link manifest: each
   * {@code constructors} entry id, each {@code statics} entry id whose
   * kind is {@code "constructor"}, and each {@code static_defs}
   * {@code con} plus {@code args} entries whose kind is
   * {@code "constructor"} (via their {@code static} id).
   */
  @SuppressWarnings("unchecked")
  static Set<String> conModulesOf(Map<String, Object> manifest) {
    Set<String> out = new HashSet<>();
    Object consRaw = manifest.get("constructors");
    if (consRaw instanceof List) {
      for (Object co : (List<Object>) consRaw) {
        if (co instanceof Map) {
          Object id = ((Map<String, Object>) co).get("id");
          if (id instanceof Map) {
            Object mod = ((Map<String, Object>) id).get("module");
            if (mod instanceof String) {
              out.add((String) mod);
            }
          }
        }
      }
    }
    Object staticsRaw = manifest.get("statics");
    if (staticsRaw instanceof List) {
      for (Object so : (List<Object>) staticsRaw) {
        if (so instanceof Map) {
          Map<String, Object> sm = (Map<String, Object>) so;
          if ("constructor".equals(sm.get("kind")) && sm.get("id") instanceof Map) {
            Object mod = ((Map<String, Object>) sm.get("id")).get("module");
            if (mod instanceof String) {
              out.add((String) mod);
            }
          }
        }
      }
    }
    Object defsRaw = manifest.get("static_defs");
    if (defsRaw instanceof List) {
      for (Object d : (List<Object>) defsRaw) {
        if (!(d instanceof Map)) {
          continue;
        }
        Map<String, Object> dm = (Map<String, Object>) d;
        if (dm.get("con") instanceof Map) {
          Object mod = ((Map<String, Object>) dm.get("con")).get("module");
          if (mod instanceof String) {
            out.add((String) mod);
          }
        }
        if (dm.get("args") instanceof List) {
          for (Object a : (List<Object>) dm.get("args")) {
            if (!(a instanceof Map)) {
              continue;
            }
            Map<String, Object> am = (Map<String, Object>) a;
            if ("constructor".equals(am.get("kind")) && am.get("static") instanceof Map) {
              Object mod = ((Map<String, Object>) am.get("static")).get("module");
              if (mod instanceof String) {
                out.add((String) mod);
              }
            }
          }
        }
      }
    }
    return out;
  }

  @SuppressWarnings("unchecked")
  static String renderKey(Object id) {
    try {
      if (!(id instanceof Map)) {
        return null;
      }
      return Json.render(id);
    } catch (IllegalArgumentException e) {
      return null;
    }
  }

  /** Last-wins static-def lookup for one manifest module (Linker.firstVisit selects the last match). */
  @SuppressWarnings("unchecked")
  static Map<String, Map<String, Object>> indexStaticDefs(Object staticDefsRaw) {
    Map<String, Map<String, Object>> out = new HashMap<>();
    if (!(staticDefsRaw instanceof List)) {
      return out;
    }
    for (Object d : (List<Object>) staticDefsRaw) {
      if (!(d instanceof Map)) {
        continue;
      }
      Map<String, Object> dm = (Map<String, Object>) d;
      String k = renderKey(dm.get("id"));
      if (k == null) {
        continue;
      }
      out.put(k, dm);
    }
    return out;
  }

  /** Refs + static-args dependency keys for one binding object. */
  @SuppressWarnings("unchecked")
  static List<String> bindingRefKeys(Map<String, Object> b,
      Map<String, Map<String, Object>> staticByKey) {
    List<String> out = new ArrayList<>();
    Object refs = b.get("refs");
    if (refs instanceof List) {
      for (Object r : (List<Object>) refs) {
        if (!(r instanceof Map)) {
          continue;
        }
        Map<String, Object> rm = (Map<String, Object>) r;
        if ("binding".equals(rm.get("entity"))) {
          String rk = renderKey(rm);
          if (rk != null) {
            out.add(rk);
          }
        }
      }
    }
    if ("static".equals(b.get("kind"))) {
      String bk = renderKey(b.get("id"));
      Map<String, Object> def = bk == null ? null : staticByKey.get(bk);
      if (def != null && def.get("args") instanceof List) {
        for (Object a : (List<Object>) def.get("args")) {
          if (!(a instanceof Map)) {
            continue;
          }
          Map<String, Object> am = (Map<String, Object>) a;
          if ("constructor".equals(am.get("kind"))) {
            continue;
          }
          Object st = am.get("static");
          if (!(st instanceof Map)) {
            continue;
          }
          Map<String, Object> sm = (Map<String, Object>) st;
          if (!"binding".equals(sm.get("entity"))) {
            continue;
          }
          String sk = renderKey(sm);
          if (sk != null) {
            out.add(sk);
          }
        }
      }
    }
    return out;
  }

  @SuppressWarnings("unchecked")
  static PruneIndex buildPruneIndex(Map<String, byte[]> shared) throws Json.Refused {
    PruneIndex idx = new PruneIndex();
    List<String> paths = new ArrayList<>();
    for (String name : shared.keySet()) {
      if (name.endsWith(".link.json")) {
        paths.add(name);
      }
    }
    paths.sort(null);
    for (String path : paths) {
      Object parsed = Json.parse(shared.get(path), Json.MAX_MANIFEST_DEPTH);
      if (!(parsed instanceof Map)) {
        throw new Json.Refused(path + ": link manifest must be an object");
      }
      Map<String, Object> manifest = (Map<String, Object>) parsed;
      Object moduleRaw = manifest.get("module");
      if (!(moduleRaw instanceof String)) {
        throw new Json.Refused(path + ": missing module name");
      }
      BootManifest bm = new BootManifest();
      bm.linkPath = path;
      bm.module = (String) moduleRaw;
      bm.manifest = manifest;
      bm.referencedConModules = conModulesOf(manifest);
      if (manifest.get("class") instanceof String clsName) {
        bm.classPath = clsName + ".class";
      }
      Object consRaw = manifest.get("constructors");
      if (consRaw instanceof List<?> consList && !consList.isEmpty()) {
        List<Object> ownCons = new ArrayList<>();
        for (Object co : consList) {
          if (co instanceof Map<?, ?> cm
              && cm.get("id") instanceof Map<?, ?> idm
              && bm.module.equals(idm.get("module"))) {
            ownCons.add(co);
          }
        }
        if (!ownCons.isEmpty()) {
          Map<String, Object> minPruned = new LinkedHashMap<>(manifest);
          minPruned.put("constructors", ownCons);
          minPruned.put("bindings", List.of());
          if (manifest.containsKey("static_defs")) {
            minPruned.put("static_defs", List.of());
          }
          minPruned.put("imports", List.of());
          minPruned.put("statics", List.of());
          if (minPruned.containsKey("clabels")) {
            minPruned.put("clabels", List.of());
          }
          if (minPruned.containsKey("exports")) {
            minPruned.put("exports", List.of());
          }
          if (minPruned.containsKey("closures")) {
            minPruned.put("closures", List.of());
          }
          bm.emptyPrunedBytes = Json.render(minPruned).getBytes(StandardCharsets.UTF_8);
        }
      }
      Object bindingsRaw = manifest.get("bindings");
      List<Object> bindings =
          bindingsRaw instanceof List ? (List<Object>) bindingsRaw : List.of();
      for (Object b : bindings) {
        if (!(b instanceof Map)) {
          continue;
        }
        Map<String, Object> entry = (Map<String, Object>) b;
        BootBinding bb = new BootBinding();
        bb.module = bm.module;
        bb.entry = entry;
        bb.key = renderKey(entry.get("id"));
        bb.alwaysKeep = bb.key == null;
        bm.bindings.add(bb);
        // D-138: match prune.Pruner.readArchive: duplicate identities refuse.
        if (!bb.alwaysKeep && idx.byKey.put(bb.key, bb) != null) {
          throw new Json.Refused("duplicate binding identity " + bb.key);
        }
      }
      Object defsRaw = manifest.get("static_defs");
      if (defsRaw instanceof List) {
        for (Object d : (List<Object>) defsRaw) {
          if (!(d instanceof Map)) {
            continue;
          }
          Map<String, Object> dm = (Map<String, Object>) d;
          bm.staticDefs.add(dm);
          bm.staticKeys.add(renderKey(dm.get("id")));
        }
      }
      idx.manifests.put(path, bm);
    }
    // Second pass: dependency keys (needs each module's static-def map).
    for (BootManifest bm : idx.manifests.values()) {
      Map<String, Map<String, Object>> staticByKey = new HashMap<>();
      for (int i = 0; i < bm.staticDefs.size(); i++) {
        String k = bm.staticKeys.get(i);
        if (k != null) {
          staticByKey.put(k, bm.staticDefs.get(i));
        }
      }
      for (BootBinding bb : bm.bindings) {
        if (bb.alwaysKeep) {
          continue;
        }
        bb.refKeys = bindingRefKeys(bb.entry, staticByKey);
      }
    }
    // D-094: match prune.Pruner.roots: at most one unnumbered
    // GHC.Internal.TopHandler.flushStdHandles root; no exception CAF roots.
    for (BootBinding bb : idx.byKey.values()) {
      if (!"GHC.Internal.TopHandler".equals(bb.module)) {
        continue;
      }
      Object idRaw = bb.entry.get("id");
      if (!(idRaw instanceof Map)) {
        continue;
      }
      Map<String, Object> id = (Map<String, Object>) idRaw;
      if (bb.module.equals(id.get("module"))
          && "flushStdHandles".equals(id.get("name"))
          && !id.containsKey("ord")) {
        idx.flushKeys.add(bb.key);
      }
    }
    if (idx.flushKeys.size() > 1) {
      throw new Json.Refused("ambiguous GHC.Internal.TopHandler.flushStdHandles root");
    }
    for (BootManifest bm : idx.manifests.values()) {
      for (BootBinding bb : bm.bindings) {
        if (bb.key != null) {
          idx.moduleByKey.putIfAbsent(bb.key, bm.module);
        }
      }
      for (String sk : bm.staticKeys) {
        if (sk != null) {
          idx.moduleByKey.putIfAbsent(sk, bm.module);
        }
      }
    }
    Deque<String> flushWork = new ArrayDeque<>(idx.flushKeys);
    while (!flushWork.isEmpty()) {
      String k = flushWork.pop();
      if (!idx.flushReached.add(k)) {
        continue;
      }
      BootBinding bb = idx.byKey.get(k);
      // D-139: match prune.Pruner.reachable: missing references refuse.
      if (bb == null) {
        throw new Json.Refused("reachable binding is missing: " + k);
      }
      for (String rk : bb.refKeys) {
        if (!idx.flushReached.contains(rk)) {
          flushWork.push(rk);
        }
      }
    }
    for (BootManifest bm : idx.manifests.values()) {
      List<Object> keptBindings = new ArrayList<>(bm.bindings.size());
      for (BootBinding bb : bm.bindings) {
        if (bb.alwaysKeep || (bb.key != null && idx.flushReached.contains(bb.key))) {
          keptBindings.add(bb.entry);
        }
      }
      List<Object> keptDefs = List.of();
      if (bm.manifest.containsKey("static_defs")) {
        keptDefs = new ArrayList<>(bm.staticDefs.size());
        for (int i = 0; i < bm.staticDefs.size(); i++) {
          String k = bm.staticKeys.get(i);
          if (k == null || idx.flushReached.contains(k)) {
            keptDefs.add(bm.staticDefs.get(i));
          }
        }
      }
      bm.flushHasKept = !(keptBindings.isEmpty() && keptDefs.isEmpty());
      if (bm.flushHasKept) {
        Map<String, Object> pruned = new LinkedHashMap<>(bm.manifest);
        pruned.put("bindings", keptBindings);
        if (bm.manifest.containsKey("static_defs")) {
          pruned.put("static_defs", keptDefs);
        }
        pruneSlots(pruned, idx.flushReached);
        bm.flushPrunedBytes = Json.render(pruned).getBytes(StandardCharsets.UTF_8);
        idx.flushConModules.addAll(bm.referencedConModules);
      }
    }
    return idx;
  }

  private static final Map<String, Object> STUB_IMPORT = Map.of("id", Map.of());
  private static final Map<String, Object> STUB_STATIC = Map.of("id", Map.of(), "kind", "static");

  static void pruneSlots(Map<String, Object> pruned, Set<String> reached) {
    if (pruned.get("imports") instanceof List<?> impList && !impList.isEmpty()) {
      List<Object> keptImp = new ArrayList<>(impList.size());
      for (Object item : impList) {
        if (item instanceof Map<?, ?> im) {
          String k = renderKey(im.get("id"));
          if (k != null && !reached.contains(k)) {
            keptImp.add(STUB_IMPORT);
            continue;
          }
        }
        keptImp.add(item);
      }
      pruned.put("imports", keptImp);
    }
    if (pruned.get("statics") instanceof List<?> stList && !stList.isEmpty()) {
      List<Object> keptSt = new ArrayList<>(stList.size());
      for (Object item : stList) {
        if (item instanceof Map<?, ?> sm && !"constructor".equals(sm.get("kind"))) {
          String sk = renderKey(sm.get("id"));
          if (sk != null && !reached.contains(sk)) {
            keptSt.add(STUB_STATIC);
            continue;
          }
        }
        keptSt.add(item);
      }
      pruned.put("statics", keptSt);
    }
  }

  /** True when pruning would keep at least one binding or static def of this manifest. */
  static boolean hasKeptBindingsOrDefs(BootManifest bm, PruneIndex prune, Set<String> extraModules,
      Set<String> reached) {
    if (!prune.flushReached.isEmpty() && !extraModules.contains(bm.module)) {
      return bm.flushHasKept;
    }
    for (BootBinding bb : bm.bindings) {
      if (bb.alwaysKeep || (bb.key != null && reached.contains(bb.key))) {
        return true;
      }
    }
    if (bm.manifest.containsKey("static_defs")) {
      for (int i = 0; i < bm.staticDefs.size(); i++) {
        String k = bm.staticKeys.get(i);
        if (k == null || reached.contains(k)) {
          return true;
        }
      }
    }
    return false;
  }

  /** Drop a fully pruned manifest unless its constructor table is still needed. */
  static void dropUnlessConNeeded(Map<String, byte[]> merged, BootManifest bm,
      Set<String> neededConModules) {
    if (bm.classPath != null) {
      merged.remove(bm.classPath);
    }
    if (bm.emptyPrunedBytes != null && neededConModules.contains(bm.module)) {
      merged.put(bm.linkPath, bm.emptyPrunedBytes);
    } else {
      merged.remove(bm.linkPath);
    }
  }

  /**
   * "module" strings of constructors named by the test's own emitted
   * manifests. Fails closed like {@link #computeReached}: an unparsable
   * test manifest throws {@link IOException}.
   */
  @SuppressWarnings("unchecked")
  static Set<String> collectTestConModules(Map<String, byte[]> emitted) throws IOException {
    Set<String> out = new HashSet<>();
    for (Map.Entry<String, byte[]> e : emitted.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      Object parsed;
      try {
        parsed = Json.parse(e.getValue(), Json.MAX_MANIFEST_DEPTH);
      } catch (Json.Refused ex) {
        throw new IOException(
            e.getKey() + ": test link manifest refused: " + oneLine(String.valueOf(ex.getMessage())));
      }
      if (parsed instanceof Map) {
        out.addAll(conModulesOf((Map<String, Object>) parsed));
      }
    }
    return out;
  }

  /**
   * Pruned replacement bytes for every boot manifest given the reached set.
   *
   * <p>A manifest with no kept bindings and no kept static defs keeps only
   * its constructor table ({@code emptyPrunedBytes}) when its module is in
   * {@code neededConModules}; otherwise both its class and its link manifest
   * leave the jar, so unreachable constructor tables never reach the
   * {@code Linker} (which registers every constructor of every manifest it
   * parses).
   */
  static void applyPruning(Map<String, byte[]> merged, Set<String> emittedLinkPaths,
      PruneIndex prune, Set<String> reached, Set<String> testConModules) {
    Set<String> extraModules = new HashSet<>();
    if (!prune.flushReached.isEmpty()) {
      for (String k : reached) {
        if (!prune.flushReached.contains(k)) {
          String m = prune.moduleByKey.get(k);
          if (m != null) {
            extraModules.add(m);
          }
        }
      }
    }
    // Constructor modules the surviving program can name: the flush roots,
    // the test's own manifests, and every boot manifest that survives
    // pruning with kept bindings or defs.
    Set<String> neededConModules = new HashSet<>(prune.flushConModules);
    neededConModules.addAll(testConModules);
    for (BootManifest bm : prune.manifests.values()) {
      if (emittedLinkPaths.contains(bm.linkPath)) {
        continue;
      }
      if (hasKeptBindingsOrDefs(bm, prune, extraModules, reached)) {
        neededConModules.addAll(bm.referencedConModules);
      }
    }
    for (BootManifest bm : prune.manifests.values()) {
      if (emittedLinkPaths.contains(bm.linkPath)) {
        continue;
      }
      if (!prune.flushReached.isEmpty() && !extraModules.contains(bm.module)) {
        if (!bm.flushHasKept) {
          dropUnlessConNeeded(merged, bm, neededConModules);
        } else {
          merged.put(bm.linkPath, bm.flushPrunedBytes);
        }
        continue;
      }
      List<Object> keptBindings = new ArrayList<>(bm.bindings.size());
      for (BootBinding bb : bm.bindings) {
        if (bb.alwaysKeep || (bb.key != null && reached.contains(bb.key))) {
          keptBindings.add(bb.entry);
        }
      }
      List<Object> keptDefs = List.of();
      if (bm.manifest.containsKey("static_defs")) {
        keptDefs = new ArrayList<>(bm.staticDefs.size());
        for (int i = 0; i < bm.staticDefs.size(); i++) {
          String k = bm.staticKeys.get(i);
          if (k == null || reached.contains(k)) {
            keptDefs.add(bm.staticDefs.get(i));
          }
        }
      }
      if (keptBindings.isEmpty() && keptDefs.isEmpty()) {
        dropUnlessConNeeded(merged, bm, neededConModules);
        continue;
      }
      Map<String, Object> pruned = new LinkedHashMap<>(bm.manifest);
      pruned.put("bindings", keptBindings);
      if (bm.manifest.containsKey("static_defs")) {
        pruned.put("static_defs", keptDefs);
      }
      pruneSlots(pruned, reached);
      merged.put(bm.linkPath,
          Json.render(pruned).getBytes(StandardCharsets.UTF_8));
    }
  }

  /**
   * RTS exception CAF identities the production Linker reaches under
   * {@code ghcjvm.allowUserFfi} (mirrors {@code Linker.RTS_EXCEPTION_CAFS}
   * and {@code Pruner.RTS_EXCEPTION_CAF_IDENTITIES}; a binding absent from
   * the boot manifests is skipped, exactly like the linker's extra-root
   * walk). The batch driver always runs with the flag on, and the program
   * jars it assembles run their production link with it on, so these are
   * fixed per-test roots here: an RTS placeholder delivered to a Haskell
   * {@code catch} resolves through the linked CAF, while a pruned-away CAF
   * degrades the handler install to the raw placeholder (which checkcasts
   * against single-constructor exception matches, e.g. the top handler's
   * {@code SomeException} case, and faults with a ClassCastException
   * during fault recovery instead of reporting the real exception).
   */
  private static final String[][] RTS_EXCEPTION_CAF_IDENTITIES = {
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

  /**
   * Whether a boot binding is a caf-kind RTS exception CAF the production
   * Linker reaches as an extra root (mirrors the {@code Pruner} caf-kind
   * gate: a non-caf binding with an RTS exception identity is never an
   * extra root).
   */
  @SuppressWarnings("unchecked")
  static boolean isRtsExceptionCaf(BootBinding bb) {
    if (bb == null || bb.entry == null || !"caf".equals(bb.entry.get("kind"))) {
      return false;
    }
    Object idRaw = bb.entry.get("id");
    if (!(idRaw instanceof Map)) {
      return false;
    }
    Map<String, Object> id = (Map<String, Object>) idRaw;
    Object module = id.get("module");
    Object name = id.get("name");
    for (String[] pair : RTS_EXCEPTION_CAF_IDENTITIES) {
      if (pair[0].equals(module) && pair[1].equals(name) && bb.module.equals(module)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Reachable boot binding keys from the test's own manifests plus the flush root.
   *
   * <p>Fails closed: an unparsable test manifest throws {@link IOException}
   * (reported as {@code io-error} for that test) instead of silently
   * pruning against an incomplete reachability set.
   */
  @SuppressWarnings("unchecked")
  static Set<String> computeReached(Map<String, byte[]> emitted, PruneIndex prune)
      throws IOException {
    Set<String> reached = new HashSet<>(prune.flushReached);
    Deque<String> work = new ArrayDeque<>();
    // D-139: test-owned binding keys excuse a missing boot entry.
    Set<String> testKeys = new HashSet<>();
    for (Map.Entry<String, byte[]> e : emitted.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      Object parsed;
      try {
        parsed = Json.parse(e.getValue(), Json.MAX_MANIFEST_DEPTH);
      } catch (Json.Refused ex) {
        throw new IOException(
            e.getKey() + ": test link manifest refused: " + oneLine(String.valueOf(ex.getMessage())));
      }
      if (!(parsed instanceof Map)) {
        continue;
      }
      Map<String, Object> manifest = (Map<String, Object>) parsed;
      Map<String, Map<String, Object>> staticByKey =
          indexStaticDefs(manifest.get("static_defs"));
      Object bindingsRaw = manifest.get("bindings");
      if (!(bindingsRaw instanceof List)) {
        continue;
      }
      for (Object b : (List<Object>) bindingsRaw) {
        if (!(b instanceof Map)) {
          continue;
        }
        Map<String, Object> entry = (Map<String, Object>) b;
        String k = renderKey(entry.get("id"));
        if (k != null) {
          work.push(k);
          testKeys.add(k);
        }
        // D-139: reference targets enter the walk without joining
        // testKeys, so a referenced-but-undefined binding still refuses.
        for (String rk : bindingRefKeys(entry, staticByKey)) {
          work.push(rk);
        }
      }
      // Test static defs may name boot bindings not otherwise referenced;
      // seed those too so the walk below covers them.
      Object defsRaw = manifest.get("static_defs");
      if (defsRaw instanceof List) {
        for (Object d : (List<Object>) defsRaw) {
          if (!(d instanceof Map)) {
            continue;
          }
          Map<String, Object> dm = (Map<String, Object>) d;
          // D-139: a static_defs row id is an emitted definition, so it
          // joins testKeys; its args targets are references and do not.
          String dk = renderKey(dm.get("id"));
          if (dk != null) {
            testKeys.add(dk);
          }
          Object args = dm.get("args");
          if (!(args instanceof List)) {
            continue;
          }
          for (Object a : (List<Object>) args) {
            if (!(a instanceof Map)) {
              continue;
            }
            Map<String, Object> am = (Map<String, Object>) a;
            if ("constructor".equals(am.get("kind"))) {
              continue;
            }
            Object st = am.get("static");
            if (!(st instanceof Map)) {
              continue;
            }
            if (!"binding".equals(((Map<String, Object>) st).get("entity"))) {
              continue;
            }
            String sk = renderKey(st);
            if (sk != null) {
              work.push(sk);
            }
          }
        }
      }
    }
    if (prune.flushReached.isEmpty()) {
      for (String fk : prune.flushKeys) {
        work.push(fk);
      }
    }
    // RTS exception CAFs are fixed per-test roots (the production Linker
    // reaches the same identities as extra roots): seed only bindings the
    // boot manifests actually define, so an absent binding is skipped like
    // the linker's extra-root walk instead of tripping the D-139 missing
    // binding refusal below. Their transitive references resolve through
    // the same walk and refuse fail-closed when genuinely absent.
    for (BootBinding bb : prune.byKey.values()) {
      if (isRtsExceptionCaf(bb) && bb.key != null) {
        work.push(bb.key);
      }
    }
    while (!work.isEmpty()) {
      String k = work.pop();
      if (!reached.add(k)) {
        continue;
      }
      BootBinding bb = prune.byKey.get(k);
      // D-139: missing boot references refuse unless the key is a test-owned
      // binding (which the live pruner resolves in the test module).
      if (bb == null) {
        if (testKeys.contains(k)) {
          continue;
        }
        throw new IOException("reachable binding is missing: " + k);
      }
      for (String rk : bb.refKeys) {
        if (!reached.contains(rk)) {
          work.push(rk);
        }
      }
    }
    return reached;
  }

  static String handle(Request req, Map<String, Doc> frozen, Map<String, byte[]> shared,
      PruneIndex prune) {
    return handle(req, frozen, Admission.forFrozenProgram(frozen), shared, prune);
  }

  static String handle(Request req, Map<String, Doc> frozen, Admission frozenAdmission,
      Map<String, byte[]> shared, PruneIndex prune) {
    Main.OptSettings opt = Main.OptSettings.current();
    Main.StatsCollector stats = req.statsJson == null ? null : new Main.StatsCollector();
    Map<String, OptCtx> optCtxByModule = new LinkedHashMap<>();
    Map<String, byte[]> testBytes = new LinkedHashMap<>();
    Map<String, Doc> testDocs = new LinkedHashMap<>();
    Map<String, Path> testPaths = new LinkedHashMap<>();
    List<String> modules = new ArrayList<>();
    for (String jstg : req.jstg) {
      Path p = Path.of(jstg);
      byte[] bytes;
      try {
        bytes = Files.readAllBytes(p);
      } catch (IOException e) {
        return result(req.id, "io-error", "cannot read " + p.getFileName() + ": " + e.getMessage(),
            modules, List.of(), null);
      }
      Doc d;
      try {
        d = Reader.read(bytes);
      } catch (Json.Refused e) {
        return result(req.id, "parse-refused",
            p.getFileName() + ": " + oneLine(String.valueOf(e.getMessage())), modules, List.of(),
            null);
      }
      OptCtx ctx = opt.newCtx();
      try {
        d = JstgOpt.run(d, opt.spec, ctx);
      } catch (RuntimeException e) {
        return result(req.id, "admission-refused",
            p.getFileName() + ": opt " + opt.spec + " refused: "
                + oneLine(String.valueOf(e.getMessage())),
            modules, List.of(), null);
      }
      if (frozen.containsKey(d.module()) || testDocs.containsKey(d.module())) {
        return result(req.id, "admission-refused", "module " + d.module() + " given twice",
            modules, List.of(), null);
      }
      optCtxByModule.put(d.module(), ctx);
      testBytes.put(d.module(), bytes);
      testDocs.put(d.module(), d);
      testPaths.put(d.module(), p);
      modules.add(d.module());
    }
    Map<String, byte[]> emitted = new TreeMap<>();
    try {
      // Same contract as the committed compiler path: agreement first,
      // then admission on the agreed program.
      agreeOverlay(frozen, testDocs);
      // Track C: attach this driver's closed-world worker index to the
      // request's own overlay admission (empty unless the driver runs
      // with -Dghcjvm.codegen.closedWorld=true). The shared frozen
      // admission is never mutated.
      Admission admission =
          frozenAdmission.withOverlay(testDocs).withClosedWorld(CLOSED_WORLD_WORKERS);
      for (Map.Entry<String, Doc> e : testDocs.entrySet()) {
        Path docPath = testPaths.get(e.getKey());
        if (docPath == null) {
          docPath = Path.of(e.getKey() + ".jstg.json");
        }
        Map<String, byte[]> one =
            Main.compileModule(admission, e.getValue(), null, docPath, testBytes.get(e.getKey()),
                null, optCtxByModule.get(e.getKey()), stats);
        for (Map.Entry<String, byte[]> en : one.entrySet()) {
          if (emitted.containsKey(en.getKey())) {
            return result(req.id, "admission-refused",
                e.getKey() + ": duplicate emitted entry " + en.getKey(), modules, List.of(),
                null);
          }
        }
        emitted.putAll(one);
      }
    } catch (StackOverflowError e) {
      // A too-deep test document refuses that test; it must never kill the
      // batch JVM (matches Main.TOO_DEEP).
      return result(req.id, "admission-refused", "TOO_DEEP: StackOverflowError", modules,
          List.of(), null);
    } catch (Codegen.Failure e) {
      return result(req.id, "codegen-failed", oneLine(String.valueOf(e.getMessage())), modules,
          List.of(), null);
    } catch (Json.Refused | Admission.Inconsistent e) {
      return result(req.id, "admission-refused", oneLine(String.valueOf(e.getMessage())), modules,
          List.of(), null);
    } catch (RuntimeException e) {
      // An unexpected compiler error refuses that test as a codegen
      // failure; it must never kill the batch JVM.
      return result(req.id, "codegen-failed", oneLine(e.toString()), modules,
          List.of(), null);
    }
    if (stats != null && req.statsJson != null) {
      try {
        Path sp = Path.of(req.statsJson);
        if (sp.getParent() != null) {
          Files.createDirectories(sp.getParent());
        }
        Files.writeString(sp, stats.renderJson(), StandardCharsets.UTF_8);
      } catch (IOException e) {
        return result(req.id, "io-error", "cannot write stats_json: " + oneLine(e.toString()),
            modules, List.of(), null);
      }
    }
    List<String> refused = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : emitted.entrySet()) {
      if (!e.getKey().endsWith(".link.json")) {
        continue;
      }
      String manifest = new String(e.getValue(), StandardCharsets.UTF_8);
      String[] segments = manifest.split("\"kind\":\"refused\"");
      for (int k = 1; k < segments.length && refused.size() < 5; k++) {
        String ctx = segments[k];
        refused.add(oneLine(e.getKey() + ": refused "
            + (ctx.length() > 200 ? ctx.substring(0, 200) : ctx)));
      }
    }
    if (req.compileOnly) {
      if (!refused.isEmpty()) {
        return result(req.id, "admission-refused", refused.get(0), modules, refused, null);
      }
      return result(req.id, "ok", "compiled-only", modules, refused, null);
    }
    Map<String, byte[]> merged = new LinkedHashMap<>(shared);
    merged.putAll(emitted);
    if (prune != null) {
      try {
        Set<String> reached = computeReached(emitted, prune);
        Set<String> emittedLinkPaths = new HashSet<>();
        for (String k : emitted.keySet()) {
          if (k.endsWith(".link.json")) {
            emittedLinkPaths.add(k);
          }
        }
        Set<String> testConModules = collectTestConModules(emitted);
        applyPruning(merged, emittedLinkPaths, prune, reached, testConModules);
      } catch (IOException e) {
        // Fail closed: refusing to ship a jar pruned against an
        // incomplete reachability set.
        return result(req.id, "io-error", "prune: " + oneLine(e.getMessage()),
            modules, refused, null);
      } catch (RuntimeException e) {
        // Pruning is a pure size optimization: never fail a compile on it.
        System.err.println("upstream-batch-driver: prune skipped for " + req.id + ": "
            + oneLine(String.valueOf(e.getMessage())));
      }
    }
    Path jar = Path.of(req.out);
    try {
      writeFastJar(jar, merged);
    } catch (IOException e) {
      return result(req.id, "io-error", "jar write: " + oneLine(String.valueOf(e.getMessage())),
          modules, refused, null);
    }
    return result(req.id, "ok", refused.isEmpty() ? "compiled" : "compiled with refusals",
        modules, refused, req.out);
  }

  static String result(String id, String status, String message, List<String> modules,
      List<String> refused, String jar) {
    StringBuilder sb = new StringBuilder();
    sb.append("{\"id\":\"").append(esc(id)).append("\",\"status\":\"").append(status)
        .append("\",\"message\":\"").append(esc(message)).append("\",\"modules\":[");
    for (int i = 0; i < modules.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append('"').append(esc(modules.get(i))).append('"');
    }
    sb.append("],\"refused\":[");
    for (int i = 0; i < refused.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append('"').append(esc(refused.get(i))).append('"');
    }
    sb.append("],\"jar\":");
    if (jar == null) {
      sb.append("null");
    } else {
      sb.append('"').append(esc(jar)).append('"');
    }
    sb.append('}');
    return sb.toString();
  }

  static void fatal(String message) {
    System.out.println("{\"event\":\"fatal\",\"message\":\"" + esc(oneLine(message)) + "\"}");
    System.out.flush();
    System.exit(1);
  }

  /**
   * Deterministic-ish scratch-jar write at best speed (~15ms): sorted
   * entries, fixed stamp, compression level 1. Scratch only; the committed
   * compiler path ({@link Main#writeJar}) is untouched.
   */
  static void writeFastJar(Path jar, Map<String, byte[]> entries) throws IOException {
    Path parent = jar.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Path tmp = jar.resolveSibling(jar.getFileName() + ".tmp");
    try (OutputStream os = Files.newOutputStream(tmp);
        ZipOutputStream zip = new ZipOutputStream(os)) {
      zip.setLevel(Deflater.BEST_SPEED);
      for (Map.Entry<String, byte[]> e : new TreeMap<>(entries).entrySet()) {
        ZipEntry z = new ZipEntry(e.getKey());
        z.setTimeLocal(Main.ENTRY_TIME);
        zip.putNextEntry(z);
        zip.write(e.getValue());
        zip.closeEntry();
      }
    }
    Files.move(tmp, jar, java.nio.file.StandardCopyOption.REPLACE_EXISTING,
        java.nio.file.StandardCopyOption.ATOMIC_MOVE);
  }
}
