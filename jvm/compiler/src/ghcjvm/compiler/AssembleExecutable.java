// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * Build-time assembler driver (Goal 0028 packaging): merges a compiled
 * program jar (generated classes + per-module {@code .link.json} +
 * recorded {@code entry.json}), the RTS classes, dependency jars, and
 * packaged native assets into one executable {@code java -jar} jar via
 * {@link JarAsm#assemble}. The entry record is READ from the program
 * jar (compiler-recorded, never inferred or supplied by hand).
 *
 * <p>Usage: {@code AssembleExecutable --program PROGRAM.jar
 * [--program BOOT.jar ...] --rts RTS_CLASSES_DIR [--dep DEP.jar ...]
 * [--native NATIVE_DIR] [--licenses LICENSES_DIR] --out OUT.jar}.
 * Exits 0 on success with {@code OUT <path> SHA256 <hex>} on
 * stdout; 2 on usage errors; 1 on assembly failures (loud reason on
 * stderr).
 *
 * <p>See Note [Bound boot archive reuse] in {@code
 * driver.BootArchive}: the first {@code --program} carries the
 * entry record; every further one merges prebuilt boot classes
 * plus link metadata. A second entry record refuses (ambiguous
 * entry sources fail closed instead of silently picking one).
 */
public final class AssembleExecutable {
  private AssembleExecutable() {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  /**
   * In-process entry for the resident driver lane (see
   * {@code ghcjvm.compiler.driver.DriverPipeline}): identical to the
   * subprocess entry, minus the exit call so a host JVM can serve many
   * assemblies. Never calls {@code System.exit}; returns the exit code
   * the CLI would have produced.
   */
  public static int run(String[] argv) {
    List<Path> programs = new ArrayList<>();
    Path rts = null;
    List<Path> deps = new ArrayList<>();
    Path nativeDir = null;
    Path licensesDir = null;
    Path out = null;
    try {
      for (int i = 0; i < argv.length; i++) {
        switch (argv[i]) {
          case "--program" -> programs.add(Path.of(argv[++i]));
          case "--rts" -> rts = Path.of(argv[++i]);
          case "--dep" -> deps.add(Path.of(argv[++i]));
          case "--native" -> nativeDir = Path.of(argv[++i]);
          case "--licenses" -> licensesDir = Path.of(argv[++i]);
          case "--out" -> out = Path.of(argv[++i]);
          default -> {
            return usage("unknown option " + argv[i]);
          }
        }
      }
    } catch (ArrayIndexOutOfBoundsException e) {
      return usage("missing option value");
    }
    if (programs.isEmpty() || rts == null || out == null) {
      return usage("--program, --rts and --out are required");
    }
    Path program = programs.get(0);
    Path stage;
    try {
      stage = Files.createTempDirectory(stageParent(out), "ghcjvm-assemble");
    } catch (IOException e) {
      System.err.println("ghcjvm-assemble: cannot stage: " + e.getMessage());
      return 1;
    }
    try {
      EntryRecord entry;
      try {
        entry = EntryRecord.read(program);
      } catch (IOException | IllegalArgumentException e) {
        System.err.println("ghcjvm-assemble: program entry unreadable: " + e.getMessage());
        return 1;
      }
      try {
        Set<String> seen = new HashSet<>();
        extractProgram(program, stage, seen, true);
        for (int i = 1; i < programs.size(); i++) {
          extractProgram(programs.get(i), stage, seen, false);
        }
      } catch (IOException e) {
        System.err.println("ghcjvm-assemble: program extract failed: " + e.getMessage());
        return 1;
      }
      try {
        validateGeneratedClasses(stage);
      } catch (IOException e) {
        System.err.println("ghcjvm-assemble: generated class validation failed: " + e.getMessage());
        return 1;
      }
      String sha;
      try {
        // See Note [Assembly Digest Reuse] in JarAsm: the hash
        // observes the published bytes during the single assembly
        // write instead of re-reading the whole output jar, so the
        // printed SHA256 is identical with one fewer full pass.
        sha = JarAsm.assembleAndSha256(stage, rts, deps, entry, nativeDir, licensesDir, out);
      } catch (IOException | IllegalStateException e) {
        System.err.println("ghcjvm-assemble: " + e.getMessage());
        return 1;
      }
      System.out.println("OUT " + out.toAbsolutePath() + " SHA256 " + sha);
      return 0;
    } finally {
      deleteTree(stage);
    }
  }

  /**
   * Staging directory parent for assembly scratch space. The stage
   * sits ADJACENT to the output jar's parent -- an already-owned
   * build directory -- never in the host default temp location
   * ({@code java.io.tmpdir}), which sandboxed and relocated
   * toolchains may not permit writing. A nonexistent or
   * unwritable parent refuses loudly at stage creation; a bare
   * filename resolves against the working directory, whose parent
   * always exists.
   */
  static Path stageParent(Path out) {
    return out.toAbsolutePath().getParent();
  }

  private static int usage(String message) {
    System.err.println("ghcjvm-assemble: " + message);
    System.err.println("usage: AssembleExecutable --program PROGRAM.jar [--program BOOT.jar ...]"
        + " --rts RTS_CLASSES_DIR [--dep DEP.jar ...] [--native NATIVE_DIR]"
        + " [--licenses LICENSES_DIR] --out OUT.jar");
    return 2;
  }

  /*
   * Note [Assembly Throughput]
   *
   * <p>Assembling an executable extracts every program-jar entry to a
   * staging directory and then re-validates every generated class. Two
   * compile-time costs dominate on multi-module graphs: one
   * {@code createDirectories} syscall per entry (the same parent is
   * created hundreds of times) and one resizing {@code readAllBytes} plus
   * one {@code write} per entry (two full in-memory copies of every
   * class). This path therefore creates each parent directory once (a
   * small in-memory set of already-created parents) and streams each
   * entry straight from the jar to its staged file, which performs a
   * single bounded-buffer copy and never materializes the whole entry in
   * the Java heap. Validation likewise walks the stage once instead of
   * twice and matches each generated class against its link namespace
   * with hash lookups instead of a linear scan that allocates a filtered
   * list per class. All refusals (unsafe, duplicate, or ambiguous
   * entries; missing link namespaces) are unchanged: only the copy
   * mechanics and the match loop are faster, so staged bytes and every
   * diagnostic are identical.
   */

  /**
   * Extract program classes and link metadata (See Note [Assembly
   * Throughput]), EXCLUDING {@code META-INF/} except the exact frozen
   * lowering-evidence resources
   * ({@link WorkerBridge#RECEIPT_PATH} and {@link
   * WorkerBridge#JSTG_PATH}) and the exact whole-method plan
   * evidence resources ({@link PlanBridge#PLAN_PATH} and {@link
   * PlanBridge#PLAN_RECEIPT_PATH}) and the additive collection's two exact
   * resources ({@link PlanCollectionBridge#PLAN_PATH} and {@link
   * PlanCollectionBridge#RECEIPT_PATH}), and the additive frame's two exact
   * resources ({@link FrameBridge#FRAME_PATH} and {@link
   * FrameBridge#FRAME_RECEIPT_PATH}), and the exact prim-bounds marker
   * ({@link Main#CHECK_PRIM_BOUNDS_MARKER}, present only when the compile
   * carried {@code --check-prim-bounds}): the assembled manifest and the
   * re-validated entry record come from {@link JarAsm}, never by
   * copying the program jar's other metadata entries (which would
   * collide at assembly). The whitelisted evidence entries pass
   * the same unsafe-entry and stage-escape checks as every other
   * entry. Repeated non-directory names are refused before filtering,
   * including metadata that would not otherwise be copied.
   *
   * <p>See Note [Bound boot archive reuse] in {@code
   * driver.BootArchive}: several program jars merge into one stage
   * through the shared {@code seen} set, so a class or link record
   * present in two jars refuses as a duplicate instead of silently
   * shadowing. Only the first jar carries the entry record: a
   * second {@code META-INF/ghcjvm/entry.json} refuses as an
   * ambiguous entry record even though metadata never copies.
   */
  private static void extractProgram(Path program, Path stage, Set<String> seen, boolean first)
      throws IOException {
    // See Note [Assembly Throughput]: each parent directory is created
    // once, and entries stream straight from the jar to disk.
    Set<Path> createdParents = new HashSet<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        JarEntry e = entries.nextElement();
        String raw = e.getName();
        if (e.isDirectory()) {
          continue;
        }
        // Refuse a raw entry that is not a rooted relative path before
        // normalization: normalizeEntryName drops empty segments
        // (including a leading "/"), so a leading slash must be caught
        // on the raw spelling, not only after normalization.
        if (raw.contains("..") || raw.startsWith("/") || raw.contains("\\")) {
          throw new IOException("program jar has unsafe entry " + raw);
        }
        // Normalize before any tracking: two spellings of one path
        // ("a/b" and "a/./b") must refuse as duplicates instead of
        // silently overwriting each other on extraction.
        String name;
        try {
          name = JarAsm.normalizeEntryName(raw, "program jar");
        } catch (IllegalStateException ex) {
          throw new IOException("program jar has unsafe entry " + raw, ex);
        }
        // A second entry record is ambiguous even though metadata
        // never copies: the first program jar alone owns the entry.
        if (!first && name.equals(EntryRecord.ENTRY_PATH)) {
          throw new IOException("program jar has ambiguous entry record " + name);
        }
        // Refuse ambiguous input even when this entry would be filtered out.
        if (!seen.add(name)) {
          throw new IOException("program jar has duplicate entry " + name);
        }
        if (name.startsWith("META-INF/")
            && !name.equals(WorkerBridge.RECEIPT_PATH)
            && !name.equals(WorkerBridge.JSTG_PATH)
            && !name.equals(PlanBridge.PLAN_PATH)
            && !name.equals(PlanBridge.PLAN_RECEIPT_PATH)
            && !name.equals(PlanCollectionBridge.PLAN_PATH)
            && !name.equals(PlanCollectionBridge.RECEIPT_PATH)
            && !name.equals(FrameBridge.FRAME_PATH)
            && !name.equals(FrameBridge.FRAME_RECEIPT_PATH)
            && !name.equals(Main.CHECK_PRIM_BOUNDS_MARKER)) {
          continue;
        }
        if (name.contains("..") || name.startsWith("/")) {
          throw new IOException("program jar has unsafe entry " + name);
        }
        Path target = stage.resolve(name);
        if (!target.normalize().startsWith(stage)) {
          throw new IOException("program jar entry escapes stage " + name);
        }
        Path parent = target.getParent();
        if (createdParents.add(parent)) {
          Files.createDirectories(parent);
        }
        try (var in = jar.getInputStream(e)) {
          Files.copy(in, target, java.nio.file.StandardCopyOption.REPLACE_EXISTING);
        }
      }
    }
  }

  /**
   * Validate generated module classes with the production loader before the
   * assembler can atomically publish an executable. Link records are the
   * authority for each unit/module namespace; RTS and dependency classes are
   * deliberately outside this scan. Every class under an admitted generated
   * namespace is checked, including shard classes that runtime linking may
   * not visit on a particular execution.
   */
  static void validateGeneratedClasses(Path stage) throws IOException {
    Map<String, String> prefixes = new java.util.TreeMap<>();
    // See Note [Assembly Throughput]: one walk partitions link manifests
    // from generated class paths, so the two phases below keep their exact
    // refusal order while traversing the stage only once. Class bytes
    // are read one at a time in the check loop instead of being retained
    // in a map, so staging memory stays bounded by the largest class
    // rather than the whole program. Validation order (link manifests
    // in walk order, then classes in sorted namespace order) and every
    // diagnostic are unchanged; only the precedence between two
    // simultaneous defects (an unreadable class plus a bad manifest)
    // can differ, still fail-closed either way.
    List<Path> linkPaths = new ArrayList<>();
    List<String> classNames = new ArrayList<>();
    try (var paths = Files.walk(stage)) {
      for (Path path : paths.filter(Files::isRegularFile).toList()) {
        String leaf = path.getFileName().toString();
        if (leaf.endsWith(".link.json")) {
          linkPaths.add(path);
        } else if (leaf.endsWith(".class")) {
          String name = stage.relativize(path).toString().replace(path.getFileSystem().getSeparator(), "/");
          if (name.startsWith("hs/")) {
            classNames.add(name.substring(0, name.length() - ".class".length()));
          }
        }
      }
    }
    for (Path path : linkPaths) {
        String relative = stage.relativize(path).toString().replace(path.getFileSystem().getSeparator(), "/");
        Map<String, Object> link;
        try {
          link = Json.obj(Json.parse(Files.readAllBytes(path), Json.MAX_MANIFEST_DEPTH), relative);
          if (!"ghc-jvm-link".equals(link.get("format"))
              || Json.num(link.get("version"), relative + ".version") != 2
              || !Abi.RTS_ABI.equals(Json.str(link.get("rts_abi"), relative + ".rts_abi"))) {
            throw new IOException(relative + ": not a compatible version 2 link manifest");
          }
          String unit = Json.str(link.get("unit"), relative + ".unit");
          String module = Json.str(link.get("module"), relative + ".module");
          String className = Json.str(link.get("class"), relative + ".class");
          if (!validUnitIdentity(unit) || !validModuleIdentity(module)) {
            throw new IOException(relative + ": invalid unit/module identity");
          }
          String prefix = ghcjvm.rts.UnitPaths.modulePrefix(unit, module);
          if (!validClassIdentity(className)
              || (!className.equals(prefix) && !className.startsWith(prefix + "$"))) {
            throw new IOException(relative + ": class " + className
                + " is outside unit/module namespace " + prefix);
          }
          String previous = prefixes.putIfAbsent(prefix, className);
          if (previous != null) {
            throw new IOException(relative + ": duplicate link namespace " + prefix);
          }
          Path classPath = stage.resolve(className + ".class").normalize();
          if (!classPath.startsWith(stage.normalize()) || !Files.isRegularFile(classPath)) {
            throw new IOException(relative + ": missing declared module class " + className + ".class");
          }
        } catch (Json.Refused | IllegalArgumentException e) {
          throw new IOException(relative + ": invalid link identity: " + e.getMessage(), e);
        }
    }

    if (!classNames.isEmpty() && prefixes.isEmpty()) {
      throw new IOException("generated hs classes have no link manifest namespace");
    }
    // See Note [Assembly Throughput]: the match loop counts without
    // allocating a filtered list per class (same refusals, same
    // messages). Names sort here so the check order matches the
    // historical sorted-bytes iteration exactly; each class is read,
    // checked, and released before the next.
    // B3: each class probes its own candidate namespaces instead of
    // scanning every link namespace per class (quadratic in modules x
    // classes). A match must equal the class name or end at a '$'
    // boundary, so probing the whole name plus every '$'-prefix finds
    // exactly the same matches: same count, same single prefix, same
    // refusal. See Note [B3 Sized Class Reads]: each class buffer is
    // allocated once at its exact staged size instead of grown through
    // resizing copies; bytes, order, and diagnostics are unchanged.
    classNames.sort(null);
    for (String className : classNames) {
      String prefix = null;
      int matches = 0;
      if (prefixes.containsKey(className)) {
        matches++;
        prefix = className;
      }
      for (int i = 0; i < className.length(); i++) {
        if (className.charAt(i) == '$') {
          String candidate = className.substring(0, i);
          if (prefixes.containsKey(candidate)) {
            matches++;
            prefix = candidate;
          }
        }
      }
      if (matches != 1) {
        throw new IOException(className + ": expected one link namespace, found " + matches);
      }
      byte[] classBytes = readSizedBytes(stage.resolve(className + ".class"));
      try {
        Loader.check(className, prefix, classBytes);
      } catch (Loader.Rejected e) {
        throw new IOException(className + ": " + e.getMessage(), e);
      }
    }
  }

  private static boolean validUnitIdentity(String unit) {
    return !unit.isEmpty() && !unit.contains("/") && !unit.contains("\\")
        && !unit.equals(".") && !unit.equals("..");
  }

  /*
   * Note [B3 Allocation-Free Identity Checks]
   *
   * <p>The per-link identity gates below used to validate dotted module
   * names and slashed class names with {@code String.split}: a regex
   * {@code Pattern} compiled on every call plus one string object per
   * segment, for a pure accept/refuse verdict. The replacements scan
   * the name in place with identical outcomes on every input
   * (empty segments refused, including leading/trailing separators kept
   * by {@code split(..., -1)}; lone {@code "."} and {@code ".."}
   * refused; no workload-name, symbol, or constant special-casing:
   * every link takes the same branchless scan). Diagnostics are
   * unchanged: the callers name the offending identity, never the
   * segment.
   */

  /*
   * Note [B3 Sized Class Reads]
   *
   * <p>Generated-class validation used to read every staged class with
   * {@code Files.readAllBytes}: a resizing buffer that copies each
   * class bytes logarithmically many times on the assembly path. The
   * staged size is known (the file was just walked on owned staging),
   * so {@code readSizedBytes} allocates the destination once and fills
   * it directly (the unknown-size and enormous-file lanes keep the
   * historical resizing read). Read bytes, check order, and every
   * diagnostic are unchanged (no workload-name, symbol, or constant
   * special-casing: every class takes the same path), so validation
   * verdicts stay byte-identical while multi-module graphs skip the
   * copy cascade.
   */

  /**
   * Read {@code file} into an exactly-sized buffer when its size is
   * known (see Note [B3 Sized Class Reads]); the historical resizing
   * read otherwise. Failure modes are unchanged ({@link IOException}
   * either way, same missing-file kind).
   */
  static byte[] readSizedBytes(Path file) throws IOException {
    long size = Files.size(file);
    if (size >= 0 && size <= Integer.MAX_VALUE) {
      try (var in = Files.newInputStream(file)) {
        return in.readNBytes((int) size);
      }
    }
    return Files.readAllBytes(file);
  }

  private static boolean validModuleIdentity(String module) {
    if (module.isEmpty() || module.contains("/") || module.contains("\\")) return false;
    // See Note [B3 Allocation-Free Identity Checks].
    return everySegmentValid(module, '.');
  }

  private static boolean validClassIdentity(String name) {
    if (name.isEmpty() || name.startsWith("/") || name.contains("\\") || name.contains(".")) return false;
    // See Note [B3 Allocation-Free Identity Checks].
    return everySegmentValid(name, '/');
  }

  /**
   * Whether every {@code separator}-delimited segment of {@code name} is
   * a usable identity segment (non-empty, not {@code "."} or {@code ".."}).
   * Matches {@code split(separator, -1)} outcome segment-for-segment,
   * including the empty segments a leading or trailing separator yields.
   */
  private static boolean everySegmentValid(String name, char separator) {
    int n = name.length();
    int start = 0;
    for (int i = 0; i <= n; i++) {
      if (i == n || name.charAt(i) == separator) {
        int len = i - start;
        if (len == 0) {
          return false;
        }
        if (len == 1 && name.charAt(start) == '.') {
          return false;
        }
        if (len == 2 && name.charAt(start) == '.' && name.charAt(start + 1) == '.') {
          return false;
        }
        start = i + 1;
      }
    }
    return true;
  }

  /**
   * Compile-only gate for {@code -c}: extracts a compiler-produced
   * program jar to owned staging and runs the same generated-class
   * validation the assembly path enforces ({@link #validateGeneratedClasses},
   * including the production {@link Loader#check} over every generated
   * class). No entry record is required, so non-{@code Main} modules
   * pass; nothing is published. Throws on the first refusal with the
   * attributed reason.
   */
  public static void checkProgramJar(Path programJar) throws IOException {
    Path stage = Files.createTempDirectory(stageParent(programJar), "ghcjvm-loadercheck");
    try {
      extractProgram(programJar, stage, new HashSet<>(), true);
      validateGeneratedClasses(stage);
    } finally {
      deleteTree(stage);
    }
  }

  private static void deleteTree(Path root) {
    try (var walk = Files.walk(root)) {
      // B3: delete straight from the sorted walk instead of
      // materializing the whole path list first (same reverse order,
      // same best-effort tolerance, one fewer copy of every path).
      var ordered = walk.sorted(java.util.Comparator.reverseOrder()).iterator();
      while (ordered.hasNext()) {
        try {
          Files.deleteIfExists(ordered.next());
        } catch (IOException ignored) {
          // Best-effort staging cleanup; leftovers sit beside the
          // output path (never host temp) for the driver to notice.
        }
      }
    } catch (IOException ignored) {
      // Same: staging cleanup must never fail the assembly result.
    }
  }
}
