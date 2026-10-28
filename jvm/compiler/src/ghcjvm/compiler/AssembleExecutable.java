// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.List;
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
 * <p>Usage: {@code AssembleExecutable --program PROGRAM.jar --rts
 * RTS_CLASSES_DIR [--dep DEP.jar ...] [--native NATIVE_DIR] [--licenses
 * LICENSES_DIR] --out OUT.jar}. Exits 0 on success with {@code OUT
 * <path> SHA256 <hex>} on
 * stdout; 2 on usage errors; 1 on assembly failures (loud reason on
 * stderr).
 */
public final class AssembleExecutable {
  private AssembleExecutable() {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    Path program = null;
    Path rts = null;
    List<Path> deps = new ArrayList<>();
    Path nativeDir = null;
    Path licensesDir = null;
    Path out = null;
    try {
      for (int i = 0; i < argv.length; i++) {
        switch (argv[i]) {
          case "--program" -> program = Path.of(argv[++i]);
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
    if (program == null || rts == null || out == null) {
      return usage("--program, --rts and --out are required");
    }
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
        extractProgram(program, stage);
      } catch (IOException e) {
        System.err.println("ghcjvm-assemble: program extract failed: " + e.getMessage());
        return 1;
      }
      try {
        JarAsm.assemble(stage, rts, deps, entry, nativeDir, licensesDir, out);
      } catch (IOException | IllegalStateException e) {
        System.err.println("ghcjvm-assemble: " + e.getMessage());
        return 1;
      }
      byte[] bytes = Files.readAllBytes(out);
      String sha = HexFormat.of().formatHex(
          MessageDigest.getInstance("SHA-256").digest(bytes));
      System.out.println("OUT " + out.toAbsolutePath() + " SHA256 " + sha);
      return 0;
    } catch (IOException | java.security.NoSuchAlgorithmException e) {
      System.err.println("ghcjvm-assemble: " + e.getMessage());
      return 1;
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
    System.err.println("usage: AssembleExecutable --program PROGRAM.jar --rts RTS_CLASSES_DIR"
        + " [--dep DEP.jar ...] [--native NATIVE_DIR] [--licenses LICENSES_DIR] --out OUT.jar");
    return 2;
  }

  /**
   * Extract program classes and link metadata, EXCLUDING {@code
   * META-INF/} except the exact frozen lowering-evidence resources
   * ({@link WorkerBridge#RECEIPT_PATH} and {@link
   * WorkerBridge#JSTG_PATH}) and the exact whole-method plan
   * evidence resources ({@link PlanBridge#PLAN_PATH} and {@link
   * PlanBridge#PLAN_RECEIPT_PATH}) and the additive collection's two exact
   * resources ({@link PlanCollectionBridge#PLAN_PATH} and {@link
   * PlanCollectionBridge#RECEIPT_PATH}), and the additive frame's two exact
   * resources ({@link FrameBridge#FRAME_PATH} and {@link
   * FrameBridge#FRAME_RECEIPT_PATH}): the assembled manifest and the
   * re-validated entry record come from {@link JarAsm}, never by
   * copying the program jar's other metadata entries (which would
   * collide at assembly). The whitelisted evidence entries pass
   * the same unsafe-entry and stage-escape checks as every other
   * entry. Repeated non-directory names are refused before filtering,
   * including metadata that would not otherwise be copied.
   */
  private static void extractProgram(Path program, Path stage) throws IOException {
    Set<String> seen = new HashSet<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        JarEntry e = entries.nextElement();
        String raw = e.getName();
        if (e.isDirectory()) {
          continue;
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
            && !name.equals(FrameBridge.FRAME_RECEIPT_PATH)) {
          continue;
        }
        if (name.contains("..") || name.startsWith("/")) {
          throw new IOException("program jar has unsafe entry " + name);
        }
        Path target = stage.resolve(name);
        if (!target.normalize().startsWith(stage)) {
          throw new IOException("program jar entry escapes stage " + name);
        }
        Files.createDirectories(target.getParent());
        Files.write(target, jar.getInputStream(e).readAllBytes());
      }
    }
  }

  private static void deleteTree(Path root) {
    try (var walk = Files.walk(root)) {
      List<Path> paths = walk.sorted(java.util.Comparator.reverseOrder()).toList();
      for (Path p : paths) {
        try {
          Files.deleteIfExists(p);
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
