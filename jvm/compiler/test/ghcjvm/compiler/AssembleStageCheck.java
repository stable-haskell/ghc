// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.ArrayList;
import java.util.List;

/**
 * Contract checks for {@link AssembleExecutable} staging placement:
 * the assembly scratch directory is created ADJACENT to the output
 * jar's parent (an already-owned build directory), never in the host
 * default temp location, and is removed on both success-path entry
 * and every failure path.
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.AssembleStageCheck
 * </pre>
 */
final class AssembleStageCheck {
  private static int checks;

  private AssembleStageCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  public static void main(String[] argv) throws Exception {
    Path work = Files.createTempDirectory("assemble-stage-check");
    try {
      Path out = work.resolve("sub").resolve("Main.jar");
      check("absolute-out-parent",
          AssembleExecutable.stageParent(out).equals(work.resolve("sub").toAbsolutePath()));

      Path spaced = work.resolve("dir with spaces").resolve("Main.jar");
      check("spaced-out-parent",
          AssembleExecutable.stageParent(spaced)
              .equals(work.resolve("dir with spaces").toAbsolutePath()));

      Path bare = Path.of("Main.jar");
      check("bare-filename-parent-is-cwd",
          AssembleExecutable.stageParent(bare).equals(Path.of("").toAbsolutePath()));

      // Unwritable out parent must refuse loudly at stage creation:
      // this discriminates out-adjacent staging from host-temp
      // staging (the host temp directory stays writable here).
      Path roDir = work.resolve("readonly");
      Files.createDirectories(roDir);
      Files.setPosixFilePermissions(roDir,
          PosixFilePermissions.fromString("r-xr-xr-x"));
      Path roOut = roDir.resolve("Main.jar");
      var err = new ByteArrayOutputStream();
      var savedErr = System.err;
      System.setErr(new PrintStream(err, true, StandardCharsets.UTF_8));
      int rc;
      try {
        rc = AssembleExecutable.run(new String[] {
            "--program", work.resolve("missing.jar").toString(),
            "--rts", work.toString(),
            "--out", roOut.toString()});
      } finally {
        System.setErr(savedErr);
        Files.setPosixFilePermissions(roDir,
            PosixFilePermissions.fromString("rwxr-xr-x"));
      }
      check("unwritable-parent-refuses",
          rc == 1 && err.toString(StandardCharsets.UTF_8).contains("cannot stage"));

      // Failure AFTER staging still cleans the adjacent stage dir.
      Path failDir = work.resolve("failcase");
      Files.createDirectories(failDir);
      Path failOut = failDir.resolve("Main.jar");
      var err2 = new ByteArrayOutputStream();
      System.setErr(new PrintStream(err2, true, StandardCharsets.UTF_8));
      int rc2;
      try {
        rc2 = AssembleExecutable.run(new String[] {
            "--program", work.resolve("missing.jar").toString(),
            "--rts", work.toString(),
            "--out", failOut.toString()});
      } finally {
        System.setErr(savedErr);
      }
      List<Path> leftovers = new ArrayList<>();
      try (var s = Files.list(failDir)) {
        s.filter(p -> p.getFileName().toString().startsWith("ghcjvm-assemble"))
            .forEach(leftovers::add);
      }
      check("missing-program-refuses", rc2 == 1);
      check("fail-path-no-leftover-stage", leftovers.isEmpty());

      System.out.println("AssembleStageCheck: " + checks + " checks passed");
    } finally {
      deleteTree(work);
    }
  }

  private static void deleteTree(Path root) throws Exception {
    try (var walk = Files.walk(root)) {
      for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }
}
