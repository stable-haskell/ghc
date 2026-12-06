// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.Comparator;
import java.util.stream.Stream;

/**
 * Atomic publication of the final artifact.
 *
 * <p>Only the driver publishes: stages assemble their outputs
 * directly inside driver-owned staging directories, and this class
 * hashes the staged file <em>before</em> the atomic same-filesystem
 * rename onto the requested output. The previously published
 * artifact (if any) stays untouched until that rename. Staging names
 * are random ({@link Files#createTempDirectory}), never predictable
 * siblings, and every staging directory is removed on every exit
 * path — success or failure — so a failed copy can never leave a
 * partial behind.
 *
 * <p>Publish throughput: the pre-rename digest streams through the
 * shared file hasher (no {@code readAllBytes} heap copy of the staged
 * artifact); the single atomic rename still owns publication.
 * See Note [Driver boot publish throughput] in {@code Resources}.
 */
final class Publish {
  private Publish() {}

  /**
   * Creates a random, driver-owned staging directory on the output's
   * filesystem (same parent directory, hence the same filesystem, so
   * the final rename is atomic). The previous successful artifact is
   * never touched here.
   */
  static Path newPublishStage(Path finalOutput, String prefix) throws IOException {
    Path parent = finalOutput.toAbsolutePath().getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    } else {
      parent = Path.of(".").toAbsolutePath();
    }
    return Files.createTempDirectory(
        parent, finalOutput.getFileName() + "." + prefix + "-");
  }

  /**
   * Hashes {@code stagedFile} and moves it atomically onto {@code
   * finalOutput}, then removes {@code stageDir} whether the move
   * succeeded or not.
   *
   * @return the hex SHA-256 of the staged bytes, taken before the rename
   */
  static String publish(Path stagedFile, Path stageDir, Path finalOutput) throws IOException {
    String sha = Resources.sha256Hex(stagedFile);
    try {
      Files.move(stagedFile, finalOutput,
          StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
    } catch (IOException e) {
      throw new IOException("atomic publish to " + finalOutput + " failed", e);
    } finally {
      deleteTree(stageDir);
    }
    return sha;
  }

  /** Hex SHA-256 of a file (shared snapshot helper). */
  static String sha256Hex(Path file) throws IOException {
    return Resources.sha256Hex(file);
  }

  /**
   * Best-effort removal of one owned tree; failures are swallowed.
   *
   * <p>B-B3 single-pass delete: the reverse-ordered walk deletes
   * directly through the stream instead of materializing the listing
   * into intermediate lists first. Deletion order and best-effort
   * semantics are unchanged.
   */
  static void deleteTree(Path root) {
    if (root == null || !Files.exists(root)) {
      return;
    }
    try (Stream<Path> walk = Files.walk(root)) {
      walk.sorted(Comparator.reverseOrder()).forEach(path -> {
        try {
          Files.deleteIfExists(path);
        } catch (IOException ignored) {
          // Best effort: the build already failed or succeeded loudly
          // with its real cause; the pipeline notes a remaining tree.
        }
      });
    } catch (IOException ignored) {
      // Same as above.
    }
  }
}
