// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Compile-only class gate for {@code -c} (both the Java and Python
 * driver lanes): runs the production loader validation over a
 * compiler-produced program jar without requiring an entry record,
 * pruning, or executable assembly.
 *
 * <p>Usage: {@code LoaderCheck --program PROGRAM.jar}. Exits 0 when
 * every generated class passes {@link AssembleExecutable#checkProgramJar}
 * (link-manifest namespaces plus {@code Loader.check}); 2 on usage
 * errors; 1 on validation failures with the attributed reason on
 * stderr. Prints nothing on success so quiet {@code -c} builds stay
 * silent like {@code ghc -c}.
 */
public final class LoaderCheck {
  private LoaderCheck() {}

  /** Fixed usage lines (hoisted: the CLI builds no strings on any path). */
  private static final String USAGE_PREFIX = "ghc-jvm-loadercheck: ";
  private static final String USAGE_HELP = "usage: LoaderCheck --program PROGRAM.jar";

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    Path program = null;
    for (int i = 0; i < argv.length; i++) {
      if (argv[i].equals("--program") && i + 1 < argv.length) {
        program = Path.of(argv[++i]);
      } else {
        return usage("unknown option " + argv[i]);
      }
    }
    if (program == null) {
      return usage("--program PROGRAM.jar is required");
    }
    if (!Files.isRegularFile(program)) {
      return usage("program jar is not a regular file: " + program);
    }
    try {
      AssembleExecutable.checkProgramJar(program);
    } catch (java.io.IOException e) {
      System.err.println("ghc-jvm-loadercheck: " + e.getMessage());
      return 1;
    }
    return 0;
  }

  private static int usage(String message) {
    System.err.println(USAGE_PREFIX + message);
    System.err.println(USAGE_HELP);
    return 2;
  }
}
