// SPDX-License-Identifier: Apache-2.0
package jarhello;

import java.net.URISyntaxException;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;

/**
 * Harness-level re-exec argv echo (NOT the packaged launcher).
 *
 * <p>First hop (no {@code --jarhello-reexeced} marker in argv): re-executes
 * {@code java -jar <own jar> --jarhello-reexeced <original argv...>} via
 * {@link ProcessBuilder} with no shell, inheriting stdio, and exits with the
 * second hop's status. Second hop (marker present): echoes the remaining
 * arguments line-per-arg, exactly like {@link EchoArgs}.
 *
 * <p>This proves byte-exact argv forwarding across a re-exec hop at harness
 * level (spaces, quotes, unicode). It deliberately does NOT emulate
 * {@code ghcjvm.rts.JarMain}: the launcher's own re-exec chain is covered by
 * the queued real-target legs. Stdout contract on the second hop:
 * {@code concat (map (++ "\n") args)}; stderr stays empty, status 0.
 */
public final class ReexecEcho {
  static final String MARKER = "--jarhello-reexeced";

  private ReexecEcho() {}

  public static void main(String[] argv) throws Exception {
    boolean reexeced = false;
    List<String> rest = new ArrayList<>();
    for (String a : argv) {
      if (!reexeced && MARKER.equals(a)) {
        reexeced = true;
      } else {
        rest.add(a);
      }
    }
    if (!reexeced) {
      int status = reexec(argv);
      System.exit(status);
      return;
    }
    StringBuilder sb = new StringBuilder();
    for (String a : rest) {
      sb.append(a).append('\n');
    }
    System.out.print(sb.toString());
    System.out.flush();
  }

  private static int reexec(String[] argv)
      throws java.io.IOException, InterruptedException, URISyntaxException {
    Path ownJar = Paths.get(
        ReexecEcho.class.getProtectionDomain().getCodeSource().getLocation().toURI());
    String javaBin = Paths.get(System.getProperty("java.home"), "bin", "java").toString();
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin);
    cmd.add("-jar");
    cmd.add(ownJar.toString());
    cmd.add(MARKER);
    for (String a : argv) {
      cmd.add(a);
    }
    Process child = new ProcessBuilder(cmd).inheritIO().start();
    return child.waitFor();
  }
}
