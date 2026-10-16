// SPDX-License-Identifier: Apache-2.0
package jarhello;

/**
 * Harness-level argv echo fixture (NOT the packaged launcher).
 *
 * <p>Hand-built harness jars use this class as {@code Main-Class} to prove
 * byte-exact argv forwarding through the driver's {@code java -jar} spawn
 * path (spaces, quotes, unicode). It deliberately does NOT emulate
 * {@code ghcjvm.rts.JarMain}: routing, entry.json, and re-exec behavior
 * belong to the integrator-owned launcher and are covered by the queued
 * real-target legs. Stdout contract: {@code concat (map (++ "\n") args)};
 * no args prints nothing. Stderr stays empty, status 0.
 */
public final class EchoArgs {
  private EchoArgs() {}

  public static void main(String[] argv) {
    StringBuilder sb = new StringBuilder();
    for (String a : argv) {
      sb.append(a).append('\n');
    }
    System.out.print(sb.toString());
    System.out.flush();
  }
}
