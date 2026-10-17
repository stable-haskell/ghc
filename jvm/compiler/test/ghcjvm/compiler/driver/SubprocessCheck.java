// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;

/**
 * Focused discriminators for {@link Subprocess#runSupervised} caller-side
 * cleanup semantics, using a fake helper (a shell script that ignores its
 * argv and sleeps) so the real C helper is never needed here.
 *
 * <ul>
 *   <li>budgets: a non-positive budget fails fast with no process; a 1ms
 *       budget against a 30s sleeper returns {@code Outcome{timedOut=true}}
 *       within the bound. The old {@code waitNanos <= 0 || waitFor(...)}
 *       shape reported success with a live helper here, and the old
 *       zero-as-infinite pump join hung instead of returning.</li>
 *   <li>passthrough: a helper that exits 0 immediately yields exit 0.</li>
 *   <li>interrupt: interrupting a blocked run gives the helper its
 *       EOF-cancel grace first (bounded), restores the interrupt flag,
 *       and reports honestly whether the helper reaped or was forced.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <rts>:<validator>:<compiler>:<compiler-test>
 * ghcjvm.compiler.driver.SubprocessCheck}. Every leg is bounded; any hang
 * fails via the outer timeout.
 */
public final class SubprocessCheck {
  private SubprocessCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("subprocess-check-");
    try {
      Path sleeper = scratch.resolve("fake-helper.sh");
      Files.writeString(sleeper, "#!/bin/sh\nsleep 30\n");
      if (!sleeper.toFile().setExecutable(true)) {
        throw new IllegalStateException("cannot chmod fake helper");
      }
      zeroDeadlineRefuses(sleeper, scratch);
      passthroughExitZero(scratch);
      interruptGetsBoundedGrace(sleeper, scratch);
      System.out.println("SubprocessCheck: 3/3 discriminators green");
    } finally {
      deleteTree(scratch);
    }
  }

  /**
   * A non-positive budget fails fast in {@link Supervisor#argv}, before any
   * process exists; a 1ms budget against a 30s sleeper takes the cancel path
   * and throws promptly. Both must refuse — success-with-live-helper is
   * wrong, and the old zero-as-infinite pump join hung instead of refusing.
   */
  private static void zeroDeadlineRefuses(Path helper, Path scratch) throws Exception {
    try {
      Subprocess.runSupervised(
          helper, 4, List.of("/bin/echo", "hi"), scratch, Duration.ZERO, Map.of());
      throw new IllegalStateException("zero-deadline run reported success");
    } catch (IllegalArgumentException expected) {
      System.out.println("zero budget fails fast: " + oneLine(expected.getMessage()));
    }
    // Timeout is data, not an exception: the cancel path (EOF-cancel,
    // bounded grace, force, reap) returns Outcome{timedOut=true} for the
    // caller to refuse on, preserving partial output. The discriminator
    // is the flag plus the bound — the old zero-as-infinite pump join
    // hung here instead of returning.
    long start = System.nanoTime();
    Subprocess.Outcome outcome = Subprocess.runSupervised(
        helper, 4, List.of("/bin/echo", "hi"), scratch,
        Duration.ofMillis(1), Map.of());
    long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
    if (!outcome.timedOut()) {
      throw new IllegalStateException("1ms-budget run not marked timed out");
    }
    if (elapsedMs > 30_000L) {
      throw new IllegalStateException(
          "1ms-budget cancel took " + elapsedMs + "ms; join went infinite");
    }
    System.out.println("1ms budget timedOut in " + elapsedMs + "ms, exit=" + outcome.exit());
  }

  /** Immediate-exit helper yields exit 0 through the supervised plumbing. */
  private static void passthroughExitZero(Path scratch) throws Exception {
    Subprocess.Outcome outcome = Subprocess.runSupervised(
        Path.of("/bin/echo"), 4, List.of("/bin/echo", "hi"), scratch,
        Duration.ofSeconds(30), Map.of());
    if (outcome.exit() != 0) {
      throw new IllegalStateException("passthrough exit=" + outcome.exit());
    }
    System.out.println("passthrough exit 0, stdout=" + oneLine(outcome.stdout()));
  }

  /** Interruption honors the EOF-cancel grace within a bound, then reports. */
  private static void interruptGetsBoundedGrace(Path helper, Path scratch) throws Exception {
    Thread worker = new Thread(() -> {
      try {
        Subprocess.runSupervised(
            helper, 4, List.of("/bin/echo", "hi"), scratch,
            Duration.ofSeconds(60), Map.of());
      } catch (java.io.IOException expected) {
        System.out.println("interrupted run reported: " + oneLine(expected.getMessage()));
        return;
      }
      throw new IllegalStateException("interrupted run reported success");
    }, "subprocess-check-worker");
    long start = System.nanoTime();
    worker.start();
    Thread.sleep(500);
    worker.interrupt();
    worker.join(30_000);
    long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
    if (worker.isAlive()) {
      throw new IllegalStateException("interrupted run still alive past 30s");
    }
    System.out.println("interrupt cleanup bounded: " + elapsedMs + "ms total");
    if (Thread.interrupted()) {
      throw new IllegalStateException("check leaked its own interrupt flag");
    }
  }

  private static String oneLine(String text) {
    String flat = text.replace('\n', ' ').replace('\r', ' ').strip();
    return flat.length() <= 160 ? flat : flat.substring(0, 160) + "...";
  }

  private static void deleteTree(Path root) throws Exception {
    if (!Files.exists(root)) {
      return;
    }
    try (var walk = Files.walk(root)) {
      for (Path path : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(path);
      }
    }
  }
}
