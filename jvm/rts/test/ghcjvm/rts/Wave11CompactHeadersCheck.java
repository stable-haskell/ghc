// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Focused checks for Perf Wave 11-6 (JEP 519 compact object headers, JDK 25).
 *
 * <p>Pins the {@link Reexec} contract: the exec'd child gains {@code
 * -XX:+UseCompactObjectHeaders} by default, independently of the W3-6
 * huge-methods dimension (an explicit {@code DontCompileHugeMethods} choice
 * of either polarity preserves the user's choice yet still gains the
 * compact default); an explicit {@code -XX:-UseCompactObjectHeaders}
 * opt-out is preserved and never overridden; both polarities are
 * allowlisted (which {@link StartupTimings} inherits automatically via its
 * {@code Reexec.allowlistedResourceFlag} delegation); and a real child JVM
 * executes successfully with each polarity while observing the exact flag
 * in its own VM input arguments.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave11CompactHeadersCheck}. Exits nonzero on any failure.
 */
public final class Wave11CompactHeadersCheck {
  private Wave11CompactHeadersCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 1 && args[0].equals("print-input-args")) {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        System.out.println(arg);
      }
      return;
    }
    runAll();
  }

  private static void runAll() throws Exception {
    defaultInjectionPin();
    hugeMethodsIndependencePin();
    explicitOptOutPin();
    allowlistPin();
    childExecutionLegs();
    System.out.println(
        "Wave11CompactHeadersCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  /** Empty selection gains both the huge-methods opt-out and compact opt-in. */
  private static void defaultInjectionPin() {
    List<String> flags = Reexec.withJitDefaults(List.of());
    check("default.gains-huge", flags.contains("-XX:-DontCompileHugeMethods"), "flags=" + flags);
    check(
        "default.gains-compact",
        flags.contains("-XX:+UseCompactObjectHeaders"),
        "flags=" + flags);
    List<String> capped =
        Reexec.withJitDefaults(Reexec.withDefaultCaps(List.of()));
    check(
        "default.after-caps-gains-compact",
        capped.contains("-XX:+UseCompactObjectHeaders"),
        "flags=" + capped);
    check(
        "default.after-caps-gains-huge",
        capped.contains("-XX:-DontCompileHugeMethods"),
        "flags=" + capped);
  }

  /**
   * Each default lives on its own dimension: an explicit huge-methods
   * choice of either polarity suppresses only the huge default and still
   * gains the compact default (and vice versa).
   */
  private static void hugeMethodsIndependencePin() {
    for (String hugeChoice : List.of("-XX:+DontCompileHugeMethods", "-XX:-DontCompileHugeMethods")) {
      List<String> flags = Reexec.withJitDefaults(List.of(hugeChoice));
      check(
          "huge-choice-preserved." + hugeChoice,
          flags.contains(hugeChoice),
          "flags=" + flags);
      check(
          "huge-choice-still-gains-compact." + hugeChoice,
          flags.contains("-XX:+UseCompactObjectHeaders"),
          "flags=" + flags);
      check(
          "huge-choice-no-huge-default." + hugeChoice,
          flags.stream().filter("-XX:-DontCompileHugeMethods"::equals).count()
              <= ("-XX:-DontCompileHugeMethods".equals(hugeChoice) ? 1 : 0),
          "flags=" + flags);
    }
    List<String> flags = Reexec.withJitDefaults(List.of("-XX:+UseCompactObjectHeaders"));
    check(
        "compact-choice-still-gains-huge",
        flags.contains("-XX:-DontCompileHugeMethods"),
        "flags=" + flags);
  }

  /**
   * Explicit opt-out is honored: {@code -XX:-UseCompactObjectHeaders} is
   * preserved and the {@code +} default is never appended; an explicit
   * {@code +} is preserved exactly once.
   */
  private static void explicitOptOutPin() {
    List<String> opted = Reexec.withJitDefaults(List.of("-XX:-UseCompactObjectHeaders"));
    check(
        "optout.preserved",
        opted.contains("-XX:-UseCompactObjectHeaders"),
        "flags=" + opted);
    check(
        "optout.no-plus-default",
        !opted.contains("-XX:+UseCompactObjectHeaders"),
        "flags=" + opted);
    check(
        "optout.still-gains-huge",
        opted.contains("-XX:-DontCompileHugeMethods"),
        "flags=" + opted);
    List<String> explicit = Reexec.withJitDefaults(List.of("-XX:+UseCompactObjectHeaders"));
    check(
        "explicit-plus.preserved-once",
        explicit.stream().filter("-XX:+UseCompactObjectHeaders"::equals).count() == 1,
        "flags=" + explicit);
    List<String> both =
        Reexec.withJitDefaults(
            List.of("-XX:+DontCompileHugeMethods", "-XX:-UseCompactObjectHeaders"));
    check(
        "both-explicit.no-defaults",
        both.equals(List.of("-XX:+DontCompileHugeMethods", "-XX:-UseCompactObjectHeaders")),
        "flags=" + both);
  }

  /** Both compact polarities pass the allowlist (StartupTimings inherits). */
  private static void allowlistPin() {
    check(
        "allowlist.plus",
        Reexec.allowlistedResourceFlag("-XX:+UseCompactObjectHeaders"),
        "plus polarity must be allowlisted");
    check(
        "allowlist.minus",
        Reexec.allowlistedResourceFlag("-XX:-UseCompactObjectHeaders"),
        "minus polarity must be allowlisted");
    check(
        "allowlist.huge-unchanged",
        Reexec.allowlistedResourceFlag("-XX:-DontCompileHugeMethods")
            && Reexec.allowlistedResourceFlag("-XX:+DontCompileHugeMethods"),
        "huge-methods allowlisting must be unchanged");
    check(
        "allowlist.rejects-neighbor",
        !Reexec.allowlistedResourceFlag("-XX:+UseCompactObjectHeadersExtra"),
        "near-miss must not pass");
  }

  /**
   * Real child-JVM legs: each polarity launches a genuine child that
   * observes the exact flag in its own VM input arguments (the JEP 519
   * product-flag proof on the pinned JDK 25; a missing or experimental
   * flag would refuse the launch).
   */
  private static void childExecutionLegs() throws Exception {
    childObservesFlag("-XX:+UseCompactObjectHeaders");
    childObservesFlag("-XX:-UseCompactObjectHeaders");
  }

  private static void childObservesFlag(String flag) throws Exception {
    String javaBin = Reexec.javaBin();
    ProcessBuilder builder =
        new ProcessBuilder(
            javaBin,
            flag,
            "-cp",
            System.getProperty("java.class.path", ""),
            Wave11CompactHeadersCheck.class.getName(),
            "print-input-args");
    builder.redirectError(ProcessBuilder.Redirect.DISCARD);
    Process child = builder.start();
    String output;
    try (var in = child.getInputStream()) {
      output = new String(in.readAllBytes(), StandardCharsets.UTF_8);
    }
    boolean done = child.waitFor(60, TimeUnit.SECONDS);
    check("child." + flag + ".reaped", done && !child.isAlive(), "child did not exit");
    int exit = done ? child.exitValue() : -1;
    if (!done) {
      child.destroyForcibly();
    }
    check("child." + flag + ".exit0", done && exit == 0, "exit=" + exit);
    List<String> observed = List.of(output.split("\\R"));
    check("child." + flag + ".observed", observed.contains(flag), "inputArgs=" + observed);
  }
}
