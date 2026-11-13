// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Focused checks for Perf Wave 12-1 (JDK 25 JVM/GC/JIT + GraalVM 25 flag
 * matrix, TODO line 23).
 *
 * <p>Pins the {@link Reexec} contract extension: the GC collector toggles
 * (Parallel/Z/G1/Serial, both polarities), the generational/inlining
 * numerics ({@code NewRatio}/{@code SurvivorRatio} 1..64, {@code
 * FreqInlineSize} 1..8192, {@code MaxInlineSize} 1..4096, {@code
 * MaxInlineLevel} 1..64), and the safe GraalVM 25 boolean flags ({@code
 * UseJVMCICompiler} both polarities, {@code
 * -Djdk.graal.PartialEscapeAnalysis=true|false}) all pass {@link
 * Reexec#allowlistedResourceFlag}; boundary values (0, 65, 8193, ...),
 * malformed numerics, whitespace/NUL, and the security refusals (agents,
 * bootclasspath surgery, foreign {@code -D} keys, OOM hooks) all fail
 * closed; {@link Reexec#withDefaultCaps} / {@link Reexec#withJitDefaults}
 * keep their exact default behavior; and the exec argv forwards an
 * explicit GC/JIT selection (the child-{@code Reexec} path) while dropping
 * hostile flags. Two live child JVMs prove the collector flags are real
 * product flags the pinned JDK 25 accepts and reports in its own VM input
 * arguments.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave12JvmFlagsCheck}. Exits nonzero on any failure.
 */
public final class Wave12JvmFlagsCheck {
  private Wave12JvmFlagsCheck() {}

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
    collectorAllowlistPin();
    rangedAllowlistPin();
    boundaryRejectionPin();
    graalAllowlistPin();
    securityRejectionPin();
    defaultsUnchangedPin();
    forwardingPin();
    childExecutionLegs();
    System.out.println(
        "Wave12JvmFlagsCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  /** All eight collector toggles (both polarities) are allowlisted. */
  private static void collectorAllowlistPin() {
    for (String flag : List.of(
        "-XX:+UseParallelGC", "-XX:-UseParallelGC",
        "-XX:+UseZGC", "-XX:-UseZGC",
        "-XX:+UseG1GC", "-XX:-UseG1GC",
        "-XX:+UseSerialGC", "-XX:-UseSerialGC")) {
      check("allowlist.collector." + flag, Reexec.allowlistedResourceFlag(flag),
          "collector flag must be allowlisted: " + flag);
    }
  }

  /** Ranged numerics pass at both ends and at a mid-matrix value. */
  private static void rangedAllowlistPin() {
    for (String flag : List.of(
        "-XX:NewRatio=1", "-XX:NewRatio=2", "-XX:NewRatio=64",
        "-XX:SurvivorRatio=1", "-XX:SurvivorRatio=8", "-XX:SurvivorRatio=64",
        "-XX:FreqInlineSize=1", "-XX:FreqInlineSize=600", "-XX:FreqInlineSize=8192",
        "-XX:MaxInlineSize=1", "-XX:MaxInlineSize=325", "-XX:MaxInlineSize=4096",
        "-XX:MaxInlineLevel=1", "-XX:MaxInlineLevel=9", "-XX:MaxInlineLevel=64")) {
      check("allowlist.ranged." + flag, Reexec.allowlistedResourceFlag(flag),
          "ranged flag must be allowlisted: " + flag);
    }
  }

  /** Zero, negative, empty, malformed, and out-of-range numerics fail closed. */
  private static void boundaryRejectionPin() {
    for (String flag : List.of(
        "-XX:NewRatio=0", "-XX:NewRatio=65", "-XX:NewRatio=",
        "-XX:NewRatio=-1", "-XX:NewRatio=+1", "-XX:NewRatio=abc",
        "-XX:NewRatio=1.5", "-XX:NewRatio=0x10", "-XX:NewRatio=007x",
        "-XX:SurvivorRatio=0", "-XX:SurvivorRatio=65", "-XX:SurvivorRatio=",
        "-XX:FreqInlineSize=0", "-XX:FreqInlineSize=8193", "-XX:FreqInlineSize=",
        "-XX:MaxInlineSize=0", "-XX:MaxInlineSize=4097", "-XX:MaxInlineSize=",
        "-XX:MaxInlineLevel=0", "-XX:MaxInlineLevel=65", "-XX:MaxInlineLevel=",
        "-XX:NewRatio= 1", "-XX:NewRatio=1 ", "-XX:NewRatio=\t1",
        "-XX:NewRatio=1\0", "-XX:NewRatio =1", "-XX:NewRatio",
        "-XX:FreqInlineSize=600 ", " -XX:FreqInlineSize=600")) {
      check("reject.boundary." + escape(flag), !Reexec.allowlistedResourceFlag(flag),
          "boundary/malformed flag must be refused: " + escape(flag));
    }
  }

  /** Safe GraalVM 25 boolean toggles pass; every other spelling refuses. */
  private static void graalAllowlistPin() {
    for (String flag : List.of(
        "-XX:+UseJVMCICompiler", "-XX:-UseJVMCICompiler",
        "-Djdk.graal.PartialEscapeAnalysis=true",
        "-Djdk.graal.PartialEscapeAnalysis=false")) {
      check("allowlist.graal." + flag, Reexec.allowlistedResourceFlag(flag),
          "Graal flag must be allowlisted: " + flag);
    }
    for (String flag : List.of(
        "-Djdk.graal.PartialEscapeAnalysis=maybe",
        "-Djdk.graal.PartialEscapeAnalysis=True",
        "-Djdk.graal.PartialEscapeAnalysis=1",
        "-Djdk.graal.PartialEscapeAnalysis=",
        "-Djdk.graal.PartialEscapeAnalysis",
        "-Djdk.graal.SomeOtherFlag=true",
        "-Djdk.graal.PartialEscapeAnalysis=true ",
        "-XX:+UseJVMCICompilerExtra",
        "-XX:UseJVMCICompiler=true")) {
      check("reject.graal." + escape(flag), !Reexec.allowlistedResourceFlag(flag),
          "Graal near-miss must be refused: " + escape(flag));
    }
  }

  /** Agents, bootclasspath surgery, foreign -D keys, OOM hooks all refuse. */
  private static void securityRejectionPin() {
    for (String flag : List.of(
        "-javaagent:/tmp/agent.jar",
        "-javaagent:x.jar=opt",
        "-Xbootclasspath/p:/tmp/evil.jar",
        "-Xbootclasspath/a:/tmp/evil.jar",
        "-Dfoo=bar",
        "-Dsecret=value",
        "-Djdk.graal.foo=bar",
        "-XX:OnOutOfMemoryError=kill -9 %p",
        "-XX:OnOutOfMemoryError=/bin/true",
        "-XX:+UnlockExperimentalVMOptions",
        "-XX:+UseParallelGCExtra",
        "-XX:+UseParallelGC ",
        "UseParallelGC",
        "",
        " ",
        "-XX:+UseZGC\0")) {
      check("reject.security." + escape(flag), !Reexec.allowlistedResourceFlag(flag),
          "unsafe flag must be refused: " + escape(flag));
    }
    check("reject.null", !Reexec.allowlistedResourceFlag(null), "null must be refused");
  }

  /** Default caps/JIT injection is unchanged when no new flags are passed. */
  private static void defaultsUnchangedPin() {
    check("defaults.caps-empty",
        Reexec.withDefaultCaps(List.of())
            .equals(List.of("-Xmx1g", "-XX:ActiveProcessorCount=4")),
        "empty caps=" + Reexec.withDefaultCaps(List.of()));
    List<String> jit = Reexec.withJitDefaults(List.of());
    check("defaults.jit-gains-huge",
        jit.contains("-XX:-DontCompileHugeMethods"), "jit=" + jit);
    check("defaults.jit-gains-compact",
        jit.contains("-XX:+UseCompactObjectHeaders"), "jit=" + jit);
    check("defaults.jit-exact",
        jit.equals(List.of("-XX:-DontCompileHugeMethods", "-XX:+UseCompactObjectHeaders")),
        "jit=" + jit);
  }

  /**
   * End-to-end child-{@code Reexec} forwarding: an explicit GC/JIT matrix
   * selection rides the exec argv before {@code -jar}, hostile flags are
   * dropped, and program args still follow the jar.
   */
  private static void forwardingPin() {
    List<String> matrix = List.of("-XX:+UseParallelGC", "-XX:NewRatio=1", "-XX:FreqInlineSize=600");
    List<String> argv = Reexec.execArgv(
        "<javaBin>", Path.of("/tmp/x/self.jar"), List.of("prog", "a b"), matrix, null);
    int jar = argv.indexOf("-jar");
    for (String flag : matrix) {
      int at = argv.indexOf(flag);
      check("forward.matrix." + flag, at >= 0 && at < jar, "argv=" + argv);
    }
    check("forward.matrix.jar-shape",
        argv.subList(jar, argv.size())
            .equals(List.of("-jar", "/tmp/x/self.jar", "prog", "a b")),
        "argv=" + argv);
    List<String> zgc = Reexec.execArgv(
        "<javaBin>", Path.of("/tmp/x/self.jar"), List.of(), List.of("-XX:+UseZGC"), null);
    int zgcJar = zgc.indexOf("-jar");
    int zgcAt = zgc.indexOf("-XX:+UseZGC");
    check("forward.zgc", zgcAt >= 0 && zgcAt < zgcJar, "argv=" + zgc);
    List<String> hostile = Reexec.execArgv(
        "<javaBin>", Path.of("/tmp/x/self.jar"), List.of("prog"),
        List.of("-XX:+UseParallelGC", "-javaagent:/tmp/agent.jar", "-Dfoo=bar",
            "-XX:OnOutOfMemoryError=/bin/true", "-XX:NewRatio=0"),
        null);
    check("forward.hostile-dropped",
        hostile.contains("-XX:+UseParallelGC")
            && hostile.stream()
                .noneMatch(a -> a.contains("javaagent") || a.contains("foo=bar")
                    || a.contains("OnOutOfMemoryError") || a.contains("NewRatio=0")),
        "argv=" + hostile);
  }

  /**
   * Live child-JVM legs: each collector flag launches a genuine child that
   * observes the exact flag in its own VM input arguments (a missing or
   * experimental flag would refuse the launch).
   */
  private static void childExecutionLegs() throws Exception {
    childObservesFlag("-XX:+UseParallelGC");
    childObservesFlag("-XX:+UseZGC");
  }

  private static void childObservesFlag(String flag) throws Exception {
    String javaBin = Reexec.javaBin();
    ProcessBuilder builder = new ProcessBuilder(
        javaBin,
        flag,
        "-cp",
        System.getProperty("java.class.path", ""),
        Wave12JvmFlagsCheck.class.getName(),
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

  private static String escape(String flag) {
    StringBuilder out = new StringBuilder();
    for (int i = 0; i < flag.length(); i++) {
      char c = flag.charAt(i);
      if (c < 0x20 || c == 0x7f) {
        out.append(String.format("\\x%02x", (int) c));
      } else {
        out.append(c);
      }
    }
    return out.toString();
  }
}
