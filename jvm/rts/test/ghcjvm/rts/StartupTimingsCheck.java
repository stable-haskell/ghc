// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

/** Focused checks for pre-exec checkpointing and bounded per-image timings. */
public final class StartupTimingsCheck {
  private StartupTimingsCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length == 2 && args[0].equals("image")) {
      recordSecondImage(Path.of(args[1]));
      return;
    }
    if (args.length == 1 && args[0].equals("disabled")) {
      StartupTimings.Scope phase = StartupTimings.begin("jar_read");
      phase.close();
      StartupTimings.finish(7);
      System.out.print("normal-out");
      System.err.print("normal-err");
      System.exit(7);
    }
    if (args.length == 2 && args[0].equals("trace-write-failure")) {
      System.setProperty(StartupTimings.TRACE_PROPERTY, args[1]);
      StartupTimings.Scope phase = StartupTimings.begin("jar_read");
      phase.close();
      StartupTimings.finish(7);
      System.out.print("normal-out");
      System.err.print("normal-err");
      System.exit(7);
    }
    Path trace = Files.createTempFile("ghcjvm-startup-trace-", ".jsonl");
    try {
      Files.delete(trace);
      System.setProperty(StartupTimings.TRACE_PROPERTY, trace.toString());
      StartupTimings.startImage();
      StartupTimings.Scope outer = StartupTimings.begin("jar_read");
      try {
        StartupTimings.Scope inner = StartupTimings.begin("metadata_parse");
        try {
          Thread.onSpinWait();
        } finally {
          inner.close();
        }
        StartupTimings.checkpointBeforeExec();
      } finally {
        outer.close();
      }
      String firstImage = Files.readString(trace);
      require(firstImage.contains("\"boundary\":\"before_exec\""),
          "pre-exec checkpoint was persisted");
      require(firstImage.contains("\"name\":\"metadata_parse\""),
          "checkpoint contains completed phase aggregates");

      String java = Path.of(System.getProperty("java.home"), "bin", "java").toString();
      Process child = new ProcessBuilder(java, "-cp", System.getProperty("java.class.path"),
          StartupTimingsCheck.class.getName(), "image", trace.toString())
          .redirectOutput(ProcessBuilder.Redirect.DISCARD)
          .redirectError(ProcessBuilder.Redirect.DISCARD)
          .start();
      require(child.waitFor(20, TimeUnit.SECONDS), "second image completed");
      require(child.exitValue() == 0, "second image exit status was zero");

      List<String> records = Files.readAllLines(trace);
      require(records.size() == 2, "two append-only image records");
      String firstId = field(records.get(0), "image_id");
      String secondId = field(records.get(1), "image_id");
      require(!firstId.equals(secondId), "each JVM image has a distinct identity");
      require(records.get(1).contains("\"clock\":\"local_System.nanoTime\""),
          "trace declares local monotonic clock");
      require(records.get(0).contains("other untimed launcher/runtime work"),
          "unattributed launcher/runtime work is explicit");
      require(longField(records.get(0), "jvm_uptime_at_image_start_ms") >= 0,
          "first image records public JVM uptime at application entry");
      require(longField(records.get(1), "jvm_uptime_at_image_start_ms") >= 0,
          "second image records its own public JVM uptime at application entry");
      require(records.get(0).contains("\"inclusive_ns\":"), "inclusive time recorded");
      require(records.get(0).contains("\"exclusive_ns\":"), "exclusive time recorded");
      require(!records.get(0).contains("nanoTime_origin"), "no cross-image clock origin claimed");
      checkTraceDisabledStreamsAndStatus(trace.getParent());
      checkTraceWriteFailureStreamsAndStatus(trace.getParent());
      checkReexecAllowlist();
      System.out.println("ok startup timings checkpoint and per-image append");
    } finally {
      Files.deleteIfExists(trace);
    }
  }

  private static void recordSecondImage(Path trace) {
    System.setProperty(StartupTimings.TRACE_PROPERTY, trace.toString());
    StartupTimings.startImage();
    StartupTimings.Scope phase = StartupTimings.begin("rts_init");
    phase.close();
    StartupTimings.finish(0);
  }

  private static void checkTraceDisabledStreamsAndStatus(Path directory) throws Exception {
    checkChildStreamsAndStatus(directory, "disabled", null);
  }

  private static void checkTraceWriteFailureStreamsAndStatus(Path directory) throws Exception {
    Path missingDirectory = directory.resolve("ghcjvm-no-such-trace-directory");
    checkChildStreamsAndStatus(directory, "trace-write-failure",
        missingDirectory.resolve("trace.jsonl").toString());
    require(!Files.exists(missingDirectory), "trace failure created an unrequested directory");
  }

  private static void checkChildStreamsAndStatus(Path directory, String mode, String tracePath)
      throws Exception {
    String java = Path.of(System.getProperty("java.home"), "bin", "java").toString();
    Path stdout = Files.createTempFile(directory, "ghcjvm-startup-out-", ".txt");
    Path stderr = Files.createTempFile(directory, "ghcjvm-startup-err-", ".txt");
    try {
      ProcessBuilder builder = new ProcessBuilder(java, "-cp", System.getProperty("java.class.path"),
          StartupTimingsCheck.class.getName(), mode);
      if (tracePath != null) builder.command().add(tracePath);
      builder.environment().remove("JAVA_TOOL_OPTIONS");
      builder.environment().remove("JDK_JAVA_OPTIONS");
      builder.environment().remove("_JAVA_OPTIONS");
      Process child = builder.redirectOutput(stdout.toFile()).redirectError(stderr.toFile()).start();
      require(child.waitFor(20, TimeUnit.SECONDS), "trace-disabled child completed");
      require(child.exitValue() == 7, mode + " child retained exit status");
      require(Files.readString(stdout).equals("normal-out"), mode + " stdout stayed exact");
      require(Files.readString(stderr).equals("normal-err"), mode + " stderr stayed exact");
    } finally {
      Files.deleteIfExists(stdout);
      Files.deleteIfExists(stderr);
    }
  }

  private static void checkReexecAllowlist() {
    require(Reexec.allowlistedResourceFlag("-Xmx512m"), "heap cap was not allowlisted");
    require(Reexec.allowlistedResourceFlag("-XX:ActiveProcessorCount=4"),
        "processor cap was not allowlisted");
    require(Reexec.allowlistedResourceFlag("-XX:MaxRAMPercentage=75.5"),
        "RAM percentage cap was not allowlisted");
    require(Reexec.allowlistedResourceFlag("-XX:ReservedCodeCacheSize=64m"),
        "code cache cap was not allowlisted");
    require(Reexec.allowlistedResourceFlag("-XX:-UsePerfData"),
        "measurement instrumentation flag was not allowlisted");
    require(!Reexec.allowlistedResourceFlag("-Dsecret=value"),
        "arbitrary system property passed allowlist");
    require(!Reexec.allowlistedResourceFlag("-javaagent:/tmp/agent.jar"),
        "java agent passed allowlist");
    require(!Reexec.allowlistedResourceFlag("-XX:MaxRAMPercentage=120"),
        "invalid RAM percentage passed allowlist");
    List<String> argv = Reexec.execArgv("<java>", Path.of("/tmp/app.jar"), List.of("x"),
        List.of("-Xmx512m", "-XX:ActiveProcessorCount=4", "-XX:ReservedCodeCacheSize=64m",
            "-XX:-UsePerfData"), "/tmp/startup trace.jsonl", "/tmp/owned java tmp");
    require(argv.contains("-Xmx512m"), "exec argv dropped heap cap");
    require(argv.contains("-XX:ActiveProcessorCount=4"), "exec argv dropped CPU cap");
    require(argv.contains("-Dghcjvm.startup.trace=/tmp/startup trace.jsonl"),
        "exec argv dropped explicit trace path");
    require(argv.contains("-Djava.io.tmpdir=/tmp/owned java tmp"),
        "exec argv dropped selected temporary directory");
    require(argv.stream().noneMatch(value -> value.contains("secret") || value.contains("javaagent")),
        "exec argv forwarded unapproved VM configuration");

    List<String> untraced = Reexec.execArgv("<java>", Path.of("/tmp/app.jar"), List.of("x"),
        List.of("-Xmx512m", "-XX:ActiveProcessorCount=4"), null,
        "/tmp/owned no-trace tmp", "/tmp/owned no-trace home");
    require(untraced.contains("-Djava.io.tmpdir=/tmp/owned no-trace tmp"),
        "untraced exec argv dropped selected temporary directory");
    require(untraced.contains("-Duser.home=/tmp/owned no-trace home"),
        "untraced exec argv dropped selected home directory");
    require(untraced.stream().noneMatch(value -> value.startsWith("-Dghcjvm.startup.trace=")),
        "untraced exec argv enabled startup trace");
    requireSelectedPathMatchesInputArgument("java.io.tmpdir");
    requireSelectedPathMatchesInputArgument("user.home");
    require(Reexec.selectedPathProperty("ghcjvm.unapproved") == null,
        "selected path helper accepted an unapproved property");
  }

  private static void requireSelectedPathMatchesInputArgument(String name) {
    String prefix = "-D" + name + "=";
    String expected = ManagementFactory.getRuntimeMXBean().getInputArguments().stream()
        .filter(argument -> argument.startsWith(prefix))
        .map(argument -> argument.substring(prefix.length()))
        .filter(value -> !value.isBlank())
        .reduce((first, last) -> last)
        .orElse(null);
    require(Objects.equals(expected, Reexec.selectedPathProperty(name)),
        "selected path property did not match explicit VM input: " + name);
  }

  private static String field(String json, String name) {
    String marker = "\"" + name + "\":\"";
    int start = json.indexOf(marker);
    if (start < 0) throw new AssertionError("missing field " + name + " in " + json);
    start += marker.length();
    int end = json.indexOf('"', start);
    if (end < 0) throw new AssertionError("unterminated field " + name);
    return json.substring(start, end);
  }

  private static long longField(String json, String name) {
    String marker = "\"" + name + "\":";
    int start = json.indexOf(marker);
    if (start < 0) throw new AssertionError("missing field " + name + " in " + json);
    start += marker.length();
    int end = json.indexOf(',', start);
    if (end < 0) throw new AssertionError("unterminated field " + name);
    return Long.parseLong(json.substring(start, end));
  }

  private static void require(boolean condition, String message) {
    if (!condition) throw new AssertionError(message);
  }
}
