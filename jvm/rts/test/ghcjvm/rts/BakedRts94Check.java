// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * W94 triad for the baked in-JAR RTS-options marker (See Note [Baked RTS
 * options marker] in {@link JarMain}): positive wire/application cases,
 * negative malformed-metadata refusals, and the failing-first regressions
 * (pinned malformed-size diagnostics T20201a/b, baked-then-GHCRTS/argv
 * precedence with no policy bypass). Drives the real one-scan {@link
 * Main.LazyJar} route over crafted temp JARs.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.BakedRts94Check}.
 */
public final class BakedRts94Check {
  private BakedRts94Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Captured-stderr result of one marker application over a scanned jar. */
  private record Applied(int status, String stderr, boolean closedAfter) {}

  private static Path writeJar(Path dir, String fileName, byte[] marker) throws IOException {
    Path jar = dir.resolve(fileName);
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      out.putNextEntry(new JarEntry("META-INF/MANIFEST.MF"));
      out.write("Manifest-Version: 1.0\r\n\r\n".getBytes(StandardCharsets.UTF_8));
      out.closeEntry();
      if (marker != null) {
        out.putNextEntry(new JarEntry(JarMain.RTS_OPTIONS_RESOURCE));
        out.write(marker);
        out.closeEntry();
      }
    }
    return jar;
  }

  private static byte[] wire(String policy, String payload) {
    return ("GHCRTS1\n" + policy + "\n" + payload + "\n").getBytes(StandardCharsets.US_ASCII);
  }

  /** Scan once, apply the marker (caller owns close, like JarMain.run), capture stderr. */
  private static Applied apply(Path jar) throws IOException {
    PrintStream origErr = System.err;
    ByteArrayOutputStream captured = new ByteArrayOutputStream();
    int status;
    Main.LazyJar lazy = Main.LazyJar.scan(jar.toString());
    try {
      System.setErr(new PrintStream(captured, true, StandardCharsets.UTF_8));
      try {
        status = JarMain.applyBakedRtsOptions(lazy, jar.toString());
      } finally {
        System.setErr(origErr);
      }
    } finally {
      lazy.close();
    }
    boolean closed;
    try {
      lazy.fetch(JarMain.RTS_OPTIONS_RESOURCE);
      closed = false;
    } catch (IOException e) {
      closed = e.getMessage() != null && e.getMessage().contains("closed");
    }
    return new Applied(status, captured.toString(StandardCharsets.UTF_8).strip(), closed);
  }

  private static void expectRefused(String name, Runnable action) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().contains("REFUSED"),
          "wrong refusal: " + e);
      return;
    } catch (Throwable t) {
      check(name, false, "wrong exception: " + t);
      return;
    }
    check(name, false, "expected REFUSED, nothing thrown");
  }

  public static int run() {
    FAILURES.clear();
    Path dir;
    try {
      dir = Files.createTempDirectory("baked-rts94-");
    } catch (IOException e) {
      check("setup-tempdir", false, e.toString());
      return FAILURES.size();
    }
    try {
      positives(dir);
      negatives(dir);
      regressions(dir);
    } catch (Throwable t) {
      check("unexpected-throw", false, t.toString());
    } finally {
      RtsFlags.resetForTest();
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void positives(Path dir) throws IOException {
    // Absent marker: legacy lane untouched (status 0, defaults, unlocked).
    RtsFlags.resetForTest();
    Applied absent = apply(writeJar(dir, "absent.jar", null));
    check("pos-absent-marker", absent.status() == 0
        && RtsFlags.generations() == RtsFlags.DEFAULT_GENERATIONS
        && RtsFlags.rtsoptsMode() == RtsFlags.RtsoptsMode.ALL
        && !RtsFlags.bakedPolicyLocked() && absent.closedAfter(),
        "status=" + absent.status() + " stderr=" + absent.stderr());

    // Valid marker under `some`: payload applies despite the policy.
    RtsFlags.resetForTest();
    Applied some = apply(writeJar(dir, "some.jar", wire("some", "-G3 -B")));
    check("pos-some-applies-payload", some.status() == 0
        && RtsFlags.generations() == 3 && RtsFlags.ringBell()
        && RtsFlags.rtsoptsMode() == RtsFlags.RtsoptsMode.SOME
        && RtsFlags.bakedPolicyLocked() && some.closedAfter(),
        "status=" + some.status() + " stderr=" + some.stderr());

    // T12870g shape: bare -rtsopts (all) plus baked -G3, then GHCRTS=-G7
    // overrides the baked default (pinned order: baked, GHCRTS, argv).
    RtsFlags.resetForTest();
    Applied all = apply(writeJar(dir, "all.jar", wire("all", "-G3")));
    check("pos-all-setup", all.status() == 0 && RtsFlags.generations() == 3,
        "status=" + all.status() + " stderr=" + all.stderr());
    RtsFlags.applyEnv("-G7");
    check("pos-ghcrts-overrides-baked-all", RtsFlags.generations() == 7,
        "generations=" + RtsFlags.generations());

    // Tabs/multiple spaces preserved as separators; empty payload = policy only.
    RtsFlags.resetForTest();
    Applied tabs = apply(writeJar(dir, "tabs.jar", wire("all", "-G5\t  -c")));
    check("pos-tabs-payload", tabs.status() == 0 && RtsFlags.generations() == 5
        && RtsFlags.compactGc(), "status=" + tabs.status() + " stderr=" + tabs.stderr());
    RtsFlags.resetForTest();
    Applied empty = apply(writeJar(dir, "empty.jar", wire("none", "")));
    check("pos-empty-payload-policy-only", empty.status() == 0
        && RtsFlags.generations() == RtsFlags.DEFAULT_GENERATIONS
        && RtsFlags.rtsoptsMode() == RtsFlags.RtsoptsMode.NONE,
        "status=" + empty.status() + " stderr=" + empty.stderr());

    // ignoreAll baked: argv passes through verbatim, baked payload applied.
    RtsFlags.resetForTest();
    Applied ignoreAll = apply(writeJar(dir, "ignoreall.jar", wire("ignoreAll", "-G4")));
    List<String> prog = RtsFlags.parse(List.of("+RTS", "-G9", "x"));
    check("pos-ignoreall-passthrough", ignoreAll.status() == 0
        && RtsFlags.generations() == 4 && prog.equals(List.of("+RTS", "-G9", "x")),
        "status=" + ignoreAll.status() + " prog=" + prog);

    // Positive: pinned strtod sizes for -A/-AL (fraction, exponent,
    // leading-dot, b suffix, and both range boundaries) apply when baked.
    RtsFlags.resetForTest();
    Applied frac = apply(writeJar(dir, "frac.jar", wire("all", "-A1.2M -AL1.5M")));
    check("pos-baked-frac-alloc", frac.status() == 0 && frac.closedAfter()
        && RtsFlags.allocAreaBytes() == 1258291L && RtsFlags.largeAllocBytes() == 1572864L,
        "status=" + frac.status() + " stderr=" + frac.stderr());
    RtsFlags.resetForTest();
    Applied exp = apply(writeJar(dir, "exp.jar", wire("all", "-A1e3K -AL.5M")));
    check("pos-baked-exp-alloc", exp.status() == 0 && exp.closedAfter()
        && RtsFlags.allocAreaBytes() == 1024000L && RtsFlags.largeAllocBytes() == 524288L,
        "status=" + exp.status() + " stderr=" + exp.stderr());
    RtsFlags.resetForTest();
    Applied bounds = apply(writeJar(dir, "bounds.jar",
        wire("all", "-A8192 -AL9223372036854774784")));
    check("pos-baked-alloc-bounds", bounds.status() == 0
        && RtsFlags.allocAreaBytes() == 8192L
        && RtsFlags.largeAllocBytes() == 9223372036854774784L,
        "status=" + bounds.status() + " stderr=" + bounds.stderr());

    // Max payload boundary (16384 bytes) applies.
    RtsFlags.resetForTest();
    String big = "-G3" + " ".repeat(JarMain.RTS_OPTIONS_MAX_PAYLOAD_BYTES - 3);
    Applied maxed = apply(writeJar(dir, "max.jar", wire("all", big)));
    check("pos-max-payload", maxed.status() == 0 && RtsFlags.generations() == 3,
        "status=" + maxed.status() + " stderr=" + maxed.stderr());
  }

  private static void negatives(Path dir) throws IOException {
    record Case(String name, byte[] marker) {}
    List<Case> cases = List.of(
        new Case("neg-bad-header", "GHCRTS2\nall\n-G3\n".getBytes(StandardCharsets.US_ASCII)),
        new Case("neg-missing-final-lf", "GHCRTS1\nall\n-G3".getBytes(StandardCharsets.US_ASCII)),
        new Case("neg-extra-line", "GHCRTS1\nall\n-G3\n-G4\n".getBytes(StandardCharsets.US_ASCII)),
        new Case("neg-bad-policy", wire("bogus", "-G3")),
        new Case("neg-uppercase-policy", wire("ALL", "-G3")),
        new Case("neg-empty-policy", wire("", "-G3")),
        new Case("neg-blank-payload", wire("all", " \t ")),
        new Case("neg-cr-payload",
            "GHCRTS1\nall\n-G3\r\n".getBytes(StandardCharsets.US_ASCII)),
        new Case("neg-oversize-payload", wire("all", "x".repeat(16385))));
    for (Case c : cases) {
      RtsFlags.resetForTest();
      Applied a = apply(writeJar(dir, c.name() + ".jar", c.marker()));
      check(c.name(), a.status() == Abi.EXIT_LOAD && a.closedAfter()
          && a.stderr().contains("malformed baked RTS options")
          && RtsFlags.generations() == RtsFlags.DEFAULT_GENERATIONS
          && !RtsFlags.bakedPolicyLocked(),
          "status=" + a.status() + " stderr=" + a.stderr());
    }
    // Non-ASCII payload byte (DEL, 0x7F) refuses before any token applies.
    RtsFlags.resetForTest();
    byte[] del = wire("all", "-G3");
    del[del.length - 2] = 0x7F;
    Applied d = apply(writeJar(dir, "neg-del.jar", del));
    check("neg-del-payload", d.status() == Abi.EXIT_LOAD
        && RtsFlags.generations() == RtsFlags.DEFAULT_GENERATIONS,
        "status=" + d.status() + " stderr=" + d.stderr());

    // A non-size unsupported baked flag keeps the generic refusal lane.
    RtsFlags.resetForTest();
    Applied unsupported = apply(writeJar(dir, "neg-unsupported.jar", wire("all", "-Zzz")));
    check("neg-unsupported-flag", unsupported.status() == Abi.EXIT_LOAD
        && unsupported.stderr().contains("REFUSED") && unsupported.closedAfter(),
        "status=" + unsupported.status() + " stderr=" + unsupported.stderr());
  }

  private static void regressions(Path dir) throws IOException {
    // T20201a/b failing-first: pinned decodeSize diagnostics, exit 1.
    RtsFlags.resetForTest();
    Applied a = apply(writeJar(dir, "T20201a.jar", wire("some", "-AturtlesM")));
    check("reg-t20201a-number", a.status() == 1 && a.closedAfter()
        && a.stderr().equals(
            "T20201a: error in RTS option -AturtlesM: unable to parse number 'turtlesM'"),
        "status=" + a.status() + " stderr=" + a.stderr());
    RtsFlags.resetForTest();
    Applied b = apply(writeJar(dir, "T20201b.jar", wire("some", "-A64z")));
    check("reg-t20201b-suffix", b.status() == 1 && b.closedAfter()
        && b.stderr().equals(
            "T20201b: error in RTS option -A64z: unknown unit suffix 'z'"),
        "status=" + b.status() + " stderr=" + b.stderr());

    // M3 failing-first: valid strtod shapes were refused (exit 5) and
    // range violations never produced the pinned range diagnostic.
    String rangeTail = ": size outside allowed range (8192 - 9223372036854775807)";
    RtsFlags.resetForTest();
    Applied below = apply(writeJar(dir, "AllocBelow.jar", wire("some", "-A1")));
    check("reg-alloc-below-min", below.status() == 1 && below.closedAfter()
        && below.stderr().equals("AllocBelow: error in RTS option -A1" + rangeTail),
        "status=" + below.status() + " stderr=" + below.stderr());
    RtsFlags.resetForTest();
    Applied neg = apply(writeJar(dir, "AllocNeg.jar", wire("some", "-A-1M")));
    check("reg-alloc-negative", neg.status() == 1 && neg.closedAfter()
        && neg.stderr().equals("AllocNeg: error in RTS option -A-1M" + rangeTail),
        "status=" + neg.status() + " stderr=" + neg.stderr());
    RtsFlags.resetForTest();
    Applied over = apply(writeJar(dir, "AllocOver.jar",
        wire("some", "-AL9223372036854775808")));
    check("reg-alloc-over-int-max", over.status() == 1 && over.closedAfter()
        && over.stderr().equals(
            "AllocOver: error in RTS option -AL9223372036854775808" + rangeTail),
        "status=" + over.status() + " stderr=" + over.stderr());
    RtsFlags.resetForTest();
    Applied rounded = apply(writeJar(dir, "Rounded.jar",
        wire("some", "-AL9223372036854775807")));
    check("reg-alloc-max-rounds-up", rounded.status() == 1 && rounded.closedAfter()
        && rounded.stderr().equals(
            "Rounded: error in RTS option -AL9223372036854775807" + rangeTail),
        "status=" + rounded.status() + " stderr=" + rounded.stderr());
    RtsFlags.resetForTest();
    Applied huge = apply(writeJar(dir, "AllocHuge.jar", wire("some", "-A1e999")));
    check("reg-alloc-exponent-overflow", huge.status() == 1 && huge.closedAfter()
        && huge.stderr().equals("AllocHuge: error in RTS option -A1e999" + rangeTail),
        "status=" + huge.status() + " stderr=" + huge.stderr());
    RtsFlags.resetForTest();
    Applied fracBad = apply(writeJar(dir, "AllocFracBad.jar", wire("some", "-A1.2z")));
    check("neg-alloc-frac-suffix", fracBad.status() == 1 && fracBad.closedAfter()
        && fracBad.stderr().equals(
            "AllocFracBad: error in RTS option -A1.2z: unknown unit suffix 'z'"),
        "status=" + fracBad.status() + " stderr=" + fracBad.stderr());
    RtsFlags.resetForTest();
    Applied trailing = apply(writeJar(dir, "AllocTrailing.jar", wire("some", "-A1.2MM")));
    check("neg-alloc-trailing-junk", trailing.status() == Abi.EXIT_LOAD
        && trailing.closedAfter() && trailing.stderr().contains("REFUSED"),
        "status=" + trailing.status() + " stderr=" + trailing.stderr());

    // No bypass: argv -rtsopts / +RTS and GHCRTS cannot unlock baked `some`.
    RtsFlags.resetForTest();
    Applied some = apply(writeJar(dir, "locked.jar", wire("some", "-G3")));
    check("reg-locked-setup", some.status() == 0 && RtsFlags.generations() == 3,
        "status=" + some.status() + " stderr=" + some.stderr());
    List<String> prog = RtsFlags.parse(List.of("-rtsopts=all", "prog"));
    check("reg-argv-rtsopts-no-unlock", prog.equals(List.of("-rtsopts=all", "prog"))
        && RtsFlags.rtsoptsMode() == RtsFlags.RtsoptsMode.SOME,
        "prog=" + prog + " mode=" + RtsFlags.rtsoptsPolicy());
    expectRefused("reg-argv-bracket-refused",
        () -> RtsFlags.parse(List.of("+RTS", "-G7")));
    check("reg-argv-bracket-no-apply", RtsFlags.generations() == 3,
        "generations=" + RtsFlags.generations());
    expectRefused("reg-ghcrts-refused-under-some", () -> RtsFlags.applyEnv("-G7"));
    expectRefused("reg-ghcrts-unlock-refused",
        () -> RtsFlags.applyEnv("-rtsopts=all -G7"));
    check("reg-ghcrts-no-apply", RtsFlags.generations() == 3
        && RtsFlags.rtsoptsMode() == RtsFlags.RtsoptsMode.SOME,
        "generations=" + RtsFlags.generations());
    expectRefused("reg-argv-bad-policy-still-refused",
        () -> RtsFlags.parse(List.of("+RTS", "-rtsopts=bogus", "-RTS")));
    check("reg-some-empty-bracket", RtsFlags.parse(List.of("+RTS", "-RTS", "x"))
        .equals(List.of("x")), "empty RTS list");
    check("pos-some-safe-stats", RtsFlags.parse(List.of("+RTS", "-T", "-RTS", "x"))
        .equals(List.of("x")), "safe RTS option");
    RtsFlags.resetForTest();
    Applied ignored = apply(writeJar(dir, "ignore.jar", wire("ignore", "-G3")));
    RtsFlags.applyEnv("-G7");
    List<String> raw = List.of("+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2");
    check("reg-ignore-argv-only", ignored.status() == 0 && RtsFlags.parse(raw).equals(raw)
        && RtsFlags.generations() == 7, "generations=" + RtsFlags.generations());
    expectRefused("neg-ignore-malformed-env", () -> RtsFlags.applyEnv("-A64z"));
    RtsFlags.resetForTest();
    apply(writeJar(dir, "locked-all.jar", wire("all", "-G3")));
    RtsFlags.applyEnv("-G7");
    check("pos-command-overrides-env", RtsFlags.parse(raw)
        .equals(List.of("arg1", "+RTS", "arg2")) && RtsFlags.generations() == 2,
        "generations=" + RtsFlags.generations());
    expectRefused("neg-env-policy-injection", () -> RtsFlags.applyEnv("-rtsopts=none"));

    // Unlocked legacy lane still honours argv -rtsopts (no-marker behaviour).
    RtsFlags.resetForTest();
    RtsFlags.parse(List.of("-rtsopts=none", "prog"));
    check("reg-legacy-argv-policy", RtsFlags.rtsoptsMode() == RtsFlags.RtsoptsMode.NONE
        && !RtsFlags.bakedPolicyLocked(), "mode=" + RtsFlags.rtsoptsPolicy());
    // Scope guard: the unmarked legacy lane keeps its digit-only
    // contract; only the locked linked tier learns strtod sizes above.
    RtsFlags.resetForTest();
    expectRefused("neg-legacy-frac-alloc",
        () -> RtsFlags.parse(List.of("+RTS", "-A1.2M", "-RTS")));
    expectRefused("neg-legacy-exp-alloc",
        () -> RtsFlags.parse(List.of("+RTS", "-AL1e3K", "-RTS")));
  }
}
