// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Focused heap-overflow report acceptance (Goal 0028, production-link
 * blocker): the {@link HeapOverflowReportOps} pure-bytes contract, owned-child
 * end-to-end stderr capture asserted byte-exact, repeated-call stability, and
 * the two-{@code -Xmx} no-consult probe.
 *
 * <p>Run: {@code set -o pipefail; timeout 120 java -Xmx1g
 * --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.rts.HeapOverflowReportCheck | tee <log>}. Exits nonzero on any
 * failure. Verdict lines go to stdout only; this process keeps its own stderr
 * empty (every emission runs in an owned child captured to a file).
 *
 * <p>Probe modes are argv-style (no environment): {@code --probe-once NAME}
 * and {@code --probe-twice NAME} attach a fresh scheduler with
 * {@code programName = NAME} ({@code -} means null; the empty string means
 * empty) and call {@link HeapOverflowReportOps#reportOverflow} once or twice;
 * {@code --probe-null-fiber} passes a null fiber; {@code
 * --probe-null-scheduler} passes a fiber with no scheduler. Probes print only
 * to stdout (stderr is the captured channel) and exit 0 on success, 2 on any
 * failure. Each owned child is the pinned JVM running this same class
 * ({@code java.home}-derived binary, never a PATH lookup), bounded by a 60
 * second wait. No native execution beyond the owned JVM children; no heavy
 * loads.
 */
public final class HeapOverflowReportCheck {
  private HeapOverflowReportCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  /** Independent oracle: the bare body as explicit bytes. */
  private static final byte[] WANT_BODY = new byte[] {
      (byte) 'O', (byte) 'u', (byte) 't', (byte) ' ',
      (byte) 'o', (byte) 'f', (byte) ' ',
      (byte) 'm', (byte) 'e', (byte) 'm', (byte) 'o',
      (byte) 'r', (byte) 'y', (byte) '\n', (byte) '\n',
  };

  /** Independent oracle: the {@code myprog} prefix ({@code myprog: }). */
  private static final byte[] WANT_MYPROG_PREFIX = new byte[] {
      (byte) 'm', (byte) 'y', (byte) 'p', (byte) 'r',
      (byte) 'o', (byte) 'g', (byte) ':', (byte) ' ',
  };

  /** Independent oracle: the single-space prefix ({@code " : "}). */
  private static final byte[] WANT_SPACE_PREFIX = new byte[] {
      (byte) ' ', (byte) ':', (byte) ' ',
  };

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static byte[] concat(byte[] a, byte[] b) {
    byte[] out = new byte[a.length + b.length];
    System.arraycopy(a, 0, out, 0, a.length);
    System.arraycopy(b, 0, out, a.length, b.length);
    return out;
  }

  private static String hex(byte[] bytes) {
    StringBuilder sb = new StringBuilder(bytes.length * 2);
    for (byte b : bytes) {
      sb.append(Character.forDigit((b >>> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  public static void main(String[] args) {
    if (args.length == 0) {
      parent();
      return;
    }
    String mode = args[0];
    if (("--probe-once".equals(mode) || "--probe-twice".equals(mode)) && args.length == 2) {
      probe("--probe-twice".equals(mode), "-".equals(args[1]) ? null : args[1]);
      return;
    }
    if ("--probe-null-fiber".equals(mode) && args.length == 1) {
      probeNullFiber();
      return;
    }
    if ("--probe-null-scheduler".equals(mode) && args.length == 1) {
      probeNullScheduler();
      return;
    }
    System.err.println("usage: HeapOverflowReportCheck [--probe-once NAME|--probe-twice NAME"
        + "|--probe-null-fiber|--probe-null-scheduler]");
    System.exit(2);
  }

  private static void probe(boolean twice, String name) {
    int status = 0;
    Scheduler s = null;
    try {
      s = new Scheduler(1);
      s.programName = name;
      Fiber f = s.newFiber(0);
      HeapOverflowReportOps.reportOverflow(f);
      if (twice) {
        HeapOverflowReportOps.reportOverflow(f);
      }
    } catch (Throwable t) {
      System.out.println("PROBE-FAIL: " + t);
      status = 2;
    } finally {
      if (s != null) {
        try {
          s.shutdown();
        } catch (Throwable t) {
          if (status == 0) {
            System.out.println("PROBE-FAIL shutdown: " + t);
            status = 2;
          }
        }
      }
    }
    System.exit(status);
  }

  private static void probeNullFiber() {
    try {
      HeapOverflowReportOps.reportOverflow(null);
    } catch (Throwable t) {
      System.out.println("PROBE-FAIL: " + t);
      System.exit(2);
      return;
    }
    System.exit(0);
  }

  private static void probeNullScheduler() {
    try {
      Fiber f = new Fiber(1L, 8, false);
      HeapOverflowReportOps.reportOverflow(f);
    } catch (Throwable t) {
      System.out.println("PROBE-FAIL: " + t);
      System.exit(2);
      return;
    }
    System.exit(0);
  }

  /** Outcome of one owned child: exit, captured stderr bytes, stdout, detail. */
  private static final class Child {
    final int exit;
    final byte[] stderr;
    final String stdout;
    final String detail;

    Child(int exit, byte[] stderr, String stdout, String detail) {
      this.exit = exit;
      this.stderr = stderr;
      this.stdout = stdout;
      this.detail = detail;
    }
  }

  private static Child runChild(String xmx, String... probeArgs) {
    Path cap = null;
    try {
      cap = Files.createTempFile("heapoverflow-stderr-", ".cap");
      String javaBin = System.getProperty("java.home") + "/bin/java";
      String cp = System.getProperty("java.class.path");
      List<String> cmd = new ArrayList<>();
      cmd.add(javaBin);
      cmd.add(xmx);
      cmd.add("--enable-native-access=ALL-UNNAMED");
      cmd.add("-cp");
      cmd.add(cp);
      cmd.add("ghcjvm.rts.HeapOverflowReportCheck");
      cmd.addAll(Arrays.asList(probeArgs));
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.redirectError(ProcessBuilder.Redirect.to(cap.toFile()));
      pb.redirectOutput(ProcessBuilder.Redirect.PIPE);
      Process child = pb.start();
      if (!child.waitFor(60L, TimeUnit.SECONDS)) {
        child.destroyForcibly();
        child.waitFor(10L, TimeUnit.SECONDS);
        return new Child(-1, new byte[0], "", "timed out after 60s: " + cmd);
      }
      byte[] err = Files.readAllBytes(cap);
      String out =
          new String(child.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
      return new Child(child.exitValue(), err, out, "");
    } catch (Throwable t) {
      return new Child(-1, new byte[0], "", String.valueOf(t));
    } finally {
      if (cap != null) {
        try {
          Files.deleteIfExists(cap);
        } catch (Throwable ignored) {
          // Best-effort temp cleanup.
        }
      }
    }
  }

  private static void parent() {
    // Oracle self-pins: the expected body is 15 bytes ending in a double LF.
    check("unit.oracle-body-length", WANT_BODY.length == 15, "len=" + WANT_BODY.length);
    check("unit.oracle-double-lf",
        WANT_BODY[WANT_BODY.length - 2] == (byte) '\n'
            && WANT_BODY[WANT_BODY.length - 1] == (byte) '\n',
        hex(WANT_BODY));

    // Pure unit rows: no emission, so this process keeps stderr empty.
    byte[] gotNull = HeapOverflowReportOps.reportBytes(null);
    check("unit.body-null", Arrays.equals(gotNull, WANT_BODY), hex(gotNull));
    byte[] gotEmpty = HeapOverflowReportOps.reportBytes("");
    check("unit.body-empty", Arrays.equals(gotEmpty, WANT_BODY), hex(gotEmpty));
    byte[] wantPrefixed = concat(WANT_MYPROG_PREFIX, WANT_BODY);
    byte[] gotPrefixed = HeapOverflowReportOps.reportBytes("myprog");
    check("unit.prefixed", Arrays.equals(gotPrefixed, wantPrefixed), hex(gotPrefixed));
    byte[] wantSpace = concat(WANT_SPACE_PREFIX, WANT_BODY);
    byte[] gotSpace = HeapOverflowReportOps.reportBytes(" ");
    check("unit.space-name-literal", Arrays.equals(gotSpace, wantSpace), hex(gotSpace));
    byte[] first = HeapOverflowReportOps.reportBytes("myprog");
    byte[] second = HeapOverflowReportOps.reportBytes("myprog");
    boolean fresh = first != second && Arrays.equals(first, wantPrefixed)
        && Arrays.equals(second, wantPrefixed);
    first[0] = (byte) 'X';
    byte[] third = HeapOverflowReportOps.reportBytes("myprog");
    check("unit.fresh-copy", fresh && Arrays.equals(third, wantPrefixed), hex(third));

    // Owned-child end-to-end rows: stderr captured to a file, byte-exact.
    Child once = runChild("-Xmx1g", "--probe-once", "myprog");
    check("e2e.once-prefixed-exit", once.exit == 0,
        "exit=" + once.exit + " out=" + once.stdout + " " + once.detail);
    check("e2e.once-prefixed-bytes", Arrays.equals(once.stderr, wantPrefixed),
        hex(once.stderr));
    Child bare = runChild("-Xmx1g", "--probe-once", "-");
    check("e2e.once-bare-exit", bare.exit == 0,
        "exit=" + bare.exit + " out=" + bare.stdout + " " + bare.detail);
    check("e2e.once-bare-bytes", Arrays.equals(bare.stderr, WANT_BODY), hex(bare.stderr));
    Child empty = runChild("-Xmx1g", "--probe-once", "");
    check("e2e.once-empty-exit", empty.exit == 0,
        "exit=" + empty.exit + " out=" + empty.stdout + " " + empty.detail);
    check("e2e.once-empty-bytes", Arrays.equals(empty.stderr, WANT_BODY), hex(empty.stderr));
    byte[] wantTwice = concat(wantPrefixed, wantPrefixed);
    Child twice = runChild("-Xmx1g", "--probe-twice", "myprog");
    check("e2e.twice-exit", twice.exit == 0,
        "exit=" + twice.exit + " out=" + twice.stdout + " " + twice.detail);
    check("e2e.twice-two-blocks", Arrays.equals(twice.stderr, wantTwice), hex(twice.stderr));
    Child nullFiber = runChild("-Xmx1g", "--probe-null-fiber");
    check("e2e.null-fiber-exit", nullFiber.exit == 0,
        "exit=" + nullFiber.exit + " out=" + nullFiber.stdout + " " + nullFiber.detail);
    check("e2e.null-fiber-bytes", Arrays.equals(nullFiber.stderr, WANT_BODY),
        hex(nullFiber.stderr));
    Child nullSched = runChild("-Xmx1g", "--probe-null-scheduler");
    check("e2e.null-scheduler-exit", nullSched.exit == 0,
        "exit=" + nullSched.exit + " out=" + nullSched.stdout + " " + nullSched.detail);
    check("e2e.null-scheduler-bytes", Arrays.equals(nullSched.stderr, WANT_BODY),
        hex(nullSched.stderr));

    // Two -Xmx runs differing only in -Xmx emit the same body: the leg
    // never consults the host maximum heap.
    Child xmxSmall = runChild("-Xmx64m", "--probe-once", "myprog");
    Child xmxBig = runChild("-Xmx512m", "--probe-once", "myprog");
    check("e2e.xmx64m-exact",
        xmxSmall.exit == 0 && Arrays.equals(xmxSmall.stderr, wantPrefixed),
        "exit=" + xmxSmall.exit + " hex=" + hex(xmxSmall.stderr) + " " + xmxSmall.detail);
    check("e2e.xmx512m-exact",
        xmxBig.exit == 0 && Arrays.equals(xmxBig.stderr, wantPrefixed),
        "exit=" + xmxBig.exit + " hex=" + hex(xmxBig.stderr) + " " + xmxBig.detail);
    check("e2e.xmx-identical", Arrays.equals(xmxSmall.stderr, xmxBig.stderr),
        hex(xmxSmall.stderr) + " vs " + hex(xmxBig.stderr));

    boolean quiet = once.stdout.isEmpty() && bare.stdout.isEmpty() && empty.stdout.isEmpty()
        && twice.stdout.isEmpty() && nullFiber.stdout.isEmpty() && nullSched.stdout.isEmpty()
        && xmxSmall.stdout.isEmpty() && xmxBig.stdout.isEmpty();
    check("e2e.probes-quiet", quiet, "a probe printed diagnostics on success");

    System.out.println(
        "heapoverflow-report-check: passed=" + passed + " failed=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + String.join(", ", FAILURES));
      System.exit(1);
    }
  }
}
