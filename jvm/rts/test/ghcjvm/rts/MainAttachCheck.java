// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Launcher attach correction probes (sched-repair review): {@link
 * Main#attachEvents} maps checked and unchecked attach faults to the typed
 * status-4 path with bootstrap cleanup, and {@link Main#runIo} validates
 * the root before any event resource exists. Asserts typed exits, no
 * uncaught host traces, and FD lifecycle (acquire visible mid-flight,
 * zero delta after). Failure injection runs in forked JVMs: FD exhaustion
 * (checked {@code IOException}) and a bogus NIO provider property
 * (unchecked provider-load failure). Success-path event behavior stays
 * with the author's {@code StartupEventsCheck}.
 */
public final class MainAttachCheck {
  private MainAttachCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Host entry: YIELD once, then DONE. */
  static final class YieldOnce extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return calls == 1 ? Abi.YIELD : Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, label, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
    }
  }

  private static long fdCount() {
    java.lang.management.OperatingSystemMXBean os =
        java.lang.management.ManagementFactory.getOperatingSystemMXBean();
    if (os instanceof com.sun.management.UnixOperatingSystemMXBean u) {
      return u.getOpenFileDescriptorCount();
    }
    return -1;
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 2 && args[0].equals("--child")) {
      child(args[1]);
      return;
    }
    if (args.length != 0) {
      System.out.println("usage: MainAttachCheck [--child exhaust|provider]");
      System.exit(2);
    }
    boolean fdOk = fdCount() >= 0;
    if (!fdOk) {
      System.out.println("SKIP fd assertions (no Unix FD bean on this JVM)");
    }
    attachOkLifecycle(fdOk);
    attachNullMaps(fdOk);
    rootFirstUsage(fdOk);
    runIoSuccess(fdOk);
    outcomePrecedence();
    forkExhaust();
    forkProvider();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static String captureErr(Runnable r) {
    PrintStream saved = System.err;
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    System.setErr(new PrintStream(buf, true, StandardCharsets.UTF_8));
    try {
      r.run();
    } finally {
      System.setErr(saved);
    }
    return buf.toString(StandardCharsets.UTF_8);
  }

  private static void attachOkLifecycle(boolean fdOk) {
    // Warmup: load provider/classes outside the measured window.
    Scheduler warm = new Scheduler(1);
    Main.attachEvents(warm);
    warm.shutdown();
    Scheduler s = new Scheduler(1);
    long before = fdCount();
    int rc = Main.attachEvents(s);
    long mid = fdCount();
    check("attach: success returns 0", rc == 0, "rc=" + rc);
    if (fdOk) {
      check("attach: acquisition visible mid-flight", mid > before, before + "->" + mid);
    }
    s.shutdown();
    long after = fdCount();
    if (fdOk) {
      check("attach: release leaves zero FD delta", after == before, before + "->" + after);
    }
  }

  private static void attachNullMaps(boolean fdOk) {
    Scheduler s = new Scheduler(1);
    long before = fdCount();
    final int[] rc = new int[1];
    String err = captureErr(() -> rc[0] = Main.attachEvents(null));
    check("attach: null maps to status 4", rc[0] == Abi.EXIT_FAULT, "rc=" + rc[0]);
    check("attach: null diagnostic typed", err.contains("ghc-jvm: fault: event manager unavailable:"),
        err.trim());
    check("attach: null emits no host trace", !err.contains("\tat "), err.trim());
    if (fdOk) {
      check("attach: null leaves zero FD delta", fdCount() == before, "delta=" + (fdCount() - before));
    }
    s.shutdown();
  }


  private static Linker programLinker() {
    try {
      return new Linker(Map.of());
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
  }

  private static Info yieldEntry() {
    return Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
  }

  private static void rootFirstUsage(boolean fdOk) {
    Info entry = yieldEntry();
    // Warmup outside the measured window.
    Main.runIo("/tmp/x.jar", entry, null, 100, 100, false, false, programLinker(), null);
    for (long[] params : new long[][] {{0, 100}, {100, 0}}) {
      long before = fdCount();
      final int[] rc = new int[1];
      String err = captureErr(() -> rc[0] = Main.runIo("/tmp/x.jar", entry, null, params[0], (int) params[1], false, false, programLinker(), null));
      String tag = "fuel=" + params[0] + " limit=" + params[1];
      check("attach: invalid root (" + tag + ") returns usage", rc[0] == 2, "rc=" + rc[0] + " " + err.trim());
      check("attach: invalid root (" + tag + ") emits no host trace", !err.contains("\tat "), err.trim());
      if (fdOk) {
        check("attach: invalid root (" + tag + ") acquires nothing",
            fdCount() == before, "delta=" + (fdCount() - before));
      }
    }
  }

  /**
   * Flush-shutdown outcome precedence: a failed main keeps its own
   * exit even when the best-effort post-failure flush leaves
   * diagnostics (cap exhaustion included); only a clean main adopts
   * flush failure. Pins the mapIoOutcome priority the runIo flush
   * drive relies on (uncaught 2 before fault 4; diagnostics never
   * override a primary failure).
   */
  private static void outcomePrecedence() {
    Fiber f = new Fiber(100, 100, false);
    // Uncaught main + post-failure flush diags stays exit 2 with the
    // top-handler rendering (never 4, never "startup clean but
    // cleanup failed").
    Main.IoOutcome uncaught = new Main.IoOutcome();
    uncaught.owned = true;
    uncaught.saved = true;
    uncaught.uncaught = true;
    uncaught.payload = RtsExceptions.divZero();
    uncaught.cleanupDiags.add("post-failure flush step cap exhausted");
    final int[] rcUncaught = new int[1];
    String errUncaught =
        captureErr(() -> rcUncaught[0] = Main.mapIoOutcome("/tmp/x.jar", f, uncaught, false));
    check("outcome: uncaught + flush diags stays exit 2",
        rcUncaught[0] == Abi.EXIT_UNCAUGHT, "rc=" + rcUncaught[0]);
    check("outcome: uncaught + flush diags keeps top rendering",
        errUncaught.contains("divide by zero"), errUncaught.trim());
    check("outcome: uncaught + flush diags not cleanup-failed",
        !errUncaught.contains("startup clean but cleanup failed"), errUncaught.trim());
    // Fault main + post-failure flush diags stays exit 4 on the
    // primary fault (same rule, fault arm).
    Main.IoOutcome faulted = new Main.IoOutcome();
    faulted.owned = true;
    faulted.saved = true;
    faulted.lastReturned = Abi.FAULT;
    faulted.state = FiberState.RUNNING;
    faulted.fault = "boom";
    faulted.cleanupDiags.add("post-failure flush did not complete clean: status=9");
    final int[] rcFault = new int[1];
    String errFault =
        captureErr(() -> rcFault[0] = Main.mapIoOutcome("/tmp/x.jar", f, faulted, false));
    check("outcome: fault + flush diags stays exit 4", rcFault[0] == Abi.EXIT_FAULT,
        "rc=" + rcFault[0]);
    check("outcome: fault + flush diags keeps primary fault",
        errFault.contains("ghc-jvm: fault: boom"), errFault.trim());
    // Guard breach still outranks everything (existing priority the
    // flush drive preserves by recording post-failure cap exhaustion
    // as a diagnostic instead of setting the breach).
    Main.IoOutcome breach = new Main.IoOutcome();
    breach.owned = true;
    breach.guardBreach = true;
    breach.uncaught = true;
    breach.payload = RtsExceptions.divZero();
    final int[] rcBreach = new int[1];
    captureErr(() -> rcBreach[0] = Main.mapIoOutcome("/tmp/x.jar", f, breach, false));
    check("outcome: guard breach outranks uncaught", rcBreach[0] == Abi.EXIT_FAULT,
        "rc=" + rcBreach[0]);
  }

  private static void runIoSuccess(boolean fdOk) {
    Info entry = yieldEntry();
    long before = fdCount();
    final int[] rc = new int[1];
    String err = captureErr(() -> rc[0] = Main.runIo("/tmp/x.jar", entry, null, 100, 100, false, false, programLinker(), null));
    check("attach: success run returns 0", rc[0] == Abi.EXIT_OK, "rc=" + rc[0] + " " + err.trim());
    if (fdOk) {
      check("attach: success run leaves zero FD delta", fdCount() == before, "delta=" + (fdCount() - before));
    }
  }

  private static Thread drainer(InputStream in, ByteArrayOutputStream buf, String name) {
    Thread t = new Thread(() -> {
      try (InputStream s = in) {
        s.transferTo(buf);
      } catch (java.io.IOException ignored) {
        // Child destroyed or pipe closed; the buffer keeps what arrived.
      }
    }, name);
    t.setDaemon(true);
    return t;
  }

  private record ChildResult(boolean done, int exit, String out, String err) {}

  /**
   * Run an owned child with both pipes drained concurrently under a
   * parent-owned deadline. Sequential pre-deadline pipe reads can deadlock
   * (full stderr while reading stdout) and let a hung child defeat the
   * deadline; here the drains start before the wait, a missed deadline
   * kills, and the child is reaped on a bounded second wait that never
   * rescues {@code done}: only ending within the deadline reports done.
   */
  private static ChildResult runChild(List<String> cmd, long timeoutSeconds) throws Exception {
    Process p = new ProcessBuilder(cmd).redirectErrorStream(false).start();
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    Thread outDrain = drainer(p.getInputStream(), outBuf, "attach-check-stdout");
    Thread errDrain = drainer(p.getErrorStream(), errBuf, "attach-check-stderr");
    outDrain.start();
    errDrain.start();
    boolean metDeadline = p.waitFor(timeoutSeconds, java.util.concurrent.TimeUnit.SECONDS);
    if (!metDeadline) {
      p.destroyForcibly();
      p.waitFor(30, java.util.concurrent.TimeUnit.SECONDS);
    }
    outDrain.join(10_000);
    errDrain.join(10_000);
    boolean reaped = !p.isAlive();
    return new ChildResult(metDeadline && reaped, reaped ? p.exitValue() : -1,
        outBuf.toString(StandardCharsets.UTF_8), errBuf.toString(StandardCharsets.UTF_8));
  }

  private static void forkExhaust() throws Exception {
    // Explicit low descriptor ceiling for the owned child: `ulimit -n 256`
    // sets soft AND hard, so the child JVM cannot raise past it (no
    // -XX:-MaxFDLimit reliance, no ambient hard-ceiling dependence). The
    // setup fails closed (exit 99 before the JVM starts), so a broken
    // ceiling fails the probes below instead of exhausting host FDs. The
    // shell script is a fixed string; the java argv passes through "$@" with
    // no interpolation.
    List<String> cmd = new ArrayList<>(List.of("/bin/sh", "-c", "ulimit -n 256 || exit 99; exec \"$@\"",
        "sh", System.getProperty("java.home") + "/bin/java", "-Xmx256m",
        "-cp", System.getProperty("java.class.path"),
        "ghcjvm.rts.MainAttachCheck", "--child", "exhaust"));
    ChildResult r = runChild(cmd, 90);
    check("attach: exhaust child ends", r.done, "hang");
    if (!r.done) {
      return;
    }
    check("attach: exhaust child exits 0", r.exit == 0, "exit=" + r.exit + " " + r.out.trim());
    check("attach: exhaust reached the FD ceiling", r.out.contains("EXHAUSTED=true"), r.out.trim());
    check("attach: exhaust hit the explicit low ceiling", hogsBounded(r.out, 1024), r.out.trim());
    check("attach: exhaust maps to status 4", r.out.contains("EXIT=4"), r.out.trim());
    check("attach: exhaust diagnostic typed", r.err.contains("ghc-jvm: fault: event manager unavailable:"),
        r.err.trim());
    check("attach: exhaust emits no host trace", !r.err.contains("\tat "), r.err.trim());
    check("attach: exhaust leaves zero FD delta", r.out.contains("FDDELTA=0"), r.out.trim());
  }

  /** True when the child reports holding fewer than {@code bound} hog FDs. */
  private static boolean hogsBounded(String out, int bound) {
    java.util.regex.Matcher m = java.util.regex.Pattern.compile("HOGS=(\\d+)").matcher(out);
    return m.find() && Integer.parseInt(m.group(1)) < bound;
  }

  private static void forkProvider() throws Exception {
    List<String> cmd = new ArrayList<>(List.of(
        System.getProperty("java.home") + "/bin/java", "-Xmx256m",
        "-Djava.nio.channels.spi.SelectorProvider=does.not.Exist",
        "-cp", System.getProperty("java.class.path"),
        "ghcjvm.rts.MainAttachCheck", "--child", "provider"));
    ChildResult r = runChild(cmd, 90);
    check("attach: provider child ends", r.done, "hang");
    if (!r.done) {
      return;
    }
    check("attach: provider child exits 0", r.exit == 0, "exit=" + r.exit + " " + r.out.trim());
    check("attach: provider maps to status 4", r.out.contains("EXIT=4"), r.out.trim());
    check("attach: provider diagnostic names the failure",
        r.err.contains("ghc-jvm: fault: event manager unavailable: java.util.ServiceConfigurationError"),
        r.err.trim());
    check("attach: provider emits no host trace", !r.err.contains("\tat "), r.err.trim());
    check("attach: provider leaves zero FD delta", r.out.contains("FDDELTA=0"), r.out.trim());
  }

  private static void child(String mode) throws Exception {
    List<java.io.RandomAccessFile> hogs = new ArrayList<>();
    boolean exhausted = false;
    // Warmup: a full successful run loads every class on the path, pins
    // classpath-jar FDs, and initializes the management bean while FDs
    // are still free.
    Info warmEntry = Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
    Main.runIo("/tmp/x.jar", warmEntry, null, 100, 100, false, false, programLinker(), null);
    fdCount();
    try {
      if (mode.equals("exhaust")) {
        // Hold every remaining FD under the parent's explicit low ceiling
        // (soft+hard 256, fail-closed setup): the attach selector/pipe open
        // must fail with EMFILE almost immediately. The loop bound is a
        // small backstop capping host exposure on any unforeseen path, not
        // a six-figure ambient-ceiling crawl; HOGS corroborates the low
        // ceiling applied.
        try {
          for (int i = 0; i < 4096; i++) {
            hogs.add(new java.io.RandomAccessFile("/dev/null", "r"));
          }
        } catch (java.io.IOException expected) {
          // At the ceiling; holder files stay open through runIo.
          exhausted = true;
        }
      } else if (!mode.equals("provider")) {
        System.out.println("usage: MainAttachCheck --child exhaust|provider");
        System.exit(2);
      }
      long before = fdCount();
      Info entry = Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
      int rc = Main.runIo("/tmp/x.jar", entry, null, 100, 100, false, false, programLinker(), null);
      long after = fdCount();
      System.out.println("EXIT=" + rc + " FDDELTA=" + (before < 0 ? "nobase" : (after - before))
          + " EXHAUSTED=" + exhausted + " HOGS=" + hogs.size());
      System.out.flush();
      System.exit(rc == Abi.EXIT_FAULT ? 0 : 1);
    } finally {
      for (java.io.RandomAccessFile hog : hogs) {
        try {
          hog.close();
        } catch (java.io.IOException ignored) {
          // best-effort
        }
      }
    }
  }
}
