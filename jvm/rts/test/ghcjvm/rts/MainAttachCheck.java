// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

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

  private static Info yieldEntry() {
    return Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
  }

  private static void rootFirstUsage(boolean fdOk) {
    Info entry = yieldEntry();
    // Warmup outside the measured window.
    Main.runIo("/tmp/x.jar", entry, 100, 100, false, false);
    for (long[] params : new long[][] {{0, 100}, {100, 0}}) {
      long before = fdCount();
      final int[] rc = new int[1];
      String err = captureErr(() -> rc[0] = Main.runIo("/tmp/x.jar", entry, params[0], (int) params[1], false, false));
      String tag = "fuel=" + params[0] + " limit=" + params[1];
      check("attach: invalid root (" + tag + ") returns usage", rc[0] == 2, "rc=" + rc[0] + " " + err.trim());
      check("attach: invalid root (" + tag + ") emits no host trace", !err.contains("\tat "), err.trim());
      if (fdOk) {
        check("attach: invalid root (" + tag + ") acquires nothing",
            fdCount() == before, "delta=" + (fdCount() - before));
      }
    }
  }

  private static void runIoSuccess(boolean fdOk) {
    Info entry = yieldEntry();
    long before = fdCount();
    final int[] rc = new int[1];
    String err = captureErr(() -> rc[0] = Main.runIo("/tmp/x.jar", entry, 100, 100, false, false));
    check("attach: success run returns 0", rc[0] == Abi.EXIT_OK, "rc=" + rc[0] + " " + err.trim());
    if (fdOk) {
      check("attach: success run leaves zero FD delta", fdCount() == before, "delta=" + (fdCount() - before));
    }
  }

  private static void forkExhaust() throws Exception {
    List<String> cmd = new ArrayList<>(List.of(
        System.getProperty("java.home") + "/bin/java", "-Xmx256m", "-XX:-MaxFDLimit",
        "-cp", System.getProperty("java.class.path"),
        "ghcjvm.rts.MainAttachCheck", "--child", "exhaust"));
    Process p = new ProcessBuilder(cmd).redirectErrorStream(false).start();
    String out = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    String err = new String(p.getErrorStream().readAllBytes(), StandardCharsets.UTF_8);
    boolean done = p.waitFor(90, java.util.concurrent.TimeUnit.SECONDS);
    check("attach: exhaust child ends", done, "hang");
    if (!done) {
      p.destroyForcibly();
      return;
    }
    check("attach: exhaust reached the FD ceiling", out.contains("EXHAUSTED=true"), out.trim());
    check("attach: exhaust maps to status 4", out.contains("EXIT=4"), out.trim());
    check("attach: exhaust diagnostic typed", err.contains("ghc-jvm: fault: event manager unavailable:"),
        err.trim());
    check("attach: exhaust emits no host trace", !err.contains("\tat "), err.trim());
    check("attach: exhaust leaves zero FD delta", out.contains("FDDELTA=0"), out.trim());
  }

  private static void forkProvider() throws Exception {
    List<String> cmd = new ArrayList<>(List.of(
        System.getProperty("java.home") + "/bin/java", "-Xmx256m",
        "-Djava.nio.channels.spi.SelectorProvider=does.not.Exist",
        "-cp", System.getProperty("java.class.path"),
        "ghcjvm.rts.MainAttachCheck", "--child", "provider"));
    Process p = new ProcessBuilder(cmd).redirectErrorStream(false).start();
    String out = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    String err = new String(p.getErrorStream().readAllBytes(), StandardCharsets.UTF_8);
    boolean done = p.waitFor(90, java.util.concurrent.TimeUnit.SECONDS);
    check("attach: provider child ends", done, "hang");
    if (!done) {
      p.destroyForcibly();
      return;
    }
    check("attach: provider maps to status 4", out.contains("EXIT=4"), out.trim());
    check("attach: provider diagnostic names the failure",
        err.contains("ghc-jvm: fault: event manager unavailable: java.util.ServiceConfigurationError"),
        err.trim());
    check("attach: provider emits no host trace", !err.contains("\tat "), err.trim());
    check("attach: provider leaves zero FD delta", out.contains("FDDELTA=0"), out.trim());
  }

  private static void child(String mode) throws Exception {
    List<java.io.RandomAccessFile> hogs = new ArrayList<>();
    boolean exhausted = false;
    // Warmup: a full successful run loads every class on the path, pins
    // classpath-jar FDs, and initializes the management bean while FDs
    // are still free.
    Info warmEntry = Info.block(new YieldOnce(), 0, Abi.FUNCTION, "yield-once", 0, 0, 0, 0);
    Main.runIo("/tmp/x.jar", warmEntry, 100, 100, false, false);
    fdCount();
    try {
      if (mode.equals("exhaust")) {
        // Hold every remaining FD: the attach selector/pipe open must fail.
        // The cap exceeds any per-process hard ceiling (122880 here), so
        // EMFILE is guaranteed even when the JVM raises the soft limit.
        try {
          for (int i = 0; i < 200000; i++) {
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
      int rc = Main.runIo("/tmp/x.jar", entry, 100, 100, false, false);
      long after = fdCount();
      System.out.println("EXIT=" + rc + " FDDELTA=" + (before < 0 ? "nobase" : (after - before))
          + " EXHAUSTED=" + exhausted);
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
