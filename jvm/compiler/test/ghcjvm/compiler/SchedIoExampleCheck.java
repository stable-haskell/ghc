// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.FdWrite;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.StartupEvents;
import ghcjvm.rts.Stop;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * SYNTHETIC link-smoke for the {@link StartupEvents} prototype (Goal 0024):
 * a minimal hand-written {@code --io} program ({@code SchedIoMain.jstg.json}:
 * {@code Main.main} writes {@code "Sched IO ok\n"} through the H1 allowlisted
 * write, then returns a lifted PAP) driven through compile+link+run. This is
 * not compiled Haskell: the fixture's producer is {@code synthetic-link-smoke},
 * and no frontend output is asserted here. The real compiled-Haskell leg
 * (pinned-GHC {@code Main.hs}, FE export, {@code --io} run, native/JVM byte
 * equality) is /tmp evidence recorded in the repair handoff and reproducible
 * from the {@code Main.hs} + {@code README.md} beside the fixture; no heavy
 * FE runs inside this Check.
 *
 * <p>Mirrors the h1ExprWrite {@code compileJar}/link/{@code runIntEntry}
 * pattern: the fixture compiles to a jar, {@code Main.main} links at the
 * {@code --io} shape (arity 1, zero-width formal, one lifted result), and
 * the entry runs to {@code DONE} on a scheduler with the production event
 * services attached. The same jar then runs through the real launcher
 * ({@code ghcjvm.rts.Main --io} in a subprocess, exit 0, exact stdout bytes,
 * empty stderr captured on its own stream).
 *
 * <p>Split of evidence: services-present and the {@code nio-close} /
 * {@code shutdown} settle markers are observed on the attach→run→shutdown
 * lifecycle the launcher executes (the launcher keeps its trace private);
 * the subprocess leg proves the production {@code --io} path end to end.
 * The run needs only fd 1, so no link-only leg is required.
 */
public final class SchedIoExampleCheck {
  private SchedIoExampleCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Exact bytes the example writes (12 bytes, fd 1, unbuffered). */
  private static final String HELLO = "Sched IO ok\n";

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    schedIoExample();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void schedIoExample() {
    try {
      Path src = schedFixture("SchedIoMain.jstg.json");
      if (src == null) {
        check("sched-io-smoke: fixture present", false, "SchedIoMain.jstg.json");
        return;
      }
      Compiled c = compileJar(src, "sched-io-");
      String manifest =
          new String(c.jarFiles.get("hs/main/Main.link.json"), StandardCharsets.UTF_8);
      check("sched-io-smoke: hello bytes in the link manifest",
          manifest.contains("\"bytes\":\"536368656420494f206f6b0a\""), manifest);
      check("sched-io-smoke: main is an admitted --io function",
          manifest.contains("\"name\":\"main\"") && manifest.contains("\"kind\":\"function\""),
          manifest);
      check("sched-io-smoke: write entry is not a foreign refusal",
          !manifest.contains("foreign operation"), manifest);

      // Attach leg: production event services wire onto the scheduler.
      Scheduler s = new Scheduler(1);
      StartupEvents.Handle h = StartupEvents.attach(s);
      check("sched-io-smoke: attach returns a handle", h != null, "null handle");
      check("sched-io-smoke: real timer service present",
          h != null && h.timers() != null, "timers null");
      check("sched-io-smoke: nio device present", h != null && h.nio() != null, "nio null");

      // Link+run leg: --io shape, runIntEntry pattern with a lifted result.
      Info entry =
          new Linker(c.jarFiles).link("Main", "main", 1, List.of(), List.of("lifted"));
      check("sched-io-smoke: links at the --io shape", true, "");
      Fiber f = s.newFiber(0);
      check("sched-io-smoke: reserve", f.reserve(0, 1), f.faultMessage());
      f.pushInfo(Stop.frame(0, 1));
      f.next = entry;
      int status = Dispatcher.run(f);
      check("sched-io-smoke: run completes DONE",
          status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
      check("sched-io-smoke: write errno is 0", FdWrite.errno() == 0, "errno=" + FdWrite.errno());

      // Shutdown leg: the attached services settle with their markers.
      s.shutdown();
      check("sched-io-smoke: shutdown settles the run fiber",
          f.state == FiberState.DONE, "state=" + f.state);
      check("sched-io-smoke: shutdown settles (nio-close + shutdown)",
          s.trace.contains("nio-close") && s.trace.contains("shutdown"),
          "trace=" + s.trace);

      // Launcher leg: the same jar through ghcjvm.rts.Main --io.
      runIoJar(c.jar);
    } catch (Throwable t) {
      check("sched-io-smoke: compile+link+run example", false, t.toString());
    }
  }

  /** Compiled jar on disk plus its entries read back (Linker input). */
  private record Compiled(Path jar, Map<String, byte[]> jarFiles) {}

  private static Compiled compileJar(Path src, String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    Path jstg = dir.resolve(src.getFileName());
    Files.copy(src, jstg);
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return new Compiled(jar, jarFiles);
  }

  /**
   * Run the program jar through the production launcher. Stdout and stderr
   * are captured on SEPARATE streams (a daemon drains stderr from process
   * start, so a full stderr pipe can never wedge the child): exact-bytes
   * equality on stdout plus a standalone empty-stderr assertion. Merged
   * equality never proves stderr empty. Bounded by a blocking 120 s wait
   * (never a spin); a stall fails loudly.
   */
  private static void runIoJar(Path jar) throws Exception {
    String java = ProcessHandle.current().info().command().orElse("java");
    ProcessBuilder pb = new ProcessBuilder(java, "-cp", System.getProperty("java.class.path"),
        "ghcjvm.rts.Main", "--io", jar.toString(), "Main.main");
    pb.redirectErrorStream(false);
    Process p = pb.start();
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    Thread errDrain = new Thread(() -> {
      try (InputStream in = p.getErrorStream()) {
        in.transferTo(errBuf);
      } catch (IOException ignored) {
        // Destroyed on timeout; the timeout check below reports it.
      }
    }, "sched-io-smoke-stderr");
    errDrain.setDaemon(true);
    errDrain.start();
    boolean done = p.waitFor(120, TimeUnit.SECONDS);
    if (!done) {
      p.destroyForcibly();
      errDrain.join(5000);
      check("sched-io-smoke: Main --io completes within 120s", false, "timed out, destroyed");
      return;
    }
    check("sched-io-smoke: Main --io completes within 120s", true, "");
    ByteArrayOutputStream outBuf = new ByteArrayOutputStream();
    try (InputStream in = p.getInputStream()) {
      in.transferTo(outBuf);
    }
    errDrain.join(5000);
    int exit = p.exitValue();
    String out = outBuf.toString(StandardCharsets.UTF_8);
    String err = errBuf.toString(StandardCharsets.UTF_8);
    check("sched-io-smoke: Main --io exits 0", exit == 0,
        "exit " + exit + " out=" + out + " err=" + err);
    check("sched-io-smoke: Main --io writes exactly the hello bytes on stdout",
        HELLO.equals(out), out);
    check("sched-io-smoke: Main --io leaves stderr empty", err.isEmpty(), err);
  }

  private static Path schedFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/sched-io-startup/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/sched-io-startup/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }
}
