// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
/** Lane-close exit masking triad (exitclose70, boundary69 issue 4): regression lane-close exceptions (incl. the real semaphore drain-timeout IllegalStateException) replacing an already-decided Haskell exit code and skipping the second close; positive clean closes and the real Main process path preserve the decided status; negative fatal Error on success maps to EXIT_FAULT (never lost, never false success) while a decided nonzero status still wins, and a null lane is diagnosed, not thrown. */
public final class ExitClose70Check {
  private ExitClose70Check() {}
  private static int passed, failed;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    run("regression.both-lanes-throw-preserve-exitwith7", ExitClose70Check::bothThrow);
    run("regression.semaphore-drain-timeout-preserves-uncaught1", ExitClose70Check::drainTimeout);
    run("positive.clean-closes-preserve-0-and-3", ExitClose70Check::clean);
    run("positive.runtime-failure-preserves-success0-diagnosed", ExitClose70Check::runtimeOnSuccess);
    run("negative.fatal-error-on-success-is-fault", ExitClose70Check::fatalOnSuccess);
    run("negative.fatal-error-preserves-decided-nonzero", ExitClose70Check::fatalOnNonzero);
    run("negative.null-lane-diagnosed-status-preserved", ExitClose70Check::nullLane);
    run("process.real-main-usage-exits-2", ExitClose70Check::realProcess);
    System.out.println("exitclose70 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Runnable throwing(RuntimeException e, AtomicBoolean ran) {
    return () -> { ran.set(true); throw e; };
  }
  private static String captureErr(Runnable r) {
    PrintStream prev = System.err;
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    System.setErr(new PrintStream(buf, true, StandardCharsets.UTF_8));
    try { r.run(); } finally { System.setErr(prev); }
    return buf.toString(StandardCharsets.UTF_8);
  }
  private static void bothThrow() {
    AtomicBoolean sig = new AtomicBoolean(), sem = new AtomicBoolean();
    int[] out = new int[1];
    String err = captureErr(() -> out[0] = Main.closeWaitLanesPreservingStatus(7,
        throwing(new IllegalStateException("signal settle boom"), sig),
        throwing(new IllegalStateException("semaphore worker failed to drain"), sem)));
    req(out[0] == 7, "exitWith 7 replaced by lane failure, got " + out[0]);
    req(sig.get() && sem.get(), "a lane close was skipped after the other threw");
    req(err.contains("lane close failed (signal): java.lang.IllegalStateException: signal settle boom"),
        "signal diagnostic inaccurate/missing: " + err);
    req(err.contains("lane close failed (semaphore): java.lang.IllegalStateException"), "semaphore diagnostic missing: " + err);
  }
  private static void drainTimeout() {
    AtomicBoolean sig = new AtomicBoolean();
    int[] out = new int[1];
    String err = captureErr(() -> out[0] = Main.closeWaitLanesPreservingStatus(1,
        () -> sig.set(true),
        throwing(new IllegalStateException("semaphore worker failed to drain"), new AtomicBoolean())));
    req(out[0] == Abi.EXIT_UNCAUGHT, "uncaught 1 replaced, got " + out[0]);
    req(sig.get(), "signal lane never closed");
    req(err.contains("semaphore worker failed to drain"), "drain diagnostic lost: " + err);
  }
  private static void clean() {
    AtomicBoolean sig = new AtomicBoolean(), sem = new AtomicBoolean();
    int ok = Main.closeWaitLanesPreservingStatus(0, () -> sig.set(true), () -> sem.set(true));
    req(ok == 0 && sig.get() && sem.get(), "clean close changed success");
    req(Main.closeWaitLanesPreservingStatus(3, () -> {}, () -> {}) == 3, "clean close changed link refusal");
  }
  private static void runtimeOnSuccess() {
    int[] out = new int[1];
    String err = captureErr(() -> out[0] = Main.closeWaitLanesPreservingStatus(0,
        throwing(new RuntimeException("signal settle boom"), new AtomicBoolean()), () -> {}));
    req(out[0] == 0, "decided success 0 replaced by runtime lane failure, got " + out[0]);
    req(err.contains("lane close failed (signal)"), "failure silently swallowed: " + err);
  }
  private static void fatalOnSuccess() {
    AtomicBoolean sem = new AtomicBoolean();
    int[] out = new int[1];
    String err = captureErr(() -> out[0] = Main.closeWaitLanesPreservingStatus(0,
        () -> { throw new LinkageError("fatal lane boom"); }, () -> sem.set(true)));
    req(out[0] == Abi.EXIT_FAULT, "fatal Error lost as false success, got " + out[0]);
    req(sem.get(), "semaphore lane skipped after fatal signal failure");
    req(err.contains("lane close failed (signal): java.lang.LinkageError: fatal lane boom"),
        "fatal diagnostic lost: " + err);
  }
  private static void fatalOnNonzero() {
    int[] out = new int[1];
    String err = captureErr(() -> out[0] = Main.closeWaitLanesPreservingStatus(1,
        () -> { throw new LinkageError("fatal lane boom"); }, () -> {}));
    req(out[0] == 1, "decided nonzero replaced by fatal close failure, got " + out[0]);
    req(err.contains("fatal lane boom"), "fatal diagnostic lost: " + err);
  }
  private static void nullLane() {
    int[] out = new int[1];
    String err = captureErr(() -> out[0] = Main.closeWaitLanesPreservingStatus(2, () -> {}, null));
    req(out[0] == 2, "usage 2 replaced by null lane, got " + out[0]);
    req(err.contains("lane close failed (semaphore)"), "null lane not diagnosed: " + err);
  }
  private static void realProcess() throws Throwable {
    Path java = Path.of(System.getProperty("java.home"), "bin", "java");
    Path log = Files.createTempFile("exitclose70-", ".log");
    try {
      Process p = new ProcessBuilder(java.toString(), "-cp",
          System.getProperty("java.class.path"), "ghcjvm.rts.Main")
          .redirectErrorStream(true).redirectOutput(log.toFile()).start();
      try {
        req(p.waitFor(15, TimeUnit.SECONDS), "real Main process did not exit");
      } finally {
        if (p.isAlive()) {
          p.destroyForcibly();
          req(p.waitFor(5, TimeUnit.SECONDS), "Main cleanup timed out");
        }
      }
      String text = Files.readString(log, StandardCharsets.UTF_8);
      req(p.exitValue() == Abi.EXIT_USAGE, "real Main exit != usage 2: " + p.exitValue() + " " + text);
      req(text.contains("expected PROGRAM.jar Module.entry N"), "usage diagnostic missing: " + text);
      req(!text.contains("lane close failed") && !text.contains("Exception in thread"),
          "real process lane-close failure leaked: " + text);
    } finally { Files.deleteIfExists(log); }
  }
}
