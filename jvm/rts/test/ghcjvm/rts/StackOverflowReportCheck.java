// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Stack-overflow report leg checks (Goal 0028 production-link blocker).
 *
 * <p>No arguments runs every check and exits 1 on any failure, printing
 * one {@code ok}/{@code FAIL} line per check plus a final count line.
 * With one verb argument ({@code report}, {@code report-target}, {@code
 * report-spilled}, {@code report-restored}) this class is the owned
 * nested child: it builds one canned fiber shape, calls {@link
 * StackOverflowReportOps#reportOverflow}, and exits. Each end-to-end leg
 * forks the child with argv-style {@link ProcessBuilder} over the pinned
 * route ({@code java.home} binary, inherited classpath), a 60-second
 * timeout (rc 124 + diagnostic tee on expiry, like GNU timeout), and
 * {@code --enable-native-access=ALL-UNNAMED}; the parent asserts the
 * redirected-stderr file bytes EXACTLY and requires rc 0 (pipefail) with
 * empty stdout. The report and report-restored children run explicitly
 * unprefixed; report-target and report-spilled set distinct scheduler
 * program names, pinning both prefix shapes byte-exact through the full
 * path. No native execution beyond these owned JVM children.
 *
 * <p>The parent side is pure-profile (no flag needed): validation
 * negatives, {@code formatMessage} byte-exactness, in-process counter
 * probes, and the fork driver touch no FFM path. All size expectations
 * derive at runtime from {@link Abi#INITIAL_STACK}, never from the
 * accessor under test, so the exact-byte assertions are independent.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.StackOverflowReportCheck}.
 */
public final class StackOverflowReportCheck {
  private StackOverflowReportCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---- canned fixtures (shared by parent probes and child verbs) ----

  /** Fresh-fiber limit: 64*8 = 512, distinct from the 1024 fresh total. */
  private static final int SELF_STACK_LIMIT = 64;
  /** Shared A/B limit: 8192*8 = 65536, distinct from 16384 and 24576. */
  private static final int SHARED_STACK_LIMIT = 8192;
  /** Spill/restore limit: headroom for full banks plus the spill pair. */
  private static final int BIG_STACK_LIMIT = 1 << 20;
  /** B's unpushed growth request (exact discriminating recipe). */
  private static final int GROWN_WORDS = 65;
  /** Scheduler program name pinned by the report-target child. */
  private static final String TARGET_PROG = "sor-target";
  /** Scheduler program name pinned by the report-spilled child. */
  private static final String SPILLED_PROG = "sor-spilled";

  /**
   * Initial banks per lane. Mirrors {@code Fiber}'s 64-slot floor: size
   * expectations stay arithmetic off declared constants, never off the
   * accessor under test.
   */
  private static final int INITIAL_BANKS = 64;

  /** Fresh fiber: two 64-slot initial banks (1024 bytes). */
  private static long freshWant() {
    return 2L * INITIAL_BANKS * 8L;
  }

  /** B: word bank doubles (64 -&gt; 128), ref bank stays (1536 bytes). */
  private static long grownWant() {
    return (3L * INITIAL_BANKS) * 8L;
  }

  /**
   * Saved segment after the fill grows to full-quantum banks: the restore
   * target (16384 bytes).
   */
  private static long savedWant() {
    return 2L * Abi.INITIAL_STACK * 8L;
  }

  /** Spilled: full-quantum saved banks plus the combined new banks (32768). */
  private static long spilledWant() {
    return 2L * savedWant();
  }

  private static Fiber freshCanned(int stackLimit) {
    return new Fiber(Abi.DEFAULT_FUEL, stackLimit, false);
  }

  /**
   * Canned holder binding for a fiber that never entered a scheduler:
   * direct field assignment (single-threaded fixture), then the
   * canonical {@link ThreadId#forFiber} memoization.
   */
  private static ThreadId bindForReport(Scheduler s, Fiber f, int id) {
    f.scheduler = s;
    f.id = id;
    return ThreadId.forFiber(f);
  }

  /** B: same-limit fiber grown by one unpushed reserve (exact recipe). */
  private static Fiber grownCanned() {
    Fiber f = freshCanned(SHARED_STACK_LIMIT);
    if (!f.reserve(GROWN_WORDS, 0)) {
      throw new IllegalStateException("grown recipe reserve failed: " + f.faultMessage());
    }
    return f;
  }

  /** Fill both initial banks, then spill (exact recipe). */
  private static Fiber spilledCanned() {
    Fiber f = freshCanned(BIG_STACK_LIMIT);
    if (!f.reserve(Abi.INITIAL_STACK, Abi.INITIAL_STACK)) {
      throw new IllegalStateException("spill fill reserve failed: " + f.faultMessage());
    }
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      f.pushW((long) i);
    }
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      f.pushR(null);
    }
    if (!f.reserve(1, 0)) {
      throw new IllegalStateException("spill reserve failed: " + f.faultMessage());
    }
    return f;
  }

  /** Spill, then restore the saved segment over the underflow link. */
  private static Fiber restoredCanned() {
    Fiber f = spilledCanned();
    Object link = f.popR();
    if (link != UnderflowFrame.frame()) {
      throw new IllegalStateException("restore recipe: top is not the underflow link");
    }
    Object saved = f.popR();
    if (!(saved instanceof Fiber.SavedSegment prev)) {
      throw new IllegalStateException("restore recipe: no saved segment under the link");
    }
    f.restoreSegment(prev);
    return f;
  }

  // ---- child verbs ----

  private static void childReport() {
    Scheduler s = new Scheduler(1);
    // Explicitly unprefixed: the default-hook prefix must be absent.
    s.programName = null;
    Fiber f = freshCanned(SELF_STACK_LIMIT);
    ThreadId tid = bindForReport(s, f, 1);
    StackOverflowReportOps.reportOverflow(f, tid);
  }

  private static void childReportTarget() {
    Scheduler s = new Scheduler(1);
    // Prefix from the CURRENT fiber's scheduler, size from the TARGET.
    s.programName = TARGET_PROG;
    Fiber current = freshCanned(SHARED_STACK_LIMIT);
    Fiber target = grownCanned();
    bindForReport(s, current, 1);
    ThreadId targetTid = bindForReport(s, target, 2);
    // Called FROM A (1024) WITH B's tid: must report B's 1536.
    StackOverflowReportOps.reportOverflow(current, targetTid);
  }

  private static void childReportSpilled() {
    Scheduler s = new Scheduler(1);
    s.programName = SPILLED_PROG;
    Fiber f = spilledCanned();
    ThreadId tid = bindForReport(s, f, 1);
    StackOverflowReportOps.reportOverflow(f, tid);
  }

  private static void childReportRestored() {
    Scheduler s = new Scheduler(1);
    // Explicitly unprefixed: restore must not invent a prefix.
    s.programName = null;
    Fiber f = restoredCanned();
    ThreadId tid = bindForReport(s, f, 1);
    StackOverflowReportOps.reportOverflow(f, tid);
  }

  // ---- validation negatives (in-process; refusal precedes any fd write) ----

  private static void refuses(String name, Fiber f, Object tid) {
    try {
      StackOverflowReportOps.reportOverflow(f, tid);
    } catch (IllegalStateException e) {
      String m = String.valueOf(e.getMessage());
      check(name, m.startsWith("REFUSED") && m.contains(String.valueOf(tid)),
          "message=" + quoted(m));
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
      return;
    }
    check(name, false, "no refusal");
  }

  private static void negatives() {
    // Refusal precedes any size read, so an unbound canned fiber suffices.
    Fiber f = freshCanned(SELF_STACK_LIMIT);
    refuses("refuse-null-tid", f, null);
    refuses("refuse-string-tid", f, "ThreadId 1");
    refuses("refuse-integer-tid", f, Integer.valueOf(7));
    refuses("refuse-addr-carrier", f, Addr.staticBytes(new byte[] {'x'}));
    refuses("refuse-bytearray-carrier", f, new ByteArray(4));
  }

  // ---- formatMessage byte-exactness (in-process, pure) ----

  private static byte[] expectedMessage(String programName, long size) {
    String belch = programName == null || programName.isEmpty() ? "" : programName + ": ";
    return (belch + "Stack space overflow: current size " + size + " bytes.\n")
        .getBytes(StandardCharsets.US_ASCII);
  }

  private static void formatOne(String programName, String tag, long size) {
    byte[] want = expectedMessage(programName, size);
    byte[] got = StackOverflowReportOps.formatMessage(programName, size);
    boolean exact = Arrays.equals(got, want);
    boolean ascii = true;
    int lf = 0;
    for (byte b : got) {
      if (b == (byte) '\n') {
        lf++;
      }
      if ((b & 0xFF) > 127) {
        ascii = false;
      }
    }
    boolean oneLf = lf == 1 && got.length > 0 && got[got.length - 1] == (byte) '\n';
    check("format-" + tag + size + "-exact", exact && ascii && oneLf,
        "exact=" + exact + " ascii=" + ascii + " oneLf=" + oneLf
            + " got=" + quotedBytes(got));
  }

  private static void format() {
    long[] sizes = {0L, 1L, 512L, 1L << 33, Long.MAX_VALUE};
    for (long size : sizes) {
      formatOne(null, "", size);
      formatOne("myprog", "prefixed-", size);
    }
    byte[] empty = StackOverflowReportOps.formatMessage("", 512L);
    byte[] absent = StackOverflowReportOps.formatMessage(null, 512L);
    check("format-empty-omits-prefix", Arrays.equals(empty, absent),
        "empty=" + quotedBytes(empty) + " null=" + quotedBytes(absent));
  }

  // ---- in-process counter probes (no fd writes) ----

  private static void allocatedVsLimit() {
    Fiber a = freshCanned(SHARED_STACK_LIMIT);
    long aBytes = a.allocatedStackBytes();
    check("allocated-vs-limit-fresh",
        aBytes == freshWant() && aBytes != (long) SHARED_STACK_LIMIT * 8L,
        "a=" + aBytes + " want=" + freshWant());
    Fiber b = grownCanned();
    long bBytes = b.allocatedStackBytes();
    check("allocated-vs-limit-grown",
        bBytes == grownWant() && bBytes != (long) SHARED_STACK_LIMIT * 8L,
        "b=" + bBytes + " want=" + grownWant());
  }

  private static void restoreCounter() {
    Fiber f = restoredCanned();
    check("restore-counter-returns-saved", f.allocatedStackBytes() == savedWant(),
        "got=" + f.allocatedStackBytes() + " want=" + savedWant());
  }

  private static void failedReserve() {
    Fiber f = freshCanned(SELF_STACK_LIMIT);
    long before = f.allocatedStackBytes();
    boolean succeeded = f.reserve(2048, 0);
    long after = f.allocatedStackBytes();
    check("failed-reserve-refuses", !succeeded, "reserve unexpectedly succeeded");
    check("failed-reserve-counter-unchanged",
        before == freshWant() && after == before,
        "before=" + before + " after=" + after);
  }

  // ---- owned-child end-to-end ----

  private record ChildRun(int rc, byte[] stdout, byte[] stderr) {}

  private static byte[] readIfPresent(Path p) {
    try {
      return Files.readAllBytes(p);
    } catch (Exception ignored) {
      // Timeout path: return whatever the child left behind.
      return new byte[0];
    }
  }

  /**
   * Fork this class as an owned child running {@code verb}, with stdout
   * and stderr redirected to files. Argv-style (no shell), pinned route,
   * 60-second timeout with rc 124 + diagnostic tee on expiry.
   */
  private static ChildRun runChild(String verb) throws Exception {
    Path dir = Files.createTempDirectory("stackoverflow-report-");
    Path outFile = dir.resolve("child.stdout");
    Path errFile = dir.resolve("child.stderr");
    try {
      String java =
          System.getProperty("java.home") + File.separator + "bin" + File.separator + "java";
      List<String> cmd = new ArrayList<>();
      cmd.add(java);
      cmd.add("--enable-native-access=ALL-UNNAMED");
      cmd.add("-cp");
      cmd.add(System.getProperty("java.class.path"));
      cmd.add("ghcjvm.rts.StackOverflowReportCheck");
      cmd.add(verb);
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.redirectInput(new File("/dev/null"));
      pb.redirectOutput(outFile.toFile());
      pb.redirectError(errFile.toFile());
      Process p = pb.start();
      boolean exited = p.waitFor(60, TimeUnit.SECONDS);
      if (!exited) {
        p.destroyForcibly();
        try {
          p.waitFor(10, TimeUnit.SECONDS);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
        }
        byte[] out = readIfPresent(outFile);
        byte[] err = readIfPresent(errFile);
        System.out.println("child " + verb + " TIMEOUT rc=124"
            + " out=" + quotedBytes(out) + " err=" + quotedBytes(err));
        return new ChildRun(124, out, err);
      }
      return new ChildRun(
          p.exitValue(), Files.readAllBytes(outFile), Files.readAllBytes(errFile));
    } finally {
      try {
        Files.deleteIfExists(outFile);
      } catch (Exception ignored) {
        // Best-effort cleanup only.
      }
      try {
        Files.deleteIfExists(errFile);
      } catch (Exception ignored) {
        // Best-effort cleanup only.
      }
      try {
        Files.deleteIfExists(dir);
      } catch (Exception ignored) {
        // Best-effort cleanup only.
      }
    }
  }

  private static void endToEndSelf() throws Exception {
    ChildRun r = runChild("report");
    byte[] want = expectedMessage(null, freshWant());
    check("self-rc0", r.rc() == 0, "rc=" + r.rc());
    check("self-stderr-exact", Arrays.equals(r.stderr(), want),
        "got=" + quotedBytes(r.stderr()) + " want=" + quotedBytes(want));
    check("self-stdout-empty", r.stdout().length == 0, "len=" + r.stdout().length);
  }

  private static void endToEndTarget() throws Exception {
    ChildRun r = runChild("report-target");
    byte[] want = expectedMessage(TARGET_PROG, grownWant());
    byte[] current = expectedMessage(TARGET_PROG, freshWant());
    check("target-rc0", r.rc() == 0, "rc=" + r.rc());
    check("target-stderr-exact", Arrays.equals(r.stderr(), want),
        "got=" + quotedBytes(r.stderr()) + " want=" + quotedBytes(want));
    check("target-reads-target-not-current", !Arrays.equals(r.stderr(), current),
        "reported the current fiber's size");
    check("target-stdout-empty", r.stdout().length == 0, "len=" + r.stdout().length);
  }

  private static void endToEndSpilled() throws Exception {
    ChildRun r = runChild("report-spilled");
    byte[] want = expectedMessage(SPILLED_PROG, spilledWant());
    check("spilled-rc0", r.rc() == 0, "rc=" + r.rc());
    check("spilled-stderr-exact", Arrays.equals(r.stderr(), want),
        "got=" + quotedBytes(r.stderr()) + " want=" + quotedBytes(want));
    check("spilled-stdout-empty", r.stdout().length == 0, "len=" + r.stdout().length);
  }

  private static void endToEndRestored() throws Exception {
    ChildRun r = runChild("report-restored");
    byte[] want = expectedMessage(null, savedWant());
    check("restored-rc0", r.rc() == 0, "rc=" + r.rc());
    check("restored-stderr-exact", Arrays.equals(r.stderr(), want),
        "got=" + quotedBytes(r.stderr()) + " want=" + quotedBytes(want));
    check("restored-stdout-empty", r.stdout().length == 0, "len=" + r.stdout().length);
  }

  // ---- quoting for failure diagnostics ----

  private static String quoted(String s) {
    return quotedBytes(s.getBytes(StandardCharsets.UTF_8));
  }

  private static String quotedBytes(byte[] b) {
    StringBuilder sb = new StringBuilder("\"");
    for (byte x : b) {
      int c = x & 0xFF;
      if (c == '\n') {
        sb.append("\\n");
      } else if (c == '\r') {
        sb.append("\\r");
      } else if (c == '\\') {
        sb.append("\\\\");
      } else if (c == '"') {
        sb.append("\\\"");
      } else if (c >= 32 && c < 127) {
        sb.append((char) c);
      } else {
        sb.append(String.format("\\x%02x", c));
      }
    }
    return sb.append("\"").toString();
  }

  // ---- driver ----

  public static void main(String[] argv) throws Exception {
    if (argv.length == 1) {
      switch (argv[0]) {
        case "report" -> {
          childReport();
          return;
        }
        case "report-target" -> {
          childReportTarget();
          return;
        }
        case "report-spilled" -> {
          childReportSpilled();
          return;
        }
        case "report-restored" -> {
          childReportRestored();
          return;
        }
        default -> {
          // Fall through to usage.
        }
      }
    }
    if (argv.length != 0) {
      System.err.println(
          "usage: StackOverflowReportCheck [report|report-target|report-spilled|report-restored]");
      System.exit(2);
    }
    negatives();
    format();
    allocatedVsLimit();
    restoreCounter();
    failedReserve();
    endToEndSelf();
    endToEndTarget();
    endToEndSpilled();
    endToEndRestored();
    System.out.println(
        "stackoverflow-report-checks " + checks + " failures " + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
