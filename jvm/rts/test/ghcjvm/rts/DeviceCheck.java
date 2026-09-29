// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * ADR 0015 allowlist version 3 checks: the device shims and the launcher
 * exit flush.
 *
 * <p>No arguments runs every check and exits 1 on any failure, printing one
 * {@code ok}/{@code FAIL} line per check. Checks that observe file-descriptor
 * routing fork this class as a subprocess ({@code probe ...}) with controlled
 * redirections and capture its fds; everything else runs in-process. The
 * {@code probe} verbs mirror the native differential probes line for line
 * (see {@code tests/device/fixtures/Probe*.hs}); the shared cells must be
 * byte-identical under identical redirections.
 */
public final class DeviceCheck {
  private DeviceCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] argv) throws Exception {
    if (argv.length >= 1 && "probe".equals(argv[0])) {
      probe(List.of(argv).subList(1, argv.length));
      return;
    }
    if (argv.length != 0) {
      System.err.println("usage: DeviceCheck [probe <op>]");
      System.exit(2);
    }
    errno();
    errnoFibers();
    write();
    writeNative();
    writeErrnos();
    tty();
    ttyFiles();
    poll();
    locale();
    threads();
    launcherExit();
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ---- errno ----

  private static void errno() throws Exception {
    AtomicInteger fresh = new AtomicInteger(-1);
    Thread t = new Thread(() -> fresh.set(DeviceErrno.get()));
    t.start();
    t.join(5000);
    check("errno: fresh thread starts 0", fresh.get() == 0, "got " + fresh.get());
    // Thread-locality: A holds EBADF while B still reads 0.
    CountDownLatch aSet = new CountDownLatch(1);
    CountDownLatch bRead = new CountDownLatch(1);
    AtomicInteger bSeen = new AtomicInteger(-1);
    AtomicInteger aAfter = new AtomicInteger(-1);
    Thread a = new Thread(() -> {
      DeviceWrite.write(99L, Addr.staticBytes(new byte[0]), 0L);
      aSet.countDown();
      try {
        if (!bRead.await(5, TimeUnit.SECONDS)) {
          return;
        }
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
      aAfter.set(DeviceErrno.get());
    });
    Thread b = new Thread(() -> {
      try {
        if (!aSet.await(5, TimeUnit.SECONDS)) {
          return;
        }
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
      bSeen.set(DeviceErrno.get());
      bRead.countDown();
    });
    a.start();
    b.start();
    a.join(5000);
    b.join(5000);
    check("errno: thread-local (B reads 0 while A holds EBADF)",
        bSeen.get() == 0 && aAfter.get() == DeviceErrno.EBADF,
        "B=" + bSeen.get() + " A=" + aAfter.get());
  }

  // ---- errno on fibers (DV-3) ----

  /** A, first block: fail a real shim (EBADF into our own cell), then yield. */
  private static final class FailYield extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "failYield", 0, 0, 0, 0);
    private final Info resume;

    FailYield(Info resume) {
      this.resume = resume;
    }

    @Override
    public int run(int label, Fiber f) {
      DeviceWrite.write(99L, Addr.staticBytes(new byte[0]), 0L);
      f.next = resume;
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** A, second block: read our errno back after B ran on this carrier. */
  private static final class ReadBack extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "readBack", 0, 0, 0, 0);
    private final AtomicInteger out;

    ReadBack(AtomicInteger out) {
      this.out = out;
    }

    @Override
    public int run(int label, Fiber f) {
      out.set(DeviceErrno.get());
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * B: record ENOTTY, then finish. A direct cell write: no shim sets
   * ENOTTY deterministically under arbitrary harness stdio (isatty of a
   * std fd depends on whether the harness itself runs on a terminal).
   */
  private static final class NoteOther extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "noteOther", 0, 0, 0, 0);
    private final AtomicInteger out;

    NoteOther(AtomicInteger out) {
      this.out = out;
    }

    @Override
    public int run(int label, Fiber f) {
      DeviceErrno.set(DeviceErrno.ENOTTY);
      out.set(DeviceErrno.get());
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Fail a real shim inside one dispatch, then finish. */
  private static final class FailRecord extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "failRecord", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      DeviceWrite.write(99L, Addr.staticBytes(new byte[0]), 0L);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void errnoFibers() throws Exception {
    // Two Haskell threads on one capability: A fails, yields, B records a
    // different errno on the same carrier, A resumes and must still read
    // its own. On a shared host-thread cell A would read ENOTTY.
    Scheduler s = new Scheduler(1);
    try {
      AtomicInteger aRead = new AtomicInteger(-1);
      AtomicInteger bRead = new AtomicInteger(-1);
      Fiber a = s.newFiber(0);
      Fiber b = s.newFiber(0);
      ReadBack resume = new ReadBack(aRead);
      a.next = new FailYield(resume.self).self;
      b.next = new NoteOther(bRead).self;
      s.runUntilIdle();
      check("errno: per-fiber cells across a scheduler yield",
          aRead.get() == DeviceErrno.EBADF && bRead.get() == DeviceErrno.ENOTTY,
          "A=" + aRead.get() + " B=" + bRead.get());
    } finally {
      s.shutdown();
      s.unbindCarrier(0);
    }
    // A failing shim inside Dispatcher.run lands in the fiber cell and
    // leaves the carrier host cell alone. Fresh thread, so the host cell
    // starts 0; reading 0 afterwards also proves the binding was restored.
    AtomicInteger fiberCell = new AtomicInteger(-1);
    AtomicInteger hostCell = new AtomicInteger(-1);
    Thread t = new Thread(() -> {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      if (!f.reserve(0, 1)) {
        return;
      }
      f.pushInfo(Stop.frame(0, 0));
      f.next = new FailRecord().self;
      Dispatcher.run(f);
      fiberCell.set(f.deviceErrno);
      hostCell.set(DeviceErrno.get());
    });
    t.start();
    t.join(5000);
    check("errno: dispatcher binds the running fiber",
        fiberCell.get() == DeviceErrno.EBADF && hostCell.get() == 0,
        "fiber=" + fiberCell.get() + " host=" + hostCell.get());
  }

  // ---- write ----

  /** Marker payloads. ASCII so the differential stays byte-exact. */
  private static final byte[] OUT_MARK = new byte[] {'o', 'u', 't', '\n'};
  private static final byte[] ERR_MARK = new byte[] {'e', 'r', 'r', '\n'};

  private static void write() throws Exception {
    long bad = DeviceWrite.write(99L, Addr.staticBytes(OUT_MARK), 4L);
    check("write: bad fd returns -1 with EBADF",
        bad == -1L && DeviceErrno.get() == DeviceErrno.EBADF,
        "ret=" + bad + " errno=" + DeviceErrno.get());
    // Success preserves errno (matches C): EBADF above must survive. count 0
    // keeps this check byte-free on DeviceCheck's own stdout.
    long zero = DeviceWrite.write(1L, Addr.staticBytes(OUT_MARK), 0L);
    check("write: success preserves errno",
        zero == 0L && DeviceErrno.get() == DeviceErrno.EBADF,
        "ret=" + zero + " errno=" + DeviceErrno.get());
    boolean overrun = false;
    try {
      DeviceWrite.write(1L, Addr.staticBytes(OUT_MARK), 5L);
    } catch (IllegalStateException e) {
      overrun = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    check("write: count past payload is a loud fault", overrun, "no fault");
    boolean profile = false;
    try {
      DeviceWrite.write(1L, Addr.pure(7L), 0L);
    } catch (IllegalStateException e) {
      profile = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    check("write: non-static/native Addr is a loud fault", profile, "no fault");
    // Routing through a forked probe with captured fds.
    Forked routed = fork(ForkStdin.DEVNULL, "probe", "write");
    String expectOut = "out\nfd=99 ret=-1 errno=9\nfd=1 ret=4 errno=9\nfd=2 ret=4 errno=9\n";
    check("write: fd1 bytes and report reach stdout",
        routed.rc == 0 && expectOut.equals(routed.stdout()),
        "rc=" + routed.rc + " out=" + quoted(routed.stdout()));
    check("write: fd2 bytes reach stderr",
        routed.rc == 0 && "err\n".equals(routed.stderr()),
        "rc=" + routed.rc + " err=" + quoted(routed.stderr()));
  }

  private static void writeNative() throws Exception {
    // Byte-free contract checks on a NATIVE Addr (error paths only).
    NativeSegment seg = new NativeSegment(8L);
    try {
      Addr base = seg.addr(0L);
      long zero = DeviceWrite.write(2L, base, 0L);
      check("write: NATIVE zero write returns 0", zero == 0L, "ret=" + zero);
      boolean overrun = false;
      try {
        DeviceWrite.write(1L, base, 9L);
      } catch (IllegalStateException e) {
        overrun = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
      }
      check("write: NATIVE overrun is a loud fault", overrun, "no fault");
    } finally {
      seg.close();
    }
    // An Addr taken before close, written after: DeviceWrite's own path faults.
    NativeSegment seg2 = new NativeSegment(8L);
    Addr beforeClose = seg2.addr(0L);
    seg2.close();
    boolean closed = false;
    try {
      DeviceWrite.write(1L, beforeClose, 0L);
    } catch (IllegalStateException e) {
      closed = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    check("write: NATIVE closed owner is a loud fault", closed, "no fault");
    Forked routed = fork(ForkStdin.DEVNULL, "probe", "write-native");
    check("write: NATIVE bytes reach fd1",
        routed.rc == 0 && "native-out\n".equals(routed.stdout()),
        "rc=" + routed.rc + " out=" + quoted(routed.stdout()));
    check("write: NATIVE bytes reach fd2",
        routed.rc == 0 && "native-err\n".equals(routed.stderr()),
        "rc=" + routed.rc + " err=" + quoted(routed.stderr()));
  }

  // ---- write errno mapping (DV-2, DV-7) ----

  /** EDQUOT on this host: 69 on Darwin, 122 on Linux (os.name selection). */
  private static int hostEdquot() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 69 : 122;
  }

  private static void writeErrnos() throws Exception {
    // The host-failure -> platform-errno table, vector by vector. The exact
    // JDK message texts are pinned here; the live checks below prove the
    // JDK actually throws them on a broken pipe. EAGAIN is platform-valued
    // (11 Linux, 35 Darwin): membership here, exact value in the native
    // differential against the C library. "Input/output error" is EIO (5),
    // never EPIPE: a pty hangup reports errno 5 natively, and EPIPE would
    // wrongly trigger GHC's silent-exit rule. The null vector pins the
    // unrecognized-failure default, also EIO: an unknown failure must never
    // become EPIPE. ENXIO and EDQUOT carry both C-locale strerror texts
    // (Linux "No such device or address"/"Disk quota exceeded", Darwin
    // "Device not configured"/"Disc quota exceeded"); EDQUOT is
    // platform-valued (122 Linux, 69 Darwin) and resolved from os.name
    // here, so the vector tests the selection, not just membership.
    String[][] vectors = {
      {"Broken pipe", "32"},
      {"No space left on device", "28"},
      {"Resource temporarily unavailable", "eagain"},
      {"Stream Closed", "9"},
      {"Bad file descriptor", "9"},
      {"Input/output error", "5"},
      {"Invalid argument", "22"},
      {"No such device or address", "6"},
      {"Device not configured", "6"},
      {"File too large", "27"},
      {"Disk quota exceeded", "edquot"},
      {"Disc quota exceeded", "edquot"},
      {null, "5"},
    };
    StringBuilder bad = new StringBuilder();
    for (String[] v : vectors) {
      int want = "eagain".equals(v[1]) ? DeviceErrno.EAGAIN
          : "edquot".equals(v[1]) ? hostEdquot() : Integer.parseInt(v[1]);
      int got = DeviceWrite.errnoFor(new IOException(v[0]));
      if (got != want) {
        bad.append("[").append(v[0]).append("->").append(got).append(" want ").append(want).append("]");
      }
    }
    boolean consts = DeviceErrno.EPIPE == 32 && DeviceErrno.ENOSPC == 28
        && (DeviceErrno.EAGAIN == 11 || DeviceErrno.EAGAIN == 35);
    if (!consts) {
      bad.append("[consts EPIPE=").append(DeviceErrno.EPIPE)
          .append(" ENOSPC=").append(DeviceErrno.ENOSPC)
          .append(" EAGAIN=").append(DeviceErrno.EAGAIN).append("]");
    }
    check("write: errno mapping vectors", bad.length() == 0, bad.toString());
    // Live broken pipe: stdout into a pipe whose reader is already gone.
    // The JVM ignores SIGPIPE, so the write fails with EPIPE instead of
    // killing the probe. The report goes to stderr (stdout is broken).
    String java = System.getProperty("java.home") + File.separator + "bin" + File.separator + "java";
    List<String> cmd = new ArrayList<>();
    cmd.add(java);
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add("ghcjvm.rts.DeviceCheck");
    cmd.add("probe");
    cmd.add("write-broken");
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.redirectInput(new File("/dev/null"));
    pb.redirectOutput(ProcessBuilder.Redirect.PIPE);
    pb.redirectError(ProcessBuilder.Redirect.PIPE);
    Process p = pb.start();
    p.getInputStream().close();
    boolean exited = p.waitFor(60, TimeUnit.SECONDS);
    if (!exited) {
      p.destroyForcibly();
      throw new IllegalStateException("probe timed out: [write-broken]");
    }
    String report = new String(p.getErrorStream().readAllBytes(), StandardCharsets.UTF_8);
    check("write: broken pipe reports EPIPE",
        p.exitValue() == 0 && "fd=1 ret=-1 errno=32\n".equals(report),
        "rc=" + p.exitValue() + " err=" + quoted(report));
  }

  // ---- isatty ----

  private static void tty() throws Exception {
    long bad = DeviceTty.isatty(99L);
    check("isatty: bad fd answers 0 with EBADF",
        bad == 0L && DeviceErrno.get() == DeviceErrno.EBADF,
        "ret=" + bad + " errno=" + DeviceErrno.get());
    // Piped stdio is never a tty, whatever the parent's redirections are.
    Forked piped = fork(ForkStdin.DEVNULL, "probe", "isatty");
    String expect = "fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n";
    check("isatty: piped fds answer 0 with ENOTTY",
        piped.rc == 0 && expect.equals(piped.stdout()),
        "rc=" + piped.rc + " out=" + quoted(piped.stdout()));
  }

  private static void ttyFiles() throws Exception {
    // DV-1: file-backed stdout/stderr answer 0 through the seekability
    // branch (stdin stays /dev/null). Pipes would answer 0 here too, so
    // the fork wires real files: this pins the seekable branch against
    // crash regressions. The branch LOGIC (pty with 2>file answers 0 for
    // fd 2 where the console-only code answered 1) is pinned by the native
    // differential, which is the only harness with a pty.
    Path outFile = Files.createTempFile("device-v3-isatty-out", ".txt");
    Path errFile = Files.createTempFile("device-v3-isatty-err", ".txt");
    try {
      Forked f = forkFiles(ForkStdin.DEVNULL, outFile, errFile, "probe", "isatty");
      String expect = "fd=99 ret=0 errno=9\nfd=0 ret=0 errno=25\nfd=1 ret=0 errno=25\nfd=2 ret=0 errno=25\n";
      check("isatty: file-backed stdio answers 0 with ENOTTY",
          f.rc == 0 && expect.equals(f.stdout()) && "".equals(f.stderr()),
          "rc=" + f.rc + " out=" + quoted(f.stdout()) + " err=" + quoted(f.stderr()));
    } finally {
      Files.deleteIfExists(outFile);
      Files.deleteIfExists(errFile);
    }
  }

  // ---- fdReady ----

  private static void poll() throws Exception {
    check("fdready: write-poll fd1 answers 1", DevicePoll.ready(1L, 1L, 0L, 0L) == 1L, "not 1");
    check("fdready: write-poll fd2 answers 1", DevicePoll.ready(2L, 1L, 0L, 0L) == 1L, "not 1");
    boolean badFd = false;
    try {
      DevicePoll.ready(99L, 0L, 0L, 0L);
    } catch (IllegalStateException e) {
      badFd = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    check("fdready: unknown fd is a loud fault", badFd, "no fault");
    boolean readOut = false;
    try {
      DevicePoll.ready(1L, 0L, 0L, 0L);
    } catch (IllegalStateException e) {
      readOut = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    check("fdready: read-poll fd1 is a loud fault", readOut, "no fault");
    boolean writeIn = false;
    try {
      DevicePoll.ready(0L, 1L, 0L, 0L);
    } catch (IllegalStateException e) {
      writeIn = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    check("fdready: write-poll fd0 is a loud fault", writeIn, "no fault");
    // Read-poll of fd 0 under controlled stdin.
    Forked empty = fork(ForkStdin.EMPTY_PIPE, "probe", "fdready");
    String expectEmpty = "read-fd0-poll ret=0 errno=9\n"
        + "write-fd1-poll ret=1 errno=9\n"
        + "write-fd2-poll ret=1 errno=9\n"
        + "read-fd0-wait100 ret=0 errno=9\n";
    check("fdready: empty pipe answers 0, writable fds 1",
        empty.rc == 0 && expectEmpty.equals(empty.stdout()),
        "rc=" + empty.rc + " out=" + quoted(empty.stdout()) + " err=" + quoted(empty.stderr()));
    Forked data = fork(ForkStdin.DATA_PIPE, "probe", "fdready");
    String expectData = "read-fd0-poll ret=1 errno=9\n"
        + "write-fd1-poll ret=1 errno=9\n"
        + "write-fd2-poll ret=1 errno=9\n"
        + "read-fd0-wait100 ret=1 errno=9\n";
    check("fdready: data pipe answers 1",
        data.rc == 0 && expectData.equals(data.stdout()),
        "rc=" + data.rc + " out=" + quoted(data.stdout()) + " err=" + quoted(data.stderr()));
    Forked intr = fork(ForkStdin.EMPTY_PIPE, "probe", "fdready-interrupt");
    check("fdready: interrupt answers -1 with EINTR",
        intr.rc == 0 && "interrupted ret=-1 errno=4\n".equals(intr.stdout()),
        "rc=" + intr.rc + " out=" + quoted(intr.stdout()) + " err=" + quoted(intr.stderr()));
  }

  // ---- locale / bound threads ----

  private static void locale() {
    byte[] got = DeviceLocale.encodingBytes();
    byte[] want = new byte[] {'U', 'T', 'F', '-', '8', 0};
    boolean eq = got.length == want.length;
    for (int i = 0; eq && i < want.length; i++) {
      eq = got[i] == want[i];
    }
    check("locale: NUL-terminated UTF-8", eq, "got " + quoted(new String(got, StandardCharsets.US_ASCII)));
    got[0] = 'x';
    check("locale: fresh copy per call", DeviceLocale.encodingBytes()[0] == 'U', "aliasing");
  }

  private static void threads() {
    check("boundthreads: threaded profile", DeviceThreads.boundThreads(), "false");
  }

  // ---- launcher exit flush ----

  /**
   * Run {@code body} with {@code System.err} replaced by a NON-autoflush
   * capture. Bytes visible afterwards prove the content reached the stream;
   * the flush mechanism itself is proven by the flush-counting check (a
   * no-flush mutant leaves these bytes visible: PrintStream does not buffer
   * here).
   */
  private static int runWithCapturedErr(String[] err, java.util.function.IntSupplier body) {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    PrintStream prev = System.err;
    System.setErr(new PrintStream(buf, false, StandardCharsets.UTF_8));
    try {
      return body.getAsInt();
    } finally {
      err[0] = buf.toString(StandardCharsets.UTF_8);
      System.setErr(prev);
    }
  }

  private static int runWithCapturedOut(String[] out, java.util.function.IntSupplier body) {
    ByteArrayOutputStream buf = new ByteArrayOutputStream();
    PrintStream prev = System.out;
    System.setOut(new PrintStream(buf, false, StandardCharsets.UTF_8));
    try {
      return body.getAsInt();
    } finally {
      out[0] = buf.toString(StandardCharsets.UTF_8);
      System.setOut(prev);
    }
  }

  /** Counts flushes: proves hsExit flushed even if PrintStream never buffers. */
  private static final class FlushCounting extends ByteArrayOutputStream {
    int flushes;

    @Override
    public void flush() {
      flushes++;
    }
  }

  /** One exit path run under flush-counting streams: status, bytes, flushes. */
  private record Flushed(int rc, String out, String err, int outFlushes, int errFlushes) {}

  /**
   * Run {@code body} with both standard streams replaced by NON-autoflush
   * flush-counting captures. Per-path flush discrimination: a path that
   * returns without flushing shows zero flushes on both streams, while the
   * bytes stay visible (PrintStream does not buffer here), so the return
   * code and the diagnostic are asserted from the same run.
   */
  private static Flushed runFlushed(java.util.function.IntSupplier body) {
    FlushCounting cout = new FlushCounting();
    FlushCounting cerr = new FlushCounting();
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    System.setOut(new PrintStream(cout, false, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(cerr, false, StandardCharsets.UTF_8));
    int rc;
    try {
      rc = body.getAsInt();
    } finally {
      System.setOut(prevOut);
      System.setErr(prevErr);
    }
    return new Flushed(rc, cout.toString(StandardCharsets.UTF_8), cerr.toString(StandardCharsets.UTF_8),
        cout.flushes, cerr.flushes);
  }

  /** A valid jar with no bindings: linking any entry refuses with exit 3. */
  private static Path writeEmptyJar() throws Exception {
    Path jar = Files.createTempFile("device-v3-empty", ".jar");
    try (java.io.OutputStream out = Files.newOutputStream(jar);
        java.util.jar.JarOutputStream jos = new java.util.jar.JarOutputStream(out)) {
      // No entries: Linker.link refuses with "no exported binding".
      jos.flush();
    }
    return jar;
  }

  private static void launcherExit() throws Exception {
    String[] err = new String[1];
    int usage = runWithCapturedErr(err, () -> Main.run(new String[] {"--bogus"}));
    check("exit: usage path returns 2 with usage on stderr",
        usage == Abi.EXIT_USAGE && err[0].contains("usage: ghcjvm.rts.Main"),
        "rc=" + usage + " err=" + quoted(err[0]));
    int missing = runWithCapturedErr(err,
        () -> Main.run(new String[] {"--link-only", "/nonexistent-device-v3.jar", "A.entry", "0"}));
    check("exit: missing jar returns 5 with diagnostic on stderr",
        missing == Abi.EXIT_LOAD && err[0].contains("load failed"),
        "rc=" + missing + " err=" + quoted(err[0]));
    int badN = runWithCapturedErr(err, () -> Main.run(new String[] {"p.jar", "A.e", "xx"}));
    check("exit: bad N returns 2 with diagnostic on stderr",
        badN == Abi.EXIT_USAGE && err[0].contains("decimal Int#"),
        "rc=" + badN + " err=" + quoted(err[0]));
    Fiber uncaught = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    uncaught.raised = new HsException(HsException.USER, null);
    int raised = runWithCapturedErr(err, () -> Main.classify(uncaught, Abi.FAULT, "prog"));
    check("exit: uncaught Haskell returns 1 with report on stderr",
        raised == Abi.EXIT_UNCAUGHT && err[0].contains("Uncaught exception"),
        "rc=" + raised + " err=" + quoted(err[0]));
    Fiber faulted = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    int fault = runWithCapturedErr(err, () -> Main.classify(faulted, Abi.FAULT, "prog"));
    check("exit: fault returns 4 with diagnostic on stderr",
        fault == Abi.EXIT_FAULT && err[0].contains("fault:"),
        "rc=" + fault + " err=" + quoted(err[0]));
    String[] out = new String[1];
    Fiber done = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    done.w[0] = 42L;
    int doneRc = runWithCapturedOut(out, () -> Main.classify(done, Abi.DONE, "prog"));
    check("exit: DONE prints the result and returns 0",
        doneRc == Abi.EXIT_OK && "42\n".equals(out[0]),
        "rc=" + doneRc + " out=" + quoted(out[0]));
    check("exit: hsExit returns the status unchanged", Main.hsExit(3) == 3, "changed");
    FlushCounting cout = new FlushCounting();
    FlushCounting cerr = new FlushCounting();
    PrintStream prevOut = System.out;
    PrintStream prevErr = System.err;
    System.setOut(new PrintStream(cout, false, StandardCharsets.UTF_8));
    System.setErr(new PrintStream(cerr, false, StandardCharsets.UTF_8));
    int flushed;
    try {
      flushed = Main.hsExit(0);
    } finally {
      System.setOut(prevOut);
      System.setErr(prevErr);
    }
    check("exit: hsExit flushes stdout and stderr",
        flushed == 0 && cout.flushes >= 1 && cerr.flushes >= 1,
        "rc=" + flushed + " out=" + cout.flushes + " err=" + cerr.flushes);
    // Per-path flush discrimination: every exit path must flush BOTH streams
    // through its own entry point, not just hsExit in isolation. Each check
    // asserts the path's status, its bytes, and >= 1 flush per stream.
    Fiber doneP = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    doneP.w[0] = 41L;
    Flushed doneF = runFlushed(() -> Main.classify(doneP, Abi.DONE, "prog"));
    check("exit: DONE path flushes stdout and stderr",
        doneF.rc == Abi.EXIT_OK && "41\n".equals(doneF.out)
            && doneF.outFlushes >= 1 && doneF.errFlushes >= 1,
        "rc=" + doneF.rc + " out=" + quoted(doneF.out)
            + " flushes=" + doneF.outFlushes + "/" + doneF.errFlushes);
    Fiber uncaughtP = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    uncaughtP.raised = new HsException(HsException.USER, null);
    Flushed uncaughtF = runFlushed(() -> Main.classify(uncaughtP, Abi.FAULT, "prog"));
    check("exit: uncaught path flushes stdout and stderr",
        uncaughtF.rc == Abi.EXIT_UNCAUGHT && uncaughtF.err.contains("Uncaught exception")
            && uncaughtF.outFlushes >= 1 && uncaughtF.errFlushes >= 1,
        "rc=" + uncaughtF.rc + " err=" + quoted(uncaughtF.err)
            + " flushes=" + uncaughtF.outFlushes + "/" + uncaughtF.errFlushes);
    Fiber faultP = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Flushed faultF = runFlushed(() -> Main.classify(faultP, Abi.FAULT, "prog"));
    check("exit: fault path flushes stdout and stderr",
        faultF.rc == Abi.EXIT_FAULT && faultF.err.contains("fault:")
            && faultF.outFlushes >= 1 && faultF.errFlushes >= 1,
        "rc=" + faultF.rc + " err=" + quoted(faultF.err)
            + " flushes=" + faultF.outFlushes + "/" + faultF.errFlushes);
    Flushed usageF = runFlushed(() -> Main.run(new String[] {"--bogus"}));
    check("exit: usage path flushes stdout and stderr",
        usageF.rc == Abi.EXIT_USAGE && usageF.err.contains("usage: ghcjvm.rts.Main")
            && usageF.outFlushes >= 1 && usageF.errFlushes >= 1,
        "rc=" + usageF.rc + " err=" + quoted(usageF.err)
            + " flushes=" + usageF.outFlushes + "/" + usageF.errFlushes);
    Flushed loadF = runFlushed(
        () -> Main.run(new String[] {"--link-only", "/nonexistent-device-v3.jar", "A.entry", "0"}));
    check("exit: load path flushes stdout and stderr",
        loadF.rc == Abi.EXIT_LOAD && loadF.err.contains("load failed")
            && loadF.outFlushes >= 1 && loadF.errFlushes >= 1,
        "rc=" + loadF.rc + " err=" + quoted(loadF.err)
            + " flushes=" + loadF.outFlushes + "/" + loadF.errFlushes);
    Path emptyJar = writeEmptyJar();
    try {
      Flushed linkF = runFlushed(() -> Main.run(
          new String[] {"--link-only", emptyJar.toString(), "A.entry", "0"}));
      check("exit: link-refused returns 3 with diagnostic and flush",
          linkF.rc == Abi.EXIT_LINK && linkF.err.contains("link refused")
              && linkF.outFlushes >= 1 && linkF.errFlushes >= 1,
          "rc=" + linkF.rc + " err=" + quoted(linkF.err)
              + " flushes=" + linkF.outFlushes + "/" + linkF.errFlushes);
    } finally {
      Files.deleteIfExists(emptyJar);
    }
  }

  // ---- fork machinery ----

  /** How the forked probe's stdin is wired. */
  private enum ForkStdin {
    DEVNULL,
    EMPTY_PIPE,
    DATA_PIPE
  }

  private record Forked(int rc, byte[] stdoutBytes, byte[] stderrBytes) {
    String stdout() {
      return new String(stdoutBytes, StandardCharsets.UTF_8);
    }

    String stderr() {
      return new String(stderrBytes, StandardCharsets.UTF_8);
    }
  }

  private static Forked fork(ForkStdin stdin, String... args) throws Exception {
    String java = System.getProperty("java.home") + File.separator + "bin" + File.separator + "java";
    List<String> cmd = new ArrayList<>();
    cmd.add(java);
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add("ghcjvm.rts.DeviceCheck");
    cmd.addAll(List.of(args));
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.redirectOutput(ProcessBuilder.Redirect.PIPE);
    pb.redirectError(ProcessBuilder.Redirect.PIPE);
    if (stdin == ForkStdin.DEVNULL) {
      pb.redirectInput(new File("/dev/null"));
    } else {
      pb.redirectInput(ProcessBuilder.Redirect.PIPE);
    }
    Process p = pb.start();
    if (stdin == ForkStdin.DATA_PIPE) {
      p.getOutputStream().write("hello\n".getBytes(StandardCharsets.UTF_8));
      p.getOutputStream().close();
    }
    boolean exited = p.waitFor(60, TimeUnit.SECONDS);
    byte[] out = p.getInputStream().readAllBytes();
    byte[] err = p.getErrorStream().readAllBytes();
    if (!exited) {
      p.destroyForcibly();
      throw new IllegalStateException("probe timed out: " + List.of(args));
    }
    if (stdin == ForkStdin.EMPTY_PIPE) {
      // The write end stayed open for the child's whole life: its stdin was a
      // live pipe with no data.
      p.getOutputStream().close();
    }
    return new Forked(p.exitValue(), out, err);
  }

  /** Like {@link #fork}, but the probe's stdout/stderr go to real files. */
  private static Forked forkFiles(ForkStdin stdin, Path outFile, Path errFile, String... args)
      throws Exception {
    String java = System.getProperty("java.home") + File.separator + "bin" + File.separator + "java";
    List<String> cmd = new ArrayList<>();
    cmd.add(java);
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add("ghcjvm.rts.DeviceCheck");
    cmd.addAll(List.of(args));
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.redirectOutput(outFile.toFile());
    pb.redirectError(errFile.toFile());
    if (stdin == ForkStdin.DEVNULL) {
      pb.redirectInput(new File("/dev/null"));
    } else {
      pb.redirectInput(ProcessBuilder.Redirect.PIPE);
    }
    Process p = pb.start();
    boolean exited = p.waitFor(60, TimeUnit.SECONDS);
    if (!exited) {
      p.destroyForcibly();
      throw new IllegalStateException("probe timed out: " + List.of(args));
    }
    if (stdin == ForkStdin.EMPTY_PIPE) {
      p.getOutputStream().close();
    }
    return new Forked(p.exitValue(), Files.readAllBytes(outFile), Files.readAllBytes(errFile));
  }

  private static String quoted(String s) {
    if (s == null) {
      return "null";
    }
    String q = s.length() > 200 ? s.substring(0, 200) + "..." : s;
    return "\"" + q.replace("\n", "\\n") + "\"";
  }

  // ---- probes ----

  private static void probe(List<String> args) throws Exception {
    if (args.size() != 1) {
      System.err.println("usage: DeviceCheck probe <write|write-native|write-broken|write-partial|isatty|fdready|fdready-interrupt|locale|boundthreads>");
      System.exit(2);
    }
    switch (args.get(0)) {
      case "write" -> probeWrite();
      case "write-native" -> probeWriteNative();
      case "write-broken" -> probeWriteBroken();
      case "write-partial" -> probeWritePartial();
      case "isatty" -> probeIsatty();
      case "fdready" -> probeFdready();
      case "fdready-interrupt" -> probeFdreadyInterrupt();
      case "locale" -> probeLocale();
      case "boundthreads" -> probeBoundThreads();
      default -> {
        System.err.println("unknown probe " + args.get(0));
        System.exit(2);
      }
    }
    System.out.flush();
  }

  /** Mirror of the native ProbeWrite: bad-first order proves preservation. */
  private static void probeWrite() {
    Addr out = Addr.staticBytes(OUT_MARK);
    Addr err = Addr.staticBytes(ERR_MARK);
    long rb = DeviceWrite.write(99L, out, 4L);
    int eb = DeviceErrno.get();
    long r1 = DeviceWrite.write(1L, out, 4L);
    int e1 = DeviceErrno.get();
    long r2 = DeviceWrite.write(2L, err, 4L);
    int e2 = DeviceErrno.get();
    System.out.println("fd=99 ret=" + rb + " errno=" + eb);
    System.out.println("fd=1 ret=" + r1 + " errno=" + e1);
    System.out.println("fd=2 ret=" + r2 + " errno=" + e2);
  }

  /**
   * Mirror of the native ProbeBroken: hammer fd 1 with 64 KiB writes until
   * the first -1 (at most 4 MiB), then report the last (ret, errno) on
   * stderr (stdout is the broken pipe under test, so the report cannot go
   * there). Capture-then-print, like the native probe.
   */
  private static void probeWriteBroken() {
    byte[] big = new byte[65536];
    Arrays.fill(big, (byte) 'x');
    Addr addr = Addr.staticBytes(big);
    long ret = 0L;
    int err = 0;
    for (int i = 0; i < 64; i++) {
      ret = DeviceWrite.write(1L, addr, big.length);
      err = DeviceErrno.get();
      if (ret == -1L) {
        break;
      }
    }
    System.err.println("fd=1 ret=" + ret + " errno=" + err);
    System.err.flush();
  }

  /**
   * Mirror of the native ProbePartial: a bad write first (pins errno=EBADF,
   * proving the short count preserves it), then two fixed 40000-byte writes
   * on fd 1, reporting each (ret, errno) on stderr (stdout is the pipe
   * under test, so the report cannot go there). Capture-then-print, like
   * the native probe.
   */
  private static void probeWritePartial() {
    byte[] chunk = new byte[40000];
    Arrays.fill(chunk, (byte) 'x');
    Addr addr = Addr.staticBytes(chunk);
    DeviceWrite.write(99L, addr, chunk.length);
    long[] rets = new long[2];
    int[] errs = new int[2];
    for (int i = 0; i < 2; i++) {
      rets[i] = DeviceWrite.write(1L, addr, chunk.length);
      errs[i] = DeviceErrno.get();
    }
    for (int i = 0; i < 2; i++) {
      System.err.println("call=" + i + " ret=" + rets[i] + " errno=" + errs[i]);
    }
    System.err.flush();
  }

  private static void probeWriteNative() {
    NativeSegment seg = new NativeSegment(64L);
    try {
      byte[] o = "native-out\n".getBytes(StandardCharsets.US_ASCII);
      byte[] e = "native-err\n".getBytes(StandardCharsets.US_ASCII);
      for (int i = 0; i < o.length; i++) {
        seg.setByte(i, o[i]);
      }
      for (int i = 0; i < e.length; i++) {
        seg.setByte(32L + i, e[i]);
      }
      DeviceWrite.write(1L, seg.addr(0L), o.length);
      DeviceWrite.write(2L, seg.addr(32L), e.length);
    } finally {
      seg.close();
    }
  }

  /**
   * Mirror of the native ProbeTty: bad-first order proves preservation.
   * Capture-then-print, like the native probe.
   */
  private static void probeIsatty() {
    long[] fds = new long[] {99L, 0L, 1L, 2L};
    long[] rets = new long[fds.length];
    int[] errs = new int[fds.length];
    for (int i = 0; i < fds.length; i++) {
      rets[i] = DeviceTty.isatty(fds[i]);
      errs[i] = DeviceErrno.get();
    }
    for (int i = 0; i < fds.length; i++) {
      System.out.println("fd=" + fds[i] + " ret=" + rets[i] + " errno=" + errs[i]);
    }
  }

  /**
   * The shared fdReady cells (same line format as the native ProbePoll; the
   * native badfd lines have no Java counterpart: v3 refuses unknown fds). A
   * bad-fd write first pins errno=EBADF; fdReady preserves it, so every line
   * shows errno=9. Capture-then-print, like the native probe.
   */
  private static void probeFdready() {
    DeviceWrite.write(99L, Addr.staticBytes(OUT_MARK), 4L);
    long p = DevicePoll.ready(0L, 0L, 0L, 0L);
    int pe = DeviceErrno.get();
    long w1 = DevicePoll.ready(1L, 1L, 0L, 0L);
    int w1e = DeviceErrno.get();
    long w2 = DevicePoll.ready(2L, 1L, 0L, 0L);
    int w2e = DeviceErrno.get();
    long w100 = DevicePoll.ready(0L, 0L, 100L, 0L);
    int w100e = DeviceErrno.get();
    System.out.println("read-fd0-poll ret=" + p + " errno=" + pe);
    System.out.println("write-fd1-poll ret=" + w1 + " errno=" + w1e);
    System.out.println("write-fd2-poll ret=" + w2 + " errno=" + w2e);
    System.out.println("read-fd0-wait100 ret=" + w100 + " errno=" + w100e);
  }

  private static void probeFdreadyInterrupt() throws Exception {
    AtomicReference<long[]> result = new AtomicReference<>();
    Thread waiter = new Thread(() -> {
      long r = DevicePoll.ready(0L, 0L, -1L, 0L);
      result.set(new long[] {r, DeviceErrno.get()});
    });
    waiter.start();
    Thread.sleep(200);
    waiter.interrupt();
    waiter.join(5000);
    long[] got = result.get();
    System.out.println("interrupted ret=" + got[0] + " errno=" + got[1]);
  }

  private static void probeLocale() {
    byte[] raw = DeviceLocale.encodingBytes();
    String name = new String(raw, 0, raw.length - 1, StandardCharsets.US_ASCII);
    System.out.println("codeset=" + name);
  }

  private static void probeBoundThreads() {
    // Haskell spelling (show True), matching the native ProbeThreads.
    System.out.println("boundThreads=" + (DeviceThreads.boundThreads() ? "True" : "False"));
  }
}
