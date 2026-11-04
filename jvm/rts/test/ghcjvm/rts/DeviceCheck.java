// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.FileDescriptor;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.lang.management.ManagementFactory;
import java.lang.management.ThreadMXBean;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Semaphore;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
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
    writeInterrupt();
    writeLockInterrupt();
    writeMidInterrupt();
    writeCrossFd();
    writeFlagCpu();
    workerIdle();
    workerDeath();
    workerRace();
    workerCas();
    tty();
    ttyFiles();
    ttyInterrupt();
    ttyProcVectors();
    ttyClosed();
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

  // ---- write under a set interrupt flag (DV3F2-1) ----

  private static void writeInterrupt() throws Exception {
    // The RTS's own fdReady EINTR path leaves the interrupt flag SET
    // (DevicePoll re-asserts it), and the next write on that thread must
    // still land its bytes: both writes on the interrupted thread land
    // (w1/w2), the flag is restored (flag=1), and a later write on
    // another thread still succeeds (main-w3) -- the fd is not lost for
    // the whole process. Markers and report share captured fd 1.
    Forked f = fork(ForkStdin.EMPTY_PIPE, "probe", "write-interrupt");
    String expectOut = "i1\ni2\ni3\n";
    String expectErr = "ready=-1 errno=4 w1=3 e1=4 w2=3 e2=4 flag=1 main-w3=3 main-e3=0\n";
    check("write: interrupted thread still writes (PollThenWrite w1/w2/main-w3)",
        f.rc == 0 && expectOut.equals(f.stdout()) && expectErr.equals(f.stderr()),
        "rc=" + f.rc + " out=" + quoted(f.stdout()) + " err=" + quoted(f.stderr()));
  }

  // ---- write under an interrupt that lands while BLOCKED on the channel monitor (DV3F3-1) ----

  private static void writeLockInterrupt() throws Exception {
    // B blocks entering synchronized (OUT) behind A's 256 KiB fill of the
    // undrained stdout pipe, and is interrupted there: the flag lands
    // AFTER a pre-entry clear ran, so the old code closes the channel on
    // entry (B=-1, fd 1 dead process-wide, main-w3=-1). The fixed code
    // clears inside the monitor, so B's bytes and main's land; stdin (a
    // data pipe) stays readable (ready=1). The parent drains stdout only
    // after the "blocked" gate line on stderr, which makes the BLOCKED
    // wait deterministic: A cannot finish before the gate.
    Gated g = forkGated(ForkStdin.DATA_PIPE, "probe", "write-lock-interrupt");
    byte[] wantOut = new byte[262144 + 4];
    Arrays.fill(wantOut, 0, 262144, (byte) 'A');
    wantOut[262144] = 'B';
    wantOut[262145] = '\n';
    wantOut[262146] = 'M';
    wantOut[262147] = '\n';
    String wantOutS = new String(wantOut, StandardCharsets.UTF_8);
    String wantReport =
        "A=262144 B=2 eB=0 bstate=BLOCKED flag=1 main-w3=2 main-e=0 ready=1\n";
    check("write: lock-wait interrupt still writes (B BLOCKED, main-w3, stdin ready)",
        g.rc() == 0 && "blocked".equals(g.gate())
            && wantOutS.equals(g.stdout()) && wantReport.equals(g.report()),
        "rc=" + g.rc() + " gate=" + quoted(g.gate())
            + " outlen=" + g.stdoutBytes().length + " out=" + quoted(g.stdout())
            + " report=" + quoted(g.report()));
  }

  // ---- interrupt during a blocked worker write with user FFI enabled (Finding 2) ----

  private static void writeMidInterrupt() throws Exception {
    // B's 1 MiB fd-1 write blocks in the lane worker (undrained stdout
    // pipe) while B parks in the worker wait; the probe interrupts B
    // mid-wait with ghcjvm.allowUserFfi=true set. The write must still
    // land after the drain (B=1048576), the channel must stay open
    // (main-w3=2), and B's flag must survive (flag=1): every write runs
    // on the never-interrupted worker, never on the caller. The old
    // direct caller write closed fd 1 here (B=-1, main-w3=-1).
    Gated g = forkGated(ForkStdin.DEVNULL, "probe", "write-mid-interrupt");
    byte[] wantOut = new byte[1048576 + 2];
    Arrays.fill(wantOut, 0, 1048576, (byte) 'A');
    wantOut[1048576] = 'M';
    wantOut[1048576 + 1] = '\n';
    String wantOutS = new String(wantOut, StandardCharsets.UTF_8);
    String wantReport = "B=1048576 eB=0 bstate=WAITING flag=1 main-w3=2 main-e=0\n";
    check("write: mid-write interrupt with user FFI leaves channel open (B, main-w3, flag)",
        g.rc() == 0 && "midwaiting".equals(g.gate())
            && wantOutS.equals(g.stdout()) && wantReport.equals(g.report()),
        "rc=" + g.rc() + " gate=" + quoted(g.gate())
            + " outlen=" + g.stdoutBytes().length + " out=" + quoted(g.stdout())
            + " report=" + quoted(g.report()));
  }

  // ---- cross-fd independence: a blocked stdout must not block stderr/isatty (DV6-1) ----

  private static void writeCrossFd() throws Exception {
    // A blocks in a 1 MiB fd-1 write to the undrained stdout pipe while B
    // writes 12 bytes to fd 2 and queries isatty(2): both must complete
    // within the probe's 3 s bound (bdone=1, r2=12), and the gate carries
    // B's marker bytes ahead of "cross". The shared worker couples the
    // fds, so B never completes there (bdone=0, bare "cross" gate). The
    // parent drains stdout only after the gate, so A still finishes (the
    // 1 MiB of 'A') and the child exits on both shapes; the report
    // distinguishes them.
    Gated g = forkGated(ForkStdin.DEVNULL, "probe", "write-cross-fd");
    byte[] wantOut = new byte[1048576];
    Arrays.fill(wantOut, (byte) 'A');
    String wantOutS = new String(wantOut, StandardCharsets.UTF_8);
    String wantReport = "A=1048576 bdone=1 r2=12 e2=0 tty=0 ablocked=1\n";
    check("write: blocked fd1 does not block fd2 write/isatty (DV6-1)",
        g.rc() == 0 && "CROSS-FD2-OKcross".equals(g.gate())
            && wantOutS.equals(g.stdout()) && wantReport.equals(g.report()),
        "rc=" + g.rc() + " gate=" + quoted(g.gate())
            + " outlen=" + g.stdoutBytes().length
            + " report=" + quoted(g.report()));
  }

  // ---- flagged waiter burns no CPU behind a blocked write (DV6-2) ----

  private static void writeFlagCpu() throws Exception {
    // W sets its flag and writes 1 MiB to the undrained stdout pipe: the
    // lane worker blocks in the write while W waits. The probe samples
    // W's thread CPU over 3 s before printing the gate (the parent
    // drains only after it, so W waits the whole window). A yielding
    // waiter burns ~700 ms; a parked waiter burns ~0. The bound is
    // 400 ms of CPU: far above parked noise, well below the yield
    // rate. The flag stays set throughout (flag=1) and W finishes
    // after the drain.
    Gated g = forkGated(ForkStdin.DEVNULL, "probe", "write-flag-cpu");
    byte[] wantOut = new byte[1048576];
    Arrays.fill(wantOut, (byte) 'A');
    String wantOutS = new String(wantOut, StandardCharsets.UTF_8);
    String rep = g.report();
    boolean shape = rep.startsWith("W=1048576 cpu=") && rep.endsWith(" flag=1\n");
    long cpu = -1L;
    if (shape) {
      try {
        cpu = Long.parseLong(rep.substring("W=1048576 cpu=".length(), rep.length() - " flag=1\n".length()));
      } catch (NumberFormatException nfe) {
        shape = false;
      }
    }
    check("write: flagged waiter behind a blocked write burns no CPU (DV6-2)",
        g.rc() == 0 && "cpu".equals(g.gate())
            && wantOutS.equals(g.stdout()) && shape && cpu >= 0L && cpu < 400L,
        "rc=" + g.rc() + " gate=" + quoted(g.gate())
            + " outlen=" + g.stdoutBytes().length
            + " report=" + quoted(g.report()));
  }

  // ---- idle lane workers park untimed (DV6-3) ----

  private static void workerIdle() throws Exception {
    // Start the ERR lane (one newline to this JVM's stderr, unasserted;
    // a bare content byte would glue onto a check line under 2>&1 and
    // break ^ok counting (DV6R-5)) and the TTY lane (a silent probe),
    // let both go idle, then sample every device-io-worker thread 5
    // times: an untimed park shows WAITING, the 1 ms idle poll shows
    // TIMED_WAITING. Nothing else runs in this JVM at this point, so
    // idle is exact, not sampled luck. The first touch starts all
    // three lane workers (static init), so all three idle states are
    // asserted here.
    long r = DeviceWrite.write(2L, Addr.staticBytes(new byte[] {'\n'}), 1L);
    DeviceTty.isatty(0L);
    Thread.sleep(100);
    List<Thread> workers = new ArrayList<>();
    for (Thread t : Thread.getAllStackTraces().keySet()) {
      if (t.getName().startsWith("device-io-worker")) {
        workers.add(t);
      }
    }
    StringBuilder seen = new StringBuilder();
    boolean parked = !workers.isEmpty();
    for (int i = 0; parked && i < 5; i++) {
      for (Thread w : workers) {
        Thread.State st = w.getState();
        seen.append(w.getName()).append('=').append(st).append(' ');
        if (st != Thread.State.WAITING) {
          parked = false;
        }
      }
      Thread.sleep(20);
    }
    check("worker: idle lane workers park untimed (DV6-3)",
        r == 1L && parked, "r=" + r + " " + seen);
  }

  // ---- dead lane workers fail callers loudly (DV6-4) ----

  private static void workerDeath() throws Exception {
    // The forked probe marks all three lanes dead through their real
    // uncaught handlers and asserts every later caller fails promptly with
    // the named error, never hangs. Thread.stop is unusable (it throws
    // UnsupportedOperationException on this JDK), so the probe drives
    // the lane's real uncaught handler with a genuinely blocked OUT caller
    // (nobody drains the stdout pipe, so A must be woken by the death
    // path with the named error: awoken=1) plus a handler-wiring read
    // per lane. Each attempt is bounded (3 s) and the probe exits
    // itself, so a hanging tip fails on the report content instead of
    // the fork timeout; the fork isolates the poisoning. Stdout is the
    // pipe under test (the report cannot go there: a full undrained
    // pipe would block the report write), so stdout is "X" (the
    // OUT-lane starter) plus A's pipe-capacity flood of 'A'
    // (capacity-dependent, asserted loosely), and the exact report goes
    // to stderr after "Y" (the ERR-lane starter).
    Forked f = fork(ForkStdin.DEVNULL, "probe", "worker-death");
    String report = "lanes=3 wired=1 flagged=1 awoken=1 w1=named w2=named tty=named\n";
    String out = f.stdout();
    boolean shape = out.startsWith("X");
    String mid = shape ? out.substring(1) : "";
    boolean flood = !mid.isEmpty();
    for (int i = 0; flood && i < mid.length(); i++) {
      flood = mid.charAt(i) == 'A';
    }
    check("worker: dead lane workers fail callers loudly (DV6-4)",
        f.rc == 0 && shape && flood && ("Y" + report).equals(f.stderr()),
        "rc=" + f.rc + " outlen=" + out.length() + " out=" + quoted(out) + " err=" + quoted(f.stderr()));
  }

  private static void workerRace() throws Exception {
    // The forked probe forces the DV6R-1 interleaving on a fresh lane: the
    // worker blocks in a 1 MiB stdout write (nobody drains the pipe), then a
    // submitter's queue.add runs strictly after the lane's death and drain
    // (a test-side queue subclass, no production hook). The submitter must
    // fail promptly with the named error and leave the queue empty; on the
    // unfixed code it parks forever and the probe reports r=hung. Each
    // attempt is bounded and the probe exits itself, so a hang fails on
    // the report content instead of the fork timeout; the fork isolates
    // the poisoned lane. Stdout is the pipe under test (the report cannot
    // go there), so stdout is A's pipe-capacity flood of 'A' (asserted
    // loosely) and the exact report goes to stderr. The parent witnesses
    // and retains its first A byte before acknowledging death injection;
    // current alone is published before the worker starts the write.
    Forked f = forkAfterFirstA("probe", "worker-race");
    String report = "race=1 r=named a=named qempty=1\n";
    String out = f.stdout();
    boolean flood = !out.isEmpty();
    for (int i = 0; flood && i < out.length(); i++) {
      flood = out.charAt(i) == 'A';
    }
    check("worker: submit/death race fails loudly, never hangs (DV6R-1)",
        f.rc == 0 && flood && report.equals(f.stderr()),
        "rc=" + f.rc + " outlen=" + out.length() + " out=" + quoted(out) + " err=" + quoted(f.stderr()));
  }

  private static void workerCas() throws Exception {
    // The forked probe pins FD1R-5 directly on fresh lanes: the same
    // pending task drained from both the published slot and the queue, a
    // repeated fail, and a fail after a completed success. The drains
    // must leave exactly one permit with the named death error; the
    // completed write keeps its success with no second release (the
    // waiter consumed the single permit, so zero remain). The pre-CAS
    // code releases twice and rewrites the success, so each bit is 0
    // there. Stdout is the pipe under test (the report cannot go there),
    // so stdout is A's pipe-capacity flood of 'A' (asserted loosely) and
    // the exact report goes to stderr. The probe exits itself; the fork
    // isolates the poisoned lane. As above, death injection requires the
    // parent's acknowledgement of a real first A byte.
    Forked f = forkAfterFirstA("probe", "worker-cas");
    String report = "cas=1 double=1 repeat=1 success=1\n";
    String out = f.stdout();
    boolean flood = !out.isEmpty();
    for (int i = 0; flood && i < out.length(); i++) {
      flood = out.charAt(i) == 'A';
    }
    check("worker: task completion is exactly once (FD1R-5)",
        f.rc == 0 && flood && report.equals(f.stderr()),
        "rc=" + f.rc + " outlen=" + out.length() + " out=" + quoted(out) + " err=" + quoted(f.stderr()));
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
    // File-backed stdout/stderr answer 0 through the seekability branch
    // (stdin stays /dev/null). Pipes would answer 0 here too, so the fork
    // wires real files: this pins the seekable branch against crash
    // regressions. Per-fd LOGIC (pty with 2>file or 2>pipe answers 0 for
    // fd 2) is pinned by the native three-fd matrix, the only harness
    // with a pty.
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

  // ---- isatty under a set interrupt flag (DV3F2-1) ----

  private static void ttyInterrupt() throws Exception {
    // A set interrupt flag must not corrupt the tty query or lose fd 0:
    // the first answer (flag set) is correct, the flag is restored
    // (flag=1), the second answer (flag cleared) agrees, and a data
    // pipe still observes its bytes afterwards (ready=1 proves fd 0 is
    // intact, not replaced by /dev/null).
    Forked f = fork(ForkStdin.DATA_PIPE, "probe", "isatty-interrupt");
    String expect = "r0=0 e0=25 flag=1 r0b=0 e0b=25 ready=1\n";
    check("isatty: set flag still answers, fd not lost",
        f.rc == 0 && expect.equals(f.stdout()) && "".equals(f.stderr()),
        "rc=" + f.rc + " out=" + quoted(f.stdout()) + " err=" + quoted(f.stderr()));
  }

  // ---- isatty /proc branch (DV3F2-2) ----

  private static void ttyProcVectors() throws Exception {
    // The /proc link-target classifier (the Linux branch), pinned
    // in-process on every platform: pty slaves and /dev/tty* are
    // terminals; pipes, sockets and anything else are not.
    String[][] vectors = {
      {"/dev/pts/3", "1"},
      {"/dev/pts/12", "1"},
      {"/dev/tty", "1"},
      {"/dev/tty1", "1"},
      {"/dev/ttyS0", "1"},
      {"/dev/ttyUSB0", "1"},
      {"pipe:[12345]", "0"},
      {"socket:[678]", "0"},
      {"/dev/null", "0"},
      {"/dev/ptmx", "0"},
      {"/tmp/device-v3-isatty-out123.txt", "0"},
      {"", "0"},
    };
    StringBuilder bad = new StringBuilder();
    for (String[] v : vectors) {
      boolean want = "1".equals(v[1]);
      boolean got = DeviceTty.terminalTarget(v[0]);
      if (got != want) {
        bad.append("[").append(v[0]).append("->").append(got).append("]");
      }
    }
    check("isatty: /proc link-target classifier vectors", bad.length() == 0, bad.toString());
    // Branch selection mirrors /proc presence: an answer where
    // /proc/self/fd exists (Linux), a clean decline (null, console
    // fallback) where it does not (macOS). Never a fault.
    boolean expectProc = Files.isDirectory(Path.of("/proc/self/fd"));
    Boolean got = DeviceTty.procTerminal(1L);
    check("isatty: /proc branch engages only where /proc exists",
        (got != null) == expectProc,
        "expectProc=" + expectProc + " got=" + got);
    // The readSymbolicLink glue with a fake /proc root (DV3F3-2): per-fd
    // answers through resolve(), not just the classifier. Dangling links
    // are fine (readSymbolicLink never resolves the target); a missing
    // entry declines (null) like absent /proc.
    Path fake = Files.createTempDirectory("device-v3-fake-proc");
    try {
      Files.createSymbolicLink(fake.resolve("0"), Path.of("/dev/pts/3"));
      Files.createSymbolicLink(fake.resolve("1"), Path.of("pipe:[1]"));
      Files.createSymbolicLink(fake.resolve("2"), Path.of("socket:[2]"));
      Boolean f0 = DeviceTty.procTerminal(fake, 0L);
      Boolean f1 = DeviceTty.procTerminal(fake, 1L);
      Boolean f2 = DeviceTty.procTerminal(fake, 2L);
      Boolean f3 = DeviceTty.procTerminal(fake, 3L);
      check("isatty: fake /proc root answers per fd",
          Boolean.TRUE.equals(f0) && Boolean.FALSE.equals(f1)
              && Boolean.FALSE.equals(f2) && f3 == null,
          "f0=" + f0 + " f1=" + f1 + " f2=" + f2 + " f3=" + f3);
    } finally {
      Files.deleteIfExists(fake.resolve("0"));
      Files.deleteIfExists(fake.resolve("1"));
      Files.deleteIfExists(fake.resolve("2"));
      Files.deleteIfExists(fake);
    }
  }

  // ---- isatty on a closed std fd (DV3F3-4) ----

  private static void ttyClosed() throws Exception {
    // A std fd closed after startup (its own channel closed, the only
    // way this happens in the pure profile) answers 0 with EBADF like
    // C; the pre-fix mapping falls through to the heuristic (0/ENOTTY
    // without a console). The child closes fd 0 and reports on stdout;
    // open=0 pins the close really happened.
    Forked f = fork(ForkStdin.DEVNULL, "probe", "isatty-closed");
    String expect = "r0=0 e0=9 open=0\n";
    check("isatty: closed std fd answers 0 with EBADF",
        f.rc == 0 && expect.equals(f.stdout()) && "".equals(f.stderr()),
        "rc=" + f.rc + " out=" + quoted(f.stdout()) + " err=" + quoted(f.stderr()));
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
    if (!exited) {
      // Bounded wait (DV5-5): the child never exits (e.g. the EINTR mutant
      // leaves a non-daemon waiter looping), so destroy it and return a
      // timeout marker instead of hanging on the still-open pipes. The
      // caller's check then FAILs with its name (rc 124, like GNU timeout)
      // instead of hanging the harness past the outer timeout.
      p.destroyForcibly();
      boolean reaped = false;
      try {
        reaped = p.waitFor(10, TimeUnit.SECONDS);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
      }
      byte[] out = new byte[0];
      byte[] err = new byte[0];
      if (reaped) {
        try {
          out = p.getInputStream().readAllBytes();
        } catch (IOException ignored) {
          // Timeout already; return what we have.
        }
        try {
          err = p.getErrorStream().readAllBytes();
        } catch (IOException ignored) {
          // Timeout already; return what we have.
        }
      }
      if (stdin == ForkStdin.EMPTY_PIPE) {
        try {
          p.getOutputStream().close();
        } catch (IOException ignored) {
          // Timeout already; the child is gone.
        }
      }
      return new Forked(124, out, err);
    }
    byte[] out = p.getInputStream().readAllBytes();
    byte[] err = p.getErrorStream().readAllBytes();
    if (stdin == ForkStdin.EMPTY_PIPE) {
      // The write end stayed open for the child's whole life: its stdin was a
      // live pipe with no data.
      p.getOutputStream().close();
    }
    return new Forked(p.exitValue(), out, err);
  }

  /**
   * Witness one real A byte, acknowledge it, then leave stdout undrained
   * until child exit. The retained byte remains part of the flood oracle.
   * A watchdog bounds the initial read and the child's remaining lifetime.
   * Cleanup closes all streams and bounds survivor reaping and watchdog
   * joining; incomplete cleanup fails loudly. Only these two probes use it.
   */
  private static Forked forkAfterFirstA(String... args) throws Exception {
    String java = System.getProperty("java.home") + File.separator + "bin" + File.separator + "java";
    List<String> cmd = new ArrayList<>();
    cmd.add(java);
    cmd.add("-cp");
    cmd.add(System.getProperty("java.class.path"));
    cmd.add("ghcjvm.rts.DeviceCheck");
    cmd.addAll(List.of(args));
    Process p = new ProcessBuilder(cmd).start();
    Thread watchdog = null;
    Throwable primary = null;
    try (var out = p.getInputStream();
        var err = p.getErrorStream();
        var ack = p.getOutputStream()) {
      watchdog = new Thread(() -> {
        try {
          Thread.sleep(60000);
        } catch (InterruptedException e) {
          return;
        }
        p.destroyForcibly();
      }, "device-first-A-watchdog");
      watchdog.setDaemon(true);
      watchdog.start();
      int first = out.read();
      if (first != 'A') {
        throw new IllegalStateException("probe did not write its first A byte: " + List.of(args));
      }
      ack.write('A');
      ack.flush();
      if (!p.waitFor(60, TimeUnit.SECONDS)) {
        throw new IllegalStateException("probe timed out after first A byte: " + List.of(args));
      }
      ByteArrayOutputStream captured = new ByteArrayOutputStream();
      captured.write(first);
      captured.writeBytes(out.readAllBytes());
      return new Forked(p.exitValue(), captured.toByteArray(), err.readAllBytes());
    } catch (Exception | Error failure) {
      primary = failure;
      throw failure;
    } finally {
      if (watchdog != null) {
        watchdog.interrupt();
      }
      if (p.isAlive()) {
        p.destroyForcibly();
      }
      boolean interrupted = Thread.interrupted();
      boolean reaped = false;
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
      while (!reaped && System.nanoTime() < deadline) {
        try {
          reaped = p.waitFor(Math.max(1L, deadline - System.nanoTime()), TimeUnit.NANOSECONDS);
        } catch (InterruptedException e) {
          interrupted = true;
        }
      }
      while (watchdog != null && watchdog.isAlive() && System.nanoTime() < deadline) {
        try {
          TimeUnit.NANOSECONDS.timedJoin(watchdog, Math.max(1L, deadline - System.nanoTime()));
        } catch (InterruptedException e) {
          interrupted = true;
        }
      }
      if (interrupted) {
        Thread.currentThread().interrupt();
      }
      if (!reaped || (watchdog != null && watchdog.isAlive())) {
        IllegalStateException cleanup = new IllegalStateException("probe cleanup timed out: " + List.of(args));
        if (primary != null) {
          primary.addSuppressed(cleanup);
        } else {
          throw cleanup;
        }
      }
    }
  }

  /** The parent has consumed exactly one A and will not drain more before exit. */
  private static void awaitFirstAAcknowledgement() throws Exception {
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (System.in.available() == 0 && System.nanoTime() < deadline) {
      Thread.sleep(10);
    }
    if (System.in.available() == 0 || System.in.read() != 'A') {
      throw new IllegalStateException("missing parent first-A acknowledgement");
    }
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

  /** A gated probe run: the stderr gate line, stdout bytes, stderr rest. */
  private record Gated(int rc, String gate, byte[] stdoutBytes, byte[] stderrRest) {
    String stdout() {
      return new String(stdoutBytes, StandardCharsets.UTF_8);
    }

    String report() {
      return new String(stderrRest, StandardCharsets.UTF_8);
    }
  }

  /**
   * Like {@link #fork}, but the probe's stdout is a pipe the parent
   * drains only after reading one gate line on stderr. The probe prints
   * the gate once its BLOCKED/interrupted shape is established, so the
   * drain (which unblocks the lock holder) cannot release the monitor
   * early. A watchdog bounds the gate wait and the drain: a child that
   * never prints its gate is destroyed and fails loudly instead of
   * hanging the harness.
   */
  private static Gated forkGated(ForkStdin stdin, String... args) throws Exception {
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
    Thread watchdog = new Thread(() -> {
      try {
        Thread.sleep(60000);
      } catch (InterruptedException e) {
        return;
      }
      p.destroyForcibly();
    });
    watchdog.setDaemon(true);
    watchdog.start();
    try {
      // The gate line arrives before any drain: read it byte by byte so
      // no report byte is consumed early.
      ByteArrayOutputStream gate = new ByteArrayOutputStream();
      int b;
      while ((b = p.getErrorStream().read()) != -1 && b != '\n') {
        gate.write(b);
      }
      byte[] out = p.getInputStream().readAllBytes();
      boolean exited = p.waitFor(60, TimeUnit.SECONDS);
      byte[] rest = p.getErrorStream().readAllBytes();
      if (!exited) {
        p.destroyForcibly();
        throw new IllegalStateException("probe timed out: " + List.of(args));
      }
      if (stdin == ForkStdin.EMPTY_PIPE) {
        p.getOutputStream().close();
      }
      return new Gated(p.exitValue(), gate.toString(StandardCharsets.UTF_8), out, rest);
    } finally {
      watchdog.interrupt();
    }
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
      System.err.println("usage: DeviceCheck probe <write|write-native|write-broken|write-partial|write-interrupt|write-lock-interrupt|write-mid-interrupt|write-cross-fd|write-flag-cpu|worker-death|worker-race|worker-cas|isatty|isatty-interrupt|isatty-closed|fdready|fdready-interrupt|locale|boundthreads>");
      System.exit(2);
    }
    switch (args.get(0)) {
      case "write" -> probeWrite();
      case "write-native" -> probeWriteNative();
      case "write-broken" -> probeWriteBroken();
      case "write-partial" -> probeWritePartial();
      case "write-interrupt" -> probeWriteInterrupt();
      case "write-lock-interrupt" -> probeWriteLockInterrupt();
      case "write-mid-interrupt" -> probeWriteMidInterrupt();
      case "write-cross-fd" -> probeWriteCrossFd();
      case "write-flag-cpu" -> probeWriteFlagCpu();
      case "worker-death" -> probeWorkerDeath();
      case "worker-race" -> probeWorkerRace();
      case "worker-cas" -> probeWorkerCas();
      case "isatty" -> probeIsatty();
      case "isatty-interrupt" -> probeIsattyInterrupt();
      case "isatty-closed" -> probeIsattyClosed();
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
   * The reviewer's PollThenWrite shape (DV3F2-1): a waiter runs the
   * fdReady EINTR path (which leaves the interrupt flag SET), then
   * writes twice on the same still-interrupted thread; main writes a
   * third time. Markers go to fd 1; the report goes to stderr (fd 1 is
   * the pipe under test, so the report cannot go there) and names
   * (ready, errno), w1/w2 with their errnos, whether the flag survived
   * (flag=1), and main-w3. stdin is an empty live pipe, so the fdReady
   * wait blocks until the interrupt. Capture-then-print, like the
   * write-broken and write-partial probes.
   */
  private static void probeWriteInterrupt() throws Exception {
    AtomicReference<long[]> ready = new AtomicReference<>();
    AtomicLong w1 = new AtomicLong(-99L);
    AtomicLong w2 = new AtomicLong(-99L);
    AtomicInteger e1 = new AtomicInteger(-99);
    AtomicInteger e2 = new AtomicInteger(-99);
    AtomicBoolean flag = new AtomicBoolean(false);
    Thread waiter = new Thread(() -> {
      long r = DevicePoll.ready(0L, 0L, -1L, 0L);
      ready.set(new long[] {r, DeviceErrno.get()});
      Addr a1 = Addr.staticBytes(new byte[] {'i', '1', '\n'});
      w1.set(DeviceWrite.write(1L, a1, 3L));
      e1.set(DeviceErrno.get());
      Addr a2 = Addr.staticBytes(new byte[] {'i', '2', '\n'});
      w2.set(DeviceWrite.write(1L, a2, 3L));
      e2.set(DeviceErrno.get());
      flag.set(Thread.currentThread().isInterrupted());
    });
    waiter.start();
    Thread.sleep(200);
    waiter.interrupt();
    waiter.join(5000);
    long[] got = ready.get();
    Addr a3 = Addr.staticBytes(new byte[] {'i', '3', '\n'});
    long w3 = DeviceWrite.write(1L, a3, 3L);
    int e3 = DeviceErrno.get();
    System.err.println("ready=" + got[0] + " errno=" + got[1]
        + " w1=" + w1.get() + " e1=" + e1.get()
        + " w2=" + w2.get() + " e2=" + e2.get()
        + " flag=" + (flag.get() ? 1 : 0)
        + " main-w3=" + w3 + " main-e3=" + e3);
    System.err.flush();
  }

  /**
   * The DV3F3-1 shape: A fills the undrained stdout pipe and blocks
   * holding the OUT monitor; B blocks on monitor entry, is interrupted
   * there (the flag lands AFTER any pre-entry clear), and writes once
   * the parent drains the pipe; main writes last. Markers go to fd 1;
   * the gate ("blocked") and the report go to stderr. stdin is a data
   * pipe, so the closing read-poll proves fd 0 stayed readable.
   * Capture-then-print, like the write-broken and write-partial probes.
   */
  private static void probeWriteLockInterrupt() throws Exception {
    byte[] big = new byte[262144];
    Arrays.fill(big, (byte) 'A');
    Addr addrA = Addr.staticBytes(big);
    AtomicLong aRet = new AtomicLong(-99L);
    Thread a = new Thread(() -> aRet.set(DeviceWrite.write(1L, addrA, big.length)));
    AtomicLong bRet = new AtomicLong(-99L);
    AtomicInteger bErr = new AtomicInteger(-99);
    AtomicBoolean bFlag = new AtomicBoolean(false);
    Thread b = new Thread(() -> {
      Addr addrB = Addr.staticBytes(new byte[] {'B', '\n'});
      bRet.set(DeviceWrite.write(1L, addrB, 2L));
      bErr.set(DeviceErrno.get());
      bFlag.set(Thread.currentThread().isInterrupted());
    });
    a.start();
    Thread.sleep(200);
    b.start();
    boolean blocked = false;
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (System.nanoTime() < deadline) {
      Thread.State st = b.getState();
      if (st == Thread.State.BLOCKED) {
        blocked = true;
        break;
      }
      if (st == Thread.State.TERMINATED) {
        break;
      }
      Thread.sleep(10);
    }
    if (!blocked) {
      // B never waited on the monitor (A was too slow): not the repro
      // shape. The parent drains after any gate line, so A still
      // finishes and the child exits; the gate mismatch fails loudly.
      System.err.println("noblock bstate=" + b.getState() + " bret=" + bRet.get());
      System.err.flush();
      a.join(15000);
      b.join(15000);
      return;
    }
    b.interrupt();
    // Still BLOCKED: the parent drains only after the gate, so A still
    // holds the monitor here. The interrupt therefore landed during the
    // monitor wait, not before entry or during the write.
    String bstate = b.getState().name();
    System.err.println("blocked");
    System.err.flush();
    a.join(15000);
    b.join(15000);
    Addr addrM = Addr.staticBytes(new byte[] {'M', '\n'});
    long w3 = DeviceWrite.write(1L, addrM, 2L);
    int e3 = DeviceErrno.get();
    long ready = DevicePoll.ready(0L, 0L, 0L, 0L);
    System.err.println("A=" + aRet.get() + " B=" + bRet.get() + " eB=" + bErr.get()
        + " bstate=" + bstate + " flag=" + (bFlag.get() ? 1 : 0)
        + " main-w3=" + w3 + " main-e=" + e3 + " ready=" + ready);
    System.err.flush();
  }

  /**
   * The Finding-2 shape: B's large fd-1 write blocks in the lane worker
   * (undrained stdout pipe) while B parks in submitAndAwait; the main
   * probe thread interrupts B mid-wait with ghcjvm.allowUserFfi=true set.
   * The write must still complete after the drain (the channel write ran
   * on the never-interrupted worker, never on B), the channel must stay
   * open, and B's interrupt flag must survive. Capture-then-print, like
   * the write-broken and write-partial probes.
   */
  private static void probeWriteMidInterrupt() throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    byte[] big = new byte[1048576];
    Arrays.fill(big, (byte) 'A');
    Addr addrB = Addr.staticBytes(big);
    AtomicLong bRet = new AtomicLong(-99L);
    AtomicInteger bErr = new AtomicInteger(-99);
    AtomicBoolean bFlag = new AtomicBoolean(false);
    Thread b = new Thread(() -> {
      bRet.set(DeviceWrite.write(1L, addrB, big.length));
      bErr.set(DeviceErrno.get());
      bFlag.set(Thread.currentThread().isInterrupted());
    });
    b.start();
    boolean waiting = false;
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (System.nanoTime() < deadline) {
      Thread.State st = b.getState();
      if (st == Thread.State.WAITING) {
        waiting = true;
        break;
      }
      if (st == Thread.State.TERMINATED) {
        break;
      }
      Thread.sleep(10);
    }
    if (!waiting) {
      // B never parked in the worker wait: not the repro shape. The
      // parent drains after any gate line, so B still finishes and the
      // child exits; the gate mismatch fails loudly.
      System.err.println("nowait bstate=" + b.getState() + " bret=" + bRet.get());
      System.err.flush();
      b.join(15000);
      return;
    }
    // Interrupt mid-wait: the uninterruptible semaphore wait keeps B
    // parked and keeps the flag set; the channel write proceeds on the
    // never-interrupted worker.
    b.interrupt();
    String bstate = b.getState().name();
    System.err.println("midwaiting");
    System.err.flush();
    b.join(15000);
    Addr addrM = Addr.staticBytes(new byte[] {'M', '\n'});
    long w3 = DeviceWrite.write(1L, addrM, 2L);
    int e3 = DeviceErrno.get();
    System.err.println("B=" + bRet.get() + " eB=" + bErr.get()
        + " bstate=" + bstate + " flag=" + (bFlag.get() ? 1 : 0)
        + " main-w3=" + w3 + " main-e=" + e3);
    System.err.flush();
  }

  /**
   * The DV6-1 shape: A writes 1 MiB to the undrained stdout pipe and
   * blocks; B then writes 12 marker bytes (no newline) to fd 2 and
   * queries isatty(2). B is joined with a 3 s bound: completion (or
   * not) is recorded, then the gate ("cross", carrying B's marker when
   * it landed) lets the parent drain stdout so A finishes. A's
   * aliveness when B starts proves the blocked shape (a 1 MiB write
   * cannot finish into an undrained 64 KiB pipe). The marker shares
   * stderr with the gate and report, so the gate line is the marker
   * plus "cross" when B completed. Capture-then-print otherwise.
   */
  private static void probeWriteCrossFd() throws Exception {
    byte[] big = new byte[1048576];
    Arrays.fill(big, (byte) 'A');
    Addr addrA = Addr.staticBytes(big);
    AtomicLong aRet = new AtomicLong(-99L);
    Thread a = new Thread(() -> aRet.set(DeviceWrite.write(1L, addrA, big.length)));
    AtomicLong r2 = new AtomicLong(-99L);
    AtomicInteger e2 = new AtomicInteger(-99);
    AtomicLong tty = new AtomicLong(-99L);
    Thread b = new Thread(() -> {
      Addr addrB = Addr.staticBytes("CROSS-FD2-OK".getBytes(StandardCharsets.US_ASCII));
      r2.set(DeviceWrite.write(2L, addrB, 12L));
      e2.set(DeviceErrno.get());
      tty.set(DeviceTty.isatty(2L));
    });
    a.start();
    Thread.sleep(500);
    boolean aBlocked = a.isAlive();
    b.start();
    b.join(3000);
    boolean bDone = !b.isAlive();
    System.err.println("cross");
    System.err.flush();
    a.join(15000);
    b.join(15000);
    System.err.println("A=" + aRet.get() + " bdone=" + (bDone ? 1 : 0)
        + " r2=" + r2.get() + " e2=" + e2.get()
        + " tty=" + tty.get() + " ablocked=" + (aBlocked ? 1 : 0));
    System.err.flush();
  }

  /**
   * The DV6-2 shape: W sets its flag and writes 1 MiB to the undrained
   * stdout pipe, so the lane worker blocks in the write while W waits.
   * Main samples W's thread CPU over 3 s, then prints the gate (the
   * parent drains only after it, so W waits the whole window) and the
   * report once W finishes. cpu=-1 when the host cannot measure thread
   * CPU time (the parent then fails loudly: the bound is unverified).
   */
  private static void probeWriteFlagCpu() throws Exception {
    byte[] big = new byte[1048576];
    Arrays.fill(big, (byte) 'A');
    Addr addr = Addr.staticBytes(big);
    AtomicLong wRet = new AtomicLong(-99L);
    AtomicBoolean wFlag = new AtomicBoolean(false);
    Thread w = new Thread(() -> {
      Thread.currentThread().interrupt();
      wRet.set(DeviceWrite.write(1L, addr, big.length));
      wFlag.set(Thread.currentThread().isInterrupted());
    });
    w.start();
    Thread.sleep(500);
    ThreadMXBean mx = ManagementFactory.getThreadMXBean();
    long cpuMs;
    if (!mx.isThreadCpuTimeSupported()) {
      cpuMs = -1L;
      Thread.sleep(3000);
    } else {
      if (!mx.isThreadCpuTimeEnabled()) {
        mx.setThreadCpuTimeEnabled(true);
      }
      long c0 = mx.getThreadCpuTime(w.threadId());
      Thread.sleep(3000);
      long c1 = mx.getThreadCpuTime(w.threadId());
      cpuMs = (c0 < 0L || c1 < 0L) ? -1L : (c1 - c0) / 1_000_000L;
    }
    System.err.println("cpu");
    System.err.flush();
    w.join(15000);
    System.err.println("W=" + wRet.get() + " cpu=" + cpuMs + " flag=" + (wFlag.get() ? 1 : 0));
    System.err.flush();
  }

  /** One post-kill caller attempt: "named", "hung", or "other:...". */
  private static String attemptWrite(long fd) throws Exception {
    AtomicReference<String> outcome = new AtomicReference<>("hung");
    Thread t = new Thread(() -> {
      try {
        long r = DeviceWrite.write(fd, Addr.staticBytes(new byte[] {'q'}), 1L);
        outcome.set("other:returned=" + r);
      } catch (IllegalStateException ise) {
        outcome.set("device worker died".equals(ise.getMessage()) ? "named" : "other:" + ise.getMessage());
      } catch (Throwable th) {
        outcome.set("other:" + th.getClass().getName());
      }
    });
    t.setDaemon(true);
    t.start();
    t.join(3000);
    return t.isAlive() ? "hung" : outcome.get();
  }

  /** One post-kill tty attempt: "named", "hung", or "other:...". */
  private static String attemptIsatty() throws Exception {
    AtomicReference<String> outcome = new AtomicReference<>("hung");
    Thread t = new Thread(() -> {
      try {
        long r = DeviceTty.isatty(0L);
        outcome.set("other:returned=" + r);
      } catch (IllegalStateException ise) {
        outcome.set("device worker died".equals(ise.getMessage()) ? "named" : "other:" + ise.getMessage());
      } catch (Throwable th) {
        outcome.set("other:" + th.getClass().getName());
      }
    });
    t.setDaemon(true);
    t.start();
    t.join(3000);
    return t.isAlive() ? "hung" : outcome.get();
  }

  /**
   * The DV6-4 shape: start all three lanes, block A in a 1 MiB fd-1
   * write (nobody drains the stdout pipe, so A waits in its permit),
   * then mark every lane dead through its real uncaught handler and assert
   * A wakes with the named error plus one prompt named failure per
   * lane afterwards. A hang anywhere reports "hung". The probe exits
   * itself so blocked attempt threads (daemon) cannot hold the child
   * past the report. Production carries no test hook: the probe only
   * reflects over private lane members from the test side.
   */
  private static void probeWorkerDeath() throws Exception {
    DeviceWrite.write(1L, Addr.staticBytes(new byte[] {'X'}), 1L);
    DeviceWrite.write(2L, Addr.staticBytes(new byte[] {'Y'}), 1L);
    DeviceTty.isatty(0L);
    Class<?> worker = Class.forName("ghcjvm.rts.DeviceWorker");
    Object[] lanes = new Object[] {
      field(worker, "OUT_LANE"), field(worker, "ERR_LANE"), field(worker, "TTY_LANE")};
    boolean wired = true;
    Thread[] workers = new Thread[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      Thread w = (Thread) field(lanes[i].getClass(), lanes[i], "worker");
      workers[i] = w;
      if (w.getUncaughtExceptionHandler() == w.getThreadGroup()) {
        wired = false;
      }
    }
    byte[] big = new byte[1048576];
    Arrays.fill(big, (byte) 'A');
    Addr addrA = Addr.staticBytes(big);
    AtomicReference<String> aOutcome = new AtomicReference<>("hung");
    Thread a = new Thread(() -> {
      try {
        long r = DeviceWrite.write(1L, addrA, big.length);
        aOutcome.set("other:returned=" + r);
      } catch (IllegalStateException ise) {
        aOutcome.set("device worker died".equals(ise.getMessage()) ? "named" : "other:" + ise.getMessage());
      } catch (Throwable th) {
        aOutcome.set("other:" + th.getClass().getName());
      }
    });
    a.setDaemon(true);
    a.start();
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (a.getState() != Thread.State.WAITING && System.nanoTime() < deadline) {
      Thread.sleep(10);
    }
    boolean aWaiting = a.getState() == Thread.State.WAITING;
    for (Thread w : workers) {
      // DV6R-2: drive the kill through the lane's real uncaught handler,
      // exactly as a worker death would, never by calling the death entry
      // directly: a no-op handler wiring must fail this probe (flagged=0).
      w.getUncaughtExceptionHandler().uncaughtException(w, new AssertionError("dv6-4 probe"));
    }
    boolean flagged = true;
    for (Object lane : lanes) {
      if (field(lane.getClass(), lane, "death") == null) {
        flagged = false;
      }
    }
    a.join(3000);
    boolean awoken = aWaiting && !a.isAlive() && "named".equals(aOutcome.get());
    String w1 = attemptWrite(1L);
    String w2 = attemptWrite(2L);
    String tty = attemptIsatty();
    System.err.println("lanes=" + lanes.length + " wired=" + (wired ? 1 : 0)
        + " flagged=" + (flagged ? 1 : 0) + " awoken=" + (awoken ? 1 : 0)
        + " w1=" + w1 + " w2=" + w2 + " tty=" + tty);
    System.err.flush();
    System.exit(0);
  }

  /**
   * A lane queue that dies strictly before it enqueues (DV6R-1 instrument).
   *
   * <p>Raw because the element type is production-private; replacing the
   * lane's queue is test-side reflection, and production carries no hook.
   */
  @SuppressWarnings({"rawtypes", "unchecked"})
  private static final class DeathBeforeAdd extends ConcurrentLinkedQueue {
    private static final long serialVersionUID = 1L;

    // Never serialized; transient silences the serial lint for the Thread field.
    private transient final Thread worker;
    private final Throwable cause;

    DeathBeforeAdd(Thread worker, Throwable cause) {
      this.worker = worker;
      this.cause = cause;
    }

    @Override
    public boolean add(Object e) {
      worker.getUncaughtExceptionHandler().uncaughtException(worker, cause);
      return super.add(e);
    }
  }

  /**
   * The DV6R-1 shape: a submitter whose pre-check passes but whose add lands
   * strictly after the lane's death and drain must fail promptly with the
   * named error, never park forever. Runs on a fresh lane (the static lanes
   * stay pristine): A blocks the lane's worker in a 1 MiB stdout write
   * (nobody drains the pipe), the lane's queue is swapped for a
   * {@link DeathBeforeAdd}, and R submits one byte. R's pre-check passes
   * (the lane is alive), then the rigged add marks the lane dead, drains
   * (failing A with the named error), and only then enqueues R's task. The
   * fixed submitter re-checks death after the add, removes its own task
   * and throws; the unfixed submitter parks forever and reports "hung".
   * Both attempts are bounded and the probe exits itself, so a hang fails
   * on the report content. Production carries no test hook: the probe only
   * reflects over private lane members from the test side.
   */
  private static void probeWorkerRace() throws Exception {
    Class<?> laneClass = Class.forName("ghcjvm.rts.DeviceWorker$WorkerLane");
    Class<?> taskClass = Class.forName("ghcjvm.rts.DeviceWorker$Task");
    java.lang.reflect.Constructor<?> laneCtor = laneClass.getDeclaredConstructor(String.class);
    laneCtor.setAccessible(true);
    Object lane = laneCtor.newInstance("race-probe");
    java.lang.reflect.Constructor<?> writeCtor =
        Class.forName("ghcjvm.rts.DeviceWorker$WriteTask").getDeclaredConstructor(FileChannel.class, byte[].class);
    writeCtor.setAccessible(true);
    java.lang.reflect.Method submit = laneClass.getDeclaredMethod("submitAndAwait", taskClass);
    submit.setAccessible(true);
    java.lang.reflect.Field errorField = taskClass.getDeclaredField("error");
    errorField.setAccessible(true);
    Thread worker = (Thread) field(laneClass, lane, "worker");
    FileChannel channel = new FileOutputStream(FileDescriptor.out).getChannel();
    byte[] big = new byte[1048576];
    Arrays.fill(big, (byte) 'A');
    Object aTask = writeCtor.newInstance(channel, big);
    AtomicReference<String> aOutcome = new AtomicReference<>("hung");
    Thread a = new Thread(() -> {
      try {
        submit.invoke(lane, aTask);
        Throwable th = (Throwable) errorField.get(aTask);
        if (th instanceof IllegalStateException ise && "device worker died".equals(ise.getMessage())) {
          aOutcome.set("named");
        } else {
          aOutcome.set("other:" + (th == null ? "returned" : th.getClass().getName()));
        }
      } catch (Throwable th) {
        aOutcome.set("other:" + th.getClass().getName());
      }
    });
    a.setDaemon(true);
    a.start();
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (field(laneClass, lane, "current") != aTask && System.nanoTime() < deadline) {
      Thread.sleep(10);
    }
    awaitFirstAAcknowledgement();
    deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (a.getState() != Thread.State.WAITING && a.isAlive() && System.nanoTime() < deadline) {
      Thread.sleep(10);
    }
    // A byte proves entry into the channel write; the exact slot and
    // parked submitter prove that A is still pending before the death.
    boolean aInside = field(laneClass, lane, "current") == aTask
        && a.getState() == Thread.State.WAITING
        && ((Semaphore) field(taskClass, aTask, "gate")).availablePermits() == 0;
    if (!aInside) {
      throw new IllegalStateException("worker-race A is not pending after first-byte acknowledgement");
    }
    java.lang.reflect.Field queueField = laneClass.getDeclaredField("queue");
    queueField.setAccessible(true);
    queueField.set(lane, new DeathBeforeAdd(worker, new AssertionError("dv6r-1 probe")));
    Object rTask = writeCtor.newInstance(channel, new byte[] {'R'});
    AtomicReference<String> rOutcome = new AtomicReference<>("hung");
    Thread r = new Thread(() -> {
      try {
        submit.invoke(lane, rTask);
        rOutcome.set("other:returned");
      } catch (java.lang.reflect.InvocationTargetException ite) {
        Throwable th = ite.getCause();
        if (th instanceof IllegalStateException ise && "device worker died".equals(ise.getMessage())) {
          rOutcome.set("named");
        } else {
          rOutcome.set("other:" + (th == null ? "null" : th.getClass().getName()));
        }
      } catch (Throwable th) {
        rOutcome.set("other:" + th.getClass().getName());
      }
    });
    r.setDaemon(true);
    r.start();
    r.join(3000);
    String rRep = r.isAlive() ? "hung" : rOutcome.get();
    a.join(3000);
    String aRep = !aInside || a.isAlive() ? "hung" : aOutcome.get();
    boolean qempty = ((java.util.Collection<?>) queueField.get(lane)).isEmpty();
    System.err.println("race=1 r=" + rRep + " a=" + aRep + " qempty=" + (qempty ? 1 : 0));
    System.err.flush();
    System.exit(0);
  }

  /**
   * The FD1R-5 shape: three exactly-once scenarios on fresh lanes (the
   * static lanes stay pristine), all through the test-only reflective
   * seam — production carries no hook. Only members present both before
   * and after the CAS latch are touched, so this probe also runs
   * against the pre-CAS tree and reports 0 bits there.
   *
   * <p>Double drain: the worker blocks in a 1 MiB stdout write (nobody
   * drains the pipe), so once the task is published the worker can never
   * poll again; the same pending task is then placed in the published
   * slot and the queue, and the lane dies through its real uncaught
   * handler. Repeat: the fail entry runs twice on a never-submitted
   * task. Success-then-fail: a small write completes through the worker
   * loop, then the fail entry runs. The drains must leave exactly one
   * permit with the named error; the completed write keeps its success
   * with no second release. The death here is synthetic (driven through
   * the real handler on a live worker), so this proves exactly-once
   * publication, not cancellation of arbitrary concurrent work. The
   * probe exits itself.
   */
  private static void probeWorkerCas() throws Exception {
    Class<?> laneClass = Class.forName("ghcjvm.rts.DeviceWorker$WorkerLane");
    Class<?> taskClass = Class.forName("ghcjvm.rts.DeviceWorker$Task");
    java.lang.reflect.Constructor<?> laneCtor = laneClass.getDeclaredConstructor(String.class);
    laneCtor.setAccessible(true);
    java.lang.reflect.Constructor<?> writeCtor =
        Class.forName("ghcjvm.rts.DeviceWorker$WriteTask").getDeclaredConstructor(FileChannel.class, byte[].class);
    writeCtor.setAccessible(true);
    java.lang.reflect.Method submit = laneClass.getDeclaredMethod("submitAndAwait", taskClass);
    submit.setAccessible(true);
    java.lang.reflect.Method fail =
        laneClass.getDeclaredMethod("failTask", taskClass, Throwable.class);
    fail.setAccessible(true);
    java.lang.reflect.Field errorField = taskClass.getDeclaredField("error");
    errorField.setAccessible(true);
    java.lang.reflect.Field gateField = taskClass.getDeclaredField("gate");
    gateField.setAccessible(true);
    java.lang.reflect.Field writtenField =
        Class.forName("ghcjvm.rts.DeviceWorker$WriteTask").getDeclaredField("written");
    writtenField.setAccessible(true);
    java.lang.reflect.Field currentField = laneClass.getDeclaredField("current");
    currentField.setAccessible(true);

    // Double drain: same pending task in the published slot and the queue.
    Object laneD = laneCtor.newInstance("cas-probe-double");
    Thread workerD = (Thread) field(laneClass, laneD, "worker");
    FileChannel channel = new FileOutputStream(FileDescriptor.out).getChannel();
    byte[] big = new byte[1048576];
    Arrays.fill(big, (byte) 'A');
    Object aTask = writeCtor.newInstance(channel, big);
    Thread a = new Thread(() -> {
      try {
        submit.invoke(laneD, aTask);
      } catch (Throwable ignored) {
        // A never returns: the pipe stays undrained and the probe exits.
      }
    });
    a.setDaemon(true);
    a.start();
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (field(laneClass, laneD, "current") != aTask && System.nanoTime() < deadline) {
      Thread.sleep(10);
    }
    awaitFirstAAcknowledgement();
    deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (a.getState() != Thread.State.WAITING && a.isAlive() && System.nanoTime() < deadline) {
      Thread.sleep(10);
    }
    boolean dbl = false;
    if (field(laneClass, laneD, "current") == aTask
        && a.getState() == Thread.State.WAITING
        && ((Semaphore) gateField.get(aTask)).availablePermits() == 0) {
      Object t = writeCtor.newInstance(channel, new byte[] {'T'});
      Object queue = field(laneClass, laneD, "queue");
      queue.getClass().getMethod("add", Object.class).invoke(queue, t);
      currentField.set(laneD, t);
      workerD.getUncaughtExceptionHandler().uncaughtException(workerD, new AssertionError("cas-probe"));
      Semaphore gate = (Semaphore) gateField.get(t);
      Object err = errorField.get(t);
      dbl = gate.availablePermits() == 1
          && err instanceof IllegalStateException ise && "device worker died".equals(ise.getMessage());
    }

    // Repeat: the fail entry twice on a never-submitted task.
    Object laneR = laneCtor.newInstance("cas-probe-repeat");
    Object tR = writeCtor.newInstance(channel, new byte[] {'R'});
    Throwable cause = new AssertionError("cas-probe");
    fail.invoke(laneR, tR, cause);
    fail.invoke(laneR, tR, cause);
    Semaphore gateR = (Semaphore) gateField.get(tR);
    Object errR = errorField.get(tR);
    boolean rep = gateR.availablePermits() == 1
        && errR instanceof IllegalStateException iseR && "device worker died".equals(iseR.getMessage());

    // Success-then-fail: a completed write keeps its outcome and releases
    // nothing more. The waiter's acquire consumed the single permit, so
    // zero remain; a second release (the pre-CAS fail) would leave one.
    Object laneS = laneCtor.newInstance("cas-probe-success");
    Path tmp = Files.createTempFile("cas-probe", ".bin");
    boolean suc;
    try (FileOutputStream fos = new FileOutputStream(tmp.toFile())) {
      byte[] payload = new byte[32];
      Arrays.fill(payload, (byte) 's');
      Object tS = writeCtor.newInstance(fos.getChannel(), payload);
      submit.invoke(laneS, tS);
      fail.invoke(laneS, tS, new AssertionError("cas-probe"));
      Semaphore gateS = (Semaphore) gateField.get(tS);
      suc = gateS.availablePermits() == 0
          && errorField.get(tS) == null
          && writtenField.getInt(tS) == payload.length;
    } finally {
      Files.deleteIfExists(tmp);
    }
    System.err.println("cas=1 double=" + (dbl ? 1 : 0)
        + " repeat=" + (rep ? 1 : 0) + " success=" + (suc ? 1 : 0));
    System.err.flush();
    System.exit(0);
  }

  /** A private static field's value (test-side reflection; no production hook). */
  private static Object field(Class<?> owner, String name) throws Exception {
    java.lang.reflect.Field f = owner.getDeclaredField(name);
    f.setAccessible(true);
    return f.get(null);
  }

  /** A private instance field's value (test-side reflection; no production hook). */
  private static Object field(Class<?> owner, Object target, String name) throws Exception {
    java.lang.reflect.Field f = owner.getDeclaredField(name);
    f.setAccessible(true);
    return f.get(target);
  }

  /**
   * Set-flag tty query (DV3F2-1): with the interrupt flag set, isatty(0)
   * must still answer correctly and leave the flag set (restored); after
   * clearing, the query must agree (the fd was not lost); and a
   * read-poll must still see the data pipe's bytes (ready=1). stdin is
   * a data pipe, so the correct answer is 0 with ENOTTY either way.
   */
  private static void probeIsattyInterrupt() throws Exception {
    AtomicLong r0 = new AtomicLong(-99L);
    AtomicInteger e0 = new AtomicInteger(-99);
    AtomicBoolean flag = new AtomicBoolean(false);
    AtomicLong r0b = new AtomicLong(-99L);
    AtomicInteger e0b = new AtomicInteger(-99);
    AtomicLong ready = new AtomicLong(-99L);
    Thread worker = new Thread(() -> {
      Thread.currentThread().interrupt();
      r0.set(DeviceTty.isatty(0L));
      e0.set(DeviceErrno.get());
      flag.set(Thread.currentThread().isInterrupted());
      Thread.interrupted();
      r0b.set(DeviceTty.isatty(0L));
      e0b.set(DeviceErrno.get());
      ready.set(DevicePoll.ready(0L, 0L, 0L, 0L));
    });
    worker.start();
    worker.join(5000);
    System.out.println("r0=" + r0.get() + " e0=" + e0.get()
        + " flag=" + (flag.get() ? 1 : 0)
        + " r0b=" + r0b.get() + " e0b=" + e0b.get()
        + " ready=" + ready.get());
  }

  /**
   * Close fd 0's own channel (the report goes to stdout, so fd 1 stays
   * intact), then query the closed fd the way C would see it.
   */
  private static void probeIsattyClosed() throws Exception {
    DeviceTty.channelFor(0L).close();
    long r0 = DeviceTty.isatty(0L);
    int e0 = DeviceErrno.get();
    boolean open = DeviceTty.channelFor(0L).isOpen();
    System.out.println("r0=" + r0 + " e0=" + e0 + " open=" + (open ? 1 : 0));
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
